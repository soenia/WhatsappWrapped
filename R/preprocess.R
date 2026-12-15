# Parse iOS/Android exports. Export language is independent of date order.
preprocess_chat <- function(file_path, start_date = NULL, end_date = NULL,
                            people = NULL, date_order = c("dmy", "mdy", "ymd"),
                            tz = "UTC") {
  date_order <- match.arg(date_order)
  if (!file.exists(file_path)) stop("Chat file does not exist: ", file_path)
  raw <- readLines(file_path, encoding = "UTF-8", warn = FALSE)
  # Preserve emoji joiners (ZWJ) and variation selectors.
  raw <- stringr::str_remove_all(raw, "[\u200e\u200f\u202a-\u202e\u2066-\u2069\ufeff]")
  raw <- stringr::str_replace_all(raw, "[\u00a0\u202f]", " ")
  date_re <- "[0-9]{1,4}[./-][0-9]{1,2}[./-][0-9]{1,4}"
  time_re <- "[0-9]{1,2}:[0-9]{2}(?::[0-9]{2})?(?:\\s*(?i:AM|PM))?"
  header <- paste0("^(?:\\[(", date_re, "),?\\s+(", time_re,
                   ")\\]\\s*|(", date_re, "),?\\s+(", time_re, ")\\s+-\\s+)(.*)$")
  parts <- stringr::str_match(raw, header)
  starts <- which(!is.na(parts[, 1]))
  if (!length(starts)) stop("No WhatsApp message headers found in ", file_path)
  if (starts[1] > 1L && any(nzchar(trimws(raw[seq_len(starts[1] - 1L)])))) {
    warning("Ignoring text before the first timestamp.", call. = FALSE)
  }
  ends <- c(starts[-1] - 1L, length(raw))
  bodies <- vapply(seq_along(starts), function(i) {
    following <- if (ends[i] > starts[i]) raw[seq.int(starts[i] + 1L, ends[i])] else character()
    paste(c(parts[starts[i], 6], following), collapse = "\n")
  }, character(1))
  dates <- dplyr::coalesce(parts[starts, 2], parts[starts, 4])
  times <- dplyr::coalesce(parts[starts, 3], parts[starts, 5])
  datetime <- lubridate::parse_date_time(paste(dates, times),
    orders = paste0(date_order, c(" IMS p", " IM p", " HMS", " HM")),
    tz = tz, quiet = TRUE, locale = "C")
  if (anyNA(datetime)) stop("Invalid timestamps at input lines ",
    paste(head(starts[is.na(datetime)], 8), collapse = ", "),
    ". Check date_order (currently ", date_order, ").")
  sender <- stringr::str_match(bodies, "^([^:\n]+):(?: |$)([\\s\\S]*)$")
  chat_df <- tibble::tibble(datetime = datetime, date = dates, time = times,
    user = sender[, 2], message = ifelse(is.na(sender[, 2]), bodies, sender[, 3]))
  chat_df$message <- trimws(chat_df$message)
  detect <- function(pattern) stringr::str_detect(chat_df$message,
    stringr::regex(pattern, ignore_case = TRUE))
  chat_df$is_voice_chat <- detect("^(?:👋\\s*)?.+ (?:wollte reden|started a voice chat|wants to talk|wanted to talk)\\b|^Voice chat(?:[. ,]|$)")
  chat_df$is_call <- detect("^(?:(?:Verpasster|Missed|Incoming|Outgoing)\\s+)?(?:Videoanruf|Sprachanruf|Video call|Voice call)(?:[. ,]|$)")

  # Standard exports have senderless system records. Some exports prefix them
  # with the group name; learn that label from encryption/creation records.
  # A named participant saying "I added ..." is still an ordinary message.
  encryption_re <- "^Nachrichten und Anrufe sind.*Ende-zu-Ende|^Messages and calls are end-to-end"
  created_en <- stringr::str_match(chat_df$message,
    "^.+ created (?:this )?group (.+?)[.]?$")[, 2]
  created_de <- stringr::str_match(chat_df$message,
    "^(?:Du hast|.+ hat) die Gruppe (.+?) erstellt[.]?$")[, 2]
  group_names <- stringr::str_replace_all(c(created_en, created_de),
    "^[\"'\u201e\u201c\u2018]|[\"'\u201c\u201d\u2019]$", "")
  system_labels <- unique(c(chat_df$user[detect(encryption_re)], group_names))
  system_labels <- system_labels[!is.na(system_labels) & nzchar(system_labels)]
  membership_re <- paste(c(
    "^(?:Du hast|.+ hat) .+ (?:hinzugefügt|entfernt)[.]?$",
    "^.+ (?:wurde hinzugefügt|hat die Gruppe verlassen|ist .*beigetreten)[.]?$",
    "^.+ (?:added .+|removed .+|joined (?:using|from|via) .+|left)[.]?$",
    "^You were added[.]?$"
  ), collapse = "|")
  system_re <- paste(c(
    encryption_re,
    "^(?:Du hast|.+ hat) (?:die Gruppe|den Gruppennamen|das Gruppenbild|die Gruppenbeschreibung|die Einstellungen|den Sicherheitscode)",
    "^.+ (?:hat .*Beitrittsanfrage|hat eine neue Telefonnummer)",
    "^(?:Gruppenbeschreibung|Gruppenname|Gruppenbild).*(?:geändert|gelöscht)",
    "^.+ (?:created (?:this )?group|changed (?:this group's|the group|their phone number))(?:[. ]|$)",
    "^(?:You're now an admin|You are now an admin|Du bist jetzt.*Admin|You created (?:this )?group|You were added|.+ security code .+changed)",
    "^.+ (?:turned on|turned off) disappearing messages",
    "^.+ (?:pinned a message|hat eine Nachricht fixiert)"
  ), collapse = "|")
  other_system <- detect(system_re)
  # In private chats the encryption notice can carry a contact's name. A
  # label used by ordinary messages is a real sender, not a group label.
  speakers <- chat_df$user[!other_system & !detect(membership_re) &
    !chat_df$is_voice_chat & !chat_df$is_call]
  membership_context <- is.na(chat_df$user) |
    chat_df$user %in% setdiff(system_labels, speakers[!is.na(speakers)])
  chat_df$is_membership_event <- membership_context & detect(membership_re) & !other_system
  chat_df$is_system <- is.na(chat_df$user) | other_system | chat_df$is_membership_event |
    chat_df$is_voice_chat | chat_df$is_call
  media_re <- "(?:<Media omitted>|<Medien ausgeschlossen>|(?:Bild|Foto|Video|GIF|Audio|Sticker|Dokument|Kontakt(?:karte)?|image|photo|document|contact(?: card)?) (?:weggelassen|omitted)|<attached: .+>)"
  chat_df$is_media_placeholder <- detect(media_re)
  chat_df$media_type <- dplyr::case_when(
    detect("(?:Bild|Foto|image|photo) (?:weggelassen|omitted)|<attached: .+\\.(?:jpg|jpeg|png)>") ~ "photo",
    detect("Video (?:weggelassen|omitted)|<attached: .+\\.mp4>") ~ "video",
    detect("GIF (?:weggelassen|omitted)") ~ "gif",
    detect("Audio (?:weggelassen|omitted)|<attached: .+\\.(?:opus|mp3|m4a)>") ~ "audio",
    detect("Sticker (?:weggelassen|omitted)|<attached: .+\\.webp>") ~ "sticker",
    detect("(?:Dokument|document) (?:weggelassen|omitted)") ~ "document",
    chat_df$is_media_placeholder ~ "other", TRUE ~ NA_character_)
  chat_df$is_deleted_message <- detect("^(?:Diese Nachricht wurde (?:gelöscht|von .* gelöscht)|Du hast diese Nachricht.*gelöscht|This message was deleted|You deleted this message|This message was deleted by .+)[.]?$")
  chat_df$is_voting <- detect("^(?:ABSTIMMUNG|POLL):")
  chat_df$is_location <- detect("^(?:Standort|Location|Live location|Live-Standort):")
  chat_df$is_user_message <- !chat_df$is_system & !is.na(chat_df$user)
  chat_df <- rename_chat_users(chat_df, people)
  chat_df <- filter_chat_period(chat_df, start_date, end_date, tz)
  chat_df <- chat_df[nzchar(chat_df$message), ]
  dplyr::arrange(chat_df, datetime)
}

rename_chat_users <- function(chat_df, people = NULL) {
  if (!is.null(people) && length(people)) {
    if (is.null(names(people)) || any(!nzchar(names(people)))) stop("people must be a named vector (old = new).")
    chat_df$user <- dplyr::recode(chat_df$user, !!!people)
  }
  chat_df
}

filter_chat_period <- function(chat_df, start_date = NULL, end_date = NULL, tz = "UTC") {
  if (!is.null(start_date)) chat_df <- chat_df[chat_df$datetime >= chat_date_bound(start_date, tz), ]
  if (!is.null(end_date)) {
    date_only <- inherits(end_date, "Date") || (is.character(end_date) && grepl("^\\d{4}-\\d{2}-\\d{2}$", end_date))
    bound <- if (date_only) chat_date_bound(as.Date(end_date) + 1, tz) else chat_date_bound(end_date, tz)
    keep <- if (date_only) chat_df$datetime < bound else chat_df$datetime <= bound
    chat_df <- chat_df[keep, ]
  }
  chat_df
}

chat_date_bound <- function(x, tz = "UTC") {
  parsed <- if (inherits(x, "POSIXt")) as.POSIXct(x) else as.POSIXct(as.character(x), tz = tz)
  if (length(parsed) != 1L || is.na(parsed)) stop("Invalid date; use YYYY-MM-DD or POSIXct.")
  parsed
}
