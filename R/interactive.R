# Console configuration is separate from analysis so batch runs never need stdin.
wrapped_participants <- function(history) {
  joins <- calc_join_stats(history)
  users <- c(history$user[history$is_user_message], joins$timeline$user, joins$timeline$added_by)
  sort(unique(users[!is.na(users) & nzchar(users)]))
}

rename_wrapped_people <- function(users, people) {
  if (length(people)) dplyr::recode(users, !!!people) else users
}

prompt_wrapped_config <- function(history, input_file, start_date = NULL, end_date = NULL,
                                  group_name = NULL, owner_name = NULL, people = NULL,
                                  group_created_date = NULL, language = "en", tz = "UTC",
                                  read_line = readline, write_line = message) {
  L <- function(en, de) if (language == "de") de else en
  users <- wrapped_participants(history)
  if (!length(users)) stop("No participants available for configuration.")
  # A fully supplied configuration must not even display a prompt header.
  if (all(!vapply(list(start_date, end_date, group_name, owner_name, people), is.null, logical(1)))) {
    return(list(start_date = start_date, end_date = end_date, group_name = group_name,
                owner_name = owner_name, people = people))
  }
  write_line(L("Configure WhatsApp Wrapped. Press Enter to keep a default.",
               "WhatsApp Wrapped konfigurieren. Enter übernimmt den Vorgabewert."))
  ask_date <- function(label, default) {
    repeat {
      value <- trimws(read_line(paste0(label, " [", format(default, "%Y-%m-%d"), "]: ")))
      if (!nzchar(value)) return(default)
      parsed <- tryCatch(as.Date(value, format = "%Y-%m-%d"), error = function(e) as.Date(NA))
      if (grepl("^\\d{4}-\\d{2}-\\d{2}$", value) && !is.na(parsed) && format(parsed, "%Y-%m-%d") == value) return(parsed)
      write_line(L("Use a valid date in YYYY-MM-DD format.", "Bitte ein gültiges Datum im Format JJJJ-MM-TT eingeben."))
    }
  }
  if (is.null(start_date)) {
    first <- chat_day(min(history$datetime))
    if (!is.null(group_created_date)) first <- max(first, chat_day(chat_date_bound(group_created_date, tz)))
    start_date <- ask_date(L("Start date", "Startdatum"), first)
  }
  if (is.null(end_date)) end_date <- ask_date(L("End date", "Enddatum"), chat_day(max(history$datetime)))
  if (chat_date_bound(start_date, tz) > chat_date_bound(end_date, tz)) stop("start_date must be before end_date.")
  if (is.null(group_name)) {
    default <- tools::file_path_sans_ext(basename(input_file))
    value <- trimws(read_line(paste0(L("Group/poster name", "Gruppen-/Postername"), " [", default, "]: ")))
    group_name <- if (nzchar(value)) value else default
  }
  if (is.null(people)) {
    write_line(L("Display names: Enter keeps the original name.",
                 "Anzeigenamen: Enter behält den ursprünglichen Namen."))
    people <- character()
    for (user in users) {
      value <- trimws(read_line(paste0(user, " → ")))
      if (nzchar(value) && value != user) people[user] <- value
    }
  }
  if (is.null(owner_name)) {
    labels <- rename_wrapped_people(users, people)
    write_line(L("Who exported the chat? Enter skips attribution of 'you'.",
                 "Wer hat den Chat exportiert? Enter überspringt die Zuordnung von ‚du‘."))
    for (i in seq_along(users)) {
      label <- if (labels[i] == users[i]) users[i] else paste0(labels[i], " (", users[i], ")")
      write_line(paste0("[", i, "] ", label))
    }
    repeat {
      value <- trimws(read_line(L("Your number or name [skip]: ", "Deine Nummer oder dein Name [überspringen]: ")))
      if (!nzchar(value)) break
      if (value %in% users) { owner_name <- value; break }
      candidates <- which(labels == value)
      if (length(candidates) == 1L) { owner_name <- users[candidates]; break }
      index <- suppressWarnings(as.integer(value))
      if (grepl("^[0-9]+$", value) && !is.na(index) && index >= 1L && index <= length(users)) {
        owner_name <- users[index]
        break
      }
      write_line(L("Choose a listed name or number, or press Enter to skip.",
                   "Bitte einen aufgeführten Namen oder eine Nummer wählen; Enter überspringt."))
    }
  }
  list(start_date = start_date, end_date = end_date, group_name = group_name,
       owner_name = owner_name, people = people)
}
