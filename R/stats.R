# Statistics use stable, language-neutral media types and numeric time fields.
emoji_detection_pattern <- "\\p{Extended_Pictographic}|\\p{Regional_Indicator}|[#*0-9]\uFE0F?\u20E3"

chat_day <- function(x) {
  if (inherits(x, "POSIXt")) as.Date(x, tz = lubridate::tz(x)) else as.Date(x)
}

calculate_all_stats <- function(chat_df, start_date = NULL, end_date = NULL,
                                owner_name = NULL, group_name = NULL, people = NULL,
                                history = NULL, group_created_date = NULL) {
  checks <- check_available_analyses(chat_df, start_date, end_date)
  if (!checks$has_user_messages) stop("No user messages to analyse.")
  join <- calc_join_stats(chat_df, owner_name, people)
  historical_join <- if (is.null(history)) join else calc_join_stats(history, owner_name, people)
  list(
    kpis = calc_kpis(chat_df),
    activity = calc_time_activity(chat_df, start_date, end_date),
    gaps = calc_gaps_and_streaks(chat_df),
    voice = calc_voice_stats(chat_df), calls = calc_call_stats(chat_df),
    emoji = calc_emoji_stats(chat_df), join = join,
    new_members = calc_new_member_stats(historical_join, start_date, end_date, group_created_date),
    media = calc_media_stats(chat_df), voting = calc_voting_stats(chat_df),
    locations = calc_location_stats(chat_df),
    repeated = calc_repeated_messages(chat_df),
    user_activity = calc_user_activity(chat_df, if (!is.null(historical_join)) historical_join$timeline else NULL,
                                      start_date, end_date, group_name, group_created_date),
    first_message = calc_first_message(chat_df))
}

calc_kpis <- function(chat_df) {
  msgs <- dplyr::filter(chat_df, is_user_message)
  photos <- dplyr::filter(msgs, media_type == "photo")
  stickers <- dplyr::filter(msgs, media_type == "sticker")
  links <- dplyr::filter(msgs, stringr::str_detect(message, "https?://"))
  list(total_messages = nrow(msgs),
    most_messages_user = head(dplyr::count(msgs, user, sort = TRUE), 5),
    total_links = nrow(links),
    total_deleted = sum(msgs$is_deleted_message),
    total_media = sum(msgs$is_media_placeholder),
    total_photos = nrow(photos),
    most_photos_user = head(dplyr::count(photos, user, sort = TRUE), 5),
    total_stickers = nrow(stickers),
    most_stickers_user = head(dplyr::count(stickers, user, sort = TRUE), 5),
    most_links_user = head(dplyr::count(links, user, sort = TRUE), 1))
}

calc_time_activity <- function(chat_df, start_date = NULL, end_date = NULL) {
  msgs <- dplyr::filter(chat_df, is_user_message)
  first <- if (is.null(start_date)) chat_day(min(msgs$datetime)) else chat_day(start_date)
  last <- if (is.null(end_date)) chat_day(max(msgs$datetime)) else chat_day(end_date)
  monthly <- msgs |>
    dplyr::mutate(month = chat_day(lubridate::floor_date(datetime, "month"))) |>
    dplyr::count(month) |>
    tidyr::complete(month = seq(as.Date(lubridate::floor_date(first, "month")),
                               as.Date(lubridate::floor_date(last, "month")), by = "month"),
                    fill = list(n = 0L)) |>
    dplyr::arrange(dplyr::desc(n), month)
  weekday_levels <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  timed <- msgs |>
    dplyr::mutate(weekday = factor(weekday_levels[lubridate::wday(datetime, week_start = 1)],
                                   levels = weekday_levels),
                  hour = lubridate::hour(datetime),
                  time_block = dplyr::case_when(
                    hour < 6 ~ "Early Morning", hour < 12 ~ "Morning",
                    hour < 18 ~ "Afternoon", hour < 22 ~ "Evening", TRUE ~ "Late Night"))
  weeks <- msgs |>
    dplyr::mutate(week = chat_day(lubridate::floor_date(datetime, "week", week_start = 1))) |>
    dplyr::count(week) |>
    tidyr::complete(week = seq(as.Date(lubridate::floor_date(first, "week", week_start = 1)),
                               as.Date(lubridate::floor_date(last, "week", week_start = 1)), by = "week"),
                    fill = list(n = 0L))
  list(weekday = timed |> dplyr::count(weekday, .drop = FALSE) |> dplyr::arrange(dplyr::desc(n)),
    hour = timed |> dplyr::count(hour) |> tidyr::complete(hour = 0:23, fill = list(n = 0L)) |> dplyr::arrange(dplyr::desc(n)),
    days = msgs |> dplyr::mutate(day = chat_day(datetime)) |> dplyr::count(day, sort = TRUE),
    weekly = weeks, monthly = monthly,
    top_month = list(month = monthly$month[1], n_messages = monthly$n[1],
      avg_other_months = if (nrow(monthly) > 1) mean(monthly$n[-1]) else NA_real_),
    heatmap = timed |> dplyr::count(weekday, time_block) |>
      tidyr::complete(weekday, time_block = c("Early Morning", "Morning", "Afternoon", "Evening", "Late Night"),
                      fill = list(n = 0L)))
}

calc_gaps_and_streaks <- function(chat_df) {
  msgs <- dplyr::filter(chat_df, is_user_message) |> dplyr::arrange(datetime)
  if (!nrow(msgs)) return(NULL)
  gaps <- msgs |>
    dplyr::mutate(prev_time = dplyr::lag(datetime),
                  gap_seconds = as.numeric(difftime(datetime, prev_time, units = "secs"))) |>
    dplyr::filter(!is.na(gap_seconds)) |>
    dplyr::slice_max(gap_seconds, n = 1, with_ties = FALSE)
  longest_gap <- gaps |>
    dplyr::transmute(gap_start = prev_time, gap_end = datetime, gap_seconds,
                     days = gap_seconds %/% 86400, hours = (gap_seconds %% 86400) %/% 3600)
  daily <- sort(unique(chat_day(msgs$datetime)))
  streaks <- tibble::tibble(day = daily, id = cumsum(c(TRUE, diff(daily) > 1))) |>
    dplyr::group_by(id) |>
    dplyr::summarise(start = min(day), end = max(day), length = dplyr::n(), .groups = "drop") |>
    dplyr::slice_max(length, n = 1, with_ties = FALSE)
  list(longest_gap = longest_gap, longest_streak = streaks)
}

# Sum all duration components (e.g. "1 hr 2 min 30 sec"), rather than just the first.
duration_minutes <- function(message) {
  component <- function(unit) {
    value <- stringr::str_match(message, stringr::regex(
      paste0("(\\d+(?:[.,]\\d+)?)\\s*(?:", unit, ")\\b"), ignore_case = TRUE))[, 2]
    as.numeric(sub(",", ".", value, fixed = TRUE))
  }
  h <- component("Std|Stunden?|hrs?|hours?")
  m <- component("Min|Minuten?|mins?|minutes?")
  s <- component("Sek|Sekunden?|secs?|seconds?")
  result <- dplyr::coalesce(h, 0) * 60 + dplyr::coalesce(m, 0) + dplyr::coalesce(s, 0) / 60
  result[is.na(h) & is.na(m) & is.na(s)] <- NA_real_
  result
}

calc_voice_stats <- function(chat_df) {
  voice <- dplyr::filter(chat_df, is_voice_chat)
  if (!nrow(voice)) return(NULL)
  voice$duration_minutes <- dplyr::coalesce(duration_minutes(voice$message), 0)
  list(total_voice_chats = nrow(voice), total_minutes = sum(voice$duration_minutes),
    longest = voice |> dplyr::slice_max(duration_minutes, n = 1, with_ties = FALSE) |>
      dplyr::select(user, datetime, duration_minutes),
    most_active_starter = head(dplyr::count(voice, user, sort = TRUE), 1))
}

calc_call_stats <- function(chat_df) {
  calls <- dplyr::filter(chat_df, is_call)
  if (!nrow(calls)) return(NULL)
  calls <- calls |> dplyr::mutate(
    call_type = ifelse(stringr::str_detect(message, stringr::regex("video", ignore_case = TRUE)), "video", "voice"),
    is_missed = stringr::str_detect(message, stringr::regex("Verpasster|Keine Antwort|Missed|No answer", ignore_case = TRUE)),
    duration_min = duration_minutes(message))
  list(summary = calls |> dplyr::group_by(call_type) |>
      dplyr::summarise(total_calls = dplyr::n(), missed_calls = sum(is_missed),
        total_minutes = sum(duration_min, na.rm = TRUE), .groups = "drop"),
    by_user = calls |> dplyr::group_by(call_type, user) |>
      dplyr::summarise(total_calls = dplyr::n(), missed_calls = sum(is_missed), .groups = "drop"),
    duration_stats = calls |> dplyr::filter(!is.na(duration_min)) |> dplyr::group_by(call_type) |>
      dplyr::summarise(mean_duration = mean(duration_min), median_duration = median(duration_min), .groups = "drop"))
}

calc_emoji_stats <- function(chat_df) {
  # ICU grapheme clusters keep skin tones, flags, keycaps and ZWJ families intact.
  emoji <- dplyr::filter(chat_df, is_user_message) |>
    dplyr::mutate(emoji = stringi::stri_extract_all_regex(message, "\\X")) |>
    tidyr::unnest(emoji) |>
    dplyr::filter(stringr::str_detect(emoji, emoji_detection_pattern))
  if (!nrow(emoji)) return(NULL)
  top <- head(dplyr::count(emoji, emoji, sort = TRUE), 10)
  list(total = nrow(emoji), distinct = dplyr::n_distinct(emoji$emoji), top10 = top,
    most_emoji_user = head(dplyr::count(emoji, user, sort = TRUE), 5),
    top_emoji_user = emoji |> dplyr::filter(emoji == top$emoji[1]) |>
      dplyr::count(user, sort = TRUE) |> head(1))
}

calc_media_stats <- function(chat_df) {
  media <- dplyr::filter(chat_df, is_user_message, is_media_placeholder)
  if (!nrow(media)) return(NULL)
  dplyr::count(media, media_type, sort = TRUE)
}

calc_voting_stats <- function(chat_df) {
  polls <- dplyr::filter(chat_df, is_user_message, is_voting)
  if (!nrow(polls)) return(NULL)
  polls <- polls |> dplyr::mutate(
    poll_id = dplyr::row_number(),
    frage = stringr::str_trim(stringr::str_replace(
      stringr::str_extract(message, "(?s)^(?:ABSTIMMUNG|POLL):.*?(?=OPTION:|$)"),
      "^(?:ABSTIMMUNG|POLL):", "")))
  options <- polls |> tidyr::separate_rows(message, sep = "OPTION:") |>
    dplyr::filter(stringr::str_detect(message, "\\(\\d+\\s*(?:Stimmen?|votes?)\\)")) |>
    dplyr::mutate(stimmen = as.integer(stringr::str_match(message, "\\((\\d+)\\s*(?:Stimmen?|votes?)\\)")[, 2])) |>
    dplyr::group_by(poll_id) |> dplyr::summarise(total_stimmen = sum(stimmen), .groups = "drop")
  votings <- polls |> dplyr::select(poll_id, datetime, user, frage) |>
    dplyr::left_join(options, by = "poll_id") |>
    dplyr::mutate(total_stimmen = dplyr::coalesce(total_stimmen, 0L)) |>
    dplyr::arrange(dplyr::desc(total_stimmen))
  list(total_votings = nrow(polls), most_voting_user = head(dplyr::count(polls, user, sort = TRUE), 1),
       votings = votings)
}

calc_location_stats <- function(chat_df) {
  locations <- dplyr::filter(chat_df, is_user_message, is_location)
  if (!nrow(locations)) return(NULL)
  coords <- stringr::str_match(locations$message, "(?:q=|query=)(-?[0-9.]+),\\s*(-?[0-9.]+)")
  locations$lat <- as.numeric(coords[, 2])
  locations$lon <- as.numeric(coords[, 3])
  locations <- dplyr::filter(locations, !is.na(lat), !is.na(lon), abs(lat) <= 90, abs(lon) <= 180) |>
    dplyr::select(datetime, user, lat, lon)
  radius <- NA_real_
  if (nrow(locations)) {
    rad <- pi / 180
    lat <- locations$lat * rad
    lon <- locations$lon * rad
    a <- sin((lat - mean(lat)) / 2)^2 + cos(lat) * cos(mean(lat)) * sin((lon - mean(lon)) / 2)^2
    radius <- max(6371 * 2 * asin(pmin(1, sqrt(a))))
  }
  list(locations = locations, radius_km = radius, n_locations = nrow(locations))
}

repeated_message_key <- function(message) {
  stringi::stri_trans_casefold(stringi::stri_trans_nfc(message))
}

calc_repeated_messages <- function(chat_df) {
  msgs <- dplyr::filter(chat_df, is_user_message, !is_media_placeholder,
                        !is_deleted_message, !is_voting, !is_location) |>
    dplyr::mutate(message_key = repeated_message_key(message))
  labels <- msgs |> dplyr::distinct(message_key, .keep_all = TRUE) |>
    dplyr::select(message_key, message)
  top <- msgs |> dplyr::count(message_key, sort = TRUE) |> dplyr::filter(n > 1) |> head(10) |>
    dplyr::left_join(labels, by = "message_key")
  if (!nrow(top)) return(NULL)
  list(top_repeated = top, most_repeated_user = msgs |>
      dplyr::filter(message_key == top$message_key[1]) |> dplyr::count(user, sort = TRUE) |> head(1))
}

calc_join_stats <- function(chat_df, owner_name = NULL, people = NULL) {
  rows <- dplyr::filter(chat_df, is_system, !is_voice_chat, !is_call)
  if ("is_membership_event" %in% names(rows)) rows <- dplyr::filter(rows, is_membership_event)
  events <- lapply(seq_len(nrow(rows)), function(i) {
    text <- rows$message[i]
    de <- stringr::str_match(text, "^(.*?) hat (.*?) hinzugefügt[.]?$")
    self <- stringr::str_match(text, "^Du hast (.*?) hinzugefügt[.]?$")
    en <- stringr::str_match(text, "^(.*?) added (.*?)[.]?$")
    joined <- stringr::str_detect(text, "ist .*beigetreten|joined (?:using|from|via)")
    by <- who <- NA_character_
    if (!is.na(de[1, 1])) { by <- de[1, 2]; who <- de[1, 3] }
    if (!is.na(self[1, 1])) { by <- "you"; who <- self[1, 2] }
    if (!is.na(en[1, 1])) { by <- en[1, 2]; who <- en[1, 3] }
    if (joined) {
      who <- stringr::str_match(text, "^(.*?) (?:ist .*beigetreten|joined (?:using|from|via).*)")[1, 2]
      by <- NA_character_
    }
    if (is.na(who)) return(NULL)
    names <- stringr::str_split(who, ",\\s*| und | and ")[[1]]
    resolve <- function(x) {
      self_ref <- !is.na(x) & tolower(x) %in% c("you", "du", "dich")
      x[self_ref] <- if (is.null(owner_name)) NA_character_ else owner_name
      if (length(people)) x <- dplyr::recode(x, !!!people)
      x
    }
    tibble::tibble(datetime = rows$datetime[i], user = resolve(names), added_by = resolve(rep(by, length(names))))
  })
  adds <- dplyr::bind_rows(events)
  if (!nrow(adds)) return(NULL)
  adds <- dplyr::filter(adds, !is.na(user), nzchar(user)) |>
    dplyr::arrange(datetime) |> dplyr::distinct(user, datetime, .keep_all = TRUE)
  if (!nrow(adds)) return(NULL)
  timeline <- adds |> dplyr::group_by(user) |>
    dplyr::summarise(join_date = min(datetime), added_by = dplyr::first(added_by), .groups = "drop") |>
    dplyr::arrange(join_date)
  list(timeline = timeline, most_active_adder = adds |>
    dplyr::filter(!is.na(added_by)) |> dplyr::count(added_by, sort = TRUE) |> head(1))
}

calc_new_member_stats <- function(join, start_date = NULL, end_date = NULL, group_created_date = NULL) {
  if (is.null(join) || !nrow(join$timeline)) return(NULL)
  timeline <- join$timeline
  days <- chat_day(timeline$join_date)
  keep <- rep(TRUE, nrow(timeline))
  if (!is.null(start_date)) keep <- keep & days >= chat_day(start_date)
  if (!is.null(end_date)) keep <- keep & days <= chat_day(end_date)
  if (!is.null(group_created_date)) keep <- keep & days > chat_day(group_created_date)
  timeline <- timeline[keep, ]
  if (!nrow(timeline)) return(NULL)
  list(timeline = timeline, most_active_adder = timeline |>
    dplyr::filter(!is.na(added_by)) |> dplyr::count(added_by, sort = TRUE) |> head(1))
}

calc_user_activity <- function(chat_df, join_timeline = NULL,
                               start_date = NULL, end_date = NULL, group_name = NULL,
                               group_created_date = NULL) {
  msgs <- dplyr::filter(chat_df, is_user_message)
  if (is.null(start_date)) start_date <- chat_day(min(msgs$datetime))
  if (is.null(end_date)) end_date <- chat_day(max(msgs$datetime))
  if (!is.null(group_created_date)) start_date <- max(chat_day(start_date), chat_day(group_created_date))
  counts <- dplyr::count(msgs, user, name = "total_messages")
  users <- unique(c(counts$user, join_timeline$user, join_timeline$added_by))
  users <- users[!is.na(users) & nzchar(users)]
  roster <- tibble::tibble(user = users)
  if (!is.null(join_timeline)) roster <- dplyr::left_join(roster, join_timeline, by = "user")
  else roster$join_date <- as.POSIXct(NA)
  # If someone spoke before their first recorded rejoin, count from period start.
  first <- msgs |> dplyr::group_by(user) |>
    dplyr::summarise(first_day = min(chat_day(datetime)), .groups = "drop")
  roster |> dplyr::left_join(first, by = "user") |>
    dplyr::mutate(join_day = chat_day(join_date),
      join_day = if_else_date(is.na(join_day) | (!is.na(first_day) & first_day < join_day),
                              as.Date(start_date), join_day),
      active_days = pmax(1, as.numeric(as.Date(end_date) - pmax(join_day, as.Date(start_date))) + 1)) |>
    dplyr::left_join(counts, by = "user") |>
    dplyr::mutate(total_messages = dplyr::coalesce(total_messages, 0L),
                  messages_per_day = total_messages / active_days) |>
    dplyr::arrange(dplyr::desc(messages_per_day)) |>
    dplyr::select(user, total_messages, messages_per_day, active_days)
}

if_else_date <- function(condition, yes, no) {
  result <- no
  result[condition] <- yes
  result
}

calc_first_message <- function(chat_df) {
  chat_df |> dplyr::filter(is_user_message) |> dplyr::arrange(datetime) |>
    head(1) |> dplyr::select(datetime, user, message)
}
