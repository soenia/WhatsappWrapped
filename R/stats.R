# =========================
# CALCULATE CHAT STATISTICS
# =========================

#' Calculate all WhatsApp Wrapped statistics
#'
#' @param chat_df Preprocessed chat dataframe
#' @param start_date Optional start date
#' @param end_date Optional end date
#' @param owner_name Optional owner name (for join logic)
#' @param group_name Optional group name (for activity filtering)
#' @param people Optional named vector for recoding users
#'
#' @return Named list containing all statistics
#' @export

calculate_all_stats <- function(chat_df,
                                start_date = NULL,
                                end_date = NULL,
                                owner_name = NULL,
                                group_name = NULL,
                                people = NULL) {
  
  requireNamespace("dplyr")
  requireNamespace("stringr")
  requireNamespace("lubridate")
  requireNamespace("tidyr")
  requireNamespace("stringi")
  requireNamespace("sf")
  
  stopifnot(!is.null(owner_name))
  stopifnot(!is.null(group_name))
  
  checks <- check_available_analyses(
    chat_df,
    start_date = start_date,
    end_date = end_date
  )
  
  kpis <- if (checks$has_user_messages)
    calc_kpis(chat_df) else NULL
  
  activity <- if (checks$has_user_messages)
    calc_time_activity(chat_df) else NULL
  
  gaps <- if (checks$has_longest_gap || checks$has_daily_streak)
    calc_gaps_and_streaks(chat_df) else NULL
  
  voice <- if (checks$has_voice_chats && checks$is_group_chat)
    calc_voice_stats(chat_df) else NULL
  
  emoji <- if (checks$has_emojis)
    calc_emoji_stats(chat_df) else NULL
  
  media <- if (checks$has_media || checks$has_pictures)
    calc_media_stats(chat_df) else NULL
  
  voting <- if (checks$has_votings)
    calc_voting_stats(chat_df) else NULL
  
  locations <- if (checks$has_locations)
    calc_location_stats(chat_df) else NULL
  
  repeated <- if (checks$has_repeated_messages)
    calc_repeated_messages(chat_df) else NULL
  
  join <- if (checks$has_join_events && checks$is_group_chat)
    calc_join_stats(chat_df, owner_name, people) else NULL
  
  first_message <- if (checks$has_user_messages)
    calc_first_message(chat_df) else NULL
  
  user_activity <- NULL
  
  if (checks$can_calculate_activity_per_person) {
    
    join_timeline <- if (!is.null(join)) join$timeline else NULL
    
    user_activity <- calc_user_activity(
      chat_df,
      join_timeline = join_timeline,
      start_date = start_date,
      end_date = end_date,
      group_name = group_name
    )
  }
  
  list(
    kpis = kpis,
    activity = activity,
    gaps = gaps,
    voice = voice,
    emoji = emoji,
    join = join,
    media = media,
    voting = voting,
    locations = locations,
    repeated = repeated,
    user_activity = user_activity,
    first_message = first_message
  )
}

calc_kpis <- function(chat_df) {
  
  user_msgs <- dplyr::filter(chat_df, is_user_message)
  
  list(
    total_messages = nrow(user_msgs),
    
    most_messages_user =
      user_msgs |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 5),
    
    total_links =
      sum(stringr::str_detect(chat_df$message, "http[s]?://")),
    
    total_deleted =
      sum(chat_df$is_deleted_message, na.rm = TRUE),
    
    total_media =
      sum(chat_df$is_media_placeholder, na.rm = TRUE),
    
    total_photos = 
      sum(stringr::str_detect(chat_df$message, "Bild weggelassen"), na.rm = TRUE),
    
    most_photos_user =
      chat_df |>
      dplyr::filter(stringr::str_detect(message, "Bild weggelassen")) |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 5),
    
    most_links_user =
      chat_df |>
      dplyr::filter(stringr::str_detect(message, "http[s]?://")) |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 1)
  )
}

calc_time_activity <- function(chat_df) {
  
  user_msgs <- dplyr::filter(chat_df, is_user_message)
  
  monthly_tbl <- user_msgs |>
    dplyr::mutate(
      month = lubridate::floor_date(datetime, "month")
    ) |>
    dplyr::count(month, name = "n") |>
    dplyr::arrange(dplyr::desc(n))
  
  top_month <- monthly_tbl |>
    dplyr::slice(1)
  
  avg_other_months <- if (nrow(monthly_tbl) > 1) {
    monthly_tbl |>
      dplyr::slice(-1) |>
      dplyr::summarise(avg = mean(n)) |>
      dplyr::pull(avg)
  } else {
    NA_real_
  }
  
  list(
    
    weekday =
      user_msgs |>
      dplyr::mutate(
        weekday = lubridate::wday(datetime, label = TRUE, week_start = 1)
      ) |>
      dplyr::count(weekday, sort = TRUE),
    
    hour =
      user_msgs |>
      dplyr::mutate(hour = lubridate::hour(datetime)) |>
      dplyr::count(hour, sort = TRUE),
    
    days = 
      user_msgs |>
      dplyr::mutate(day = as.Date(datetime)) |>
      dplyr::count(day, sort = TRUE),
    
    weekly =
      user_msgs |>
      dplyr::mutate(
        week = lubridate::floor_date(datetime, "week")
      ) |>
      dplyr::count(week),
    
    monthly = monthly_tbl,
    
    top_month = list(
      month = top_month$month,
      n_messages = top_month$n,
      avg_other_months = avg_other_months
    ),
    
    heatmap = 
      user_msgs |>
      dplyr::mutate(
        weekday = lubridate::wday(datetime, label = TRUE, week_start = 1),
        hour = lubridate::hour(datetime),
        time_block = dplyr::case_when(
          hour >= 0 & hour <= 5 ~ "Early Morning",
          hour >= 6 & hour <= 11 ~ "Morning",
          hour >= 12 & hour <= 17 ~ "Afternoon",
          hour >= 18 & hour <= 21 ~ "Evening",
          hour >= 22 & hour <= 23 ~ "Late Night"
        )
      ) |>
      dplyr::count(weekday, time_block)
  )
}

calc_gaps_and_streaks <- function(chat_df) {
  
  msgs <- chat_df |>
    dplyr::filter(is_user_message) |>
    dplyr::arrange(datetime)
  
  if (nrow(msgs) < 2) return(NULL)

  gaps <- msgs |>
    dplyr::mutate(
      prev_time = dplyr::lag(datetime),
      gap_seconds = as.numeric(difftime(datetime, prev_time, units = "secs"))
    ) |>
    dplyr::filter(!is.na(gap_seconds))
  
  longest_gap <- gaps |>
    dplyr::slice_max(gap_seconds, n = 1)
  
  longest_gap <- dplyr::tibble(
    gap_start   = longest_gap$prev_time,
    gap_end     = longest_gap$datetime,
    gap_seconds = longest_gap$gap_seconds,
    days        = gap_seconds %/% 86400,
    hours       = (gap_seconds %% 86400) %/% 3600
  )
  
  daily <- msgs |>
    dplyr::mutate(day = as.Date(datetime)) |>
    dplyr::count(day)
  
  daily_streaks <- daily |>
    dplyr::mutate(
      gap = as.integer(day - dplyr::lag(day)),
      new_streak = ifelse(is.na(gap) | gap > 1, 1L, 0L),
      streak_id = cumsum(new_streak)
    ) |>
    dplyr::group_by(streak_id) |>
    dplyr::summarise(
      start = min(day),
      end = max(day),
      length = dplyr::n(),
      .groups = "drop"
    )
  
  longest_streak <- daily_streaks |>
    dplyr::slice_max(length, n = 1)
  
  list(
    longest_gap = longest_gap,
    longest_streak = longest_streak
  )
}

calc_voice_stats <- function(chat_df) {
  
  voice <- dplyr::filter(chat_df, is_voice_chat)
  
  if (nrow(voice) == 0) return(NULL)
  
  voice <- voice |>
    dplyr::mutate(
      hours = as.numeric(stringr::str_extract(message, "\\d+(?=\\s*Std)")),
      minutes = as.numeric(stringr::str_extract(message, "\\d+(?=\\s*Min)")),
      seconds = as.numeric(stringr::str_extract(message, "\\d+(?=\\s*Sek)")),
      duration_minutes =
        dplyr::coalesce(hours, 0) * 60 +
        dplyr::coalesce(minutes, 0) +
        dplyr::coalesce(seconds, 0) / 60
    )
  
  list(
    total_voice_chats = nrow(voice),
    total_minutes = sum(voice$duration_minutes, na.rm = TRUE),
    longest = voice |>
      dplyr::slice_max(duration_minutes, n = 1) |>
      dplyr::select(user, datetime, duration_minutes),
    most_active_starter = voice |>
      dplyr::count(user) |>
      dplyr::arrange(desc(n)) |>
      dplyr::slice_head(n = 1)
  )
}

calc_emoji_stats <- function(chat_df) {
  
  user_msgs <- dplyr::filter(chat_df, is_user_message)
  
  emoji_pattern <- "\\p{Extended_Pictographic}"
  
  emoji_df <- user_msgs |>
    dplyr::mutate(
      emoji = stringi::stri_extract_all_regex(message, emoji_pattern)
    ) |>
    tidyr::unnest(emoji) |>
    dplyr::filter(!is.na(emoji))
  
  if (nrow(emoji_df) == 0) return(NULL)
  
  top10 <- emoji_df |>
    dplyr::count(emoji, sort = TRUE) |>
    dplyr::slice_head(n = 10)
  
  list(
    total = nrow(emoji_df),
    distinct = dplyr::n_distinct(emoji_df$emoji),
    top10 = top10,
    most_emoji_user = 
      emoji_df |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 5),
    top_emoji_user = 
      emoji_df |>
      dplyr::filter(emoji == top10$emoji[1]) |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 1)
  )
}

calc_media_stats <- function(chat_df) {
  
  media <- dplyr::filter(chat_df, is_media_placeholder)
  
  if (nrow(media) == 0) return(NULL)
  
  media |>
    dplyr::mutate(
      message = stringr::str_trim(message),
      media_type =
        stringr::str_match(message, "\\b([^\\s]+)\\s+weggelassen$")[,2]
    ) |>
    dplyr::count(media_type, sort = TRUE)
}

calc_voting_stats <- function(chat_df) {
  
  votings <- dplyr::filter(chat_df, is_voting) 
  
  if (nrow(votings) == 0) return(NULL)
  
  votings <- votings |>
    dplyr::mutate(
      frage = stringr::str_trim(stringr::str_extract(message, "(?<=ABSTIMMUNG:).*?(?=OPTION:)"))
    ) |>
    tidyr::separate_rows(message, sep = "OPTION:") |>
    dplyr::filter(stringr::str_detect(message, "\\(")) |>
    dplyr::mutate(
      option = stringr::str_trim(stringr::str_extract(message, ".*(?=\\()")),
      stimmen = as.integer(stringr::str_match(message, "\\((\\d+)\\s*Stimme[n]?\\)")[,2]), 
      stimmen = tidyr::replace_na(stimmen, 0)
    ) |>
    dplyr::select(datetime, user, frage, option, stimmen) |>
    dplyr::group_by(frage, user, datetime) |>
    dplyr::summarise(total_stimmen = sum(stimmen), .groups = "drop") |>
    dplyr::arrange(desc(total_stimmen))
  
  most_voting_user <- votings |>
    dplyr::count(user, sort = TRUE) |>
    dplyr::slice_head(n = 1)
  
  list(
    total_votings = nrow(votings),
    most_voting_user = most_voting_user,
    votings = votings
    )
}

calc_location_stats <- function(chat_df) {
  
  locations <- chat_df |>
    dplyr::filter(is_location) |>
    dplyr::mutate(
      coords = stringr::str_extract(message, "(?<=q=)[0-9.]+,[0-9.]+")
    ) |>
    tidyr::separate(
      coords,
      into = c("lat", "lon"),
      sep = ",",
      convert = TRUE
    ) |>
    dplyr::select(datetime, user, lat, lon)
  
  if (nrow(locations) == 0) return(NULL)
  
  locations_sf <- sf::st_as_sf(
    locations,
    coords = c("lon", "lat"),
    crs = 4326
  )
  
  # Transform to metric projection
  pts_m <- sf::st_transform(locations_sf, 3857)
  
  mean_lat <- mean(locations$lat, na.rm = TRUE)
  mean_lon <- mean(locations$lon, na.rm = TRUE)
  
  mean_point <- sf::st_sfc(
    sf::st_point(c(mean_lon, mean_lat)),
    crs = 4326
  ) |>
    sf::st_transform(3857)
  
  radius <- max(sf::st_distance(pts_m, mean_point))
  radius_km <- as.numeric(radius) / 1000
  
  list(
    locations = locations,
    radius_km = radius_km,
    n_locations = nrow(locations)
  )
}

calc_repeated_messages <- function(chat_df) {
  
  top_repeated <- chat_df |>
    dplyr::filter(is_user_message,
                  !is_media_placeholder,
                  !is_deleted_message) |>
    dplyr::count(message, sort = TRUE) |>
    dplyr::filter(n > 1) |>
    dplyr::slice_head(n = 10)
  
  list(
    top_repeated = top_repeated,
    most_repeated_user = chat_df |>
      dplyr::filter(is_user_message,
                    !is_media_placeholder,
                    !is_deleted_message,
                    message == top_repeated$message[1]) |>
      dplyr::count(user, sort = TRUE) |>
      dplyr::slice_head(n = 1)
  )
}

calc_join_stats <- function(chat_df,
                            owner_name = NULL,
                            people = NULL) {
  
  adds_raw <- chat_df |>
    dplyr::filter(stringr::str_detect(message, "hinzugefügt"))
  
  if (nrow(adds_raw) == 0) return(NULL)
  
  adds <- adds_raw |>
    dplyr::mutate(
      
      by_person_raw = dplyr::case_when(
        stringr::str_detect(message, "^Du hast ") &
          !is.null(owner_name) ~ owner_name,
        
        stringr::str_detect(message, "^Du hast ") &
          is.null(owner_name) ~ NA_character_,
        
        TRUE ~ stringr::str_extract(message, "^.*?(?= hat )")
      ),
      
      added_raw = dplyr::case_when(
        stringr::str_detect(message, "^Du hast ") ~
          stringr::str_extract(message,
                               "(?<=Du hast ).*(?= hinzugefügt)"),
        
        TRUE ~ stringr::str_extract(message,
                                    "(?<= hat ).*(?= hinzugefügt)")
      )
    ) |>
    dplyr::select(datetime, by_person_raw, added_raw) |>
    dplyr::mutate(
      added_raw = stringr::str_split(added_raw, " und ")
    ) |>
    tidyr::unnest(added_raw)
  
  # Apply recoding if provided
  if (!is.null(people)) {
    adds <- adds |>
      dplyr::mutate(
        added = dplyr::recode(added_raw, !!!people),
        added_by = dplyr::recode(by_person_raw, !!!people)
      )
  } else {
    adds <- adds |>
      dplyr::mutate(
        added = added_raw,
        added_by = by_person_raw
      )
  }
  
  join_timeline <- adds |>
    dplyr::group_by(added) |>
    dplyr::summarise(
      join_date = min(datetime),
      added_by = dplyr::first(added_by),
      .groups = "drop"
    ) |>
    dplyr::rename(user = added) |>
    dplyr::arrange(join_date)
  
  most_active_adder <- adds |>
    dplyr::count(added_by, sort = TRUE) |>
    dplyr::slice_head(n = 1)
  
  list(
    timeline = join_timeline,
    most_active_adder = most_active_adder
  )
}

calc_user_activity <- function(chat_df,
                               join_timeline = NULL,
                               start_date = NULL,
                               end_date = NULL,
                               group_name) {
  
  chat_type <- if (dplyr::n_distinct(chat_df$user) == 2) "private" else "group"
  
  if (is.null(start_date))
    start_date <- min(chat_df$datetime)
  
  if (is.null(end_date))
    end_date <- max(chat_df$datetime)
  
  msg_counts <- chat_df |>
    dplyr::filter(is_user_message) |>
    dplyr::count(user, name = "total_messages")
  
  all_people <- tibble::tibble(user = unique(chat_df$user))
  
  if (!is.null(join_timeline)) {
    
    join_full <- all_people |>
      dplyr::left_join(join_timeline, by = "user") |>
      dplyr::mutate(
        join_date = tidyr::replace_na(join_date, start_date)
      )
    
  } else {
    
    join_full <- all_people |>
      dplyr::mutate(join_date = start_date)
  }
  
  activity_per_person <- join_full |>
    dplyr::left_join(msg_counts, by = "user") |>
    dplyr::mutate(total_messages = tidyr::replace_na(total_messages, 0),
                  active_days = as.numeric(
                    difftime(end_date, join_date, units = "days")
                  ) + 1,
                  messages_per_day = total_messages / active_days) 
  
  # if it's a group chat, exclude the group name from the activity ranking
  if (chat_type == "group" && !is.null(group_name)) {
    activity_per_person <- activity_per_person |>
      dplyr::filter(user != group_name)
  }
  
  activity_per_person <- activity_per_person |>
    dplyr::arrange(desc(messages_per_day)) |>
    dplyr::select(user, total_messages, messages_per_day)
  
  return(activity_per_person)
}

calc_first_message <- function(chat_df) {
  first_msg <- chat_df |>
    dplyr::filter(is_user_message) |>
    dplyr::slice_head(n = 1) |>
    dplyr::select(datetime, user, message)
  return(first_msg)
}
