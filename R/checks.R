# =========================
# CHECK AVAILABLE ANALYSES
# =========================

#' Check which analyses can be performed
#'
#' @param chat_df Preprocessed chat dataframe
#' @param start_date Optional start date
#' @param end_date Optional end date
#'
#' @return Named list of logical flags
#' @export

check_available_analyses <- function(chat_df,
                                     start_date = NULL,
                                     end_date = NULL) {
  
  requireNamespace("dplyr")
  requireNamespace("stringr")
  requireNamespace("lubridate")
  
  user_msgs <- chat_df |>
    dplyr::filter(is_user_message)
  
  n_user_msgs <- nrow(user_msgs)
  
  distinct_days <- user_msgs |>
    dplyr::mutate(day = as.Date(datetime)) |>
    dplyr::pull(day) |>
    unique() |>
    length()
  
  distinct_weeks <- user_msgs |>
    dplyr::mutate(week = lubridate::floor_date(datetime, "week")) |>
    dplyr::pull(week) |>
    unique() |>
    length()
  
  list(
    # ----------------
    # Group vs. private chat
    # ----------------
    is_group_chat = dplyr::n_distinct(chat_df$user) > 2,
    
    
    # ----------------
    # Base activity
    # ----------------
    has_user_messages = n_user_msgs > 0,
    multiple_users = dplyr::n_distinct(user_msgs$user) > 1,
    
    # ----------------
    # Content-based
    # ----------------
    has_links = any(stringr::str_detect(chat_df$message, "http[s]?://")),
    has_deleted_messages = any(chat_df$is_deleted_message, na.rm = TRUE),
    has_media = any(chat_df$is_media_placeholder, na.rm = TRUE),
    has_pictures = any(stringr::str_detect(chat_df$message, "Bild weggelassen")),
    has_votings = any(chat_df$is_voting, na.rm = TRUE),
    has_locations = any(chat_df$is_location, na.rm = TRUE),
    has_voice_chats = any(chat_df$is_voice_chat, na.rm = TRUE),
    
    # ----------------
    # Emoji
    # ----------------
    has_emojis = any(stringr::str_detect(
      user_msgs$message,
      "\\p{Extended_Pictographic}"
    )),
    
    # ----------------
    # Time-based
    # ----------------
    has_weekday_activity = n_user_msgs > 0,
    has_hour_activity = n_user_msgs > 0,
    has_weekly_activity = distinct_weeks >= 2,
    has_longest_gap = n_user_msgs >= 2,
    has_daily_streak = distinct_days >= 2,
    
    # ----------------
    # Join timeline
    # ----------------
    has_join_events = any(stringr::str_detect(
      chat_df$message,
      "hinzugefügt"
    )),
    
    # ----------------
    # User activity per day
    # ----------------
    can_calculate_activity_per_person =
      # !is.null(start_date) &
      # !is.null(end_date) &
      n_user_msgs > 0,
    
    # ----------------
    # Repeated messages
    # ----------------
    has_repeated_messages =
      user_msgs |>
      dplyr::count(message) |>
      dplyr::filter(n > 1) |>
      nrow() > 0
  )
}
