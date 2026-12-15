check_available_analyses <- function(chat_df, start_date = NULL, end_date = NULL) {
  msgs <- dplyr::filter(chat_df, is_user_message)
  has <- function(x) any(x, na.rm = TRUE)
  list(is_group_chat = dplyr::n_distinct(msgs$user) > 2,
    has_user_messages = nrow(msgs) > 0, multiple_users = dplyr::n_distinct(msgs$user) > 1,
    has_links = has(stringr::str_detect(msgs$message, "https?://")),
    has_deleted_messages = has(msgs$is_deleted_message),
    has_media = has(msgs$is_media_placeholder), has_pictures = has(msgs$media_type == "photo"),
    has_votings = has(msgs$is_voting), has_locations = has(msgs$is_location),
    has_voice_chats = has(chat_df$is_voice_chat), has_calls = has(chat_df$is_call),
    has_emojis = has(stringr::str_detect(msgs$message, emoji_detection_pattern)),
    has_weekday_activity = nrow(msgs) > 0, has_hour_activity = nrow(msgs) > 0,
    has_weekly_activity = dplyr::n_distinct(as.Date(msgs$datetime)) > 1,
    has_longest_gap = nrow(msgs) >= 2,
    has_daily_streak = nrow(msgs) >= 1,
    has_join_events = has(chat_df$is_system & stringr::str_detect(chat_df$message, "hinzugefügt| added |joined |beigetreten")),
    can_calculate_activity_per_person = nrow(msgs) > 0,
    has_repeated_messages = anyDuplicated(repeated_message_key(msgs$message)) > 0)
}
