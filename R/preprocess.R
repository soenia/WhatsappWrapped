# =========================
# PREPROCESS WHATSAPP CHAT (APPLE EXPORT)
# =========================

#' Preprocess WhatsApp chat export (Apple format)
#'
#' @param file_path Path to exported WhatsApp .txt file
#' @param start_date Optional start date (POSIXct or "YYYY-MM-DD")
#' @param end_date Optional end date (POSIXct or "YYYY-MM-DD")
#' @param people Optional named vector for renaming users
#'
#' @return Cleaned tibble with parsed chat data
#' @export

preprocess_chat <- function(
    file_path,
    start_date = NULL,
    end_date = NULL,
    people = NULL
) {
  
  # Load required packages
  requireNamespace("stringr")
  requireNamespace("dplyr")
  requireNamespace("tibble")
  requireNamespace("lubridate")
  requireNamespace("purrr")
  
  # Read raw file
  raw <- readLines(file_path, encoding = "UTF-8", warn = FALSE)
  
  # Apple timestamp format:
  # [12.03.23, 14:22:01] Name: Message
  timestamp_pattern <- "(?=\\[\\d{2}\\.\\d{2}\\.\\d{2}, \\d{2}:\\d{2}:\\d{2}\\])"
  
  messages <- raw |>
    stringr::str_c(collapse = " ") |>
    stringr::str_split(timestamp_pattern) |>
    purrr::pluck(1) |>
    stringr::str_trim() |>
    purrr::discard(~ .x == "")
  
  # Parse structured fields
  chat_df <- tibble::tibble(raw = messages) |>
    dplyr::mutate(
      date = stringr::str_extract(raw, "\\d{2}\\.\\d{2}\\.\\d{2}"),
      time = stringr::str_extract(raw, "\\d{2}:\\d{2}:\\d{2}"),
      user = stringr::str_extract(raw, "(?<=\\] ).+?(?=:)"),
      message = stringr::str_remove(raw, "^\\[.*?\\] .*?: "),
      datetime = lubridate::dmy_hms(paste(date, time))
    ) |>
    dplyr::select(datetime, date, time, user, message)
  
  # Remove invisible characters
  chat_df <- chat_df |>
    dplyr::mutate(
      message = stringr::str_remove_all(message, "\\p{Cf}")
    )
  
  # Optional date filtering
  if (!is.null(start_date)) {
    start_date <- lubridate::as_datetime(start_date)
    chat_df <- dplyr::filter(chat_df, datetime >= start_date)
  }
  
  if (!is.null(end_date)) {
    end_date <- lubridate::as_datetime(end_date)
    chat_df <- dplyr::filter(chat_df, datetime <= end_date)
  }
  
  # Message classification
  chat_df <- chat_df |>
    dplyr::mutate(
      
      is_voice_chat = stringr::str_detect(
        message,
        stringr::regex("^👋 .* wollte reden", ignore_case = TRUE)
      ),
      
      is_system = stringr::str_detect(
        message,
        stringr::regex(
          paste(
            "Ende-zu-Ende-verschlüsselt",
            "hat .* hinzugefügt",
            "Du hast .* hinzugefügt",
            "hat die Gruppe",
            "wurde hinzugefügt",
            "Gruppenbeschreibung",
            "hat den Gruppennamen",
            "Gruppenname.*geändert",
            "Gruppenbild.*geändert",
            "hat .* entfernt",
            "hat eine Beitrittsanfrage gestellt.",
            "ist über einen Gruppenlink beigetreten.",
            "ist von der Community aus beigetreten.",
            "hat eine neue Telefonnummer.",
            "ist über deine Einladung beigetreten.",
            sep = "|"
          ),
          ignore_case = TRUE
        )
      ) | is_voice_chat,
      
      is_media_placeholder = stringr::str_detect(
        message,
        stringr::regex(
          paste(
            "Bild weggelassen",
            "Video weggelassen",
            "GIF weggelassen",
            "Audio weggelassen",
            "Sticker weggelassen",
            "Dokument weggelassen",
            sep = "|"
          ),
          ignore_case = TRUE
        )
      ),
      
      is_deleted_message = stringr::str_detect(
        message,
        stringr::regex(
          paste(
            "Diese Nachricht wurde gelöscht",
            "Du hast diese Nachricht als Admin gelöscht.",
            "Diese Nachricht wurde von Admin .* gelöscht.",
            sep = "|"
          ),
          ignore_case = TRUE
        )
      ),
      
      is_voting = stringr::str_detect(message, "ABSTIMMUNG:"),
      is_location = stringr::str_detect(message, "Standort:"),
      
      is_user_message = !is_system & !is.na(user)
    )
  
  # Optional user renaming
  if (!is.null(people)) {
    chat_df <- chat_df |>
      dplyr::mutate(user = dplyr::recode(user, !!!people))
  }
  
  # delete empty messages (caused when multiple media are sent in a row)
  chat_df <- chat_df |>
    dplyr::filter(message != "")
  
  return(chat_df)
}
