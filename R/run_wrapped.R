# Ask for missing configuration in the R console; scripts can set ask = FALSE.
# Missing dependencies are installed before any chat data is processed.
wrapped_package_library <- function() {
  libraries <- .libPaths()
  writable <- libraries[file.access(libraries, 2L) == 0L]
  if (length(writable)) return(writable[1])

  # A fresh R installation may expose only a read-only system library.
  personal <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]]
  personal <- personal[nzchar(personal)]
  if (!length(personal)) stop("No writable R library. Set R_LIBS_USER to a writable directory.", call. = FALSE)
  library <- path.expand(personal[1])
  if (!dir.exists(library)) dir.create(library, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(library) || file.access(library, 2L) != 0L) {
    stop("Cannot write to the personal R library: ", library, call. = FALSE)
  }
  .libPaths(c(library, libraries))
  library
}

ensure_wrapped_packages <- function(
    required = c("dplyr", "tidyr", "tibble", "stringr", "lubridate", "stringi", "jsonlite"),
    available = function(package) requireNamespace(package, quietly = TRUE),
    install = utils::install.packages, library = wrapped_package_library) {
  missing <- required[!vapply(required, available, logical(1))]
  if (!length(missing)) return(invisible(character()))

  repos <- getOption("repos")
  if (!length(repos)) repos <- c(CRAN = "https://cloud.r-project.org")
  repos[is.na(repos) | !nzchar(repos) | repos == "@CRAN@"] <- "https://cloud.r-project.org"
  message("Installing missing R packages: ", paste(missing, collapse = ", "))
  error <- tryCatch({
    install(pkgs = missing, lib = library(), repos = repos, dependencies = NA)
    NULL
  }, error = function(e) e)

  remaining <- required[!vapply(required, available, logical(1))]
  if (length(remaining)) {
    stop("Required R packages are still unavailable: ", paste(remaining, collapse = ", "),
      ". Check your internet connection, package repositories and R library permissions, then retry.",
      if (!is.null(error)) paste0("\n", conditionMessage(error)) else "", call. = FALSE)
  }
  invisible(missing)
}

run_wrapped <- function(input_file = NULL, owner_name = NULL, group_name = NULL,
                        start_date = NULL, end_date = NULL, people = NULL,
                        language = "en", date_order = c("dmy", "mdy", "ymd"),
                        tz = "UTC", output_file = "output/wrapped.html",
                        title_emoji = "💬", group_created_date = NULL,
                        ask = interactive(),
                        download_assets = getOption("wrapped.download_assets", TRUE),
                        map_provider = c("auto", "cartolight", "opentopomap")) {
  language <- match.arg(language, c("en", "de"))
  date_order <- match.arg(date_order)
  map_provider <- match.arg(map_provider)
  if (!is.logical(download_assets) || length(download_assets) != 1L || is.na(download_assets)) stop("download_assets must be TRUE or FALSE.")
  if (!is.logical(ask) || length(ask) != 1L || is.na(ask)) stop("ask must be TRUE or FALSE.")
  if (ask && !interactive()) stop("Interactive configuration requires an R console (e.g. RStudio). Use ask = FALSE in Rscript.")
  if (is.null(input_file)) {
    if (!ask) stop("Provide input_file, or run run_wrapped() in an interactive R console.")
    input_file <- trimws(readline(if (language == "de") "Pfad zum WhatsApp-Export (.txt): " else "WhatsApp export path (.txt): "))
    input_file <- sub('^"(.*)"$', "\\1", input_file)
    if (!nzchar(input_file)) stop("No input file selected.")
  }
  ensure_wrapped_packages()
  if (!is.null(start_date) && !is.null(end_date) &&
      chat_date_bound(start_date, tz) > chat_date_bound(end_date, tz)) stop("start_date must be before end_date.")
  history <- preprocess_chat(input_file, date_order = date_order, tz = tz)
  if (!any(history$is_user_message)) stop("No user messages in this export.", call. = FALSE)
  if (is.null(group_created_date)) group_created_date <- infer_group_created_date(history)
  if (ask) {
    selected <- prompt_wrapped_config(history, input_file, start_date, end_date,
      group_name, owner_name, people, group_created_date, language, tz)
    start_date <- selected$start_date
    end_date <- selected$end_date
    group_name <- selected$group_name
    owner_name <- selected$owner_name
    people <- selected$people
  }
  history <- rename_chat_users(history, people)
  if (!is.null(group_created_date)) {
    group_created_date <- as.Date(chat_date_bound(group_created_date, tz), tz = tz)
    if (any(chat_day(history$datetime[history$is_user_message]) < group_created_date)) {
      stop("Messages precede group_created_date. Check the creation date and export timestamps.")
    }
  }
  requested_start_date <- start_date
  if (!is.null(group_created_date) &&
      (is.null(start_date) || chat_date_bound(start_date, tz) < chat_date_bound(group_created_date, tz))) {
    start_date <- group_created_date
  }
  chat_df <- filter_chat_period(history, start_date, end_date, tz)
  if (!any(chat_df$is_user_message)) stop("No user messages in the selected period.", call. = FALSE)
  rename_one <- function(x) {
    if (is.null(x) || !length(people) || !x %in% names(people)) x else unname(people[[x]])
  }
  owner_name <- rename_one(owner_name)
  known_users <- unique(c(history$user, rename_wrapped_people(wrapped_participants(history), people)))
  if (!is.null(owner_name) && !owner_name %in% known_users) stop("owner_name not found after renaming.")
  if (is.null(group_name)) group_name <- tools::file_path_sans_ext(basename(input_file))
  period_start <- if (is.null(start_date)) as.Date(min(chat_df$datetime), tz = tz) else as.Date(chat_date_bound(start_date, tz), tz = tz)
  period_end <- if (is.null(end_date)) as.Date(max(chat_df$datetime), tz = tz) else as.Date(chat_date_bound(end_date, tz), tz = tz)
  relevant_history <- filter_chat_period(history, end_date = end_date, tz = tz)
  stats <- calculate_all_stats(chat_df, period_start, period_end, owner_name, group_name, people,
                               history = relevant_history, group_created_date = group_created_date)
  config <- list(owner_name = owner_name, group_name = group_name,
    start_date = period_start, end_date = period_end, people = people,
    language = language, date_order = date_order, tz = tz, title_emoji = title_emoji,
    group_created_date = group_created_date, requested_start_date = requested_start_date,
    analysis_days = as.integer(period_end - period_start) + 1L,
    download_assets = download_assets, map_provider = map_provider)
  stats$config <- config
  output <- if (!is.null(output_file)) generate_poster(stats, output_file, language = language) else NULL
  invisible(list(stats = stats, config = config, chat_df = chat_df, output = output))
}

infer_group_created_date <- function(chat_df) {
  created <- chat_df$is_system & stringr::str_detect(chat_df$message,
    stringr::regex("^(?:.+ created (?:this )?group\\b|(?:Du hast|.+ hat) die Gruppe .+ erstellt[.]?$)", ignore_case = TRUE))
  if (any(created)) min(chat_day(chat_df$datetime[created])) else NULL
}
