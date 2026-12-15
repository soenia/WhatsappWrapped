# =========================
# CREATE PLOTS
# =========================

default_colors <- list(
  background_light = "#f9f7f0",
  background_dark  = "#404040",
  primary1         = "#72be54",
  primary2         = "#c4db6d",
  secondary1       = "#9042bb",
  secondary2       = "#d9d9d9",
  tertiary1        = "#9a87ab",
  dark             = "#0f0f1a"
)

plot_weekday_activity <- function(stats, colors = default_colors) {
  
  df <- stats$activity$weekday
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  ggplot2::ggplot(df, ggplot2::aes(weekday, n)) +
    ggplot2::geom_col(fill = colors$primary1) +
    ggplot2::labs(x = NULL, y = "Messages") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = colors$background_light, color = NA),
      plot.background  = ggplot2::element_rect(fill = colors$background_light, color = NA),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank()
    )
}

plot_hour_activity <- function(stats, colors = default_colors) {
  
  df <- stats$activity$hour
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  ggplot2::ggplot(df, ggplot2::aes(hour, n)) +
    ggplot2::geom_line(color = colors$primary1, linewidth = 1) +
    ggplot2::geom_point(color = colors$primary1, size = 2.5) +
    ggplot2::scale_x_continuous(breaks = seq(0, 24, 2)) +
    ggplot2::labs(x = "Hour", y = "Messages") +
    ggplot2::theme_minimal()
}

plot_weekly_activity <- function(stats,
                                 start_date = NULL,
                                 end_date = NULL,
                                 colors = default_colors) {
  
  df <- stats$activity$weekly
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  p <- ggplot2::ggplot(df, ggplot2::aes(as.Date(week), n)) +
    ggplot2::geom_col(fill = colors$secondary1) +
    ggplot2::labs(x = NULL, y = "Messages") +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colors$background_light, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$background_light, color = NA))
  
  if (!is.null(start_date) & !is.null(end_date)) {
    p <- p +
      ggplot2::scale_x_date(
        limits = as.Date(c(start_date, end_date)),
        date_breaks = "1 month",
        date_labels = "%b"
      )
  }
  
  p
}

plot_heatmap_activity <- function(stats, colors = default_colors) {
  
  df <- stats$activity$heatmap
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  df$time_block <- factor(df$time_block,
                          levels = c("Early Morning", "Morning", "Afternoon", "Evening", "Late Night"))
  
  ggplot2::ggplot(df,
                  ggplot2::aes(
                    x = time_block,
                    y = factor(weekday, levels = rev(levels(weekday))),
                    fill = n
                  )) +
    ggplot2::geom_tile(color = colors$background_dark) +
    ggplot2::scale_fill_gradientn(colors = rev(c(colors$primary1, colors$primary2, colors$background_light))) +
    ggplot2::labs(x = NULL, y = NULL, fill = "Messages") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
          panel.background = ggplot2::element_rect(fill = colors$background_dark, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$background_dark, color = NA),
          axis.text = ggplot2::element_text(color = "white", size = 10),
          legend.text = ggplot2::element_text(color = "white"),
          legend.title = ggplot2::element_text(color = "white"),
          legend.position = "bottom")
}

plot_user_activity <- function(stats, colors = default_colors) {
  
  df <- stats$user_activity |>
    dplyr::filter(total_messages > 0)
  
  # if there are more then 25 users, we take the top 10 by total messages
  if (nrow(df) > 25) {
    df <- df |> 
      dplyr::arrange(desc(total_messages)) |> 
      dplyr::slice_head(n = 10)
  }
  
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  ggplot2::ggplot(df,
                  ggplot2::aes(
                    x = reorder(user, messages_per_day),
                    y = messages_per_day,
                    fill = total_messages
                  )) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_gradient(
      low = colors$background_light,
      high = colors$background_dark
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = NULL, x = NULL, y = "messages per day", fill = "Total Messages") +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colors$primary1, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$primary1, color = NA),
          legend.position = "bottom",
          panel.grid.major.y = ggplot2::element_blank(),
          panel.grid.minor.y = ggplot2::element_blank())
}

plot_top_emojis <- function(stats, colors = default_colors) {
  
  df <- stats$emoji$top10
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  df <- df |> 
    dplyr::arrange(desc(n)) |> 
    dplyr::mutate(
      emoji = factor(emoji, levels = emoji)
    )
  
  ggplot2::ggplot(df,
                  ggplot2::aes(x = "", y = n, fill = emoji)) +
    ggplot2::geom_col(width = 1) +
    ggplot2::geom_text(
      ggplot2::aes(label = emoji),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 8
    ) +
    ggplot2::coord_polar("y") +
    ggplot2::theme_void() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::scale_fill_manual(values = c(colors$primary1, colors$tertiary1, colors$secondary1, colors$secondary2, colors$background_light, colors$background_dark, colors$primary1, colors$secondary1, colors$secondary2, colors$tertiary1)) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colors$primary2, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$primary2, color = NA))
}

plot_media_distribution <- function(stats, colors = default_colors) {
  
  df <- stats$media
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  ggplot2::ggplot(df,
                  ggplot2::aes(x = 2, y = n, fill = media_type)) +
    ggplot2::geom_col(width = 1, color = "white") +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::xlim(0.5, 2.5) +
    ggplot2::theme_void() +
    ggplot2::scale_fill_manual(values = c(colors$primary1, colors$primary2, colors$secondary1, colors$secondary2, colors$tertiary1, colors$background_dark)) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colors$background_light, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$background_light, color = NA)) +
    ggplot2::labs(fill = "Media type")
}

plot_join_timeline <- function(stats, colors = default_colors) {
  
  df <- stats$join$timeline
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = join_date,
                 y = reorder(user, join_date))
  ) +
    ggplot2::geom_point(size = 4, color = colors$primary2) +
    ggplot2::geom_text(
      ggplot2::aes(label = paste("by", added_by)),
      nudge_y = 0.2,
      size = 3
    ) +
    ggplot2::theme_minimal()
}

plot_locations <- function(stats, colors = default_colors) {
  
  df <- stats$locations$locations
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  sf_obj <- sf::st_as_sf(
    df,
    coords = c("lon", "lat"),
    crs = 4326
  )
  
  ggplot2::ggplot(sf_obj) +
    ggspatial::annotation_map_tile("cartolight") +
    ggplot2::geom_sf(size = 3, fill = colors$secondary1, shape = 25, alpha = 0.5) +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = colors$background_light, color = NA),
          plot.background = ggplot2::element_rect(fill = colors$background_light, color = NA))
}
