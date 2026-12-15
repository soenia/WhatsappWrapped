# HTML/CSS owns page composition. Charts are inline SVG; assets are embedded PNGs.
poster_emoji_node <- function(x, y, emoji, size) {
  art <- poster_art(emoji)
  if (is.null(art)) return(poster_text(x, y, emoji, size))
  sprintf('<image x="%.2f" y="%.2f" width="%s" height="%s" href="%s"><title>%s</title></image>',
    x - size / 2, y - size * .85, size, size, art, poster_escape(emoji))
}

poster_escape <- function(x) {
  x <- as.character(x)
  for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"),
                    c('"', "&quot;"), c("'", "&#39;"))) {
    x <- gsub(pair[1], pair[2], x, fixed = TRUE)
  }
  x
}
poster_svg <- function(body, width = 260, height = 240, title = "") {
  paste0('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ', width, " ", height,
    '" role="img" aria-label="', poster_escape(title), '"><title>',
    poster_escape(title), "</title>", paste(body, collapse = ""), "</svg>")
}
poster_text <- function(x, y, label, size = 10, fill = "currentColor", anchor = "middle", weight = 400) {
  if (any(poster_is_emoji(label))) {
    label <- as.character(label)
    clusters <- stringi::stri_extract_all_regex(label, "\\X")[[1]]
    width <- sum(ifelse(poster_is_emoji(clusters), 1.1, .7)) * size + 8
    left <- x - if (anchor == "middle") width / 2 else if (anchor == "end") width else 0
    align <- if (anchor == "middle") "center" else if (anchor == "end") "right" else "left"
    return(sprintf('<foreignObject x="%.2f" y="%.2f" width="%.2f" height="%.2f" overflow="visible"><div xmlns="http://www.w3.org/1999/xhtml" style="font: %s %spx Arial,sans-serif;line-height:1.2;color:%s;text-align:%s;white-space:nowrap">%s</div></foreignObject>',
      left, y - size, width, size * 1.5, weight, size, fill, align, poster_rich(label)))
  }
  sprintf('<text x="%.2f" y="%.2f" font-size="%s" fill="%s" text-anchor="%s" font-weight="%s">%s</text>',
    x, y, size, fill, anchor, weight, poster_escape(label))
}
poster_short <- function(x, n = 55) stringr::str_trunc(as.character(x), n, ellipsis = "…")

poster_hour_chart <- function(activity, language) {
  d <- activity$hour[order(activity$hour$hour), ]
  x <- 28 + d$hour / 23 * 213
  max_n <- max(1, d$n)
  y <- 201 - d$n / max_n * 169
  body <- character()
  for (f in c(0, .5, 1)) {
    yy <- 201 - f * 169
    body <- c(body, sprintf('<path d="M28 %.2fH245" stroke="#deded7" stroke-width=".6"/>', yy),
              poster_text(23, yy + 3, round(f * max_n), 8, "#777", "end"))
  }
  body <- c(body, sprintf('<polyline points="%s" fill="none" stroke="#72be54" stroke-width="2"/>',
                          paste(sprintf("%.2f,%.2f", x, y), collapse = " ")))
  body <- c(body, sprintf('<circle cx="%.2f" cy="%.2f" r="2.5" fill="#72be54"/>', x, y))
  for (h in c(0, 6, 12, 18, 23)) body <- c(body, poster_text(28 + h / 23 * 213, 218, h, 9, "#555"))
  body <- c(body, poster_text(136, 236, if (language == "de") "Uhrzeit" else "Hour of day", 10, "#555"))
  poster_svg(body, title = if (language == "de") "Nachrichten nach Uhrzeit" else "Messages by hour")
}

poster_heatmap <- function(activity, language) {
  days <- if (language == "de") c("Mo", "Di", "Mi", "Do", "Fr", "Sa", "So") else c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  blocks <- c("Early Morning", "Morning", "Afternoon", "Evening", "Late Night")
  labels <- c("00–05", "06–11", "12–17", "18–21", "22–23")
  d <- activity$heatmap
  palette <- grDevices::colorRampPalette(c("#404040", "#c4db6d", "#72be54"))(101)
  body <- character()
  for (i in seq_len(nrow(d))) {
    col <- match(d$time_block[i], blocks)
    row <- as.integer(d$weekday[i])
    fill <- palette[1 + round(d$n[i] / max(1, d$n) * 100)]
    body <- c(body, sprintf('<rect class="heat-cell" data-count="%s" x="%s" y="%s" width="39" height="24" fill="%s" stroke="#777" stroke-width=".5"><title>%s</title></rect>',
      d$n[i], 40 + (col - 1) * 39, 12 + (row - 1) * 24, fill,
      poster_escape(paste(days[row], labels[col], d$n[i]))))
  }
  for (i in 1:7) body <- c(body, poster_text(33, 28 + (i - 1) * 24, days[i], 10, "#eee", "end"))
  for (i in 1:5) body <- c(body, poster_text(59 + (i - 1) * 39, 197, labels[i], 8, "#eee"))
  body <- c(body, sprintf('<g class="heat-scale" data-min="0" data-max="%s">', max(d$n)))
  for (i in 0:100) body <- c(body, sprintf('<rect x="%.2f" y="216" width="1.2" height="8" fill="%s"/>',
    73 + i * 1.15, if (max(d$n) == 0) palette[1] else palette[i + 1]))
  body <- c(body, '</g>', poster_text(73, 236, "0", 8, "#eee"))
  if (max(d$n) > 0) body <- c(body, poster_text(188, 236, max(d$n), 8, "#eee"))
  poster_svg(body, title = if (language == "de") "Aktivität nach Wochentag und Uhrzeit" else "Activity by weekday and hour")
}

poster_emoji_chart <- function(emoji, language) {
  if (is.null(emoji)) return(poster_svg(poster_text(130, 120, if (language == "de") "Keine Emojis" else "No emojis"), title = "Emoji"))
  top <- emoji$top10 |> dplyr::filter(n > 0) |> dplyr::arrange(dplyr::desc(n)) |> head(10)
  if (!nrow(top)) return(poster_svg(poster_text(130, 120, if (language == "de") "Keine Emojis" else "No emojis"), title = "Emoji"))
  n <- top$n
  labels <- top$emoji
  colors <- c("#f9f7f0", "#404040", "#72be54", "#9042bb", "#d9d9d9", "#9a87ab", "#a9c361", "#647c43", "#bfa3cd", "#edf1d3")
  angles <- c(0, cumsum(n / sum(n) * 2 * pi)) - pi / 2
  body <- character()
  for (i in seq_along(n)) {
    a <- angles[i]; b <- angles[i + 1]
    if (length(n) == 1) {
      body <- c(body, sprintf('<circle class="emoji-segment" data-count="%s" cx="130" cy="115" r="104" fill="#f9f7f0"/>', n[i]))
    } else {
      body <- c(body, sprintf('<path class="emoji-segment" data-count="%s" d="M130 115 L%.3f %.3f A104 104 0 %d 1 %.3f %.3f Z" fill="%s" stroke="#c4db6d" stroke-width="1"><title>%s</title></path>',
        n[i], 130 + cos(a) * 104, 115 + sin(a) * 104, as.integer(b - a > pi),
        130 + cos(b) * 104, 115 + sin(b) * 104, colors[i],
        poster_escape(paste(labels[i], n[i]))))
    }
    mid <- (a + b) / 2
    size <- min(30, max(16, (b - a) * 82 * .82))
    body <- c(body, poster_emoji_node(130 + cos(mid) * 82, 123 + sin(mid) * 82, labels[i], size))
  }
  body <- c(body, poster_text(130, 237, paste("Top", nrow(top), if (language == "de") "Emojis" else "emojis"), 9, "#303030"))
  poster_svg(body, title = if (language == "de") "Häufigste Emojis" else "Most used emojis")
}

poster_media_chart <- function(media, language) {
  if (is.null(media) || !nrow(media) || !any(media$n > 0)) {
    return(poster_svg(poster_text(130, 110, if (language == "de") "Keine Medien" else "No media", 13),
      260, 230, if (language == "de") "Medienverteilung" else "Media distribution"))
  }
  d <- dplyr::filter(media, n > 0)
  labels <- if (language == "de") c(photo = "Fotos", video = "Videos", gif = "GIFs", audio = "Audio",
    sticker = "Sticker", document = "Dokumente", other = "Sonstige") else
    c(photo = "Photos", video = "Videos", gif = "GIFs", audio = "Audio", sticker = "Stickers", document = "Documents", other = "Other")
  palette <- c(photo = "#f9f7f0", video = "#9042bb", gif = "#d9d9d9", audio = "#9a87ab",
    sticker = "#c4db6d", document = "#404040", other = "#245f46")
  angles <- c(0, cumsum(d$n / sum(d$n) * 2 * pi)) - pi / 2
  body <- character()
  for (i in seq_len(nrow(d))) {
    a <- angles[i]; b <- angles[i + 1]; type <- d$media_type[i]
    if (nrow(d) == 1) {
      body <- c(body, sprintf('<circle class="media-segment" data-media-type="%s" data-count="%s" cx="130" cy="78" r="52" fill="none" stroke="%s" stroke-width="24"/>',
        poster_escape(type), d$n[i], palette[[type]]))
    } else {
      body <- c(body, sprintf('<path class="media-segment" data-media-type="%s" data-count="%s" d="M%.3f %.3f A64 64 0 %d 1 %.3f %.3f L%.3f %.3f A40 40 0 %d 0 %.3f %.3f Z" fill="%s"><title>%s: %s</title></path>',
        poster_escape(type), d$n[i], 130 + cos(a) * 64, 78 + sin(a) * 64, as.integer(b - a > pi),
        130 + cos(b) * 64, 78 + sin(b) * 64, 130 + cos(b) * 40, 78 + sin(b) * 40,
        as.integer(b - a > pi), 130 + cos(a) * 40, 78 + sin(a) * 40, palette[[type]], labels[[type]], d$n[i]))
    }
    x <- if (i %% 2 == 1) 20 else 140
    y <- 164 + ((i - 1) %/% 2) * 18
    body <- c(body, sprintf('<rect x="%s" y="%s" width="7" height="7" fill="%s"/>', x, y - 7, palette[[type]]),
      poster_text(x + 12, y, labels[[type]], 9, "currentColor", "start"),
      poster_text(x + 104, y, d$n[i], 9, "currentColor", "end", 700))
  }
  body <- c(body, poster_text(130, 79, sum(d$n), 23, "currentColor", weight = 800),
    poster_text(130, 95, if (language == "de") "Medien" else "media", 9))
  poster_svg(body, 260, 230, if (language == "de") "Medienverteilung" else "Media distribution")
}

poster_weekly_chart <- function(activity, language) {
  d <- activity$weekly[order(activity$weekly$week), ]
  max_n <- max(1, d$n); w <- 638 / nrow(d)
  body <- character()
  for (f in c(0, .5, 1)) {
    yy <- 101 - f * 87
    body <- c(body, sprintf('<path d="M32 %.2fH678" stroke="#ddded7" stroke-width=".6"/>', yy),
              poster_text(26, yy + 3, round(f * max_n), 8, "#777", "end"))
  }
  for (i in seq_len(nrow(d))) body <- c(body,
    sprintf('<rect x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="#9042bb"><title>%s: %s</title></rect>',
      33 + (i - 1) * w, 101 - d$n[i] / max_n * 87, max(.3, w - .8), d$n[i] / max_n * 87,
      d$week[i], d$n[i]))
  months <- unique(format(d$week + 3, "%Y-%m"))
  if (length(months) > 12) months <- months[unique(round(seq(1, length(months), length.out = 10)))]
  month_names <- if (language == "de") c("Jan", "Feb", "Mär", "Apr", "Mai", "Jun", "Jul", "Aug", "Sep", "Okt", "Nov", "Dez") else month.abb
  for (m in months) {
    idx <- which(format(d$week + 3, "%Y-%m") == m)[1]
    label <- month_names[as.integer(substr(m, 6, 7))]
    if (length(unique(substr(months, 1, 4))) > 1) label <- paste(label, substr(m, 3, 4))
    body <- c(body, poster_text(33 + (idx - .5) * w, 119, label, 9, "#555"))
  }
  poster_svg(body, 700, 126, if (language == "de") "Nachrichten pro Woche" else "Messages per week")
}

poster_user_chart <- function(users, language) {
  d <- head(dplyr::filter(users, total_messages > 0), 20)
  if (!nrow(d)) return("")
  body <- character()
  palette <- grDevices::colorRampPalette(c("#e8e8d8", "#404040"))(101)
  max_total <- max(d$total_messages)
  h <- min(18, 220 / nrow(d))
  for (i in seq_len(nrow(d))) {
    yy <- 8 + (i - 1) * h
    width <- d$messages_per_day[i] / max(d$messages_per_day) * 142
    shade <- palette[1 + round(d$total_messages[i] / max_total * 100)]
    body <- c(body, poster_text(100, yy + h * .7, poster_short(d$user[i], 17), min(10, h * .7), "#444", "end"),
      sprintf('<rect x="106" y="%.2f" width="%.2f" height="%.2f" fill="%s"><title>%s: %.2f (%s)</title></rect>',
        yy, width, max(2, h - 2), shade, poster_escape(d$user[i]), d$messages_per_day[i], d$total_messages[i]))
  }
  body <- c(body, poster_text(177, 248, if (language == "de") "Nachrichten pro Tag" else "Messages per day", 10, "#333"),
    poster_text(177, 270, if (language == "de") "Farbe: Nachrichten gesamt" else "Color: total messages", 9, "#333"))
  for (i in 0:100) body <- c(body, sprintf(
    '<rect x="%.2f" y="278" width="1.5" height="8" fill="%s"/>', 106 + i * 1.4, palette[i + 1]))
  for (f in c(0, .5, 1)) body <- c(body, poster_text(106 + f * 140, 300, round(f * max_total), 8, "#333"))
  poster_svg(body, 260, 304, if (language == "de") "Aktivitätsrangliste (max. 20)" else "Activity ranking (up to 20)")
}

# A portrait viewport suits north/south location clusters and the poster column.
# Embed the original cartolight cache; do not discard it for unused wide margins.
poster_location_chart <- function(locations, language, tile_dir = file.path(
    getOption("wrapped.root", "."), "rosm.cache", "cartolight")) {
  if (is.null(locations) || !nrow(locations$locations)) return("")
  d <- locations$locations
  u <- (d$lon + 180) / 360
  latitude <- pmax(-85.0511, pmin(85.0511, d$lat)) * pi / 180
  v <- (1 - log(tan(latitude) + 1 / cos(latitude)) / pi) / 2
  width <- 160; height <- 230; left <- 50
  dx <- max(diff(range(u)), diff(range(v)) * width / height, 1 / 2^18) * 1.25
  dy <- dx * height / width
  xlim <- mean(range(u)) + c(-.5, .5) * dx
  ylim <- mean(range(v)) + c(-.5, .5) * dy
  xp <- function(x) left + (x - xlim[1]) / dx * width
  yp <- function(y) 5 + (y - ylim[1]) / dy * height
  body <- sprintf('<defs><clipPath id="location-viewport"><rect x="%s" y="5" width="%s" height="%s"/></clipPath></defs>', left, width, height)
  plan <- poster_map_tiles(xlim, ylim, width, tile_dir)
  cached <- !is.null(plan)
  if (cached) {
    n <- 2^plan$zoom
    grid <- plan$grid
    paths <- plan$paths
    for (i in seq_len(nrow(grid))) {
      src <- paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(paths[i], "raw", file.info(paths[i])$size)))
      body <- c(body, sprintf('<image data-map-provider="%s" x="%.3f" y="%.3f" width="%.3f" height="%.3f" href="%s" clip-path="url(#location-viewport)"/>',
        plan$provider, xp(grid$x[i] / n), yp(grid$y[i] / n), width / (n * dx), height / (n * dy), src))
    }
  }
  if (!cached) {
    body <- c(body, sprintf('<rect x="%s" y="5" width="%s" height="%s" fill="#e9eedb"/>', left, width, height))
    for (f in seq(0, 1, .25)) body <- c(body, sprintf(
      '<path d="M%.2f 5V%sM%s %.2fH%s" stroke="#c5cabb" stroke-width=".5"/>', left + f * width, 5 + height, left, 5 + f * height, left + width))
  }
  for (i in seq_len(nrow(d))) body <- c(body, sprintf(
    '<circle cx="%.2f" cy="%.2f" r="3" fill="#9042bb" fill-opacity=".8" stroke="white" stroke-width=".6"><title>%s</title></circle>',
    xp(u[i]), yp(v[i]), poster_escape(paste(d$user[i], format(d$datetime[i], "%d.%m.%Y"), d$lat[i], d$lon[i]))))
  lon <- xlim * 360 - 180
  lat_bounds <- atan(sinh(pi * (1 - 2 * ylim))) * 180 / pi
  body <- c(body, poster_text(left, 247, sprintf("%.3f° E", lon[1]), 7, "#555", "start"),
    poster_text(left + width, 247, sprintf("%.3f° E", lon[2]), 7, "#555", "end"),
    poster_text(left + 3, 15, sprintf("%.3f° N", lat_bounds[1]), 6.5, "#555", "start"),
    poster_text(left + 3, 5 + height - 4, sprintf("%.3f° N", lat_bounds[2]), 6.5, "#555", "start"),
    poster_text(130, 257, if (cached && plan$provider == "cartolight") "© OpenStreetMap contributors · CARTO" else
      if (cached) "© OpenStreetMap contributors · SRTM" else
        if (language == "de") "Koordinatenansicht · keine Kartenkacheln" else "Coordinate view · no cached basemap", 6.5, "#666"))
  if (cached && plan$provider == "opentopomap") body <- c(body, poster_text(130, 267, "© OpenTopoMap (CC BY-SA)", 6.5, "#666"))
  poster_svg(body, 260, 272, if (language == "de") "Geteilte Standorte" else "Shared locations")
}

generate_poster <- function(stats, file = "output/wrapped.html", language = c("en", "de")) {
  language <- match.arg(language)
  L <- function(en, de) if (language == "de") de else en
  esc <- poster_escape
  int <- function(x) {
    if (!length(x) || is.na(x[1])) return("0")
    format(round(x[1]), big.mark = L(",", "."), decimal.mark = L(".", ","), scientific = FALSE, trim = TRUE)
  }
  decimal <- function(x) format(round(x, 2), nsmall = 2, decimal.mark = L(".", ","), trim = TRUE)
  date <- function(x) {
    x <- chat_day(x)
    if (language == "de") format(x, "%d.%m.") else
      paste(format(x, "%d"), month.abb[as.integer(format(x, "%m"))])
  }
  bold <- function(x) paste0("<strong>", esc(x), "</strong>")
  p <- function(...) paste0("<p>", paste0(..., collapse = ""), "</p>")
  small <- function(...) paste0('<p class="small">', paste0(..., collapse = ""), "</p>")
  heading <- function(x) paste0("<h2>", esc(x), "</h2>")
  tile <- function(content, color, extra = "") paste0('<section class="tile ', color, " ", extra, '">', content, "</section>")
  no_data <- small(L("No data in this period.", "Keine Daten in diesem Zeitraum."))
  cfg <- stats$config
  if (is.null(cfg)) cfg <- list(group_name = "WhatsApp", start_date = min(stats$activity$days$day),
                                end_date = max(stats$activity$days$day), title_emoji = "💬")
  old_options <- options(
    wrapped.download_assets = if (is.null(cfg$download_assets)) getOption("wrapped.download_assets", TRUE) else cfg$download_assets,
    wrapped.map_provider = if (is.null(cfg$map_provider)) "auto" else cfg$map_provider)
  on.exit(options(old_options), add = TRUE)
  first_year <- format(as.Date(cfg$start_date), "%Y")
  last_year <- format(as.Date(cfg$end_date), "%Y")
  year <- if (first_year == last_year) first_year else paste(first_year, last_year, sep = " / ")
  cover <- function(footer = FALSE) paste0('<header class="cover ', if (footer) "footer-cover" else "", '">',
    '<span class="mascots" aria-hidden="true">', poster_rich(paste(rep(cfg$title_emoji, 3), collapse = "")), '</span>',
    '<div class="cover-copy"><div class="year"', if (nchar(year) > 4) ' style="font-size:58px;letter-spacing:-3px"' else "", '>', esc(year),
    '</div><div class="wrapped">Wrapped</div><div class="subtitle">', esc(cfg$group_name),
    '</div><div class="period">', format(as.Date(cfg$start_date), "%d.%m.%Y"), ' – ',
    format(as.Date(cfg$end_date), "%d.%m.%Y"), '</div>',
    if (!is.null(cfg$group_created_date)) paste0('<div class="creation">',
      L("Group created ", "Gruppe gegründet am "), format(as.Date(cfg$group_created_date), "%d.%m.%Y"), '</div>') else "",
    '</div>',
    '<span class="mascots right" aria-hidden="true">', poster_rich(paste(rep(cfg$title_emoji, 3), collapse = "")), '</span>',
    if (footer) paste0('<div class="footer-meta">', esc(L("YOUR CHAT. YOUR YEAR. · CREATED LOCALLY WITH R",
                                                                  "EUER CHAT. EUER JAHR. · LOKAL MIT R ERSTELLT")), '</div>') else "", '</header>')
  k <- stats$kpis
  leader <- function(tbl, prefix) {
    if (is.null(tbl) || !nrow(tbl)) return("")
    small(esc(prefix), " ", bold(tbl$user[1]), " (", int(tbl$n[1]), ")")
  }
  metric <- function(n, label) paste0('<p class="metric"><strong>', int(n), "</strong> ", esc(label), "</p>")
  kpi <- paste0(metric(k$total_messages, L("messages", "Nachrichten")),
    leader(k$most_messages_user, L("Most sent by", "Am meisten von")),
    metric(k$total_photos, L("photos", "Fotos")), leader(k$most_photos_user, L("Top photographer:", "Top-Fotograf:")),
    metric(k$total_links, "Links"), leader(k$most_links_user, L("Top link dealer:", "Die meisten Links:")),
    metric(k$total_deleted, L("deleted messages", "gelöschte Nachrichten")),
    small(L("(we won't ask.)", "(wir fragen nicht nach.)")))
  first <- stats$first_message
  quote <- if (!is.null(first) && nrow(first)) paste0(
    heading(L("The year started like this", "So fing das Jahr an")),
    small(L("First message in this period:", "Erste Nachricht im Zeitraum:")),
    p(bold(date(first$datetime[1])), L(" by ", " von "), bold(first$user[1])),
    '<p class="quote ', if (nchar(first$message[1]) > 220) "long" else "", '">“',
    poster_rich(poster_short(first$message[1], 350)), '”</p>',
    if (nchar(first$message[1]) > 350) small(L("Excerpt", "Auszug")) else "") else no_data
  r <- stats$repeated
  repeated <- paste0(heading(L("Our most repeated vibes", "Unser Dauerbrenner")),
    if (is.null(r)) no_data else paste0(
      '<div class="repeat ', if (nchar(r$top_repeated$message[1]) > 16) "long" else "", '">“',
      esc(poster_short(r$top_repeated$message[1], 95)), '”</div>',
      p(L("Sent ", "Gesendet: "), bold(paste(int(r$top_repeated$n[1]), L("times", "Mal")))),
      leader(r$most_repeated_user, L("Most often by", "Am häufigsten von")),
      if (nrow(r$top_repeated) > 1) paste0(small(L("Runner-ups:", "Auch beliebt:")),
        small(paste(vapply(2:min(3, nrow(r$top_repeated)), function(i)
          paste0("“", esc(poster_short(r$top_repeated$message[i], 35)), "” (", int(r$top_repeated$n[i]), "×)"),
          character(1)), collapse = "<br>"))) else ""))
  e <- stats$emoji
  emoji <- if (is.null(e)) paste0(heading("Emoji"), no_data) else paste0(
    p(bold(paste(int(e$total), L("emojis sent", "Emojis gesendet")))),
    p(int(e$distinct), " ", L("different emojis", "verschiedene Emojis")),
    small(L("Top emoji:", "Top-Emoji:")), '<div class="big-emoji">', poster_rich(e$top10$emoji[1]), "</div>",
    p(bold(paste0("(", int(e$top10$n[1]), " ", L("times", "Mal"), ")"))),
    leader(e$top_emoji_user, L("Most often by", "Am häufigsten von")))
  a <- stats$activity
  weekday_names <- if (language == "de") c("Montag", "Dienstag", "Mittwoch", "Donnerstag", "Freitag", "Samstag", "Sonntag") else
    c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  day_name <- function(x) weekday_names[as.integer(x)]
  peak <- paste0(heading(L("When the chaos hits", "Wann es rundgeht")),
    small(L("Peak weekday:", "Aktivster Wochentag:")),
    p(bold(day_name(a$weekday$weekday[1])), "<br>", int(a$weekday$n[1]), " ", L("messages", "Nachrichten")),
    small(L("Next up: ", "Danach: "), bold(day_name(a$weekday$weekday[2])), " (", int(a$weekday$n[2]), ")"),
    "<br>", small(L("Peak hour:", "Aktivste Stunde:")),
    p(bold(sprintf("%02d:00–%02d:59", a$hour$hour[1], a$hour$hour[1]))),
    small(int(a$hour$n[1]), " ", L("messages", "Nachrichten")),
    small(L("Next: ", "Danach: "), sprintf("%02d:00", a$hour$hour[2]), " (", int(a$hour$n[2]), ")"))
  g <- stats$gaps
  streak <- paste0(heading(L("Streaks & silence", "Serien & Funkstille")),
    if (is.null(g)) no_data else paste0(
      small(L("Longest silence:", "Längste Funkstille:")),
      if (!nrow(g$longest_gap)) no_data else paste0(
        p(bold(paste(int(g$longest_gap$days), L("days", "Tage"), int(g$longest_gap$hours), L("hours", "Stunden"))), " 💤"),
        small(date(g$longest_gap$gap_start), " → ", date(g$longest_gap$gap_end))),
      "<br>", small(L("Longest daily streak:", "Längste tägliche Serie:")),
      p(bold(paste(int(g$longest_streak$length), L("days", "Tage"))), " 🔥"),
      small(date(g$longest_streak$start), " → ", date(g$longest_streak$end))))
  page1 <- paste0('<article class="page">', cover(), '<main class="tiles">',
    tile(kpi, "green"), tile(quote, "black"), tile(repeated, "paper"),
    tile(emoji, "paper"), tile(poster_emoji_chart(e, language), "lime", "chart"),
    tile(peak, "black"),
    tile(paste0(heading(L("Weekly rhythm", "Wochenrhythmus")), poster_heatmap(a, language)), "grey", "chart"),
    tile(paste0(heading(L("Around the clock", "Rund um die Uhr")), poster_hour_chart(a, language)), "paper", "chart"),
    tile(streak, "green"), '</main></article>')
  busy <- paste0(heading(L("Busiest days", "Die vollsten Tage")), '<ul class="list">',
    paste(vapply(seq_len(min(5, nrow(a$days))), function(i) paste0("<li>", esc(date(a$days$day[i])),
      '<span class="count">', int(a$days$n[i]), "</span></li>"), character(1)), collapse = ""),
    '</ul>', small(L("messages per day", "Nachrichten pro Tag")))
  j <- if ("new_members" %in% names(stats)) stats$new_members else
    calc_new_member_stats(stats$join, cfg$start_date, cfg$end_date, cfg$group_created_date)
  members <- if (is.null(j) || !nrow(j$timeline)) paste0(
    heading(L("Our group", "Unsere Gruppe")), '<div class="huge">', nrow(stats$user_activity), '</div>',
    p(L("people in this chat", "Personen in diesem Chat"))) else paste0(
    heading(L("New characters unlocked", "Neue Gesichter")),
    p(bold(nrow(stats$user_activity)), " ", L("people in this chat", "Personen in diesem Chat")),
    '<div class="huge">', nrow(j$timeline), "</div>",
    p(L("new members in this period", "neue Personen im Zeitraum")),
    if (nrow(j$most_active_adder)) paste0(small(L("Top inviter:", "Die meisten Einladungen:")),
      p(bold(j$most_active_adder$added_by[1]), " (", int(j$most_active_adder$n[1]), ")")) else "")
  top_month <- a$top_month
  month_names <- if (language == "de") c("Januar", "Februar", "März", "April", "Mai", "Juni", "Juli", "August", "September", "Oktober", "November", "Dezember") else month.name
  monthly <- paste0(heading(month_names[as.integer(format(top_month$month, "%m"))]),
    p(L("was our most active month", "war unser aktivster Monat")),
    p(bold(paste(int(top_month$n_messages), L("messages", "Nachrichten")))),
    if (!is.na(top_month$avg_other_months)) paste0("<br>", small(L("Other months averaged", "Andere Monate im Durchschnitt:")),
      p("~", bold(int(top_month$avg_other_months)), " ", L("messages", "Nachrichten"))) else "")
  ua <- head(dplyr::filter(stats$user_activity, total_messages > 0), 3)
  ranking <- paste0(heading(L("Fair play ranking", "Fairplay-Rangliste")),
    small(L("Activity adjusted for recorded join dates.", "Aktivität relativ zum dokumentierten Beitritt.")),
    '<ol class="list rank">', paste(vapply(seq_len(nrow(ua)), function(i) paste0("<li>", i, ". ", bold(ua$user[i]),
      "<br>", bold(decimal(ua$messages_per_day[i])), " ", L("msgs/day", "Nachr./Tag"), "</li>"), character(1)), collapse = ""),
    '</ol>')
  v <- stats$voice
  sticker_senders <- k$most_stickers_user
  stickers <- paste0(heading(L("Top sticker senders", "Top-Sticker-Sender")),
    if (is.null(sticker_senders) || !nrow(sticker_senders)) no_data else paste0('<ul class="list">',
      paste(vapply(seq_len(nrow(sticker_senders)), function(i) paste0("<li>", esc(sticker_senders$user[i]),
        '<span class="count">', int(sticker_senders$n[i]), "</span></li>"), character(1)), collapse = ""), '</ul>'))
  voice <- if (!is.null(v)) paste0(
    '<p class="metric"><strong>', int(v$total_minutes), " min</strong></p>",
    p(L("total talk time", "gesamte Gesprächszeit"), "<br>", L("in ", "in "), bold(v$total_voice_chats), " Voice Chats"),
    "<br>", leader(v$most_active_starter, L("Most started by", "Am meisten gestartet von")),
    small(L("Longest voice chat:", "Längster Voice Chat:")),
    p(bold(paste(int(v$longest$duration_minutes), "min"))),
    small(esc(v$longest$user[1]), " · ", date(v$longest$datetime[1]))) else ""

  locations <- stats$locations
  has_locations <- !is.null(locations) && locations$n_locations > 0
  location_tile <- paste0(heading(L("Shared locations", "Geteilte Standorte")),
    if (is.null(locations) || !locations$n_locations) no_data else paste0(
      poster_location_chart(locations, language),
      small(bold(int(locations$n_locations)), " ", L("locations · radius ", "Standorte · Radius "),
        bold(decimal(locations$radius_km)), " km")))
  polls <- stats$voting
  poll_tile <- paste0(heading(L("Polls", "Umfragen")),
    metric(if (is.null(polls)) 0 else polls$total_votings, L("polls created", "Umfragen erstellt")),
    if (!is.null(polls)) paste0(
      leader(polls$most_voting_user, L("Most created by", "Am meisten erstellt von")),
      small(L("Most option votes:", "Die meisten Optionsstimmen:")),
      p(bold(poster_short(polls$votings$frage[1], 70))),
      small(bold(int(polls$votings$total_stimmen[1])), " ", L("option votes", "Optionsstimmen")),
      small(L("All polls: ", "Alle Umfragen: "), int(sum(polls$votings$total_stimmen)), " ", L("option votes", "Optionsstimmen"))) else "")
  media <- stats$media
  calls <- stats$calls
  media_tile <- paste0(heading(L("Media & calls", "Medien & Anrufe")),
    poster_media_chart(media, language),
    small(if (is.null(calls)) int(0) else int(sum(calls$summary$total_calls)), " ", L("calls", "Anrufe"),
      if (!is.null(calls)) paste0(" · ", int(sum(calls$summary$missed_calls)), " ", L("missed", "verpasst")) else ""))
  page2 <- paste0('<article class="page"><main class="second-content">',
    '<div class="second-row">', tile(busy, "lime"), tile(members, "paper"), tile(monthly, "black"), '</div>',
    '<section class="weekly paper">', heading(L("The year in messages · weekly", "Das Jahr in Nachrichten · pro Woche")),
    poster_weekly_chart(a, language), '</section><div class="bottom-row">',
    tile(ranking, "paper"),
    if (has_locations) tile(location_tile, "paper", "location-main") else tile(if (is.null(v)) stickers else voice, if (is.null(v)) "green" else "black"),
    tile(paste0(heading(L("The talkers", "Die Vielschreiber")), poster_user_chart(stats$user_activity, language)), "lime", "chart"),
    '</div><div class="extra-row ', if (!has_locations && is.null(v)) "wide-media" else "", '">',
    if (has_locations) tile(if (is.null(v)) stickers else voice,
      if (is.null(v)) "green" else "black") else if (!is.null(v)) tile(stickers, "green") else "",
    tile(poll_tile, "lime", "polls"), tile(media_tile, "green", "media"), '</div></main></article>')
  css_path <- file.path(getOption("wrapped.root", "."), "templates", "poster.css")
  if (!file.exists(css_path)) stop("Missing poster.css. Source R/load.R from the repository first.")
  css <- paste(readLines(css_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  html <- paste0('<!doctype html><html lang="', language, '"><head><meta charset="UTF-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1"><title>',
    esc(cfg$group_name), ' · ', esc(year), ' Wrapped</title><style>', css, '</style></head><body>',
    '<aside class="toolbar"><button onclick="window.print()">', L("Print / Save PDF", "Drucken / Als PDF speichern"),
    '</button>', L("A4 · 2 pages · enable background graphics", "A4 · 2 Seiten · Hintergrundgrafiken aktivieren"),
    '</aside>', poster_html_emojis(paste0(page1, page2)), '</body></html>')
  if (is.null(file)) return(html)
  extension <- tolower(tools::file_ext(file))
  if (!extension %in% c("html", "htm", "pdf")) stop("Poster output must be .html or .pdf (HTML/CSS replaces the ggplot/PNG poster).")
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  html_file <- if (extension == "pdf") sub("\\.[^.]+$", ".html", file) else file
  writeLines(enc2utf8(html), html_file, useBytes = TRUE)
  if (extension == "pdf") export_poster_pdf(html_file, file)
  invisible(normalizePath(file, winslash = "/", mustWork = TRUE))
}

# Optional browser-based PDF export. HTML remains the editable source of truth.
export_poster_pdf <- function(html_file, pdf_file = sub("\\.html?$", ".pdf", html_file),
                               browser = Sys.getenv("CHROMOTE_CHROME", "")) {
  if (!file.exists(html_file)) stop("HTML file does not exist: ", html_file)
  if (normalizePath(html_file, mustWork = TRUE) == normalizePath(pdf_file, mustWork = FALSE)) stop("PDF output must differ from HTML input.")
  if (!nzchar(browser)) {
    candidates <- c(unname(Sys.which(c("google-chrome", "chromium", "chromium-browser", "msedge", "chrome"))),
      "C:/Program Files/Google/Chrome/Application/chrome.exe",
      "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
      "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome")
    candidates <- candidates[nzchar(candidates) & file.exists(candidates)]
    if (length(candidates)) browser <- candidates[1]
  }
  if (!nzchar(browser) || !file.exists(browser)) stop("Chrome/Edge not found. Set CHROMOTE_CHROME or open the HTML and print to PDF.")
  dir.create(dirname(pdf_file), recursive = TRUE, showWarnings = FALSE)
  profile <- tempfile("wrapped-browser-")
  dir.create(profile)
  temp_pdf <- tempfile("wrapped-", fileext = ".pdf")
  on.exit({
    unlink(temp_pdf)
    # Only remove the exact temporary directory created by this invocation.
    if (identical(dirname(normalizePath(profile, winslash = "/", mustWork = FALSE)),
                  normalizePath(tempdir(), winslash = "/", mustWork = TRUE))) unlink(profile, recursive = TRUE)
  }, add = TRUE)
  path <- normalizePath(html_file, winslash = "/", mustWork = TRUE)
  path <- gsub("%", "%25", path, fixed = TRUE)
  path <- gsub("#", "%23", path, fixed = TRUE)
  path <- gsub(" ", "%20", path, fixed = TRUE)
  url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://", path)
  args <- c("--headless", "--disable-gpu", "--no-first-run", "--no-default-browser-check",
            "--no-pdf-header-footer", paste0("--user-data-dir=", shQuote(profile)),
            paste0("--print-to-pdf=", shQuote(temp_pdf)), shQuote(url))
  log <- suppressWarnings(system2(browser, args, stdout = TRUE, stderr = TRUE, timeout = 60))
  status <- attr(log, "status")
  if ((!is.null(status) && status != 0) || !file.exists(temp_pdf) || file.info(temp_pdf)$size == 0) {
    stop("Browser PDF export failed. Open the HTML and print to PDF.\n", paste(tail(log, 5), collapse = "\n"))
  }
  if (!file.copy(temp_pdf, pdf_file, overwrite = TRUE)) stop("Could not write PDF: ", pdf_file)
  invisible(normalizePath(pdf_file, winslash = "/"))
}

