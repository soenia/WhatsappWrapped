# Download only displayed assets. Cache files contain public images, not chat text.
poster_is_emoji <- function(x) {
  visible <- stringi::stri_replace_all_regex(x, "\\p{Extended_Pictographic}\ufe0e", "")
  visible <- stringi::stri_replace_all_regex(visible, "[©®™](?!\ufe0f)", "")
  stringi::stri_detect_regex(visible, emoji_detection_pattern)
}

poster_asset_root <- function() {
  getOption("wrapped.asset_cache", file.path(getOption("wrapped.root", "."), ".cache", "wrapped"))
}

asset_is_png <- function(path) {
  file.exists(path) && file.info(path)$size >= 24 &&
    identical(readBin(path, "raw", 8), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)))
}

asset_download_file <- function(url, destination) {
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  pending <- tempfile(".download-", tmpdir = dirname(destination))
  on.exit(unlink(pending), add = TRUE)
  old <- options(timeout = 30)
  on.exit(options(old), add = TRUE)
  status <- tryCatch(suppressWarnings(utils::download.file(url, pending, method = "libcurl",
    mode = "wb", quiet = TRUE, headers = c("User-Agent" = "WhatsAppWrapped/1.0 (local R poster renderer)"))),
    error = function(e) 1L)
  if (status != 0L || !file.exists(pending) || file.info(pending)$size == 0) {
    # Never include URL query strings: CARTO URLs can contain an API key.
    stop("Asset download failed from ", sub("^https://([^/]+).*$", "\\1", url),
         ". Check the connection or use an already populated cache.", call. = FALSE)
  }
  if (grepl("\\.png$", destination, ignore.case = TRUE) && !asset_is_png(pending)) {
    stop("The image server did not return a PNG; the cache was not changed.", call. = FALSE)
  }
  if (grepl("\\.json$", destination, ignore.case = TRUE) &&
      !jsonlite::validate(paste(readLines(pending, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))) {
    stop("The asset index is not valid JSON; the cache was not changed.", call. = FALSE)
  }
  if (!file.copy(pending, destination, overwrite = TRUE)) stop("Could not cache asset: ", destination)
  invisible(destination)
}

emoji_asset_key <- function(emoji) {
  codes <- utf8ToInt(enc2utf8(emoji))
  paste(sprintf("%04X", codes[codes != 65039]), collapse = "-")
}

emoji_asset_index <- local({
  cached <- new.env(parent = emptyenv())
  function(cache_dir, download = getOption("wrapped.download_assets", TRUE), fetcher = asset_download_file) {
    index_file <- file.path(cache_dir, "emoji.json")
    if (!file.exists(index_file)) {
      if (!download) stop("Apple emoji index is not cached. Run once with download_assets = TRUE.", call. = FALSE)
      fetcher("https://cdn.jsdelivr.net/npm/emoji-datasource-apple@16.0.0/emoji.json", index_file)
    }
    stamp <- paste(normalizePath(index_file, winslash = "/"), file.info(index_file)$mtime, file.info(index_file)$size)
    if (exists(stamp, cached, inherits = FALSE)) return(cached[[stamp]])
    entries <- jsonlite::fromJSON(index_file, simplifyVector = FALSE)
    lookup <- new.env(parent = emptyenv())
    add <- function(entry) {
      if (!isTRUE(entry$has_img_apple) || is.null(entry$image) ||
          !grepl("^[0-9a-f-]+\\.png$", entry$image)) return(invisible(NULL))
      for (key in c(entry$unified, entry$non_qualified)) {
        if (is.character(key) && length(key) == 1L && grepl("^[0-9A-F-]+$", key)) {
          lookup[[gsub("-FE0F", "", key, fixed = TRUE)]] <- entry$image
        }
      }
    }
    for (entry in entries) {
      add(entry)
      for (variation in entry$skin_variations) add(variation)
    }
    cached[[stamp]] <- lookup
    lookup
  }
})

emoji_asset_uri <- function(emoji, cache_dir = file.path(poster_asset_root(), "emoji", "apple-16.0.0"),
                             download = getOption("wrapped.download_assets", TRUE),
                             fetcher = asset_download_file) {
  if (!poster_is_emoji(emoji)) return(NULL)
  key <- emoji_asset_key(emoji)
  path <- file.path(cache_dir, paste0(tolower(key), ".png"))
  if (!asset_is_png(path)) {
    index <- emoji_asset_index(cache_dir, download, fetcher)
    if (!exists(key, index, inherits = FALSE)) {
      stop("No Apple-style image available for emoji U+", key,
           ". No system-font fallback was inserted.", call. = FALSE)
    }
    if (!download) stop("Apple emoji U+", key, " is not cached. Run with download_assets = TRUE.", call. = FALSE)
    fetcher(paste0("https://cdn.jsdelivr.net/npm/emoji-datasource-apple@16.0.0/img/apple/64/", index[[key]]), path)
    if (!asset_is_png(path)) {
      unlink(path)
      stop("Downloaded emoji is not a valid PNG.", call. = FALSE)
    }
  }
  paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size)))
}

poster_art <- function(emoji) emoji_asset_uri(emoji)

poster_rich <- function(text, escaped = FALSE) {
  if (!length(text)) return("")
  if (!any(poster_is_emoji(text))) return(if (escaped) text else poster_escape(text))
  clusters <- stringi::stri_extract_all_regex(text, "\\X")[[1]]
  paste(vapply(clusters, function(cluster) {
    if (!poster_is_emoji(cluster)) return(if (escaped) cluster else poster_escape(cluster))
    paste0('<img class="emoji-art" alt="', poster_escape(cluster),
      '" src="', poster_art(cluster), '">')
  }, character(1)), collapse = "")
}

# Replace HTML text nodes, preserving tags, attributes, SVGs and escaped chat text.
# SVG text with emoji is handled by poster_text(), with the same PNG assets.
poster_html_emojis <- function(html) {
  tokens <- stringr::str_extract_all(html, "<[^>]*>|[^<]+")[[1]]
  svg_depth <- 0L
  for (i in seq_along(tokens)) {
    token <- tokens[i]
    if (startsWith(token, "<")) {
      if (grepl("^<svg(?:\\s|>)", token)) svg_depth <- svg_depth + 1L
      if (startsWith(token, "</svg")) svg_depth <- svg_depth - 1L
    } else if (svg_depth == 0L && any(poster_is_emoji(token))) {
      tokens[i] <- poster_rich(token, escaped = TRUE)
    }
  }
  paste(tokens, collapse = "")
}

map_tile_grid <- function(xlim, ylim, zoom, tile_dir, limit = 16L) {
  n <- 2^zoom
  xs <- seq(floor(xlim[1] * n), floor(xlim[2] * n))
  ys <- seq(max(0, floor(ylim[1] * n)), min(n - 1, floor(ylim[2] * n)))
  if (length(xs) * length(ys) > limit) return(NULL)
  grid <- expand.grid(x = xs, y = ys)
  list(zoom = zoom, grid = grid,
       paths = file.path(tile_dir, paste0(zoom, "_", grid$x %% n, "_", grid$y, ".png")))
}

cached_map_tiles <- function(xlim, ylim, tile_dir) {
  files <- list.files(tile_dir, pattern = "^[0-9]+_[0-9]+_[0-9]+\\.png$", full.names = TRUE)
  zooms <- sort(unique(as.integer(sub("_.*", "", basename(files)))), decreasing = TRUE)
  minimum <- max(0, floor(log2(160 / (256 * diff(xlim)))))
  for (zoom in zooms[zooms >= minimum & zooms <= 19]) {
    plan <- map_tile_grid(xlim, ylim, zoom, tile_dir)
    if (!is.null(plan) && all(vapply(plan$paths, asset_is_png, logical(1)))) return(plan)
  }
  NULL
}

poster_map_tiles <- function(xlim, ylim, width = 160,
                              tile_dir = file.path(getOption("wrapped.root", "."), "rosm.cache", "cartolight"),
                              provider = getOption("wrapped.map_provider", "auto"),
                              download = getOption("wrapped.download_assets", TRUE),
                              fetcher = asset_download_file) {
  provider <- match.arg(provider, c("auto", "cartolight", "opentopomap"))
  carto <- cached_map_tiles(xlim, ylim, tile_dir)
  if (!is.null(carto) && provider != "opentopomap") {
    carto$provider <- "cartolight"
    return(carto)
  }
  if (provider == "auto") provider <- if (nzchar(Sys.getenv("CARTO_API_KEY", ""))) "cartolight" else "opentopomap"
  cache <- if (provider == "cartolight") tile_dir else file.path(poster_asset_root(), "maps", provider)
  plan <- cached_map_tiles(xlim, ylim, cache)
  if (!is.null(plan)) { plan$provider <- provider; return(plan) }
  if (!download) return(NULL)
  if (provider == "cartolight" && !nzchar(Sys.getenv("CARTO_API_KEY", ""))) {
    stop("Missing cartolight tiles: set CARTO_API_KEY, or use map_provider = 'auto' / 'opentopomap'.", call. = FALSE)
  }
  zoom <- max(0, min(17, ceiling(log2(width * 2 / (256 * diff(xlim))))))
  plan <- map_tile_grid(xlim, ylim, zoom, cache)
  while (is.null(plan) && zoom > 0) {
    zoom <- zoom - 1L
    plan <- map_tile_grid(xlim, ylim, zoom, cache)
  }
  missing <- which(!vapply(plan$paths, asset_is_png, logical(1)))
  if (length(missing)) message("Downloading ", length(missing), " map tiles (", provider, ")...")
  for (i in missing) {
    tile <- plan$grid[i, ]
    url <- if (provider == "cartolight") paste0(
      "https://basemaps.cartocdn.com/rastertiles/light_all/", zoom, "/", tile$x %% 2^zoom, "/", tile$y,
      ".png?key=", utils::URLencode(Sys.getenv("CARTO_API_KEY"), reserved = TRUE)) else paste0(
      "https://a.tile.opentopomap.org/", zoom, "/", tile$x %% 2^zoom, "/", tile$y, ".png")
    fetcher(url, plan$paths[i])
    if (!asset_is_png(plan$paths[i])) {
      unlink(plan$paths[i])
      stop("Downloaded map tile is not a valid PNG.", call. = FALSE)
    }
  }
  plan$provider <- provider
  plan
}

