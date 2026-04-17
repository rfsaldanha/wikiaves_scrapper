#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(curl)
  library(dplyr)
  library(jsonlite)
  library(purrr)
  library(rvest)
  library(stringr)
  library(tibble)
  library(xml2)
})

USER_AGENT <- paste(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64)",
  "AppleWebKit/537.36 (KHTML, like Gecko)",
  "Chrome/135.0.0.0 Safari/537.36"
)

DEFAULTS <- list(
  state = "RJ",
  output = file.path("data", "processed", "wikiaves_species_rj.parquet"),
  max_photos = 5L,
  delay = 0.15,
  limit = NA_integer_
)

parse_args <- function(args) {
  opts <- DEFAULTS

  i <- 1L
  while (i <= length(args)) {
    key <- args[[i]]
    value <- if (i < length(args)) args[[i + 1L]] else NULL

    if (key == "--state" && !is.null(value)) {
      opts$state <- toupper(value)
      i <- i + 2L
    } else if (key == "--output" && !is.null(value)) {
      opts$output <- value
      i <- i + 2L
    } else if (key == "--max-photos" && !is.null(value)) {
      opts$max_photos <- as.integer(value)
      i <- i + 2L
    } else if (key == "--delay" && !is.null(value)) {
      opts$delay <- as.numeric(value)
      i <- i + 2L
    } else if (key == "--limit" && !is.null(value)) {
      opts$limit <- as.integer(value)
      i <- i + 2L
    } else {
      stop("Unknown or incomplete argument: ", key, call. = FALSE)
    }
  }

  if (is.na(opts$max_photos) || opts$max_photos < 1L) {
    stop("--max-photos must be a positive integer.", call. = FALSE)
  }

  if (is.na(opts$delay) || opts$delay < 0) {
    stop("--delay must be a non-negative number.", call. = FALSE)
  }

  if (!is.na(opts$limit) && opts$limit < 1L) {
    stop("--limit must be a positive integer when supplied.", call. = FALSE)
  }

  opts
}

build_handle <- function() {
  curl::new_handle(
    httpheader = c(
      "User-Agent" = USER_AGENT,
      "Accept" = "text/html,application/json;q=0.9,*/*;q=0.8",
      "Accept-Language" = "pt-BR,pt;q=0.9,en;q=0.8"
    ),
    followlocation = TRUE,
    connecttimeout = 30L,
    timeout = 120L
  )
}

fetch_text <- function(url, retries = 3L, delay = 0, verbose = FALSE) {
  last_error <- NULL

  for (attempt in seq_len(retries)) {
    if (delay > 0) {
      Sys.sleep(delay)
    }

    response <- tryCatch(
      curl::curl_fetch_memory(url, handle = build_handle()),
      error = function(err) err
    )

    if (inherits(response, "error")) {
      last_error <- response
    } else if (response$status_code >= 200L && response$status_code < 300L) {
      return(rawToChar(response$content))
    } else {
      last_error <- simpleError(
        sprintf("HTTP %s while fetching %s", response$status_code, url)
      )
    }

    if (verbose) {
      message(
        sprintf(
          "Retry %s/%s for %s",
          attempt,
          retries,
          url
        )
      )
    }

    Sys.sleep(min(2 ^ attempt * 0.25, 3))
  }

  stop(last_error)
}

fetch_json <- function(url, delay = 0) {
  jsonlite::fromJSON(
    fetch_text(url, delay = delay),
    simplifyVector = FALSE
  )
}

clean_js_string <- function(x) {
  x |>
    str_replace_all("\\\\'", "'") |>
    str_replace_all("\\\\\"", "\"") |>
    str_trim()
}

normalize_text <- function(x) {
  x |>
    str_replace_all("[[:space:]\u00A0]+", " ") |>
    str_trim()
}

extract_species_table <- function(listing_html, state_code) {
  matches <- str_match_all(
    listing_html,
    "lsp\\('((?:\\\\'|[^'])*)', '((?:\\\\'|[^'])*)', '((?:\\\\'|[^'])*)', '((?:\\\\'|[^'])*)', '((?:\\\\'|[^'])*)', ([0-9]+), ([0-9]+)\\);"
  )[[1]]

  if (nrow(matches) == 0) {
    stop("No species rows were found in the listing page.", call. = FALSE)
  }

  state_id <- str_match(listing_html, "var par = 't=e&e=([0-9]+)'")[, 2]

  tibble(
    species_id = clean_js_string(matches[, 2]),
    family = na_if(clean_js_string(matches[, 3]), ""),
    scientific_name = clean_js_string(matches[, 4]),
    common_name = clean_js_string(matches[, 5]),
    wiki_slug = clean_js_string(matches[, 6]),
    photo_count = as.integer(matches[, 7]),
    audio_count = as.integer(matches[, 8]),
    state_code = state_code,
    state_id = state_id,
    wiki_url = paste0("https://www.wikiaves.com.br/wiki/", wiki_slug)
  )
}

extract_description <- function(wiki_url, delay = 0) {
  page <- tryCatch(
    fetch_text(wiki_url, delay = delay),
    error = function(err) NULL
  )

  if (is.null(page)) {
    return(NA_character_)
  }

  html <- read_html(page)
  paragraphs <- html |>
    html_elements("div.level1 > p") |>
    html_text2()

  paragraphs <- normalize_text(paragraphs)
  paragraphs <- paragraphs[nzchar(paragraphs)]

  if (length(paragraphs) == 0) {
    return(NA_character_)
  }

  paragraphs[[1]]
}

photo_link_from_json <- function(link) {
  link |>
    str_replace("#_", "_") |>
    str_replace("#\\.jpg$", ".jpg")
}

audio_link_from_json <- function(link) {
  link |>
    str_replace("#_", "_") |>
    str_replace("\\.jpg$", ".mp3")
}

fetch_media_links <- function(species_id, state_id, media_type, max_items, delay = 0) {
  collected <- character()
  page <- 1L

  while (length(collected) < max_items) {
    url <- sprintf(
      "https://www.wikiaves.com.br/getRegistrosJSON.php?tm=%s&t=e&e=%s&s=%s&o=dp&desc=1&p=%s",
      media_type,
      state_id,
      species_id,
      page
    )

    payload <- tryCatch(
      fetch_json(url, delay = delay),
      error = function(err) NULL
    )

    if (is.null(payload)) {
      break
    }

    items <- payload$registros$itens
    if (length(items) == 0) {
      break
    }

    page_links <- map_chr(items, "link")
    page_links <- if (media_type == "f") {
      photo_link_from_json(page_links)
    } else {
      audio_link_from_json(page_links)
    }

    collected <- c(collected, page_links)

    if (length(items) < 20L) {
      break
    }

    page <- page + 1L
  }

  unique(collected)[seq_len(min(length(unique(collected)), max_items))]
}

enrich_species <- function(species_row, max_photos, delay) {
  description <- extract_description(species_row$wiki_url, delay = delay)

  photo_urls <- if (species_row$photo_count > 0) {
    fetch_media_links(
      species_id = species_row$species_id,
      state_id = species_row$state_id,
      media_type = "f",
      max_items = max_photos,
      delay = delay
    )
  } else {
    character()
  }

  audio_urls <- if (species_row$audio_count > 0) {
    fetch_media_links(
      species_id = species_row$species_id,
      state_id = species_row$state_id,
      media_type = "s",
      max_items = 1L,
      delay = delay
    )
  } else {
    character()
  }

  tibble(
    species_id = species_row$species_id,
    common_name = species_row$common_name,
    scientific_name = species_row$scientific_name,
    family = species_row$family,
    state_code = species_row$state_code,
    brief_description = description,
    wiki_url = species_row$wiki_url,
    photo_count = species_row$photo_count,
    audio_count = species_row$audio_count,
    photo_urls = list(photo_urls),
    audio_url = if (length(audio_urls) > 0) audio_urls[[1]] else NA_character_
  )
}

main <- function() {
  opts <- parse_args(commandArgs(trailingOnly = TRUE))

  dir.create(dirname(opts$output), recursive = TRUE, showWarnings = FALSE)

  listing_url <- sprintf(
    "https://www.wikiaves.com.br/especies.php?t=e&e=%s",
    opts$state
  )

  message("Fetching species list from ", listing_url)
  listing_html <- fetch_text(listing_url, delay = opts$delay, verbose = TRUE)
  species <- extract_species_table(listing_html, state_code = opts$state)

  if (!is.na(opts$limit)) {
    species <- slice_head(species, n = opts$limit)
  }

  message("Found ", nrow(species), " species. Enriching records...")

  enriched <- map_dfr(seq_len(nrow(species)), function(i) {
    row <- species[i, ]
    message(
      sprintf(
        "[%s/%s] %s (%s)",
        i,
        nrow(species),
        row$common_name,
        row$scientific_name
      )
    )
    enrich_species(row, max_photos = opts$max_photos, delay = opts$delay)
  })

  arrow::write_parquet(enriched, opts$output)

  message("Saved parquet file to ", opts$output)
}

if (sys.nframe() == 0) {
  main()
}
