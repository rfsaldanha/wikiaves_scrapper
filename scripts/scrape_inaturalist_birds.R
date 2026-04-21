#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(curl)
  library(dplyr)
  library(jsonlite)
  library(purrr)
  library(stringr)
  library(tibble)
})

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

USER_AGENT <- paste(
  "bird_scrapper/1.0",
  "(https://github.com/raphaelsaldanha/bird_scrapper;",
  "contact: set-your-email-or-iNaturalist-username)"
)

API_BASE_URL <- "https://api.inaturalist.org/v1"
WIKIPEDIA_API_BASE_URL <- "https://pt.wikipedia.org/w/api.php"
BIRD_TAXON_ID <- 3L
RIO_DE_JANEIRO_STATE_PLACE_ID <- 13333L
BRAZIL_PLACE_ID <- 6878L
BRAZILIAN_PORTUGUESE_LOCALE <- "pt-BR"
CC_BY_LICENSE_PREFIX <- "cc-by"
VALID_PHOTO_SIZES <- c("original", "large", "medium", "small", "thumb", "square")
BRAZILIAN_STATE_NAMES <- c(
  AC = "Acre",
  AL = "Alagoas",
  AP = "Amapa",
  AM = "Amazonas",
  BA = "Bahia",
  CE = "Ceara",
  DF = "Distrito Federal",
  ES = "Espirito Santo",
  GO = "Goias",
  MA = "Maranhao",
  MT = "Mato Grosso",
  MS = "Mato Grosso do Sul",
  MG = "Minas Gerais",
  PA = "Para",
  PB = "Paraiba",
  PR = "Parana",
  PE = "Pernambuco",
  PI = "Piaui",
  RJ = "Rio de Janeiro",
  RN = "Rio Grande do Norte",
  RS = "Rio Grande do Sul",
  RO = "Rondonia",
  RR = "Roraima",
  SC = "Santa Catarina",
  SP = "Sao Paulo",
  SE = "Sergipe",
  TO = "Tocantins"
)
OUTPUT_COLUMNS <- c(
  "common_name",
  "scientific_name",
  "family",
  "photo_urls",
  "sound_url",
  "description_paragraph",
  "description_url"
)

DEFAULTS <- list(
  state = "RJ",
  place_id = RIO_DE_JANEIRO_STATE_PLACE_ID,
  place_id_explicitly_set = FALSE,
  output = NULL,
  max_photos = 5L,
  photo_size = "large",
  delay = 1.1,
  limit = NA_integer_,
  per_page = 200L,
  max_media_pages = 3L,
  user_agent = Sys.getenv("INAT_USER_AGENT", unset = USER_AGENT),
  daily_request_budget = 10000L
)

parse_args <- function(args) {
  opts <- DEFAULTS
  output_explicitly_set <- FALSE

  i <- 1L
  while (i <= length(args)) {
    key <- args[[i]]
    value <- if (i < length(args)) args[[i + 1L]] else NULL

    if (key == "--state" && !is.null(value)) {
      opts$state <- str_to_upper(value)
      i <- i + 2L
    } else if (key == "--place-id" && !is.null(value)) {
      opts$place_id <- as.integer(value)
      opts$place_id_explicitly_set <- TRUE
      i <- i + 2L
    } else if (key == "--output" && !is.null(value)) {
      opts$output <- value
      output_explicitly_set <- TRUE
      i <- i + 2L
    } else if (key == "--max-photos" && !is.null(value)) {
      opts$max_photos <- as.integer(value)
      i <- i + 2L
    } else if (key == "--photo-size" && !is.null(value)) {
      opts$photo_size <- tolower(value)
      i <- i + 2L
    } else if (key == "--delay" && !is.null(value)) {
      opts$delay <- as.numeric(value)
      i <- i + 2L
    } else if (key == "--limit" && !is.null(value)) {
      opts$limit <- as.integer(value)
      i <- i + 2L
    } else if (key == "--per-page" && !is.null(value)) {
      opts$per_page <- as.integer(value)
      i <- i + 2L
    } else if (key == "--max-media-pages" && !is.null(value)) {
      opts$max_media_pages <- as.integer(value)
      i <- i + 2L
    } else if (key == "--user-agent" && !is.null(value)) {
      opts$user_agent <- value
      i <- i + 2L
    } else if (key == "--daily-request-budget" && !is.null(value)) {
      opts$daily_request_budget <- as.integer(value)
      i <- i + 2L
    } else {
      stop("Unknown or incomplete argument: ", key, call. = FALSE)
    }
  }

  if (!(opts$state %in% names(BRAZILIAN_STATE_NAMES))) {
    stop(
      sprintf("--state must be one of: %s", paste(names(BRAZILIAN_STATE_NAMES), collapse = ", ")),
      call. = FALSE
    )
  }

  if (!output_explicitly_set) {
    opts$output <- build_default_output_path(opts$state)
  }

  if (is.na(opts$place_id) || opts$place_id < 1L) {
    stop("--place-id must be a positive integer.", call. = FALSE)
  }

  if (is.na(opts$max_photos) || opts$max_photos < 1L) {
    stop("--max-photos must be a positive integer.", call. = FALSE)
  }

  if (!(opts$photo_size %in% VALID_PHOTO_SIZES)) {
    stop(
      sprintf("--photo-size must be one of: %s", paste(VALID_PHOTO_SIZES, collapse = ", ")),
      call. = FALSE
    )
  }

  if (is.na(opts$delay) || opts$delay < 1) {
    stop(
      "--delay must be at least 1 second to follow iNaturalist's recommended query rate.",
      call. = FALSE
    )
  }

  if (!is.na(opts$limit) && opts$limit < 1L) {
    stop("--limit must be a positive integer when supplied.", call. = FALSE)
  }

  if (is.na(opts$per_page) || opts$per_page < 1L || opts$per_page > 200L) {
    stop("--per-page must be an integer between 1 and 200.", call. = FALSE)
  }

  if (is.na(opts$max_media_pages) || opts$max_media_pages < 1L) {
    stop("--max-media-pages must be a positive integer.", call. = FALSE)
  }

  if (is.na(opts$daily_request_budget) || opts$daily_request_budget < 1L) {
    stop("--daily-request-budget must be a positive integer.", call. = FALSE)
  }

  if (!nzchar(opts$user_agent)) {
    stop("--user-agent must be a non-empty string.", call. = FALSE)
  }

  opts
}

build_default_output_path <- function(state) {
  file.path(
    "data",
    "processed",
    sprintf("inaturalist_birds_%s.parquet", str_to_lower(state))
  )
}

normalize_match_string <- function(x) {
  x |>
    iconv(from = "", to = "ASCII//TRANSLIT") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", " ") |>
    str_squish()
}

build_handle <- function(user_agent) {
  curl::new_handle(
    httpheader = c(
      sprintf("User-Agent: %s", user_agent),
      "Accept: application/json,text/plain;q=0.9,*/*;q=0.8",
      "Accept-Language: en-US,en;q=0.8,pt-BR;q=0.7"
    ),
    followlocation = TRUE,
    http_version = 2L,
    connecttimeout = 30L,
    timeout = 120L
  )
}

fetch_text <- function(url, user_agent, retries = 6L, delay = 0, verbose = FALSE) {
  last_error <- NULL

  for (attempt in seq_len(retries)) {
    if (delay > 0) {
      Sys.sleep(delay)
    }

    response <- tryCatch(
      curl::curl_fetch_memory(url, handle = build_handle(user_agent = user_agent)),
      error = function(err) err
    )

    backoff <- min(2 ^ attempt * 0.5, 10)

    if (inherits(response, "error")) {
      last_error <- response
    } else if (response$status_code >= 200L && response$status_code < 300L) {
      return(rawToChar(response$content))
    } else {
      last_error <- simpleError(sprintf("HTTP %s while fetching %s", response$status_code, url))

      if (response$status_code == 429L) {
        backoff <- min(15 * attempt, 90)
      }
    }

    if (verbose) {
      message(sprintf("Retry %s/%s for %s", attempt, retries, url))
    }

    Sys.sleep(backoff)
  }

  stop(last_error)
}

fetch_json <- function(url, user_agent, delay = 0, verbose = FALSE) {
  payload <- tryCatch(
    fetch_text(url, user_agent = user_agent, delay = delay, verbose = verbose),
    error = function(err) NULL
  )

  if (is.null(payload)) {
    fallback <- fetch_json_with_cli_curl(url, user_agent = user_agent, delay = delay)
    if (!is.null(fallback)) {
      return(fallback)
    }

    stop("Failed to fetch JSON from ", url, call. = FALSE)
  }

  jsonlite::fromJSON(payload, simplifyVector = FALSE)
}

fetch_json_with_cli_curl <- function(url, user_agent, delay = 0) {
  if (delay > 0) {
    Sys.sleep(delay)
  }

  output <- tryCatch(
    system2(
      "curl",
      args = c("--http1.1", "-s", url),
      stdout = TRUE,
      stderr = TRUE
    ),
    error = function(err) NULL
  )

  if (is.null(output)) {
    return(NULL)
  }

  status <- attr(output, "status") %||% 0L
  if (!identical(status, 0L)) {
    return(NULL)
  }

  payload <- paste(output, collapse = "\n")
  if (!nzchar(payload)) {
    return(NULL)
  }

  tryCatch(
    jsonlite::fromJSON(payload, simplifyVector = FALSE),
    error = function(err) NULL
  )
}

build_url <- function(path, query = list()) {
  query <- query[!vapply(query, is.null, logical(1))]
  query <- query[!vapply(query, function(x) length(x) == 0, logical(1))]

  encoded <- map2_chr(
    names(query),
    query,
    ~ sprintf(
      "%s=%s",
      utils::URLencode(.x, reserved = TRUE),
      utils::URLencode(as.character(.y), reserved = TRUE)
    )
  )

  paste0(API_BASE_URL, path, if (length(encoded) > 0) paste0("?", paste(encoded, collapse = "&")) else "")
}

resolve_state_place_id <- function(state, user_agent, delay) {
  state_name <- BRAZILIAN_STATE_NAMES[[state]] %||% NA_character_
  if (is.na(state_name)) {
    stop("Unsupported --state value: ", state, call. = FALSE)
  }

  url <- build_url("/places/autocomplete", query = list(q = state_name))
  payload <- fetch_json_with_cli_curl(url, user_agent = user_agent, delay = delay) %||%
    fetch_json(
      url,
      user_agent = user_agent,
      delay = delay,
      verbose = TRUE
    )

  results <- payload$results %||% list()
  if (length(results) == 0) {
    stop("Could not resolve iNaturalist place for state ", state, ".", call. = FALSE)
  }

  normalized_state_name <- normalize_match_string(state_name)
  place_rank <- function(place) {
    display_name <- place$display_name %||% ""
    name <- place$name %||% ""
    slug <- place$slug %||% ""
    admin_level <- as.integer(place$admin_level %||% NA_integer_)
    place_type <- as.integer(place$place_type %||% NA_integer_)
    normalized_name <- normalize_match_string(name)
    normalized_display_name <- normalize_match_string(display_name)
    normalized_slug <- normalize_match_string(slug)
    score <- 0L

    if (str_detect(display_name, ",\\s*BR$")) {
      score <- score + 1L
    }
    if (identical(admin_level, 10L)) {
      score <- score + 4L
    }
    if (identical(place_type, 8L)) {
      score <- score + 4L
    }
    if (identical(normalized_name, normalized_state_name)) {
      score <- score + 8L
    }
    if (str_detect(normalized_display_name, paste0("^", normalized_state_name, " br$"))) {
      score <- score + 4L
    }
    if (str_detect(normalized_slug, paste0("^", normalized_state_name, " br$"))) {
      score <- score + 2L
    }

    score
  }

  ranked_results <- map_int(results, place_rank)
  chosen_index <- which.max(ranked_results)
  chosen <- if (length(chosen_index) == 1 && ranked_results[[chosen_index]] > 0L) {
    results[[chosen_index]]
  } else {
    NULL
  }

  if (is.null(chosen)) {
    stop("Could not resolve a Brazilian state-level iNaturalist place for ", state, ".", call. = FALSE)
  }

  as.integer(chosen$id)
}

build_wikipedia_url <- function(query = list()) {
  query <- query[!vapply(query, is.null, logical(1))]
  query <- query[!vapply(query, function(x) length(x) == 0, logical(1))]

  encoded <- map2_chr(
    names(query),
    query,
    ~ sprintf(
      "%s=%s",
      utils::URLencode(.x, reserved = TRUE),
      utils::URLencode(as.character(.y), reserved = TRUE)
    )
  )

  paste0(
    WIKIPEDIA_API_BASE_URL,
    if (length(encoded) > 0) paste0("?", paste(encoded, collapse = "&")) else ""
  )
}

normalize_license <- function(x) {
  str_to_lower(x %||% NA_character_)
}

is_allowed_cc_by_license <- function(x) {
  license <- normalize_license(x)
  !is.na(license) && str_starts(license, CC_BY_LICENSE_PREFIX)
}

upgrade_photo_url <- function(url, photo_size) {
  if (is.null(url) || length(url) == 0 || is.na(url) || !nzchar(url)) {
    return(NA_character_)
  }

  str_replace(url, "/(square|small|medium|large|original)\\.", paste0("/", photo_size, "."))
}

first_or_na <- function(x) {
  if (length(x) == 0 || is.null(x)) {
    return(NA_character_)
  }

  x[[1]] %||% NA_character_
}

first_non_empty_paragraph <- function(x) {
  parts <- str_split(x %||% NA_character_, "\\n\\s*\\n")[[1]]
  parts <- str_squish(parts)
  parts <- parts[nzchar(parts)]

  if (length(parts) == 0) {
    return(NA_character_)
  }

  parts[[1]]
}

flatten_ancestor_rows <- function(taxon_id, ancestor_ids) {
  ids <- as.integer(unlist(ancestor_ids %||% list(), use.names = FALSE))

  if (length(ids) == 0) {
    return(tibble(
      taxon_id = integer(),
      ancestor_id = integer()
    ))
  }

  tibble(
    taxon_id = rep(as.integer(taxon_id), length(ids)),
    ancestor_id = ids
  )
}

chunk_vector <- function(x, chunk_size) {
  split(x, ceiling(seq_along(x) / chunk_size))
}

pluck_taxon_photo_urls <- function(taxon_photos, max_photos, photo_size) {
  items <- taxon_photos %||% list()
  if (length(items) == 0) {
    return(character())
  }

  photo_urls <- map_chr(
    keep(items, ~ is_allowed_cc_by_license(.x$photo$license_code)),
    ~ {
      photo <- .x$photo %||% list()
      explicit_url <- switch(
        photo_size,
        original = photo$original_url %||% NA_character_,
        large = photo$large_url %||% NA_character_,
        medium = photo$medium_url %||% NA_character_,
        small = photo$small_url %||% NA_character_,
        thumb = photo$small_url %||% NA_character_,
        square = photo$square_url %||% NA_character_,
        NA_character_
      )

      if (!is.na(explicit_url) && nzchar(explicit_url)) {
        explicit_url
      } else {
        upgrade_photo_url(photo$url %||% NA_character_, photo_size = photo_size)
      }
    }
  )

  photo_urls <- photo_urls[!is.na(photo_urls) & nzchar(photo_urls)]
  unique(photo_urls)[seq_len(min(length(unique(photo_urls)), max_photos))]
}

fetch_taxon_photo_urls_for_species <- function(taxon_id, max_photos, photo_size, user_agent, delay) {
  url <- build_url(
    sprintf("/taxa/%s", taxon_id),
    query = list(
      locale = BRAZILIAN_PORTUGUESE_LOCALE,
      preferred_place_id = BRAZIL_PLACE_ID
    )
  )

  payload <- tryCatch(
    fetch_json(url, user_agent = user_agent, delay = delay, verbose = TRUE),
    error = function(err) NULL
  )

  if (is.null(payload) || length(payload$results %||% list()) == 0) {
    return(character())
  }

  pluck_taxon_photo_urls(
    taxon_photos = payload$results[[1]]$taxon_photos,
    max_photos = max_photos,
    photo_size = photo_size
  )
}

fetch_taxon_metadata_map <- function(taxon_ids, user_agent, delay, chunk_size = 100L) {
  ids <- unique(stats::na.omit(taxon_ids))
  if (length(ids) == 0) {
    return(tibble(
      taxon_id = integer(),
      common_name_pt_br = character(),
      family = character()
    ))
  }

  taxon_metadata <- map_dfr(chunk_vector(ids, chunk_size), function(id_chunk) {
    url <- build_url(
      "/taxa",
      query = list(
        id = paste(id_chunk, collapse = ","),
        per_page = length(id_chunk),
        locale = BRAZILIAN_PORTUGUESE_LOCALE,
        preferred_place_id = BRAZIL_PLACE_ID
      )
    )

    payload <- fetch_json(url, user_agent = user_agent, delay = delay, verbose = TRUE)
    results <- payload$results %||% list()

    map_dfr(results, function(taxon) {
      tibble(
        taxon_id = taxon$id %||% NA_integer_,
        common_name_pt_br = taxon$preferred_common_name %||% NA_character_,
        ancestor_ids = list(as.integer(unlist(taxon$ancestor_ids %||% list(), use.names = FALSE)))
      )
    })
  })

  ancestor_rows <- map_dfr(seq_len(nrow(taxon_metadata)), function(i) {
    flatten_ancestor_rows(
      taxon_id = taxon_metadata$taxon_id[[i]],
      ancestor_ids = taxon_metadata$ancestor_ids[[i]]
    )
  })

  ancestor_lookup <- fetch_taxon_rank_name_map(
    taxon_ids = unique(stats::na.omit(ancestor_rows$ancestor_id)),
    user_agent = user_agent,
    delay = delay,
    chunk_size = chunk_size
  )

  family_map <- ancestor_rows |>
    left_join(ancestor_lookup, by = c("ancestor_id" = "taxon_id")) |>
    filter(rank == "family") |>
    distinct(taxon_id, .keep_all = TRUE) |>
    transmute(taxon_id, family = name)

  taxon_metadata |>
    select(-ancestor_ids) |>
    left_join(family_map, by = "taxon_id")
}

fetch_taxon_rank_name_map <- function(taxon_ids, user_agent, delay, chunk_size = 100L) {
  ids <- unique(stats::na.omit(taxon_ids))
  if (length(ids) == 0) {
    return(tibble(
      taxon_id = integer(),
      rank = character(),
      name = character()
    ))
  }

  map_dfr(chunk_vector(ids, chunk_size), function(id_chunk) {
    url <- build_url(
      "/taxa",
      query = list(
        id = paste(id_chunk, collapse = ","),
        per_page = length(id_chunk)
      )
    )

    payload <- fetch_json(url, user_agent = user_agent, delay = delay, verbose = TRUE)
    results <- payload$results %||% list()

    map_dfr(results, function(taxon) {
      tibble(
        taxon_id = taxon$id %||% NA_integer_,
        rank = taxon$rank %||% NA_character_,
        name = taxon$name %||% NA_character_
      )
    })
  })
}

pick_wikipedia_result <- function(results, query_text) {
  if (length(results) == 0) {
    return(NULL)
  }

  normalized_query <- str_to_lower(str_squish(query_text))
  exact_match <- detect(
    results,
    ~ identical(str_to_lower(str_squish(.x$title %||% "")), normalized_query),
    .default = NULL
  )

  exact_match %||% results[[1]]
}

fetch_wikipedia_description <- function(scientific_name, common_name_pt_br, user_agent, delay) {
  search_terms <- unique(c(scientific_name, common_name_pt_br))
  search_terms <- search_terms[!is.na(search_terms) & nzchar(search_terms)]

  for (term in search_terms) {
    search_url <- build_wikipedia_url(
      list(
        action = "query",
        list = "search",
        srsearch = term,
        srnamespace = 0,
        srlimit = 5,
        format = "json",
        utf8 = 1
      )
    )

    search_payload <- tryCatch(
      fetch_json_with_cli_curl(search_url, user_agent = user_agent, delay = delay),
      error = function(err) NULL
    )

    results <- search_payload$query$search %||% list()
    chosen <- pick_wikipedia_result(results, query_text = term)

    if (is.null(chosen)) {
      next
    }

    page_url <- build_wikipedia_url(
      list(
        action = "query",
        prop = "extracts|info",
        pageids = chosen$pageid,
        exintro = 1,
        explaintext = 1,
        inprop = "url",
        redirects = 1,
        format = "json",
        utf8 = 1
      )
    )

    page_payload <- tryCatch(
      fetch_json_with_cli_curl(page_url, user_agent = user_agent, delay = delay),
      error = function(err) NULL
    )

    pages <- page_payload$query$pages %||% list()
    page <- pages[[1]] %||% NULL
    if (is.null(page)) {
      next
    }

    paragraph <- first_non_empty_paragraph(page$extract %||% NA_character_)
    full_url <- page$fullurl %||% NA_character_

    if (!is.na(paragraph) && nzchar(paragraph)) {
      return(list(
        description_paragraph = paragraph,
        description_url = full_url
      ))
    }
  }

  list(
    description_paragraph = NA_character_,
    description_url = NA_character_
  )
}

pluck_sound_url <- function(observation) {
  sounds <- observation$sounds %||% list()
  if (length(sounds) == 0) {
    return(NA_character_)
  }

  sound <- detect(
    sounds,
    ~ is_allowed_cc_by_license(.x$license_code),
    .default = NULL
  )

  if (is.null(sound)) {
    return(NA_character_)
  }

  sound$file_url %||% NA_character_
}

fetch_species_counts <- function(place_id, per_page, user_agent, delay) {
  page <- 1L
  total_pages <- Inf
  species_rows <- list()

  while (page <= total_pages) {
    url <- build_url(
      "/observations/species_counts",
      query = list(
        place_id = place_id,
        taxon_id = BIRD_TAXON_ID,
        per_page = per_page,
        page = page
      )
    )

    payload <- fetch_json(url, user_agent = user_agent, delay = delay, verbose = TRUE)
    total_results <- payload$total_results %||% 0L
    total_pages <- max(1L, ceiling(total_results / per_page))

    results <- payload$results %||% list()
    if (length(results) == 0) {
      break
    }

    species_rows[[length(species_rows) + 1L]] <- map_dfr(results, function(item) {
      taxon <- item$taxon %||% list()

      tibble(
        taxon_id = taxon$id %||% NA_integer_,
        rank = taxon$rank %||% NA_character_,
        common_name = taxon$preferred_common_name %||% NA_character_,
        scientific_name = taxon$name %||% NA_character_,
        observation_count = item$count %||% NA_integer_
      )
    })

    message(sprintf("Fetched species page %s/%s", page, total_pages))
    page <- page + 1L
  }

  bind_rows(species_rows) |>
    filter(!is.na(taxon_id), !is.na(scientific_name), rank == "species") |>
    distinct(taxon_id, .keep_all = TRUE) |>
    select(-rank)
}

fetch_media_page <- function(taxon_id, place_id, media_flag, per_page, page, user_agent, delay) {
  query <- list(
    place_id = place_id,
    taxon_id = taxon_id,
    per_page = per_page,
    page = page,
    order = "desc",
    order_by = "observed_on",
    observations_by = "species",
    preferred_place_id = BRAZIL_PLACE_ID,
    locale = BRAZILIAN_PORTUGUESE_LOCALE
  )
  query[[media_flag]] <- "true"

  url <- build_url("/observations", query = query)

  tryCatch(
    fetch_json(url, user_agent = user_agent, delay = delay),
    error = function(err) NULL
  )
}

fetch_sound_url_for_species <- function(taxon_id, place_id, per_page, max_media_pages, user_agent, delay) {
  page <- 1L

  while (page <= max_media_pages) {
    payload <- fetch_media_page(
      taxon_id = taxon_id,
      place_id = place_id,
      media_flag = "sounds",
      per_page = per_page,
      page = page,
      user_agent = user_agent,
      delay = delay
    )

    if (is.null(payload)) {
      break
    }

    observations <- payload$results %||% list()
    if (length(observations) == 0) {
      break
    }

    for (observation in observations) {
      sound_url <- pluck_sound_url(observation)
      if (!is.na(sound_url)) {
        return(sound_url)
      }
    }

    if (length(observations) < per_page) {
      break
    }

    page <- page + 1L
  }

  NA_character_
}

enrich_species <- function(species_row, taxon_metadata, place_id, max_photos, photo_size, per_page, max_media_pages, user_agent, delay, index, total) {
  message(sprintf("[%s/%s] %s (%s)", index, total, species_row$common_name, species_row$scientific_name))

  photo_urls <- fetch_taxon_photo_urls_for_species(
    taxon_id = species_row$taxon_id,
    max_photos = max_photos,
    photo_size = photo_size,
    user_agent = user_agent,
    delay = delay
  )
  sound_url <- fetch_sound_url_for_species(
    taxon_id = species_row$taxon_id,
    place_id = place_id,
    per_page = per_page,
    max_media_pages = max_media_pages,
    user_agent = user_agent,
    delay = delay
  )
  metadata_row <- filter(taxon_metadata, taxon_id == species_row$taxon_id)
  wikipedia <- fetch_wikipedia_description(
    scientific_name = species_row$scientific_name,
    common_name_pt_br = first_or_na(metadata_row$common_name_pt_br),
    user_agent = user_agent,
    delay = delay
  )

  tibble(
    common_name = coalesce(
      first_or_na(metadata_row$common_name_pt_br),
      species_row$common_name
    ),
    scientific_name = species_row$scientific_name,
    family = first_or_na(metadata_row$family),
    photo_urls = list(photo_urls),
    sound_url = sound_url,
    description_paragraph = wikipedia$description_paragraph,
    description_url = wikipedia$description_url
  ) |>
    normalize_photo_urls_column()
}

estimate_request_count <- function(species_count, max_media_pages) {
  species_pages <- ceiling(species_count / 200)
  taxa_pages <- ceiling(species_count / 100)

  species_pages + taxa_pages + species_count * (max_media_pages + 3L)
}

list_cache_parquet_paths <- function(root_dir) {
  paths <- list.files(
    root_dir,
    pattern = "^inaturalist_birds_.*\\.parquet$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  paths[!str_detect(basename(paths), "_sample\\.parquet$")]
}

empty_birds_tbl <- function() {
  tibble(
    common_name = character(),
    scientific_name = character(),
    family = character(),
    photo_urls = list(),
    sound_url = character(),
    description_paragraph = character(),
    description_url = character()
  )
}

normalize_photo_urls_value <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(character())
  }

  if (is.list(x)) {
    x <- unlist(x, recursive = TRUE, use.names = FALSE)
  }

  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]
  unique(x)
}

normalize_photo_urls_column <- function(x) {
  if (!("photo_urls" %in% names(x))) {
    return(x)
  }

  normalized <- map(x$photo_urls, normalize_photo_urls_value)
  x$photo_urls <- unname(as.list(normalized))
  x
}

ensure_output_columns <- function(x) {
  row_count <- nrow(x)
  defaults <- list(
    common_name = rep(NA_character_, row_count),
    scientific_name = rep(NA_character_, row_count),
    family = rep(NA_character_, row_count),
    photo_urls = rep(list(character()), row_count),
    sound_url = rep(NA_character_, row_count),
    description_paragraph = rep(NA_character_, row_count),
    description_url = rep(NA_character_, row_count)
  )

  for (column in setdiff(names(defaults), names(x))) {
    x[[column]] <- defaults[[column]]
  }

  x |>
    select(all_of(OUTPUT_COLUMNS)) |>
    normalize_photo_urls_column()
}

load_existing_birds_cache <- function(root_dir) {
  cache_paths <- list_cache_parquet_paths(root_dir)
  if (length(cache_paths) == 0) {
    return(empty_birds_tbl())
  }

  cache_parts <- map(cache_paths, function(path) {
    tryCatch(
      arrow::read_parquet(path) |>
        as_tibble() |>
        select(any_of(OUTPUT_COLUMNS)) |>
        ensure_output_columns(),
      error = function(err) {
        message("Skipping unreadable cache parquet: ", path)
        NULL
      }
    )
  })

  cache_parts <- compact(cache_parts)
  if (length(cache_parts) == 0) {
    return(empty_birds_tbl())
  }

  cache <- bind_rows(cache_parts)

  if (is.null(cache) || nrow(cache) == 0) {
    return(empty_birds_tbl())
  }

  cache |>
    ensure_output_columns() |>
    filter(!is.na(scientific_name), nzchar(scientific_name)) |>
    distinct(scientific_name, .keep_all = TRUE)
}

main <- function() {
  opts <- parse_args(commandArgs(trailingOnly = TRUE))
  if (!isTRUE(opts$place_id_explicitly_set)) {
    opts$place_id <- resolve_state_place_id(
      state = opts$state,
      user_agent = opts$user_agent,
      delay = 0
    )
  }

  dir.create(dirname(opts$output), recursive = TRUE, showWarnings = FALSE)

  message("Fetching bird species observed in ", BRAZILIAN_STATE_NAMES[[opts$state]], " state from iNaturalist...")
  species <- fetch_species_counts(
    place_id = opts$place_id,
    per_page = opts$per_page,
    user_agent = opts$user_agent,
    delay = opts$delay
  )

  if (!is.na(opts$limit)) {
    species <- slice_head(species, n = opts$limit)
  }

  existing_cache <- load_existing_birds_cache(file.path("data", "processed"))
  cached_species <- semi_join(species, existing_cache, by = "scientific_name")
  missing_species <- anti_join(species, existing_cache, by = "scientific_name")

  message("Reused ", nrow(cached_species), " species from existing parquet files.")
  message("Need to query ", nrow(missing_species), " species not present in cache.")

  estimated_requests <- estimate_request_count(
    species_count = nrow(missing_species),
    max_media_pages = opts$max_media_pages
  )

  message("Estimated API requests for this run: ", estimated_requests)
  if (estimated_requests > opts$daily_request_budget) {
    stop(
      sprintf(
        paste(
          "Estimated request count (%s) exceeds --daily-request-budget (%s).",
          "Lower --max-media-pages or use --limit to stay within iNaturalist guidance."
        ),
        estimated_requests,
        opts$daily_request_budget
      ),
      call. = FALSE
    )
  }

  new_birds <- empty_birds_tbl()
  if (nrow(missing_species) > 0) {
    message("Fetching Brazilian Portuguese common names and taxonomic families for missing species...")
    taxon_metadata <- fetch_taxon_metadata_map(
      missing_species$taxon_id,
      user_agent = opts$user_agent,
      delay = opts$delay
    )

    message("Fetching CC-BY media for ", nrow(missing_species), " uncached species...")
    new_birds <- map_dfr(seq_len(nrow(missing_species)), function(i) {
      enrich_species(
        species_row = missing_species[i, ],
        taxon_metadata = taxon_metadata,
        place_id = opts$place_id,
        max_photos = opts$max_photos,
        photo_size = opts$photo_size,
        per_page = opts$per_page,
        max_media_pages = opts$max_media_pages,
        user_agent = opts$user_agent,
        delay = opts$delay,
        index = i,
        total = nrow(missing_species)
      )
    })
    new_birds <- normalize_photo_urls_column(new_birds)
  }

  cached_birds <- existing_cache |>
    semi_join(species, by = "scientific_name") |>
    normalize_photo_urls_column()
  resolved_birds <- if (nrow(new_birds) > 0) {
    bind_rows(
      normalize_photo_urls_column(cached_birds),
      normalize_photo_urls_column(new_birds)
    ) |>
      distinct(scientific_name, .keep_all = TRUE)
  } else {
    cached_birds
  }

  birds <- species |>
    select(scientific_name) |>
    left_join(resolved_birds, by = "scientific_name") |>
    select(all_of(OUTPUT_COLUMNS)) |>
    normalize_photo_urls_column()

  arrow::write_parquet(birds, opts$output)
  message("Saved parquet file to ", opts$output)
}

if (sys.nframe() == 0) {
  main()
}
