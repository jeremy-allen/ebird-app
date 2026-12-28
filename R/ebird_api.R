# eBird API helpers for the Shiny sightings atlas
# Reads EBIRD_KEY from the environment (local ~/.Renviron or Posit Connect Cloud Variables).

library(httr2)
library(tibble)
library(dplyr)
library(lubridate)
library(htmltools)

.ebird_cache <- new.env(parent = emptyenv())

ebird_key_configured <- function() {
  nzchar(trimws(Sys.getenv("EBIRD_KEY")))
}

.ebird_req <- function() {
  api_key <- trimws(Sys.getenv("EBIRD_KEY"))
  if (!nzchar(api_key)) {
    stop(
      "EBIRD_KEY environment variable is not set. ",
      "Add EBIRD_KEY to ~/.Renviron locally or to Variables in Posit Connect Cloud."
    )
  }

  request("https://api.ebird.org/v2") |>
    req_headers("x-ebirdapitoken" = api_key) |>
    req_timeout(30) |>
    req_error(body = function(resp) {
      paste0("eBird API error (", resp_status(resp), "): ", resp_body_string(resp))
    })
}

# Fetch and cache the full eBird taxonomy (~18k taxa) for the worker lifetime.
fetch_taxonomy <- function(force = FALSE) {
  if (!force && exists("taxonomy", envir = .ebird_cache, inherits = FALSE)) {
    return(get("taxonomy", envir = .ebird_cache, inherits = FALSE))
  }

  raw <- .ebird_req() |>
    req_url_path_append("ref/taxonomy/ebird") |>
    req_url_query(fmt = "json") |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)

  tax <- tibble(
    species_code = as.character(raw$speciesCode),
    common_name  = as.character(raw$comName),
    sci_name     = as.character(raw$sciName),
    order        = as.character(raw$order %||% NA_character_),
    family       = as.character(raw$familyComName %||% NA_character_),
    category     = as.character(raw$category %||% NA_character_)
  )
  attr(tax, "search_index") <- list(
    com_low    = tolower(tax$common_name),
    sci_low    = tolower(tax$sci_name),
    code_low   = tolower(tax$species_code),
    com_nchar  = nchar(tax$common_name),
    is_species = ifelse(tax$category == "species", 0L, 1L)
  )

  assign("taxonomy", tax, envir = .ebird_cache)
  tax
}

# Pre-warm the worker-scoped taxonomy cache silently when EBIRD_KEY is configured.
warm_taxonomy_cache <- function() {
  if (!ebird_key_configured()) return(invisible(FALSE))
  if (exists("taxonomy", envir = .ebird_cache, inherits = FALSE)) return(invisible(TRUE))
  tryCatch({
    fetch_taxonomy()
    invisible(TRUE)
  }, error = function(e) {
    invisible(FALSE)
  })
}

# Rank species matches by common name, species code, or scientific name.
search_species <- function(query, taxonomy, max_results = 40) {
  q <- trimws(query)
  if (!nzchar(q)) {
    empty <- taxonomy[0, ]
    attr(empty, "search_index") <- NULL
    return(empty)
  }

  idx <- attr(taxonomy, "search_index", exact = TRUE)
  has_idx <- is.list(idx) && identical(length(idx$com_low), nrow(taxonomy))

  q_low    <- tolower(q)
  com_low  <- if (has_idx) idx$com_low  else tolower(taxonomy$common_name)
  sci_low  <- if (has_idx) idx$sci_low  else tolower(taxonomy$sci_name)
  code_low <- if (has_idx) idx$code_low else tolower(taxonomy$species_code)

  exact_code <- code_low == q_low
  exact_com  <- com_low == q_low
  starts_com <- startsWith(com_low, q_low)
  has_com    <- grepl(q_low, com_low, fixed = TRUE)
  has_sci    <- grepl(q_low, sci_low, fixed = TRUE)

  matched <- exact_code | exact_com | starts_com | has_com | has_sci
  if (!any(matched)) {
    empty <- taxonomy[0, ]
    attr(empty, "search_index") <- NULL
    return(empty)
  }

  hit_idx <- which(matched)
  rank_vec <- ifelse(
    exact_com[hit_idx] | exact_code[hit_idx], 1L,
    ifelse(
      starts_com[hit_idx], 2L,
      ifelse(has_com[hit_idx], 3L, 4L)
    )
  )
  is_sp_vec <- if (has_idx) idx$is_species[hit_idx] else ifelse(taxonomy$category[hit_idx] == "species", 0L, 1L)
  nchar_vec <- if (has_idx) idx$com_nchar[hit_idx]  else nchar(taxonomy$common_name[hit_idx])

  ord <- order(rank_vec, is_sp_vec, nchar_vec, taxonomy$common_name[hit_idx])
  if (length(ord) > max_results) {
    ord <- ord[seq_len(max_results)]
  }

  out <- taxonomy[hit_idx[ord], , drop = FALSE]
  attr(out, "search_index") <- NULL
  out
}

# Parse eBird obsDt ("YYYY-MM-DD HH:MM" or "YYYY-MM-DD") safely.
.parse_obs_time <- function(obs_dt_raw) {
  has_time <- grepl("\\d{4}-\\d{2}-\\d{2}\\s+\\d{2}:\\d{2}", obs_dt_raw)
  out <- rep("Time not recorded", length(obs_dt_raw))
  if (any(has_time)) {
    parsed <- suppressWarnings(ymd_hm(obs_dt_raw[has_time], quiet = TRUE))
    valid <- !is.na(parsed)
    if (any(valid)) {
      formatted <- format(parsed[valid], "%I:%M %p")
      out[has_time][valid] <- sub("^0", "", formatted)
    }
  }
  out
}

.format_recency_label <- function(days_ago) {
  ifelse(
    is.na(days_ago), "Unknown date",
    ifelse(
      days_ago <= 0, "Today",
      ifelse(days_ago == 1, "Yesterday", paste0(days_ago, " days ago"))
    )
  )
}

.recency_bucket <- function(days_ago) {
  case_when(
    is.na(days_ago) ~ "15-30 days",
    days_ago <= 3   ~ "0-3 days",
    days_ago <= 14  ~ "4-14 days",
    TRUE            ~ "15-30 days"
  )
}

# Museum monochrome + vermilion / archival slate palette
.recency_color <- function(bucket) {
  case_when(
    bucket == "0-3 days"  ~ "#C24127",
    bucket == "4-14 days" ~ "#2F5B78",
    TRUE                  ~ "#8C897F"
  )
}

# Lighter accent variants for legibility on the sumi-ink (#141413) placard
.placard_accent <- function(bucket) {
  case_when(
    bucket == "0-3 days"  ~ "#E56B4E",
    bucket == "4-14 days" ~ "#84B2CE",
    TRUE                  ~ "#A6A298"
  )
}

# Build gallery sumi-ink HTML placard for hover tooltip or click popup (XSS-safe).
build_report_card_html <- function(
  loc_name,
  state_abbr,
  location_type,
  location_private,
  common_name,
  sci_name,
  species_code,
  count_label,
  obs_date_label,
  obs_time_label,
  recency_label,
  placard_accent,
  lat,
  lng,
  obs_valid,
  obs_reviewed,
  loc_id,
  sub_id,
  checklist_url,
  hotspot_url,
  maps_url,
  interactive = FALSE
) {
  status_vec <- ifelse(
    !is.na(obs_valid) & obs_valid & !is.na(obs_reviewed) & obs_reviewed,
    "Valid &middot; Reviewed",
    ifelse(
      !is.na(obs_valid) & obs_valid,
      "Valid",
      ifelse(!is.na(obs_reviewed) & obs_reviewed, "Reviewed", "Unverified")
    )
  )

  coords_text <- sprintf("%.4f, %.4f", lat, lng)
  header_pad_right <- if (interactive) "padding-right: 24px;" else ""

  footer_html <- if (interactive) {
    hotspot_btn <- ifelse(
      !location_private & nzchar(hotspot_url),
      paste0(
        "<a class='pl-link' href='", htmlEscape(hotspot_url, attribute = TRUE),
        "' target='_blank' rel='noopener noreferrer'>Hotspot &#8599;</a>"
      ),
      ""
    )
    paste0(
      "<div class='pl-rule pl-actions'>",
      "<a class='pl-link' href='", htmlEscape(checklist_url, attribute = TRUE),
      "' target='_blank' rel='noopener noreferrer'>Checklist &#8599;</a>",
      hotspot_btn,
      "<a class='pl-link' href='", htmlEscape(maps_url, attribute = TRUE),
      "' target='_blank' rel='noopener noreferrer'>Directions &#8599;</a>",
      "</div>"
    )
  } else {
    "<div class='pl-hint'>Click point to pin links and read observer notes</div>"
  }

  paste0(
    "<div class='museum-placard'>",
      "<div class='pl-top' style='", header_pad_right, "'>",
        "<span class='pl-meta-top'>", htmlEscape(state_abbr), " &middot; ", htmlEscape(location_type), "</span>",
        "<span class='pl-recency' style='color:", placard_accent, ";'>", htmlEscape(recency_label), "</span>",
      "</div>",
      "<div class='pl-rule pl-head'>",
        "<div class='pl-loc'>", htmlEscape(loc_name), "</div>",
        "<div class='pl-species'>",
          "<span class='pl-sp-text'>", htmlEscape(common_name), " &middot; <em>", htmlEscape(sci_name), "</em></span>",
          "<span class='pl-code' style='color:", placard_accent, ";'>", htmlEscape(species_code), "</span>",
        "</div>",
      "</div>",
      "<div class='pl-rule pl-grid'>",
        "<div class='pl-cell'>",
          "<div class='pl-label'>Count</div>",
          "<div class='pl-val'>", htmlEscape(count_label), "</div>",
        "</div>",
        "<div class='pl-cell'>",
          "<div class='pl-label'>Observed</div>",
          "<div class='pl-val'>", htmlEscape(obs_date_label), "</div>",
          "<div class='pl-sub'>", htmlEscape(obs_time_label), "</div>",
        "</div>",
        "<div class='pl-cell'>",
          "<div class='pl-label'>Coordinates</div>",
          "<div class='pl-val pl-soft'>", htmlEscape(coords_text), "</div>",
        "</div>",
        "<div class='pl-cell'>",
          "<div class='pl-label'>Status</div>",
          "<div class='pl-val pl-soft'>", status_vec, "</div>",
        "</div>",
      "</div>",
      "<div class='pl-rule pl-ids'>",
        "<span>Location ", htmlEscape(loc_id), "</span>",
        "<span>Checklist ", htmlEscape(sub_id), "</span>",
      "</div>",
      footer_html,
    "</div>"
  )
}

# Build an eBird recent-sightings request for one species/region/window.
.build_sightings_req <- function(species_code, region, days) {
  .ebird_req() |>
    req_url_path_append("data/obs", region, "recent", species_code) |>
    req_url_query(back = days)
}

# Normalize raw eBird recent-sightings JSON into a typed tibble (with exact empty-schema parity).
.parse_sightings_raw <- function(raw, species_code, region) {
  state_abbr <- sub("^US-", "", region)

  if (length(raw) == 0 || (is.data.frame(raw) && nrow(raw) == 0)) {
    return(tibble(
      species_code     = character(),
      common_name      = character(),
      sci_name         = character(),
      region_code      = character(),
      state_abbr       = character(),
      loc_id           = character(),
      loc_name         = character(),
      location_private = logical(),
      location_type    = character(),
      obs_dt_raw       = character(),
      obs_date         = as.Date(character()),
      obs_date_label   = character(),
      obs_time_label   = character(),
      days_ago         = integer(),
      recency_bucket   = character(),
      recency_label    = character(),
      how_many         = integer(),
      count_label      = character(),
      lat              = numeric(),
      lng              = numeric(),
      sub_id           = character(),
      obs_valid        = logical(),
      obs_reviewed     = logical(),
      checklist_url    = character(),
      hotspot_url      = character(),
      maps_url         = character(),
      marker_color     = character(),
      placard_color    = character(),
      marker_radius    = numeric(),
      stroke_color     = character(),
      stroke_width     = numeric(),
      tooltip_html     = character(),
      popup_html       = character()
    ))
  }

  col_or <- function(df, name, default) {
    if (name %in% names(df)) df[[name]] else rep(default, nrow(df))
  }

  obs_dt_raw <- as.character(col_or(raw, "obsDt", NA_character_))
  obs_date   <- as.Date(substr(obs_dt_raw, 1, 10))
  days_ago   <- as.integer(Sys.Date() - obs_date)
  how_many   <- suppressWarnings(as.integer(col_or(raw, "howMany", NA_integer_)))
  loc_priv   <- as.logical(col_or(raw, "locationPrivate", FALSE))
  loc_priv[is.na(loc_priv)] <- FALSE

  lat <- as.numeric(col_or(raw, "lat", NA_real_))
  lng <- as.numeric(col_or(raw, "lng", NA_real_))
  loc_id <- as.character(col_or(raw, "locId", ""))
  sub_id <- as.character(col_or(raw, "subId", ""))

  tibble(
    species_code     = as.character(col_or(raw, "speciesCode", species_code)),
    common_name      = as.character(col_or(raw, "comName", "")),
    sci_name         = as.character(col_or(raw, "sciName", "")),
    region_code      = rep(region, nrow(raw)),
    state_abbr       = rep(state_abbr, nrow(raw)),
    loc_id           = loc_id,
    loc_name         = as.character(col_or(raw, "locName", "Unknown location")),
    location_private = loc_priv,
    location_type    = ifelse(loc_priv, "Private location", "Public hotspot"),
    obs_dt_raw       = obs_dt_raw,
    obs_date         = obs_date,
    obs_date_label   = ifelse(is.na(obs_date), "Unknown date", format(obs_date, "%b %d, %Y")),
    obs_time_label   = .parse_obs_time(obs_dt_raw),
    days_ago         = days_ago,
    recency_bucket   = .recency_bucket(days_ago),
    recency_label    = .format_recency_label(days_ago),
    how_many         = how_many,
    count_label      = ifelse(
      is.na(how_many), "Present (X)",
      ifelse(how_many == 1L, "1 bird", paste(how_many, "birds"))
    ),
    lat              = lat,
    lng              = lng,
    sub_id           = sub_id,
    obs_valid        = as.logical(col_or(raw, "obsValid", TRUE)),
    obs_reviewed     = as.logical(col_or(raw, "obsReviewed", FALSE)),
    checklist_url    = paste0("https://ebird.org/checklist/", sub_id),
    hotspot_url      = ifelse(!loc_priv & nzchar(loc_id), paste0("https://ebird.org/hotspot/", loc_id), ""),
    maps_url         = sprintf("https://www.google.com/maps/search/?api=1&query=%.6f,%.6f", lat, lng)
  ) |>
    filter(!is.na(lat), !is.na(lng)) |>
    mutate(
      marker_color  = .recency_color(recency_bucket),
      placard_color = .placard_accent(recency_bucket),
      marker_radius = pmin(11.5, pmax(5.5, 5.5 + log1p(coalesce(how_many, 1L)) * 1.85)),
      stroke_color  = ifelse(location_private, "#F4F3EC", "#141413"),
      stroke_width  = ifelse(location_private, 1.2, 1.8),
      tooltip_html  = build_report_card_html(
        loc_name, state_abbr, location_type, location_private,
        common_name, sci_name, species_code,
        count_label, obs_date_label, obs_time_label,
        recency_label, placard_color,
        lat, lng, obs_valid, obs_reviewed,
        loc_id, sub_id, checklist_url, hotspot_url, maps_url,
        interactive = FALSE
      ),
      popup_html    = build_report_card_html(
        loc_name, state_abbr, location_type, location_private,
        common_name, sci_name, species_code,
        count_label, obs_date_label, obs_time_label,
        recency_label, placard_color,
        lat, lng, obs_valid, obs_reviewed,
        loc_id, sub_id, checklist_url, hotspot_url, maps_url,
        interactive = TRUE
      )
    ) |>
    arrange(desc(obs_date), desc(coalesce(how_many, 0L)))
}

# Fetch last `days` (1-30) of reports for one species in one region (10-min cache).
fetch_recent_sightings <- function(species_code, region = "US-GA", days = 7, cache_ttl_sec = 600) {
  days <- max(1L, min(30L, as.integer(days)))
  region <- trimws(toupper(region))

  cache_key <- paste("obs", species_code, region, days, sep = "_")
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    cached <- get(cache_key, envir = .ebird_cache, inherits = FALSE)
    if (as.numeric(difftime(Sys.time(), cached$fetched_at, units = "secs")) < cache_ttl_sec) {
      return(cached$data)
    }
  }

  raw <- .build_sightings_req(species_code, region, days) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)

  out <- .parse_sightings_raw(raw, species_code, region)
  assign(cache_key, list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
  out
}

# Fetch and combine reports across one or more eBird regions in parallel (10-min cache per region).
fetch_multi_region_sightings <- function(species_code, regions = "US-GA", days = 7, cache_ttl_sec = 600) {
  days <- max(1L, min(30L, as.integer(days)))
  regions <- unique(trimws(toupper(regions)))
  regions <- regions[nzchar(regions)]
  if (length(regions) == 0) regions <- "US-GA"

  dfs <- vector("list", length(regions))
  names(dfs) <- regions
  pending_regions <- character()
  pending_reqs <- list()

  for (r in regions) {
    cache_key <- paste("obs", species_code, r, days, sep = "_")
    hit <- NULL
    if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
      cached <- get(cache_key, envir = .ebird_cache, inherits = FALSE)
      if (as.numeric(difftime(Sys.time(), cached$fetched_at, units = "secs")) < cache_ttl_sec) {
        hit <- cached$data
      }
    }
    if (!is.null(hit)) {
      dfs[[r]] <- hit
    } else {
      pending_regions <- c(pending_regions, r)
      pending_reqs <- c(pending_reqs, list(.build_sightings_req(species_code, r, days)))
    }
  }

  if (length(pending_reqs) == 1L) {
    r <- pending_regions[1]
    raw <- req_perform(pending_reqs[[1]]) |> resp_body_json(simplifyVector = TRUE)
    out <- .parse_sightings_raw(raw, species_code, r)
    assign(paste("obs", species_code, r, days, sep = "_"), list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
    dfs[[r]] <- out
  } else if (length(pending_reqs) > 1L) {
    resps <- req_perform_parallel(pending_reqs, on_error = "stop", progress = FALSE)
    for (i in seq_along(pending_regions)) {
      r <- pending_regions[i]
      raw <- resp_body_json(resps[[i]], simplifyVector = TRUE)
      out <- .parse_sightings_raw(raw, species_code, r)
      assign(paste("obs", species_code, r, days, sep = "_"), list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
      dfs[[r]] <- out
    }
  }

  bind_rows(dfs) |>
    distinct(sub_id, loc_id, .keep_all = TRUE) |>
    arrange(desc(obs_date), desc(coalesce(how_many, 0L)))
}

# Fetch full checklist metadata & species notes on demand for a clicked report.
fetch_checklist_details <- function(sub_id, species_code) {
  cache_key <- paste0("cl_", sub_id, "_", species_code)
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .ebird_cache, inherits = FALSE))
  }

  cl <- .ebird_req() |>
    req_url_path_append("product/checklist/view", sub_id) |>
    req_perform() |>
    resp_body_json(simplifyVector = FALSE)

  sp_obs <- Filter(function(o) identical(o$speciesCode, species_code), cl$obs)
  sp_comments <- NULL
  if (length(sp_obs) > 0 && !is.null(sp_obs[[1]]$comments)) {
    sp_comments <- trimws(as.character(sp_obs[[1]]$comments))
    if (!nzchar(sp_comments)) sp_comments <- NULL
  }

  cl_comments <- if (!is.null(cl$comments)) {
    txt <- trimws(as.character(cl$comments))
    if (nzchar(txt)) txt else NULL
  } else {
    NULL
  }

  duration_hrs <- if (!is.null(cl$durationHrs)) as.numeric(cl$durationHrs) else NA_real_
  distance_km  <- if (!is.null(cl$effortDistanceKm)) as.numeric(cl$effortDistanceKm) else NA_real_
  protocol_map <- c(
    P21 = "Stationary",
    P22 = "Traveling",
    P20 = "Incidental",
    P23 = "Area",
    P62 = "Historical"
  )
  proto_code <- as.character(cl$protocolId %||% "")
  protocol_label <- unname(protocol_map[proto_code])
  if (is.na(protocol_label) || !nzchar(protocol_label)) {
    protocol_label <- if (nzchar(proto_code)) proto_code else "Unknown"
  }

  details <- list(
    sub_id             = sub_id,
    observer           = as.character(cl$userDisplayName %||% "Anonymous observer"),
    obs_dt             = as.character(cl$obsDt %||% ""),
    protocol           = protocol_label,
    duration_min       = if (!is.na(duration_hrs)) round(duration_hrs * 60) else NA_real_,
    distance_mi        = if (!is.na(distance_km)) round(distance_km * 0.621371, 2) else NA_real_,
    num_species        = length(cl$obs),
    checklist_comments = cl_comments,
    species_comments   = sp_comments
  )

  assign(cache_key, details, envir = .ebird_cache)
  details
}

gemini_key_configured <- function() {
  nzchar(trimws(Sys.getenv("GEMINI_API_KEY")))
}

# Infer a Gemini-supported image MIME type from a public URL's path extension.
.infer_image_mime <- function(url) {
  clean <- sub("[?#].*$", "", tolower(trimws(as.character(url %||% ""))))
  if (grepl("\\.(jpe?g)$", clean)) return("image/jpeg")
  if (grepl("\\.png$", clean))     return("image/png")
  if (grepl("\\.webp$", clean))    return("image/webp")
  if (grepl("\\.gif$", clean))     return("image/gif")
  NULL
}

# Download an image and base64-encode it for inline fallback when direct URI fetch isn't possible.
.fetch_image_inline <- function(url) {
  img_resp <- request(url) |>
    req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
    req_timeout(8) |>
    req_perform()

  raw_bytes <- resp_body_raw(img_resp)
  if (length(raw_bytes) == 0 || length(raw_bytes) > 10 * 1024 * 1024) {
    return(NULL)
  }

  mime_type <- tolower(resp_content_type(img_resp))
  allowed_mimes <- c("image/jpeg", "image/png", "image/webp", "image/gif")
  if (!mime_type %in% allowed_mimes) {
    if (grepl("^image/", mime_type)) {
      mime_type <- "image/jpeg"
    } else {
      return(NULL)
    }
  }

  list(
    data      = gsub("[\r\n]", "", base64enc::base64encode(raw_bytes)),
    mime_type = mime_type
  )
}

# Resolve optional GEMINI_EYE_RESOLUTION env override (defaults to "medium": 560 image tokens).
.gemini_eye_resolution <- function() {
  res <- tolower(trimws(Sys.getenv("GEMINI_EYE_RESOLUTION")))
  if (res %in% c("low", "medium", "high", "ultra_high")) res else "medium"
}

# Extract the trailing model_output text from a Gemini Interactions API v1 response.
.extract_interaction_text <- function(resp_body) {
  steps <- resp_body$steps %||% list()
  if (length(steps) == 0) return(NULL)
  for (i in rev(seq_along(steps))) {
    step <- steps[[i]]
    if (identical(step$type, "model_output")) {
      content <- step$content %||% list()
      texts <- vapply(content, function(item) {
        if (identical(item$type, "text") && !is.null(item$text)) {
          as.character(item$text)
        } else {
          ""
        }
      }, character(1))
      joined <- trimws(paste(texts[nzchar(texts)], collapse = ""))
      if (nzchar(joined)) return(joined)
    }
  }
  NULL
}

# Fast zero-output-token eye locator via Gemini Decisions API (v1beta/decisions).
# Evaluates visibility (noul) plus 10-band horizontal & vertical ordered rubrics (score)
# in one forward pass, using the probability-weighted expected score for smooth [0, 1] coords.
.detect_bird_eye_decision <- function(url, common_name, api_key, model) {
  bird_label <- trimws(as.character(common_name %||% ""))
  subject <- if (nzchar(bird_label)) paste0("the ", bird_label) else "the primary bird"
  resolution <- .gemini_eye_resolution()
  n_bins <- 10L

  x_criteria <- c(
    "0-10% from left edge (far left)",
    "10-20% from left edge",
    "20-30% from left edge",
    "30-40% from left edge (left of center)",
    "40-50% from left edge (just left of center)",
    "50-60% from left edge (just right of center)",
    "60-70% from left edge (right of center)",
    "70-80% from left edge",
    "80-90% from left edge",
    "90-100% from left edge (far right)"
  )
  y_criteria <- c(
    "0-10% from top edge (very top)",
    "10-20% from top edge (upper)",
    "20-30% from top edge (upper third)",
    "30-40% from top edge (above center)",
    "40-50% from top edge (just above center)",
    "50-60% from top edge (just below center)",
    "60-70% from top edge (below center)",
    "70-80% from top edge (lower third)",
    "80-90% from top edge (lower)",
    "90-100% from top edge (very bottom)"
  )

  questions <- list(
    eye_visible = list(
      type = "noul",
      instructions = paste0("Is ", subject, "'s eye or head visible in this photograph?"),
      criteria = list(
        true_description  = "The bird's eye or head can be located in the image.",
        false_description = "No bird is present, or the bird's head is completely out of frame or obscured."
      )
    ),
    eye_x = list(
      type = "score",
      instructions = paste0(
        "Measure the horizontal position of ", subject, "'s visible eye from the LEFT edge (0%) ",
        "to the RIGHT edge (100%) of the photograph. If the eye is turned away, use the center of the bird's head."
      ),
      criteria = x_criteria
    ),
    eye_y = list(
      type = "score",
      instructions = paste0(
        "Measure the vertical position of ", subject, "'s visible eye from the TOP edge (0%) ",
        "to the BOTTOM edge (100%) of the photograph. If the eye is turned away, use the center of the bird's head."
      ),
      criteria = y_criteria
    )
  )

  call_decisions <- function(image_block) {
    body <- list(
      model     = model,
      input     = list(image_block),
      questions = questions
    )
    request("https://generativelanguage.googleapis.com/v1beta/decisions") |>
      req_headers("x-goog-api-key" = api_key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(12) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)
  }

  resp_json <- NULL
  uri_mime <- .infer_image_mime(url)
  if (grepl("^https://", url, ignore.case = TRUE) && !is.null(uri_mime)) {
    resp_json <- tryCatch(
      call_decisions(list(
        type       = "image",
        uri        = url,
        mime_type  = uri_mime,
        resolution = resolution
      )),
      error = function(e) NULL
    )
  }

  if (is.null(resp_json)) {
    inline <- .fetch_image_inline(url)
    if (is.null(inline)) return(NULL)
    resp_json <- call_decisions(list(
      type       = "image",
      data       = inline$data,
      mime_type  = inline$mime_type,
      resolution = resolution
    ))
  }

  answers <- resp_json$answers
  if (is.null(answers)) return(NULL)

  vis_prob <- suppressWarnings(as.numeric(answers$eye_visible$noul %||% NA_real_))
  if (length(vis_prob) == 1L && !is.na(vis_prob) && vis_prob < 0.5) {
    return(NULL)
  }

  sx <- suppressWarnings(as.numeric(answers$eye_x$score %||% NA_real_))
  sy <- suppressWarnings(as.numeric(answers$eye_y$score %||% NA_real_))
  if (length(sx) != 1L || length(sy) != 1L || is.na(sx) || is.na(sy)) return(NULL)
  if (sx < 0 || sx > (n_bins - 1L) || sy < 0 || sy > (n_bins - 1L)) return(NULL)

  list(
    focus_x = max(0.05, min(0.95, round((sx + 0.5) / n_bins, 4))),
    focus_y = max(0.05, min(0.95, round((sy + 0.5) / n_bins, 4)))
  )
}

# Generative fallback eye locator via Gemini Interactions API v1 (used when GEMINI_MODEL
# is explicitly overridden to a generative model such as "gemini-helium").
.detect_bird_eye_interactions <- function(url, common_name, api_key, model) {
  bird_label <- trimws(as.character(common_name %||% ""))
  subject <- if (nzchar(bird_label)) paste0("the ", bird_label) else "the primary bird"
  resolution <- .gemini_eye_resolution()
  prompt <- paste0(
    "Locate the visible eye of ", subject, " in this photograph ",
    "(if the eye is hidden or turned away, use the center of the bird's head). ",
    "Return eye_x and eye_y as integers normalized to 0-1000 where ",
    "eye_x = 0 is the left edge, eye_x = 1000 is the right edge, ",
    "eye_y = 0 is the top edge, and eye_y = 1000 is the bottom edge."
  )

  call_interactions <- function(image_block) {
    body <- list(
      model = model,
      store = FALSE,
      input = list(
        list(type = "text", text = prompt),
        image_block
      ),
      generation_config = list(
        thinking_level = "low"
      ),
      response_format = list(
        type = "text",
        mime_type = "application/json",
        schema = list(
          type = "object",
          properties = list(
            eye_x = list(
              type = "integer",
              description = "Horizontal coordinate of the bird's eye normalized to 0-1000 (left to right)."
            ),
            eye_y = list(
              type = "integer",
              description = "Vertical coordinate of the bird's eye normalized to 0-1000 (top to bottom)."
            ),
            found = list(
              type = "boolean",
              description = "True if the bird's eye or head was located."
            )
          ),
          required = c("eye_x", "eye_y", "found")
        )
      )
    )
    request("https://generativelanguage.googleapis.com/v1/interactions") |>
      req_headers("x-goog-api-key" = api_key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(15) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)
  }

  resp_json <- NULL
  uri_mime <- .infer_image_mime(url)
  if (grepl("^https://", url, ignore.case = TRUE) && !is.null(uri_mime)) {
    resp_json <- tryCatch(
      call_interactions(list(
        type       = "image",
        uri        = url,
        mime_type  = uri_mime,
        resolution = resolution
      )),
      error = function(e) NULL
    )
  }

  if (is.null(resp_json)) {
    inline <- .fetch_image_inline(url)
    if (is.null(inline)) return(NULL)
    resp_json <- call_interactions(list(
      type       = "image",
      data       = inline$data,
      mime_type  = inline$mime_type,
      resolution = resolution
    ))
  }

  txt <- .extract_interaction_text(resp_json)
  if (is.null(txt)) return(NULL)

  parsed <- jsonlite::fromJSON(txt, simplifyVector = TRUE)
  if (!isTRUE(parsed$found)) return(NULL)

  ex <- suppressWarnings(as.numeric(parsed$eye_x))
  ey <- suppressWarnings(as.numeric(parsed$eye_y))
  if (length(ex) != 1L || length(ey) != 1L || is.na(ex) || is.na(ey)) return(NULL)
  if (ex < 0 || ex > 1000 || ey < 0 || ey > 1000) return(NULL)

  list(
    focus_x = max(0.05, min(0.95, round(ex / 1000, 4))),
    focus_y = max(0.05, min(0.95, round(ey / 1000, 4)))
  )
}

# Locate the bird's visible eye (or head center) in normalized [0, 1] coordinates
# via Gemini Decisions API (`gemini-decision-2` default, zero output tokens) or an
# explicit generative GEMINI_MODEL override. Cached per image URL; silently returns NULL
# when GEMINI_API_KEY is unset or on any request/parsing failure.
detect_bird_eye <- function(image_url, common_name = NULL) {
  api_key <- trimws(Sys.getenv("GEMINI_API_KEY"))
  url <- trimws(as.character(image_url %||% ""))
  if (!nzchar(api_key) || !nzchar(url)) return(NULL)

  cache_key <- paste0("eye_", url)
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .ebird_cache, inherits = FALSE))
  }

  model <- trimws(Sys.getenv("GEMINI_MODEL"))
  if (!nzchar(model)) model <- "gemini-decision-2"

  result <- tryCatch({
    if (grepl("^gemini-decision", model, ignore.case = TRUE)) {
      .detect_bird_eye_decision(url, common_name, api_key, model)
    } else {
      .detect_bird_eye_interactions(url, common_name, api_key, model)
    }
  }, error = function(e) {
    message("detect_bird_eye fallback: ", conditionMessage(e))
    NULL
  })

  if (!is.null(result)) {
    assign(cache_key, result, envir = .ebird_cache)
  }
  result
}

# Build an iNaturalist /v1/taxa request for a scientific name.
.build_inat_taxa_req <- function(sci) {
  request("https://api.inaturalist.org/v1/taxa") |>
    req_url_query(q = sci, rank = "species", per_page = 5) |>
    req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
    req_timeout(12)
}

# Parse an iNaturalist /v1/taxa JSON response into list(photo = ..., analysis_url = ...).
.parse_inat_taxa_raw <- function(resp, sci) {
  results <- resp$results %||% list()
  exact <- Filter(function(x) identical(tolower(x$name %||% ""), tolower(sci)), results)
  hit <- if (length(exact) > 0) exact[[1]] else if (length(results) > 0) results[[1]] else NULL

  if (is.null(hit) || is.null(hit$default_photo)) return(NULL)

  p <- hit$default_photo
  raw_url <- as.character(p$medium_url %||% p$url %||% "")
  if (!nzchar(raw_url)) return(NULL)

  large_url <- sub("(square|small|medium)(\\.[a-zA-Z]+)$", "large\\2", raw_url)
  attr_txt <- trimws(as.character(p$attribution %||% ""))
  # Shorten noisy "(c) Name, some rights reserved (CC BY-NC), uploaded by Name"
  attr_short <- sub(",\\s*uploaded by .*$", "", attr_txt, ignore.case = TRUE)

  list(
    photo = list(
      url         = large_url,
      attribution = if (nzchar(attr_short)) attr_short else "iNaturalist",
      source      = "iNaturalist",
      source_url  = paste0("https://www.inaturalist.org/taxa/", hit$id)
    ),
    analysis_url = raw_url
  )
}

# Fallback photo lookup via Wikipedia REST API summary endpoint.
.fetch_wikipedia_photo <- function(sci, common_name = NULL) {
  candidates <- unique(c(sci, trimws(as.character(common_name %||% ""))))
  candidates <- candidates[nzchar(candidates)]
  for (title in candidates) {
    slug <- utils::URLencode(gsub("\\s+", "_", title), reserved = TRUE)
    hit <- tryCatch({
      w <- request(paste0("https://en.wikipedia.org/api/rest_v1/page/summary/", slug)) |>
        req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
        req_timeout(10) |>
        req_perform() |>
        resp_body_json(simplifyVector = FALSE)

      img_url <- as.character(w$originalimage$source %||% w$thumbnail$source %||% "")
      if (nzchar(img_url)) {
        thumb_url <- as.character(w$thumbnail$source %||% "")
        list(
          photo = list(
            url         = img_url,
            attribution = "Wikimedia Commons",
            source      = "Wikipedia",
            source_url  = as.character(w$content_urls$desktop$page %||% "")
          ),
          analysis_url = if (nzchar(thumb_url)) thumb_url else img_url
        )
      } else {
        NULL
      }
    }, error = function(e) NULL)
    if (!is.null(hit)) return(hit)
  }
  NULL
}

# Attach optional Gemini eye focus coordinates and cache the finalized species photo.
.finalize_species_photo <- function(hit, sci, common_name = NULL) {
  if (is.null(hit) || is.null(hit$photo)) return(NULL)
  photo <- hit$photo
  eye <- detect_bird_eye(hit$analysis_url %||% photo$url, common_name = common_name)
  if (!is.null(eye)) {
    photo$focus_x <- eye$focus_x
    photo$focus_y <- eye$focus_y
  }
  assign(paste0("photo_", tolower(sci)), photo, envir = .ebird_cache)
  photo
}

# Finalize a species photo from a pre-fetched iNaturalist hit (or fall back to Wikipedia)
# and attach optional Gemini eye focus coordinates.
resolve_species_photo_hit <- function(inat_hit, sci_name, common_name = NULL) {
  sci <- trimws(as.character(sci_name %||% ""))
  if (!nzchar(sci)) return(NULL)

  cache_key <- paste0("photo_", tolower(sci))
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .ebird_cache, inherits = FALSE))
  }

  hit <- inat_hit
  if (is.null(hit)) {
    hit <- .fetch_wikipedia_photo(sci, common_name = common_name)
  }

  .finalize_species_photo(hit, sci, common_name = common_name)
}

# Fetch a high-res species photograph via iNaturalist API v1 (with Wikipedia REST API fallback).
# eBird API v2 and Birds of the World do not expose public photo endpoints, so we match
# on the bird's scientific name from eBird's taxonomy (no extra API key required).
# When GEMINI_API_KEY is configured, also detects normalized eye coordinates for framing.
fetch_species_photo <- function(sci_name, common_name = NULL) {
  sci <- trimws(as.character(sci_name %||% ""))
  if (!nzchar(sci)) return(NULL)

  cache_key <- paste0("photo_", tolower(sci))
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .ebird_cache, inherits = FALSE))
  }

  # 1. Primary: iNaturalist public REST API v1 (/v1/taxa)
  hit <- tryCatch({
    resp <- .build_inat_taxa_req(sci) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)
    .parse_inat_taxa_raw(resp, sci)
  }, error = function(e) NULL)

  # 2. Fallback: Wikipedia REST API summary endpoint + eye framing
  resolve_species_photo_hit(hit, sci, common_name = common_name)
}

# Fetch multi-region sightings and (when requested & uncached) the species photo in parallel
# so iNaturalist lookup overlaps completely with the eBird sightings request.
# When `defer_photo_finalize = TRUE`, returns sightings and `pending_inat_hit` immediately
# without waiting on Wikipedia fallback or Gemini eye alignment so the caller can plot map
# markers first and finalize the photo on a second flush.
fetch_sightings_and_photo <- function(
  species_code,
  sci_name,
  common_name = NULL,
  regions = "US-GA",
  days = 7,
  fetch_photo = TRUE,
  cache_ttl_sec = 600,
  defer_photo_finalize = FALSE
) {
  days <- max(1L, min(30L, as.integer(days)))
  regions <- unique(trimws(toupper(regions)))
  regions <- regions[nzchar(regions)]
  if (length(regions) == 0) regions <- "US-GA"
  sci <- trimws(as.character(sci_name %||% ""))

  dfs <- vector("list", length(regions))
  names(dfs) <- regions
  pending_regions <- character()
  pending_reqs <- list()

  for (r in regions) {
    cache_key <- paste("obs", species_code, r, days, sep = "_")
    hit <- NULL
    if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
      cached <- get(cache_key, envir = .ebird_cache, inherits = FALSE)
      if (as.numeric(difftime(Sys.time(), cached$fetched_at, units = "secs")) < cache_ttl_sec) {
        hit <- cached$data
      }
    }
    if (!is.null(hit)) {
      dfs[[r]] <- hit
    } else {
      pending_regions <- c(pending_regions, r)
      pending_reqs <- c(pending_reqs, list(.build_sightings_req(species_code, r, days)))
    }
  }

  photo_cached <- FALSE
  photo <- NULL
  want_inat <- FALSE
  if (isTRUE(fetch_photo) && nzchar(sci)) {
    p_key <- paste0("photo_", tolower(sci))
    if (exists(p_key, envir = .ebird_cache, inherits = FALSE)) {
      photo <- get(p_key, envir = .ebird_cache, inherits = FALSE)
      photo_cached <- TRUE
    } else {
      want_inat <- TRUE
      pending_reqs <- c(pending_reqs, list(.build_inat_taxa_req(sci)))
    }
  }

  inat_resp <- NULL
  n_ebird <- length(pending_regions)
  if (length(pending_reqs) == 1L) {
    if (n_ebird == 1L) {
      r <- pending_regions[1]
      raw <- req_perform(pending_reqs[[1]]) |> resp_body_json(simplifyVector = TRUE)
      out <- .parse_sightings_raw(raw, species_code, r)
      assign(paste("obs", species_code, r, days, sep = "_"), list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
      dfs[[r]] <- out
    } else if (want_inat) {
      inat_resp <- tryCatch(req_perform(pending_reqs[[1]]), error = function(e) e)
    }
  } else if (length(pending_reqs) > 1L) {
    resps <- req_perform_parallel(pending_reqs, on_error = "continue", progress = FALSE)
    if (n_ebird > 0L) {
      for (i in seq_len(n_ebird)) {
        resp_i <- resps[[i]]
        if (inherits(resp_i, "error")) {
          stop(conditionMessage(resp_i), call. = FALSE)
        }
        r <- pending_regions[i]
        raw <- resp_body_json(resp_i, simplifyVector = TRUE)
        out <- .parse_sightings_raw(raw, species_code, r)
        assign(paste("obs", species_code, r, days, sep = "_"), list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
        dfs[[r]] <- out
      }
    }
    if (want_inat) {
      inat_resp <- resps[[n_ebird + 1L]]
    }
  }

  sightings <- bind_rows(dfs) |>
    distinct(sub_id, loc_id, .keep_all = TRUE) |>
    arrange(desc(obs_date), desc(coalesce(how_many, 0L)))

  photo_ready <- TRUE
  pending_inat_hit <- NULL
  if (isTRUE(fetch_photo) && !photo_cached && nzchar(sci)) {
    if (!is.null(inat_resp) && !inherits(inat_resp, "error")) {
      pending_inat_hit <- tryCatch(
        .parse_inat_taxa_raw(resp_body_json(inat_resp, simplifyVector = FALSE), sci),
        error = function(e) NULL
      )
    }
    if (isTRUE(defer_photo_finalize)) {
      photo_ready <- FALSE
    } else {
      photo <- resolve_species_photo_hit(pending_inat_hit, sci, common_name = common_name)
      pending_inat_hit <- NULL
    }
  }

  list(
    sightings        = sightings,
    photo            = photo,
    photo_ready      = photo_ready,
    pending_inat_hit = pending_inat_hit
  )
}

