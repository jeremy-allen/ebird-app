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

  assign("taxonomy", tax, envir = .ebird_cache)
  tax
}

# Rank species matches by common name, species code, or scientific name.
search_species <- function(query, taxonomy, max_results = 40) {
  q <- trimws(query)
  if (!nzchar(q)) {
    return(taxonomy[0, ])
  }

  q_low <- tolower(q)
  com_low <- tolower(taxonomy$common_name)
  sci_low <- tolower(taxonomy$sci_name)
  code_low <- tolower(taxonomy$species_code)

  exact_code <- code_low == q_low
  exact_com  <- com_low == q_low
  starts_com <- startsWith(com_low, q_low)
  has_com    <- grepl(q_low, com_low, fixed = TRUE)
  has_sci    <- grepl(q_low, sci_low, fixed = TRUE)

  matched <- exact_code | exact_com | starts_com | has_com | has_sci
  if (!any(matched)) {
    return(taxonomy[0, ])
  }

  out <- taxonomy[matched, , drop = FALSE]
  out$.rank <- ifelse(
    exact_com[matched] | exact_code[matched], 1L,
    ifelse(
      starts_com[matched], 2L,
      ifelse(has_com[matched], 3L, 4L)
    )
  )
  out$.is_species <- ifelse(out$category == "species", 0L, 1L)

  out |>
    arrange(.rank, .is_species, nchar(common_name), common_name) |>
    select(-.rank, -.is_species) |>
    slice_head(n = max_results)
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

# Fetch last `days` (1-30) of reports for one species in one region (10-min cache).
fetch_recent_sightings <- function(species_code, region = "US-GA", days = 30, cache_ttl_sec = 600) {
  days <- max(1L, min(30L, as.integer(days)))
  region <- trimws(toupper(region))
  state_abbr <- sub("^US-", "", region)

  cache_key <- paste("obs", species_code, region, days, sep = "_")
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    cached <- get(cache_key, envir = .ebird_cache, inherits = FALSE)
    if (as.numeric(difftime(Sys.time(), cached$fetched_at, units = "secs")) < cache_ttl_sec) {
      return(cached$data)
    }
  }

  raw <- .ebird_req() |>
    req_url_path_append("data/obs", region, "recent", species_code) |>
    req_url_query(back = days) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)

  if (length(raw) == 0 || (is.data.frame(raw) && nrow(raw) == 0)) {
    empty_tbl <- tibble(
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
    )
    assign(cache_key, list(fetched_at = Sys.time(), data = empty_tbl), envir = .ebird_cache)
    return(empty_tbl)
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

  out <- tibble(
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

  assign(cache_key, list(fetched_at = Sys.time(), data = out), envir = .ebird_cache)
  out
}

# Fetch and combine reports across one or more eBird regions (reuses 10-min cache per region).
fetch_multi_region_sightings <- function(species_code, regions = "US-GA", days = 30) {
  regions <- unique(trimws(toupper(regions)))
  regions <- regions[nzchar(regions)]
  if (length(regions) == 0) regions <- "US-GA"

  dfs <- lapply(regions, function(r) {
    fetch_recent_sightings(species_code = species_code, region = r, days = days)
  })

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

# Locate the bird's visible eye (or head center) in normalized [0, 1] coordinates
# via the Gemini Interactions API v1 (cached per image URL; silently returns NULL
# when GEMINI_API_KEY is unset or on any request/parsing failure).
detect_bird_eye <- function(image_url, common_name = NULL) {
  api_key <- trimws(Sys.getenv("GEMINI_API_KEY"))
  url <- trimws(as.character(image_url %||% ""))
  if (!nzchar(api_key) || !nzchar(url)) return(NULL)

  cache_key <- paste0("eye_", url)
  if (exists(cache_key, envir = .ebird_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .ebird_cache, inherits = FALSE))
  }

  model <- trimws(Sys.getenv("GEMINI_MODEL"))
  if (!nzchar(model)) model <- "gemini-helium"

  result <- tryCatch({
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

    img_b64 <- gsub("[\r\n]", "", base64enc::base64encode(raw_bytes))
    bird_label <- trimws(as.character(common_name %||% ""))
    subject <- if (nzchar(bird_label)) paste0("the ", bird_label) else "the primary bird"
    prompt <- paste0(
      "Locate the visible eye of ", subject, " in this photograph ",
      "(if the eye is hidden or turned away, use the center of the bird's head). ",
      "Return eye_x and eye_y as integers normalized to 0-1000 where ",
      "eye_x = 0 is the left edge, eye_x = 1000 is the right edge, ",
      "eye_y = 0 is the top edge, and eye_y = 1000 is the bottom edge."
    )

    body <- list(
      model = model,
      store = FALSE,
      input = list(
        list(type = "text", text = prompt),
        list(type = "image", data = img_b64, mime_type = mime_type)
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

    resp_json <- request("https://generativelanguage.googleapis.com/v1/interactions") |>
      req_headers("x-goog-api-key" = api_key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(15) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)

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
  }, error = function(e) {
    message("detect_bird_eye fallback: ", conditionMessage(e))
    NULL
  })

  if (!is.null(result)) {
    assign(cache_key, result, envir = .ebird_cache)
  }
  result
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

  analysis_url <- NULL

  # 1. Primary: iNaturalist public REST API v1 (/v1/taxa)
  photo <- tryCatch({
    resp <- request("https://api.inaturalist.org/v1/taxa") |>
      req_url_query(q = sci, rank = "species", per_page = 5) |>
      req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
      req_timeout(12) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)

    results <- resp$results %||% list()
    exact <- Filter(function(x) identical(tolower(x$name %||% ""), tolower(sci)), results)
    hit <- if (length(exact) > 0) exact[[1]] else if (length(results) > 0) results[[1]] else NULL

    if (!is.null(hit) && !is.null(hit$default_photo)) {
      p <- hit$default_photo
      raw_url <- as.character(p$medium_url %||% p$url %||% "")
      if (nzchar(raw_url)) {
        analysis_url <- raw_url
        large_url <- sub("(square|small|medium)(\\.[a-zA-Z]+)$", "large\\2", raw_url)
        attr_txt <- trimws(as.character(p$attribution %||% ""))
        # Shorten noisy "(c) Name, some rights reserved (CC BY-NC), uploaded by Name"
        attr_short <- sub(",\\s*uploaded by .*$", "", attr_txt, ignore.case = TRUE)
        list(
          url         = large_url,
          attribution = if (nzchar(attr_short)) attr_short else "iNaturalist",
          source      = "iNaturalist",
          source_url  = paste0("https://www.inaturalist.org/taxa/", hit$id)
        )
      } else {
        NULL
      }
    } else {
      NULL
    }
  }, error = function(e) NULL)

  # 2. Fallback: Wikipedia REST API summary endpoint
  if (is.null(photo)) {
    candidates <- unique(c(sci, trimws(as.character(common_name %||% ""))))
    candidates <- candidates[nzchar(candidates)]
    for (title in candidates) {
      slug <- utils::URLencode(gsub("\\s+", "_", title), reserved = TRUE)
      photo <- tryCatch({
        w <- request(paste0("https://en.wikipedia.org/api/rest_v1/page/summary/", slug)) |>
          req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
          req_timeout(10) |>
          req_perform() |>
          resp_body_json(simplifyVector = FALSE)

        img_url <- as.character(w$originalimage$source %||% w$thumbnail$source %||% "")
        if (nzchar(img_url)) {
          thumb_url <- as.character(w$thumbnail$source %||% "")
          analysis_url <- if (nzchar(thumb_url)) thumb_url else img_url
          list(
            url         = img_url,
            attribution = "Wikimedia Commons",
            source      = "Wikipedia",
            source_url  = as.character(w$content_urls$desktop$page %||% "")
          )
        } else {
          NULL
        }
      }, error = function(e) NULL)
      if (!is.null(photo)) break
    }
  }

  if (!is.null(photo)) {
    eye <- detect_bird_eye(analysis_url %||% photo$url, common_name = common_name)
    if (!is.null(eye)) {
      photo$focus_x <- eye$focus_x
      photo$focus_y <- eye$focus_y
    }
    assign(cache_key, photo, envir = .ebird_cache)
  }
  photo
}
