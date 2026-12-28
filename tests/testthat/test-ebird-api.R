# Unit tests for R/ebird_api.R (100% offline via httr2 HTTP mocking).

test_that("ebird_key_configured() detects empty, whitespace, and valid keys", {
  withr::local_envvar(EBIRD_KEY = "")
  expect_false(ebird_key_configured())

  withr::local_envvar(EBIRD_KEY = "   \t  ")
  expect_false(ebird_key_configured())

  withr::local_envvar(EBIRD_KEY = "abc123")
  expect_true(ebird_key_configured())
})

test_that(".ebird_req() errors without EBIRD_KEY and sets token header when configured", {
  withr::local_envvar(EBIRD_KEY = "")
  expect_error(.ebird_req(), "EBIRD_KEY environment variable is not set")

  withr::local_envvar(EBIRD_KEY = "  secret-key  ")
  req <- .ebird_req()
  expect_equal(req$url, "https://api.ebird.org/v2")
  expect_equal(req$headers[["x-ebirdapitoken"]], "secret-key")
})

test_that("fetch_taxonomy() normalizes eBird taxonomy and caches for worker lifetime", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key")

  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    expect_match(req$url, "/ref/taxonomy/ebird\\?fmt=json$")
    json_response(fixture_taxonomy_raw())
  })

  tax1 <- fetch_taxonomy()
  tax2 <- fetch_taxonomy()
  expect_equal(calls, 1L)
  expect_identical(tax1, tax2)
  expect_s3_class(tax1, "tbl_df")
  expect_equal(names(tax1), c("species_code", "common_name", "sci_name", "order", "family", "category"))
  expect_equal(nrow(tax1), 5L)
  expect_type(attr(tax1, "search_index", exact = TRUE), "list")

  # search_species() uses precomputed search_index and strips it from returned candidates
  cands <- search_species("nuthatch", tax1)
  expect_equal(nrow(cands), 4L)
  expect_null(attr(cands, "search_index", exact = TRUE))
  expect_null(attr(search_species("", tax1), "search_index", exact = TRUE))
  expect_null(attr(search_species("no-such-species", tax1), "search_index", exact = TRUE))

  tax3 <- fetch_taxonomy(force = TRUE)
  expect_equal(calls, 2L)
  expect_equal(nrow(tax3), 5L)
})

test_that("warm_taxonomy_cache() skips without key, warms once when configured, and swallows errors", {
  clear_ebird_cache()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    json_response(fixture_taxonomy_raw())
  })

  withr::local_envvar(EBIRD_KEY = "")
  expect_false(warm_taxonomy_cache())
  expect_equal(calls, 0L)

  withr::local_envvar(EBIRD_KEY = "test-key")
  expect_true(warm_taxonomy_cache())
  expect_equal(calls, 1L)
  expect_true(exists("taxonomy", envir = .ebird_cache, inherits = FALSE))

  # Repeat call is a no-op cache hit
  expect_true(warm_taxonomy_cache())
  expect_equal(calls, 1L)

  # Upstream errors return FALSE silently without throwing
  clear_ebird_cache()
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 503L, body = charToRaw("unavailable"))
  })
  expect_false(warm_taxonomy_cache())
})

test_that("search_species() ranks exact, prefix, substring, scientific matches and prioritizes species", {
  tax <- tibble::tibble(
    species_code = c("bnhnut", "rebnut", "whbnut", "nuthat", "paibun", "sitta1"),
    common_name  = c(
      "Brown-headed Nuthatch",
      "Red-breasted Nuthatch",
      "White-breasted Nuthatch",
      "Nuthatch sp.",
      "Painted Bunting",
      "Nuthatch"
    ),
    sci_name     = c(
      "Sitta pusilla",
      "Sitta canadensis",
      "Sitta carolinensis",
      "Sitta sp.",
      "Passerina ciris",
      "Sitta europea"
    ),
    order        = rep("Passeriformes", 6),
    family       = c(rep("Nuthatches", 4), "Cardinals and Allies", "Nuthatches"),
    category     = c("species", "species", "species", "spuh", "species", "species")
  )

  # Empty / whitespace query
  expect_equal(nrow(search_species("", tax)), 0L)
  expect_equal(nrow(search_species("   ", tax)), 0L)

  # No match
  expect_equal(nrow(search_species("nonexistent-bird", tax)), 0L)

  # Exact species code match (case-insensitive)
  res_code <- search_species("BNHNUT", tax)
  expect_equal(res_code$species_code, "bnhnut")

  # Ranking: exact common name (rank 1) -> startsWith species/spuh (rank 2) -> substring species (rank 3)
  res_nut <- search_species("nuthatch", tax)
  expect_equal(res_nut$species_code[1], "sitta1")
  expect_equal(res_nut$species_code[2], "nuthat")
  expect_true(all(c("bnhnut", "rebnut", "whbnut") %in% res_nut$species_code[3:5]))

  # Scientific name match
  res_sci <- search_species("passerina", tax)
  expect_equal(res_sci$species_code, "paibun")

  # Respects max_results
  expect_equal(nrow(search_species("nuthatch", tax, max_results = 2L)), 2L)
})

test_that("time, recency, and museum palette helpers return expected values", {
  expect_equal(
    .parse_obs_time(c("2026-12-06 08:05", "2026-12-06 14:30", "2026-12-06", NA_character_)),
    c("8:05 AM", "2:30 PM", "Time not recorded", "Time not recorded")
  )

  expect_equal(
    .format_recency_label(c(-1L, 0L, 1L, 5L, NA_integer_)),
    c("Today", "Today", "Yesterday", "5 days ago", "Unknown date")
  )

  expect_equal(
    .recency_bucket(c(0L, 3L, 4L, 14L, 15L, 30L, NA_integer_)),
    c("0-3 days", "0-3 days", "4-14 days", "4-14 days", "15-30 days", "15-30 days", "15-30 days")
  )

  expect_equal(
    .recency_color(c("0-3 days", "4-14 days", "15-30 days")),
    c("#C24127", "#2F5B78", "#8C897F")
  )

  expect_equal(
    .placard_accent(c("0-3 days", "4-14 days", "15-30 days")),
    c("#E56B4E", "#84B2CE", "#A6A298")
  )
})

test_that("build_report_card_html() escapes XSS payloads and toggles interactive links", {
  xss <- "<script>alert('x')</script>"
  html_hover <- build_report_card_html(
    loc_name = paste("Park", xss),
    state_abbr = "GA",
    location_type = "Public hotspot",
    location_private = FALSE,
    common_name = paste("Nuthatch", xss),
    sci_name = "Sitta <pusilla>",
    species_code = "bnhnut",
    count_label = "2 birds",
    obs_date_label = "Dec 06, 2026",
    obs_time_label = "8:15 AM",
    recency_label = "Today",
    placard_accent = "#E56B4E",
    lat = 33.7851,
    lng = -84.3738,
    obs_valid = TRUE,
    obs_reviewed = TRUE,
    loc_id = "L1001",
    sub_id = "S100001",
    checklist_url = "https://ebird.org/checklist/S100001?a=1&b='2'",
    hotspot_url = "https://ebird.org/hotspot/L1001",
    maps_url = "https://www.google.com/maps/search/?api=1&query=33.785100,-84.373800",
    interactive = FALSE
  )

  expect_false(grepl("<script>", html_hover, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;", html_hover, fixed = TRUE))
  expect_true(grepl("Valid &middot; Reviewed", html_hover, fixed = TRUE))
  expect_true(grepl("Click point to pin links", html_hover, fixed = TRUE))
  expect_false(grepl("Checklist &#8599;", html_hover, fixed = TRUE))

  html_public_popup <- build_report_card_html(
    loc_name = "Piedmont Park",
    state_abbr = "GA",
    location_type = "Public hotspot",
    location_private = FALSE,
    common_name = "Brown-headed Nuthatch",
    sci_name = "Sitta pusilla",
    species_code = "bnhnut",
    count_label = "3 birds",
    obs_date_label = "Dec 06, 2026",
    obs_time_label = "8:15 AM",
    recency_label = "Today",
    placard_accent = "#E56B4E",
    lat = 33.7851,
    lng = -84.3738,
    obs_valid = TRUE,
    obs_reviewed = FALSE,
    loc_id = "L1001",
    sub_id = "S100001",
    checklist_url = "https://ebird.org/checklist/S100001?q='quoted'",
    hotspot_url = "https://ebird.org/hotspot/L1001",
    maps_url = "https://www.google.com/maps/search/?api=1&query=33.785100,-84.373800",
    interactive = TRUE
  )

  expect_true(grepl("Checklist &#8599;", html_public_popup, fixed = TRUE))
  expect_true(grepl("Hotspot &#8599;", html_public_popup, fixed = TRUE))
  expect_true(grepl("Directions &#8599;", html_public_popup, fixed = TRUE))
  expect_true(grepl("&#39;quoted&#39;", html_public_popup, fixed = TRUE))

  html_private_popup <- build_report_card_html(
    loc_name = "Backyard",
    state_abbr = "GA",
    location_type = "Private location",
    location_private = TRUE,
    common_name = "Brown-headed Nuthatch",
    sci_name = "Sitta pusilla",
    species_code = "bnhnut",
    count_label = "1 bird",
    obs_date_label = "Dec 05, 2026",
    obs_time_label = "2:05 PM",
    recency_label = "Yesterday",
    placard_accent = "#E56B4E",
    lat = 33.9519,
    lng = -83.3576,
    obs_valid = FALSE,
    obs_reviewed = FALSE,
    loc_id = "L1002",
    sub_id = "S100002",
    checklist_url = "https://ebird.org/checklist/S100002",
    hotspot_url = "",
    maps_url = "https://www.google.com/maps/search/?api=1&query=33.951900,-83.357600",
    interactive = TRUE
  )

  expect_false(grepl("Hotspot &#8599;", html_private_popup, fixed = TRUE))
  expect_true(grepl("Unverified", html_private_popup, fixed = TRUE))
})

test_that("fetch_recent_sightings() maintains exact schema parity between empty and populated results", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key")

  httr2::local_mocked_responses(function(req) {
    if (grepl("/US-SC/recent/", req$url)) {
      return(json_response(list()))
    }
    json_response(fixture_sightings_ga_raw())
  })

  ga <- fetch_recent_sightings("bnhnut", region = " us-ga ", days = 99)
  sc <- fetch_recent_sightings("bnhnut", region = "US-SC", days = 0)

  expect_equal(nrow(sc), 0L)
  expect_equal(nrow(ga), 3L) # Drops row with missing lat/lng
  expect_equal(names(sc), names(ga))
  expect_equal(
    vapply(sc, function(x) paste(class(x), collapse = "/"), character(1)),
    vapply(ga, function(x) paste(class(x), collapse = "/"), character(1))
  )

  # bind_rows across empty and populated regions succeeds without coercion errors
  combined <- dplyr::bind_rows(sc, ga)
  expect_equal(nrow(combined), 3L)

  # Check derived fields and sort order (most recent first)
  expect_equal(ga$sub_id, c("S100001", "S100002", "S100003"))
  expect_equal(ga$state_abbr, rep("GA", 3))
  expect_equal(ga$count_label, c("3 birds", "1 bird", "Present (X)"))
  expect_equal(ga$recency_bucket, c("0-3 days", "4-14 days", "15-30 days"))
  expect_equal(ga$marker_color, c("#C24127", "#2F5B78", "#8C897F"))
  expect_equal(ga$stroke_color, c("#141413", "#F4F3EC", "#141413"))
  expect_equal(ga$hotspot_url[2], "")
  expect_true(all(ga$marker_radius >= 5.5 & ga$marker_radius <= 11.5))
})

test_that("fetch_recent_sightings() clamps days, caches per region/days, and expires on TTL", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key")

  seen_urls <- character()
  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    json_response(fixture_sightings_ga_raw())
  })

  fetch_recent_sightings("bnhnut", region = "US-GA", days = 45, cache_ttl_sec = 600)
  fetch_recent_sightings("bnhnut", region = "US-GA", days = 30, cache_ttl_sec = 600)
  expect_length(seen_urls, 1L)
  expect_match(seen_urls[1], "back=30$")

  # TTL = 0 forces refetch
  fetch_recent_sightings("bnhnut", region = "US-GA", days = 30, cache_ttl_sec = 0)
  expect_length(seen_urls, 2L)

  # Lower bound clamp to 1
  fetch_recent_sightings("bnhnut", region = "US-GA", days = -5, cache_ttl_sec = 600)
  expect_match(seen_urls[3], "back=1$")
})

test_that("fetch_multi_region_sightings() merges, deduplicates, and defaults empty regions to US-GA", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key")

  httr2::local_mocked_responses(function(req) {
    if (grepl("/US-NC/recent/", req$url)) {
      return(json_response(fixture_sightings_nc_raw()))
    }
    json_response(fixture_sightings_ga_raw())
  })

  merged <- fetch_multi_region_sightings("bnhnut", regions = c("us-ga", "US-NC", "US-GA"), days = 30)
  # 3 GA + 2 NC - 1 duplicate (S100001, L1001) = 4 unique rows
  expect_equal(nrow(merged), 4L)
  expect_equal(merged$sub_id[1:2], c("S100001", "S200001"))

  fallback <- fetch_multi_region_sightings("bnhnut", regions = character(0), days = 30)
  expect_equal(nrow(fallback), 3L)
  expect_true(all(fallback$region_code == "US-GA"))
})

test_that("fetch_checklist_details() parses observer effort, comments, protocol labels, and caches", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key")

  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    expect_match(req$url, "/product/checklist/view/S100001$")
    json_response(fixture_checklist_raw())
  })

  det1 <- fetch_checklist_details("S100001", "bnhnut")
  det2 <- fetch_checklist_details("S100001", "bnhnut")
  expect_equal(calls, 1L)
  expect_identical(det1, det2)

  expect_equal(det1$observer, "Jane Birder")
  expect_equal(det1$protocol, "Traveling")
  expect_equal(det1$duration_min, 75)
  expect_equal(det1$distance_mi, round(2.5 * 0.621371, 2))
  expect_equal(det1$num_species, 2L)
  expect_equal(det1$checklist_comments, "Crisp morning along the pine ridge.")
  expect_equal(det1$species_comments, "Foraging in loblolly pines; rubber-ducky calls.")
})

test_that("fetch_species_photo() upgrades iNaturalist photo URLs and falls back to Wikipedia", {
  clear_ebird_cache()
  withr::local_envvar(GEMINI_API_KEY = "")

  inat_calls <- 0L
  httr2::local_mocked_responses(function(req) {
    inat_calls <<- inat_calls + 1L
    expect_match(req$url, "api\\.inaturalist\\.org/v1/taxa")
    json_response(fixture_inat_raw("Sitta pusilla", 14807L))
  })

  p1 <- fetch_species_photo("Sitta pusilla", "Brown-headed Nuthatch")
  p2 <- fetch_species_photo("Sitta pusilla", "Brown-headed Nuthatch")
  expect_equal(inat_calls, 1L)
  expect_identical(p1, p2)
  expect_equal(p1$source, "iNaturalist")
  expect_match(p1$url, "large\\.jpg$")
  expect_equal(p1$attribution, "(c) sdrov, some rights reserved (CC BY-NC)")
  expect_equal(p1$source_url, "https://www.inaturalist.org/taxa/14807")
  expect_null(p1$focus_x)

  # Fallback to Wikipedia when iNaturalist returns no photo
  clear_ebird_cache()
  httr2::local_mocked_responses(function(req) {
    if (grepl("inaturalist", req$url)) {
      return(json_response(list(results = list())))
    }
    expect_match(req$url, "en\\.wikipedia\\.org/api/rest_v1/page/summary/")
    json_response(fixture_wikipedia_raw())
  })

  wp <- fetch_species_photo("Passerina ciris", "Painted Bunting")
  expect_equal(wp$source, "Wikipedia")
  expect_equal(wp$attribution, "Wikimedia Commons")
  expect_match(wp$url, "example_nuthatch\\.jpg$")

  # Blank scientific name returns NULL without error
  expect_null(fetch_species_photo("   "))
})

test_that("gemini_key_configured() and detect_bird_eye() locate via gemini-decision-2, cache, and fall back gracefully", {
  clear_ebird_cache()

  withr::local_envvar(GEMINI_API_KEY = "")
  expect_false(gemini_key_configured())
  expect_null(detect_bird_eye("https://example.com/bird.jpg", "Red-breasted Nuthatch"))

  withr::local_envvar(GEMINI_API_KEY = "  gem-test-key  ", GEMINI_MODEL = "", GEMINI_EYE_RESOLUTION = "")
  expect_true(gemini_key_configured())

  # Fast path: direct HTTPS URI + medium resolution + 0 server-side image downloads
  img_calls <- 0L
  gemini_calls <- 0L
  httr2::local_mocked_responses(function(req) {
    if (grepl("generativelanguage\\.googleapis\\.com/v1beta/decisions", req$url)) {
      gemini_calls <<- gemini_calls + 1L
      expect_equal(req$headers[["x-goog-api-key"]], "gem-test-key")
      expect_equal(req$body$data$model, "gemini-decision-2")
      expect_equal(req$body$data$input[[1]]$uri, "https://example.com/nuthatch_medium.jpg")
      expect_equal(req$body$data$input[[1]]$mime_type, "image/jpeg")
      expect_equal(req$body$data$input[[1]]$resolution, "medium")
      expect_length(req$body$data$questions$eye_x$criteria, 10L)
      expect_length(req$body$data$questions$eye_y$criteria, 10L)
      return(json_response(fixture_gemini_decision_eye_raw(score_x = 3.15, score_y = 2.70, eye_visible = 0.96)))
    }
    img_calls <<- img_calls + 1L
    jpeg_response()
  })

  eye1 <- detect_bird_eye("https://example.com/nuthatch_medium.jpg", "Red-breasted Nuthatch")
  eye2 <- detect_bird_eye("https://example.com/nuthatch_medium.jpg", "Red-breasted Nuthatch")
  expect_equal(img_calls, 0L)
  expect_equal(gemini_calls, 1L)
  expect_identical(eye1, eye2)
  expect_equal(eye1$focus_x, 0.365)
  expect_equal(eye1$focus_y, 0.32)

  # Returns NULL without caching when eye_visible noul < 0.5
  clear_ebird_cache()
  httr2::local_mocked_responses(function(req) {
    json_response(fixture_gemini_decision_eye_raw(score_x = 4.5, score_y = 4.5, eye_visible = 0.12))
  })
  expect_null(detect_bird_eye("https://example.com/no_bird.jpg"))

  # Falls back to inline base64 bytes when the URL has no image extension
  clear_ebird_cache()
  img_calls <- 0L
  saw_inline_data <- FALSE
  httr2::local_mocked_responses(function(req) {
    if (grepl("generativelanguage\\.googleapis\\.com/v1beta/decisions", req$url)) {
      saw_inline_data <<- !is.null(req$body$data$input[[1]]$data)
      return(json_response(fixture_gemini_decision_eye_raw(score_x = 4.5, score_y = 3.5, eye_visible = 0.92)))
    }
    img_calls <<- img_calls + 1L
    jpeg_response()
  })
  eye_inline <- detect_bird_eye("https://example.com/photo?id=42")
  expect_equal(img_calls, 1L)
  expect_true(saw_inline_data)
  expect_equal(eye_inline$focus_x, 0.5)
  expect_equal(eye_inline$focus_y, 0.4)

  # Explicit generative GEMINI_MODEL override routes to /v1/interactions
  clear_ebird_cache()
  withr::local_envvar(GEMINI_MODEL = "gemini-helium")
  inter_calls <- 0L
  httr2::local_mocked_responses(function(req) {
    if (grepl("generativelanguage\\.googleapis\\.com/v1/interactions", req$url)) {
      inter_calls <<- inter_calls + 1L
      expect_equal(req$body$data$model, "gemini-helium")
      expect_false(req$body$data$store)
      return(json_response(fixture_gemini_eye_raw(eye_x = 410L, eye_y = 350L, found = TRUE)))
    }
    jpeg_response()
  })
  eye_gen <- detect_bird_eye("https://example.com/override.jpg", "Red-breasted Nuthatch")
  expect_equal(inter_calls, 1L)
  expect_equal(eye_gen$focus_x, 0.41)
  expect_equal(eye_gen$focus_y, 0.35)

  # fetch_species_photo() sends compact medium URL as URI while displaying large URL
  clear_ebird_cache()
  withr::local_envvar(GEMINI_MODEL = "")
  analyzed_uri <- NULL
  httr2::local_mocked_responses(function(req) {
    if (grepl("api\\.inaturalist\\.org", req$url)) {
      return(json_response(fixture_inat_raw("Sitta canadensis", 14808L)))
    }
    if (grepl("generativelanguage\\.googleapis\\.com/v1beta/decisions", req$url)) {
      analyzed_uri <<- req$body$data$input[[1]]$uri
      return(json_response(fixture_gemini_decision_eye_raw(score_x = 3.60, score_y = 3.00, eye_visible = 0.95)))
    }
    stop("Unexpected image download in direct-URI fast path: ", req$url)
  })

  ph <- fetch_species_photo("Sitta canadensis", "Red-breasted Nuthatch")
  expect_match(analyzed_uri, "medium\\.jpg$")
  expect_match(ph$url, "large\\.jpg$")
  expect_equal(ph$focus_x, 0.41)
  expect_equal(ph$focus_y, 0.35)
})

test_that("fetch_sightings_and_photo() fetches sightings and species photo together and caches both", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key", GEMINI_API_KEY = "gem-test-key", GEMINI_MODEL = "")

  hits <- list(ga = 0L, nc = 0L, inat = 0L, decisions = 0L)
  httr2::local_mocked_responses(function(req) {
    if (grepl("/data/obs/US-GA/recent/", req$url)) {
      hits$ga <<- hits$ga + 1L
      return(json_response(fixture_sightings_ga_raw()))
    }
    if (grepl("/data/obs/US-NC/recent/", req$url)) {
      hits$nc <<- hits$nc + 1L
      return(json_response(fixture_sightings_nc_raw()))
    }
    if (grepl("api\\.inaturalist\\.org/v1/taxa", req$url)) {
      hits$inat <<- hits$inat + 1L
      return(json_response(fixture_inat_raw("Sitta pusilla", 14807L)))
    }
    if (grepl("generativelanguage\\.googleapis\\.com/v1beta/decisions", req$url)) {
      hits$decisions <<- hits$decisions + 1L
      return(json_response(fixture_gemini_decision_eye_raw(score_x = 3.30, score_y = 2.80, eye_visible = 0.96)))
    }
    stop("Unexpected request: ", req$url)
  })

  res1 <- fetch_sightings_and_photo(
    species_code = "bnhnut",
    sci_name     = "Sitta pusilla",
    common_name  = "Brown-headed Nuthatch",
    regions      = c("US-GA", "US-NC"),
    days         = 30L,
    fetch_photo  = TRUE
  )
  expect_equal(nrow(res1$sightings), 4L)
  expect_equal(res1$photo$source, "iNaturalist")
  expect_equal(res1$photo$focus_x, 0.38)
  expect_equal(res1$photo$focus_y, 0.33)
  expect_equal(hits, list(ga = 1L, nc = 1L, inat = 1L, decisions = 1L))

  # Repeat call hits caches with zero HTTP requests
  res2 <- fetch_sightings_and_photo(
    species_code = "bnhnut",
    sci_name     = "Sitta pusilla",
    common_name  = "Brown-headed Nuthatch",
    regions      = c("US-GA", "US-NC"),
    days         = 30L,
    fetch_photo  = TRUE
  )
  expect_equal(nrow(res2$sightings), 4L)
  expect_true(res2$photo_ready)
  expect_identical(res2$photo, res1$photo)
  expect_equal(hits, list(ga = 1L, nc = 1L, inat = 1L, decisions = 1L))

  # Deferred two-phase flow returns sightings immediately before calling Gemini Decisions,
  # then resolve_species_photo_hit() finalizes eye coordinates and caches the photo
  clear_ebird_cache()
  hits <- list(ga = 0L, nc = 0L, inat = 0L, decisions = 0L)
  phase1 <- fetch_sightings_and_photo(
    species_code         = "bnhnut",
    sci_name             = "Sitta pusilla",
    common_name          = "Brown-headed Nuthatch",
    regions              = "US-GA",
    days                 = 7L,
    fetch_photo          = TRUE,
    defer_photo_finalize = TRUE
  )
  expect_equal(nrow(phase1$sightings), 3L)
  expect_false(phase1$photo_ready)
  expect_null(phase1$photo)
  expect_equal(phase1$pending_inat_hit$photo$source, "iNaturalist")
  expect_equal(hits$decisions, 0L)

  phase2_photo <- resolve_species_photo_hit(
    phase1$pending_inat_hit,
    sci_name    = "Sitta pusilla",
    common_name = "Brown-headed Nuthatch"
  )
  expect_equal(hits$decisions, 1L)
  expect_equal(phase2_photo$focus_x, 0.38)
  expect_equal(phase2_photo$focus_y, 0.33)

  # Subsequent deferred call finds finalized photo already in .ebird_cache (photo_ready = TRUE)
  cached_phase <- fetch_sightings_and_photo(
    species_code         = "bnhnut",
    sci_name             = "Sitta pusilla",
    common_name          = "Brown-headed Nuthatch",
    regions              = "US-GA",
    days                 = 7L,
    fetch_photo          = TRUE,
    defer_photo_finalize = TRUE
  )
  expect_true(cached_phase$photo_ready)
  expect_identical(cached_phase$photo, phase2_photo)
  expect_equal(hits$decisions, 1L)
})

