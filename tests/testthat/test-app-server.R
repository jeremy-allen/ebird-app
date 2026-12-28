# Shiny server reactive integration tests via shiny::testServer() (offline).

build_offline_router <- function(counters = NULL) {
  function(req) {
    url <- req$url
    if (!is.null(counters)) {
      if (grepl("/ref/taxonomy/ebird", url)) counters$taxonomy <- counters$taxonomy + 1L
      if (grepl("/data/obs/US-GA/recent/", url)) counters$ga <- counters$ga + 1L
      if (grepl("/data/obs/US-NC/recent/", url)) counters$nc <- counters$nc + 1L
      if (grepl("/product/checklist/view/", url)) counters$checklist <- counters$checklist + 1L
      if (grepl("inaturalist\\.org", url)) counters$photo <- counters$photo + 1L
    }

    if (grepl("/ref/taxonomy/ebird", url)) {
      return(json_response(fixture_taxonomy_raw()))
    }
    if (grepl("/data/obs/US-GA/recent/", url)) {
      return(json_response(fixture_sightings_ga_raw()))
    }
    if (grepl("/data/obs/US-NC/recent/", url)) {
      return(json_response(fixture_sightings_nc_raw()))
    }
    if (grepl("/product/checklist/view/", url)) {
      return(json_response(fixture_checklist_raw()))
    }
    if (grepl("inaturalist\\.org/v1/taxa", url)) {
      return(json_response(fixture_inat_raw("Sitta pusilla", 14807L)))
    }
    if (grepl("inaturalist-open-data\\.s3\\.amazonaws\\.com", url)) {
      return(jpeg_response())
    }
    if (grepl("generativelanguage\\.googleapis\\.com/v1beta/decisions", url)) {
      return(json_response(fixture_gemini_decision_eye_raw(score_x = 3.30, score_y = 2.80, eye_visible = 0.96)))
    }
    if (grepl("generativelanguage\\.googleapis\\.com/v1/interactions", url)) {
      return(json_response(fixture_gemini_eye_raw(eye_x = 380L, eye_y = 330L, found = TRUE)))
    }
    stop("Unexpected HTTP request in offline test: ", url)
  }
}

test_that("key_banner warns when EBIRD_KEY is missing and clears when set", {
  withr::local_envvar(EBIRD_KEY = "")
  shiny::testServer(APP_ROOT, {
    banner <- output$key_banner
    expect_match(banner$html, "Missing EBIRD_KEY")
  })

  withr::local_envvar(EBIRD_KEY = "test-key")
  shiny::testServer(APP_ROOT, {
    expect_null(output$key_banner)
  })
})

test_that("initial server state renders landing header, awaiting telemetry, and empty panels", {
  withr::local_envvar(EBIRD_KEY = "test-key")
  shiny::testServer(APP_ROOT, {
    expect_equal(rv$confirmed_days, 7L)
    expect_equal(active_days(), 7L)
    expect_match(output$specimen_header$html, "Georgia Bird Sightings")
    expect_match(output$specimen_header$html, "Brown-headed Nuthatch")
    expect_match(output$telemetry_left$html, "look up a species to plot sightings")
    expect_match(output$report_index$html, "plot its sightings to populate the report index")
    expect_null(output$photo_panel)
    expect_null(output$checklist_strip)
  })
})

test_that("full workflow: taxonomy search, species confirmation, photo aperture, region/window updates, and filtering", {
  withr::local_envvar(EBIRD_KEY = "test-key", GEMINI_API_KEY = "test-gemini-key")
  counters <- as.environment(list(taxonomy = 0L, ga = 0L, nc = 0L, checklist = 0L, photo = 0L))
  httr2::local_mocked_responses(build_offline_router(counters))

  shiny::testServer(APP_ROOT, {
    # 1. Search taxonomy
    session$setInputs(
      bird_query = "Nuthatch",
      adjacent_states = character(0),
      days = "30",
      public_only = FALSE,
      index_filter = ""
    )
    session$setInputs(search_btn = 1L)

    expect_equal(nrow(rv$candidates), 4L)
    expect_equal(rv$search_query, "Nuthatch")
    expect_match(output$confirm_controls$html, "Plot sightings")
    expect_match(output$telemetry_left$html, "ready to plot")

    # 2. Select Brown-headed Nuthatch and plot sightings
    session$setInputs(candidate_code = "bnhnut")
    expect_equal(selected_candidate()$species_code, "bnhnut")

    session$setInputs(confirm_btn = 1L)

    expect_equal(rv$confirmed_species$species_code, "bnhnut")
    expect_equal(nrow(rv$sightings), 3L)
    expect_equal(counters$photo, 1L)
    expect_match(output$confirm_controls$html, "Plotted · 30d")

    # Verify sf object coordinate order (lng, lat) and CRS 4326
    pts <- filtered_sf()
    expect_s3_class(pts, "sf")
    expect_equal(sf::st_crs(pts)$epsg, 4326L)
    coords <- sf::st_coordinates(pts)
    expect_equal(unname(coords[1, "X"]), pts$lng[1])
    expect_equal(unname(coords[1, "Y"]), pts$lat[1])

    # Photo aperture renders with hidden, non-focusable reopen button, scientific name, and eye focus coords
    photo_html <- output$photo_panel$html
    expect_match(photo_html, "photo-aperture")
    expect_match(photo_html, "data-species=\"bnhnut\"")
    expect_match(photo_html, "data-focus-x=\"0\\.3800\"")
    expect_match(photo_html, "data-focus-y=\"0\\.3300\"")
    expect_match(photo_html, "Sitta pusilla")
    expect_match(photo_html, "aria-hidden=\"true\"")
    expect_match(photo_html, "tabindex=\"-1\"")

    # Telemetry and Report Index reflect Georgia results and scientific name
    expect_match(output$telemetry_left$html, "Sitta pusilla")
    expect_match(output$telemetry_left$html, "Georgia")
    expect_match(output$telemetry_left$html, "3 locations")
    expect_match(output$telemetry_left$html, "4\\+ birds")
    expect_match(output$telemetry_left$html, "2 public hotspots")
    expect_match(output$index_count$html, "3 entries")
    expect_match(output$report_index$html, "Piedmont Park")

    # 3. Toggle adjacent state (NC) -> auto-reloads sightings without refetching species photo
    session$setInputs(adjacent_states = "US-NC")
    expect_equal(nrow(rv$sightings), 4L)
    expect_equal(counters$nc, 1L)
    expect_equal(counters$photo, 1L)
    expect_match(output$telemetry_left$html, "Georgia, NC")

    # 3b. Change lookback window -> auto-reloads sightings without refetching species photo
    ga_before <- counters$ga
    session$setInputs(days = "7")
    expect_equal(rv$confirmed_days, 7L)
    expect_equal(counters$ga, ga_before + 1L)
    expect_equal(counters$photo, 1L)

    # 4. Toggle public_only filter (drops Backyard Feeder)
    session$setInputs(public_only = TRUE)
    expect_equal(nrow(filtered_sightings()), 3L)
    expect_false("Backyard Feeder" %in% filtered_sightings()$loc_name)

    # 5. Filter Report Index by state / location name
    session$setInputs(index_filter = "blue ridge")
    expect_equal(nrow(index_filtered_df()), 1L)
    expect_equal(index_filtered_df()$loc_name, "Blue Ridge Parkway")
    expect_match(output$index_count$html, "1 entry")
  })
})

test_that("clicking a map feature or index row loads checklist notes and clear_note_btn dismisses them", {
  withr::local_envvar(EBIRD_KEY = "test-key")
  counters <- as.environment(list(taxonomy = 0L, ga = 0L, nc = 0L, checklist = 0L, photo = 0L))
  httr2::local_mocked_responses(build_offline_router(counters))

  shiny::testServer(APP_ROOT, {
    session$setInputs(
      bird_query = "bnhnut",
      adjacent_states = character(0),
      days = "30",
      public_only = FALSE,
      index_filter = ""
    )
    session$setInputs(search_btn = 1L)
    session$setInputs(confirm_btn = 1L)

    # Map click on sightings layer loads checklist details
    session$setInputs(map_feature_click = list(
      layer = "sightings",
      properties = list(
        sub_id = "S100001",
        loc_name = "Piedmont Park",
        state_abbr = "GA",
        species_code = "bnhnut"
      )
    ))

    strip_html <- output$checklist_strip$html
    expect_match(strip_html, "Piedmont Park \\(GA\\)")
    expect_match(strip_html, "Jane Birder")
    expect_match(strip_html, "Traveling")
    expect_match(strip_html, "75 min")
    expect_match(strip_html, "Foraging in loblolly pines")
    expect_match(strip_html, "Crisp morning along the pine ridge")

    # Clear dismisses strip
    session$setInputs(clear_note_btn = 1L)
    expect_null(rv$selected_report)
    expect_null(output$checklist_strip)

    # Clicking an index row also opens the checklist strip (reusing cache)
    session$setInputs(index_row_click = list(sub_id = "S100001", nonce = 0.123))
    expect_equal(rv$selected_report$sub_id, "S100001")
    expect_match(output$checklist_strip$html, "Jane Birder")
    expect_equal(counters$checklist, 1L)
  })
})

test_that("quick-example button and zero-match search update specimen_header appropriately", {
  withr::local_envvar(EBIRD_KEY = "test-key")
  httr2::local_mocked_responses(build_offline_router())

  shiny::testServer(APP_ROOT, {
    session$setInputs(days = "30", adjacent_states = character(0))
    session$setInputs(try_bnhnut = 1L)
    expect_equal(rv$search_query, "Brown-headed Nuthatch")
    expect_equal(selected_candidate()$species_code, "bnhnut")

    session$setInputs(bird_query = "zzzz-not-a-bird")
    session$setInputs(search_btn = 1L)
    expect_equal(nrow(rv$candidates), 0L)
    expect_match(output$specimen_header$html, "No matching species")
  })
})

test_that("checklist fetch errors render an inline error state in checklist_strip", {
  withr::local_envvar(EBIRD_KEY = "test-key")
  httr2::local_mocked_responses(function(req) {
    if (grepl("/product/checklist/view/", req$url)) {
      return(httr2::response(status_code = 500L, body = charToRaw("upstream failure")))
    }
    build_offline_router()(req)
  })

  shiny::testServer(APP_ROOT, {
    session$setInputs(
      bird_query = "bnhnut",
      adjacent_states = character(0),
      days = "30",
      public_only = FALSE,
      index_filter = ""
    )
    session$setInputs(search_btn = 1L)
    session$setInputs(confirm_btn = 1L)

    session$setInputs(map_feature_click = list(
      layer = "sightings",
      properties = list(
        sub_id = "S_FAIL_500",
        loc_name = "Piedmont Park",
        state_abbr = "GA",
        species_code = "bnhnut"
      )
    ))

    expect_match(output$checklist_strip$html, "Could not load checklist details:")
    expect_match(output$checklist_strip$html, "500")
  })
})

test_that("map_fit_padding reserves left space for the specimen photo and adapts to map width", {
  withr::local_envvar(EBIRD_KEY = "test-key")
  shiny::testServer(APP_ROOT, {
    # Before a photo is loaded, horizontal padding is symmetric
    pad_none <- map_fit_padding()
    expect_equal(pad_none$left, pad_none$right)
    expect_equal(pad_none$right, 65L)

    # With a photo on desktop width, left padding reserves ~36% for the specimen aperture
    session$setInputs(map_width = 1400)
    pad_desktop <- map_fit_padding(has_photo = TRUE)
    expect_equal(pad_desktop$left, 504L)
    expect_equal(pad_desktop$right, 65L)
    expect_equal(pad_desktop$top, 55L)

    # On narrow mobile viewports, padding scales down so left + right stays well below viewport width
    session$setInputs(map_width = 400)
    pad_mobile <- map_fit_padding(has_photo = TRUE)
    expect_equal(pad_mobile$left, 144L)
    expect_equal(pad_mobile$right, 28L)
    expect_equal(pad_mobile$top, 36L)
    expect_lt(pad_mobile$left + pad_mobile$right, 400L)

    # Pending incoming photo also reserves left padding for the initial map bounds animation
    rv$photo_pending <- TRUE
    expect_equal(map_fit_padding()$left, 144L)
    rv$photo_pending <- FALSE
    expect_equal(map_fit_padding()$left, 28L)
  })
})

test_that("two-stage deferred photo finalize resolves Wikipedia fallback after plotting sightings", {
  clear_ebird_cache()
  withr::local_envvar(EBIRD_KEY = "test-key", GEMINI_API_KEY = "test-gemini-key")
  httr2::local_mocked_responses(function(req) {
    if (grepl("inaturalist\\.org/v1/taxa", req$url)) {
      return(json_response(list(results = list())))
    }
    if (grepl("en\\.wikipedia\\.org/api/rest_v1/page/summary/", req$url)) {
      return(json_response(fixture_wikipedia_raw()))
    }
    build_offline_router()(req)
  })

  shiny::testServer(APP_ROOT, {
    session$setInputs(
      bird_query = "bnhnut",
      adjacent_states = character(0),
      days = "7",
      public_only = FALSE,
      index_filter = ""
    )
    session$setInputs(search_btn = 1L)
    session$setInputs(confirm_btn = 1L)

    expect_equal(nrow(rv$sightings), 3L)
    expect_false(rv$photo_pending)
    expect_equal(rv$species_photo$source, "Wikipedia")
    expect_equal(rv$species_photo$focus_x, 0.38)
    expect_equal(rv$species_photo$focus_y, 0.33)
  })
})

