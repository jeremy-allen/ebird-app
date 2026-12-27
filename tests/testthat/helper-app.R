# Shared helpers and offline HTTP fixtures for eBird Atlas tests.

find_app_root <- function() {
  candidates <- c(".", "..", "../..")
  for (dir in candidates) {
    if (file.exists(file.path(dir, "app.R")) && file.exists(file.path(dir, "R", "ebird_api.R"))) {
      return(normalizePath(dir, mustWork = TRUE))
    }
  }
  stop("Could not locate app root containing app.R and R/ebird_api.R")
}

APP_ROOT <- find_app_root()

# Keep bslib/sass compilation cache inside tempdir() so tests run cleanly in
# read-only or sandboxed environments without touching user cache directories.
if (requireNamespace("sass", quietly = TRUE)) {
  sass_dir <- file.path(tempdir(), "ebird-atlas-sass-cache")
  dir.create(sass_dir, recursive = TRUE, showWarnings = FALSE)
  options(sass.cache = sass::sass_file_cache(sass_dir))
}

# Source API and UI helpers for unit tests if not already loaded.
if (!exists("fetch_taxonomy", mode = "function")) {
  source(file.path(APP_ROOT, "R", "ebird_api.R"))
}
if (!exists("build_info_dialog", mode = "function")) {
  source(file.path(APP_ROOT, "R", "info_page.R"))
}

clear_ebird_cache <- function(env = .ebird_cache) {
  rm(list = ls(envir = env, all.names = TRUE), envir = env)
}

json_response <- function(body, status = 200L) {
  httr2::response_json(status_code = status, body = body)
}

fixture_taxonomy_raw <- function() {
  list(
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      order = "Passeriformes",
      familyComName = "Nuthatches",
      category = "species"
    ),
    list(
      speciesCode = "rebnut",
      comName = "Red-breasted Nuthatch",
      sciName = "Sitta canadensis",
      order = "Passeriformes",
      familyComName = "Nuthatches",
      category = "species"
    ),
    list(
      speciesCode = "whbnut",
      comName = "White-breasted Nuthatch",
      sciName = "Sitta carolinensis",
      order = "Passeriformes",
      familyComName = "Nuthatches",
      category = "species"
    ),
    list(
      speciesCode = "nuthat",
      comName = "nuthatch sp.",
      sciName = "Sitta sp.",
      order = "Passeriformes",
      familyComName = "Nuthatches",
      category = "spuh"
    ),
    list(
      speciesCode = "paibun",
      comName = "Painted Bunting",
      sciName = "Passerina ciris",
      order = "Passeriformes",
      familyComName = "Cardinals and Allies",
      category = "species"
    )
  )
}

fixture_sightings_ga_raw <- function(today = Sys.Date()) {
  list(
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L1001",
      locName = "Piedmont Park",
      obsDt = paste0(format(today, "%Y-%m-%d"), " 08:15"),
      howMany = 3L,
      lat = 33.7851,
      lng = -84.3738,
      obsValid = TRUE,
      obsReviewed = TRUE,
      locationPrivate = FALSE,
      subId = "S100001"
    ),
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L1002",
      locName = "Backyard Feeder",
      obsDt = paste0(format(today - 8L, "%Y-%m-%d"), " 14:05"),
      howMany = 1L,
      lat = 33.9519,
      lng = -83.3576,
      obsValid = TRUE,
      obsReviewed = FALSE,
      locationPrivate = TRUE,
      subId = "S100002"
    ),
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L1003",
      locName = "Kennesaw Mountain",
      obsDt = format(today - 20L, "%Y-%m-%d"),
      lat = 33.9831,
      lng = -84.5780,
      obsValid = FALSE,
      obsReviewed = FALSE,
      locationPrivate = FALSE,
      subId = "S100003"
    ),
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L_BAD",
      locName = "Missing Coords Site",
      obsDt = format(today - 2L, "%Y-%m-%d"),
      howMany = 2L,
      lat = NULL,
      lng = NULL,
      obsValid = TRUE,
      obsReviewed = FALSE,
      locationPrivate = FALSE,
      subId = "S100099"
    )
  )
}

fixture_sightings_nc_raw <- function(today = Sys.Date()) {
  list(
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L2001",
      locName = "Blue Ridge Parkway",
      obsDt = paste0(format(today - 1L, "%Y-%m-%d"), " 09:30"),
      howMany = 5L,
      lat = 35.5951,
      lng = -82.5515,
      obsValid = TRUE,
      obsReviewed = FALSE,
      locationPrivate = FALSE,
      subId = "S200001"
    ),
    # Duplicate (sub_id, loc_id) to verify multi-region deduplication
    list(
      speciesCode = "bnhnut",
      comName = "Brown-headed Nuthatch",
      sciName = "Sitta pusilla",
      locId = "L1001",
      locName = "Piedmont Park",
      obsDt = paste0(format(today, "%Y-%m-%d"), " 08:15"),
      howMany = 3L,
      lat = 33.7851,
      lng = -84.3738,
      obsValid = TRUE,
      obsReviewed = TRUE,
      locationPrivate = FALSE,
      subId = "S100001"
    )
  )
}

fixture_checklist_raw <- function() {
  list(
    subId = "S100001",
    userDisplayName = "Jane Birder",
    obsDt = "2026-12-06 08:15",
    protocolId = "P22",
    durationHrs = 1.25,
    effortDistanceKm = 2.5,
    comments = "Crisp morning along the pine ridge.",
    obs = list(
      list(speciesCode = "norcar", comments = "Singing"),
      list(speciesCode = "bnhnut", comments = "Foraging in loblolly pines; rubber-ducky calls.")
    )
  )
}

fixture_inat_raw <- function(sci_name = "Sitta pusilla", taxon_id = 14807L) {
  list(
    results = list(
      list(
        id = taxon_id,
        name = sci_name,
        default_photo = list(
          medium_url = "https://inaturalist-open-data.s3.amazonaws.com/photos/12345/medium.jpg",
          attribution = "(c) sdrov, some rights reserved (CC BY-NC), uploaded by sdrov"
        )
      )
    )
  )
}

fixture_wikipedia_raw <- function() {
  list(
    originalimage = list(
      source = "https://upload.wikimedia.org/wikipedia/commons/example_nuthatch.jpg"
    ),
    content_urls = list(
      desktop = list(
        page = "https://en.wikipedia.org/wiki/Brown-headed_nuthatch"
      )
    )
  )
}

jpeg_response <- function(bytes = as.raw(c(0xff, 0xd8, 0xff, 0xd9)), status = 200L) {
  httr2::response(
    status_code = status,
    headers = list("Content-Type" = "image/jpeg"),
    body = bytes
  )
}

fixture_gemini_eye_raw <- function(eye_x = 360L, eye_y = 340L, found = TRUE) {
  payload <- jsonlite::toJSON(
    list(eye_x = eye_x, eye_y = eye_y, found = found),
    auto_unbox = TRUE
  )
  list(
    id = "v1_test_interaction",
    status = "completed",
    model = "gemini-helium",
    steps = list(
      list(
        type = "model_output",
        content = list(
          list(type = "text", text = as.character(payload))
        )
      )
    )
  )
}

fixture_gemini_decision_eye_raw <- function(score_x = 3.15, score_y = 2.70, eye_visible = 0.96) {
  list(
    answers = list(
      eye_visible = list(
        type = "noul",
        noul = eye_visible,
        confidence = max(eye_visible, 1 - eye_visible)
      ),
      eye_x = list(
        type = "score",
        score = score_x,
        confidence = 0.85
      ),
      eye_y = list(
        type = "score",
        score = score_y,
        confidence = 0.84
      )
    ),
    usage = list(
      total_input_tokens = 680L,
      total_output_tokens = 0L,
      total_tokens = 680L
    )
  )
}

