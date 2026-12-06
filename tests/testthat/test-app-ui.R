# UI structure, CSS layout invariants, and color token synchronization tests.

load_app_env <- function() {
  env <- new.env(parent = globalenv())
  sys.source(file.path(APP_ROOT, "R", "ebird_api.R"), envir = env)
  sys.source(file.path(APP_ROOT, "app.R"), envir = env)
  env
}

test_that("app constants define Georgia as base region and expected choices", {
  app_env <- load_app_env()

  expect_equal(app_env$BASE_REGION, "US-GA")
  expect_equal(
    unname(app_env$ADJACENT_STATE_CHOICES),
    c("US-NC", "US-SC", "US-TN", "US-AL", "US-FL")
  )
  expect_equal(unname(app_env$DAY_WINDOW_CHOICES), c("7", "14", "30"))
})

test_that("UI renders all expected interactive inputs and Shiny outputs", {
  app_env <- load_app_env()
  rendered <- htmltools::renderTags(app_env$ui)
  doc <- xml2::read_html(paste0("<html><body>", as.character(rendered$html), "</body></html>"))

  expected_ids <- c(
    "bird_query", "search_btn", "basemap", "key_banner", "specimen_header",
    "adjacent_states", "days", "public_only", "mapStage", "map",
    "photo_panel", "checklist_strip", "telemetry_left",
    "indexSection", "index_filter", "index_count", "report_index"
  )

  for (id in expected_ids) {
    node <- xml2::xml_find_first(doc, sprintf("//*[@id='%s']", id))
    expect_false(inherits(node, "xml_missing"), info = paste("Missing element with id:", id))
  }

  # photo_panel carries the photo-rail-clip overlay class
  photo_node <- xml2::xml_find_first(doc, "//*[@id='photo_panel']")
  expect_match(xml2::xml_attr(photo_node, "class"), "photo-rail-clip")
})

test_that("photo aperture floats inside map frame with paper border and reopen tab stays hidden in place", {
  app_env <- load_app_env()
  css <- app_env$APP_CSS

  # Clip container enforces clip-path alongside overflow: hidden
  rail_block <- regmatches(css, regexpr("\\.photo-rail-clip\\s*\\{[^}]*\\}", css))
  expect_match(rail_block, "overflow:\\s*hidden;")
  expect_match(rail_block, "clip-path:\\s*inset\\(0\\);")

  # Floating aperture has top/left/bottom inset and uses site paper color for border
  aperture_block <- regmatches(css, regexpr("\\.photo-aperture\\s*\\{[^}]*\\}", css))
  expect_match(aperture_block, "top:\\s*14px;")
  expect_match(aperture_block, "left:\\s*14px;")
  expect_match(aperture_block, "bottom:\\s*14px;")
  expect_match(aperture_block, "border:\\s*3px solid var\\(--paper\\);")
  expect_match(aperture_block, "visibility:\\s*hidden;")
  expect_match(aperture_block, "opacity:\\s*0;")

  # Reopen button is hidden in place inside the map frame (never parked off-screen to the left)
  reopen_block <- regmatches(css, regexpr("\\.photo-reopen-tab\\s*\\{[^}]*\\}", css))
  expect_match(reopen_block, "left:\\s*14px;")
  expect_match(reopen_block, "opacity:\\s*0;")
  expect_match(reopen_block, "visibility:\\s*hidden;")
  expect_match(reopen_block, "pointer-events:\\s*none;")
  expect_false(grepl("translateX\\(-", reopen_block))
})

test_that("palette tokens stay synchronized across APP_CSS, legend, and R/ebird_api.R", {
  app_env <- load_app_env()
  css <- app_env$APP_CSS
  html <- as.character(htmltools::renderTags(app_env$ui)$html)

  expect_match(css, "--paper:\\s*#F4F3EC;")
  expect_match(css, "--ink:\\s*#141413;")
  expect_match(css, "--accent-1:\\s*#C24127;")
  expect_match(css, "--accent-2:\\s*#2F5B78;")
  expect_match(css, "--accent-old:\\s*#8C897F;")

  for (hex in app_env$.recency_color(c("0-3 days", "4-14 days", "15-30 days"))) {
    expect_true(grepl(hex, html, fixed = TRUE), info = paste("Legend missing recency color:", hex))
  }
})
