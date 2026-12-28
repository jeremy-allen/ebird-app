# UI structure, CSS layout invariants, and color token synchronization tests.

load_app_env <- function() {
  env <- new.env(parent = globalenv())
  sys.source(file.path(APP_ROOT, "R", "ebird_api.R"), envir = env)
  sys.source(file.path(APP_ROOT, "R", "info_page.R"), envir = env)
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
    "bird_query", "search_btn", "confirm_controls", "basemap", "info_btn", "key_banner", "specimen_header",
    "adjacent_states", "days", "public_only", "mapStage", "map",
    "photo_panel", "checklist_strip", "telemetry_left",
    "indexSection", "index_filter", "index_count", "report_index",
    "footer_info_btn", "info_dialog", "info_dialog_title"
  )

  for (id in expected_ids) {
    node <- xml2::xml_find_first(doc, sprintf("//*[@id='%s']", id))
    expect_false(inherits(node, "xml_missing"), info = paste("Missing element with id:", id))
  }

  # confirm_controls lives directly beside search_btn inside .search-inline in the topbar
  confirm_node <- xml2::xml_find_first(doc, "//*[contains(@class, 'search-inline')]/*[@id='confirm_controls']")
  expect_false(inherits(confirm_node, "xml_missing"))

  # photo_panel carries the photo-rail-clip overlay class
  photo_node <- xml2::xml_find_first(doc, "//*[@id='photo_panel']")
  expect_match(xml2::xml_attr(photo_node, "class"), "photo-rail-clip")

  # specimen-controls keeps states on group 1 and days + public_only on group 2 in one horizontal row
  ctrl_lines <- xml2::xml_find_all(doc, "//*[contains(@class, 'specimen-controls')]/*[contains(@class, 'control-line')]")
  expect_equal(length(ctrl_lines), 2L)
  expect_false(inherits(xml2::xml_find_first(ctrl_lines[[2]], ".//*[@id='days']"), "xml_missing"))
  expect_false(inherits(xml2::xml_find_first(ctrl_lines[[2]], ".//*[@id='public_only']"), "xml_missing"))

  # Default lookback window is 7 days for faster initial loads
  checked_days <- xml2::xml_find_all(doc, "//*[@id='days']//input[@type='radio' and @checked]")
  expect_equal(length(checked_days), 1L)
  expect_equal(xml2::xml_attr(checked_days[[1]], "value"), "7")
})

test_that("map stage is edge-to-edge and photo aperture sits flush without container chrome, fades right, and stays within 40% width", {
  app_env <- load_app_env()
  css <- app_env$APP_CSS

  # Specimen band uses compact single-row padding, hairline divider, and horizontal right controls
  specimen_band_block <- regmatches(css, regexpr("\\.specimen-band\\s*\\{[^}]*\\}", css))
  expect_match(specimen_band_block, "border-bottom:\\s*1px solid var\\(--rule\\);")
  specimen_ctrl_block <- regmatches(css, regexpr("\\.specimen-controls\\s*\\{[^}]*\\}", css))
  expect_match(specimen_ctrl_block, "flex-direction:\\s*row;")

  # Never hide empty confirm_controls with display: none (triggers Shiny suspendWhenHidden)
  expect_false(grepl("\\.confirm-inline:empty\\s*\\{[^}]*display:\\s*none", css))

  # Map stage spans edge-to-edge with zero outer padding
  map_stage_block <- regmatches(css, regexpr("\\.map-stage\\s*\\{[^}]*\\}", css))
  expect_match(map_stage_block, "padding:\\s*0;")

  # Clip container enforces clip-path alongside overflow: hidden
  rail_block <- regmatches(css, regexpr("\\.photo-rail-clip\\s*\\{[^}]*\\}", css))
  expect_match(rail_block, "overflow:\\s*hidden;")
  expect_match(rail_block, "clip-path:\\s*inset\\(0\\);")

  # Borderless flush aperture matches map top/left/bottom, caps width at 40%, and removes box chrome
  aperture_block <- regmatches(css, regexpr("\\.photo-aperture\\s*\\{[^}]*\\}", css))
  expect_match(aperture_block, "top:\\s*0;")
  expect_match(aperture_block, "left:\\s*0;")
  expect_match(aperture_block, "bottom:\\s*0;")
  expect_match(aperture_block, "width:\\s*40%;")
  expect_match(aperture_block, "max-width:\\s*40%;")
  expect_match(aperture_block, "background:\\s*transparent;")
  expect_match(aperture_block, "border:\\s*none;")
  expect_match(aperture_block, "box-shadow:\\s*none;")
  expect_match(aperture_block, "visibility:\\s*hidden;")
  expect_match(aperture_block, "opacity:\\s*0;")

  # Photo stage applies a CSS mask gradient to dissolve the right edge to transparency
  stage_block <- regmatches(css, regexpr("\\.photo-stage\\s*\\{[^}]*\\}", css))
  expect_match(stage_block, "mask-image:\\s*linear-gradient\\(")
  expect_match(stage_block, "to right")
  expect_match(stage_block, "transparent\\s+100%")

  # Close button stays anchored on the solid left side (not floating in the faded right zone)
  close_block <- regmatches(css, regexpr("\\.photo-close-btn\\s*\\{[^}]*\\}", css))
  expect_match(close_block, "left:\\s*14px;")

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

test_that("Info page dialog credits eBird citizen science, Gemini 4 Neon in Antigravity, and all R packages", {
  app_env <- load_app_env()
  rendered <- htmltools::renderTags(app_env$ui)
  html <- as.character(rendered$html)
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))

  dlg <- xml2::xml_find_first(doc, "//dialog[@id='info_dialog']")
  expect_false(inherits(dlg, "xml_missing"))
  expect_equal(xml2::xml_attr(dlg, "closedby"), "any")
  expect_equal(xml2::xml_attr(dlg, "aria-labelledby"), "info_dialog_title")
  expect_true(is.na(xml2::xml_attr(dlg, "role")))
  expect_true(is.na(xml2::xml_attr(dlg, "aria-modal")))

  # Main heading inside modal dialog uses h1 and close controls use native dialog forms + JS close hook
  h1 <- xml2::xml_find_first(dlg, ".//h1[@id='info_dialog_title']")
  expect_false(inherits(h1, "xml_missing"))
  close_forms <- xml2::xml_find_all(dlg, ".//form[@method='dialog']")
  expect_gte(length(close_forms), 1L)
  close_btns <- xml2::xml_find_all(dlg, ".//button[@data-close-info]")
  expect_gte(length(close_btns), 2L)

  expect_true(grepl("<strong>eBird</strong>,", html, fixed = TRUE))
  expect_true(grepl("<strong>Antigravity</strong>.", html, fixed = TRUE))

  dlg_text <- xml2::xml_text(dlg)
  expect_false(grepl("—", dlg_text, fixed = TRUE))
  expect_match(dlg_text, "citizen science", ignore.case = TRUE)
  expect_match(dlg_text, "Cornell Lab of Ornithology", fixed = TRUE)
  expect_match(dlg_text, "Photo Framing", fixed = TRUE)
  expect_match(dlg_text, "Gemini Decision 2", fixed = TRUE)
  expect_match(dlg_text, "Gemini 4 Neon", fixed = TRUE)
  expect_match(dlg_text, "Antigravity", fixed = TRUE)
  expect_match(dlg_text, "Posit Connect Cloud", fixed = TRUE)

  # Photo Framing section embeds the eye-alignment benchmark chart
  expect_true(file.exists(file.path(APP_ROOT, "www", "eye_alignment_speed.png")))
  bench_img <- xml2::xml_find_first(dlg, ".//img[@src='eye_alignment_speed.png']")
  expect_false(inherits(bench_img, "xml_missing"))
  expect_true(nzchar(xml2::xml_attr(bench_img, "alt")))

  # Key eBird, hosting, and partner links are present with safe external attributes
  links <- xml2::xml_find_all(dlg, ".//a")
  hrefs <- xml2::xml_attr(links, "href")
  for (expected_url in c(
    "https://ebird.org",
    "https://ebird.org/about",
    "https://www.birds.cornell.edu",
    "https://science.ebird.org",
    "https://connect.posit.cloud"
  )) {
    expect_true(expected_url %in% hrefs, info = paste("Missing eBird link:", expected_url))
  }
  expect_true(all(xml2::xml_attr(links, "target") == "_blank"))
  expect_true(all(grepl("noopener", xml2::xml_attr(links, "rel"))))

  # All 9 direct R packages are cited
  cited_pkgs <- xml2::xml_text(xml2::xml_find_all(dlg, ".//code[contains(@class, 'citation-pkg')]"))
  expect_setequal(
    cited_pkgs,
    c("shiny", "bslib", "mapgl", "sf", "dplyr", "tibble", "lubridate", "htmltools", "httr2")
  )

  # Modal CSS enforces scroll containment and scopes display to [open]
  css <- app_env$APP_CSS
  base_block <- regmatches(css, regexpr("dialog\\.info-page\\s*\\{[^}]*\\}", css))
  expect_false(grepl("\\bdisplay\\s*:", base_block))
  expect_match(css, "dialog\\.info-page\\[open\\]\\s*\\{[^}]*display:\\s*flex;")
  expect_match(css, "dialog\\.info-page:modal\\s*\\{[^}]*overscroll-behavior:\\s*contain;")
  expect_match(css, "dialog\\.info-page::backdrop\\s*\\{[^}]*overflow:\\s*hidden;")
  expect_match(css, "dialog\\.info-page::backdrop\\s*\\{[^}]*overscroll-behavior:\\s*contain;")
})

test_that("Hermit Thrush logo precedes site title in topbar and powers creative Info page plates", {
  app_env <- load_app_env()
  rendered <- htmltools::renderTags(app_env$ui)
  doc <- xml2::read_html(paste0("<html><body>", as.character(rendered$html), "</body></html>"))

  expect_true(file.exists(file.path(APP_ROOT, "www", "atlas-bird.png")))
  sm_webp <- file.path(APP_ROOT, "www", "atlas-bird-sm.webp")
  lg_webp <- file.path(APP_ROOT, "www", "atlas-bird.webp")
  expect_true(file.exists(sm_webp))
  expect_true(file.exists(lg_webp))
  expect_lt(file.info(sm_webp)$size, 15 * 1024)
  expect_lt(file.info(lg_webp)$size, 100 * 1024)

  # Topbar brand lockup places the logo image directly before the eBird Atlas wordmark
  brand <- xml2::xml_find_first(doc, "//header[contains(@class, 'atlas-topbar')]//*[contains(@class, 'atlas-brand')]")
  expect_false(inherits(brand, "xml_missing"))
  brand_children <- xml2::xml_children(brand)
  expect_equal(xml2::xml_name(brand_children[[1]]), "img")
  expect_equal(xml2::xml_attr(brand_children[[1]], "src"), "atlas-bird.png")
  expect_match(xml2::xml_attr(brand_children[[1]], "srcset"), "atlas-bird-sm\\.webp 108w")
  expect_equal(xml2::xml_attr(brand_children[[1]], "sizes"), "27px")
  expect_equal(xml2::xml_attr(brand_children[[1]], "alt"), "Hermit Thrush emblem")
  expect_match(xml2::xml_attr(brand_children[[2]], "class"), "atlas-wordmark")
  expect_equal(xml2::xml_text(brand_children[[2]]), "eBird Atlas")

  # Info dialog reuses atlas-bird.png + WebP srcset across the hero triptych slits and footer peek
  dlg <- xml2::xml_find_first(doc, "//dialog[@id='info_dialog']")
  slit_imgs <- xml2::xml_find_all(dlg, ".//*[contains(@class, 'info-plate-slit')]//img[@src='atlas-bird.png']")
  expect_equal(length(slit_imgs), 3L)

  peek_img <- xml2::xml_find_first(dlg, ".//*[contains(@class, 'info-footer-peek')]//img[@src='atlas-bird.png']")
  expect_false(inherits(peek_img, "xml_missing"))

  all_info_imgs <- xml2::xml_find_all(dlg, ".//img[@src='atlas-bird.png']")
  expect_equal(length(all_info_imgs), 4L)
  expect_true(all(grepl("atlas-bird\\.webp 819w", xml2::xml_attr(all_info_imgs, "srcset"))))
  expect_true(all(xml2::xml_attr(all_info_imgs, "alt") == ""))
  expect_true(all(xml2::xml_attr(all_info_imgs, "loading") == "lazy"))
  expect_true(all(xml2::xml_attr(all_info_imgs, "fetchpriority") == "low"))
})
