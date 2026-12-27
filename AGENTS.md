# AGENTS.md

Guidance for coding agents working in this repository (`eBird Atlas`).

## Project Overview

`eBird Atlas` is an R Shiny web application (`bslib` + `mapgl` MapLibre GL JS WebGL) for searching bird species, confirming their official eBird species code, and exploring the last 1–30 days of Georgia (`US-GA`) sightings alongside optional adjacent regions (`US-NC`, `US-SC`, `US-TN`, `US-AL`, `US-FL`).

## Repository Layout

- `app.R` — Entrypoint containing the Shiny UI (`page_fluid`), inline stylesheet (`APP_CSS`), inline client script (`INTERACTION_JS`), and `server` reactive graph.
- `R/ebird_api.R` — HTTP helpers (`httr2`), worker-scoped in-memory cache (`.ebird_cache`), sighting normalization, and XSS-safe HTML placard builder (`build_report_card_html()`). Shiny automatically sources `R/*.R` on startup; `app.R` also guards with `if (!exists("fetch_taxonomy", mode = "function")) source("R/ebird_api.R")`.
- `renv.lock` — Dependency lockfile (R 4.6.1, Posit Package Manager / CRAN) consumed by Posit Connect Cloud.
- `tests/` — Offline `testthat` + `shiny::testServer()` test suite (`tests/testthat.R`, shared fixtures in `tests/testthat/helper-app.R`, and `test-*.R` specs).
- `README.md` — End-user setup and deployment documentation.

## Environment & Commands

### Prerequisites

- **R:** 4.6.1 (see `renv.lock`; uses native pipe `|>` and base `%||%`).
- **API key:** Set `EBIRD_KEY` in `~/.Renviron` locally or under **Variables** in Posit Connect Cloud. Never commit `.Renviron` or API keys.

### Common Commands

```bash
# Run the Shiny app locally
Rscript -e "shiny::runApp()"

# Run the full offline test suite (either entrypoint works)
Rscript -e "testthat::test_dir('tests/testthat', stop_on_failure = TRUE)"
Rscript -e "shiny::runTests()"

# Syntax-check all R sources
Rscript -e "invisible(parse('app.R')); invisible(parse('R/ebird_api.R')); cat('OK\n')"

# Smoke-test helper loading without starting the server
Rscript -e "source('R/ebird_api.R'); cat('key configured:', ebird_key_configured(), '\n')"
```

Run the test suite after every change. Tests mock all HTTP requests via `httr2::local_mocked_responses()` so they run offline without an `EBIRD_KEY`. Also run the app locally when making visual or MapLibre WebGL interaction changes.

## Architecture & Data Flow

### Reactive Flow (`app.R`)

1. **Taxonomy lookup:** Entering a query in `#bird_query` (clicking **Find**, pressing Enter, or clicking a quick-example button) calls `fetch_taxonomy()` and ranks matches via `search_species()` into `rv$candidates`.
2. **Explicit confirmation:** Clicking `#confirm_btn` calls `load_sightings_for_regions()`, which fetches sightings for `US-GA` plus any checked `input$adjacent_states` over `input$days` (`7`, `14`, or `30`). When the confirmed species changes, it also fetches a photograph via `fetch_species_photo()`.
3. **Live region and window updates:** Once `rv$confirmed_species` is set, toggling `input$adjacent_states` or `input$days` immediately reloads sightings via `load_sightings_for_regions()`.
4. **Client-side filtering:** `input$public_only` filters `rv$sightings` in `filtered_sightings()`; `input$index_filter` filters the below-the-fold Report Index in `index_filtered_df()`.
5. **Map rendering vs. proxy updates:**
   - `output$map` (`renderMaplibre`) initializes the Carto basemap (`positron` or `positron-no-labels`, no Mapbox token required) and re-renders only when `input$basemap` changes (reading `isolate(filtered_sf())`).
   - Sighting updates and `input$public_only` toggles update markers via `maplibre_proxy("map")` (`clear_layer("sightings")` + `add_sightings_layer()`) without recreating the WebGL canvas.
6. **On-demand checklist details:** Clicking a map circle (`input$map_feature_click`) or a Report Index row (`input$index_row_click`) calls `load_checklist_inspector()`, fetching observer effort and species/checklist comments from eBird into `output$checklist_strip`.

### External APIs & Caching (`R/ebird_api.R`)

- **eBird API v2** (`https://api.ebird.org/v2`, header `x-ebirdapitoken`, 30 s timeout):
  - `GET /ref/taxonomy/ebird?fmt=json` — full taxonomy (~18k taxa), cached in `.ebird_cache$taxonomy` for the worker lifetime.
  - `GET /data/obs/{region}/recent/{species_code}?back={days}` — latest sighting per unique location (`days` clamped to `1..30`), cached per `(species_code, region, days)` for 10 minutes (`cache_ttl_sec = 600`), including empty results.
  - `GET /product/checklist/view/{sub_id}` — checklist metadata and observer comments, cached per `(sub_id, species_code)` for the worker lifetime.
- **Species photographs & optional eye-alignment** (matched by scientific name; custom header `User-Agent: ebird-atlas-shiny/1.0`):
  - Primary: iNaturalist API v1 (`GET https://api.inaturalist.org/v1/taxa`), upgrading display photograph URLs to `large`.
  - Fallback: Wikipedia REST API v1 (`GET https://en.wikipedia.org/api/rest_v1/page/summary/{slug}`).
  - Optional eye detection (`detect_bird_eye()`): When `GEMINI_API_KEY` is set, calls `POST https://generativelanguage.googleapis.com/v1beta/decisions` (`gemini-decision-2` default, 0 output tokens; overridable via `GEMINI_MODEL` and `GEMINI_EYE_RESOLUTION` defaulting to `"medium"`) passing the compact `medium`/thumbnail URL directly via `uri` (with automatic inline base64 fallback) to evaluate a visibility `noul` check and two 10-band horizontal/vertical `score` rubrics in one forward pass, yielding continuous `[0.05, 0.95]` `focus_x` / `focus_y` coordinates; silently falls back to center (`0.5`) when unset or on error. Explicit non-decision `GEMINI_MODEL` overrides (e.g. `gemini-helium`) route to `POST /v1/interactions` (`store = FALSE`, `thinking_level = "low"`).
  - `fetch_sightings_and_photo()` runs uncached eBird region queries and iNaturalist `/v1/taxa` lookups concurrently via `httr2::req_perform_parallel()`.
  - Non-null results are cached per scientific name (and per image URL for eye coordinates) for the worker lifetime.

### Client-Side JavaScript (`INTERACTION_JS`)

- Enter in `#bird_query` clicks `#search_btn`.
- Clicking `.index-row` (outside `<a>` links) sends `Shiny.setInputValue('index_row_click', { sub_id, nonce })` and smooth-scrolls to `#mapStage`.
- A `shiny:value` listener on `photo_panel` initializes the sliding flush borderless specimen photo aperture on the left edge of the map (40% map width with a right-edge transparency mask, aligning `data-focus-x`/`data-focus-y` to the visible horizontal center, clamped pointer drag-to-pan, double-click to recenter, hide/reopen toggle).

## Design & Styling Conventions

- **Palette:** Warm museum paper (`#F4F3EC`), sumi-ink (`#141413`), vermilion for `0-3 days` (`#C24127`, placard accent `#E56B4E`), archival slate for `4-14 days` (`#2F5B78`, placard accent `#84B2CE`), and stone for `15-30 days` (`#8C897F`, placard accent `#A6A298`).
- **Typography & chrome:** `Cochin` / `Cormorant Infant` display serif, `Avenir Next` / `DM Sans` UI sans-serif, `font-variant-numeric: tabular-nums`, hairline borders, and square (`0px` radius) controls.
- **Consistency:** Keep color tokens synchronized across `APP_CSS`, `bs_theme()`, `CARD_TOOLTIP_STYLE` / `CARD_POPUP_STYLE`, `output$map` legend HTML, and `.recency_color()` / `.placard_accent()` in `R/ebird_api.R`.
- **Map warming:** `.map-frame .maplibregl-canvas` applies a subtle sepia/contrast CSS filter so Carto Positron blends into `#F4F3EC` without tinting `.museum-placard` popups.

## Coding Guidelines & Gotchas

- **XSS safety:** Escape every dynamic string inserted into raw HTML (`build_report_card_html()`) with `htmltools::htmlEscape()` (pass `attribute = TRUE` for `href` and attribute values).
- **Schema parity on empty regions:** `fetch_recent_sightings()` returns an explicit typed empty `tibble` when eBird returns zero sightings. If you add or rename columns in the populated sighting tibble, update the empty tibble definition in the same function so `dplyr::bind_rows()` across regions stays type-safe.
- **Coordinate order:** Always pass `coords = c("lng", "lat")` (longitude first, latitude second) with `crs = 4326, remove = FALSE` to `sf::st_as_sf()`, and `c(lng, lat)` to `mapgl::fly_to()`.
- **Worker-scoped cache:** `.ebird_cache` lives at module scope and is shared across all Shiny sessions on the same R worker. Never store session-specific state in `.ebird_cache`.
- **Dependency management:** Direct imports are `shiny`, `bslib`, `mapgl`, `sf`, `dplyr`, `tibble`, `lubridate`, `htmltools`, and `httr2`. If you add or remove an R package, update `renv.lock` so Posit Connect Cloud deployments remain reproducible.

## Deployment (Posit Connect Cloud)

- Publish as a **Shiny** application with `app.R` as the primary file and `renv.lock` at the repository root.
- Configure `EBIRD_KEY` under **Variables** in Posit Connect Cloud content settings.
