# eBird Atlas

Minimalist R Shiny app (`bslib` + `mapgl` MapLibre WebGL) for searching bird species, confirming their official eBird species code, and exploring the last 30 days of Georgia sighting locations (with inline toggles to include adjacent states: `NC`, `SC`, `TN`, `AL`, and `FL`).

## Features

- **Species lookup & confirmation:** Search by common name, scientific name, or eBird species code and confirm the retrieved eBird ID before loading reports.
- **WebGL sighting map:** Built with `mapgl` (`carto_style("positron")` / `positron-no-labels`, no Mapbox token required), color-coded by recency, with rich hover placards and clickable checklist, hotspot, and Google Maps links.
- **Adjacent state expansion:** Starts focused on Georgia (`US-GA`) with inline checkboxes to expand into `NC`, `SC`, `TN`, `AL`, and `FL` using a 10-minute per-region cache.
- **Sliding specimen photo aperture:** Fetches a species photograph via the public iNaturalist API v1 (with Wikipedia REST API fallback) into a draggable vertical aperture along the left edge of the map.
- **On-demand checklist details & report index:** Click any map point or index row to load observer effort and written checklist/species comments.

## Run locally

1. Obtain an eBird API key from https://ebird.org/api/keygen and add it to `~/.Renviron`:
   ```
   EBIRD_KEY=your_key_here
   ```
2. Run the app:
   ```r
   shiny::runApp()
   ```

## Deploy to Posit Connect Cloud

1. Publish this repository as a **Shiny** application on Posit Connect Cloud with `app.R` as the primary file (`renv.lock` is included at the repository root).
2. Under **Variables** in your Connect Cloud content settings, add `EBIRD_KEY` with your eBird API key.
