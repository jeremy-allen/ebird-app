# Editorial Info page modal (<dialog>) for eBird Atlas:
# - Thanks and explains eBird as a citizen science project with links
# - Credits Gemini 4 Neon in Antigravity
# - Lists formal citations for the direct R packages used by the app

library(htmltools)

.safe_pkg_version <- function(pkg, fallback) {
  tryCatch(
    as.character(utils::packageVersion(pkg)),
    error = function(e) fallback
  )
}

get_package_citations <- function() {
  specs <- list(
    list(
      pkg      = "shiny",
      fallback = "1.14.0",
      role     = "Reactive web application runtime",
      citation = "Chang W, Cheng J, Allaire J, Sievert C, Schloerke B, Aden-Buie G, Xie Y, Allen J, McPherson J, Dipert A, Borges B (2026). shiny: Web Application Framework for R.",
      url      = "https://shiny.posit.co/"
    ),
    list(
      pkg      = "bslib",
      fallback = "0.12.0",
      role     = "Bootstrap 5 theming and web font loading",
      citation = "Sievert C, Cheng J, Aden-Buie G (2026). bslib: Custom 'Bootstrap' 'Sass' Themes for 'shiny' and 'rmarkdown'.",
      url      = "https://rstudio.github.io/bslib/"
    ),
    list(
      pkg      = "mapgl",
      fallback = "0.5.2",
      role     = "MapLibre GL JS WebGL canvas, circle layers, and proxy updates",
      citation = "Walker K (2026). mapgl: Interactive Maps with 'Mapbox GL JS' and 'MapLibre GL JS'. doi:10.32614/CRAN.package.mapgl.",
      url      = "https://walker-data.com/mapgl/"
    ),
    list(
      pkg      = "sf",
      fallback = "1.1-3",
      role     = "EPSG:4326 spatial point geometry for sighting coordinates",
      citation = "Pebesma E (2018). Simple Features for R: Standardized Support for Spatial Vector Data. The R Journal, 10(1), 439-446. doi:10.32614/RJ-2018-009. Pebesma E, Bivand R (2023). Spatial Data Science: With applications in R. Chapman and Hall/CRC.",
      url      = "https://r-spatial.github.io/sf/"
    ),
    list(
      pkg      = "dplyr",
      fallback = "1.2.1",
      role     = "Taxonomy ranking, deduplication, and sighting filtering",
      citation = "Wickham H, François R, Henry L, Müller K, Vaughan D (2026). dplyr: A Grammar of Data Manipulation. doi:10.32614/CRAN.package.dplyr.",
      url      = "https://dplyr.tidyverse.org/"
    ),
    list(
      pkg      = "tibble",
      fallback = "3.3.1",
      role     = "Typed data frames for taxonomy and sighting records",
      citation = "Müller K, Wickham H (2026). tibble: Simple Data Frames. doi:10.32614/CRAN.package.tibble.",
      url      = "https://tibble.tidyverse.org/"
    ),
    list(
      pkg      = "lubridate",
      fallback = "1.9.5",
      role     = "Observation timestamp parsing",
      citation = "Grolemund G, Wickham H (2011). Dates and Times Made Easy with lubridate. Journal of Statistical Software, 40(3), 1-25.",
      url      = "https://lubridate.tidyverse.org/"
    ),
    list(
      pkg      = "htmltools",
      fallback = "0.5.9",
      role     = "HTML composition and XSS-safe escaping in sighting placards",
      citation = "Cheng J, Sievert C, Schloerke B, Chang W, Xie Y, Allen J (2025). htmltools: Tools for HTML. doi:10.32614/CRAN.package.htmltools.",
      url      = "https://rstudio.github.io/htmltools/"
    ),
    list(
      pkg      = "httr2",
      fallback = "1.3.0",
      role     = "HTTP client for eBird API v2, iNaturalist, and Wikipedia requests",
      citation = "Wickham H (2026). httr2: Perform HTTP Requests and Process the Responses.",
      url      = "https://httr2.r-lib.org/"
    )
  )

  lapply(specs, function(item) {
    item$version <- .safe_pkg_version(item$pkg, item$fallback)
    item
  })
}

build_info_dialog <- function() {
  pkg_items <- lapply(get_package_citations(), function(item) {
    tags$li(
      class = "citation-row",
      div(
        class = "citation-head",
        div(
          class = "citation-pkg-group",
          tags$code(class = "citation-pkg", item$pkg),
          span(class = "citation-ver", paste0("v", item$version)),
          span(class = "citation-role", item$role)
        ),
        tags$a(
          href = item$url,
          target = "_blank",
          rel = "noopener noreferrer",
          class = "index-ext",
          "Docs ↗"
        )
      ),
      tags$p(class = "citation-text", item$citation)
    )
  })

  ebird_links <- list(
    list(label = "eBird ↗", href = "https://ebird.org"),
    list(label = "About eBird ↗", href = "https://ebird.org/about"),
    list(label = "Cornell Lab of Ornithology ↗", href = "https://www.birds.cornell.edu"),
    list(label = "eBird Science ↗", href = "https://science.ebird.org"),
    list(label = "eBird API Key ↗", href = "https://ebird.org/api/keygen"),
    list(label = "iNaturalist ↗", href = "https://www.inaturalist.org")
  )

  ebird_link_tags <- lapply(ebird_links, function(lnk) {
    tags$a(
      href = lnk$href,
      target = "_blank",
      rel = "noopener noreferrer",
      class = "info-ext-link",
      lnk$label
    )
  })

  tags$dialog(
    id = "info_dialog",
    class = "info-page",
    closedby = "any",
    `aria-labelledby` = "info_dialog_title",
    div(
      class = "info-shell",
      tags$header(
        class = "info-topbar",
        div(
          class = "topbar-left",
          span(class = "atlas-wordmark", "eBird Atlas"),
          span(class = "info-crumb", "/ Info")
        ),
        tags$form(
          method = "dialog",
          class = "info-close-form",
          tags$button(
            type = "submit",
            class = "btn quiet-link-btn info-close-btn",
            `data-close-info` = "1",
            autofocus = "autofocus",
            "← Back to Atlas"
          )
        )
      ),
      div(
        class = "info-body",
        div(
          class = "info-hero",
          span(class = "info-kicker", "About & Provenance"),
          tags$h1(id = "info_dialog_title", class = "specimen-title", "eBird Atlas"),
          tags$p(
            class = "info-lead",
            "An editorial field atlas for confirming official eBird species IDs and exploring the last 1–30 days of Georgia and neighboring-state bird sightings."
          )
        ),

        # Section 01: Gratitude for eBird and citizen science
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_ebird_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "01"),
            tags$h2(id = "info_ebird_heading", class = "info-section-title", "Thank You, eBird")
          ),
          div(
            class = "info-section-content",
            tags$p(
              class = "info-copy",
              "Every sighting mapped in eBird Atlas exists because of ",
              tags$strong("eBird", .noWS = "after"),
              ", an extraordinary global citizen science project managed by the Cornell Lab of Ornithology. Every day, citizen scientists around the world submit checklists recording the birds they see and hear—along with location, date, count, and observer effort—while volunteer regional reviewers help verify notable sightings."
            ),
            tags$p(
              class = "info-copy",
              "Together, those checklists form one of the largest biodiversity datasets on Earth, supporting migration research, conservation planning, habitat protection, and open field tools. We are deeply grateful to the citizen scientists, regional reviewers, and Cornell Lab of Ornithology team who keep this data open and trustworthy."
            ),
            tags$p(
              class = "info-copy info-copy-muted",
              "eBird Atlas queries live taxonomy, recent regional sightings (up to a 30-day lookback, latest sighting per unique location), and checklist details from the eBird API v2. Species photographs are matched by scientific name via the public iNaturalist API v1, with Wikipedia and Wikimedia Commons as fallback."
            ),
            div(class = "info-link-row", ebird_link_tags)
          )
        ),

        # Section 02: Built with Gemini 4 Neon in Antigravity & hosted on Posit Connect Cloud
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_build_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "02"),
            tags$h2(id = "info_build_heading", class = "info-section-title", "How It Was Built")
          ),
          div(
            class = "info-section-content",
            tags$p(
              class = "info-copy",
              "eBird Atlas was designed and built with ",
              tags$strong("Gemini 4 Neon"),
              " in ",
              tags$strong("Antigravity", .noWS = "after"),
              "—from the eBird API v2 integration, interactive MapLibre WebGL cartography, and sliding specimen photo aperture to the museum-catalog visual system and offline automated test suite."
            ),
            tags$p(
              class = "info-copy",
              "eBird Atlas is hosted on ",
              tags$a(
                href = "https://connect.posit.cloud",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "info-ext-link",
                .noWS = "after",
                "Posit Connect Cloud ↗"
              ),
              ", deploying directly from this repository with reproducible R package management via ",
              tags$code("renv.lock", .noWS = "after"),
              "."
            ),
            tags$dl(
              class = "info-meta-grid",
              div(
                class = "info-meta-cell",
                tags$dt("Model"),
                tags$dd("Gemini 4 Neon")
              ),
              div(
                class = "info-meta-cell",
                tags$dt("Environment"),
                tags$dd("Antigravity")
              ),
              div(
                class = "info-meta-cell",
                tags$dt("Hosting"),
                tags$dd(
                  tags$a(
                    href = "https://connect.posit.cloud",
                    target = "_blank",
                    rel = "noopener noreferrer",
                    class = "info-ext-link",
                    "Posit Connect Cloud ↗"
                  )
                )
              ),
              div(
                class = "info-meta-cell",
                tags$dt("Runtime"),
                tags$dd(paste0("R ", as.character(getRversion()), " · Shiny"))
              )
            )
          )
        ),

        # Section 03: R packages cited
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_packages_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "03"),
            tags$h2(id = "info_packages_heading", class = "info-section-title", "R Packages Cited"),
            tags$p(
              class = "info-section-note",
              "Direct R packages imported by eBird Atlas, with installed versions and formal citations."
            )
          ),
          div(
            class = "info-section-content",
            tags$ol(class = "citation-list", pkg_items),
            tags$p(
              class = "info-copy info-copy-muted info-r-credit",
              "Built on ",
              tags$a(
                href = "https://www.r-project.org/",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "index-ext",
                "R: A Language and Environment for Statistical Computing"
              ),
              " (R Core Team). Cartography rendered with MapLibre GL JS over CARTO Positron and OpenStreetMap data."
            )
          )
        )
      ),
      tags$footer(
        class = "info-footer",
        span("eBird Atlas · Citizen science sightings via eBird API v2 · Hosted on Posit Connect Cloud · Built with Gemini 4 Neon in Antigravity"),
        tags$form(
          method = "dialog",
          class = "info-close-form",
          tags$button(
            type = "submit",
            class = "btn quiet-link-btn",
            `data-close-info` = "1",
            "← Back to Atlas"
          )
        )
      )
    )
  )
}
