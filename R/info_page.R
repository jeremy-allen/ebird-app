# Info page modal (<dialog>) for eBird Atlas:
# - Thanks and explains eBird as a citizen science project with links
# - Explains how Gemini Decision 2 aligns bird photos in the map frame
# - Credits Gemini 4 Neon in Antigravity and Posit Connect Cloud hosting
# - Lists formal citations for the nine R packages that eBird Atlas imports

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
      role     = "Runs the interactive web app and server logic",
      citation = "Chang W, Cheng J, Allaire J, Sievert C, Schloerke B, Aden-Buie G, Xie Y, Allen J, McPherson J, Dipert A, Borges B (2026). shiny: Web Application Framework for R.",
      url      = "https://shiny.posit.co/"
    ),
    list(
      pkg      = "bslib",
      fallback = "0.12.0",
      role     = "Handles page styling and loads web fonts",
      citation = "Sievert C, Cheng J, Aden-Buie G (2026). bslib: Custom 'Bootstrap' 'Sass' Themes for 'shiny' and 'rmarkdown'.",
      url      = "https://rstudio.github.io/bslib/"
    ),
    list(
      pkg      = "mapgl",
      fallback = "0.5.2",
      role     = "Draws the interactive WebGL map and sighting circles",
      citation = "Walker K (2026). mapgl: Interactive Maps with 'Mapbox GL JS' and 'MapLibre GL JS'. doi:10.32614/CRAN.package.mapgl.",
      url      = "https://walker-data.com/mapgl/"
    ),
    list(
      pkg      = "sf",
      fallback = "1.1-3",
      role     = "Converts sighting latitude and longitude into map points",
      citation = "Pebesma E (2018). Simple Features for R: Standardized Support for Spatial Vector Data. The R Journal, 10(1), 439-446. doi:10.32614/RJ-2018-009. Pebesma E, Bivand R (2023). Spatial Data Science: With applications in R. Chapman and Hall/CRC.",
      url      = "https://r-spatial.github.io/sf/"
    ),
    list(
      pkg      = "dplyr",
      fallback = "1.2.1",
      role     = "Ranks search matches, removes duplicates, and filters sightings",
      citation = "Wickham H, François R, Henry L, Müller K, Vaughan D (2026). dplyr: A Grammar of Data Manipulation. doi:10.32614/CRAN.package.dplyr.",
      url      = "https://dplyr.tidyverse.org/"
    ),
    list(
      pkg      = "tibble",
      fallback = "3.3.1",
      role     = "Stores species and sighting tables with consistent column types",
      citation = "Müller K, Wickham H (2026). tibble: Simple Data Frames. doi:10.32614/CRAN.package.tibble.",
      url      = "https://tibble.tidyverse.org/"
    ),
    list(
      pkg      = "lubridate",
      fallback = "1.9.5",
      role     = "Parses sighting dates and times",
      citation = "Grolemund G, Wickham H (2011). Dates and Times Made Easy with lubridate. Journal of Statistical Software, 40(3), 1-25.",
      url      = "https://lubridate.tidyverse.org/"
    ),
    list(
      pkg      = "htmltools",
      fallback = "0.5.9",
      role     = "Builds HTML elements and escapes text in map tooltips and popups",
      citation = "Cheng J, Sievert C, Schloerke B, Chang W, Xie Y, Allen J (2025). htmltools: Tools for HTML. doi:10.32614/CRAN.package.htmltools.",
      url      = "https://rstudio.github.io/htmltools/"
    ),
    list(
      pkg      = "httr2",
      fallback = "1.3.0",
      role     = "Requests data from the eBird, iNaturalist, Wikipedia, and Gemini APIs",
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
          div(
            class = "info-hero-text",
            span(class = "info-kicker", "About"),
            tags$h1(id = "info_dialog_title", class = "specimen-title", "eBird Atlas"),
            tags$p(
              class = "info-lead",
              "Search for a bird, confirm its official eBird species ID, and view the last 1–30 days of sightings in Georgia and five neighboring states."
            )
          ),
          tags$figure(
            class = "info-plate-figure",
            `aria-hidden` = "true",
            div(
              class = "info-plate-triptych",
              div(
                class = "info-plate-slit info-plate-slit-1",
                tags$img(
                  src = "atlas-bird.png",
                  srcset = "atlas-bird-sm.webp 108w, atlas-bird.webp 819w",
                  sizes = "360px",
                  alt = "",
                  class = "info-plate-img",
                  width = 819,
                  height = 731,
                  loading = "lazy",
                  fetchpriority = "low",
                  decoding = "async"
                ),
                span(class = "info-plate-slit-tag", "I · SLATE")
              ),
              div(
                class = "info-plate-slit info-plate-slit-2",
                tags$img(
                  src = "atlas-bird.png",
                  srcset = "atlas-bird-sm.webp 108w, atlas-bird.webp 819w",
                  sizes = "360px",
                  alt = "",
                  class = "info-plate-img",
                  width = 819,
                  height = 731,
                  loading = "lazy",
                  fetchpriority = "low",
                  decoding = "async"
                ),
                span(class = "info-plate-slit-tag", "II · KEY")
              ),
              div(
                class = "info-plate-slit info-plate-slit-3",
                tags$img(
                  src = "atlas-bird.png",
                  srcset = "atlas-bird-sm.webp 108w, atlas-bird.webp 819w",
                  sizes = "360px",
                  alt = "",
                  class = "info-plate-img",
                  width = 819,
                  height = 731,
                  loading = "lazy",
                  fetchpriority = "low",
                  decoding = "async"
                ),
                span(class = "info-plate-slit-tag", "III · WASH")
              )
            ),
            tags$figcaption(
              class = "info-plate-caption",
              span("Print Study · Catharus guttatus"),
              span("Hover to register")
            )
          )
        ),

        # Section 01: Thanks and explanation of eBird citizen science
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
              "The Cornell Lab of Ornithology runs ",
              tags$strong("eBird", .noWS = "after"),
              ", a global citizen science project that supplies every sighting in eBird Atlas. Each day, citizen scientists around the world submit checklists recording the species they identify, the location, the date, the count, and their survey effort. Volunteer regional reviewers verify unusual sightings."
            ),
            tags$p(
              class = "info-copy",
              "Together, those checklists create one of the largest biodiversity datasets in the world. Scientists use this dataset to study migration, guide conservation work, and protect habitats. Public apps like eBird Atlas also use this dataset to show recent sightings. Thank you to the citizen scientists, regional reviewers, and Cornell Lab of Ornithology staff who submit checklists, review sightings, and keep the eBird dataset public."
            ),
            tags$p(
              class = "info-copy info-copy-muted",
              "eBird Atlas reads the species list, recent sightings from the last 1 to 30 days (the latest sighting at each location), and checklist details from the eBird API v2. To show species photos, eBird Atlas searches by scientific name through the public iNaturalist API v1 and uses Wikipedia and Wikimedia Commons when iNaturalist has no photo."
            ),
            div(class = "info-link-row", ebird_link_tags)
          )
        ),

        # Section 02: How and why Gemini Decision 2 aligns species photos
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_photo_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "02"),
            tags$h2(id = "info_photo_heading", class = "info-section-title", "Photo Framing")
          ),
          div(
            class = "info-section-content",
            tags$p(
              class = "info-copy",
              "Each bird photo sits in a narrow frame on the left side of the map. A center crop can miss the bird when the bird sits near one edge of the photo. To align the bird's eye with the visible center of the frame, eBird Atlas sends the photo URL to ",
              tags$strong("Gemini Decision 2", .noWS = "after"),
              "."
            ),
            tags$p(
              class = "info-copy",
              "The app asks the decision model three questions in one request: whether the bird's eye is visible, which of ten horizontal bands contains the eye, and which of ten vertical bands contains the eye. The model returns a probability for each band with zero generated text. A weighted average of those band scores gives the eye position. Skipping text generation makes this step fast, and checking each photo on demand removes the need for a preset list of birds."
            ),
            tags$figure(
              class = "info-bench-figure",
              tags$img(
                src = "eye_alignment_speed.png",
                alt = "Benchmark chart comparing bird eye alignment latency across six birds: Gemini Decision 2 has a median latency of 0.38 seconds versus 2.33 seconds for the generative Gemini Helium model.",
                class = "info-bench-img",
                width = 3150,
                height = 1800,
                loading = "lazy",
                decoding = "async"
              )
            )
          )
        ),

        # Section 03: Gemini 4 Neon in Antigravity and Posit Connect Cloud hosting
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_build_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "03"),
            tags$h2(id = "info_build_heading", class = "info-section-title", "Build & Hosting")
          ),
          div(
            class = "info-section-content",
            tags$p(
              class = "info-copy",
              "We built eBird Atlas with ",
              tags$strong("Gemini 4 Neon"),
              " in ",
              tags$strong("Antigravity", .noWS = "after"),
              ". That work covers the eBird API connection, the interactive map, the photo panel, the page styling, and the automated tests."
            ),
            tags$p(
              class = "info-copy",
              tags$a(
                href = "https://connect.posit.cloud",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "info-ext-link",
                "Posit Connect Cloud ↗"
              ),
              " hosts eBird Atlas directly from this code repository and uses ",
              tags$code("renv.lock"),
              " to install the exact same R package versions on every deployment."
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

        # Section 04: R packages cited
        tags$section(
          class = "info-section",
          `aria-labelledby` = "info_packages_heading",
          div(
            class = "info-section-label",
            span(class = "info-section-num", "04"),
            tags$h2(id = "info_packages_heading", class = "info-section-title", "R Packages Cited"),
            tags$p(
              class = "info-section-note",
              "eBird Atlas imports these nine R packages directly. Each entry lists the installed version and formal citation."
            )
          ),
          div(
            class = "info-section-content",
            tags$ol(class = "citation-list", pkg_items),
            tags$p(
              class = "info-copy info-copy-muted info-r-credit",
              "eBird Atlas runs on ",
              tags$a(
                href = "https://www.r-project.org/",
                target = "_blank",
                rel = "noopener noreferrer",
                class = "index-ext",
                "R: A Language and Environment for Statistical Computing"
              ),
              " (R Core Team). MapLibre GL JS draws the maps using CARTO Positron map styles and OpenStreetMap data."
            )
          )
        ),
        div(
          class = "info-footer-peek",
          `aria-hidden` = "true",
          tags$img(
            src = "atlas-bird.png",
            srcset = "atlas-bird-sm.webp 108w, atlas-bird.webp 819w",
            sizes = "196px",
            alt = "",
            class = "info-footer-peek-img",
            width = 819,
            height = 731,
            loading = "lazy",
            fetchpriority = "low",
            decoding = "async"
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
