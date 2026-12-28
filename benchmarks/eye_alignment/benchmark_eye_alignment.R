#!/usr/bin/env Rscript
# Benchmark comparing eye-alignment latency and predicted eye coordinates:
#   1. Original method: inline image download + base64 upload to Gemini Interactions API
#      (gemini-helium, thinking_level = "low", structured JSON output)
#   2. Decision model method: direct HTTPS URI to Gemini Decisions API
#      (gemini-decision-2, resolution = "medium", 0 output tokens, 10-band X/Y score rubrics)
#
# Usage:
#   GEMINI_API_KEY=... Rscript benchmarks/eye_alignment/benchmark_eye_alignment.R
#   Optional env vars: BENCH_TRIALS (default 5)

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(base64enc)
  library(dplyr)
  library(tibble)
})

`%||%` <- function(x, y) if (is.null(x)) y else x

api_key <- ""
for (v in c("GEMINI_RAW_KEY", "GEMINI_BENCH_KEY", "GEMINI_API_KEY")) {
  cand <- trimws(Sys.getenv(v))
  if (nzchar(cand)) {
    api_key <- cand
    break
  }
}
if (!nzchar(api_key)) {
  stop("No Gemini API key found (set GEMINI_API_KEY, GEMINI_BENCH_KEY, or GEMINI_RAW_KEY).")
}

n_trials <- suppressWarnings(as.integer(Sys.getenv("BENCH_TRIALS", unset = "5")))
if (is.na(n_trials) || n_trials < 1L) n_trials <- 5L

out_dir <- "benchmarks/eye_alignment"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

birds <- tibble(
  common_name = c(
    "Cooper's Hawk",
    "Hermit Thrush",
    "Brown-headed Nuthatch",
    "Red-breasted Nuthatch",
    "Painted Bunting",
    "Northern Cardinal"
  ),
  sci_name = c(
    "Astur cooperii",
    "Catharus guttatus",
    "Sitta pusilla",
    "Sitta canadensis",
    "Passerina ciris",
    "Cardinalis cardinalis"
  ),
  fallback_sci = c(
    "Accipiter cooperii",
    NA_character_,
    NA_character_,
    NA_character_,
    NA_character_,
    NA_character_
  )
)

fetch_inat_medium_url <- function(sci_name, fallback_sci = NA_character_) {
  queries <- unique(na.omit(c(sci_name, fallback_sci)))
  for (q in queries) {
    hit <- tryCatch({
      resp <- request("https://api.inaturalist.org/v1/taxa") |>
        req_url_query(q = q, rank = "species", per_page = 5) |>
        req_headers("User-Agent" = "ebird-atlas-benchmark/1.0") |>
        req_timeout(15) |>
        req_perform() |>
        resp_body_json(simplifyVector = FALSE)

      results <- resp$results %||% list()
      exact <- Filter(function(x) identical(tolower(x$name %||% ""), tolower(q)), results)
      item <- if (length(exact) > 0) exact[[1]] else if (length(results) > 0) results[[1]] else NULL
      if (!is.null(item) && !is.null(item$default_photo)) {
        raw_url <- as.character(item$default_photo$medium_url %||% item$default_photo$url %||% "")
        if (nzchar(raw_url)) return(raw_url)
      }
      NULL
    }, error = function(e) NULL)
    if (!is.null(hit)) return(hit)
  }
  stop("Could not resolve iNaturalist photo URL for ", sci_name)
}

infer_image_mime <- function(url) {
  clean <- sub("[?#].*$", "", tolower(trimws(url)))
  if (grepl("\\.(jpe?g)$", clean)) return("image/jpeg")
  if (grepl("\\.png$", clean))     return("image/png")
  if (grepl("\\.webp$", clean))    return("image/webp")
  if (grepl("\\.gif$", clean))     return("image/gif")
  "image/jpeg"
}

extract_interaction_text <- function(resp_body) {
  steps <- resp_body$steps %||% list()
  if (length(steps) == 0) return(NULL)
  for (i in rev(seq_along(steps))) {
    step <- steps[[i]]
    if (identical(step$type, "model_output")) {
      content <- step$content %||% list()
      texts <- vapply(content, function(item) {
        if (identical(item$type, "text") && !is.null(item$text)) as.character(item$text) else ""
      }, character(1))
      joined <- trimws(paste(texts[nzchar(texts)], collapse = ""))
      if (nzchar(joined)) return(joined)
    }
  }
  NULL
}

# Method 1: Original implementation (download JPEG -> base64 -> gemini-helium /v1/interactions)
run_original_method <- function(image_url, common_name, api_key) {
  t0 <- proc.time()[["elapsed"]]

  res <- tryCatch({
    t_dl0 <- proc.time()[["elapsed"]]
    img_resp <- request(image_url) |>
      req_headers("User-Agent" = "ebird-atlas-shiny/1.0") |>
      req_timeout(12) |>
      req_perform()
    raw_bytes <- resp_body_raw(img_resp)
    mime_type <- tolower(resp_content_type(img_resp))
    if (!mime_type %in% c("image/jpeg", "image/png", "image/webp", "image/gif")) {
      mime_type <- infer_image_mime(image_url)
    }
    img_b64 <- gsub("[\r\n]", "", base64encode(raw_bytes))
    t_dl1 <- proc.time()[["elapsed"]]

    subject <- paste0("the ", common_name)
    prompt <- paste0(
      "Locate the visible eye of ", subject, " in this photograph ",
      "(if the eye is hidden or turned away, use the center of the bird's head). ",
      "Return eye_x and eye_y as integers normalized to 0-1000 where ",
      "eye_x = 0 is the left edge, eye_x = 1000 is the right edge, ",
      "eye_y = 0 is the top edge, and eye_y = 1000 is the bottom edge."
    )

    body <- list(
      model = "gemini-helium",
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
            eye_x = list(type = "integer", description = "Horizontal coordinate 0-1000 (left to right)."),
            eye_y = list(type = "integer", description = "Vertical coordinate 0-1000 (top to bottom)."),
            found = list(type = "boolean", description = "True if the bird's eye or head was located.")
          ),
          required = c("eye_x", "eye_y", "found")
        )
      )
    )

    t_api0 <- proc.time()[["elapsed"]]
    resp_json <- request("https://generativelanguage.googleapis.com/v1/interactions") |>
      req_headers("x-goog-api-key" = api_key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(20) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)
    t_api1 <- proc.time()[["elapsed"]]

    txt <- extract_interaction_text(resp_json)
    parsed <- if (!is.null(txt)) fromJSON(txt, simplifyVector = TRUE) else list(found = FALSE)
    focus_x <- if (isTRUE(parsed$found)) max(0.05, min(0.95, round(as.numeric(parsed$eye_x) / 1000, 4))) else NA_real_
    focus_y <- if (isTRUE(parsed$found)) max(0.05, min(0.95, round(as.numeric(parsed$eye_y) / 1000, 4))) else NA_real_
    usage <- resp_json$usage %||% list()

    list(
      status         = if (!is.na(focus_x)) "ok" else "not_found",
      total_ms       = (t_api1 - t0) * 1000,
      download_ms    = (t_dl1 - t_dl0) * 1000,
      api_ms         = (t_api1 - t_api0) * 1000,
      focus_x        = focus_x,
      focus_y        = focus_y,
      input_tokens   = as.integer(usage$total_input_tokens %||% NA_integer_),
      output_tokens  = as.integer(usage$total_output_tokens %||% NA_integer_),
      thought_tokens = as.integer(usage$total_thought_tokens %||% NA_integer_),
      error_msg      = NA_character_
    )
  }, error = function(e) {
    t1 <- proc.time()[["elapsed"]]
    list(
      status         = "error",
      total_ms       = (t1 - t0) * 1000,
      download_ms    = NA_real_,
      api_ms         = NA_real_,
      focus_x        = NA_real_,
      focus_y        = NA_real_,
      input_tokens   = NA_integer_,
      output_tokens  = NA_integer_,
      thought_tokens = NA_integer_,
      error_msg      = conditionMessage(e)
    )
  })

  res
}

# Method 2: Decision model implementation (direct HTTPS URI -> gemini-decision-2 /v1beta/decisions)
run_decision_method <- function(image_url, common_name, api_key) {
  t0 <- proc.time()[["elapsed"]]
  n_bins <- 10L
  subject <- paste0("the ", common_name)

  x_criteria <- c(
    "0-10% from left edge (far left)",
    "10-20% from left edge",
    "20-30% from left edge",
    "30-40% from left edge (left of center)",
    "40-50% from left edge (just left of center)",
    "50-60% from left edge (just right of center)",
    "60-70% from left edge (right of center)",
    "70-80% from left edge",
    "80-90% from left edge",
    "90-100% from left edge (far right)"
  )
  y_criteria <- c(
    "0-10% from top edge (very top)",
    "10-20% from top edge (upper)",
    "20-30% from top edge (upper third)",
    "30-40% from top edge (above center)",
    "40-50% from top edge (just above center)",
    "50-60% from top edge (just below center)",
    "60-70% from top edge (below center)",
    "70-80% from top edge (lower third)",
    "80-90% from top edge (lower)",
    "90-100% from top edge (very bottom)"
  )

  questions <- list(
    eye_visible = list(
      type = "noul",
      instructions = paste0("Is ", subject, "'s eye or head visible in this photograph?"),
      criteria = list(
        true_description  = "The bird's eye or head can be located in the image.",
        false_description = "No bird is present, or the bird's head is completely out of frame or obscured."
      )
    ),
    eye_x = list(
      type = "score",
      instructions = paste0(
        "Measure the horizontal position of ", subject, "'s visible eye from the LEFT edge (0%) ",
        "to the RIGHT edge (100%) of the photograph. If the eye is turned away, use the center of the bird's head."
      ),
      criteria = x_criteria
    ),
    eye_y = list(
      type = "score",
      instructions = paste0(
        "Measure the vertical position of ", subject, "'s visible eye from the TOP edge (0%) ",
        "to the BOTTOM edge (100%) of the photograph. If the eye is turned away, use the center of the bird's head."
      ),
      criteria = y_criteria
    )
  )

  res <- tryCatch({
    body <- list(
      model = "gemini-decision-2",
      input = list(list(
        type       = "image",
        uri        = image_url,
        mime_type  = infer_image_mime(image_url),
        resolution = "medium"
      )),
      questions = questions
    )

    t_api0 <- proc.time()[["elapsed"]]
    resp_json <- request("https://generativelanguage.googleapis.com/v1beta/decisions") |>
      req_headers("x-goog-api-key" = api_key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(15) |>
      req_perform() |>
      resp_body_json(simplifyVector = FALSE)
    t_api1 <- proc.time()[["elapsed"]]

    answers <- resp_json$answers %||% list()
    vis <- suppressWarnings(as.numeric(answers$eye_visible$noul %||% NA_real_))
    sx  <- suppressWarnings(as.numeric(answers$eye_x$score %||% NA_real_))
    sy  <- suppressWarnings(as.numeric(answers$eye_y$score %||% NA_real_))
    ok  <- is.na(vis) || vis >= 0.5
    focus_x <- if (ok && !is.na(sx)) max(0.05, min(0.95, round((sx + 0.5) / n_bins, 4))) else NA_real_
    focus_y <- if (ok && !is.na(sy)) max(0.05, min(0.95, round((sy + 0.5) / n_bins, 4))) else NA_real_
    usage <- resp_json$usage %||% list()

    list(
      status         = if (!is.na(focus_x)) "ok" else "not_found",
      total_ms       = (t_api1 - t0) * 1000,
      download_ms    = 0,
      api_ms         = (t_api1 - t_api0) * 1000,
      focus_x        = focus_x,
      focus_y        = focus_y,
      input_tokens   = as.integer(usage$total_input_tokens %||% NA_integer_),
      output_tokens  = as.integer(usage$total_output_tokens %||% 0L),
      thought_tokens = as.integer(usage$total_thought_tokens %||% 0L),
      error_msg      = NA_character_
    )
  }, error = function(e) {
    t1 <- proc.time()[["elapsed"]]
    list(
      status         = "error",
      total_ms       = (t1 - t0) * 1000,
      download_ms    = 0,
      api_ms         = NA_real_,
      focus_x        = NA_real_,
      focus_y        = NA_real_,
      input_tokens   = NA_integer_,
      output_tokens  = NA_integer_,
      thought_tokens = NA_integer_,
      error_msg      = conditionMessage(e)
    )
  })

  res
}

cat("Resolving iNaturalist photo URLs for", nrow(birds), "birds...\n")
birds$image_url <- mapply(fetch_inat_medium_url, birds$sci_name, birds$fallback_sci, USE.NAMES = FALSE)
for (i in seq_len(nrow(birds))) {
  cat(sprintf("  %-24s %s\n", birds$common_name[i], birds$image_url[i]))
}

cat(sprintf("\nRunning %d trials per bird x 2 methods (%d total live API calls)...\n", n_trials, nrow(birds) * n_trials * 2L))

rows <- list()
idx <- 1L
for (trial in seq_len(n_trials)) {
  # Alternate which method runs first on odd vs even trials to eliminate order bias
  method_order <- if (trial %% 2L == 1L) c("original", "decision") else c("decision", "original")
  for (b in seq_len(nrow(birds))) {
    cname <- birds$common_name[b]
    sname <- birds$sci_name[b]
    url   <- birds$image_url[b]
    for (m in method_order) {
      r <- if (m == "original") {
        run_original_method(url, cname, api_key)
      } else {
        run_decision_method(url, cname, api_key)
      }
      cat(sprintf(
        "  [trial %d/%d] %-22s %-8s %7.0f ms  (x=%.3f, y=%.3f, status=%s)\n",
        trial, n_trials, cname, m, r$total_ms,
        ifelse(is.na(r$focus_x), -1, r$focus_x),
        ifelse(is.na(r$focus_y), -1, r$focus_y),
        r$status
      ))
      rows[[idx]] <- tibble(
        run_utc        = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        trial          = trial,
        common_name    = cname,
        sci_name       = sname,
        image_url      = url,
        method         = m,
        method_label   = if (m == "original") "Original (gemini-helium)" else "Decision (gemini-decision-2)",
        status         = r$status,
        total_ms       = round(r$total_ms, 1),
        download_ms    = round(r$download_ms, 1),
        api_ms         = round(r$api_ms, 1),
        focus_x        = r$focus_x,
        focus_y        = r$focus_y,
        input_tokens   = r$input_tokens,
        output_tokens  = r$output_tokens,
        thought_tokens = r$thought_tokens,
        error_msg      = r$error_msg
      )
      idx <- idx + 1L
    }
  }
}

results <- bind_rows(rows)
csv_path <- file.path(out_dir, "results.csv")
write.csv(results, csv_path, row.names = FALSE)
cat("\nSaved raw measurements to", csv_path, "\n\n")

summary_tbl <- results |>
  filter(status == "ok") |>
  group_by(method_label) |>
  summarise(
    n            = n(),
    median_ms    = round(median(total_ms), 0),
    mean_ms      = round(mean(total_ms), 0),
    p95_ms       = round(unname(quantile(total_ms, 0.95)), 0),
    min_ms       = round(min(total_ms), 0),
    max_ms       = round(max(total_ms), 0),
    median_api   = round(median(api_ms, na.rm = TRUE), 0),
    median_dl    = round(median(download_ms, na.rm = TRUE), 0),
    median_in_tk = round(median(input_tokens, na.rm = TRUE), 0),
    median_out_tk = round(median(output_tokens, na.rm = TRUE), 0),
    .groups = "drop"
  )

print(summary_tbl, width = 140)
