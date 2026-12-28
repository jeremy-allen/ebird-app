#!/usr/bin/env Rscript
# Generates ggplot2 visualization of eye-alignment latency comparing
# Original (gemini-helium inline) vs Decision (gemini-decision-2 URI).

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(scales)
})

out_dir  <- "benchmarks/eye_alignment"
csv_path <- file.path(out_dir, "results.csv")
if (!file.exists(csv_path)) {
  stop("Missing ", csv_path, ". Run benchmark_eye_alignment.R first.")
}

df <- read.csv(csv_path, stringsAsFactors = FALSE) |>
  filter(status == "ok") |>
  mutate(
    total_sec = total_ms / 1000,
    method_label = ifelse(
      method == "decision",
      "Decision (gemini-decision-2)",
      "Generative (gemini-helium)"
    ),
    method_label = factor(
      method_label,
      levels = c("Decision (gemini-decision-2)", "Generative (gemini-helium)")
    )
  )

if (nrow(df) == 0) {
  stop("No successful trials in ", csv_path)
}

# Order birds by median generative latency (slowest at top)
bird_order <- df |>
  filter(method == "original") |>
  group_by(common_name) |>
  summarise(med = median(total_sec), .groups = "drop") |>
  arrange(med) |>
  pull(common_name)

df$common_name <- factor(df$common_name, levels = bird_order)

per_bird <- df |>
  group_by(common_name, method, method_label) |>
  summarise(
    med_sec = median(total_sec),
    q25_sec = unname(quantile(total_sec, 0.25)),
    q75_sec = unname(quantile(total_sec, 0.75)),
    max_sec = max(total_sec),
    .groups = "drop"
  )

overall <- df |>
  group_by(method, method_label) |>
  summarise(
    n       = n(),
    med_sec = median(total_sec),
    p95_sec = unname(quantile(total_sec, 0.95)),
    .groups = "drop"
  )

med_orig <- overall$med_sec[overall$method == "original"]
med_dec  <- overall$med_sec[overall$method == "decision"]
speedup  <- med_orig / med_dec
n_trials <- max(df$trial)
n_birds  <- length(unique(df$common_name))

# Palette matching eBird Atlas warm museum paper + vermilion + archival slate
col_paper <- "#F4F3EC"
col_ink   <- "#141413"
col_muted <- "#6B6860"
col_rule  <- "#DDDAD0"
col_orig  <- "#C24127"
col_dec   <- "#2F5B78"

dodge_w <- 0.42

p <- ggplot(df, aes(x = total_sec, y = common_name, color = method_label)) +
  # Overall median reference lines
  geom_vline(
    data = overall,
    aes(xintercept = med_sec, color = method_label),
    linetype = "dashed",
    linewidth = 0.55,
    alpha = 0.55,
    show.legend = FALSE
  ) +
  # Interquartile range bar per bird & method
  geom_linerange(
    data = per_bird,
    aes(x = NULL, xmin = q25_sec, xmax = q75_sec, y = common_name, color = method_label),
    position = position_dodge(width = dodge_w),
    linewidth = 2.1,
    alpha = 0.28,
    show.legend = FALSE
  ) +
  # Individual measured trial latencies
  geom_point(
    position = position_jitterdodge(jitter.width = 0, jitter.height = 0.06, dodge.width = dodge_w),
    size = 2.4,
    alpha = 0.65
  ) +
  # Per-bird median marker
  geom_point(
    data = per_bird,
    aes(x = med_sec, y = common_name, fill = method_label),
    position = position_dodge(width = dodge_w),
    shape = 23,
    size = 3.5,
    stroke = 0.8,
    color = col_ink
  ) +
  # Direct median labels anchored to each bird's median diamond
  geom_text(
    data = per_bird |> filter(method == "original"),
    aes(
      x = med_sec,
      y = common_name,
      label = sprintf("%.2fs", med_sec)
    ),
    nudge_y = 0.34,
    size = 2.9,
    fontface = "bold",
    color = col_orig,
    show.legend = FALSE
  ) +
  geom_text(
    data = per_bird |> filter(method == "decision"),
    aes(
      x = max_sec,
      y = common_name,
      label = sprintf("%.2fs", med_sec)
    ),
    nudge_y = -0.21,
    hjust = -0.25,
    size = 2.9,
    fontface = "bold",
    color = col_dec,
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = c(
      "Decision (gemini-decision-2)" = col_dec,
      "Generative (gemini-helium)"   = col_orig
    ),
    name = NULL
  ) +
  scale_fill_manual(
    values = c(
      "Decision (gemini-decision-2)" = col_dec,
      "Generative (gemini-helium)"   = col_orig
    ),
    name = NULL
  ) +
  scale_x_continuous(
    labels = label_number(accuracy = 0.1, suffix = "s"),
    expand = expansion(mult = c(0.02, 0.08)),
    limits = c(0, NA)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.55, 0.72))) +
  labs(
    title = "Bird Eye Alignment Latency: Decision Model vs. Generative Model",
    subtitle = sprintf(
      paste0(
        "%d birds x %d uncached trials each  |  Overall median: %.2fs (Decision) vs. %.2fs (Generative)  |  %.1fx faster\n",
        "We divide each photo into 10 left-to-right strips and 10 top-to-bottom strips. In one request with zero text output,\n",
        "the decision model scores each strip on the chance it contains the bird's eye, enabling us to know where the eye is\n",
        "and center it in the image frame."
      ),
      n_birds, n_trials, med_dec, med_orig, speedup
    ),
    x = "End-to-end latency per call (seconds, lower is faster)",
    y = NULL,
    caption = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background       = element_rect(fill = col_paper, color = NA),
    panel.background      = element_rect(fill = col_paper, color = NA),
    panel.grid.major.y    = element_line(color = col_rule, linewidth = 0.35),
    panel.grid.major.x    = element_line(color = col_rule, linewidth = 0.35),
    panel.grid.minor      = element_blank(),
    plot.margin           = margin(18, 22, 16, 18),
    plot.title.position   = "plot",
    plot.title            = element_text(color = col_ink, face = "bold", size = 15, margin = margin(b = 5)),
    plot.subtitle         = element_text(color = col_muted, size = 9.8, lineheight = 1.32, margin = margin(b = 14)),
    axis.text.y           = element_text(color = col_ink, face = "bold", size = 10.5),
    axis.text.x           = element_text(color = col_muted, size = 9.5),
    axis.title.x          = element_text(color = col_ink, size = 10, margin = margin(t = 10)),
    legend.position       = "top",
    legend.justification  = "left",
    legend.text           = element_text(color = col_ink, size = 10.5),
    legend.key            = element_rect(fill = col_paper, color = NA),
    legend.margin         = margin(b = 6)
  )

png_path <- file.path(out_dir, "eye_alignment_speed.png")
ggsave(png_path, plot = p, width = 10.5, height = 6.0, dpi = 300, bg = col_paper)
cat("Saved ggplot2 chart to", png_path, "\n")
