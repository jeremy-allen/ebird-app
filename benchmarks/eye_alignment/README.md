# Bird Eye Alignment Speed Benchmark

Measures end-to-end latency, token usage, and predicted eye coordinates for the two eye-alignment implementations used in `eBird Atlas`:

1. **Generative (`gemini-helium`)**: R server downloads the iNaturalist medium JPEG, base64-encodes it, and calls `POST /v1/interactions` (`thinking_level = "low"`, structured JSON `{eye_x, eye_y, found}`).
2. **Decision (`gemini-decision-2`)**: Passes the iNaturalist HTTPS `uri` directly to `POST /v1beta/decisions` (`resolution = "medium"`, 0 output tokens) and evaluates `eye_visible` (`noul`) plus 10-band `eye_x` and `eye_y` (`score`) rubrics in a single forward pass.

## Results (6 birds x 5 uncached trials each, alternating method order)

![Bird Eye Alignment Latency: Decision Model vs. Generative Model](eye_alignment_speed.png)

### Latency & Token Summary

| Method | Successful Calls | Median (ms) | Mean (ms) | p95 (ms) | Range (ms) | Median Input Tokens | Median Output / Thought Tokens |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **Decision (`gemini-decision-2`)** | 30 / 30 | **380** | **424** | **600** | 277 – 652 | 1,240 | 0 / 0 |
| **Generative (`gemini-helium`)** | 29 / 30* | **2,331** | **2,906** | **4,485** | 1,761 – 11,436 | 1,475 | 38 / 215 |

- **Speedup:** **6.1x faster** at the median (380 ms vs. 2,331 ms) and **7.5x faster** at p95 (600 ms vs. 4,485 ms).
- \*One Generative trial (Cooper's Hawk, trial 1) failed with a 10 s download timeout from iNaturalist S3 before reaching Gemini. The Decision method skips the server-side download by passing the HTTPS URI directly.

### Predicted Coordinate Agreement (Median per Bird)

| Bird | Original `x` | Decision `x` | `|Δx|` | Original `y` | Decision `y` | `|Δy|` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Brown-headed Nuthatch | 0.522 | 0.509 | 0.013 | 0.224 | 0.443 | 0.218 |
| Cooper's Hawk | 0.677 | 0.668 | 0.009 | 0.155 | 0.252 | 0.097 |
| Hermit Thrush | 0.265 | 0.283 | 0.018 | 0.325 | 0.341 | 0.016 |
| Northern Cardinal | 0.382 | 0.413 | 0.031 | 0.232 | 0.416 | 0.184 |
| Painted Bunting | 0.718 | 0.722 | 0.004 | 0.175 | 0.421 | 0.246 |
| Red-breasted Nuthatch | 0.390 | 0.377 | 0.013 | 0.250 | 0.299 | 0.049 |

- **Horizontal (`focus_x`, primary axis for the left-edge photo aperture):** mean `|Δx| = 0.015` (**1.5%** of image width).
- **Vertical (`focus_y`):** mean `|Δy| = 0.135` (**13.5%** of image height); the Decision model returned identical deterministic coordinates across all 5 trials per bird.

## Reproducing

Standalone benchmark dependencies (`ggplot2`, `scales`, `jsonlite`, `base64enc`) are not required by the Shiny app and are not added to `renv.lock`.

```bash
GEMINI_API_KEY="AIza..." BENCH_TRIALS=5 Rscript benchmarks/eye_alignment/benchmark_eye_alignment.R
Rscript benchmarks/eye_alignment/plot_results.R
```
