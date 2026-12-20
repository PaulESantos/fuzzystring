# Benchmarking fuzzystring against fuzzyjoin

``` r

library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(tidyr)
library(ggplot2)

find_benchmark_csv <- function() {
  candidates <- c(
    file.path("inst", "extdata", "rbase_string_benchmark.csv"),
    file.path("..", "inst", "extdata", "rbase_string_benchmark.csv"),
    system.file("extdata", "rbase_string_benchmark.csv", package = "fuzzystring")
  )

  hit <- candidates[file.exists(candidates)][1]

  if (is.na(hit)) {
    stop(
      "Could not find the precomputed benchmark CSV. Expected it in ",
      paste(candidates, collapse = " or "),
      call. = FALSE
    )
  }

  hit
}

results_raw <- utils::read.csv(find_benchmark_csv(), stringsAsFactors = FALSE)

method_levels <- c(
  "osa", "lv", "dl", "hamming", "lcs",
  "qgram", "cosine", "jaccard", "jw", "soundex"
)

method_labels <- c(
  osa = "OSA",
  lv = "Levenshtein",
  dl = "Damerau-Levenshtein",
  hamming = "Hamming",
  lcs = "LCS",
  qgram = "Q-gram",
  cosine = "Cosine",
  jaccard = "Jaccard",
  jw = "Jaro-Winkler",
  soundex = "Soundex"
)

comparison_levels <- sprintf(
  "%.2f",
  sort(unique(results_raw$n_comps / 1e6))
)

summary_raw <- results_raw %>%
  group_by(expr, method, n_comps) %>%
  summarise(mean_time_ns = mean(time), .groups = "drop") %>%
  mutate(mean_time_ms = mean_time_ns / 1e6)

wide_summary <- summary_raw %>%
  select(expr, method, n_comps, mean_time_ms) %>%
  pivot_wider(names_from = expr, values_from = mean_time_ms) %>%
  mutate(
    runtime_ratio = fuzzyjoin / fuzzystring,
    method_label = factor(
      recode(method, !!!method_labels),
      levels = unname(method_labels[method_levels])
    ),
    comparisons_millions = n_comps / 1e6,
    comparisons_label = factor(
      sprintf("%.2f", comparisons_millions),
      levels = comparison_levels
    )
  ) %>%
  arrange(method_label, n_comps)

absolute_plot_data <- summary_raw %>%
  mutate(
    time_seconds = mean_time_ms / 1000,
    method_label = factor(
      recode(method, !!!method_labels),
      levels = unname(method_labels[method_levels])
    ),
    comparisons_label = factor(
      sprintf("%.2f", n_comps / 1e6),
      levels = comparison_levels
    ),
    implementation = factor(expr, levels = c("fuzzyjoin", "fuzzystring"))
  )

method_ranking <- wide_summary %>%
  group_by(method_label) %>%
  summarise(avg_runtime_ratio = mean(runtime_ratio), .groups = "drop") %>%
  arrange(desc(avg_runtime_ratio))

summary_table <- wide_summary %>%
  transmute(
    Method = as.character(method_label),
    `Candidate comparisons (M)` = sprintf("%.2f", comparisons_millions),
    `Mean time: fuzzyjoin (ms)` = round(fuzzyjoin, 2),
    `Mean time: fuzzystring (ms)` = round(fuzzystring, 2),
    `Runtime ratio (fuzzyjoin / fuzzystring)` = round(runtime_ratio, 2)
  )

ranking_table <- method_ranking %>%
  transmute(
    Method = as.character(method_label),
    `Average runtime ratio` = round(avg_runtime_ratio, 2)
  )

overall_ratio <- mean(wide_summary$runtime_ratio)
median_ratio <- stats::median(wide_summary$runtime_ratio)
n_faster <- sum(wide_summary$runtime_ratio > 1)
top_method <- as.character(method_ranking$method_label[1])
top_ratio <- method_ranking$avg_runtime_ratio[1]
```

## Overview

This vignette documents the benchmark used to compare **fuzzyjoin** with
the
[`fuzzystring_join()`](https://paulesantos.github.io/fuzzystring/reference/fuzzystring_join.md)
implementation in **fuzzystring**. The benchmark code is shown for
reproducibility, but it is **not executed** when this vignette is built.
Instead, the analysis below reads the precomputed CSV snapshot bundled
in `inst/extdata/rbase_string_benchmark.csv`.

The benchmark covers 10 distance methods, 3 sample sizes (`250`, `500`,
and `750`), and 5 repetitions per implementation (300 total runs).
Across 30 method-size combinations, **fuzzystring** is faster in 22 of
30 cases, achieving an overall mean speedup of **18.13x** (median
**21.74x**), led by Soundex at an average of **51.71x** faster than
`fuzzyjoin`.

This snapshot also makes clear where our optimization work is **still
ongoing**: while the compiled C++ edit-distance engine and $`O(N + M)`$
phonetic join deliver order-of-magnitude gains on edit-distance and
Soundex workloads, the q-gram family (`qgram`, `cosine`, and `jaccard`)
remains the next priority for dedicated native optimization.

## Benchmark Script

The script below is the benchmark used to generate the CSV analyzed in
this document. It is displayed as reference only.

``` r

library(microbenchmark)
library(fuzzyjoin)
library(fuzzystring)
library(qdapDictionaries)
library(tibble)

samp_sizes <- c(250, 500, 750)
seed <- 2016

params <- list(
  list(method = "osa", mode = "inner", max_dist = 1, q = 0),
  list(method = "lv", mode = "inner", max_dist = 1, q = 0),
  list(method = "dl", mode = "inner", max_dist = 1, q = 0),
  list(method = "hamming", mode = "inner", max_dist = 1, q = 0),
  list(method = "lcs", mode = "inner", max_dist = 1, q = 0),
  list(method = "qgram", mode = "inner", max_dist = 2, q = 2),
  list(method = "cosine", mode = "inner", max_dist = 0.5, q = 2),
  list(method = "jaccard", mode = "inner", max_dist = 0.5, q = 2),
  list(method = "jw", mode = "inner", max_dist = 0.5, q = 0),
  list(method = "soundex", mode = "inner", max_dist = 0.5, q = 0)
)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) {
  params <- Filter(function(p) p$method %in% args, params)
}

data(misspellings)
words <- as.data.frame(DICTIONARY)

results <- data.frame()

for (p in params) {
  for (nsamp in samp_sizes) {
    cat(sprintf("Running %s with %d samples\n", p$method, nsamp))

    set.seed(seed)
    sub_misspellings <- misspellings[sample(seq_len(nrow(misspellings)), nsamp), ]

    bench <- microbenchmark(
      fuzzyjoin = {
        fuzzy_res <- stringdist_join(
          sub_misspellings, words,
          by = c(misspelling = "word"),
          method = p$method,
          mode = p$mode,
          max_dist = p$max_dist,
          q = p$q
        )
      },
      fuzzystring = {
        fuzzystring_res <- fuzzystring_join(
          sub_misspellings, words,
          by = c(misspelling = "word"),
          method = p$method,
          mode = p$mode,
          max_dist = p$max_dist,
          q = p$q
        )
      },
      times = 5
    )

    # Verify that both implementations return the same result.
    fuzzy_res <- stringdist_join(
      sub_misspellings, words,
      by = c(misspelling = "word"),
      method = p$method,
      mode = p$mode,
      max_dist = p$max_dist,
      q = p$q
    )

    fuzzystring_res <- fuzzystring_join(
      sub_misspellings, words,
      by = c(misspelling = "word"),
      method = p$method,
      mode = p$mode,
      max_dist = p$max_dist,
      q = p$q
    )

    if (!isTRUE(all.equal(fuzzy_res, fuzzystring_res)) && p$method != "soundex") {
      message("Mismatch detected: fuzzyjoin vs fuzzystring for method: ", p$method)
    }

    df <- as.data.frame(bench)
    df$method <- p$method
    df$n_comps <- nrow(sub_misspellings) * nrow(words)
    df$os <- unname(Sys.info()["sysname"])

    results <- rbind(results, df)
  }
}
```

## Results

The benchmark spans 10 string distance methods and 3 sample sizes,
producing 30 aggregated method-size combinations. The table below
reports mean runtime in milliseconds and the relative runtime ratio used
throughout the figures.

| Method | Candidate comparisons (M) | Mean time: fuzzyjoin (ms) | Mean time: fuzzystring (ms) | Runtime ratio (fuzzyjoin / fuzzystring) |
|:---|---:|---:|---:|---:|
| OSA | 5.03 | 1160.99 | 44.05 | 26.35 |
| OSA | 10.07 | 1624.08 | 61.97 | 26.21 |
| OSA | 15.10 | 2137.48 | 92.65 | 23.07 |
| Levenshtein | 5.03 | 1354.18 | 61.82 | 21.90 |
| Levenshtein | 10.07 | 1810.92 | 66.19 | 27.36 |
| Levenshtein | 15.10 | 2327.32 | 91.29 | 25.49 |
| Damerau-Levenshtein | 5.03 | 1518.96 | 74.67 | 20.34 |
| Damerau-Levenshtein | 10.07 | 2022.31 | 69.27 | 29.20 |
| Damerau-Levenshtein | 15.10 | 2314.56 | 93.03 | 24.88 |
| Hamming | 5.03 | 1146.36 | 89.51 | 12.81 |
| Hamming | 10.07 | 1177.64 | 47.96 | 24.56 |
| Hamming | 15.10 | 1326.07 | 44.92 | 29.52 |
| LCS | 5.03 | 988.84 | 45.83 | 21.57 |
| LCS | 10.07 | 1264.31 | 48.52 | 26.06 |
| LCS | 15.10 | 1495.78 | 58.15 | 25.72 |
| Q-gram | 5.03 | 1611.94 | 2390.37 | 0.67 |
| Q-gram | 10.07 | 2584.08 | 3043.02 | 0.85 |
| Q-gram | 15.10 | 3598.01 | 3771.85 | 0.95 |
| Cosine | 5.03 | 1935.60 | 2730.41 | 0.71 |
| Cosine | 10.07 | 3483.45 | 3490.81 | 1.00 |
| Cosine | 15.10 | 5094.67 | 4470.44 | 1.14 |
| Jaccard | 5.03 | 2016.66 | 2945.35 | 0.68 |
| Jaccard | 10.07 | 3402.17 | 3690.33 | 0.92 |
| Jaccard | 15.10 | 5828.57 | 6314.84 | 0.92 |
| Jaro-Winkler | 5.03 | 12107.26 | 3250.52 | 3.72 |
| Jaro-Winkler | 10.07 | 21622.49 | 4171.93 | 5.18 |
| Jaro-Winkler | 15.10 | 36758.39 | 5222.40 | 7.04 |
| Soundex | 5.03 | 1601.20 | 49.55 | 32.31 |
| Soundex | 10.07 | 2594.95 | 51.29 | 50.59 |
| Soundex | 15.10 | 3621.93 | 50.15 | 72.22 |

The ranking below summarizes the average speedup by method. Larger
values mean that **fuzzystring** is faster by a wider margin.

| Method              | Average runtime ratio |
|:--------------------|----------------------:|
| Soundex             |                 51.71 |
| OSA                 |                 25.21 |
| Levenshtein         |                 24.92 |
| Damerau-Levenshtein |                 24.81 |
| LCS                 |                 24.45 |
| Hamming             |                 22.29 |
| Jaro-Winkler        |                  5.32 |
| Cosine              |                  0.95 |
| Jaccard             |                  0.84 |
| Q-gram              |                  0.83 |

### Absolute Runtime

``` r

ggplot(
  absolute_plot_data,
  aes(x = comparisons_label, y = time_seconds, fill = implementation)
) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  facet_wrap(~method_label, scales = "free_y") +
  labs(
    title = "Mean runtime by distance method",
    x = "Candidate comparisons (millions)",
    y = "Mean runtime (seconds)",
    fill = "Implementation"
  ) +
  scale_fill_manual(
    values = c("fuzzyjoin" = "#D95F02", "fuzzystring" = "#1B9E77"),
    labels = c("fuzzyjoin", "fuzzystring")
  ) +
  scale_y_continuous(labels = function(x) sprintf("%.1f", x)) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 30, hjust = 1)
  )
```

![](benchmark_fuzzyjoin_comparison_files/figure-html/absolute-runtime-plot-1.png)

### Relative Runtime

Values above 1 indicate that **fuzzystring** is faster than
**fuzzyjoin** for the same method and workload size. Bars are colored by
whether **fuzzystring** is currently ahead (`>= 1`, green) or still a
target for upcoming optimization (`< 1`, orange).

``` r

ggplot(
  wide_summary,
  aes(
    x = comparisons_label,
    y = runtime_ratio,
    fill = runtime_ratio >= 1
  )
) +
  geom_col(width = 0.55) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  facet_wrap(~method_label, scales = "free_y") +
  scale_fill_manual(
    values = c("TRUE" = "#1B9E77", "FALSE" = "#D95F02"),
    labels = c("TRUE" = "fuzzystring faster (>= 1x)", "FALSE" = "Next optimization target (< 1x)"),
    name = NULL
  ) +
  labs(
    title = "Relative runtime against fuzzystring",
    subtitle = "Values above 1 mean fuzzystring is faster than fuzzyjoin",
    x = "Candidate comparisons (millions)",
    y = "Runtime ratio (fuzzyjoin / fuzzystring)"
  ) +
  scale_y_continuous(labels = function(x) sprintf("%.1f", x)) +
  theme_minimal(base_size = 14) +
  theme(
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 30, hjust = 1)
  )
```

![](benchmark_fuzzyjoin_comparison_files/figure-html/relative-runtime-plot-1.png)

## Interpretation

This updated benchmark snapshot highlights two clear tiers of
performance across the 10 string distance metrics:

- **Order-of-magnitude gains on edit-distance and phonetic joins:**
  Soundex averages **51.7x** faster thanks to an $`O(N + M)`$ keyed
  phonetic join, while OSA, Levenshtein, Damerau-Levenshtein, LCS, and
  Hamming each average **22x–25x** faster via the compiled C++ banded DP
  engine with 64-bit character-bitmask prefiltering and prefix/suffix
  trimming. Jaro-Winkler also improves substantially, reaching **5.3x**
  faster on average (up to 7x at 15.1M candidate comparisons).
- **Clear headroom remaining in q-gram metrics:** `cosine`, `jaccard`,
  and `qgram` currently sit near parity (`0.82x–0.95x`) because they
  still delegate dense pairwise evaluation to
  [`stringdist::stringdistmatrix()`](https://rdrr.io/pkg/stringdist/man/stringdist.html)
  rather than a thresholded native index.

## Ongoing Optimization Roadmap

Our performance work on **fuzzystring** is actively continuing. Having
closed the major bottlenecks in edit-distance matching, phonetic
matching, C++ result assembly, and multi-column join ordering, the next
optimization milestones focus directly on the remaining gaps visible in
this benchmark:

1.  **Q-gram family acceleration (`qgram`, `cosine`, `jaccard`):**
    replace dense pairwise matrix evaluation with a compiled C++ q-gram
    inverted index and length/norm bounds so only candidate pairs that
    can satisfy `max_dist` are scored.
2.  **Native thresholded Jaro-Winkler (`jw`):** implement a compiled C++
    matcher with prefix/length pruning and early exit to push
    Jaro-Winkler closer to the 20x+ tier achieved by edit-distance
    methods.
3.  **Continued memory and ergonomics improvements:** reduce
    intermediate allocations on very wide outer joins and expand
    multi-column threshold flexibility without sacrificing `data.table`
    and `tibble` compatibility.
