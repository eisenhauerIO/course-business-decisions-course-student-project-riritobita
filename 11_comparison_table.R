# Table 4 values in the same order as the paper
# Two regions per row, six stats each: GRS F, p-value, mean |alpha|, the two ratios, adjusted R2.
published_values <- matrix(scan(text = "
2.85 0.00 0.12 0.86 0.27 0.93   2.53 0.00 0.09 0.59 0.34 0.94
2.48 0.00 0.12 0.74 0.31 0.93   2.05 0.00 0.09 0.41 0.55 0.94
2.34 0.00 0.11 0.64 0.37 0.93   2.08 0.00 0.09 0.45 0.49 0.95
1.40 0.10 0.11 0.48 0.69 0.93   2.96 0.00 0.22 0.74 0.27 0.88
1.35 0.13 0.10 0.41 0.81 0.93   2.48 0.00 0.20 0.63 0.33 0.88
1.37 0.11 0.11 0.43 0.78 0.93   2.27 0.00 0.18 0.52 0.40 0.88

2.53 0.00 0.17 0.60 0.20 0.91   5.19 0.00 0.20 1.15 0.09 0.94
1.94 0.01 0.09 0.17 0.54 0.93   2.74 0.00 0.10 0.33 0.32 0.95
2.06 0.00 0.09 0.18 0.52 0.93   2.80 0.00 0.11 0.34 0.31 0.95
1.23 0.21 0.13 0.89 0.49 0.93   4.47 0.00 0.32 1.99 0.13 0.88
1.11 0.33 0.10 0.52 0.76 0.94   3.17 0.00 0.22 0.98 0.25 0.89
1.20 0.24 0.10 0.55 0.70 0.94   2.94 0.00 0.20 0.83 0.30 0.90

2.69 0.00 0.16 0.66 0.19 0.92   1.91 0.01 0.09 0.65 0.35 0.94
2.61 0.00 0.14 0.62 0.20 0.92   1.03 0.42 0.07 0.27 0.99 0.94
2.10 0.00 0.10 0.35 0.32 0.94   1.02 0.45 0.06 0.22 1.04 0.95
0.76 0.79 0.10 0.67 0.86 0.93   3.71 0.00 0.25 1.17 0.20 0.87
0.82 0.72 0.08 0.55 0.98 0.93   3.75 0.00 0.25 1.21 0.21 0.87
0.82 0.72 0.08 0.56 0.87 0.94   3.56 0.00 0.23 0.97 0.24 0.89

1.53 0.04 0.16 0.77 0.46 0.85   3.72 0.00 0.27 0.82 0.12 0.87
1.08 0.36 0.09 0.25 1.30 0.87   1.89 0.00 0.15 0.23 0.49 0.88
1.09 0.34 0.10 0.29 1.12 0.87   1.85 0.01 0.15 0.21 0.53 0.88
1.23 0.19 0.15 0.46 0.59 0.88   2.60 0.00 0.42 0.73 0.23 0.77
1.08 0.36 0.11 0.31 0.80 0.89   1.75 0.01 0.26 0.31 0.55 0.78
1.10 0.34 0.11 0.32 0.78 0.89   1.95 0.00 0.27 0.32 0.54 0.79

2.58 0.00 0.16 0.79 0.30 0.87   2.62 0.00 0.12 0.70 0.42 0.90
2.17 0.00 0.16 0.74 0.33 0.87   1.66 0.02 0.09 0.39 0.88 0.90
1.79 0.01 0.11 0.36 0.62 0.89   1.66 0.02 0.09 0.30 1.02 0.91
0.68 0.90 0.09 0.28 1.16 0.89   2.78 0.00 0.28 0.97 0.29 0.82
0.77 0.81 0.07 0.18 1.73 0.90   2.22 0.00 0.24 0.79 0.38 0.82
0.76 0.82 0.07 0.20 1.42 0.91   2.03 0.00 0.23 0.69 0.40 0.83

2.81 0.00 0.21 1.09 0.21 0.86   4.33 0.00 0.25 1.18 0.10 0.89
2.31 0.00 0.16 0.63 0.33 0.87   2.49 0.00 0.13 0.35 0.36 0.90
1.90 0.00 0.13 0.40 0.50 0.88   2.45 0.00 0.13 0.32 0.36 0.91
1.02 0.45 0.11 1.09 0.92 0.88   4.09 0.00 0.36 1.26 0.21 0.79
0.94 0.56 0.09 0.79 1.15 0.89   3.06 0.00 0.24 0.60 0.45 0.81
0.94 0.57 0.09 0.86 0.97 0.90   2.85 0.00 0.21 0.56 0.45 0.82
", quiet = TRUE), ncol = 12L, byrow = TRUE)

stopifnot(nrow(published_values) == 36L)

metrics <- c(
  "GRS F",
  "GRS p-value",
  "Mean absolute alpha (bp/month)",
  "Mean alpha squared / mean return gap squared",
  "Mean alpha variance / mean alpha squared",
  "Mean adjusted R2"
)

# Label the published rows and convert alphas to bp
published_block <- function(values, regions) {
  colnames(values) <- metrics
  values[, 3L] <- 100 * values[, 3L]

  data.frame(
    Region = rep(rep(regions, each = 3L), times = 6L),
    Panel = rep(LETTERS[1:6], each = 6L),
    Model = rep(c("3 factors", "4 factors", "5 factors"), times = 12L),
    values,
    check.names = FALSE
  )
}

published <- rbind(
  published_block(published_values[, 1:6], c("North America", "Japan")),
  published_block(published_values[, 7:12], c("Europe", "Asia Pacific ex Japan"))
)

replicated <- read.csv("table_4_regional_pricing_tests.csv", check.names = FALSE)
keys <- c("Region", "Panel", "Model")

stopifnot(
  nrow(replicated) == 72L,
  !anyDuplicated(replicated[keys]),
  !anyDuplicated(published[keys]),
  all(metrics %in% names(replicated))
)

# Line up my estimates with the published rows
names(published)[match(metrics, names(published))] <- paste("Published", metrics)
comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 72L)

for (metric in metrics) {
  comparison[[paste("Gap in", metric)]] <-
    comparison[[metric]] - comparison[[paste("Published", metric)]]
}

# Does the GRS decision change at 5%?
comparison[["Published rejects at 5%"]] <-
  comparison[["Published GRS p-value"]] < 0.05
comparison[["Replication rejects at 5%"]] <-
  comparison[["GRS p-value"]] < 0.05
comparison[["Same GRS decision"]] <-
  comparison[["Published rejects at 5%"]] ==
  comparison[["Replication rejects at 5%"]]
comparison[["Shorter sample"]] <- comparison$Months < 306L

write.csv(comparison, "table_4_published_vs_replication.csv", row.names = FALSE)

summary_by_sample <- aggregate(
  comparison[["Same GRS decision"]],
  by = list(`Shorter sample` = comparison[["Shorter sample"]]),
  FUN = function(x) sprintf("%d/%d", sum(x), length(x))
)
names(summary_by_sample)[2L] <- "Matching GRS decisions"
print(summary_by_sample, row.names = FALSE)

print(
  comparison[!comparison[["Same GRS decision"]],
             c(keys, "Months", "Published GRS p-value", "GRS p-value")],
  row.names = FALSE
)