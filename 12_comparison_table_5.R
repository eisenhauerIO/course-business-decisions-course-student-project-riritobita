# Table 5: Same order as the paper
published_grid <- matrix(scan(text = "
-0.34 -0.19  0.12  0.09  0.28   -2.30 -1.70  1.22  1.19  3.80
-0.45 -0.15  0.01 -0.05 -0.09   -4.32 -1.77  0.19 -0.75 -1.51
 0.05 -0.12 -0.03 -0.06  0.04    0.54 -1.30 -0.34 -0.72  0.51
 0.16 -0.06  0.07 -0.04 -0.01    1.45 -0.70  0.84 -0.39 -0.08
 0.15  0.02 -0.05 -0.03 -0.36    2.35  0.27 -0.74 -0.46 -3.89
-0.47 -0.13 -0.03 -0.02  0.10   -4.62 -1.63 -0.42 -0.38  1.73
-0.15 -0.08 -0.04  0.05  0.05   -1.80 -1.27 -0.76  0.77  0.85
-0.05  0.05 -0.05 -0.10 -0.04   -0.60  0.69 -0.65 -1.37 -0.58
 0.09 -0.01 -0.06 -0.06 -0.10    0.97 -0.19 -0.87 -0.69 -1.27
 0.11  0.11  0.04  0.04 -0.24    1.54  1.52  0.58  0.50 -2.47

-0.07 -0.04  0.24  0.17  0.33   -0.47 -0.37  2.60  2.23  4.41
-0.27 -0.03 -0.01 -0.07 -0.15   -2.68 -0.35 -0.12 -1.04 -2.55
 0.15 -0.08 -0.08 -0.15 -0.01    1.47 -0.82 -0.93 -1.83 -0.13
 0.30  0.00  0.01 -0.15 -0.05    2.68  0.05  0.08 -1.61 -0.67
 0.05 -0.04 -0.03  0.03 -0.19    0.79 -0.63 -0.40  0.33 -2.09
-0.20  0.03  0.12 -0.04  0.07   -1.93  0.38  1.66 -0.69  1.22
 0.02  0.03 -0.06 -0.01  0.04    0.29  0.42 -1.01 -0.19  0.74
 0.17  0.05 -0.15 -0.20 -0.10    1.93  0.61 -1.79 -2.52 -1.27
 0.27 -0.03 -0.15 -0.12 -0.10    3.00 -0.32 -1.94 -1.33 -1.11
 0.11 -0.08  0.04  0.08  0.03    1.40 -1.16  0.59  0.88  0.33
", quiet = TRUE), ncol = 10L, byrow = TRUE)

stopifnot(nrow(published_grid) == 20L)

# Low to high B/M within each size group
portfolios <- as.vector(t(outer(paste0("ME", 1:5), paste0("BM", 1:5), paste)))
portfolios[c(1L, 5L, 21L, 25L)] <-
  c("SMALL LoBM", "SMALL HiBM", "BIG LoBM", "BIG HiBM")

published <- data.frame(
  Region = rep(rep(c("North America", "Europe"), each = 25L), times = 2L),
  Model = rep(c("3 factors", "5 factors"), each = 50L),
  Portfolio = rep(portfolios, times = 4L),
  `Published alpha (%/month)` = as.vector(t(published_grid[, 1:5])),
  `Published t-stat` = as.vector(t(published_grid[, 6:10])),
  check.names = FALSE
)

replicated <- read.csv("tables_5_to_10_portfolio_alphas.csv", check.names = FALSE)
replicated <- subset(replicated, Table == 5L)

# Ignore spaces when matching portfolio names
portfolio_key <- function(x) gsub("[[:space:]]+", "", x)
published$Portfolio_key <- portfolio_key(published$Portfolio)
replicated$Portfolio_key <- portfolio_key(replicated$Portfolio)
published$Portfolio <- NULL

keys <- c("Region", "Model", "Portfolio_key")
stopifnot(
  nrow(replicated) == 100L,
  all(replicated$Months == 306L),
  !anyDuplicated(replicated[keys]),
  !anyDuplicated(published[keys])
)

comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 100L)

comparison$Portfolio_key <- NULL
comparison[["Alpha gap (bp/month)"]] <- 100 * (
  comparison[["Alpha (%/month)"]] - comparison[["Published alpha (%/month)"]]
)
comparison[["t-stat gap"]] <- comparison[["t-stat"]] - comparison[["Published t-stat"]]

# Where are the biggest alpha gaps?
gap <- abs(comparison[["Alpha gap (bp/month)"]])
summary_by_model <- aggregate(
  gap,
  by = comparison[c("Region", "Model")],
  FUN = median
)
names(summary_by_model)[3L] <- "Median absolute alpha gap (bp/month)"

write.csv(comparison, "table_5_published_vs_replication.csv", row.names = FALSE)

print(summary_by_model, row.names = FALSE, digits = 4)
print(
  head(comparison[order(gap, decreasing = TRUE),
                  c("Region", "Model", "Portfolio", "Alpha gap (bp/month)", "t-stat gap")], 5L),
  row.names = FALSE, digits = 4
)