# Tables 6 and 7: Same order as the paper
published_text <- list(
  "6" = "
-0.01  0.25 0.27  0.21  0.22  -0.10  3.16  3.41  2.04  2.09
-0.43 -0.07 0.14  0.16  0.22  -4.62 -1.11  1.79  1.77  1.95
-0.24 -0.03 0.03  0.06  0.22  -2.10 -0.35  0.38  0.59  1.97
-0.24 -0.02 0.20  0.04  0.16  -1.78 -0.23  2.44  0.48  1.54
-0.51 -0.18 -0.06 0.13  0.18  -4.11 -2.00 -0.95  2.09  2.37
-0.41  0.09 0.17  0.37  0.25  -5.50  1.51  2.94  6.23  3.19
-0.33 -0.08 0.08  0.17  0.37  -4.85 -1.15  1.30  2.70  5.33
-0.39 -0.03 0.13  0.06  0.26  -4.96 -0.51  1.82  0.78  3.55
-0.46 -0.08 0.12  0.12  0.17  -4.62 -1.05  1.68  1.55  2.13
-0.47 -0.07 0.04 -0.01  0.28  -3.80 -0.95  0.58 -0.14  3.84

 0.24  0.23 0.18  0.13  0.17   2.42  2.83  2.29  1.34  1.77
-0.14 -0.12 0.01  0.01 -0.03  -2.50 -1.82  0.17  0.13 -0.37
 0.10 -0.07 -0.08 -0.13 0.02   1.15 -0.80 -0.95 -1.57  0.21
 0.07  0.00 0.11 -0.12 -0.01   0.61  0.02  1.32 -1.59 -0.08
-0.08  0.03 -0.06 0.15 -0.04  -0.90  0.35 -0.85  2.37 -0.66
-0.15  0.10 0.17  0.28  0.16  -2.12  1.53  2.71  4.42  1.99
-0.08  0.00 -0.03 0.07  0.26  -1.19 -0.06 -0.42  1.00  3.52
-0.18 -0.01 0.02 -0.07  0.11  -2.30 -0.12  0.31 -0.81  1.51
-0.09 -0.09 0.05 -0.01  0.07  -0.94 -1.09  0.63 -0.17  0.79
 0.19  0.19 0.03 -0.24  0.00   2.03  2.61  0.38 -3.56  0.06
",
  "7" = "
 0.31  0.35 0.24  0.17 -0.34   2.58  4.38  3.23  2.30 -3.00
-0.02  0.09 0.07 -0.03 -0.50  -0.32  1.27  0.94 -0.39 -5.52
 0.08  0.13 0.11 -0.06 -0.29   0.94  1.67  1.39 -0.78 -2.45
 0.12  0.23 0.09  0.10 -0.28   1.37  2.90  1.13  1.23 -2.26
 0.09  0.05 0.02 -0.03 -0.09   1.25  0.69  0.35 -0.37 -0.80
-0.03  0.11 0.15  0.08 -0.34  -0.49  1.83  2.44  1.28 -3.79
-0.06  0.18 0.17  0.03 -0.19  -0.92  2.85  2.73  0.42 -2.56
 0.00  0.00 0.13 -0.09 -0.26  -0.04  0.05  1.86 -1.20 -3.03
 0.00  0.01 0.05  0.04 -0.15   0.05  0.09  0.65  0.51 -1.51
 0.02  0.10 -0.06 0.05 -0.01   0.24  1.41 -0.94  0.62 -0.16

 0.39  0.33 0.22  0.26 -0.06   3.55  4.12  2.97  3.46 -0.59
-0.08  0.00 -0.02 -0.03 -0.22 -1.21  0.03 -0.21 -0.39 -3.15
-0.03 -0.02 0.02 -0.06  0.06  -0.29 -0.29  0.25 -0.75  0.64
 0.03  0.07 0.02  0.12  0.00   0.32  0.93  0.28  1.37  0.04
-0.01 -0.10 -0.04 0.09  0.16  -0.14 -1.69 -0.62  1.14  1.75
 0.05  0.07 0.10  0.09 -0.12   0.75  1.06  1.44  1.38 -1.43
-0.06  0.11 0.13  0.01  0.01  -0.91  1.68  1.94  0.20  0.08
-0.11 -0.05 0.07 -0.07 -0.09  -1.34 -0.67  0.91 -0.90 -1.20
-0.05 -0.05 0.03  0.06  0.01  -0.53 -0.68  0.43  0.71  0.16
 0.00 -0.02 -0.08 0.10  0.01   0.01 -0.31 -1.09  1.42  0.15
"
)

characteristic <- c("6" = "OP", "7" = "INV")

# Low to high within each size group
published <- do.call(rbind, lapply(names(published_text), function(table_id) {
  grid <- matrix(scan(text = published_text[[table_id]], quiet = TRUE),
                 ncol = 10L, byrow = TRUE)
  stopifnot(nrow(grid) == 20L)
  sort <- characteristic[[table_id]]

  portfolios <- as.vector(t(outer(
    paste0("ME", 1:5), paste0(sort, 1:5), paste
  )))
  portfolios[c(1L, 5L, 21L, 25L)] <-
    paste0(c("SMALL Lo", "SMALL Hi", "BIG Lo", "BIG Hi"), sort)

  data.frame(
    Table = as.integer(table_id),
    Region = rep(rep(c("North America", "Europe"), each = 25L), times = 2L),
    Model = rep(c("3 factors", "5 factors"), each = 50L),
    Portfolio_key = gsub("[[:space:]]+", "", rep(portfolios, times = 4L)),
    `Published alpha (%/month)` = as.vector(t(grid[, 1:5])),
    `Published t-stat` = as.vector(t(grid[, 6:10])),
    check.names = FALSE
  )
}))

# Match my rows to the paper's rows
replicated <- read.csv("tables_5_to_10_portfolio_alphas.csv", check.names = FALSE)
replicated <- subset(replicated, Table %in% c(6L, 7L))
replicated$Portfolio_key <- gsub("[[:space:]]+", "", replicated$Portfolio)

keys <- c("Table", "Region", "Model", "Portfolio_key")
stopifnot(
  nrow(replicated) == 200L,
  all(replicated$Months == 306L),
  !anyDuplicated(replicated[keys]),
  !anyDuplicated(published[keys])
)

comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 200L)
comparison$Portfolio_key <- NULL

comparison[["Alpha gap (bp/month)"]] <- 100 * (
  comparison[["Alpha (%/month)"]] - comparison[["Published alpha (%/month)"]]
)
comparison[["t-stat gap"]] <- comparison[["t-stat"]] - comparison[["Published t-stat"]]

# Where are the biggest gaps?
gap <- abs(comparison[["Alpha gap (bp/month)"]])
summary_by_model <- aggregate(
  gap, by = comparison[c("Table", "Region", "Model")], FUN = median
)
names(summary_by_model)[4L] <- "Median absolute alpha gap (bp/month)"

write.csv(comparison, "tables_6_7_published_vs_replication.csv", row.names = FALSE)
print(summary_by_model, row.names = FALSE, digits = 4)
print(
  head(comparison[order(gap, decreasing = TRUE),
                  c("Table", "Region", "Model", "Portfolio", "Alpha gap (bp/month)")], 5L),
  row.names = FALSE, digits = 4
)