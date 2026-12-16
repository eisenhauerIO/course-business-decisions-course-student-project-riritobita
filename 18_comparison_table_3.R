# Published Table 3 values
grid <- matrix(scan(text = "
 0.99  0.01  0.52 -0.53 -1.02   4.70  0.14  5.02 -5.20  -8.30  0.30
 0.34  0.01  0.13 -0.49 -0.12   2.23  0.14  1.72 -7.06  -1.27  0.17
-0.28  0.15  0.07  0.30  0.95  -2.44  5.02  1.72  5.54  20.31  0.65
 0.46 -0.16 -0.29  0.31 -0.11   3.97 -5.20 -7.06  5.54  -1.46  0.36
 0.31 -0.18 -0.04  0.61 -0.07   3.41 -8.30 -1.27 20.31  -1.46  0.68

 0.74 -0.42  0.82 -0.54 -1.42   2.82 -3.85  5.95 -2.83  -9.19  0.30
 0.16 -0.11  0.05 -0.14 -0.11   1.20 -3.85  0.66 -1.39  -1.17  0.04
 0.34  0.13  0.03 -0.56  0.72   3.31  5.95  0.66 -8.16  13.07  0.53
 0.52 -0.05 -0.05 -0.32  0.05   7.20 -2.83 -1.39 -8.16   0.91  0.30
 0.09 -0.15 -0.04  0.50  0.06   1.08 -9.19 -1.17 13.07   0.91  0.46

 0.36  0.14 -0.56 -1.06 -0.27   1.12  1.43 -4.13 -5.31  -1.33  0.13
 0.05  0.05  0.08 -0.09  0.20   0.29  1.43  1.01 -0.77   1.66  0.05
 0.30 -0.10  0.04 -0.02  0.63   2.29 -4.13  1.01 -0.23   8.36  0.35
 0.18 -0.08 -0.02 -0.01 -0.59   2.09 -5.31 -0.77 -0.23 -13.46  0.51
 0.05 -0.02  0.05  0.30 -0.63   0.60 -1.33  1.66  8.36 -13.46  0.59

 1.28 -0.21 -0.07 -0.68 -1.02   4.37 -2.23 -0.60 -4.98  -8.76  0.35
 0.14 -0.08 -0.10 -0.33 -0.09   0.77 -2.23 -1.36 -3.95  -1.09  0.05
 0.62 -0.02 -0.06 -0.74  0.32   4.60 -0.60 -1.36 -14.77  5.57  0.45
 0.53 -0.11 -0.15 -0.57  0.20   4.46 -4.98 -3.95 -14.77  3.89  0.53
 0.31 -0.20 -0.05  0.29  0.24   2.36 -8.76 -1.09  5.57   3.89  0.34
", quiet = TRUE), ncol = 11L, byrow = TRUE)
stopifnot(nrow(grid) == 20L)

regions <- c("North America", "Europe", "Japan", "Asia Pacific ex Japan")
factors <- c("Mkt-RF", "SMB", "HML", "RMW", "CMA")

# Regress each factor on the other four
published <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  target <- factors[(i - 1L) %% 5L + 1L]

  data.frame(
    region = regions[(i - 1L) %/% 5L + 1L],
    target = target,
    term = c("Intercept", setdiff(factors, target)),
    `Published estimate` = grid[i, 1:5],
    `Published t-stat` = grid[i, 6:10],
    `Published R2` = grid[i, 11L],
    check.names = FALSE
  )
}))

# Match estimates to the paper
replicated <- read.csv("table_3_regional_factor_spanning.csv", check.names = FALSE)
keys <- c("region", "target", "term")
stopifnot(
  nrow(replicated) == 100L,
  !anyDuplicated(replicated[keys]),
  !anyDuplicated(published[keys])
)

comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 100L)

comparison[["Estimate gap"]] <- comparison$estimate - comparison[["Published estimate"]]
comparison[["t-stat gap"]] <- comparison$t_statistic - comparison[["Published t-stat"]]
comparison[["R2 gap"]] <- comparison$r_squared - comparison[["Published R2"]]

# Which intercept decisions changed?
intercepts <- subset(comparison, term == "Intercept")
cutoff <- qt(0.975, df = 301L)
intercepts[["Same decision at 5%"]] <-
  (abs(intercepts$t_statistic) > cutoff) ==
  (abs(intercepts[["Published t-stat"]]) > cutoff)

write.csv(comparison, "table_3_published_vs_replication.csv", row.names = FALSE)
write.csv(intercepts, "table_3_spanning_intercept_comparison.csv", row.names = FALSE)

cat("Coefficient and t-stat pairs:", nrow(comparison), "\n")
cat("Matching intercept decisions:",
    sum(intercepts[["Same decision at 5%"]]), "of", nrow(intercepts), "\n")
print(
  intercepts[!intercepts[["Same decision at 5%"]],
             c("region", "target", "Published t-stat", "t_statistic")],
  row.names = FALSE
)