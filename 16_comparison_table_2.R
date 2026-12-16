# Table 2: Size down, B/M across
published_grid <- matrix(c(
  0.43, 0.57, 0.89, 0.83, 1.11,
  0.27, 0.59, 0.78, 0.74, 0.80,
  0.76, 0.63, 0.74, 0.71, 0.87,
  0.79, 0.64, 0.79, 0.72, 0.81,
  0.60, 0.57, 0.59, 0.63, 0.49
), nrow = 5L, byrow = TRUE)

portfolio <- as.vector(t(outer(
  paste0("ME", 1:5), paste0("BM", 1:5), paste
)))
portfolio[c(1L, 5L, 21L, 25L)] <-
  c("SMALL LoBM", "SMALL HiBM", "BIG LoBM", "BIG HiBM")

published <- data.frame(
  Size = rep(1:5, each = 5L),
  `B/M` = rep(1:5, times = 5L),
  Key = gsub("[[:space:]]+", "", portfolio),
  `Published return (%/month)` = as.vector(t(published_grid)),
  check.names = FALSE
)

# Line up portfolio returns with the paper
replicated <- read.csv("table_2_portfolio_mean_returns.csv", check.names = FALSE)
replicated <- subset(replicated, Region == "North America" & Sort == "Size-B/M")
replicated$Key <- gsub("[[:space:]]+", "", replicated$Portfolio)

stopifnot(
  nrow(replicated) == 25L,
  all(replicated$Months == 306L),
  !anyDuplicated(replicated$Key)
)

comparison <- merge(published, replicated, by = "Key")
stopifnot(nrow(comparison) == 25L)
comparison$Key <- NULL

comparison[["Return gap (bp/month)"]] <- 100 * (
  comparison[["Mean excess return (%/month)"]] -
    comparison[["Published return (%/month)"]]
)

# Does the gap show up elsewhere in the grid?
gap_grid <- with(comparison, tapply(
  `Return gap (bp/month)`, list(Size, `B/M`), identity
))
dimnames(gap_grid) <- list(
  Size = c("Small", "2", "3", "4", "Big"),
  `B/M` = c("Low", "2", "3", "4", "High")
)

write.csv(comparison, "table_2_north_america_size_bm_comparison.csv", row.names = FALSE)
print(round(gap_grid, 2))

gap <- abs(comparison[["Return gap (bp/month)"]])
cat("\nMedian absolute gap (bp/month):", round(median(gap), 2), "\n")
print(
  head(comparison[order(gap, decreasing = TRUE),
                  c("Portfolio", "Return gap (bp/month)")], 5L),
  row.names = FALSE,
  digits = 4
)