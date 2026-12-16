source("07_international_factors.R")

sorts <- data.frame(
  Panel = c("A", "A", "A", "B", "B", "B"),
  Sort = c("Size-B/M", "Size-OP", "Size-Inv",
           "Size-B/M-OP", "Size-B/M-Inv", "Size-OP-Inv"),
  Portfolios = c(25L, 25L, 25L, 32L, 32L, 32L),
  Suffix = c("BE-ME", "OP", "INV", "BE-ME_OP_2x4x4",
             "BE-ME_INV(TA)_2x4x4", "INV(TA)_OP_2x4x4")
)

# Match by month, then subtract RF
test_returns <- setNames(lapply(regions, function(region) {
  regional_factors <- factor_data[[region]]

  setNames(lapply(seq_len(nrow(sorts)), function(i) {
    filename <- paste0(
      region_prefix[[region]], "_", sorts$Portfolios[i],
      "_Portfolios_ME_", sorts$Suffix[i], ".csv"
    )
    portfolios <- read_six_portfolios(
      file.path("data", filename),
      n_portfolios = sorts$Portfolios[i]
    )
    stopifnot(identical(as.integer(portfolios$month),
                        as.integer(regional_factors$month)))

    sweep(as.matrix(portfolios[-1L]), 1L, regional_factors$RF, "-")
  }), sorts$Sort)
}), regions)

# Table 2: What's the average excess return for each portfolio?
table_2 <- do.call(rbind, lapply(regions, function(region) {
  do.call(rbind, lapply(seq_len(nrow(sorts)), function(i) {
    returns <- test_returns[[region]][[sorts$Sort[i]]]

    data.frame(
      Region = region,
      Panel = sorts$Panel[i],
      Sort = sorts$Sort[i],
      Portfolio = colnames(returns),
      Months = unname(colSums(!is.na(returns))),
      `Mean excess return (%/month)` = unname(colMeans(returns, na.rm = TRUE)),
      check.names = FALSE
    )
  }))
}))

stopifnot(nrow(table_2) == 684L)
write.csv(table_2, "table_2_portfolio_mean_returns.csv", row.names = FALSE)
print(with(table_2, table(Region, Panel)))