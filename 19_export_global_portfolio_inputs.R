source("08_international_portfolios.R")

global <- factor_data[["Developed"]]
global <- global[c("month", factor_names)]

# Same monthly excess returns as Table 2
portfolio_months <- do.call(rbind, lapply(regions, function(region) {
  stopifnot(identical(factor_data[[region]]$month, global$month))

  do.call(rbind, lapply(names(test_returns[[region]]), function(sort) {
    returns <- test_returns[[region]][[sort]]

    data.frame(
      Region = region,
      Sort = sort,
      Portfolio = rep(colnames(returns), each = nrow(returns)),
      Month = rep(global$month, times = ncol(returns)),
      `Excess return (%)` = as.vector(returns),
      check.names = FALSE
    )
  }))
}))

stopifnot(nrow(portfolio_months) == 684L * 306L)
write.csv(portfolio_months, "section_3_portfolio_months.csv", row.names = FALSE)
write.csv(global, "section_3_developed_factors.csv", row.names = FALSE)