source("08_international_portfolios.R")

detail_regions <- c("North America", "Europe")
detail_models <- list(
  "3 factors" = c("Mkt-RF", "SMB", "HML"),
  "5 factors" = factor_names
)
appendix_factors <- c("HML", "RMW", "CMA")

portfolio_terms <- function(region, sort, model, end_month) {
  regional_factors <- factor_data[[region]]
  keep <- regional_factors$month <= end_month
  returns <- test_returns[[region]][[sort]][keep, , drop = FALSE]
  factors <- as.matrix(regional_factors[keep, detail_models[[model]]])
  terms <- c("Alpha", colnames(factors))

  fit <- lm(returns ~ factors, na.action = na.fail)
  results <- summary(fit)

  do.call(rbind, lapply(seq_along(results), function(i) {
    estimates <- coef(results[[i]])

    data.frame(
      Region = region,
      Sort = sort,
      Portfolio = colnames(returns)[i],
      Model = model,
      Months = nrow(returns),
      Term = terms,
      Estimate = unname(estimates[, "Estimate"]),
      `t-stat` = unname(estimates[, "t value"]),
      check.names = FALSE
    )
  }))
}

# Tables 5–10: Which portfolios have the biggest pricing errors?
intercepts <- do.call(rbind, lapply(detail_regions, function(region) {
  do.call(rbind, lapply(seq_len(nrow(sorts)), function(i) {
    end_month <- if (i <= 3L) 201512L else 201510L

    do.call(rbind, lapply(names(detail_models), function(model) {
      results <- portfolio_terms(region, sorts$Sort[i], model, end_month)
      results <- subset(results, Term == "Alpha")
      results$Table <- i + 4L
      names(results)[names(results) == "Estimate"] <- "Alpha (%/month)"
      results$Term <- NULL
      results
    }))
  }))
}))

# Appendix A1–A2: How much does each portfolio load on HML, RMW, and CMA?
loadings <- do.call(rbind, lapply(detail_regions, function(region) {
  do.call(rbind, lapply(seq_len(nrow(sorts)), function(i) {
    results <- portfolio_terms(region, sorts$Sort[i], "5 factors", 201512L)
    results <- subset(results, Term %in% appendix_factors)
    results$Table <- if (i <= 3L) "A1" else "A2"
    names(results)[names(results) == "Estimate"] <- "Loading"
    results
  }))
}))

stopifnot(nrow(intercepts) == 684L, nrow(loadings) == 1026L)

write.csv(intercepts, "tables_5_to_10_portfolio_alphas.csv", row.names = FALSE)
write.csv(loadings, "appendix_a1_a2_factor_loadings.csv", row.names = FALSE)

print(with(intercepts, table(Table, Months)))
print(with(loadings, table(Table, Months)))