monthly <- read.csv("data/japan_monthly_cleaned.csv", check.names = FALSE)

portfolio_columns <- grep("_excess$", names(monthly), value = TRUE)
stopifnot(length(portfolio_columns) == 25L)

results <- lapply(portfolio_columns, function(portfolio) {
  monthly$excess_return <- monthly[[portfolio]]
  fit <- lm(excess_return ~ `Mkt-RF` + SMB + HML + RMW + CMA, data = monthly)
  fit_summary <- summary(fit)
  alpha <- fit_summary$coefficients["(Intercept)", ]

  data.frame(
    portfolio = sub("_excess$", "", portfolio),
    months = nobs(fit),
    alpha_monthly_pct = unname(alpha["Estimate"]),
    alpha_t = unname(alpha["t value"]),
    alpha_p = unname(alpha["Pr(>|t|)"]),
    adjusted_r_squared = fit_summary$adj.r.squared
  )
})

results <- do.call(rbind, results)
print(results, row.names = FALSE, digits = 4)
write.csv(results, "japan_ff5_complete_sample.csv", row.names = FALSE)