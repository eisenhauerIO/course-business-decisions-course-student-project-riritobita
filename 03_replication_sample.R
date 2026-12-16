monthly <- read.csv("data/japan_monthly_cleaned.csv", check.names = FALSE)
monthly <- subset(monthly, month >= 199007 & month <= 201512)
stopifnot(nrow(monthly) == 306L)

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
write.csv(results, "japan_ff5_replication_sample.csv", row.names = FALSE)

returns <- as.matrix(monthly[portfolio_columns])
factors <- as.matrix(monthly[c("Mkt-RF", "SMB", "HML", "RMW", "CMA")])
joint_fit <- lm(returns ~ factors, na.action = na.fail)

months <- nrow(returns)
portfolios <- ncol(returns)
factor_count <- ncol(factors)
df2 <- months - portfolios - factor_count

alphas <- coef(joint_fit)[1L, ]
factor_means <- colMeans(factors)
centered_factors <- sweep(factors, 2, factor_means, "-")

residual_cov <- crossprod(residuals(joint_fit)) / months
factor_cov <- crossprod(centered_factors) / months

alpha_term <- drop(crossprod(alphas, solve(residual_cov, alphas)))
factor_term <- drop(crossprod(factor_means, solve(factor_cov, factor_means)))
grs <- (df2 / portfolios) * alpha_term / (1 + factor_term)

cat("\nMean absolute alpha (% per month):", mean(abs(alphas)), "\n")
cat("GRS F statistic:", grs, "\n")
cat("GRS p-value:", pf(grs, portfolios, df2, lower.tail = FALSE), "\n")

factors_ff3 <- factors[, c("Mkt-RF", "SMB", "HML"), drop = FALSE]
fit_ff3 <- lm(returns ~ factors_ff3, na.action = na.fail)

alphas_ff3 <- coef(fit_ff3)[1L, ]
means_ff3 <- colMeans(factors_ff3)
centered_ff3 <- sweep(factors_ff3, 2, means_ff3, "-")
residual_cov_ff3 <- crossprod(residuals(fit_ff3)) / months
factor_cov_ff3 <- crossprod(centered_ff3) / months

df2_ff3 <- months - portfolios - ncol(factors_ff3)
alpha_term_ff3 <- drop(crossprod(alphas_ff3, solve(residual_cov_ff3, alphas_ff3)))
factor_term_ff3 <- drop(crossprod(means_ff3, solve(factor_cov_ff3, means_ff3)))
grs_ff3 <- (df2_ff3 / portfolios) * alpha_term_ff3 / (1 + factor_term_ff3)

comparison <- data.frame(
  model = c("FF3", "FF5"),
  mean_abs_alpha = c(mean(abs(alphas_ff3)), mean(abs(alphas))),
  grs_f = c(grs_ff3, grs),
  grs_p = c(
    pf(grs_ff3, portfolios, df2_ff3, lower.tail = FALSE),
    pf(grs, portfolios, df2, lower.tail = FALSE)
  )
)
print(comparison, row.names = FALSE)

comparison$model[comparison$model == "FF3"] <- "Three-factor subset"
write.csv(comparison, "japan_model_comparison_1990_2015.csv", row.names = FALSE)