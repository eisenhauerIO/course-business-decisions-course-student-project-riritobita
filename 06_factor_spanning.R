monthly <- read.csv("data/japan_monthly_cleaned.csv", check.names = FALSE)
original <- subset(monthly, month >= 199007 & month <= 201512)
stopifnot(nrow(original) == 306L)

factor_names <- c("Mkt-RF", "SMB", "HML", "RMW", "CMA")

spanning <- do.call(rbind, lapply(factor_names, function(target) {
  other_factors <- setdiff(factor_names, target)
  predictors <- as.matrix(original[other_factors])
  fit <- lm(original[[target]] ~ predictors, na.action = na.fail)
  intercept <- coef(summary(fit))["(Intercept)", ]

  data.frame(
    factor = target,
    months = nobs(fit),
    alpha_bp = 100 * unname(intercept["Estimate"]),
    alpha_t = unname(intercept["t value"]),
    alpha_p = unname(intercept["Pr(>|t|)"])
  )
}))

print(spanning, row.names = FALSE, digits = 4)
write.csv(spanning, "japan_factor_spanning_1990_2015.csv", row.names = FALSE)