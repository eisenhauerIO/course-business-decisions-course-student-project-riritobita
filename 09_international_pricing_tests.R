source("08_international_portfolios.R")

models <- list(
  "3 factors" = c("Mkt-RF", "SMB", "HML"),
  "4 factors" = c("Mkt-RF", "SMB", "HML", "RMW"),
  "5 factors" = factor_names
)

summarize_pricing_test <- function(returns, factors, market) {
  fit <- lm(returns ~ factors, na.action = na.fail)
  summaries <- summary(fit)
  alphas <- coef(fit)[1L, ]
  alpha_se <- vapply(summaries, function(result) {
    coef(result)["(Intercept)", "Std. Error"]
  }, numeric(1))
  adj_r2 <- vapply(summaries, function(result) {
    result$adj.r.squared
  }, numeric(1))

  months <- nrow(returns)
  portfolios <- ncol(returns)
  df2 <- months - portfolios - ncol(factors)

  # GRS: Are all the alphas zero?
  factor_means <- colMeans(factors)
  centered <- sweep(factors, 2L, factor_means, "-")
  factor_cov <- crossprod(centered) / months
  residual_cov <- crossprod(residuals(fit)) / months
  alpha_term <- drop(crossprod(alphas, solve(residual_cov, alphas)))
  factor_term <- drop(crossprod(factor_means, solve(factor_cov, factor_means)))
  grs <- (df2 / portfolios) * alpha_term / (1 + factor_term)

  # How big are the alphas compared with return gaps and sampling error?
  mean_alpha_sq <- mean(alphas^2)
  return_gap <- colMeans(returns) - mean(market)

  data.frame(
    Months = months,
    Portfolios = portfolios,
    `GRS F` = grs,
    `GRS p-value` = pf(grs, portfolios, df2, lower.tail = FALSE),
    `Mean absolute alpha (bp/month)` = 100 * mean(abs(alphas)),
    `Mean alpha squared / mean return gap squared` =
      mean_alpha_sq / mean(return_gap^2),
    `Mean alpha variance / mean alpha squared` =
      mean(alpha_se^2) / mean_alpha_sq,
    `Mean adjusted R2` = mean(adj_r2),
    check.names = FALSE
  )
}

table_4 <- do.call(rbind, lapply(regions, function(region) {
  regional_factors <- factor_data[[region]]

  do.call(rbind, lapply(seq_len(nrow(sorts)), function(i) {
    returns <- test_returns[[region]][[sorts$Sort[i]]]

    # Keep the months all portfolios in this sort have in common
    keep <- complete.cases(returns, regional_factors[factor_names])
    returns <- returns[keep, , drop = FALSE]
    sample_factors <- regional_factors[keep, , drop = FALSE]

    do.call(rbind, lapply(names(models), function(model) {
      factors <- as.matrix(sample_factors[models[[model]]])

      cbind(
        data.frame(
          Region = region,
          Panel = LETTERS[i],
          Sort = sorts$Sort[i],
          Model = model
        ),
        summarize_pricing_test(returns, factors, sample_factors[["Mkt-RF"]])
      )
    }))
  }))
}))

stopifnot(nrow(table_4) == 72L)
write.csv(table_4, "table_4_regional_pricing_tests.csv", row.names = FALSE)

print(table(table_4$Months))
print(subset(table_4, Region == "Japan" & Panel == "A" & Model == "5 factors"),
      row.names = FALSE, digits = 4)


# Panel D: Does it matter which months or portfolios I keep?
region <- "Asia Pacific ex Japan"
returns <- test_returns[[region]][["Size-B/M-OP"]]
regional_factors <- factor_data[[region]]
factors <- as.matrix(regional_factors[models[["4 factors"]]])
market <- regional_factors[["Mkt-RF"]]

common_months <- complete.cases(returns)
complete_portfolios <- colSums(is.na(returns)) == 0L

stopifnot(sum(common_months) == 282L, sum(complete_portfolios) == 30L)

sensitivity <- rbind(
  summarize_pricing_test(
    returns[common_months, , drop = FALSE],
    factors[common_months, , drop = FALSE],
    market[common_months]
  ),
  summarize_pricing_test(
    returns[common_months, complete_portfolios, drop = FALSE],
    factors[common_months, , drop = FALSE],
    market[common_months]
  ),
  summarize_pricing_test(
    returns[, complete_portfolios, drop = FALSE],
    factors,
    market
  )
)

write.csv(sensitivity, "table_4_panel_d_sample_check.csv", row.names = FALSE)
print(sensitivity[c("Months", "Portfolios", "GRS F", "GRS p-value",
                    "Mean absolute alpha (bp/month)")],
      row.names = FALSE, digits = 4)