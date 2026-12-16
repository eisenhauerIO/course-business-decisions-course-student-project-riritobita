portfolio_files <- c(
  "Size–book-to-market" = "data/japan_monthly_cleaned.csv",
  "Size–profitability" = "data/japan_size_profitability_cleaned.csv",
  "Size–investment" = "data/japan_size_investment_cleaned.csv",
  "Size–book-to-market–profitability" = "data/japan_size_value_profitability_cleaned.csv",
  "Size–book-to-market–investment" = "data/japan_size_value_investment_cleaned.csv",
  "Size–profitability–investment" = "data/japan_size_profitability_investment_cleaned.csv"
)

base_factors <- c("Mkt-RF", "SMB", "HML")
models <- list(
  "Three-factor subset" = base_factors,
  "Four factors (+ RMW)" = c(base_factors, "RMW"),
  "Five factors (+ CMA)" = c(base_factors, "RMW", "CMA")
)

sample_windows <- data.frame(
  period = c("Original sample", "Post-2015 extension"),
  start = c(199007L, 201601L),
  end = c(201512L, 202610L),
  months = c(306L, 130L)
)

summarize_model <- function(returns, factors) {
  fit <- lm(returns ~ factors, na.action = na.fail)
  alphas <- coef(fit)[1L, ]

  months <- nrow(returns)
  portfolios <- ncol(returns)
  df2 <- months - portfolios - ncol(factors)

  factor_means <- colMeans(factors)
  centered_factors <- sweep(factors, 2L, factor_means, "-")
  residual_cov <- crossprod(residuals(fit)) / months
  factor_cov <- crossprod(centered_factors) / months

  alpha_term <- drop(crossprod(alphas, solve(residual_cov, alphas)))
  factor_term <- drop(crossprod(factor_means, solve(factor_cov, factor_means)))
  grs <- (df2 / portfolios) * alpha_term / (1 + factor_term)

  data.frame(
    months = months,
    portfolios = portfolios,
    mean_abs_alpha_bp = 100 * mean(abs(alphas)),
    grs_f = grs,
    grs_p = pf(grs, portfolios, df2, lower.tail = FALSE)
  )
}

results <- list()

for (sort_name in names(portfolio_files)) {
  monthly <- read.csv(portfolio_files[[sort_name]], check.names = FALSE)
  return_columns <- grep("_excess$", names(monthly), value = TRUE)

  expected_portfolios <- if (match(sort_name, names(portfolio_files)) <= 3L) 25L else 32L
  stopifnot(length(return_columns) == expected_portfolios, !anyDuplicated(monthly$month))

  for (i in seq_len(nrow(sample_windows))) {
    window <- sample_windows[i, ]
    sample <- monthly[monthly$month >= window$start & monthly$month <= window$end, ]
    stopifnot(nrow(sample) == window$months)

    returns <- as.matrix(sample[return_columns])

    for (model_name in names(models)) {
      factors <- as.matrix(sample[models[[model_name]]])

      results[[length(results) + 1L]] <- cbind(
        data.frame(portfolio_sorts = sort_name, period = window$period, model = model_name),
        summarize_model(returns, factors)
      )
    }
  }
}

results <- do.call(rbind, results)
stopifnot(nrow(results) == 36L)

print(results, row.names = FALSE, digits = 4)
write.csv(results, "japan_portfolio_sort_comparison_expanded.csv", row.names = FALSE)