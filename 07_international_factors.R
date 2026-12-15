files <- list.files("data", pattern = "_5_Factors\\.csv$",
                    full.names = TRUE, ignore.case = TRUE)
print(basename(files))

# Standardize filenames before matching to regions
file_keys <- tolower(gsub("[^a-zA-Z0-9]", "", basename(files)))

region_keys <- c(
  "North America" = "northamerica5factorscsv",
  "Europe" = "europe5factorscsv",
  "Japan" = "japan5factorscsv",
  "Asia Pacific ex Japan" = "asiapacificexjapan5factorscsv",
  "Developed" = "developed5factorscsv"
)

factor_names <- c("Mkt-RF", "SMB", "HML", "RMW", "CMA")
expected_months <- as.integer(format(
  seq(as.Date("1990-07-01"), as.Date("2015-12-01"), by = "month"),
  "%Y%m"
))

read_factors <- function(region) {
  path <- files[file_keys == region_keys[[region]]]
  if (length(path) != 1L) {
    stop("Expected one monthly five-factor CSV for ", region,
         ". Check the filenames printed above.")
  }

  lines <- readLines(path, warn = FALSE)
  header <- grep("^\\s*,\\s*Mkt-RF\\s*,", lines, perl = TRUE)
  stopifnot(length(header) >= 1L)

  # YYYYMM = monthly data
  monthly_lines <- grep("^\\s*[0-9]{6}\\s*,", lines, value = TRUE, perl = TRUE)
  header_line <- sub("^\\s*,", "month,", lines[header[1L]], perl = TRUE)
  data <- read.csv(
    text = paste(c(header_line, monthly_lines), collapse = "\n"),
    strip.white = TRUE, na.strings = "-99.99", check.names = FALSE
  )

  data <- subset(data, month >= 199007 & month <= 201512)
  data <- data[order(data$month), c("month", factor_names, "RF")]
  if (!identical(as.integer(data$month), expected_months) || anyNA(data)) {
    stop("Check dates or missing values for ", region)
  }

  cat(region, ":", nrow(data), "months\n")
  data
}

factor_data <- setNames(lapply(names(region_keys), read_factors), names(region_keys))
regions <- setdiff(names(factor_data), "Developed")

# Table 1A: Factor summary stats by region
table_1a <- do.call(rbind, lapply(regions, function(region) {
  x <- factor_data[[region]][factor_names]
  means <- colMeans(x)
  sds <- vapply(x, sd, numeric(1))

  data.frame(region = region, factor = factor_names,
             mean_pct = unname(means), sd_pct = unname(sds),
             t_mean = unname(means / (sds / sqrt(nrow(x)))))
}))

# Table 1C: Same factor across different regions
pairs <- combn(regions, 2L, simplify = FALSE)
table_1c <- do.call(rbind, lapply(pairs, function(pair) {
  correlations <- vapply(factor_names, function(factor) {
    cor(factor_data[[pair[1L]]][[factor]], factor_data[[pair[2L]]][[factor]])
  }, numeric(1))

  data.frame(region_1 = pair[1L], region_2 = pair[2L],
             factor = factor_names, correlation = unname(correlations))
}))

# Table 3: Regress each factor on the other four and intercept check
table_3 <- do.call(rbind, lapply(regions, function(region) {
  x <- factor_data[[region]]

  do.call(rbind, lapply(factor_names, function(target) {
    other <- setdiff(factor_names, target)
    predictors <- as.matrix(x[other])
    fit <- summary(lm(x[[target]] ~ predictors, na.action = na.fail))
    estimates <- coef(fit)

    data.frame(
      region = region, target = target,
      term = c("Intercept", other),
      estimate = unname(estimates[, "Estimate"]),
      t_statistic = unname(estimates[, "t value"]),
      r_squared = fit$r.squared,
      adjusted_r_squared = fit$adj.r.squared
    )
  }))
}))

write.csv(table_1a, "table_1a_regional_factor_statistics.csv", row.names = FALSE)
write.csv(table_1c, "table_1c_cross_region_correlations.csv", row.names = FALSE)
write.csv(table_3, "table_3_regional_factor_spanning.csv", row.names = FALSE)

print(subset(table_3, region == "Japan" & term == "Intercept"), row.names = FALSE)


region_prefix <- c(
  "North America" = "North_America",
  "Europe" = "Europe",
  "Japan" = "Japan",
  "Asia Pacific ex Japan" = "Asia_Pacific_ex_Japan"
)

sort_suffix <- c(HML = "BE-ME", RMW = "OP", CMA = "INV")

read_six_portfolios <- function(path, n_portfolios = 6L) {
  lines <- readLines(path, warn = FALSE)
  section <- grep("Average Value Weighted Returns -- Monthly", lines, fixed = TRUE)
  stopifnot(length(section) == 1L)

  headers <- grep("^\\s*,", lines, perl = TRUE)
  header <- headers[headers > section][1L]
  stopifnot(!is.na(header))

  # Monthly value-weighted returns
  remaining <- lines[(header + 1L):length(lines)]
  is_month <- grepl("^\\s*[0-9]{6}\\s*,", remaining, perl = TRUE)
  count <- match(FALSE, is_month, nomatch = length(remaining) + 1L) - 1L
  stopifnot(count > 0L)

  data <- read.csv(
    text = paste(c(sub("^\\s*,", "month,", lines[header], perl = TRUE),
                   remaining[seq_len(count)]), collapse = "\n"),
    strip.white = TRUE, na.strings = "-99.99", check.names = FALSE
  )

  data <- subset(data, month >= 199007 & month <= 201512)
  data <- data[order(data$month), ]
  stopifnot(
    ncol(data) == n_portfolios + 1L,
    identical(as.integer(data$month), expected_months)
  )

  # Which portfolio returns are missing?
  missing <- which(is.na(data[-1L]), arr.ind = TRUE)
  if (nrow(missing) > 0L) {
    cat("\nMissing returns in ", basename(path), "\n", sep = "")
    print(data.frame(
      Month = data$month[missing[, "row"]],
      Portfolio = names(data)[missing[, "col"] + 1L]
    ), row.names = FALSE)
        if (n_portfolios == 6L) {
      stop("Missing returns in a Table 1B input.", call. = FALSE)
    }
  }

  cat(basename(path), ":", paste(names(data)[-1L], collapse = " | "), "\n")
  data
}

# Table 1B: Factor spreads by size
table_1b <- do.call(rbind, lapply(regions, function(region) {
  do.call(rbind, lapply(names(sort_suffix), function(factor) {
    path <- file.path("data", paste0(
      region_prefix[[region]], "_6_Portfolios_ME_", sort_suffix[[factor]], ".csv"
    ))
    portfolios <- read_six_portfolios(path)

    # Small first, then big. CMA = low minus high.
    direction <- if (factor == "CMA") -1 else 1
    small <- direction * (portfolios[[4L]] - portfolios[[2L]])
    big <- direction * (portfolios[[7L]] - portfolios[[5L]])
    components <- cbind(
      Small = small,
      Big = big,
      `Small minus big` = small - big
    )

    means <- colMeans(components)
    sds <- apply(components, 2L, sd)

    # Does the average match the factor file?
    reconstructed <- (small + big) / 2
    max_gap <- max(abs(reconstructed - factor_data[[region]][[factor]]))

    data.frame(
      Region = region,
      Factor = factor,
      Component = names(means),
      `Mean (%)` = unname(means),
      `SD (%)` = unname(sds),
      `t-stat` = unname(means / (sds / sqrt(nrow(components)))),
      `Max gap (pp)` = max_gap,
      check.names = FALSE
    )
  }))
}))

write.csv(table_1b, "table_1b_factor_components.csv", row.names = FALSE)
print(unique(table_1b[c("Region", "Factor", "Max gap (pp)")]),
      row.names = FALSE)


# Where do the RMW gaps show up?
rmw_check <- do.call(rbind, lapply(regions, function(region) {
  path <- file.path("data", paste0(region_prefix[[region]],
                                  "_6_Portfolios_ME_OP.csv"))
  portfolios <- read_six_portfolios(path)

  small <- portfolios[["SMALL HiOP"]] - portfolios[["SMALL LoOP"]]
  big <- portfolios[["BIG HiOP"]] - portfolios[["BIG LoOP"]]
  from_portfolios <- (small + big) / 2
  from_factor_file <- factor_data[[region]]$RMW
  gap <- from_portfolios - from_factor_file
  largest <- which.max(abs(gap))

  data.frame(
    Region = region,
    `Months with gap > 2 bp` = sum(abs(gap) > 0.02 + 1e-10),
    `Mean gap (bp)` = 100 * mean(gap),
    `Largest gap month` = portfolios$month[largest],
    `Largest absolute gap (bp)` = 100 * abs(gap[largest]),
    check.names = FALSE
  )
}))

print(rmw_check, row.names = FALSE)


# Can the developed factors explain the regional factors?
global_factors <- as.matrix(factor_data[["Developed"]][factor_names])

regional_returns <- do.call(cbind, lapply(regions, function(region) {
  as.matrix(factor_data[[region]][factor_names])
}))

global_fit <- lm(regional_returns ~ global_factors, na.action = na.fail)
global_alphas <- coef(global_fit)[1L, ]
global_alpha_t <- vapply(summary(global_fit), function(result) {
  coef(result)["(Intercept)", "t value"]
}, numeric(1))

global_results <- data.frame(
  Region = rep(regions, each = length(factor_names)),
  Factor = rep(factor_names, times = length(regions)),
  `Alpha (bp/month)` = 100 * unname(global_alphas),
  `t-stat` = unname(global_alpha_t),
  check.names = FALSE
)

# GRS: Are all 20 regional alphas zero?
months <- nrow(regional_returns)
n_series <- ncol(regional_returns)
n_factors <- ncol(global_factors)
df2 <- months - n_series - n_factors
stopifnot(months == 306L, n_series == 20L, n_factors == 5L)

factor_means <- colMeans(global_factors)
centered <- sweep(global_factors, 2L, factor_means, "-")
factor_cov <- crossprod(centered) / months
residual_cov <- crossprod(residuals(global_fit)) / months

alpha_term <- drop(crossprod(global_alphas, solve(residual_cov, global_alphas)))
factor_term <- drop(crossprod(factor_means, solve(factor_cov, factor_means)))
grs_f <- (df2 / n_series) * alpha_term / (1 + factor_term)

global_summary <- data.frame(
  `GRS F` = grs_f,
  `GRS p-value` = pf(grs_f, n_series, df2, lower.tail = FALSE),
  `Alphas with |t| > 2` = sum(abs(global_alpha_t) > 2),
  `Alphas with |t| > 3` = sum(abs(global_alpha_t) > 3),
  check.names = FALSE
)

write.csv(global_results, "section_3_global_spanning.csv", row.names = FALSE)
write.csv(global_summary, "section_3_global_grs.csv", row.names = FALSE)

print(global_results, row.names = FALSE, digits = 4)
print(global_summary, row.names = FALSE, digits = 4)