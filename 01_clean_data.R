read_monthly_block <- function(path, header_line) {
  lines <- readLines(path)

  first <- header_line + 1L
  remaining <- lines[first:length(lines)]
  monthly_row <- grepl("^\\s*[0-9]{6}\\s*,", remaining, perl = TRUE)
  n_months <- match(FALSE, monthly_row, nomatch = length(remaining) + 1L) - 1L
  stopifnot(n_months > 0L)

  csv_lines <- c(
    sub("^\\s*,", "month,", lines[header_line], perl = TRUE),
    remaining[seq_len(n_months)]
  )

  read.csv(
    text = paste(csv_lines, collapse = "\n"),
    strip.white = TRUE,
    na.strings = "-99.99",
    check.names = FALSE
  )
}

factor_path <- "data/Japan_5_Factors.csv"
portfolio_path <- "data/Japan_25_Portfolios_ME_BE-ME.csv"

factor_lines <- readLines(factor_path)
portfolio_lines <- readLines(portfolio_path)

factor_header <- grep("^\\s*,\\s*Mkt-RF\\s*,", factor_lines, perl = TRUE)[1L]
portfolio_section <- grep(
  "Average Value Weighted Returns -- Monthly",
  portfolio_lines,
  fixed = TRUE
)[1L]
portfolio_headers <- grep("^\\s*,", portfolio_lines, perl = TRUE)
portfolio_header <- portfolio_headers[portfolio_headers > portfolio_section][1L]

stopifnot(!anyNA(c(factor_header, portfolio_header)))

factors <- read_monthly_block(factor_path, factor_header)
portfolios <- read_monthly_block(portfolio_path, portfolio_header)

stopifnot(
  ncol(factors) == 7L,
  ncol(portfolios) == 26L,
  !anyDuplicated(factors$month),
  !anyDuplicated(portfolios$month)
)

cat("Factors:", nrow(factors), "months,", range(factors$month), "\n")
cat("Portfolios:", nrow(portfolios), "months,", range(portfolios$month), "\n")

monthly <- merge(portfolios, factors, by = "month")

cat("Matched:", nrow(monthly), "months,", range(monthly$month), "\n")
cat("Missing return or factor values in matched data:", sum(is.na(monthly)), "\n")

portfolio_names <- setdiff(names(portfolios), "month")

for (name in portfolio_names) {
  monthly[[paste0(name, "_excess")]] <- monthly[[name]] - monthly$RF
}

first <- portfolio_names[1]
print(head(data.frame(
  month = monthly$month,
  portfolio_return = monthly[[first]],
  risk_free_rate = monthly$RF,
  excess_return = monthly[[paste0(first, "_excess")]]
), 3))

write.csv(monthly, "data/japan_monthly_cleaned.csv", row.names = FALSE)


additional_sorts <- c(
  size_profitability = "data/Japan_25_Portfolios_ME_OP.csv",
  size_investment = "data/Japan_25_Portfolios_ME_INV.csv",
  size_value_profitability = "data/Japan_32_Portfolios_ME_BE-ME_OP_2x4x4.csv",
  size_value_investment = "data/Japan_32_Portfolios_ME_BE-ME_INV(TA)_2x4x4.csv",
  size_profitability_investment = "data/Japan_32_Portfolios_ME_INV(TA)_OP_2x4x4.csv"
)

for (sort_name in names(additional_sorts)) {
  path <- additional_sorts[[sort_name]]
  lines <- readLines(path)

  section <- grep("Average Value Weighted Returns -- Monthly", lines, fixed = TRUE)
  if (length(section) != 1L) {
    stop("Could not identify the monthly value-weighted section in ", path)
  }

  headers <- grep("^\\s*,", lines, perl = TRUE)
  header <- headers[headers > section][1L]
  stopifnot(!is.na(header))

  portfolios <- read_monthly_block(path, header)

  expected_portfolios <- if (startsWith(basename(path), "Japan_32_")) 32L else 25L
  stopifnot(
    ncol(portfolios) == expected_portfolios + 1L,
    !anyDuplicated(portfolios$month)
  )

  matched <- merge(portfolios, factors, by = "month")
  stopifnot(nrow(matched) > 0L)

  for (portfolio in setdiff(names(portfolios), "month")) {
    matched[[paste0(portfolio, "_excess")]] <- matched[[portfolio]] - matched$RF
  }

  output_path <- paste0("data/japan_", sort_name, "_cleaned.csv")
  write.csv(matched, output_path, row.names = FALSE)

  cat("\n", sort_name, "\n", sep = "")
  cat("Matched months:", nrow(matched), "\n")
  cat("Date range:", range(matched$month), "\n")
  cat("Missing values:", sum(is.na(matched)), "\n")
}