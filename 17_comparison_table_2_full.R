# Published returns from Table 2
pages <- pdftools::pdf_text("fama_french_2017.pdf")
lines <- trimws(unlist(strsplit(pages, "\n", fixed = TRUE)))
start <- which(lines == "Table 2")[1L]
end <- which(seq_along(lines) > start & lines == "Table 3")[1L]
stopifnot(!is.na(start), !is.na(end))
lines <- lines[seq.int(start + 1L, end - 1L)]

lines <- gsub("\u2212", "-", lines, fixed = TRUE)
lines <- gsub("\u2013|\u2014", " NA ", lines)
tokens <- regmatches(
  lines,
  gregexpr("-?[0-9]+\\.[0-9]{2}(?![0-9])|\\bNA\\b", lines, perl = TRUE)
)

a_rows <- tokens[
  grepl("^(Small|Big|[234])[[:space:]]", lines) & lengths(tokens) == 10L
]
b_rows <- tokens[
  grepl("^(Low[[:space:]]|High[[:space:]]|[23][[:space:]])", lines) &
    lengths(tokens) == 8L
]

if (length(a_rows) != 30L || length(b_rows) != 48L) {
  stop(sprintf(
    "Found %d of 30 Panel A rows and %d of 48 Panel B rows. Check the PDF layout.",
    length(a_rows), length(b_rows)
  ))
}

a <- matrix(as.numeric(unlist(a_rows)), ncol = 10L, byrow = TRUE)
b_values <- unlist(b_rows, use.names = FALSE)
b_values[b_values == "NA"] <- NA_character_
b <- matrix(as.numeric(b_values), ncol = 8L, byrow = TRUE)

stopifnot(
  a[1L, 1L] == 0.43,
  a[1L, 6L] == -0.10,
  a[6L, 1L] == 0.16,
  b[1L, 1L] == 0.25,
  b[5L, 1L] == -0.63,
  is.na(b[16L, 8L])
)

regions <- c("North America", "Europe", "Japan", "Asia Pacific ex Japan")
a_sorts <- c("Size-B/M", "Size-OP", "Size-Inv")
a_chars <- c("BM", "OP", "INV")
b_sorts <- c("Size-B/M-OP", "Size-B/M-Inv", "Size-OP-Inv")
b_chars <- list(c("BM", "OP"), c("BM", "INV"), c("OP", "INV"))

# Panel A: Size down, B/M, OP, or Inv across
published_a <- do.call(rbind, lapply(1:3, function(i) {
  characteristic <- a_chars[i]
  portfolios <- as.vector(t(outer(
    paste0("ME", 1:5), paste0(characteristic, 1:5), paste
  )))
  portfolios[c(1L, 5L, 21L, 25L)] <- paste0(
    c("SMALL Lo", "SMALL Hi", "BIG Lo", "BIG Hi"), characteristic
  )

  do.call(rbind, lapply(1:4, function(j) {
    rows <- (i - 1L) * 10L + ((j - 1L) %/% 2L) * 5L + 1:5
    cols <- ((j - 1L) %% 2L) * 5L + 1:5

    data.frame(
      Region = regions[j],
      Panel = "A",
      Sort = a_sorts[i],
      Portfolio = portfolios,
      `Published return (%/month)` = as.vector(t(a[rows, cols])),
      check.names = FALSE
    )
  }))
}))

# Panel B: B/M or OP across, OP or Inv down
cells <- expand.grid(First = 1:4, Second = 1:4)

published_b <- do.call(rbind, lapply(1:3, function(i) {
  first <- b_chars[[i]][1L]
  second <- b_chars[[i]][2L]
  second_labels <- paste0(c("Lo", "", "", "Hi"), second, c("", "2", "3", ""))

  do.call(rbind, lapply(1:4, function(j) {
    rows <- (i - 1L) * 16L + (j - 1L) * 4L + 1:4

    do.call(rbind, lapply(1:2, function(size) {
      portfolios <- paste(
        paste0("ME", size), paste0(first, cells$First),
        second_labels[cells$Second]
      )
      portfolios[c(1L, 16L)] <- paste(
        c("SMALL", "BIG")[size],
        paste0(c("Lo", "Hi"), first),
        paste0(c("Lo", "Hi"), second)
      )

      data.frame(
        Region = regions[j],
        Panel = "B",
        Sort = b_sorts[i],
        Portfolio = portfolios,
        `Published return (%/month)` =
          b[cbind(rows[cells$Second], (size - 1L) * 4L + cells$First)],
        check.names = FALSE
      )
    }))
  }))
}))

# Compare portfolio returns with the paper (bp/month)
published <- rbind(published_a, published_b)
replicated <- read.csv("table_2_portfolio_mean_returns.csv", check.names = FALSE)
published$Key <- gsub("[[:space:]]+", "", published$Portfolio)
replicated$Key <- gsub("[[:space:]]+", "", replicated$Portfolio)
published$Portfolio <- NULL

keys <- c("Region", "Panel", "Sort", "Key")
stopifnot(
  nrow(published) == 684L,
  nrow(replicated) == 684L,
  !anyDuplicated(published[keys]),
  !anyDuplicated(replicated[keys])
)

comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 684L)

spot_check <- subset(
  comparison,
  Region == "North America" & Sort == "Size-B/M" & Key == "SMALLLoBM"
)
stopifnot(nrow(spot_check) == 1L, spot_check[["Published return (%/month)"]] == 0.43)

comparison$Key <- NULL
comparison[["Return gap (bp/month)"]] <- 100 * (
  comparison[["Mean excess return (%/month)"]] -
    comparison[["Published return (%/month)"]]
)

# Where are the return gaps biggest?
gap <- abs(comparison[["Return gap (bp/month)"]])
available <- !is.na(gap)
gap_summary <- aggregate(
  list(`Median absolute gap (bp/month)` = gap[available]),
  by = comparison[available, c("Region", "Panel", "Sort")],
  FUN = median
)

write.csv(comparison, "table_2_published_vs_replication.csv", row.names = FALSE)
print(gap_summary, row.names = FALSE, digits = 4)
cat("\nPortfolio rows:", nrow(comparison),
    "\nNumerical comparisons:", sum(available), "\n")