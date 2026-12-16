if (!requireNamespace("pdftools", quietly = TRUE)) {
  stop('Run install.packages("pdftools") first.')
}

pdf_file <- "fama_french_2017.pdf"
if (!file.exists(pdf_file)) {
  stop("Put fama_french_2017.pdf in the project folder.")
}

# Start at Table A1
pages <- pdftools::pdf_text(pdf_file)
pages <- gsub("\u2212", "-", pages, fixed = TRUE)
start_page <- grep("Table[[:space:]]+A1[[:space:]]*[\r\n]", pages, perl = TRUE)

if (!length(start_page)) {
  stop("Couldn't find Table A1 in the PDF. Check that this is the journal version.")
}

lines <- trimws(unlist(strsplit(
  pages[seq.int(start_page[1L], length(pages))], "\n", fixed = TRUE
)))
number_pattern <- "-?[0-9]+\\.[0-9]{2}(?![0-9])"
numbers <- regmatches(lines, gregexpr(number_pattern, lines, perl = TRUE))

# A1 = 10 values per row. A2 = 16.
is_a1_row <- grepl("^(Small|Big|[234])[[:space:]]", lines)
is_a2_row <- grepl("^(Low[[:space:]]|High[[:space:]]|[23][[:space:]])", lines)

a1_rows <- numbers[is_a1_row & lengths(numbers) == 10L]
a2_rows <- numbers[is_a2_row & lengths(numbers) == 16L]

if (length(a1_rows) != 90L || length(a2_rows) != 72L) {
  stop(sprintf(
    "Found %d/90 A1 rows and %d/72 A2 rows. Check the PDF text layout.",
    length(a1_rows), length(a2_rows)
  ))
}

a1 <- matrix(as.numeric(unlist(a1_rows)), ncol = 10L, byrow = TRUE)
a2 <- matrix(as.numeric(unlist(a2_rows)), ncol = 16L, byrow = TRUE)

# Do the first HML cells match the paper?
stopifnot(
  all(a1[1L, c(1L, 6L)] == c(-0.54, -7.82)),
  all(a2[1L, c(1L, 5L)] == c(-0.97, -12.19))
)

regions <- c("North America", "Europe")
factors <- c("HML", "RMW", "CMA")
blocks <- expand.grid(Factor = factors, Region = regions, Sort_index = 1:3)

a1_sorts <- c("Size-B/M", "Size-OP", "Size-Inv")
a1_chars <- c("BM", "OP", "INV")
a2_sorts <- c("Size-B/M-OP", "Size-B/M-Inv", "Size-OP-Inv")
a2_chars <- list(c("BM", "OP"), c("BM", "INV"), c("OP", "INV"))

# A1: Low to high within each size group
published_a1 <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
  block <- blocks[i, ]
  rows <- (i - 1L) * 5L + 1:5
  characteristic <- a1_chars[block$Sort_index]

  portfolio <- as.vector(t(outer(
    paste0("ME", 1:5), paste0(characteristic, 1:5), paste
  )))
  portfolio[c(1L, 5L, 21L, 25L)] <- paste0(
    c("SMALL Lo", "SMALL Hi", "BIG Lo", "BIG Hi"), characteristic
  )

  data.frame(
    Table = "A1",
    Region = block$Region,
    Sort = a1_sorts[block$Sort_index],
    Portfolio = portfolio,
    Term = block$Factor,
    `Published loading` = as.vector(t(a1[rows, 1:5])),
    `Published t-stat` = as.vector(t(a1[rows, 6:10])),
    check.names = FALSE
  )
}))

# A2: First sort across, second sort down
published_a2 <- do.call(rbind, lapply(seq_len(nrow(blocks)), function(i) {
  block <- blocks[i, ]
  rows <- (i - 1L) * 4L + 1:4
  first <- a2_chars[[block$Sort_index]][1L]
  second <- a2_chars[[block$Sort_index]][2L]
  cells <- expand.grid(First = 1:4, Second = 1:4)
  second_labels <- paste0(c("Lo", "", "", "Hi"), second, c("", "2", "3", ""))

  do.call(rbind, lapply(1:2, function(size) {
    offset <- (size - 1L) * 8L
    portfolio <- paste(
      paste0("ME", size),
      paste0(first, cells$First),
      second_labels[cells$Second]
    )
    portfolio[c(1L, 16L)] <- paste(
      c("SMALL", "BIG")[size],
      paste0(c("Lo", "Hi"), first),
      paste0(c("Lo", "Hi"), second)
    )

    data.frame(
      Table = "A2",
      Region = block$Region,
      Sort = a2_sorts[block$Sort_index],
      Portfolio = portfolio,
      Term = block$Factor,
      `Published loading` = a2[cbind(rows[cells$Second], offset + cells$First)],
      `Published t-stat` = a2[cbind(rows[cells$Second], offset + 4L + cells$First)],
      check.names = FALSE
    )
  }))
}))

# Line up the estimates with the paper
published <- rbind(published_a1, published_a2)
replicated <- read.csv("appendix_a1_a2_factor_loadings.csv", check.names = FALSE)
published$Key <- gsub("[[:space:]]+", "", published$Portfolio)
replicated$Key <- gsub("[[:space:]]+", "", replicated$Portfolio)
published$Portfolio <- NULL

keys <- c("Table", "Region", "Sort", "Term", "Key")
stopifnot(
  nrow(published) == 1026L,
  nrow(replicated) == 1026L,
  all(replicated$Months == 306L),
  !anyDuplicated(published[keys]),
  !anyDuplicated(replicated[keys])
)

comparison <- merge(replicated, published, by = keys)
stopifnot(nrow(comparison) == 1026L)
comparison$Key <- NULL

comparison[["Loading gap"]] <-
  comparison$Loading - comparison[["Published loading"]]
comparison[["t-stat gap"]] <-
  comparison[["t-stat"]] - comparison[["Published t-stat"]]

# How far off are the loadings and t-stats?
gap_summary <- aggregate(
  list(
    `Median absolute loading gap` = abs(comparison[["Loading gap"]]),
    `Median absolute t-stat gap` = abs(comparison[["t-stat gap"]])
  ),
  by = comparison[c("Table", "Term")],
  FUN = median
)

write.csv(comparison, "appendix_a1_a2_published_vs_replication.csv", row.names = FALSE)
print(with(comparison, table(Table)))
print(gap_summary, row.names = FALSE, digits = 4)