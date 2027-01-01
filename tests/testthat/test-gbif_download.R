fake_counter <- function(counts) {
  function(from, to) sum(counts[as.character(from:to)])
}

test_that("split_year_range + merge_year_ranges cover every year once", {
  counts <- stats::setNames(c(rep(10, 80), rep(1000, 24)), 1923:2026)
  count_years <- fake_counter(counts)
  n <- count_years(1923, 2026)

  chunks <- merge_year_ranges(
    split_year_range(1923, 2026, n, count_years, 5000), 5000)

  years <- unlist(lapply(chunks, function(x) seq(x$from, x$to)))
  expect_identical(years, 1923:2026)
  expect_equal(sum(vapply(chunks, function(x) x$count, numeric(1))), n)
  for (x in chunks) {
    expect_equal(x$count, count_years(x$from, x$to))
    expect_lte(x$count, 5000)
  }
})

test_that("a range under the limit stays as one chunk", {
  count_years <- function(from, to) stop("should not be called")
  chunks <- split_year_range(1923, 2026, 100, count_years, 5000)
  expect_length(chunks, 1)
  expect_equal(chunks[[1]][c("from", "to")], list(from = 1923, to = 2026))
})

test_that("a single year over the limit gets a chunk of its own", {
  counts <- stats::setNames(c(10, 10, 9000, 10), 2020:2023)
  count_years <- fake_counter(counts)
  chunks <- merge_year_ranges(
    split_year_range(2020, 2023, count_years(2020, 2023), count_years, 5000), 5000)
  ranges <- vapply(chunks, function(x) paste(x$from, x$to, sep = "-"), "")
  expect_identical(ranges, c("2020-2021", "2022-2022", "2023-2023"))
})

# Stands in for galah::search_taxa(): `hits` maps a rank ("any" = name only) to
# the key of an exact match; anything else matches Animalia, as GBIF does.
fake_search <- function(name, hits) {
  function(query) {
    rank <- if (is.data.frame(query)) names(query) else "any"
    if (rank %in% names(hits)) {
      data.frame(taxon_key = hits[[rank]], canonical_name = name, match_type = "EXACT")
    } else {
      data.frame(taxon_key = "N", canonical_name = "Animalia", match_type = "HIGHERRANK")
    }
  }
}

test_that("gbif_taxon_key uses an exact match on the name", {
  expect_identical(
    gbif_taxon_key("Arachnida", fake_search("Arachnida", list(any = "CCQKT"))),
    "CCQKT")
})

test_that("gbif_taxon_key searches by rank when the name is ambiguous", {
  expect_identical(
    gbif_taxon_key("Squamata", fake_search("Squamata", list(order = "45C"))), "45C")
})

test_that("gbif_taxon_key never falls back to a higher taxon", {
  expect_error(gbif_taxon_key("Nonsense", fake_search("Nonsense", list())), "no exact match")
  expect_error(
    gbif_taxon_key("Twice", fake_search("Twice", list(order = "A1", genus = "B2"))),
    "several exact matches")
})
