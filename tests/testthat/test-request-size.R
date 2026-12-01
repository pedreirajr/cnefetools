# Totals and warnings before a large request (#128)

fake_size_index <- function(n_addresses, zip_bytes = rep(1e6, length(n_addresses))) {
  codes <- 3000000L + seq_along(n_addresses)
  data.frame(
    code_muni = codes,
    zip_url = sprintf("https://example.org/Municipio/30_XX/%d_MUNI.zip", codes),
    zip_bytes = zip_bytes,
    n_addresses = as.integer(n_addresses)
  )
}

check_size <- function(index, ...) {
  testthat::with_mocked_bindings(
    cnefetools:::.cnefe_check_request_size(index$code_muni, year = 2022L, ...),
    .get_cnefe_index = function(year) index,
    .package = "cnefetools"
  )
}

testthat::test_that("the index carries a size and a record count for every municipality (#128)", {
  idx <- cnefetools:::.get_cnefe_index(2022L)
  testthat::expect_true(all(c("zip_bytes", "n_addresses") %in% names(idx)))
  testthat::expect_false(anyNA(idx$zip_bytes))
  testthat::expect_false(anyNA(idx$n_addresses))
  testthat::expect_equal(sum(as.numeric(idx$n_addresses)), 111102875)
})

testthat::test_that("the message gives the download and the address totals (#128)", {
  cache_dir <- withr::local_tempdir()
  index <- fake_size_index(c(400000, 600000), zip_bytes = c(8e6, 12e6))

  # The first municipality is already cached, so only the second is downloaded.
  year_dir <- file.path(cache_dir, "2022")
  dir.create(year_dir)
  file.create(file.path(year_dir, cnefetools:::.cnefe_gz_name(index$zip_url[1])))

  testthat::expect_message(
    out <- check_size(index, cache = TRUE, cache_dir = cache_dir, verbose = TRUE),
    "2 municipalities \\(1 already cached\\): 12 MB to download and about 1.0 million"
  )
  testthat::expect_equal(out$n_cached, 1L)
  testthat::expect_equal(out$download_bytes, 12e6)
  testthat::expect_equal(out$n_addresses, 1e6)

  # cache = FALSE downloads everything, cached or not.
  out <- suppressMessages(check_size(index, cache = FALSE, verbose = TRUE))
  testthat::expect_equal(out$download_bytes, 20e6)
})

testthat::test_that("a single cached municipality says nothing (#128)", {
  cache_dir <- withr::local_tempdir()
  index <- fake_size_index(5000)
  year_dir <- file.path(cache_dir, "2022")
  dir.create(year_dir)
  file.create(file.path(year_dir, cnefetools:::.cnefe_gz_name(index$zip_url)))

  testthat::expect_silent(check_size(index, cache = TRUE, cache_dir = cache_dir, verbose = TRUE))
})

testthat::test_that("the warning threshold depends on where the records go (#128)", {
  index <- fake_size_index(c(2e6, 2e6))

  # 4 million addresses: too many for sf and the pure-R backend only.
  for (load in c("sf", "r")) {
    testthat::expect_warning(
      check_size(index, cache = FALSE, verbose = FALSE, load = load),
      class = "cnefetools_large_request"
    )
  }
  for (load in c("arrow", "duckdb")) {
    testthat::expect_no_warning(
      check_size(index, cache = FALSE, verbose = FALSE, load = load)
    )
  }

  big <- fake_size_index(rep(4e6, 6))
  testthat::expect_warning(
    check_size(big, cache = FALSE, verbose = FALSE, load = "arrow"),
    "6.3 GB of RAM"
  )
  testthat::expect_warning(
    check_size(big, cache = FALSE, verbose = FALSE, load = "duckdb"),
    "long time"
  )
})

testthat::test_that("a download over 1 GB is warned about on any backend (#128)", {
  index <- fake_size_index(c(1000, 1000), zip_bytes = c(6e8, 6e8))
  testthat::expect_warning(
    check_size(index, cache = FALSE, verbose = FALSE, load = "duckdb"),
    "1.2 GB will be downloaded"
  )
})

testthat::test_that("the warning shows even with verbose = FALSE, the message doesn't (#128)", {
  index <- fake_size_index(c(2e6, 2e6))
  testthat::expect_no_message(
    testthat::expect_warning(
      check_size(index, cache = FALSE, verbose = FALSE, load = "sf"),
      class = "cnefetools_large_request"
    )
  )
})

testthat::test_that("the check is skipped without size columns or known codes (#128)", {
  index <- fake_size_index(c(2e6, 2e6))
  bare <- index[, c("code_muni", "zip_url")]
  testthat::expect_null(check_size(bare, cache = FALSE, verbose = TRUE, load = "sf"))

  testthat::expect_null(testthat::with_mocked_bindings(
    cnefetools:::.cnefe_check_request_size(c(9999991L, 9999992L), year = 2022L, load = "sf"),
    .get_cnefe_index = function(year) index,
    .package = "cnefetools"
  ))
})

testthat::test_that("the neighbors note appears for an H3 grid under scope = 'geom' (#128)", {
  index <- fake_size_index(c(1000, 1000))
  testthat::expect_message(
    check_size(index, cache = FALSE, verbose = TRUE, neighbors = TRUE),
    "Neighboring municipalities"
  )
})

testthat::test_that("sizes and counts are formatted for people (#128)", {
  testthat::expect_equal(cnefetools:::.cnefe_fmt_bytes(2.46e9), "2.5 GB")
  testthat::expect_equal(cnefetools:::.cnefe_fmt_bytes(52084744), "52 MB")
  testthat::expect_equal(cnefetools:::.cnefe_fmt_bytes(226095), "less than 1 MB")
  testthat::expect_equal(cnefetools:::.cnefe_fmt_bytes(0), "nothing")
  testthat::expect_equal(cnefetools:::.cnefe_fmt_count(111102875), "111.1 million")
  testthat::expect_equal(cnefetools:::.cnefe_fmt_count(111385), "111,385")
})
