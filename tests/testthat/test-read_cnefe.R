testthat::test_that(".normalize_code_muni validates inputs", {
  testthat::expect_error(
    cnefetools:::.normalize_code_muni(c(2927408, 2919207)),
    "single value"
  )

  testthat::expect_error(
    cnefetools:::.normalize_code_muni("abcdefg"),
    "valid 7-digit IBGE code"
  )

  testthat::expect_error(
    cnefetools:::.normalize_code_muni("123"),
    "valid 7-digit IBGE code"
  )

  testthat::expect_equal(
    cnefetools:::.normalize_code_muni("2927408"),
    2927408L
  )

  testthat::expect_equal(
    cnefetools:::.normalize_code_muni(2927408),
    2927408L
  )
})

testthat::test_that("read_cnefe reads from internal ZIP fixture (offline) as Arrow table", {
  testthat::skip_if_not_installed("arrow")

  code_muni <- 2927408L

  tab <- testthat::with_mocked_bindings(
    cnefetools::read_cnefe(
      code_muni,
      verbose = FALSE,
      cache = TRUE,
      output = "arrow"
    ),
    .cnefe_ensure_zip = mock_ensure_zip_fixture,
    .package = "cnefetools"
  )

  testthat::expect_s3_class(tab, "Table")
  testthat::expect_true(all(
    c("LONGITUDE", "LATITUDE", "COD_ESPECIE") %in% names(tab)
  ))
})

testthat::test_that("read_cnefe reads from internal ZIP fixture (offline) as sf", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("sf")

  code_muni <- 2927408L

  sfobj <- testthat::with_mocked_bindings(
    cnefetools::read_cnefe(
      code_muni,
      verbose = FALSE,
      cache = TRUE,
      output = "sf"
    ),
    .cnefe_ensure_zip = mock_ensure_zip_fixture,
    .package = "cnefetools"
  )

  testthat::expect_s3_class(sfobj, "sf")
  testthat::expect_true(sf::st_is_longlat(sfobj))
  testthat::expect_true("geometry" %in% names(sfobj))
})

testthat::test_that("read_cnefe stacks several municipalities into one table (#126)", {
  testthat::skip_if_not_installed("arrow")

  one <- testthat::with_mocked_bindings(
    cnefetools::read_cnefe(2927408L, verbose = FALSE),
    .cnefe_ensure_zip = mock_ensure_zip_fixture,
    .package = "cnefetools"
  )

  calls <- 0L
  count_calls <- function(...) {
    calls <<- calls + 1L
    mock_ensure_zip_fixture(...)
  }

  # The repeated code is read once, so two files come in, not three.
  two <- testthat::with_mocked_bindings(
    cnefetools::read_cnefe(c(2927408L, 2919207L, 2927408L), verbose = FALSE),
    .cnefe_ensure_zip = count_calls,
    .package = "cnefetools"
  )

  testthat::expect_equal(calls, 2L)
  testthat::expect_s3_class(two, "Table")
  testthat::expect_equal(nrow(two), 2L * nrow(one))
  testthat::expect_identical(names(two), names(one))
})

testthat::test_that("read_cnefe returns one sf object for several municipalities (#126)", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("sf")

  sfobj <- testthat::with_mocked_bindings(
    cnefetools::read_cnefe(
      c(2927408L, 2919207L),
      verbose = FALSE,
      output = "sf"
    ),
    .cnefe_ensure_zip = mock_ensure_zip_fixture,
    .package = "cnefetools"
  )

  testthat::expect_s3_class(sfobj, "sf")
  testthat::expect_equal(sf::st_crs(sfobj)$epsg, 4674L)
})

testthat::test_that("read_cnefe rejects an invalid code among several (#126)", {
  testthat::expect_error(
    cnefetools::read_cnefe(c(2927408L, 123L), verbose = FALSE),
    "valid 7-digit IBGE code"
  )
})

testthat::test_that(".cnefe_bind_tables() reconciles column types (#126)", {
  testthat::skip_if_not_installed("arrow")

  # An all-empty column is read as null in a small municipality and as string
  # in a larger one.
  a <- arrow::arrow_table(
    id = arrow::Array$create(1:2, type = arrow::int64()),
    comp = arrow::Array$create(c("BLOCO", "APTO"), type = arrow::utf8()),
    num = arrow::Array$create(c(10L, 20L), type = arrow::int64()),
    val = arrow::Array$create(c(1L, 2L), type = arrow::int64())
  )
  b <- arrow::arrow_table(
    id = arrow::Array$create(3L, type = arrow::int64()),
    comp = arrow::Array$create(NA, type = arrow::null()),
    num = arrow::Array$create(1.5, type = arrow::float64()),
    val = arrow::Array$create("S/N", type = arrow::utf8())
  )

  out <- cnefetools:::.cnefe_bind_tables(list(a, b))
  types <- vapply(out$schema$fields, function(f) f$type$ToString(), character(1))

  testthat::expect_equal(nrow(out), 3L)
  testthat::expect_equal(
    types,
    c(id = "int64", comp = "string", num = "double", val = "string")[names(out)],
    ignore_attr = TRUE
  )
  df <- as.data.frame(out)
  testthat::expect_equal(df$comp, c("BLOCO", "APTO", NA))
  testthat::expect_equal(df$val, c("1", "2", "S/N"))

  # A single table is returned as it is.
  testthat::expect_identical(cnefetools:::.cnefe_bind_tables(list(a)), a)

  # Different columns are an error, not a silent mismatch.
  testthat::expect_error(
    cnefetools:::.cnefe_bind_tables(list(a, b[, c("id", "comp")])),
    "same columns"
  )
})
