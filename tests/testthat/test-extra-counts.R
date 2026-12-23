# extra_counts in cnefe_counts() (#134)

all_groups <- c(
  "dwelling_type", "unnumbered", "unnamed_street", "unnumbered_unnamed_street",
  "unnumbered_no_complement", "multi_estab", "construction_use",
  "construction_units", "geocode_level"
)

# Two spots about 5 km apart. Every condition is met at least once, and the
# traps are here too: a numbered address on an unnamed street, a street whose
# name is a number, a complement with the text "0", and coded fields filled in
# for a type they don't belong to.
extra_records <- function() {
  row <- function(type, num = "10", street = "DAS FLORES", cpl = "", dw = "",
                  est = "", cons = "", use = "", geo = 1L, spot = 1L) {
    data.frame(
      COD_ESPECIE = type, LONGITUDE = c(-38.50, -38.45)[spot], LATITUDE = -12.9,
      NUM_ENDERECO = num, NOM_SEGLOGR = street, NOM_COMP_ELEM1 = cpl,
      COD_TIPO_ESPECI = dw, COD_INDICADOR_ESTAB_ENDERECO = est,
      COD_INDICADOR_CONST_ENDERECO = cons, COD_INDICADOR_FINALIDADE_CONST = use,
      NV_GEO_COORD = geo
    )
  }
  rbind(
    row(1L, dw = "101"),
    row(1L, num = "0", dw = "101", geo = 2L),
    row(1L, num = "0", cpl = "LOTE", dw = "102", geo = 3L),
    row(1L, street = "SEM DENOMINACAO", dw = "103", geo = 4L),
    row(1L, num = "0", street = "SEM DENOMINACAO 2", dw = "104", geo = 5L),
    row(1L, num = "0", cpl = "LOTE", street = "31", dw = "101", spot = 2L),
    row(2L, dw = "104", est = "1"),
    row(3L, est = "1"),
    row(4L, est = "2"),
    row(5L, est = "3"),
    row(6L, est = "4", num = "0", street = "SEM DENOMINACAO"),
    row(6L, est = "", spot = 2L),
    row(8L, est = "1", use = "1"),
    row(7L, cons = "1", use = "1"),
    row(7L, cons = "2", use = "2"),
    row(7L, cons = "3", use = "3"),
    row(7L, cons = "4", use = "4", num = "0"),
    row(7L, geo = 6L, spot = 2L)
  )
}

write_extra_gz <- function(df = extra_records()) {
  path <- tempfile(fileext = ".csv.gz")
  con <- gzfile(path, "wt")
  on.exit(close(con), add = TRUE)
  utils::write.table(df, con, sep = ";", row.names = FALSE, quote = FALSE, na = "")
  path
}

run_extra <- function(backend, mode, extra_counts, path = write_extra_gz()) {
  spots <- data.frame(lon = c(-38.50, -38.45), lat = -12.9)
  args <- list(
    2929057L,
    backend = backend, verbose = FALSE, extra_counts = extra_counts
  )
  if (mode == "polygon") {
    square <- function(x) {
      sf::st_polygon(list(cbind(
        x + c(-1, 1, 1, -1, -1) * 0.01, -12.9 + c(-1, -1, 1, 1, -1) * 0.01
      )))
    }
    # The third polygon has no address
    args$polygon <- sf::st_sf(
      zone = 1:3,
      geometry = sf::st_sfc(square(-38.50), square(-38.45), square(-38.40), crs = 4326)
    )
  }
  ids <- as.character(h3jsr::point_to_cell(spots, res = 9L, simple = TRUE))
  grid <- build_h3_grid(h3_resolution = 9L, id_hex = ids)

  out <- testthat::with_mocked_bindings(
    suppressMessages(suppressWarnings(do.call(cnefe_counts, args))),
    .cnefe_ensure_zip = function(...) {
      list(zip_path = path, cleanup_zip = FALSE, url = "fixture")
    },
    build_h3_grid = function(...) grid,
    .package = "cnefetools"
  )
  # Same row order in both modes: the first spot comes first
  if (mode == "h3") out <- out[match(ids, out$id_hex), ]
  out
}

skip_unless_extra <- function(backend, mode) {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("h3jsr")
  if (backend == "duckdb") {
    testthat::skip_on_cran()
    skip_unless_duckdb_extensions(if (mode == "polygon") "spatial" else "h3")
    if (mode == "polygon") testthat::skip_if_not_installed("duckspatial")
  }
}

for (backend in c("r", "duckdb")) {
  for (mode in c("h3", "polygon")) {
    testthat::test_that(sprintf("extra counts are right (%s, %s) (#134)", backend, mode), {
      skip_unless_extra(backend, mode)
      out <- sf::st_drop_geometry(run_extra(backend, mode, all_groups))
      at <- function(col) out[[col]][1:2]

      testthat::expect_identical(at("dw_house"), c(2L, 1L))
      testthat::expect_identical(at("dw_house_condo"), c(1L, 0L))
      testthat::expect_identical(at("dw_apart"), c(1L, 0L))
      # The collective household also has code 104 and stays out
      testthat::expect_identical(at("dw_other"), c(1L, 0L))

      testthat::expect_identical(at("no_num1"), c(3L, 1L))
      testthat::expect_identical(at("no_num6"), c(1L, 0L))
      testthat::expect_identical(at("no_num7"), c(1L, 0L))
      testthat::expect_identical(at("no_name1"), c(2L, 0L))
      testthat::expect_identical(at("no_name6"), c(1L, 0L))
      testthat::expect_identical(at("no_numnam1"), c(1L, 0L))
      testthat::expect_identical(at("no_numcpl1"), c(2L, 0L))

      testthat::expect_identical(at("est_single"), c(2L, 0L))
      testthat::expect_identical(at("est_2to10"), c(1L, 0L))
      testthat::expect_identical(at("est_over10"), c(1L, 0L))
      testthat::expect_identical(at("est_unk"), c(1L, 0L))
      testthat::expect_identical(at("est_miss"), c(0L, 1L))

      # The religious establishment with a construction code stays out
      testthat::expect_identical(at("constr_resid"), c(1L, 0L))
      testthat::expect_identical(at("constr_use_miss"), c(0L, 1L))
      testthat::expect_identical(at("constr_units_over10"), c(1L, 0L))
      testthat::expect_identical(at("constr_units_miss"), c(0L, 1L))

      testthat::expect_identical(at("geo_level5"), c(1L, 0L))
      testthat::expect_identical(at("geo_level6"), c(0L, 1L))

      # Groups that split a total add up to it, in every unit
      total <- function(cols) unname(rowSums(out[cols]))
      addr <- paste0("addr_type", 1:8)
      col <- function(pattern) grep(pattern, names(out), value = TRUE)
      testthat::expect_equal(total(col("^dw_")), out$addr_type1)
      testthat::expect_equal(total(col("^est_")), total(addr[c(3:6, 8)]))
      testthat::expect_equal(total(col("^constr_units_")), out$addr_type7)
      testthat::expect_equal(
        total(setdiff(col("^constr_"), col("^constr_units_"))), out$addr_type7
      )
      testthat::expect_equal(total(col("^geo_level")), total(addr))

      # Subsets never exceed the groups they come from
      for (k in 1:8) {
        v <- function(prefix) out[[paste0(prefix, k)]]
        testthat::expect_true(all(v("no_numnam") <= pmin(v("no_num"), v("no_name"))))
        testthat::expect_true(all(v("no_numcpl") <= v("no_num")))
      }

      # A polygon without addresses gets zeros, not NA
      testthat::expect_false(anyNA(out))
    })
  }
}


testthat::test_that("extra_counts only adds columns, in the order requested (#134)", {
  skip_unless_extra("r", "h3")
  plain <- sf::st_drop_geometry(run_extra("r", "h3", NULL))
  extra <- sf::st_drop_geometry(run_extra("r", "h3", c("unnumbered", "dwelling_type", "unnumbered")))

  testthat::expect_identical(names(plain), c("id_hex", paste0("addr_type", 1:8)))
  testthat::expect_identical(as.list(extra[names(plain)]), as.list(plain))
  testthat::expect_identical(
    setdiff(names(extra), names(plain)),
    c(paste0("no_num", 1:8), "dw_house", "dw_house_condo", "dw_apart", "dw_other")
  )
})


testthat::test_that("extra counts of several municipalities are summed (#134)", {
  skip_unless_extra("r", "polygon")
  spec <- .resolve_extra_counts("unnumbered")
  piece <- list(
    counts = dplyr::tibble(.poly_row_id = 1L, COD_ESPECIE = 1L, n = 5L, no_num = 2L),
    total_points = 5L, points_matched = 5L, points_outside = 0L, points_multi = 0L
  )
  both <- .combine_poly_joins(list(piece, piece))
  testthat::expect_identical(both$counts$n, 10L)
  testthat::expect_identical(both$counts$no_num, 4L)
})


testthat::test_that("extra_counts is validated before anything is read (#134)", {
  testthat::expect_error(cnefe_counts(2929057, extra_counts = "numbers"), "Unknown value")
  testthat::expect_error(cnefe_counts(2929057, extra_counts = TRUE), "character vector")
  testthat::expect_error(cnefe_counts(2929057, extra_counts = character(0)), "character vector")

  poly <- sf::st_sf(
    no_num1 = 1L,
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 0)))), crs = 4326
    )
  )
  testthat::expect_error(
    cnefe_counts(2929057, polygon = poly, extra_counts = "unnumbered"),
    "already has"
  )
  # The same polygons are fine for other groups
  testthat::expect_type(.resolve_extra_counts("dwelling_type", poly), "list")
})
