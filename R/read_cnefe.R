#' Read CNEFE data for one or more municipalities
#'
#' @description
#' Downloads and reads the CNEFE CSV file for one or more
#' IBGE municipality codes, using the official IBGE FTP structure. The function
#' relies on an internal index linking municipality codes to the corresponding
#' ZIP URLs. Data are returned either as an Arrow [Table][arrow::Table]
#' (default) or as an [sf][sf::st_as_sf] object with SIRGAS 2000 coordinates.
#'
#' @details
#'
#' When `output = "arrow"` (default), the function does not perform any spatial
#' conversion and simply returns the Arrow table. When `output = "sf"`, the
#' function converts the result to an [sf][sf::st_as_sf] point object using the
#' `LONGITUDE` and `LATITUDE` columns, with CRS EPSG:4674 (SIRGAS 2000),
#' keeping these columns in the final object (`remove = FALSE`).
#'
#' When `code_muni` has several codes, each municipality is read on its own and
#' the results are stacked into one table, in the order the codes were given.
#' The `COD_MUNICIPIO` column tells the municipalities apart. A column that
#' comes out with different types in different municipalities (for example,
#' one left empty in a small municipality) is converted to a type that fits
#' all of them before stacking.
#'
#' @section Caching:
#' When `cache = TRUE` (the default), each municipality is downloaded once and
#' kept as a gzipped CSV, so later calls, in this session or any other, reuse
#' it instead of downloading again. The cache folder is `cache_dir` when given,
#' otherwise the `CNEFETOOLS_CACHE_DIR` environment variable when set,
#' otherwise [tools::R_user_dir()] with `which = "cache"`.
#'
#' When `cache = FALSE`, the files are stored in a temporary location and
#' removed when the function exits.
#'
#' The cache is meant to be cleared (see [clear_cache_muni()]). For a copy
#' that stays put, use [cnefe_export()]. The "Cache and exported copies"
#' article on the package website covers both.
#'
#' @section Large requests:
#' Before downloading anything, the function looks up the size of each
#' municipality's file and its number of addresses in an internal table. With
#' `verbose = TRUE`, it reports how much will be downloaded and how many
#' addresses will be read. The whole table is held in memory, so a warning of
#' class `cnefetools_large_request`, shown even with `verbose = FALSE`, flags a
#' call that reads more than 10 million addresses with `output = "arrow"` (about
#' 2.6 GB of RAM), more than 3 million with `output = "sf"` (about 2 GB), or
#' that downloads more than 1 GB. The call still runs. To silence the warning,
#' wrap the call in `suppressWarnings(classes = "cnefetools_large_request")`.
#'
#' @param code_muni Integer. One or more seven-digit IBGE municipality codes.
#'   Repeated codes are read only once. Omit it when reading a local file
#'   through `file`.
#' @param year Integer. The CNEFE data year. Currently only 2022 is supported.
#'   Defaults to 2022.
#' @param verbose Logical; if `TRUE`, print informative messages about
#'   download, extraction, and reading steps.
#' @param cache Logical; if `TRUE`, keep the downloaded data as a gzipped CSV
#'   in the cache folder (see `cache_dir`). If `FALSE`, a temporary file is
#'   used and removed after reading.
#' @param cache_dir Character. Directory to use for cached downloads. If `NULL`
#'   (default), the `CNEFETOOLS_CACHE_DIR` environment variable is used when it
#'   is set, otherwise [tools::R_user_dir()] with `which = "cache"`. Use this to
#'   point large downloads at a secondary drive or a shared volume.
#' @param file Character. Path to a CNEFE file already on disk, read instead of
#'   downloading. Accepts `.zip` as published by IBGE, `.csv`, `.csv.gz` and
#'   `.parquet`, which is what [cnefe_export()] writes. Mutually exclusive with
#'   `code_muni`, and it makes the function independent of the IBGE server.
#' @param output Character. Output format. `"arrow"` (default) returns an
#'   [arrow::Table], whereas `"sf"` returns an [sf][sf::st_as_sf] point object
#'   with coordinates built from `LONGITUDE` / `LATITUDE` in CRS 4674.
#'
#' @return
#' If `output = "arrow"`, an [arrow::Table] containing all CNEFE records for
#' the given municipalities.
#'
#' If `output = "sf"`, an [sf][sf::st_as_sf] object with point geometry in
#' EPSG:4674 (SIRGAS 2000), using the `LONGITUDE` and `LATITUDE` columns.
#'
#' @seealso [cnefe_export()] to write a municipality to a persistent, optimized
#'   file that this function can read back through `file`.
#'
#' @examples
#' \donttest{
#' # Read CNEFE data as an Arrow table
#' cnefe <- read_cnefe(code_muni = 2929057, cache = FALSE)
#'
#' # Read a local file instead, with no network access. overwrite = TRUE because
#' # cnefe_export() refuses to clobber an existing export by default.
#' path <- cnefe_export(2929057, path = tempdir(), cache = FALSE, overwrite = TRUE)
#' cnefe_local <- read_cnefe(file = path)
#'
#' # Read as an sf spatial object
#' cnefe_sf <- read_cnefe(code_muni = 2929057, output = "sf", cache = FALSE)
#'
#' # Read two municipalities into one table
#' cnefe_two <- read_cnefe(code_muni = c(2929057, 2919207), cache = FALSE)
#' }
#'
#' @export
read_cnefe <- function(
  code_muni = NULL,
  year = 2022,
  verbose = TRUE,
  cache = TRUE,
  cache_dir = NULL,
  output = c("arrow", "sf"),
  file = NULL
) {
  output <- match.arg(output)

  if (is.null(file) && is.null(code_muni)) {
    cli::cli_abort(c(
      "Supply either {.arg code_muni} or {.arg file}.",
      "i" = "{.arg code_muni} downloads from IBGE, {.arg file} reads a local file."
    ))
  }
  if (!is.null(file) && !is.null(code_muni)) {
    cli::cli_abort(
      "Supply {.arg code_muni} or {.arg file}, not both."
    )
  }

  # Local ingestion path: retrieval is skipped entirely (R2.7, R1.11).
  if (!is.null(file)) {
    tab <- .cnefe_read_local(file, verbose = verbose)

    if (verbose) {
      cli::cli_progress_done()
      cli::cli_alert_success("Read {.val {nrow(tab)}} records from {.file {basename(file)}}")
    }

    return(.cnefe_finalise_output(tab, output = output, verbose = verbose))
  }

  code_muni <- .normalize_code_munis(code_muni)
  year <- .validate_year(year)

  # Totals before anything is downloaded or read, with a warning when the call
  # is large (#128)
  .cnefe_check_request_size(
    code_muni,
    year = year,
    cache = cache,
    cache_dir = cache_dir,
    verbose = verbose,
    load = output,
    neighbors = FALSE
  )

  # Get the appropriate index for the requested year
  cnefe_index <- .get_cnefe_index(year)

  if (verbose) {
    cli::cli_alert_info("Processing municipality code{cli::qty(length(code_muni))}{?s} {.val {code_muni}}")
  }

  # Retrieve every file first (cached or temporary). Each uncached file gets
  # its cleanup registered on this frame as soon as it exists, so a failure on
  # a later municipality still removes the earlier ones.
  zip_infos <- .cnefe_ensure_zips(
    code_munis = code_muni,
    index = cnefe_index,
    cache = cache,
    cache_dir = cache_dir,
    year = year,
    verbose = verbose,
    retry_timeouts = c(300L, 600L, 1800L),
    envir = environment()
  )

  # The cache holds a gzipped CSV, which is read directly. A path written by an
  # older version of the package may still be a ZIP, and .cnefe_read_local()
  # handles both.
  tabs <- lapply(zip_infos, function(info) {
    .cnefe_read_local(info$zip_path, verbose = verbose)
  })
  tab <- .cnefe_bind_tables(tabs)

  if (verbose) {
    cli::cli_progress_done()
    cli::cli_alert_success("Read {.val {nrow(tab)}} records from CNEFE")
  }

  return(.cnefe_finalise_output(tab, output = output, verbose = verbose))
}


#' Stack the CNEFE tables of several municipalities
#'
#' Each file is read on its own, so Arrow infers the column types per
#' municipality, and they don't always agree: a column that is empty in a small
#' municipality comes out as `null` while it is `string` elsewhere (#126). Each
#' column with more than one type is cast to a type that fits all of them
#' (see [.cnefe_common_type()]) before the tables are concatenated.
#'
#' @param tabs List of Arrow tables, one per municipality.
#'
#' @return One Arrow table. A single table is returned untouched.
#'
#' @keywords internal
#' @noRd
.cnefe_bind_tables <- function(tabs) {
  if (length(tabs) == 1L) {
    return(tabs[[1L]])
  }

  cols <- tabs[[1L]]$schema$names
  same_cols <- vapply(tabs, function(t) identical(t$schema$names, cols), logical(1))
  if (!all(same_cols)) {
    cli::cli_abort(c(
      "The CNEFE files of these municipalities don't have the same columns.",
      "i" = "Read them one at a time to see where they differ."
    ))
  }

  for (col in cols) {
    types <- lapply(tabs, function(t) t$schema$GetFieldByName(col)$type)
    target <- .cnefe_common_type(types)
    for (i in seq_along(tabs)) {
      if (!types[[i]]$Equals(target)) {
        tabs[[i]][[col]] <- tabs[[i]][[col]]$cast(target)
      }
    }
  }

  do.call(arrow::concat_tables, tabs)
}


#' A column type that fits every municipality
#'
#' `null` (a column with no values) gives way to any other type. Among the rest,
#' integers widen to `int64`, a mix of integers and doubles becomes `double`,
#' and anything else falls back to `string`, which every type can be cast to.
#'
#' @param types List of Arrow data types, one per table.
#'
#' @return An Arrow data type.
#'
#' @keywords internal
#' @noRd
.cnefe_common_type <- function(types) {
  ids <- vapply(types, function(x) x$ToString(), character(1))
  kept <- unique(ids[ids != "null"])

  if (length(kept) == 0L) {
    return(types[[1L]])
  }
  if (length(kept) == 1L) {
    return(types[[match(kept, ids)]])
  }

  ints <- c("int8", "int16", "int32", "int64", "uint8", "uint16", "uint32")
  if (all(kept %in% ints)) {
    return(arrow::int64())
  }
  if (all(kept %in% c(ints, "float", "double"))) {
    return(arrow::float64())
  }
  arrow::utf8()
}


#' Turn a CNEFE Arrow table into the requested output
#'
#' Shared by the download path and the local-file path added for R1.11 and
#' R2.7, so both return exactly the same object for the same data.
#'
#' @keywords internal
#' @noRd
.cnefe_finalise_output <- function(tab, output, verbose) {
  if (identical(output, "arrow")) {
    return(tab)
  }

  rlang::check_installed(
    "sf",
    reason = "to use `output = \"sf\"` in `read_cnefe()`."
  )

  if (verbose) {
    cli::cli_progress_step("Converting to {.pkg sf} object")
  }

  # Materialised on purpose: output = "sf" asks for every column as an sf
  # object, so there is nothing to push down (unlike the aggregation backends
  # in #80 R1.10, which keep three columns out of 34).
  df <- as.data.frame(tab)

  if (!all(c("LONGITUDE", "LATITUDE") %in% names(df))) {
    cli::cli_abort(c(
      "Columns {.field LONGITUDE} and {.field LATITUDE} not found in CNEFE data.",
      "i" = "Cannot build {.cls sf} object without coordinates."
    ))
  }

  df$LONGITUDE <- as.numeric(df$LONGITUDE)
  df$LATITUDE <- as.numeric(df$LATITUDE)

  n_before <- nrow(df)
  df <- df[!is.na(df$LONGITUDE) & !is.na(df$LATITUDE), , drop = FALSE]
  n_dropped <- n_before - nrow(df)

  if (n_dropped > 0L && isTRUE(verbose)) {
    pct <- if (n_before > 0L) 100 * n_dropped / n_before else 0
    cli::cli_alert_warning(
      "Dropped {.strong {n_dropped}} of {.strong {n_before}} rows ({.strong {sprintf('%.2f%%', pct)}}) with missing coordinates."
    )
  }

  if (nrow(df) == 0L) {
    cli::cli_abort(c(
      "No rows with valid coordinates were found.",
      "i" = "All {.field LONGITUDE} and {.field LATITUDE} values are {.val NA}."
    ))
  }

  out <- sf::st_as_sf(
    df,
    coords = c("LONGITUDE", "LATITUDE"),
    crs = 4674,
    remove = FALSE
  )

  if (verbose) {
    cli::cli_progress_done()
    cli::cli_alert_success("Created {.cls sf} object with {.val {nrow(out)}} points (CRS: EPSG:4674)")
  }

  out
}
