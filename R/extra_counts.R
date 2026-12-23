# Extra counts for cnefe_counts() (#134).
#
# Every extra column is the number of addresses in a spatial unit that meet one
# condition. The conditions live in a single table, .extra_counts_spec(), read
# by both backends, so a rule cannot differ between them. Each row of the
# table is one condition, written once in SQL and once in R.


#' Table of the conditions behind `extra_counts`
#'
#' One element per condition, named after the output column. With `by_type`,
#' the name is a prefix and the condition gives eight columns, one per address
#' type (`no_num1` to `no_num8`). `group` is the value of `extra_counts` that
#' asks for it, `cols` lists the CNEFE fields the condition reads, `sql` is the
#' DuckDB expression and `r` is a function of the data frame of addresses.
#'
#' A code outside the IBGE dictionary counts as missing in the groups that have
#' a `_miss` column, so these groups always add up to their `addr_type` columns.
#'
#' @keywords internal
#' @noRd
.extra_counts_spec <- function() {
  # One condition per code of a coded field, restricted to some address types.
  # `miss` names the column of the addresses without a valid code.
  coded <- function(group, field, codes, types, miss = NULL) {
    type_sql <- if (is.null(types)) {
      "TRUE"
    } else {
      sprintf("COD_ESPECIE IN (%s)", paste(types, collapse = ", "))
    }
    type_r <- function(df) is.null(types) | df$COD_ESPECIE %in% types
    value_r <- function(df) suppressWarnings(as.integer(df[[field]]))

    out <- lapply(codes, function(code) {
      list(
        group = group, by_type = FALSE, cols = field,
        sql = sprintf("%s AND try_cast(%s AS INTEGER) = %d", type_sql, field, code),
        r = function(df) type_r(df) & value_r(df) %in% code
      )
    })
    if (!is.null(miss)) {
      valid <- unname(codes)
      out[[miss]] <- list(
        group = group, by_type = FALSE, cols = field,
        sql = sprintf(
          "%s AND coalesce(try_cast(%s AS INTEGER), -1) NOT IN (%s)",
          type_sql, field, paste(valid, collapse = ", ")
        ),
        r = function(df) type_r(df) & !value_r(df) %in% valid
      )
    }
    out
  }

  by_type <- function(group, cols, sql, r) {
    list(group = group, by_type = TRUE, cols = cols, sql = sql, r = r)
  }

  no_num_sql <- "coalesce(try_cast(NUM_ENDERECO AS BIGINT) = 0, FALSE)"
  no_name_sql <- "coalesce(contains(NOM_SEGLOGR, 'SEM DENOMINACAO'), FALSE)"
  no_cpl_sql <- "coalesce(trim(NOM_COMP_ELEM1), '') = ''"

  no_num_r <- function(df) {
    suppressWarnings(as.numeric(df$NUM_ENDERECO)) %in% 0
  }
  no_name_r <- function(df) {
    grepl("SEM DENOMINACAO", df$NOM_SEGLOGR, fixed = TRUE)
  }
  no_cpl_r <- function(df) {
    is.na(df$NOM_COMP_ELEM1) | !nzchar(trimws(df$NOM_COMP_ELEM1))
  }

  c(
    coded(
      "dwelling_type", "COD_TIPO_ESPECI",
      c(dw_house = 101L, dw_house_condo = 102L, dw_apart = 103L, dw_other = 104L),
      types = 1L
    ),
    list(
      no_num = by_type("unnumbered", "NUM_ENDERECO", no_num_sql, no_num_r),
      no_name = by_type("unnamed_street", "NOM_SEGLOGR", no_name_sql, no_name_r),
      no_numnam = by_type(
        "unnumbered_unnamed_street", c("NUM_ENDERECO", "NOM_SEGLOGR"),
        paste(no_num_sql, "AND", no_name_sql),
        function(df) no_num_r(df) & no_name_r(df)
      ),
      no_numcpl = by_type(
        "unnumbered_no_complement", c("NUM_ENDERECO", "NOM_COMP_ELEM1"),
        paste(no_num_sql, "AND", no_cpl_sql),
        function(df) no_num_r(df) & no_cpl_r(df)
      )
    ),
    coded(
      "multi_estab", "COD_INDICADOR_ESTAB_ENDERECO",
      c(est_single = 1L, est_2to10 = 2L, est_over10 = 3L, est_unk = 4L),
      types = c(3L, 4L, 5L, 6L, 8L), miss = "est_miss"
    ),
    coded(
      "construction_use", "COD_INDICADOR_FINALIDADE_CONST",
      c(constr_resid = 1L, constr_nonres = 2L, constr_mixed = 3L, constr_undet = 4L),
      types = 7L, miss = "constr_use_miss"
    ),
    coded(
      "construction_units", "COD_INDICADOR_CONST_ENDERECO",
      c(
        constr_units_single = 1L, constr_units_2to10 = 2L,
        constr_units_over10 = 3L, constr_units_unk = 4L
      ),
      types = 7L, miss = "constr_units_miss"
    ),
    coded(
      "geocode_level", "NV_GEO_COORD",
      stats::setNames(1:6, paste0("geo_level", 1:6)),
      types = NULL
    )
  )
}


#' Validate `extra_counts` and pick the conditions it asks for
#'
#' @param extra_counts `NULL` or a character vector of group names.
#' @param polygon The user polygons, or `NULL`. A column of theirs with the
#'   name of an extra column stops the call, instead of being renamed by the
#'   join.
#'
#' @return `NULL` when there is nothing to add, otherwise the matching elements
#'   of `.extra_counts_spec()`, in the order the groups were given.
#'
#' @keywords internal
#' @noRd
.resolve_extra_counts <- function(extra_counts, polygon = NULL) {
  if (is.null(extra_counts)) {
    return(NULL)
  }

  spec <- .extra_counts_spec()
  spec_groups <- vapply(spec, function(x) x$group, character(1))
  groups <- unique(unname(spec_groups))

  if (!is.character(extra_counts) || length(extra_counts) == 0L) {
    cli::cli_abort(c(
      "{.arg extra_counts} must be {.code NULL} or a character vector.",
      "i" = "Available values: {.val {groups}}"
    ))
  }
  unknown <- setdiff(extra_counts, groups)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "Unknown value{?s} in {.arg extra_counts}: {.val {unknown}}",
      "i" = "Available values: {.val {groups}}"
    ))
  }

  spec <- unlist(
    lapply(unique(extra_counts), function(g) spec[spec_groups == g]),
    recursive = FALSE
  )

  clash <- intersect(.extra_counts_columns(spec), names(polygon))
  if (length(clash) > 0L) {
    cli::cli_abort(c(
      "{.arg polygon} already has {cli::qty(clash)}column{?s} named {.field {clash}}.",
      "i" = "Rename or drop {cli::qty(clash)}{?it/them} before asking for these counts."
    ))
  }

  spec
}


#' Output columns of a set of conditions, in order
#' @keywords internal
#' @noRd
.extra_counts_columns <- function(spec) {
  unlist(lapply(names(spec), function(nm) {
    if (spec[[nm]]$by_type) paste0(nm, 1:8) else nm
  }))
}


#' CNEFE fields that a set of conditions reads
#' @keywords internal
#' @noRd
.extra_counts_fields <- function(spec) {
  unique(unlist(lapply(spec, function(x) x$cols), use.names = FALSE))
}


#' SQL fragments that sum each condition within a GROUP BY
#'
#' @return A string starting with a comma, or `""` without conditions.
#' @keywords internal
#' @noRd
.extra_counts_sum_sql <- function(spec) {
  if (is.null(spec)) {
    return("")
  }
  paste0(
    ",\n          COUNT(*) FILTER (WHERE ", names(spec), ")::BIGINT AS ", names(spec),
    collapse = ""
  )
}


#' Address points of one file for the R backend
#'
#' The verbs are pushed down to the Arrow table and collected last (#80 R1.10).
#' as.data.frame() first would materialize all 34 columns as an R data frame
#' before the few that matter are kept. Measured on Fortaleza, 1.19M rows: peak
#' memory falls from 108.4 MB to 68.3 MB. The fields behind the extra counts
#' are replaced by one logical column per condition as soon as they are read.
#'
#' @keywords internal
#' @noRd
.cnefe_counts_points_r <- function(zip_path, spec = NULL) {
  tab <- read_cnefe(
    file = zip_path,
    output = "arrow",
    verbose = FALSE
  )
  fields <- .extra_counts_fields(spec)

  df <- tab |>
    dplyr::select(dplyr::all_of(c("LONGITUDE", "LATITUDE", "COD_ESPECIE", fields))) |>
    dplyr::mutate(
      LONGITUDE = as.numeric(.data$LONGITUDE),
      LATITUDE = as.numeric(.data$LATITUDE),
      COD_ESPECIE = as.integer(.data$COD_ESPECIE)
    ) |>
    dplyr::filter(
      !is.na(.data$LONGITUDE),
      !is.na(.data$LATITUDE),
      !is.na(.data$COD_ESPECIE),
      .data$COD_ESPECIE %in% 1L:8L
    ) |>
    dplyr::collect()

  if (!is.null(spec)) {
    flags <- lapply(spec, function(x) x$r(df))
    df <- df[c("LONGITUDE", "LATITUDE", "COD_ESPECIE")]
    df[names(flags)] <- flags
  }
  df
}


#' Counts per spatial unit and address type for the R backend
#'
#' @param df Data frame with the unit id, `COD_ESPECIE` and the conditions.
#' @param id Name of the column with the unit id.
#'
#' @return One row per unit and type, with `n` and one sum per condition.
#' @keywords internal
#' @noRd
.count_by_unit_r <- function(df, id, spec = NULL) {
  df |>
    dplyr::group_by(.data[[id]], .data$COD_ESPECIE) |>
    dplyr::summarise(
      n = dplyr::n(),
      dplyr::across(dplyr::all_of(names(spec)), ~ sum(.x)),
      .groups = "drop"
    ) |>
    dplyr::mutate(COD_ESPECIE = as.integer(.data$COD_ESPECIE))
}


#' Add the extra columns to the output of cnefe_counts()
#'
#' @param out The output `sf` object, one row per unit.
#' @param counts_long Counts per unit and address type, with one column per
#'   condition.
#' @param id Name of the column with the unit id, present in both.
#' @param spec Conditions from `.resolve_extra_counts()`. `NULL` returns `out`
#'   untouched.
#'
#' @keywords internal
#' @noRd
.add_extra_counts <- function(out, counts_long, id, spec) {
  if (is.null(spec)) {
    return(out)
  }

  # A sum per unit, with the address type in the row index for the conditions
  # that are split by type. Units without addresses stay at 0.
  row <- match(counts_long[[id]], out[[id]])
  keep <- !is.na(row)
  type <- counts_long$COD_ESPECIE

  cols <- list()
  for (nm in names(spec)) {
    value <- counts_long[[nm]] %||% rep(0L, nrow(counts_long))
    value[is.na(value)] <- 0L
    add <- function(use) {
      total <- integer(nrow(out))
      sums <- rowsum(as.numeric(value[use]), row[use])
      total[as.integer(rownames(sums))] <- as.integer(sums[, 1L])
      total
    }
    if (spec[[nm]]$by_type) {
      for (k in 1:8) cols[[paste0(nm, k)]] <- add(keep & type == k)
    } else {
      cols[[nm]] <- add(keep)
    }
  }

  extra <- dplyr::as_tibble(cols)
  extra[[id]] <- out[[id]]
  dplyr::left_join(out, extra, by = id)
}
