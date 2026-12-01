# Add download sizes and record counts to the internal CNEFE 2022 index (#128)
#
# This script is intended to be run manually by the package developer, from the
# package root, after data-raw/cnefe_index_2022.R (which rebuilds the index and
# would drop these columns). It is NOT executed by end users.
#
# It adds two columns to cnefe_index_2022 in R/sysdata.rda:
#
# - zip_bytes: the exact size of the municipal ZIP the package downloads, from
#   the content-length of a HEAD request on each zip_url.
# - n_addresses: the number of CNEFE records of the municipality, which is the
#   number of rows read_cnefe() returns. Counting from the municipal files would
#   mean 5,570 downloads, so the 27 state ZIPs IBGE publishes under CSV/UF/ are
#   downloaded instead (about 3.9 GB in total), one at a time, counted by
#   COD_MUNICIPIO with DuckDB and deleted before the next one.
#
# The functions use both columns to tell the user, before reading anything, how
# much will be downloaded and how many addresses will be processed.
#
# Run on 2026-11-30: all 5,570 municipalities have both values, the country
# adds up to 111,102,875 records and 2.45 GB of municipal ZIPs, and the counts
# of Salvador (1,390,897), Lauro de Freitas (111,385) and Sao Felix do Coribe
# (9,354) match nrow(read_cnefe()). The whole run took about five minutes.
#
# Needs about 7 GB of free disk in tempdir() for the unzipped CSV of Sao Paulo.

library(httr2)
library(DBI)
library(duckdb)

work <- file.path(tempdir(), "cnefe_index_sizes")
dir.create(work, showWarnings = FALSE, recursive = TRUE)

sysdata <- new.env()
load("R/sysdata.rda", envir = sysdata)
idx <- sysdata$cnefe_index_2022

# 1) Exact size of each municipal ZIP ------------------------------------------

reqs <- lapply(idx$zip_url, function(u) {
  request(u) |>
    req_method("HEAD") |>
    req_timeout(60) |>
    req_retry(max_tries = 5)
})
resps <- req_perform_parallel(reqs, on_error = "continue", max_active = 8)

zip_bytes <- vapply(resps, function(r) {
  if (inherits(r, "httr2_response")) {
    as.numeric(resp_header(r, "content-length"))
  } else {
    NA_real_
  }
}, numeric(1))

stopifnot(!anyNA(zip_bytes))

# 2) Record counts from the state ZIPs ------------------------------------------

base_uf <- "https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/UF/"
ufs <- unique(basename(dirname(idx$zip_url)))

count_state <- function(uf) {
  zip <- file.path(work, paste0(uf, ".zip"))
  exdir <- file.path(work, uf)
  on.exit(unlink(c(zip, exdir), recursive = TRUE), add = TRUE)

  message("Counting ", uf)
  req_perform(
    request(paste0(base_uf, uf, ".zip")) |> req_retry(max_tries = 5),
    path = zip
  )
  utils::unzip(zip, exdir = exdir)
  csvs <- list.files(exdir, pattern = "[.]csv$", recursive = TRUE,
                     full.names = TRUE, ignore.case = TRUE)

  con <- dbConnect(duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
  files_sql <- paste0("[", paste0("'", gsub("'", "''", csvs), "'", collapse = ", "), "]")
  dbGetQuery(con, sprintf(
    "SELECT CAST(COD_MUNICIPIO AS INTEGER) AS code_muni, count(*) AS n_addresses
     FROM read_csv(%s, delim = ';', header = true, all_varchar = true)
     GROUP BY 1",
    files_sql
  ))
}

counts <- do.call(rbind, lapply(ufs, count_state))

n_addresses <- counts$n_addresses[match(idx$code_muni, counts$code_muni)]
stopifnot(!anyNA(n_addresses))

# 3) Save, keeping the other objects in sysdata.rda -----------------------------

idx$zip_bytes <- zip_bytes
idx$n_addresses <- as.integer(n_addresses)
assign("cnefe_index_2022", idx, envir = sysdata)
save(list = ls(sysdata), envir = sysdata, file = "R/sysdata.rda", compress = "xz")

cat(
  "Saved cnefe_index_2022 with zip_bytes and n_addresses:",
  format(sum(idx$n_addresses), big.mark = ","), "records,",
  round(sum(idx$zip_bytes) / 1e9, 2), "GB\n"
)
