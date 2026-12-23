# Changelog

## cnefetools (development version)

### New features

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  gains `extra_counts`, which adds counts by dwelling type, address
  problems (no number, no street name, no complement), number of
  establishments at the address, use and size of buildings under
  construction, and geocoding level. The default output doesn’t change
  ([\#134](https://github.com/pedreirajr/cnefetools/issues/134)).

### Documentation

- The docs of
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  now explain that CNEFE lists dwellings one per unit, while a single
  record can stand for several establishments
  ([\#133](https://github.com/pedreirajr/cnefetools/issues/133)).

## cnefetools 0.4.0

CRAN release: 2026-12-01

### Breaking changes

- The new `scope` argument (and `p_target` in
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md))
  sits before `verbose`, `cache`, `cache_dir` and `backend` in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  and before `cache`, `cache_dir` and `verbose` in
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md).
  Calls that pass any of those arguments by position must now name them.
  Calls that name them, as in the documentation, are unaffected
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- Municipal boundaries are now read at full resolution instead of the
  simplified `geobr` boundaries, so H3 grids built from `code_muni` can
  differ from those of 0.3.0 by a few cells along the border. Lauro de
  Freitas and Fortaleza at resolution 9 now have 547 and 2,648 cells,
  against 550 and 2,651 before
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

### New features

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  now accept a vector of municipality codes in `code_muni`. The
  addresses of all of them are read as one table, the H3 grid is built
  over the union of their boundaries, and in
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  the citywide share P is computed over the whole region. Every cell
  appears once, and a cell on a shared border holds the addresses of
  both municipalities. Calling a function once per municipality and
  binding the results doesn’t give the same answer, because such a cell
  comes back from both calls, each holding only its own side, and
  averaging the two values of an index is wrong. A call with a single
  code behaves as before. The codes can be numbers or strings, and
  repeated codes are dropped
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md)
  also accepts a vector of codes and returns the records of all the
  municipalities in one table, in the order given. A column that Arrow
  reads with different types in different municipalities (for example,
  one that is empty in a small municipality) is converted to a type that
  fits all of them
  ([\#126](https://github.com/pedreirajr/cnefetools/issues/126)).

- Before downloading anything,
  [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md),
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  report how many of the requested municipalities are already cached,
  how much will be downloaded and how many addresses will be processed.
  A warning of class `cnefetools_large_request`, shown even with
  `verbose = FALSE`, flags calls large enough to strain memory or time:
  more than 10 million addresses for
  [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md)
  with Arrow output, 3 million for `output = "sf"` and `backend = "r"`,
  which hold the records in memory, 20 million on the DuckDB backend, or
  a download over 1 GB. The call still runs. The sizes and record counts
  of every municipality ship with the package
  ([\#128](https://github.com/pedreirajr/cnefetools/issues/128)).

- New `scope = c("muni", "geom")` argument in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md).
  The default, `"muni"`, reads only the addresses of the municipalities
  in `code_muni`, so a cell or polygon on the outer edge of the
  requested area describes only the part of it inside the area. `"geom"`
  also reads every municipality that the output geometries reach, so the
  cells and polygons on the edge receive all the addresses inside them.
  In
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  `"geom"` also computes P from the addresses inside the output
  geometries rather than from every address of the municipalities read.
  This is documented in the “Border cells at the edge of the region”
  section of each function (“Polygons at the edge of the region” in
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md))
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- With `polygon` and `scope = "geom"`, `code_muni` can be left out in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md).
  The municipalities that the polygons intersect are found from the 2022
  IBGE boundaries, even across states, and a message lists them
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  gains `p_target`, a residential share strictly between 0 and 1 chosen
  by the analyst (`P*` in Pedreira Junior et al., 2026), which replaces
  the observed P in `bal` and `bgbi`
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- New
  [`clear_cache_boundaries()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_boundaries.md)
  deletes the cached municipality boundaries.
  [`clear_cache_tracts()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_tracts.md)
  also removes the census tracts cached by municipality, and leaves the
  boundaries alone
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

### Minor improvements

- Municipal boundaries are read from a file published with the package,
  through DuckDB’s `httpfs` extension on either backend, and cached one
  file per municipality. The simplified `geobr` boundaries remain the
  fallback when the file can’t be reached. A corrupt cached boundary is
  deleted and fetched again
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  download only the census tracts of the municipalities they read, and
  cache them one file per municipality, instead of the whole state. A
  state file already in the cache is still used, and the cached tracts
  are fetched again when the published release changes
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- Features of `polygon` that repeat an earlier geometry are dropped with
  a message, and overlapping polygons are reported, since the addresses
  in the overlap enter each of them
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  and
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  warn about addresses whose H3 cell falls outside the grid, for example
  on the coast or on small islands the boundary doesn’t follow
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

### Bug fixes

- With `cache = FALSE`, temporary files are now deleted when the
  function exits, whether it succeeds or fails. Before,
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  left a `.csv.gz` in the session’s temporary folder on either backend,
  and
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  left the census tract Parquet. They could also leave the CNEFE file
  behind when they failed partway through. Parquet files are also opened
  without memory mapping, so Windows no longer keeps them locked after
  they are read
  ([\#121](https://github.com/pedreirajr/cnefetools/issues/121),
  [\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- With `cache = FALSE`,
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  on the R backend no longer download the municipality twice. They now
  read the file they already retrieved
  ([\#121](https://github.com/pedreirajr/cnefetools/issues/121)).

- A `cnefetools.duckdb_config` option with an unknown setting or the
  wrong shape no longer leaves a DuckDB connection open. The connection
  is now set to close before the option is applied
  ([\#121](https://github.com/pedreirajr/cnefetools/issues/121)).

- The stage 2 report of
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  now gives the share of allocated points that fall inside the grid. It
  used to count the points that had any H3 cell, which is all of them,
  so it always read 100%
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

- An address whose H3 cell falls outside the grid of its own
  municipality is no longer dropped when the neighboring municipality is
  requested in the same call. On Salvador and Lauro de Freitas this
  recovers 4 of 1,502,282 addresses that two separate calls leave out
  ([\#120](https://github.com/pedreirajr/cnefetools/issues/120)).

## cnefetools 0.3.0

CRAN release: 2026-10-01

### Breaking changes

- cnefetools now requires **R (\>= 4.4.0)**, raised from 4.1.0.
  duckspatial (\>= 1.1.0) calls the null-coalescing operator `%||%`
  without importing it, so it resolves only against the base R version
  added in 4.4.0. On older R the failure surfaced from geobr as a
  misleading “a file must have been corrupted during download” message.
  Declaring the requirement turns a confusing runtime error into a clear
  message at install time
  ([\#78](https://github.com/pedreirajr/cnefetools/issues/78)).

- cnefetools now requires **geobr (\>= 2.0.0)**. The data server behind
  geobr 1.x no longer responds:
  [`read_municipality()`](https://ipea.github.io/geobr/reference/read_municipality.html)
  on geobr 1.9.1 returns `NULL` for every year tested (2020, 2022 and
  2024), while geobr 2.0.1 serves them normally. Since the failure is a
  silent `NULL` rather than an error, leaving the dependency unpinned
  meant users on geobr 1.x hit an obscure downstream error instead of a
  clear one
  ([\#87](https://github.com/pedreirajr/cnefetools/issues/87)). This
  supersedes the note under
  [\#74](https://github.com/pedreirajr/cnefetools/issues/74) below,
  which stated that any geobr version works.

- The H3 grid is now built from the municipality boundary of the **CNEFE
  data year** instead of a hardcoded 2024 boundary, affecting
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  and
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  in `polygon_type = "hex"` mode. IBGE geocoded the CNEFE records
  against the territorial base of their own year, and the census tracts
  of that year nest into the matching municipal mesh, so the grid now
  shares the reference frame of the data aggregated onto it. In
  principle the set of border hexagons can differ from previous releases
  for municipalities whose limits changed between the two bases, though
  at resolution 9 the grids come out identical for Lauro de Freitas-BA
  (550 cells) and Fortaleza-CE (2651 cells), the municipalities used in
  the package articles
  ([\#81](https://github.com/pedreirajr/cnefetools/issues/81)).

- `polygon_type` is deprecated in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md).
  The aggregation mode is now inferred from `polygon`: leave it `NULL`
  for an H3 grid, or pass an `sf` object for user polygons. Existing
  code that passes `polygon_type` keeps working and emits a deprecation
  warning. Passing `polygon_type = "user"` with no `polygon` remains an
  error. The previous behaviour, where supplying a `polygon` printed
  three alert lines about switching mode automatically, is gone: the
  inference is now silent
  ([\#90](https://github.com/pedreirajr/cnefetools/issues/90)).

### New features

- New `cnefetools.duckdb_config` option, a named list of DuckDB settings
  applied to every connection the package opens. Unset, DuckDB sizes
  itself against the whole machine, taking one thread per logical core
  and 80% of installed RAM, and there was no way to hold it back on a
  shared node, a laptop running other work, or a CI runner:

  ``` r

  options(cnefetools.duckdb_config = list(threads = 4, memory_limit = "4GB"))
  ```

  Names are passed to DuckDB’s `SET` verbatim, so any setting DuckDB
  accepts works. Exceeding `memory_limit` makes DuckDB spill to disk
  rather than fail, so a low value costs time, not correctness
  ([\#80](https://github.com/pedreirajr/cnefetools/issues/80)).

- The pure-R backends of
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  now push their
  [`transmute()`](https://dplyr.tidyverse.org/reference/transmute.html)
  and [`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  calls down to the Arrow table and collect last, instead of calling
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) first.
  The old order materialised all 34 columns as an R data frame before
  keeping three of them. Measured on Fortaleza (1.19M rows), peak memory
  falls from 108.4 MB to 68.3 MB, a 37% reduction, at the cost of about
  0.2s ([\#88](https://github.com/pedreirajr/cnefetools/issues/88)).

- The download cache now stores a **gzipped CSV** instead of the
  published ZIP. DuckDB decompresses gzip natively, so the community
  `zipfs` extension is no longer used, which removes a dependency on a
  community extension (these have been reported to add code-signing
  delays of 4 to 5 seconds per load on macOS). Measured in
  `data-raw/bench_gz_vs_zip.R`, on Fortaleza a DuckDB read is 2.29x
  faster from `.csv.gz` than through `zipfs`, at the same size on disk
  (27.6 MB either way). Raw CSV would be 4.86x faster but needs 6.7x the
  disk, so it is not a sensible cache format. The conversion is done
  once, on first download, and is streamed in chunks so peak memory does
  not scale with the file. Caches written by earlier versions are not
  read, so each municipality is downloaded again once, and
  [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  removes the old ZIPs
  ([\#93](https://github.com/pedreirajr/cnefetools/issues/93)).

- The download cache is now segregated by CNEFE edition, at
  `<cache>/<year>/`. The ZIP names IBGE publishes carry no year, so
  `2919207_LAURO_DE_FREITAS.zip` from a future census would be
  indistinguishable from the 2022 one, and a cached 2022 file could be
  served silently to someone who asked for another edition.
  [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  and
  [`clear_cache_tracts()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_tracts.md)
  gain a `year` argument, with `NULL` clearing every edition as before.
  Caches created by earlier versions are ignored and re-downloaded once
  ([\#81](https://github.com/pedreirajr/cnefetools/issues/81)).

- Census tract assets now come from release `sc-assets-v3`, which is
  reproducible from `data-raw/sc_assets_build.R`. The data is unchanged:
  verified against the previous release across all 27 states, 468,097
  tracts and 3,144,868 values, with every value matching exactly.
  `sc-assets-v2` remains published, so earlier versions of the package
  keep working
  ([\#80](https://github.com/pedreirajr/cnefetools/issues/80)).

- New
  [`cnefe_export()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_export.md)
  writes a municipality to a persistent, optimised file at a location of
  your choosing, as Parquet (default), CSV or gzipped CSV. The package
  cache is transient by design and lives in a directory the package
  manages, which is the wrong place for an analysis that must still run
  in a year
  ([\#93](https://github.com/pedreirajr/cnefetools/issues/93)).

- [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md)
  gains a `file` argument that reads a CNEFE file already on disk,
  skipping the download entirely. It accepts `.zip` as published by
  IBGE, `.csv`, `.csv.gz` and `.parquet`, so data obtained by any means
  can be read without the IBGE server being reachable. `code_muni` and
  `file` are mutually exclusive, and both paths share the same output
  code, so they return the same object for the same data
  ([\#93](https://github.com/pedreirajr/cnefetools/issues/93)).

- Downloads now recover from an upstream layout change. If the URL held
  in the internal index returns 404, the package scans the published
  IBGE directory listing to reconstruct the correct URL and retries
  once. The scan reads directory pages, never data files: recovering any
  municipality costs roughly 170 KB. It handles both a renamed file and
  a renamed UF directory, and it does not mutate the internal index, so
  a successful scan repairs one call rather than changing package state.
  If the scan finds nothing, the error says so and points at the issue
  tracker ([\#92](https://github.com/pedreirajr/cnefetools/issues/92)).

- Downloads now run a pre-flight availability check that tells two
  failures apart. If the IBGE server cannot be reached, the message
  points at connectivity. If the server answers but the file is missing
  (HTTP 404), the message explains that the upstream directory layout
  has most likely changed, which is a package problem rather than a user
  problem, and points at the issue tracker. The check also aborts before
  the retry ladder, which previously spent 300, 600 and 1800 seconds on
  a URL that could never resolve
  ([\#91](https://github.com/pedreirajr/cnefetools/issues/91)).

- All functions that download or read cached data gain a `cache_dir`
  argument:
  [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md),
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md),
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md),
  [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  and
  [`clear_cache_tracts()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_tracts.md).
  The cache location resolves from the argument first, then the
  `CNEFETOOLS_CACHE_DIR` environment variable, then
  `tools::R_user_dir("cnefetools", "cache")` as before. CNEFE ZIPs reach
  901 MB uncompressed, and the location was previously fixed to the
  user’s primary partition
  ([\#89](https://github.com/pedreirajr/cnefetools/issues/89)).

### Bug fixes

- A DuckDB extension that has no usable build for the running platform
  now fails with a message that says so, instead of a raw `dlopen()`
  dump. The case that prompted this is live: since extension v1.5.5 the
  DuckDB community repository serves an arm64 binary under the
  `osx_amd64` path for `h3`, so the DuckDB backend cannot run on Intel
  macOS at all. The error now names the upstream packaging problem and,
  in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  points at `backend = "r"`.
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  get the same diagnosis without the suggestion, since they have no
  pure-R path by design
  ([\#99](https://github.com/pedreirajr/cnefetools/issues/99)).

- [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  works again. Since the cache moved to gzipped CSV it had been matching
  `.zip` only, so it silently deleted nothing: it reported “No cached
  CNEFE ZIP files found” with a full cache and returned an empty vector,
  leaving users no working way to clear downloads. It now matches both
  the current `.csv.gz` entries and the `.zip` archives left by versions
  before 0.3.0, and leaves census tract Parquet files to
  [`clear_cache_tracts()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_tracts.md),
  which was never affected. The existing tests missed this because their
  fixtures seeded the one format that still worked
  ([\#93](https://github.com/pedreirajr/cnefetools/issues/93)).

- DuckDB connections are no longer leaked when something fails between
  connecting and the first query.
  [`on.exit()`](https://rdrr.io/r/base/on.exit.html) was registered only
  after the whole connect-and-load block had run, so a failed extension
  install, a SQL error or a user interrupt left the connection and its
  file handles behind. Cleanup is now registered through
  [`withr::defer()`](https://withr.r-lib.org/reference/defer.html)
  immediately after `dbConnect()` returns, guarded by
  [`DBI::dbIsValid()`](https://dbi.r-dbi.org/reference/dbIsValid.html)
  so a connection that died earlier cannot raise a second error during
  cleanup ([\#84](https://github.com/pedreirajr/cnefetools/issues/84)).

- DuckDB error messages are no longer swallowed. The old pattern wrapped
  the queries in a nested
  [`utils::capture.output()`](https://rdrr.io/r/utils/capture.output.html)
  that captured both output and message streams, which also absorbed the
  text of genuine errors and left users with a failure they could not
  diagnose. The replacement muffles messages only, so errors propagate
  with their message intact
  ([\#57](https://github.com/pedreirajr/cnefetools/issues/57)).

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  now give a clear error when `polygon` has zero features. An empty `sf`
  object previously survived validation and failed much later with an
  unrelated message, because
  [`st_union()`](https://r-spatial.github.io/sf/reference/geos_combine.html)
  on zero rows yields an empty geometry,
  [`st_centroid()`](https://r-spatial.github.io/sf/reference/geos_unary.html)
  of that yields an empty point, and
  [`st_coordinates()`](https://r-spatial.github.io/sf/reference/st_coordinates.html)
  returns no rows
  ([\#71](https://github.com/pedreirajr/cnefetools/issues/71)).

- [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  no longer returns `NULL` when no hexagon survives filtering. Both
  backends now return a zero-row `sf` carrying the documented columns,
  so downstream code can pipe the result without a `NULL` check
  ([\#85](https://github.com/pedreirajr/cnefetools/issues/85)).

- `read_cnefe(output = "sf")` now reports, under `verbose`, how many
  rows were dropped for missing coordinates. They were previously
  discarded silently, which hid data quality problems
  ([\#85](https://github.com/pedreirajr/cnefetools/issues/85)).

- [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  now excludes `COD_ESPECIE == 7` (buildings under construction or
  renovation) in **all** code paths. The DuckDB backend for
  user-supplied polygons was missing that filter, so every index it
  returned (`p_res`, `ei`, `hhi`, `bal`, `ice`, `hhi_adp`, `bgbi`) was
  computed over a denominator that still contained type 7, contradicting
  both the documented behaviour and the other three code paths. Since
  `backend = "duckdb"` is the default, this affected most users of
  `polygon_type = "user"`. On Lauro de Freitas-BA, where type 7 is 3.7%
  of addresses, the error reached 0.13 in `p_res` and 0.32 in `bgbi`.
  The two backends now agree exactly
  ([\#96](https://github.com/pedreirajr/cnefetools/issues/96)).

- [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  no longer write a text progress bar into knitted documents. The first
  download of a census tract asset passed `verbose` straight to
  [`piggyback::pb_download()`](https://docs.ropensci.org/piggyback/reference/pb_download.html),
  so rendering an R Markdown or Quarto file, or running under `Rscript`,
  printed several hundred lines of bar into the output (342 in each of
  two package articles). No chunk option suppresses it. The bar now
  appears only in interactive sessions, and the message announcing the
  download is kept everywhere
  ([\#108](https://github.com/pedreirajr/cnefetools/issues/108)).

- [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  no longer fail with `GitHub API error (401): Bad credentials` when an
  expired or invalid GitHub token is present in the environment. The
  census tract assets live in public GitHub releases and need no
  credential, but `gh` sends whatever token it finds in `GITHUB_PAT`,
  `GITHUB_TOKEN`, `GH_TOKEN` or the git credential store, and GitHub
  then rejects the request instead of serving it anonymously. The
  download now retries once without a token after an authentication
  failure. A valid token is still tried first, so authenticated rate
  limits are preserved, and if the anonymous retry also fails the error
  names the broken credential as a likely cause and points at
  [`gitcreds::gitcreds_delete()`](https://gitcreds.r-lib.org/reference/gitcreds_get.html)
  ([\#79](https://github.com/pedreirajr/cnefetools/issues/79)).

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  no longer fail in the DuckDB backend when the user-supplied `sf`
  polygon has a geometry column not named `"geom"` (e.g. the sf default
  `"geometry"`). The geometry column is now normalized before writing to
  DuckDB, restoring compatibility with duckspatial (\>= 1.1.0)
  ([\#70](https://github.com/pedreirajr/cnefetools/issues/70)).

- cnefetools now works with geobr 2.0.0. geobr 2.0.0 reads boundaries
  lazily through duckspatial, which under a fixed RNG seed (e.g. R CMD
  check examples) could trigger a DuckDB temporary-table name collision
  (`Table dbplyr_<...> already exists`). The RNG state is now isolated
  around the geobr call in the H3-grid path
  ([\#74](https://github.com/pedreirajr/cnefetools/issues/74)). Note
  that geobr is nonetheless pinned to (\>= 2.0.0), for the unrelated
  reason given above.

### Documentation

- New article, “Cache and exported copies”. It covers where the cache
  lives and how to move it (`cache_dir` and `CNEFETOOLS_CACHE_DIR`), how
  to clear it, and how to keep a permanent copy with
  [`cnefe_export()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_export.md)
  and read it back with `read_cnefe(file = ...)`. It also points out
  that only
  [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md)
  reads an exported file
  ([\#110](https://github.com/pedreirajr/cnefetools/issues/110)).

- The Index of Concentration at Extremes is now credited to Massey
  (2001), the chapter that proposes it, instead of Booth & Crouter
  (2001), who edited the book. Affects
  [`?compute_lumi`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  and the `cnefe_counts` article. The description of
  [`?compute_lumi`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  now also cites the 2025 preprint alongside the 2026 article, since the
  adapted HHI appears only in the preprint
  ([\#110](https://github.com/pedreirajr/cnefetools/issues/110)).

- [`?read_cnefe`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md)
  no longer says that the cache holds the published ZIP and always lives
  in [`tools::R_user_dir()`](https://rdrr.io/r/tools/userdir.html)
  ([\#110](https://github.com/pedreirajr/cnefetools/issues/110)).

- [`?compute_lumi`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  no longer says that the BGBI is the only index using the citywide
  share P. The Balance Index uses it too, through r = P / (1 - P)
  ([\#112](https://github.com/pedreirajr/cnefetools/issues/112)).

- [`?tracts_variables_ref`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_variables_ref.md)
  now says that its variable codes are the ones used by censobr, which
  the census tract assets take their attributes from, and not the IBGE
  file codes
  ([\#112](https://github.com/pedreirajr/cnefetools/issues/112)).

## cnefetools 0.2.5

CRAN release: 2026-04-03

- Fixed an RTREE spatial-index failure introduced by DuckDB 1.5 (which
  moved the `GEOMETRY` type into core, with optional CRS parameters)
  combined with duckspatial 1.0.0 (which writes CRS-parameterised
  geometry columns). A WKB round-trip now strips the CRS parameter to
  plain `GEOMETRY` before the RTREE index is created, in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  ([\#68](https://github.com/pedreirajr/cnefetools/issues/68)).

- Fixed a temporary ZIP file being deleted before its DuckDB view was
  materialised when `cache = FALSE`, which caused
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  to error at the CNEFE point preparation step
  ([\#68](https://github.com/pedreirajr/cnefetools/issues/68)).

## cnefetools 0.2.4

- Added `cache = FALSE` to `\donttest` examples so they no longer write
  to the user cache directory, resolving a CRAN check NOTE
  ([\#66](https://github.com/pedreirajr/cnefetools/issues/66)).

## cnefetools 0.2.3

CRAN release: 2026-03-06

- Fixed missing hexagons at the edges of the H3 grid.
  [`h3jsr::polygon_to_cells()`](https://obrl-soil.github.io/h3jsr/reference/polygon_to_cells.html)
  only returns hexagons whose centroid falls inside the municipality
  boundary, so border hexagons that overlap the boundary without their
  center being inside were silently excluded. `build_h3_grid()` now adds
  those hexagons by checking the immediate neighbors of the grid against
  the municipality boundary
  ([\#62](https://github.com/pedreirajr/cnefetools/issues/62)).

- [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md)
  and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  now expose a `cache` parameter (default `TRUE`), consistent with
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  ([\#58](https://github.com/pedreirajr/cnefetools/issues/58)).

- New
  [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  function to delete cached CNEFE ZIP files from the user cache
  directory, with optional filtering by municipality code
  ([\#59](https://github.com/pedreirajr/cnefetools/issues/59)).

- New
  [`clear_cache_tracts()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_tracts.md)
  function to delete cached census tract Parquet files, with optional
  filtering by state (UF) code
  ([\#59](https://github.com/pedreirajr/cnefetools/issues/59)).

## cnefetools 0.2.2

CRAN release: 2026-02-27

- Resubmission to CRAN following package removal on 2026-02-26.
- No functional changes. Retains the `skip_on_cran()` fix from v0.2.1
  for the DuckDB spatial extension segfault on
  r-devel-linux-x86_64-fedora-clang.

## cnefetools 0.2.1

CRAN release: 2026-02-13

- Adds `skip_on_cran()` to `test-tracts_to_h3.R` to prevent a segfault
  on r-devel-linux-x86_64-fedora-clang caused by an ABI mismatch between
  the clang-compiled DuckDB binary and GCC-built spatial extension
  (duckdb/duckdb-r#1107).

## cnefetools 0.2.0

CRAN release: 2026-02-11

### New functions

- New
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  for dasymetric interpolation from census tracts to user-supplied
  polygons, using CNEFE dwelling points as ancillary data.
- New `tracts_variables_ref` reference table mapping cnefetools variable
  names to official IBGE census tract codes.

### Major changes

- `hex_cnefe_counts()` has been renamed to
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md).
  The function now accepts user-supplied polygons via
  `polygon_type = "user"` in addition to H3 hexagons
  (`polygon_type = "hex"`, default).
- [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  gains support for user-supplied polygons via the same `polygon_type`
  parameter, and a new land-use mix indicator: ICE (Index of
  Concentration at Extremes).
- [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  gain five new interpolation variables related to race: `race_branca`,
  `race_preta`, `race_parda`, `race_amarela` and `race_indigena`.
- [`read_cnefe()`](https://pedreirajr.github.io/cnefetools/dev/reference/read_cnefe.md),
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  and
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  gain a `year` argument (default `2022`) to prepare for future CNEFE
  editions.

### Improvements

- All user-facing functions now use the cli package (\>= 3.6.0) for
  formatted console messages, replacing plain
  [`message()`](https://rdrr.io/r/base/message.html) calls.
- Improved diagnostic output in
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  with two-stage reporting structure.
- Census tract Parquet assets are now downloaded via piggyback from
  GitHub Releases, with on-demand caching.

### Bug fixes

- Removed inconsistencies in spatial join operations in
  [`cnefe_counts()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_counts.md),
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md),
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md)
  with DuckDB.
- Fixed community extension loading failures in DuckDB.
- Fixed temporary file path bugs in
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  and
  [`tracts_to_polygon()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_polygon.md).
- Fixed invalid geometry handling when user-supplied polygons.

### Documentation

- Six pre-rendered pkgdown articles: reading CNEFE data, address counts,
  land-use mix indices, dasymetric interpolation, FAQ, and a DuckDB
  performance benchmark.
- The package now features a new, more polished logo with improved
  visual quality.

## cnefetools 0.1.1

- Adds Balance Index (BAL), `bal` to the
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  function.

## cnefetools 0.1.0

- New:
  [`tracts_to_h3()`](https://pedreirajr.github.io/cnefetools/dev/reference/tracts_to_h3.md)
  for dasymetric interpolation from tract aggregates to CNEFE dwelling
  points and H3 hexagons using DuckDB (spatial + h3).
- Added UF-level census tract Parquet assets (WKB geometry) hosted on
  GitHub Releases and downloaded on-demand with caching.

## cnefetools 0.0.6

- Moves DBI and duckdb to Imports so the DuckDB backend works out of the
  box
- Removes silent fallback to `backend = "r"` when `backend = "duckdb"`
  is requested
- No changes to outputs; behavior is unchanged aside from dependency
  handling

## cnefetools 0.0.5

- Makes unit tests more reproducible and CI-friendly by removing
  dependencies on network access and local cache state (offline ZIP
  fixture and mocked downloads)
- Improves robustness of `read_cnefe(output = "sf")` by handling missing
  coordinates before converting to `sf`
- Updates `COD_ESPECIE` documentation and removes tidyselect deprecation
  warnings in tests and internals

## cnefetools 0.0.4

- Major speed-up for H3 assignment and hex-level aggregation via
  DuckDB + H3 extension (SQL), with runtimes dropping from minutes to
  seconds for large municipalities
- Adds a configurable backend with backwards compatibility:
  `backend = "duckdb"` (default) or `backend = "r"` for
  `hex_cnefe_counts()` and
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
- Refactors internals to reuse cached ZIPs and consolidate common
  helpers, reducing repeated overhead and improving maintainability

## cnefetools 0.0.3

- More robust downloads with retry logic and increased timeout when
  needed
- Avoids leaving partial or corrupted ZIP files in the cache
- Automatically detects corrupted cached ZIPs and re-downloads before
  extraction

## cnefetools 0.0.2

- Add
  [`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
  to compute land-use mix indicators (EI, HHI, adapted HHI, BGBI) on H3
  grids.
- Extend README with examples for Fortaleza (code 2304400) and BGBI
  maps.

## cnefetools 0.0.1

## cnefetools 0.0.0.9000

- Initial development version. Basic package infrastructure set up.
