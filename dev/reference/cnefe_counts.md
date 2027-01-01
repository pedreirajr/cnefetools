# Count CNEFE address species on a spatial grid

`cnefe_counts()` reads CNEFE records for one or more municipalities,
assigns each address point to spatial units (either H3 hexagonal cells
or user-provided polygons), and returns per-unit counts of `COD_ESPECIE`
as `addr_type1` to `addr_type8`.

## Usage

``` r
cnefe_counts(
  code_muni = NULL,
  year = 2022,
  polygon_type = lifecycle::deprecated(),
  polygon = NULL,
  crs_output = NULL,
  h3_resolution = 9,
  scope = c("muni", "geom"),
  verbose = TRUE,
  cache = TRUE,
  cache_dir = NULL,
  backend = c("duckdb", "r"),
  extra_counts = NULL
)
```

## Arguments

- code_muni:

  Numeric or character. One or more seven-digit IBGE municipality codes,
  for example `2927408` or `c(2927408, 2919207)`. Repeated codes are
  dropped. With several codes, their addresses are counted together (see
  "Several municipalities").

  Required for the H3 grid, which is built from the boundaries of these
  municipalities. With `polygon`, it's required under `scope = "muni"`
  and ignored under `scope = "geom"`, which finds the municipalities
  that the polygons intersect (see "Municipalities detected from the
  polygons").

- year:

  Integer. The CNEFE data year. Currently only 2022 is supported.
  Defaults to 2022.

- polygon_type:

  **\[deprecated\]** The aggregation mode is now inferred from
  `polygon`: leave it `NULL` for an H3 grid, or pass an
  [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) object
  for user polygons. Passing `polygon_type` still works and warns.

- polygon:

  An [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) object
  with polygon geometries. When it's supplied, the counts are returned
  for these polygons instead of an H3 grid. Features with the same
  geometry as an earlier feature are dropped, with a message, and the
  first one is kept. Under `scope = "muni"`, a warning reports how many
  addresses of the municipalities in `code_muni` fall outside the
  polygons. When polygons overlap, a warning also reports how many
  addresses fall in more than one of them, since those are counted in
  each. If no address falls inside the polygons, the function stops with
  an error.

- crs_output:

  The CRS for the output object. Only used when `polygon` is supplied.
  Default is `NULL`, which uses the original CRS of the `polygon`
  argument. Can be an EPSG code (e.g., 4326, 31983) or any CRS object
  accepted by
  [`sf::st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html).

- h3_resolution:

  Integer. H3 grid resolution (default: 9). Only used for the H3 grid,
  so it is ignored when `polygon` is supplied.

- scope:

  Character. Which CNEFE addresses the function works with. `"muni"`
  (the default, and the faster option) uses every address of the
  municipalities in `code_muni`. `"geom"` uses the addresses that fall
  inside the output geometries (the H3 cells, or the polygons in
  `polygon`), whichever municipality they belong to, so the
  municipalities those geometries reach are read as well. The H3 grid
  holds the cells whose center falls inside the boundaries of
  `code_muni`, plus the neighboring cells that intersect those
  boundaries. See the section "Border cells at the edge of the region".

- verbose:

  Logical; if `TRUE`, prints messages and timing information.

- cache:

  Logical. If `TRUE` (default), the downloaded files are kept in the
  user cache directory and reused in later calls. These are the CNEFE
  file of each municipality, stored as a gzipped CSV, and the municipal
  boundaries used to build the H3 grid or to find the municipalities
  that the polygons reach, one small file per municipality. If `FALSE`,
  temporary files are used and deleted after the call. See
  [`clear_cache_muni()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_muni.md)
  and
  [`clear_cache_boundaries()`](https://pedreirajr.github.io/cnefetools/dev/reference/clear_cache_boundaries.md)
  to delete the cached files.

- cache_dir:

  Character. Directory to use for cached downloads. If `NULL` (default),
  the `CNEFETOOLS_CACHE_DIR` environment variable is used when it is
  set, otherwise
  [`tools::R_user_dir()`](https://rdrr.io/r/tools/userdir.html) with
  `which = "cache"`. Use this to point large downloads at a secondary
  drive or a shared volume.

- backend:

  Character. `"duckdb"` (default) uses DuckDB with the H3 extension, and
  the spatial extension as well when `polygon` is supplied. `"r"` uses
  h3jsr and sf in R instead, and needs no DuckDB extension for the
  counts. The municipal boundaries of the H3 grid are still downloaded
  through DuckDB's httpfs extension the first time, on either backend,
  and if that fails the simplified geobr boundaries are used instead.

  `"r"` exists for environments where DuckDB extensions cannot be
  installed, such as some restricted computing clusters. It is **not**
  the lighter option: it materializes the filtered address table in R
  memory, so its footprint grows with the municipality, while DuckDB
  aggregates in a streaming fashion and stays nearly flat. On São Paulo
  (5.7 million addresses) the measured peak is about 8.8 GB under `"r"`
  against 0.7 GB under `"duckdb"`, alongside being roughly 22 times
  slower.

  If the constraint is memory rather than installability, keep the
  DuckDB backend and cap it with the `cnefetools.duckdb_config` option
  instead. See
  [`?cnefetools`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefetools-package.md)
  for that option, and the benchmark article at
  <https://pedreirajr.github.io/cnefetools/articles/bench_duckdb.html>
  for the measurements.

- extra_counts:

  Character vector or `NULL` (default). Additional counts to return next
  to `addr_type1` to `addr_type8`. One or more of `"dwelling_type"`,
  `"unnumbered"`, `"unnamed_street"`, `"unnumbered_unnamed_street"`,
  `"unnumbered_no_complement"`, `"multi_estab"`, `"construction_use"`,
  `"construction_units"` and `"geocode_level"`. The section "Extra
  counts" lists the columns of each one.

## Value

An [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) object
containing:

- `id_hex` (when `polygon` is `NULL`): H3 cell identifier

- Original columns from `polygon` (when `polygon` is supplied)

- `addr_type1` ... `addr_type8`: number of CNEFE records per address
  type (see "What one record means")

- The columns of `extra_counts`, in the order requested (see "Extra
  counts")

- `geometry`: polygon geometry

When `polygon` is supplied, the output CRS matches the original
`polygon` CRS (or `crs_output` if specified).

## Details

The counts in the columns `addr_type1` to `addr_type8` correspond to:

- `addr_type1`: Private household (Domicílio particular)

- `addr_type2`: Collective household (Domicílio coletivo)

- `addr_type3`: Agricultural establishment (Estabelecimento
  agropecuário)

- `addr_type4`: Educational establishment (Estabelecimento de ensino)

- `addr_type5`: Health establishment (Estabelecimento de saúde)

- `addr_type6`: Establishment for other purposes (Estabelecimento de
  outras finalidades)

- `addr_type7`: Building under construction or renovation (Edificação em
  construção ou reforma)

- `addr_type8`: Religious establishment (Estabelecimento religioso)

All eight types are reported. In particular, `addr_type7` is retained
here, whereas
[`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
excludes it when computing land-use mix indices.

### What one record means

Each CNEFE record is one address type at one address, and the address
includes the complement (such as apartment, store or room). Private
households are listed one per unit, so a building with 40 apartments
adds 40 to `addr_type1`.

Establishments aren't always listed one by one. Some shopping malls and
office buildings have a record for each store or office, while others
have a single record for all of them. The columns `addr_type3`,
`addr_type4`, `addr_type5`, `addr_type6` and `addr_type8` are therefore
numbers of records, and can be lower than the number of establishments.
The same happens with buildings under construction (`addr_type7`), where
a single record can stand for several units.

CNEFE flags the records that stand for more than one establishment or
unit. Use `extra_counts = "multi_estab"` or `"construction_units"` to
count them.

### Extra counts

Each value of `extra_counts` adds the columns below. Every column is a
number of CNEFE records.

`"dwelling_type"` splits the private households (`addr_type1`):

- `dw_house`: house

- `dw_house_condo`: house in a closed street (*vila*) or in a
  condominium. Apartments in condominiums are in `dw_apart`

- `dw_apart`: apartment

- `dw_other`: other

Four values describe problems in the address itself. Each one adds eight
columns, and the final digit is the address type, as in `addr_type1` to
`addr_type8`:

- `"unnumbered"` (`no_num1` to `no_num8`): addresses without a number

- `"unnamed_street"` (`no_name1` to `no_name8`): addresses on a street
  without a name, which IBGE records as "Sem Denominação"

- `"unnumbered_unnamed_street"` (`no_numnam1` to `no_numnam8`):
  addresses with neither a number nor a street name

- `"unnumbered_no_complement"` (`no_numcpl1` to `no_numcpl8`): addresses
  without a number and without a complement, which is any extra detail
  such as block, lot, building or apartment

`"multi_estab"` splits the establishments (`addr_type3`, `addr_type4`,
`addr_type5`, `addr_type6` and `addr_type8` together) by how many share
the address. CNEFE only gives ranges, so the number of establishments
can't be computed from them:

- `est_single`: a single establishment

- `est_2to10`: 2 to 10

- `est_over10`: more than 10

- `est_unk`: more than one, but the number is unknown

- `est_miss`: not informed

`"construction_use"` splits the buildings under construction or
renovation (`addr_type7`) by intended use:

- `constr_resid`: residential

- `constr_nonres`: non-residential

- `constr_mixed`: mixed

- `constr_undet`: undetermined

- `constr_use_miss`: not informed

`"construction_units"` splits the same buildings by the number of units:

- `constr_units_single`: a single unit

- `constr_units_2to10`: 2 to 10

- `constr_units_over10`: more than 10

- `constr_units_unk`: more than one, but the number is unknown

- `constr_units_miss`: not informed

`"geocode_level"` (`geo_level1` to `geo_level6`) splits all the records
by the precision of their coordinates. Levels 1 to 3 refer to the
address itself. Levels 4 to 6 place several addresses on the same point,
which stands for the block face, the locality or the census tract. See
[`cnefe_dictionary()`](https://pedreirajr.github.io/cnefetools/dev/reference/cnefe_dictionary.md)
for the definition of each level.

### Reading the counts of address problems

IBGE reports addresses without a number and addresses on unnamed streets
as signs that the municipality hasn't formalized the address. The
columns only count what CNEFE records, and they don't measure
informality directly.

The share of unnumbered addresses also depends on how each city assigns
addresses. It's 97% in Brasília and 68% in Goiânia, where addresses are
based on blocks and lots, so compare cities with care. In places like
these, `"unnumbered_no_complement"` is more useful, because it shows
where the published text isn't enough to find the address.

The four groups overlap and shouldn't be added up. For each address
type, the number of addresses missing a number, a street name or both is
`no_num + no_name - no_numnam`.

### Several municipalities

Pass a vector of codes to cover a region that spans more than one
municipality. The records of all of them are counted together on one
grid built over the union of the boundaries, so every cell appears once.

Calling the function once per municipality and binding the results isn't
the same. A cell on a shared border belongs to the grid of both
municipalities, so it comes back from both calls, each with only the
addresses of its own municipality (under the default `scope = "muni"`).
Counts add up, so those outputs can be combined by summing `addr_type1`
to `addr_type8` by `id_hex`, but dropping the repeated rows (for example
with
[`dplyr::distinct()`](https://dplyr.tidyverse.org/reference/distinct.html))
loses one side of the border. Shares and indices shouldn't be averaged
across municipalities. Compute them from the summed counts, or use
[`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
with a vector of codes.

### Large requests

Before downloading anything, the function looks up the size of each
municipality's file and its number of addresses in an internal table.
With `verbose = TRUE`, it reports how much will be downloaded and how
many addresses will be processed. A warning of class
`cnefetools_large_request`, shown even with `verbose = FALSE`, flags a
call that processes more than 20 million addresses (3 million under
`backend = "r"`, which holds them in memory), or that downloads more
than 1 GB. The call still runs. To silence the warning, wrap the call in
`suppressWarnings(classes = "cnefetools_large_request")`.

### Border cells at the edge of the region

Under the default `scope = "muni"`, only the addresses of the
municipalities in `code_muni` are read. A cell or polygon on the outer
edge of the requested area, one that also overlaps a municipality you
did not request, therefore describes only the part of it that lies
inside the area: its counts leave out the addresses of the neighbor.
Adding municipalities moves the edge outward but does not remove it.

Under `scope = "geom"`, the municipalities that the output geometries
reach are read too, and every cell or polygon receives all the addresses
inside it, so the edge is complete. On the H3 grid, `code_muni` still
defines the grid, and a message lists the neighboring municipalities
read to complete it. This costs a download and a read of each of them in
full, which is why it is not the default.

### Addresses outside the H3 grid

The grid is built from the 2022 IBGE municipal boundaries, at full
resolution, plus the ring of cells along them, but each address goes to
the cell of its own coordinates. An address geocoded beyond that ring,
for example on the coast or on a small island the boundary doesn't
follow, lands in a cell outside the grid and isn't counted. A warning
reports how many addresses of the municipalities in `code_muni` this
affects, so the counts can be reconciled with their CNEFE totals. Under
`scope = "geom"`, the addresses of the neighboring municipalities that
fall beyond the grid are expected and not reported.

### Municipalities detected from the polygons

When `polygon` is supplied with `scope = "geom"`, the function finds the
municipalities that the polygons intersect, using the 2022 IBGE
municipal boundaries, and reads all of their addresses. A message lists
them, and a `code_muni` passed in this case is ignored.

Polygons from another source rarely follow the IBGE boundaries exactly,
so a polygon along a municipal border can touch a neighboring
municipality by a few meters. That neighbor is then downloaded and read
too. The counts are not affected, since only the points inside the
polygons are counted, but use `scope = "muni"` with `code_muni` whenever
you know which municipalities the polygons belong to, which is faster.

## See also

[`compute_lumi()`](https://pedreirajr.github.io/cnefetools/dev/reference/compute_lumi.md)
for land-use mix indices on the same spatial units.

## Examples

``` r
# \donttest{
# Count addresses per H3 hexagon (resolution 9)
hex_counts <- cnefe_counts(code_muni = 2929057, cache = FALSE)
#> ℹ 1 municipality: less than 1 MB to download and about 9,354 addresses to
#>   process.
#> ℹ Step 1/3: Building full H3 grid over the municipal boundaries...
#> ✔ Step 1/3 (H3 grid built) [3.7s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...
#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2929057_SAO_FELIX_DO_CORIBE.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [30ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ✔ Step 2/3 (CNEFE data ready) [1.7s]
#> 
#> ℹ Step 3/3: Counting address species per hexagon...
#> ✔ Step 3/3 (Addresses counted) [282ms]
#> 

# Several municipalities in one call: one grid over their union, with no cell
# repeated along the shared border (Salvador and its neighbor Lauro de Freitas)
region_counts <- cnefe_counts(code_muni = c(2927408, 2919207), cache = FALSE)
#> ℹ 2 municipalities: 55 MB to download and about 1.5 million addresses to
#>   process.
#> ℹ Step 1/3: Building full H3 grid over the municipal boundaries...
#> ✔ Step 1/3 (H3 grid built) [1.5s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...
#> ℹ Municipality 1 of 2: 2927408
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2927408_SALVADOR.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [5.5s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ℹ Municipality 2 of 2: 2919207
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2919207_LAURO_DE_FREITAS.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [342ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ✔ Step 2/3 (CNEFE data ready) [10.8s]
#> 
#> ℹ Step 3/3: Counting address species per hexagon...
#> ✔ Step 3/3 (Addresses counted) [1.8s]
#> 

# The grid of Lauro de Freitas, with the cells along its border completed by
# the addresses of the neighboring municipalities
ldf_full <- cnefe_counts(code_muni = 2919207, scope = "geom", cache = FALSE)
#> ℹ 1 municipality: 3 MB to download and about 111,385 addresses to process.
#>   Neighboring municipalities that the grid reaches are read as well and aren't
#>   counted here.
#> ℹ Step 1/3: Building full H3 grid over the municipal boundaries...
#> ℹ The H3 grid also reaches 3 municipalities outside `code_muni`, read to
#>   complete the cells along the border:
#>   Camaçari (2905701), Salvador (2927408), Simões Filho (2930709)
#> ℹ Use `scope = "muni"` to read only the municipalities in `code_muni`.
#> ✔ Step 1/3 (H3 grid built) [1.4s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...
#> ℹ Municipality 1 of 4: 2919207
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2919207_LAURO_DE_FREITAS.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [359ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ℹ Municipality 2 of 4: 2905701
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2905701_CAMACARI.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [747ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ℹ Municipality 3 of 4: 2927408
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2927408_SALVADOR.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [5.6s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ℹ Municipality 4 of 4: 2930709
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2930709_SIMOES_FILHO.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [200ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ✔ Step 2/3 (CNEFE data ready) [12.1s]
#> 
#> ℹ Step 3/3: Counting address species per hexagon...
#> ✔ Step 3/3 (Addresses counted) [2.6s]
#> 

# Count addresses per user-provided polygon (neighborhoods of Lauro de Freitas-BA)
# Using geobr to download neighborhood boundaries
library(geobr)
nei_ldf <- subset(
  read_neighborhood(year = 2022),
  code_muni == 2919207
)
#> ℹ Using year/date 2022
#> duckdb keeps downloaded extensions and secrets in a temporary directory:
#> ℹ /tmp/Rtmp9eEJwl/duckdb
#> This is removed when the R session ends.
#> • Extensions are re-downloaded each session.
#> • Secrets are lost.
#> ℹ Run duckdb(shared_home = TRUE) (or create ~/.duckdb) to keep them (suitable for most users).
#> ℹ Run duckdb(shared_home = FALSE) to accept the temporary directory (and silence this message).
#> ℹ See ?duckdb_storage for details and alternatives.
nei_counts <- cnefe_counts(
  code_muni = 2919207,
  polygon = nei_ldf,
  cache = FALSE
)
#> ℹ 1 municipality: 3 MB to download and about 111,385 addresses to process.
#> ℹ Step 1/2: Ensuring data and preparing polygon...
#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2919207_LAURO_DE_FREITAS.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [409ms]
#> 
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> ✔ Step 1/2 (Data and polygon ready) [2.2s]
#> 
#> ℹ Step 2/2: Counting addresses per polygon...
#> Warning: Polygon coverage: "99.7%" of the CNEFE points of the municipalities in
#> `code_muni` were captured.
#> ! Overlapping polygons: 94 of the 111100 CNEFE points inside the polygons
#>   (0.085%) fall in more than one polygon, so each is counted in every polygon
#>   that contains it, and the counts summed over the polygons exceed the number
#>   of addresses.
#> ℹ 111100 of 111385 points are within the provided polygon.
#> ℹ 285 points from the municipalities in `code_muni` fell outside the polygons
#>   and were not counted. Possible causes are polygons that don't cover the whole
#>   municipality, a coastline the polygons don't follow, or geocoding errors.
#> ✔ Step 2/2 (Addresses counted) [757ms]
#> 

# With scope = "geom", the municipalities the polygons intersect are read
nei_counts_auto <- cnefe_counts(polygon = nei_ldf, scope = "geom", cache = FALSE)
#> ℹ The polygons intersect 4 municipalities:
#>   Camaçari (2905701), Lauro de Freitas (2919207), Salvador (2927408), Simões
#>   Filho (2930709)
#> ℹ Use `scope = "muni"` with `code_muni` to read only the municipalities you
#>   choose.
#> ℹ 4 municipalities: 64 MB to download and about 1.8 million addresses to
#>   process.
#> ℹ Step 1/2: Ensuring data and preparing polygon...
#> ℹ Municipality 1 of 4: 2905701
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2905701_CAMACARI.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [762ms]
#> 
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> ℹ Municipality 2 of 4: 2919207
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2919207_LAURO_DE_FREITAS.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [359ms]
#> 
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> ℹ Municipality 3 of 4: 2927408
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2927408_SALVADOR.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [5.6s]
#> 
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> ℹ Municipality 4 of 4: 2930709
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2930709_SIMOES_FILHO.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [198ms]
#> 
#> ℹ Step 1/2: Ensuring data and preparing polygon...

#> ✔ Step 1/2 (Data and polygon ready) [11.9s]
#> 
#> ℹ Step 2/2: Counting addresses per polygon...
#> Warning: Overlapping polygons: 94 of the 111188 CNEFE points inside the polygons
#> (0.085%) fall in more than one polygon, so each is counted in every polygon
#> that contains it, and the counts summed over the polygons exceed the number of
#> addresses.
#> ✔ Step 2/2 (Addresses counted) [3.4s]
#> 

# Dwelling types and addresses without a number or on an unnamed street
hex_extra <- cnefe_counts(
  code_muni = 2929057,
  extra_counts = c("dwelling_type", "unnumbered", "unnamed_street"),
  cache = FALSE
)
#> ℹ 1 municipality: less than 1 MB to download and about 9,354 addresses to
#>   process.
#> ℹ Step 1/3: Building full H3 grid over the municipal boundaries...
#> ✔ Step 1/3 (H3 grid built) [2.9s]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...
#> Downloading ZIP (timeout = 300s): https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/Municipio/29_BA/2929057_SAO_FELIX_DO_CORIBE.zip
#> ℹ Converting the archive to .csv.gz (done once)
#> ✔ Converting the archive to .csv.gz (done once) [31ms]
#> 
#> ℹ Step 2/3: Ensuring the CNEFE data file...

#> ✔ Step 2/3 (CNEFE data ready) [1.5s]
#> 
#> ℹ Step 3/3: Counting address species per hexagon...
#> ✔ Step 3/3 (Addresses counted) [246ms]
#> 
# }
```
