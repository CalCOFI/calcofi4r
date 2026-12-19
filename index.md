# calcofi4r

R package for accessing and visualizing CalCOFI data: the public,
versioned database releases (DuckDB over Parquet on Google Cloud
Storage, no account needed) and the CTD team’s PostgreSQL working
database (account required). The Python sibling is
[calcofi4py](https://calcofi.io/calcofi4py/) — same verbs, same
defaults.

**These examples are tests.** `tests/testthat/test-readme.R` knits this
file against the promoted release, and the CalCOFI database release
pipeline
([`test_release.qmd`](https://github.com/CalCOFI/workflows/blob/main/test_release.qmd))
knits it against every new release *before* promoting it — so a column
the release renames fails the release, not you. The outputs below are
from the release named in [Versions](#versions), with calcofi4r 1.35.0.

## Install

This package lives on GitHub, not CRAN:

``` r

remotes::install_github("calcofi/calcofi4r")
```

### System requirements

`calcofi4r` pulls in `sf`, and `sf` pulls in
[`s2`](https://r-spatial.github.io/s2/), which is C++ and must compile.
CRAN publishes no macOS arm64 binaries for R 4.6 yet, so on Apple
Silicon that compile is not optional and it needs **`cmake`**:

``` sh
brew install cmake
```

`brew install abseil` does *not* substitute for this, despite what s2’s
own error message suggests. Its `configure` defaults
`S2_FORCE_BUNDLED_ABSEIL=true` and so always builds its vendored copy of
Abseil with cmake, never consulting `pkg-config` for a system one.

To skip the compile altogether, point R at Posit Package Manager, which
serves prebuilt macOS arm64 and Linux binaries for R 4.6. Put this in
your `~/.Rprofile`:

``` r

options(repos = c(P3M = "https://packagemanager.posit.co/cran/latest"))
```

## The public database releases (no account needed)

Immutable, versioned Parquet on a public bucket; DuckDB reads only what
a query touches, straight over HTTPS.
[`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
registers every release table as a view, so you query by bare table
name:

``` r

library(calcofi4r)
library(dplyr)

con <- cc_get_db()                       # latest release, every table as a view
DBI::dbListTables(con)
#>  [1] "climatology"        "cruise"             "dataset"            "dataset_taxon"     
#>  [5] "fish"               "grid"               "grid_crosswalk"     "ichthyo_net"       
#>  [9] "isopycnal"          "lookup"             "measurement_type"   "obs"               
#> [13] "obs_attribute"      "obs_bio"            "obs_bottle_full"    "obs_env"           
#> [17] "region"             "sample"             "sample_measurement" "sample_spatial"    
#> [21] "ship"               "spatial"            "spatial_attribute"  "taxon"             
#> [25] "taxon_group"

# CTD casts per year: sample is one row per sampling event; datetime is UTC
DBI::dbGetQuery(con, "
  SELECT date_trunc('year', s.datetime) AS year, count(*) AS casts
  FROM sample s WHERE s.dataset_key = 'calcofi_ctd-cast'
  GROUP BY 1 ORDER BY 1 DESC LIMIT 5")
#>         year casts
#> 1 2026-01-01   704
#> 2 2025-01-01   664
#> 3 2024-01-01   539
#> 4 2023-01-01   646
#> 5 2022-01-01   458

# one-shot, without keeping a connection
cc_query("SELECT dataset_key, count(*) AS n FROM obs_env GROUP BY 1 ORDER BY 2 DESC")
#> # A tibble: 7 × 2
#>   dataset_key                   n
#>   <chr>                     <dbl>
#> 1 calcofi_ctd-cast       19064356
#> 2 calcofi_bottle          6886965
#> 3 calcofi_ctd-derived     2026530
#> 4 calcofi_bottle-derived  1051544
#> 5 calcofi_mets             511943
#> 6 calcofi_dic               16389
#> 7 cce-lter_iron               170

# lazy dbplyr over a view
tbl(con, "taxon") |>
  filter(scientific_name %in% c("Sardinops sagax", "Engraulis mordax")) |>
  select(taxon_key, scientific_name, common_name) |>
  collect()
#> # A tibble: 2 × 3
#>   taxon_key    scientific_name  common_name               
#>   <chr>        <chr>            <chr>                     
#> 1 worms:217452 Sardinops sagax  Pacific sardine (pilchard)
#> 2 worms:272286 Engraulis mordax Northern anchovy
```

Every dataset projects into one small **core** family — `sample` (the
event: cast, tow, net, bottle) and the observation pair `obs_bio` /
`obs_env` (one scalar per row; `obs` is a view over both) — so a query
written against ichthyoplankton works unchanged against CTD, zooplankton
or seabirds. To see what’s in each table first: the [Schema
explorer](https://calcofi.io/db-schema/), or from R:

``` r

cc_describe_table("sample", con = con)   # columns, units, descriptions from metadata.json
#> # A tibble: 22 × 6
#>    column_name       data_type is_nullable name_long           units           description_md       
#>    <chr>             <chr>     <chr>       <chr>               <chr>           <chr>                
#>  1 sample_key        VARCHAR   YES         Sample Key          <NA>            Globally unique even…
#>  2 sample_type       VARCHAR   YES         Sample Type         <NA>            Event grain: `site`,…
#>  3 parent_sample_key VARCHAR   YES         Parent Sample Key   <NA>            The containing event…
#>  4 root_sample_key   VARCHAR   YES         Root Sample Key     <NA>            Top of this event's …
#>  5 dataset_key       VARCHAR   YES         Dataset Key         <NA>            Provenance stamp: `p…
#>  6 grid_key          VARCHAR   YES         Grid Key            <NA>            CalCOFI station grid…
#>  7 site_key          VARCHAR   YES         Site Key            <NA>            CalCOFI station natu…
#>  8 cruise_key        VARCHAR   YES         Cruise Key          <NA>            CalCOFI cruise natur…
#>  9 order_occ         INTEGER   YES         Order of Occupation <NA>            Order in which the s…
#> 10 latitude          DOUBLE    YES         Latitude            decimal degrees Event latitude (WGS8…
#> # ℹ 12 more rows
cc_list_measurement_types(con = con) |> head(8)
#> # A tibble: 8 × 3
#>   measurement_type  description                                                                units
#>   <chr>             <chr>                                                                      <chr>
#> 1 abundance         Number of specimens counted in one net tow. Multiply by the standard haul… count
#> 2 acoustic_presence Presence (1) or absence (0) of the taxon's calls in one hour of sonobuoy … dime…
#> 3 air_temp_c        Air temperature                                                            deg_C
#> 4 alkalinity        Total alkalinity                                                           umol…
#> 5 alkalinity_rep1   Total alkalinity replicate 1                                               umol…
#> 6 alkalinity_rep2   Total alkalinity replicate 2                                               umol…
#> 7 ammonia           Ammonium concentration (QC'd; the source column is named NH3)              umol…
#> 8 anchovy_eggs      Northern anchovy egg count                                                 count
```

### Read with convenience functions

``` r

# taxonomy: one row per taxon, keyed worms:<id> or itis:<id>
cc_read_taxon(scientific_name == "Engraulis mordax")
#> # A tibble: 1 × 19
#>   taxon_key    worms_id itis_id gbif_id ncbi_id inat_id scientific_name  common_n…¹ rank  rank_order
#>   <chr>           <int>   <int>   <int>   <int>   <int> <chr>            <chr>      <chr>      <int>
#> 1 worms:272286   272286  161828 2414024      NA      NA Engraulis mordax Northern … Spec…         43
#> # ℹ abbreviated name: ¹​common_name
#> # ℹ 9 more variables: taxonomic_status <chr>, status_checked <chr>, parent_taxon_key <chr>,
#> #   kingdom <chr>, phylum <chr>, class <chr>, order_taxon <chr>, family <chr>, notes <chr>

# occurrences of one taxon in one dataset, lazily (collect = FALSE)
anchovy <- cc_read_obs(
  taxon_key == "worms:272286", realm = "bio", datasets = "swfsc_ichthyo", collect = FALSE)
anchovy |> count(life_stage, measurement_type) |> collect()
#> # A tibble: 2 × 3
#>   life_stage measurement_type     n
#>   <chr>      <chr>            <dbl>
#> 1 egg        abundance        15305
#> 2 larva      abundance        26474

# sampling events, filtered by core columns
cc_read_sample(datasets = "calcofi_bottle", sample_types = "cast") |>
  select(sample_key, cruise_key, site_key, datetime, latitude, longitude) |>
  head(3)
#> # A tibble: 3 × 6
#>   sample_key              cruise_key   site_key    datetime            latitude longitude
#>   <chr>                   <chr>        <chr>       <dttm>                 <dbl>     <dbl>
#> 1 calcofi_bottle:cast:1   1949-03-31CR 054.0 056.0 1949-03-01 09:30:00     38.8     -124.
#> 2 calcofi_bottle:cast:10  1949-03-31CR 059.0 117.0 1949-03-04 23:54:00     36.1     -128.
#> 3 calcofi_bottle:cast:100 1949-04-31HO 082.0 077.0 1949-04-02 17:30:00     33.2     -122.
```

### Quality flags

`measurement_qual` is each dataset’s *own* code set (bottle/CTD `8` =
suspect, `9` = missing/bad; DIC WOCE 3/4/9). A flagged value is still a
row — filter it. CTD code `4` (a negative corrected chlorophyll or
nitrate set to 0 by the provider) is a real value and kept:

``` r

cc_qual_ok_sql("o")                      # the predicate, for obs / obs_env / sample_measurement
#> [1] "COALESCE(NOT ((o.dataset_key = 'calcofi_bottle' AND regexp_replace(o.measurement_qual, '\\.0+$', '') IN ('8', '9')) OR (o.dataset_key = 'calcofi_ctd-cast' AND regexp_replace(o.measurement_qual, '\\.0+$', '') IN ('8', '9')) OR (o.dataset_key = 'calcofi_dic' AND regexp_replace(o.measurement_qual, '\\.0+$', '') IN ('3', '4', '9'))), TRUE)"

DBI::dbGetQuery(con, glue::glue("
  SELECT count(*) AS n_ok
  FROM obs_env o
  WHERE o.dataset_key = 'calcofi_bottle' AND o.measurement_type = 'oxygen_ml_l'
    AND {cc_qual_ok_sql('o')}"))
#>     n_ok
#> 1 425628
```

### Every bottle record, with its record indicator

`obs` holds the bottle file’s observations: `RecInd` `3` (an observed
bottle) and `5` (the CTD’s value in place of the bottle’s). The file
also carries values interpolated to standard depths (`7`) and values not
to be used (`4`); neither feeds `obs`, the climatology or anything else
derived. An extra bottle at a duplicate depth (`6`) has no row of its
own in `obs`: where it sits within 1 m of an observed bottle on the same
cast and the two agree (within the 90th percentile of such differences
for that variable, neither flagged), the observed bottle’s value in
`obs` is the mean of the two, and `obs_attribute` marks it (`bin_label`
`mean_with_duplicate_bottle`). Every record, with the source’s own
value, is in the supplemental `obs_bottle_full`, same columns as `obs`
plus `rec_ind`, so you can choose:

``` r

con <- cc_get_db(tables = "obs_bottle_full")   # a supplemental table opens when named

DBI::dbGetQuery(con, "
  SELECT rec_ind, count(*) AS n_temperatures
  FROM obs_bottle_full
  WHERE measurement_type = 'temperature'
  GROUP BY 1 ORDER BY 1")
#>   rec_ind n_temperatures
#> 1       3         468559
#> 2       4              2
#> 3       5          80822
#> 4       6           4202
#> 5       7         330798
```

### Anomalies of the derived CTD products

A cast’s mixed-layer depth, chlorophyll-maximum depth and integrated
chlorophyll are one value per cast.
[`cc_cast_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_cast_anomaly.md)
sets each beside the 1993–2013 baseline for its station and its cruise’s
month (its median cast month, `cruise.month_median`), or its season with
`season = TRUE` (DJF, MAM, JJA, SON; December with the following
winter):

``` r

mld <- cc_cast_anomaly(con, "mld_sigma_theta_002", cruise_key = "2026-07-3322")
dplyr::count(mld, has_baseline = !is.na(anomaly))
#> # A tibble: 2 × 2
#>   has_baseline     n
#>   <lgl>        <int>
#> 1 FALSE            3
#> 2 TRUE            69
summary(mld$anomaly)                     # m; positive = a deeper mixed layer than normal
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.     NAs 
#> -5.2170 -0.3148  2.7323  5.5455 10.2294 31.8923       3
summary(cc_cast_anomaly(con, "mld_sigma_theta_002", cruise_key = "2026-07-3322", season = TRUE)$anomaly)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.     NAs 
#> -7.5833 -0.2917  1.7419  5.2155 10.1451 30.0461       1
```

### Match biology to environment

The question CalCOFI exists to answer: what water were the larvae in?
One call joins ichthyoplankton tows to the nearest CTD-bottle
measurement, and `return_sql = TRUE` hands back the exact query so
anyone can re-run it in DuckDB (R, Python, the CLI):

``` r

d <- cc_match_ichthyo_by_name(
  scientific_name = "Sardinops sagax",
  env_var         = "temperature",
  date_min        = "2018-01-01",
  date_max        = "2018-12-31",
  relax_matching  = TRUE)
dim(d)
#> [1] 51 19
d |> select(bio_datetime, bio_lat, bio_lon, bio_value, env_value, dist_km, time_diff_hr) |> head(3)
#> # A tibble: 3 × 7
#>   bio_datetime        bio_lat bio_lon bio_value env_value dist_km time_diff_hr
#>   <dttm>                <dbl>   <dbl>     <dbl>     <dbl>   <dbl>        <dbl>
#> 1 2018-02-03 10:43:00    32.1   -121.      14.3      12.1   0.502         1.51
#> 2 2018-02-03 10:43:00    32.1   -121.      33.5      12.1   0.502         1.51
#> 3 2018-02-03 16:10:00    31.8   -121.      44        11.7   0.182         1.47
```

See the [bio–env matching
article](https://calcofi.io/calcofi4r/articles/bio-env-matching.html)
for the column contract and
[`cc_match_bio_env()`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)
for your own subqueries.

### Versions

Releases are immutable, so pin one for a reproducible analysis:

``` r

cc_list_versions() |> select(version, release_date, tables, total_rows, doi, is_latest) |> head(3)
#> # A tibble: 3 × 6
#>   version     release_date tables total_rows doi                     is_latest
#>   <chr>       <chr>         <int>      <int> <chr>                   <lgl>    
#> 1 v2026.12.09 2026-12-09       28  387683172 <NA>                    TRUE     
#> 2 v2026.12.08 2026-12-08       27  386340965 10.5281/zenodo.24983041 FALSE    
#> 3 v2026.11.26 2026-11-26       27  386215174 10.5281/zenodo.24562907 FALSE

cc_latest_version()                      # what "latest" resolves to right now — record it
#> [1] "v2026.12.09"
con_pinned <- cc_get_db(version = "v2026.08.25")   # a consolidated release stays readable
DBI::dbGetQuery(con_pinned, "SELECT count(*) AS n FROM cruise")
#>     n
#> 1 691

cc_db_info()$version                     # catalog.json for a version
#> [1] "v2026.12.09"
cat(substr(cc_release_notes(), 1, 400))  # its RELEASE_NOTES.md
#> # CalCOFI integrated database release v2026.12.09
#> 
#> **Release date:** 2026-12-09 · **promoted** (`latest.txt`)
#> 
#> ## Bottle values: only observations feed anything derived, and every record is back with its record indicator
#> 
#> The bottle database mixes observations with records that are not observations, and its record
#> indicator (RecInd) is the only thing that tells them apart. The release carried RecI
```

### Cite

``` r

cites <- cc_cite()                       # the release, then every dataset it carries
length(cites)
#> [1] 21
cat(cites[1:2], sep = "\n\n")
#> CalCOFI (2026). CalCOFI Integrated Database, release v2026.12.09 [Data set]. Scripps Institution of Oceanography, NOAA Fisheries, and California Department of Fish and Wildlife. https://calcofi.io/db-schema/?v=v2026.12.09
#> Page: https://calcofi.io/datasets/release/
#> 
#> Patin N, ODonnell G (2026). CalCOFI October 2022 Vertebrate eDNA. Version 1.0. Occurrence dataset. https://ipt-obis.gbif.us/resource?r=calcofi_october2022_edna&v=1.0 https://doi.org/10.15468/n52j6r
#> 
#> License: CC-BY-4.0
#> DOI: https://doi.org/10.15468/n52j6r
#> Acknowledgement: This work was made possible by the Office of Naval Research Multidisciplinary University Research Initiative (MURI) funding for MMARINeDNA (award no.: N00014-22-1-2719) with additional support from the National Science Foundation (award no.: OCE-2224726). It includes data generated at the UC San Diego IGM Genomics Center utilizing an Illumina NovaSeq 6000 that was purchased with funding from a National Institutes of Health SIG grant (no.: S10 OD026929). We thank the captain and crew of the NOAA Ship Reuben Lasker, Rachel Pound from CalCOFI and Harrison Huang and Dylan Inskeep from the California Department of Fish and Wildlife for their assistance with sample collection.
#> 
#> Page: https://calcofi.io/datasets/calcofi_2022-edna/
```

## The CTD team’s PostgreSQL working database (account required)

Private, multi-user, reached over SSH — see [Server
Access](https://calcofi.io/docs/server-access.html) for the account, the
`~/.ssh/config` alias `calcofi`, and the `~/.pgpass` file (your password
lives there and in no script, ever). `cc_pg_connect(tunnel = TRUE)`
opens the tunnel for you; `cc_pg_attach(con)` ATTACHes PostgreSQL to a
[`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
DuckDB connection as the catalog `pg`, so one query can join the public
release to the team’s working state. See
[`?cc_pg_connect`](https://calcofi.io/calcofi4r/reference/cc_pg_connect.md).

## Package data

Small lookup and example datasets ship with the package:

``` r

cc_grid          # CalCOFI sampling grid (sf polygons)
#> Simple feature collection with 225 features and 10 fields
#> Geometry type: GEOMETRY
#> Dimension:     XY
#> Bounding box:  xmin: -135.2301 ymin: 18.42757 xmax: -105.7835 ymax: 49.23891
#> Geodetic CRS:  WGS 84
#> # A tibble: 225 × 11
#>    grid_key       sta_key sta_lin sta_pos sta_dpos sta_shore sta_patt…¹ zone_key sta_type sta_source
#>    <chr>          <chr>     <dbl>   <dbl>    <int> <chr>     <chr>      <chr>    <chr>    <chr>     
#>  1 st0-ln10_hist  10,0         10       0       20 nearshore historical nearsho… <NA>     previous  
#>  2 st20-ln10_hist 10,20        10      20       20 nearshore historical nearsho… <NA>     previous  
#>  3 st40-ln10_hist 10,40        10      40       20 nearshore historical nearsho… <NA>     previous  
#>  4 st60-ln10_hist 10,60        10      60       20 nearshore historical nearsho… <NA>     previous  
#>  5 st80-ln10_hist 10,80        10      80       20 offshore  historical offshor… <NA>     previous  
#>  6 st100-ln10_hi… 10,100       10     100       20 offshore  historical offshor… <NA>     previous  
#>  7 st0-ln20_hist  20,0         20       0       20 nearshore historical nearsho… <NA>     previous  
#>  8 st20-ln20_hist 20,20        20      20       20 nearshore historical nearsho… <NA>     previous  
#>  9 st40-ln20_hist 20,40        20      40       20 nearshore historical nearsho… <NA>     previous  
#> 10 st60-ln20_hist 20,60        20      60       20 nearshore historical nearsho… <NA>     previous  
#> # ℹ 215 more rows
#> # ℹ abbreviated name: ¹​sta_pattern
#> # ℹ 1 more variable: geom <GEOMETRY [°]>
cc_grid_zones    # zones aggregated by station pattern
#> Simple feature collection with 6 features and 8 fields
#> Geometry type: GEOMETRY
#> Dimension:     XY
#> Bounding box:  xmin: -135.2301 ymin: 18.42757 xmax: -105.7835 ymax: 49.23891
#> Geodetic CRS:  WGS 84
#> # A tibble: 6 × 9
#>   zone_key             sta_pattern sta_shore sta_dpos sta_lin_min sta_lin_max sta_pos_min sta_pos_…¹
#>   <chr>                <chr>       <chr>        <int>       <dbl>       <dbl>       <dbl>      <dbl>
#> 1 nearshore-extended   extended    nearshore        5        60          73.3        45           60
#> 2 nearshore-historical historical  nearshore       20        10         160         -40           60
#> 3 nearshore-standard   standard    nearshore        5        76.7        93.4        26.4         60
#> 4 offshore-extended    extended    offshore        10        60          73.3        65          100
#> 5 offshore-historical  historical  offshore        20        10         160          80          200
#> 6 offshore-standard    standard    offshore        10        76.7        93.3        70          120
#> # ℹ abbreviated name: ¹​sta_pos_max
#> # ℹ 1 more variable: geom <GEOMETRY [°]>
head(cc_places)  # geographic places
#> Simple feature collection with 6 features and 3 fields
#> Geometry type: GEOMETRY
#> Dimension:     XY
#> Bounding box:  xmin: -127.9314 ymin: 32.61595 xmax: -120.8927 ymax: 43.95971
#> Geodetic CRS:  WGS 84
#> # A tibble: 6 × 4
#>   category                 key                   name                                           geom
#>   <chr>                    <glue>                <glue>                               <GEOMETRY [°]>
#> 1 BOEM Wind Planning Areas boem-wpa_NI10-03      California Call Area - D… MULTIPOLYGON (((-121.146…
#> 2 BOEM Wind Planning Areas boem-wpa_NI10-01      California Call Area - M… MULTIPOLYGON (((-121.804…
#> 3 BOEM Wind Planning Areas boem-wpa_NK10-04      Oregon Call Area - Brook… MULTIPOLYGON (((-124.707…
#> 4 BOEM Wind Planning Areas boem-wpa_NK10-01      Oregon Call Area - Coos … MULTIPOLYGON (((-124.434…
#> 5 CalCOFI Zones            cc_nearshore-extended Extended Nearshore        MULTIPOLYGON (((-122.626…
#> 6 CalCOFI Zones            cc_offshore-extended  Extended Offshore         POLYGON ((-126.7201 32.8…
```

## Data architecture

Since the v2026.09 releases each table’s bytes are **content-addressed**
objects that the release catalog points at, so a table unchanged between
releases is stored, and fetched, once:

``` R
gs://calcofi-db/ducklake/
├── releases/
│   ├── latest.txt            → v2026.09.06 (promoted only after test_release.qmd passes)
│   ├── versions.json
│   ├── RELEASES.md           # the database's NEWS file
│   └── v2026.09.06/
│       ├── catalog.json      # tables, row counts, objects[] (path + sha256), views
│       ├── metadata.json     # table/column descriptions, units, datasets
│       ├── relationships.json
│       ├── datasets.json, taxa.json, integrity.json
│       └── RELEASE_NOTES.md
└── tables/{table}/{hash}/…   # the parquet, one immutable object per table (or partition)
```

Never build a `releases/{v}/parquet/` path by hand:
[`cc_catalog()`](https://calcofi.io/calcofi4r/reference/cc_catalog.md) →
[`cc_release_sources()`](https://calcofi.io/calcofi4r/reference/cc_release_sources.md)
→
[`cc_read_parquet_sql()`](https://calcofi.io/calcofi4r/reference/cc_read_parquet_sql.md)
is how every table here is resolved, and you can hand that SQL fragment
to any DuckDB. Details: [Data
Access](https://calcofi.io/docs/data-access.html).

``` r

cat_ <- cc_catalog("latest")
src  <- cc_release_sources(cat_, "obs_env")
length(src$urls)                         # one https URL per partition
#> [1] 96
substr(cc_read_parquet_sql(src), 1, 120) # read_parquet([...], hive_partitioning = true)
#> read_parquet(['https://storage.googleapis.com/calcofi-db/ducklake/tables/obs_env/measurement_type=air_temp_c/c8abd34b9d7
```

## Documentation

- [Get Started](https://calcofi.io/calcofi4r/articles/calcofi4r.html)
  and the other articles
- [Function Reference](https://calcofi.io/calcofi4r/reference/)
- [**CalCOFI Docs**](https://calcofi.io/docs/) — data access, helpers,
  portals, API

## See also

- [**CalCOFI Explorer**](https://calcofi.io/explore/) — the browser app
  over the same release
- [**CalCOFI Schema**](https://calcofi.io/db-schema/) — per-release ERD,
  tables, columns (units + descriptions), datasets, and measurement-type
  registry
- [**CalCOFI Query**](https://calcofi.io/db-query/) — browser-only
  DuckDB-WASM playground against the public release Parquet

## Code of Conduct

This is an open-source project so your input is greatly welcomed! Please
note that the `calcofi4r` project is released with a [Contributor Code
of Conduct](https://calcofi.github.io/calcofi4r/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
