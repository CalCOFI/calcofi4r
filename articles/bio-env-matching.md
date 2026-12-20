# Matching biology to environment: query 75 years of ocean data, anywhere

## A new paradigm: the whole CalCOFI database, queryable from anywhere

CalCOFI has been sampling the California Current since 1949 — three
quarters of a century of co-located **biological** (net-tow
ichthyoplankton + zooplankton biomass) and **environmental**
(CTD-bottle) observations. Until recently, using that record for
cross-domain analysis meant *picking your friction*: a Postgres server
with credentials, an API account, or downloading every table in full and
joining them yourself.

It doesn’t anymore. Every CalCOFI release is now published as
**versioned, public Apache Parquet** on Google Cloud Storage — and
DuckDB can query it directly over HTTPS. **No credentials. No server. No
full download.** DuckDB reads only the columns and row groups your query
actually touches
([`cc_list_versions()`](https://calcofi.io/calcofi4r/reference/cc_list_versions.md)
lists each release with its tables, rows and size), and it runs the
*same engine* on:

| Where | How |
|----|----|
| **R**, on your laptop | this vignette |
| **Python**, on a notebook server | `import duckdb; con.sql(open('q.sql').read()).df()` |
| **shell**, on the command line | `duckdb < q.sql` |
| **a web browser**, no install | [**CalCOFI Query**](https://calcofi.io/db-query/) — left-side accordion of point-and-click forms (the three bio↔︎env wrappers + custom SQL + a free-form SQL shell + simple browse / spatial / temporal / per-dataset queries), all running DuckDB-WASM client-side. Or [shell.duckdb.org](https://shell.duckdb.org) for free-form SQL without CalCOFI context. |

Below we ask one cross-domain question — *how did Pacific sardine larvae
experience the 2014–2016 marine heatwave?* — answer it with a single
`calcofi4r` call, then unpack what makes that call **reproducible by
anyone in any of those environments**.

## One question, one call, 310 matched observations

[`cc_match_ichthyo_by_name()`](https://calcofi.io/calcofi4r/reference/cc_match_ichthyo_by_name.md)
joins ichthyoplankton tows to CTD-bottle measurements on the fly: a
temporal interval join (within `max_time_hr`) plus a great-circle
distance filter (within `max_dist_km`,
[`cc_distance_km_sql()`](https://calcofi.io/calcofi4r/reference/cc_distance_km_sql.md)),
one row per biological observation with the matched environmental value
averaged over the window. *Relaxed* matching widens the windows to 5 km
/ 72 hr.

``` r

library(calcofi4r)
library(dplyr)

# Pin to whatever release is current as this page is built, rather than to a
# literal written once. See "Version pinning" below for why a literal rots.
REL <- cc_latest_version()

d <- cc_match_ichthyo_by_name(
  scientific_name = "Sardinops sagax",
  env_var         = "temperature",
  date_min        = "2014-01-01",
  date_max        = "2019-12-31",
  relax_matching  = TRUE,
  version         = REL)

REL
#> [1] "v2026.12.19"
dim(d)
#> [1] 310  19
```

``` r

d |>
  select(scientific_name, life_stage, bio_datetime,
         bio_lon, bio_lat, bio_value,
         env_value, env_depth_m, n_env,
         dist_km, time_diff_hr) |>
  head(6)
#> # A tibble: 6 × 11
#>   scientific_name life_stage bio_datetime        bio_lon bio_lat bio_value
#>   <chr>           <chr>      <dttm>                <dbl>   <dbl>     <dbl>
#> 1 Sardinops sagax larva      2014-02-04 20:19:00   -118.    33.9      3.96
#> 2 Sardinops sagax larva      2014-02-04 21:18:00   -118.    33.9     12.8 
#> 3 Sardinops sagax egg        2014-02-05 03:06:00   -119.    34.0     51.1 
#> 4 Sardinops sagax larva      2014-02-05 03:06:00   -119.    34.0      7.3 
#> 5 Sardinops sagax egg        2014-04-07 12:03:00   -118.    33.2     10.6 
#> 6 Sardinops sagax larva      2014-04-07 22:55:00   -118.    33.5      4.3 
#> # ℹ 5 more variables: env_value <dbl>, env_depth_m <dbl>, n_env <dbl>,
#> #   dist_km <dbl>, time_diff_hr <dbl>
```

Each row is one net-haul observation of a sardine egg or larva, joined
to the nearest co-located CTD cast that measured temperature. The
`bio_*` columns describe the biology (`bio_value` is the standardized
larval tally, `bio_datetime` / `bio_lon` / `bio_lat` is where + when),
the `env_*` columns describe the matched temperature (`env_value` is the
mean of `n_env` bottle measurements within the match window,
`env_depth_m` is the mean sampling depth), and `dist_km` /
`time_diff_hr` are the realized offsets — all well inside the 5 km / 72
hr relaxed window.

### Which depths does the temperature come from?

The call above sets no depth bounds. Without `depth_m_min` /
`depth_m_max`, `env_value` is averaged over **all depths of the matched
cast**, from the shallowest measurement to the deepest. It is a
whole-cast mean, not the temperature at the surface. To match one layer,
bound it. Here is the same call for the top 10 m:

``` r

d_surface <- cc_match_ichthyo_by_name(
  scientific_name = "Sardinops sagax",
  env_var         = "temperature",
  date_min        = "2014-01-01",
  date_max        = "2019-12-31",
  depth_m_min     = 0,
  depth_m_max     = 10,
  relax_matching  = TRUE,
  version         = REL)

# the same observations, matched to two different layers
bind_rows(
  `all depths (no bounds)` = d,
  `0 to 10 m`              = d_surface,
  .id = "env_depths") |>
  group_by(env_depths) |>
  summarise(
    n_obs        = n(),
    mean_depth_m = round(mean(env_depth_m), 1),
    mean_temp_C  = round(mean(env_value), 1))
#> # A tibble: 2 × 4
#>   env_depths             n_obs mean_depth_m mean_temp_C
#>   <chr>                  <int>        <dbl>       <dbl>
#> 1 0 to 10 m                310          5.7        16.6
#> 2 all depths (no bounds)   310         88.7        13.4
```

For these observations the top 10 m is 3.2 °C warmer on average than the
whole cast. Neither value is wrong: the right layer depends on the
question, so choose the bounds deliberately and report them with your
results. The rest of this article keeps the unbounded match `d`, so the
temperatures in the figures below are whole-cast means.

## Where, when, how warm

``` r

library(ggplot2)
library(sf)

# California Current coastline from Natural Earth (already a Suggest for the pkg)
coast <- rnaturalearth::ne_countries(
  scale = "medium", returnclass = "sf",
  country = c("United States of America", "Mexico"))

d_yr <- d |>
  mutate(year = lubridate::year(bio_datetime)) |>
  sf::st_as_sf(coords = c("bio_lon", "bio_lat"), crs = 4326, remove = FALSE)

ggplot() +
  geom_sf(data = coast, fill = "gray92", colour = "gray70", linewidth = 0.2) +
  geom_sf(data = d_yr,
          aes(colour = env_value, shape = life_stage),
          size = 1.6, alpha = 0.85) +
  scale_colour_viridis_c(
    option = "inferno", direction = 1, name = "Temp\n(°C)") +
  scale_shape_manual(values = c(egg = 16, larva = 17), name = NULL) +
  scale_x_continuous(breaks = c(-124, -120)) +
  coord_sf(xlim = c(-126, -117), ylim = c(30, 38.5), expand = FALSE) +
  facet_wrap(~ year, ncol = 3) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "right",
        strip.text       = element_text(face = "bold"))
```

![Pacific sardine egg + larva observations across 2014–2019 (Q1–Q4), one
point per net haul, coloured by the matched CTD-bottle temperature.
2014–2016 was the Northeast Pacific marine heatwave (the \*Blob\*) and a
strong El Niño — the warmer reds dominate those
panels.](bio-env-matching_files/figure-html/map-1.png)

Pacific sardine egg + larva observations across 2014–2019 (Q1–Q4), one
point per net haul, coloured by the matched CTD-bottle temperature.
2014–2016 was the Northeast Pacific marine heatwave (the *Blob*) and a
strong El Niño — the warmer reds dominate those panels.

## Larvae vs. temperature

``` r

ggplot(d, aes(env_value, bio_value + 1, colour = life_stage)) +
  geom_jitter(alpha = 0.5, width = 0.0, height = 0.05, size = 1.6) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.9) +
  scale_y_log10() +
  scale_colour_manual(values = c(egg = "#1f78b4", larva = "#e31a1c"),
                      name = NULL) +
  labs(x = "Matched bottle temperature (°C)",
       y = expression(paste("Standardized larval tally + 1  ",
                            "(", log[10], ")"))) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "top")
```

![Standardized larval tally (log-scaled) versus matched bottle
temperature. A LOESS smoother by life stage suggests the heaviest hauls
fall in the cooler 11–14 °C band — typical sardine spawning conditions —
with relatively few observations in the warmest waters of the
heatwave.](bio-env-matching_files/figure-html/scatter-1.png)

Standardized larval tally (log-scaled) versus matched bottle
temperature. A LOESS smoother by life stage suggests the heaviest hauls
fall in the cooler 11–14 °C band — typical sardine spawning conditions —
with relatively few observations in the warmest waters of the heatwave.

## The signal of the heatwave, year by year

``` r

yearly <- d |>
  mutate(year = lubridate::year(bio_datetime)) |>
  group_by(year) |>
  summarise(
    n_obs        = n(),
    n_egg        = sum(life_stage == "egg"),
    n_larva      = sum(life_stage == "larva"),
    mean_temp_C  = round(mean(env_value), 2),
    range_temp_C = sprintf("%.1f – %.1f",
                           min(env_value), max(env_value)),
    median_tally = round(median(bio_value), 1),
    .groups      = "drop")

knitr::kable(yearly,
  caption = "Annual summary of matched sardine ichthyoplankton + temperature.")
```

| year | n_obs | n_egg | n_larva | mean_temp_C | range_temp_C | median_tally |
|-----:|------:|------:|--------:|------------:|:-------------|-------------:|
| 2014 |    81 |    27 |      54 |       14.88 | 10.4 – 20.5  |          8.1 |
| 2015 |    73 |    21 |      52 |       14.61 | 10.3 – 20.8  |         10.6 |
| 2016 |    28 |     6 |      22 |       13.45 | 8.9 – 20.0   |         10.6 |
| 2017 |    48 |    15 |      33 |       12.24 | 9.5 – 18.7   |         12.9 |
| 2018 |    51 |    17 |      34 |       11.32 | 9.7 – 14.7   |         26.2 |
| 2019 |    29 |    10 |      19 |       11.85 | 10.0 – 17.3  |         17.8 |

Annual summary of matched sardine ichthyoplankton + temperature.
{.table}

``` r

library(patchwork)

p1 <- ggplot(yearly, aes(year, mean_temp_C)) +
  geom_col(fill = "#cb181d", width = 0.65) +
  geom_hline(yintercept = mean(yearly$mean_temp_C),
             linetype = "dashed", colour = "gray40") +
  labs(x = NULL, y = "Mean matched\ntemp (°C)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

p2 <- yearly |>
  tidyr::pivot_longer(c(n_egg, n_larva),
                      names_to = "life_stage", values_to = "n") |>
  mutate(life_stage = sub("n_", "", life_stage)) |>
  ggplot(aes(year, n, fill = life_stage)) +
  geom_col(position = "stack", width = 0.65) +
  scale_fill_manual(values = c(egg = "#1f78b4", larva = "#e31a1c"),
                    name = NULL) +
  labs(x = "Year", y = "Matched hauls") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "top")

p1 / p2
```

![Annual mean matched temperature (top) and number of matched hauls
(bottom). 2014–2016 sits above the multi-year mean — the marine
heatwave + 2015–16 El Niño — and sardine hauls drop sharply through and
after that
period.](bio-env-matching_files/figure-html/yearly-plot-1.png)

Annual mean matched temperature (top) and number of matched hauls
(bottom). 2014–2016 sits above the multi-year mean — the marine
heatwave + 2015–16 El Niño — and sardine hauls drop sharply through and
after that period.

## How `cc_match_*` keeps it portable

Every helper attaches the **exact, fully-interpolated SQL** that
produced the result, plus query metadata, as attributes on the returned
data. That is the package’s reproducibility contract:

``` r

meta <- attr(d, "query_meta")
str(meta)
#> List of 6
#>  $ package_version: chr "1.36.0"
#>  $ release_version: chr "v2026.12.19"
#>  $ params         :List of 3
#>   ..$ max_dist_km: num 5
#>   ..$ max_time_hr: num 72
#>   ..$ join_method: chr "nearest_time"
#>  $ source_urls    : chr [1:107] "https://storage.googleapis.com/calcofi-db/ducklake/tables/obs_bio/618d9e6c9462b22b666e04ca/obs_bio.parquet" "https://storage.googleapis.com/calcofi-db/ducklake/tables/obs_env/measurement_type=air_temp_c/81f11165966cca572"| __truncated__ "https://storage.googleapis.com/calcofi-db/ducklake/tables/obs_env/measurement_type=alkalinity_rep1/04cb370a62dd"| __truncated__ "https://storage.googleapis.com/calcofi-db/ducklake/tables/obs_env/measurement_type=alkalinity_rep2/c100911ff9b3"| __truncated__ ...
#>  $ generated_at   : chr "2026-12-20 01:47:01 UTC"
#>  $ n_rows         : int 310
```

`meta$release_version` pins which release the result came from
(v2026.12.19 here). `meta$source_urls` is the full list of public GCS
parquet files the query reads. And `attr(d, "sql")` is the literal query
— no `dplyr` translation, no hidden state, ~90 lines of plain DuckDB
SQL:

``` r

sql <- attr(d, "sql")
length(strsplit(sql, "\n")[[1]])
#> [1] 110
```

``` r

cat(substr(sql, 1, 600), "\n…\n")
#> WITH bio AS (
#> SELECT
#>   o.obs_id::VARCHAR AS bio_id,
#>   o.datetime AS bio_datetime,
#>   o.longitude AS bio_lon,
#>   o.latitude AS bio_lat,
#>   o.measurement_value * shf.measurement_value / nullif(ps.measurement_value, 0) AS bio_value,
#>   o.measurement_value AS tally,
#>   o.taxon_key,
#>   t.scientific_name,
#>   t.worms_id,
#>   o.life_stage
#> FROM (SELECT obs_id, 'bio' AS realm, dataset_key, sample_key, grid_key, cruise_key,
#>        latitude, longitude, datetime, depth_min_m, depth_max_m,
#>        taxon_key, life_stage, measurement_type, value AS measurement_value,
#>        measurement_qual, measurement_prec, hex_id
#> FR 
#> …
```

To get the SQL *without* running it — e.g. to share, save into version
control, or hand to a colleague who works in Python — pass
`return_sql = TRUE`:

``` r

sql <- cc_match_ichthyo_by_name("Sardinops sagax", return_sql = TRUE)
writeLines(sql, "sardine_match.sql")
```

This is the same artifact the [CalCOFI Integrated
App](https://app.calcofi.io/db-viz-hex) ships in its data-download
bundle’s `query/` folder — re-run it anywhere, get identical rows.

## Run it from anywhere

Because the query is plain SQL against public Parquet, the **same
string** runs in any DuckDB client:

**Python**

``` python
import duckdb
con = duckdb.connect()
con.sql("INSTALL httpfs; LOAD httpfs; INSTALL spatial; LOAD spatial;")
df = con.sql(open("sardine_match.sql").read()).df()
```

**DuckDB CLI**

``` sh
duckdb -c "INSTALL httpfs; LOAD httpfs; INSTALL spatial; LOAD spatial;
$(cat sardine_match.sql)"
```

**A web browser, no install** — open [**CalCOFI
Query**](https://calcofi.io/db-query/), pick a tab (by name / by taxon /
zoo biomass / custom / SQL shell), fill the form, hit **Run**. The page
loads [DuckDB-WASM](https://duckdb.org/docs/api/wasm/overview.html) in a
worker thread, runs the *exact same* generated SQL (it imports a
JavaScript port of `calcofi4r/R/match.R`), and renders the rows — all
client-side. For arbitrary ad-hoc SQL with no UI at all,
[shell.duckdb.org](https://shell.duckdb.org) is DuckDB’s official WASM
shell. Try either on a phone if you like.

## Version pinning for archival reproducibility

If your analysis is going into a paper, pin the release:

``` r

d <- cc_match_ichthyo_by_name(
  "Sardinops sagax", env_var = "temperature",
  date_min = "2014-01-01", date_max = "2019-12-31",
  relax_matching = TRUE,
  version = "v2026.08.07")
```

Every URL inside `attr(d, "sql")` then carries that version, so the
query references **immutable Parquet** — a colleague re-running it gets
the same rows even after dozens of new releases have shipped. The
release version, the GCS URLs, the windows, and the join method are all
in `attr(d, "query_meta")`; ship that beside your figures and your
analysis is self-describing.

### Pin the package too, not just the data

This vignette used to pin `v2026.05.14` and stopped building, which is
worth recording rather than quietly fixing.

The release was still there. What was missing was `obs.parquet` *inside*
it: `v2026.05.14` predates the consolidation of the per-dataset tables
into the core `obs` / `sample` model, so it carries `ctd_cast`,
`bottle`, `dic_measurement` and the rest.
[`cc_match_bio_env()`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)
was later rewritten to query `obs`. The data was immutable exactly as
promised — the **code** moved to a schema that data does not have.

So immutable data is only half of reproducibility. Record the package
version beside the release version:

``` r

c(release = REL, calcofi4r = as.character(utils::packageVersion("calcofi4r")))
```

and restore both together ([renv](https://rstudio.github.io/renv/) or
`remotes::install_github("CalCOFI/calcofi4r@v1.5.1")` for the package).
A release number alone tells a future reader which bytes to fetch, not
which code could read them.

## Beyond `cc_match_ichthyo_by_name()`

The wrappers cover the most common cases:

- **[`cc_match_ichthyo_by_name()`](https://calcofi.io/calcofi4r/reference/cc_match_ichthyo_by_name.md)**
  — filter biology by scientific name (this vignette).
- **[`cc_match_ichthyo_by_taxon()`](https://calcofi.io/calcofi4r/reference/cc_match_ichthyo_by_taxon.md)**
  — filter by a WoRMS `worms_id` *and every descendant*, resolved by a
  recursive walk of the taxon tree on GCS. Replaces the old API’s
  ITIS-`path`-regex pattern.
- **[`cc_match_zooplankton_biomass()`](https://calcofi.io/calcofi4r/reference/cc_match_zooplankton_biomass.md)**
  — match net-tow displacement-volume biomass (`net.totalplankton` /
  `net.smallplankton`) to bottle measurements.

When you need a biological or environmental side the wrappers don’t
cover (a custom filter, an extra join, a different grouping), call the
core engine **`cc_match_bio_env(bio, env, ...)`** directly with your own
`SELECT` subqueries — see
[`?cc_match_bio_env`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)
for the column contract.

For the broader picture — what tables ship in a release, how to query
the hive-partitioned CTD profiles, and the relationship to the
Integrated App download bundle — see the [Data
Access](https://calcofi.io/docs/data-access.html) and [Matching
Helpers](https://calcofi.io/docs/helpers.html) chapters of the CalCOFI
documentation book.
