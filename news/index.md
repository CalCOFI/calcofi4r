# Changelog

## calcofi4r 1.36.0

- **Removed `cc_pg_connect()`, `cc_pg_tunnel()` / `cc_pg_tunnel_close()`
  and `cc_pg_attach()`** (added in 1.8.0). They connected to the CTD
  team’s multi-user PostgreSQL database on the CalCOFI server, which is
  being retired: the CTD team does not need it, and it never held an
  accepted flag. Everything the package reads comes from the public
  releases through
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  (DuckDB over Parquet, no account needed). The deprecated
  [`cc_db_connect()`](https://calcofi.io/calcofi4r/reference/cc_db_connect.md)
  now points only to
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md).
  `processx` is no longer a suggested dependency. Nothing else changes.

## calcofi4r 1.35.1

- **Loads against highcharter 12.6.0.** highcharter 12.6.0 (CRAN,
  2026-12-13) removed `hc_yAxis_multiples()`, so
  [`library(calcofi4r)`](https://calcofi.io/calcofi4r) stopped with
  “object ‘hc_yAxis_multiples’ is not exported by
  ‘namespace:highcharter’”.
  [`plot_ts()`](https://calcofi.io/calcofi4r/reference/plot_ts.md) now
  sets its two y axes itself, which gives the same chart under
  highcharter 0.9.x and 12.x. It also imports `hcaes` and `JS`, which it
  called without importing. A test checks that every highcharter import
  resolves and that
  [`plot_ts()`](https://calcofi.io/calcofi4r/reference/plot_ts.md)
  returns a `highchart` with two y axes.

## calcofi4r 1.35.0

- **[`cc_isopycnal_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_anomaly.md)
  reads the casts’ values from the release’s `isopycnal` table** when it
  uses the release’s baseline (v2026.11.14+, the defaults), instead of
  recomputing every cast from the 1 m bins. A pull over every cruise at
  many stations (Rasmus Swalethorp, 2026-11-17: all seasons 1993-2026 at
  the Fall 2026 stations) is now a read, and needs no `obs_ctd_full`: a
  plain
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  serves it. The values are the table’s, built by
  [`cc_isopycnal()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal.md)
  with the same rules, so the anomalies are unchanged (a tested
  equality). A cast the table lacks is computed from `obs_ctd_full` when
  the connection has it, and otherwise left out with a warning;
  `baseline = "compute"` still recomputes both from the 1 m bins.

## calcofi4r 1.34.0

- **[`cc_isopycnal_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_anomaly.md)
  reads the release’s baseline on density surfaces.** From release
  v2026.11.14 the `climatology` table carries the isopycnal baseline
  (cells with a `sigma_theta`, types `iso_*`), built from the release’s
  new `isopycnal` table by the same rules as the depth bins. When it is
  the baseline asked for (the release’s window, down casts, the default
  `surface_max_m` / `min_n`, surfaces and variables the release was
  built with), it is subtracted and only the casts asked for are
  computed; otherwise the baseline is computed from `obs_ctd_full` as
  before. The two give the same anomalies (to the release’s 1e-6
  rounding of the mean, a tested equality). New argument
  `baseline = c("auto", "release", "compute")`; new attribute `source`
  (`"release"` or `"computed"`).
- **New
  [`cc_isopycnal_type()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_type.md)
  /
  [`cc_isopycnal_variable()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_type.md)**:
  the release’s name for an isopycnal variable (`iso_` + the variable,
  e.g. `iso_depth_m`, `iso_temperature_ave`) and back.

## calcofi4r 1.33.0

- **[`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  adds tables missing from a cached release.** Through 1.32.0 a release
  already cached was returned as it was, so
  `cc_get_db(supplemental = TRUE)` on a release first opened without the
  supplemental tables came back without `obs_ctd_full`, and
  [`cc_isopycnal()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal.md)
  failed asking for `supplemental = TRUE`. Now any table asked for
  (`supplemental = TRUE`, or named in `tables`) that the cache lacks is
  bound into it, with a message naming it; a cache held read-only by
  another connection is an error saying so.
- **[`cc_isopycnal()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal.md)
  /
  [`cc_isopycnal_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_anomaly.md):
  the provider’s surfaces and spice.** The default `sigma` is 24.0 to
  27.0 by 0.2 plus 25.5 and 26.5, near the cores of the California
  Current and Undercurrent (Rasmus Swalethorp, 2026-11-13). New variable
  `spiciness0`, in the default `variables`: spice computed on each
  surface from the temperature and salinity interpolated there, by
  `calcofi4db::ctd_spice()`’s TEOS-10 recipe (`gsw_spiciness0()`), since
  the release carries spice only on the thinned series. It gets a
  baseline and an anomaly like the other variables. New import: `gsw`.

## calcofi4r 1.32.0

- **New
  [`cc_isopycnal()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal.md)**:
  for each CTD cast and each sigma-theta surface, the depth at which the
  cast reaches it and the temperature, salinity, oxygen and estimated
  nitrate on it, from the 1 m bins of `obs_ctd_full` (open the release
  with `cc_get_db(supplemental = TRUE)`). Sigma-theta is the flag-aware
  sensor-pair average (`calcofi4db::ctd_sigma_theta_ave()`), and a
  surface’s depth is the shallowest crossing, interpolated between the
  bracketing bins: the rule `calcofi4db::profile_threshold_depth()`
  applies to the nitracline, checked against it in the tests. `status`
  says why a surface has no depth (`at_surface`, `no_bracket`,
  `not_reached`, `no_data`). Default surfaces 24.0 to 27.0 by 0.2; the
  down cast of each occupation by default (`direction = "both"` for
  every cast).
- **New
  [`cc_isopycnal_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_isopycnal_anomaly.md)**:
  the same values against a baseline on the same surfaces, built like
  the release’s `climatology` (station, the cruise’s month or with
  `season = TRUE` its season, 1993-2013, at least 5 cruises). The
  anomaly of `depth_m` is the surface’s displacement, positive deeper.
  The baseline cells are returned as the `climatology` attribute.
- **New
  [`cc_bin_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_bin_anomaly.md)**:
  10 m bin means of any dataset in `obs_env` at stations, each against
  its own dataset’s row of the release’s `climatology` (monthly or
  seasonal), so the bottle series (1949-2021) and the CTD’s (1993 on)
  can be plotted as one time series without pooling their baselines.
  **New
  [`cc_layer_mean()`](https://calcofi.io/calcofi4r/reference/cc_layer_mean.md)**
  averages a layer per cast after interpolating each profile in depth,
  so a bottle cast at standard depths and a CTD cast are averaged over
  the same bins.

## calcofi4r 1.31.1

- [`cc_release_sources()`](https://calcofi.io/calcofi4r/reference/cc_release_sources.md)
  reads an object path once however often a catalog lists it. Releases
  v2026.11.04 to v2026.11.09 list 24 `obs_ctd_full` paths two or three
  times, so `cc_get_db(..., supplemental = TRUE)` read those cruises’
  rows two or three times. Pass `refresh = TRUE` to rebuild a cached
  database of those releases. New fixture `catalog_repeated_path.json`,
  shared byte for byte with calcofi4py.

## calcofi4r 1.31.0

- **New
  [`cc_diagram_viewer()`](https://calcofi.io/calcofi4r/reference/cc_diagram_viewer.md)**:
  an HTML dependency that gives every Mermaid diagram on a Quarto page
  (each `{mermaid}` block and each
  [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md)) the
  look and controls of the CalCOFI.io docs book’s figures. Labels are in
  Source Sans 3 and edges are curved. Each diagram sits in a viewer with
  +/−/reset controls, drag to pan, double-click to zoom and a
  full-screen button (Esc closes it). The mouse wheel zooms only in full
  screen. Quarto still draws the diagrams in the browser, so a page is
  the same on every machine and no headless browser runs at render time.
- [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md) in a
  Quarto document attaches
  [`cc_diagram_viewer()`](https://calcofi.io/calcofi4r/reference/cc_diagram_viewer.md)
  itself; call it directly only on a page with `{mermaid}` blocks and no
  ERD.

## calcofi4r 1.30.1

- **[`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md) in a
  Quarto document now renders through Quarto’s own Mermaid** (a
  `{mermaid}` block), the same on every machine. Previously
  `knit_print()` drew a PNG with `mmdc` where it was installed and
  otherwise fell back to the
  [`DiagrammeR::mermaid()`](https://rich-iannone.github.io/DiagrammeR/reference/mermaid.html)
  widget. That widget loads its own, much older Mermaid, which replaced
  Quarto’s and left every other `{mermaid}` diagram on the page as plain
  text. Outside Quarto the `mmdc` → DiagrammeR order is unchanged.

## calcofi4r 1.30.0

- **The cruise’s month is its median cast month, and the seasons are
  DJF/MAM/JJA/SON** (release v2026.11, calcofi4db 4.34.0; Rasmus
  Swalethorp 2026-10-16, Ben Best 2026-10-20).
  [`cc_transect_stations()`](https://calcofi.io/calcofi4r/reference/cc_transect_stations.md)
  stamps `month` from the release’s `cruise.month_median` (the key’s
  `YYYY-MM` on an older release) and
  [`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)
  keys on it;
  [`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)’s
  computed arm and
  [`cc_cast_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_cast_anomaly.md)
  read the same column; `cc_climatology(season = TRUE)` pools and labels
  the meteorological seasons, 1 = DJF (December with the following
  January and February) … 4 = SON. New
  [`cc_cruise_month()`](https://calcofi.io/calcofi4r/reference/cc_cruise_month.md),
  [`cc_season()`](https://calcofi.io/calcofi4r/reference/cc_cruise_month.md),
  [`cc_season_label()`](https://calcofi.io/calcofi4r/reference/cc_cruise_month.md).

## calcofi4r 1.29.0

- [`cc_match_bio_env()`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)
  and its wrappers
  ([`cc_match_ichthyo_by_name()`](https://calcofi.io/calcofi4r/reference/cc_match_ichthyo_by_name.md)
  and the rest) measured distance with
  `ST_Distance_Sphere(ST_Point(lon, lat), …)`, which DuckDB 1.x reads as
  `[latitude, longitude]`, so a north-south separation came out at
  roughly half its length. One degree of latitude at 34°N measured 55.6
  km instead of 111.2 km, and `max_dist_km` let through env casts up to
  about twice as far as asked. DuckDB 2.0 refuses the call outright.
  Distances now come from the new exported
  [`cc_distance_km_sql()`](https://calcofi.io/calcofi4r/reference/cc_distance_km_sql.md),
  a plain-SQL haversine (radius 6,371.0088 km) that gives the same
  answer on every DuckDB version and needs no spatial extension. The
  legacy `merge_sp_env()` path had the same call and is fixed the same
  way. **Matches made before 1.29.0 can differ:** expect fewer env casts
  per tow at the same `max_dist_km`, and larger `dist_km`.

## calcofi4r 1.28.1

- **[`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)
  joins the baseline on the station (`site_key`), not its grid cell.** A
  kept grid cell holds 2–4 stations and the climatology is grained on
  the station with `grid_key` as its modal cell, so the `grid_key` join
  returned each section row once per station sharing the cell, each with
  another station’s baseline.
  [`cc_transect_stations()`](https://calcofi.io/calcofi4r/reference/cc_transect_stations.md)
  now carries `site_key`; a baseline without it (a release before
  v2026.09.2x) still joins on `grid_key`.

## calcofi4r 1.28.0

- **New
  [`cc_cast_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_cast_anomaly.md)**:
  per-cast anomalies of the derived CTD products (mixed-layer depths,
  chlorophyll-maximum depth and value, integrated chlorophyll). Each
  cast’s value sits beside the release’s baseline for its station and
  its cruise’s month, and the difference is returned. A cast with no
  baseline is `NA`, never 0. Needs a release built with calcofi4db \>=
  4.24.0, whose `climatology` has per-cast cells (`depth_bin` NULL).
- **`cc_climatology(season = TRUE)`** returns the seasonal baseline: the
  quarter of the cruise’s month (Q1 Jan–Mar … Q4 Oct–Dec), on each month
  of the quarter under the same column names, so
  [`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)
  uses it unchanged. It reads the release’s `season_*` columns or
  computes the same thing. A new `period` attribute says which baseline
  the result is.
- [`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)
  skips release rows whose monthly `clim_mean` is NULL (a month that has
  only a seasonal baseline) and per-cast cells.
- [`cc_qual_ok()`](https://calcofi.io/calcofi4r/reference/cc_qual_ok.md)
  /
  [`cc_qual_ok_sql()`](https://calcofi.io/calcofi4r/reference/cc_qual_ok_sql.md)
  are unchanged, and the docs and a test now state that CTD code `4` (a
  negative corrected value set to 0) is kept.

## calcofi4r 1.27.0

- **Maps draw CARTO’s basemaps from vector tiles.** CARTO’s raster
  basemaps (leaflet’s `CartoDB.*` providers, the first two of mapview’s
  default basemaps) draw an “API KEY REQUIRED” watermark on every tile
  since Sep 2026; its vector GL styles do not. New
  `cc_vector_basemap(map)` takes a leaflet or mapview map and draws each
  CARTO raster layer on the page from the same basemap’s vector style
  (maplibre-gl + maplibre-gl-leaflet), keeping the provider names,
  groups and layer control; other tile layers pass through.
  [`cc_vector_basemap_page()`](https://calcofi.io/calcofi4r/reference/cc_vector_basemap_page.md),
  called once in a notebook, does the same for every map on the page;
  [`cc_vector_basemap_deps()`](https://calcofi.io/calcofi4r/reference/cc_vector_basemap_deps.md)
  gives the HTML dependencies for a Shiny `ui`; and
  [`cc_basemap_style()`](https://calcofi.io/calcofi4r/reference/cc_basemap_style.md)
  the style URL for a MapLibre or Plotly map. maplibre-gl 5.24.0 and
  maplibre-gl-leaflet 0.1.4 ship in the package (Quarto takes only
  on-disk dependencies).
- [`map_raster()`](https://calcofi.io/calcofi4r/reference/map_raster.md)
  draws on vector CARTO Positron; its Stamen Toner Lite tiles had moved
  behind a key (Stadia, 2023).
- The Get started vignette’s maps use
  [`cc_vector_basemap()`](https://calcofi.io/calcofi4r/reference/cc_vector_basemap.md).

## calcofi4r 1.26.0

- **[`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)
  matches the cruise’s month, not the date a station was occupied.** The
  month is the one `cruise_key` designates (`YYYY-MM-NODC`); the date
  only when the key does not parse. CalCOFI 2607 (`2026-07-3322`) worked
  line 93.3 inshore of station 50 on 30 June, and matched on the
  calendar month those stations found no (June) baseline.
  [`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)’s
  computed path files observations the same way, as calcofi4db 4.22.0’s
  `build_climatology()` does for the release table.

## calcofi4r 1.25.0

### The CalCOFI grid is rebuilt from the official station positions (CalCOFI/workflows#130)

- **`cc_grid` is now one cell per official station, beside the previous
  cells it keeps.** 113 station cells: the Voronoi tessellation of the
  positions on <https://calcofi.org/sampling-info/station-positions/>
  (the nine SCCOOS inshore stations included), confined to the cells of
  the previous grid it replaces, so an outer station’s cell stops where
  the previous grid stopped (20 nautical miles beyond line 93.3, at line
  95.0). And 112 kept cells: the previous cells whose label lies more
  than 20 nautical miles outside the official pattern, with their own
  boundaries and keys, so a historical position keys as it always did
  (line 96.7 stays in the line-100 cells). Both end at the OpenStreetMap
  coastline. Before, cells were Voronoi polygons of an idealized lattice
  and an inshore cell held two to four real stations. `cc_grid_ctrs` is
  now each cell’s station (on its line by construction) rather than the
  centroid of its largest polygon, and `cc_grid_zones` is the new cells
  dissolved.
- **A key is not a cell across the two grids.** 84 of the 113 station
  cells reuse a key whose polygon changed (`st30-ln90` was the cell of
  four stations and is now the cell of 90.0 30.0), 22 keys retire and 29
  are new (`st26.7-ln93.3`, `st27.7-ln90`, `st26.4-ln93.4`, …). Map
  between them with the release’s `grid_crosswalk` table, never by name.
  The 112 kept cells are the same water under the same key, but for
  their coast side.
- **Column changes in `cc_grid` / `cc_grid_ctrs`**: `sta_lin` and
  `sta_pos` are doubles (they were integers, so line 76.7 read 76 and
  93.3 read 93); new `grid_key` (the release key), `sta_type` (`"ROS"`,
  `"SCCOOS"`, `NA` for a kept cell) and `sta_source` (`"official"` or
  `"previous"`); `zone_key` is a plain character; `sta_key` is unique
  (the previous grid had `"90,120"` twice). A station cell is one
  polygon (one, `st53-ln60`, keeps 21 km2 of Tomales Bay as a detached
  part); a kept cell is the previous cell, in as many pieces as it was.
  `cc_grid_zones`’ `sta_lin_*` / `sta_pos_*` are doubles.
- New `cc_grid_key(lon, lat, grid = cc_grid)`: the cell a position falls
  in, by the rule `calcofi4db::assign_grid_key()` applies in DuckDB
  (planar longitude/latitude; on a shared edge, the key that sorts
  first), so R and the database agree on every position.
- New
  [`cc_grid_build()`](https://calcofi.io/calcofi4r/reference/cc_grid_build.md),
  [`cc_grid_land_prep()`](https://calcofi.io/calcofi4r/reference/cc_grid_land_prep.md)
  and
  [`cc_grid_zones_build()`](https://calcofi.io/calcofi4r/reference/cc_grid_zones_build.md):
  the build itself, exported so it is tested and so a variant can be
  measured beside the shipped grid. The rules (extent; kept or replaced
  by the 20 nautical mile rule; kept cells as they were; the station
  tessellation confined to the replaced region; pockets cut off by land
  joining the station cell they share water with; gap water joining the
  cell it is nearest to; sites; attributes) are in
  [`?cc_grid_build`](https://calcofi.io/calcofi4r/reference/cc_grid_build.md),
  and what the rules could not attach is returned as `cases`.
- New datasets: `cc_station_positions` (the official table),
  `cc_grid_v1` (the previous grid, with the keys every release through
  v2026.10.01 carries) and `cc_grid_land` (the land mask: OpenStreetMap
  land polygons, islets under 1 km2 dropped, coastline pulled back 300 m
  and simplified to 100 m). With them
  [`cc_grid_build()`](https://calcofi.io/calcofi4r/reference/cc_grid_build.md)
  reproduces `cc_grid` from the package alone, and a test asserts it.
- `data-raw/cc_grid.R` is rewritten to build every grid dataset from
  those inputs with no hand edits; the previous script (a PostGIS table
  and a hand-drawn sliver file) is kept as `data-raw/cc_grid_v1.R`.
  `cc_places`’ six “CalCOFI Zones” are re-cut from the new zones.
- `cc_transect_stations(line = 93.3)` reads the release’s `grid`, so
  against a release with the new grid it no longer returns casts at the
  SCCOOS station 93.4 26.4 (its own line and cell), and the inshore
  stations of a line are separate columns instead of one cast per shared
  cell.

## calcofi4r 1.24.2

- [`cc_catalog()`](https://calcofi.io/calcofi4r/reference/cc_catalog.md)
  resolves `"latest"` through `CALCOFI_RELEASE_VERSION` and reads the
  catalog under `CALCOFI_RELEASE_PREFIX` like every other resolver (it
  still hardcoded `ducklake/releases`, so the README gate of the first
  staging run with `package_examples` 404’d on the release it was
  testing). Under an override prefix a version that is not there — a
  pinned historical release such as the README’s
  `cc_get_db("v2026.08.25")` — is read from the promoted prefix.
- [`cc_list_versions()`](https://calcofi.io/calcofi4r/reference/cc_list_versions.md)
  always returns its documented `doi` and `consolidated` columns (NA /
  FALSE when the manifest lacks them, as a staging bucket’s does), so
  `select(…, doi, …)` never errors.

## calcofi4r 1.24.1

- [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md) accepts
  a composite primary key (a character vector in `rels$primary_keys`),
  which `relationships.json` has carried for `sample_spatial`,
  `spatial_attribute`, `taxon_group` and `climatology` since calcofi4db
  4.7.0; the `combined_schema` chunk of `release_database.qmd` errored
  on `cname == pks[[tbl]]` (“‘length = 2’ in coercion to ‘logical(1)’”)
  on 2026-09-10.

## calcofi4r 1.24.0

### The README’s examples are tests

- `README.Rmd` is knit for real — every chunk executes against the
  promoted release — by `tests/testthat/test-readme.R`, and the CalCOFI
  database release pipeline (`CalCOFI/workflows` `test_release.qmd`)
  knits it against each new release *before* promoting it. The README
  had drifted to a schema no release has had since the core
  consolidation (`ichthyo`, `casts`, `bottle_measurement`, `species_id`,
  `datetime_utc`) because its chunks were `eval = FALSE`; the Python
  sibling’s first example failed the same way in a researcher’s hands on
  2026-09-09. The rewritten README covers connect,
  [`cc_query()`](https://calcofi.io/calcofi4r/reference/cc_query.md),
  dbplyr, the readers, quality flags, bio–env matching, versions,
  citation and the content-addressed layout; the deprecated `get_*()`
  API section is gone (the API is being phased out; the functions
  remain).
- `CALCOFI_RELEASE_VERSION` and `CALCOFI_RELEASE_PREFIX` environment
  variables redirect what `"latest"` resolves to and the releases prefix
  (`ducklake/releases`), for that pipeline (a not-yet-promoted release,
  a staging bucket). Every release path in the package now goes through
  them; users never set them.
- The view template `casts_extra` (on the retired `casts` table,
  `datetime_utc`, `lat_dec`) is replaced by `sample_extra`, the same
  derived calendar and degree–minute columns on `sample` (`datetime`,
  `latitude`, `longitude`).
  [`cc_list_view_templates()`](https://calcofi.io/calcofi4r/reference/cc_list_view_templates.md)
  reports the new name.
- Reference examples that still named the retired tables
  ([`get_raster()`](https://calcofi.io/calcofi4r/reference/get_raster.md),
  [`get_timeseries()`](https://calcofi.io/calcofi4r/reference/get_timeseries.md),
  [`get_oceano_var_aoi()`](https://calcofi.io/calcofi4r/reference/get_oceano_var_aoi.md),
  [`cc_query()`](https://calcofi.io/calcofi4r/reference/cc_query.md),
  [`cc_read_ichthyo()`](https://calcofi.io/calcofi4r/reference/cc_read_ichthyo.md),
  [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md),
  [`cc_erd_color_map()`](https://calcofi.io/calcofi4r/reference/cc_erd_color_map.md))
  now read `obs_env` / `obs_bio` / `sample`.

## calcofi4r 1.23.0

### `cc_climatology()` keys on the station, not the grid cell

- The computed baseline is grained on `sample.site_key` (the real
  station, joined through `sample_key`; `obs` carries only the grid
  cell) and returns `site_key` first with `grid_key` beside it as the
  station’s modal cell — the grain `calcofi4db::build_climatology()`
  moved to in 4.8.0 and the release table carries from v2026.09.2x. The
  inshore grid cells hold 2–4 stations occupied every cruise
  (`st30-ln90` = 90.30, 90.28, 90.27.7, 88.5/30.1), so the cell-grained
  baseline blended stations 15–30 km apart. Reading an older release’s
  table (grid grain) still works; `site_key` is simply absent there.
  Computing now requires `sample` beside `obs` and says so.

## calcofi4r 1.22.0

### `cc_interpolate()` gains the Explorer’s site grain

- `cc_interpolate(nmax = 0)` — `nmax > 0` (the Explorer’s *every site*
  grain uses 24) fits the `nmax` nearest points within `3 * mask_km` per
  cell instead of one global system: one small solve each, which returns
  the value and its error together; the variogram then fits on at most
  2,000 points and the leave-one-out error runs on at most 500, both
  drawn by a seeded generator shared byte-for-byte with the browser and
  `calcofi4py`. `$fit` carries `nmax`, `n_loo` and `n_fit`. Not for
  `"tps"`. The shared fixture gained the two local cases.

## calcofi4r 1.21.0

### The Explorer’s Contours lens, as a function

- New
  `cc_interpolate(pts, method = c("ok", "idw", "tps"), cell_deg = 0.06, mask_km = 60, se = TRUE)`
  — the **same algorithm as `calcofi.io/explore`’s Contours lens** (and
  `calcofi4py.interpolate()`), so a surface made in R matches the map
  cell for cell: ordinary kriging with a fitted exponential variogram
  and the kriging SD as its error, inverse-distance weighting (the
  superseded Contour Explorer’s parameters, no error), or a thin-plate
  spline with GCV smoothing and its standard error; a grid whose rows
  are evenly spaced in Web-Mercator y, blank beyond `mask_km` of every
  point; the leave-one-out RMSE and the fit in `$fit`. Pinned by the
  shared fixture `tests/testthat/fixtures/contour_fixture.json`, written
  by the browser’s own code.
- New `cc_interpolate_rast(s)` — that surface as a `terra` raster in
  EPSG:3857 (`value` + `se`).

## calcofi4r 1.20.0

### Brand v2 reaches the body of a bslib app, not just its header

- **[`cc_brand_head()`](https://calcofi.io/calcofi4r/reference/cc_brand_head.md)
  now maps bslib’s `--bs-*` tokens onto the brand’s** for both themes
  (ground, panels, border, type, muted, UCSD Blue accent and the brand
  type family), plus the navbar / card / sidebar grounds and
  `.btn-primary`. `theme.css` paints the `.cc-header`, but Bootstrap
  paints everything else from its own variables, and nothing had bridged
  them: every bslib app’s dark mode was Bootstrap’s `#1d1f21` near-black
  under a navy header, in Open Sans. An app’s own later `<style>` on the
  same selector still wins.
- The `ctd-temperature-anomalies` vignette calls
  `cc_climatology(min_cruises =)` — it still passed `min_n`, removed in
  1.14.0, so the pkgdown site had not rebuilt since 2026-09-04 and was
  serving brand v1.

### `cc_datasets()` reads the dataset-catalog record (plan 2026-09-05, WS-P2)

- **New `cc_datasets(version, what, base_https)`** reads a release’s
  `datasets.json` (`calcofi4db::build_dataset_catalog()`, calcofi4db \>=
  4.1.0) into a tibble, one row per record — `what = "datasets"`
  (default, the integrated datasets), `"holdings"` (known but not yet in
  the database) or `"reference"` (cruises, stations, spatial layers).
  `distributions`, `registrations`, `keywords`, `tables`, `objects`
  arrive as list-columns; `provider`, `category`, `attribution`,
  `links`, `coverage`, `status` as nested data frames. Errors naming the
  version when a release predates the catalog, rather than returning an
  empty table.
- **New `cc_dataset_page_url(dataset_key)`** — the one place a
  `https://calcofi.io/datasets/{key}/` URL is built from a key; every
  consumer that names a dataset should call this instead of hard-coding
  the pattern.
- **`cc_cite(format = "text")` gains a `Page:` line** on every entry —
  the dataset’s own catalog page, or
  `https://calcofi.io/datasets/release/` for the release citation.
  `format = "bibtex"` / `"csl"` are unchanged.
- Mirrors `calcofi4py.cc_datasets()` / `catalog.cc_dataset_page_url()`
  (calcofi4py 0.7.0) byte-for-byte over the shared fixture
  `tests/testthat/fixtures/datasets_sample.json`.

## calcofi4r 1.18.0

### Brand v2 — the SIO look, light by default (flipped fleet-wide 2026-09-04)

- **[`cc_brand_head()`](https://calcofi.io/calcofi4r/reference/cc_brand_head.md)
  /
  [`cc_brand_header()`](https://calcofi.io/calcofi4r/reference/cc_brand_header.md)
  emit brand v2** (`https://calcofi.io/brand/v2/`): the font preloads +
  `fonts.css` (Source Sans 3, Teko), v2’s pre-paint snippet, and the
  horizontal lockup (`logo_calcofi_h*.svg`, sized by `theme.css`) in
  place of the 32 px mark. New `cc_brand_head(scale = "app" | "page")`
  emits `<meta name="cc-scale" content="app">` (the default — the
  compact scale a Shiny app wants);
  [`cc_brand_header()`](https://calcofi.io/calcofi4r/reference/cc_brand_header.md)’s
  `mode` defaults to `"light"`.
- **[`cc_theme()`](https://calcofi.io/calcofi4r/reference/cc_theme.md)
  defaults to `"light"`** and honours the `cc_theme` cookie only beside
  its `cc_theme_src=user` marker (v2’s persistence rule: a v1 page’s
  dark default can never leak in).
  **[`cc_is_dark()`](https://calcofi.io/calcofi4r/reference/cc_is_dark.md)
  defaults to `FALSE`** before the switch reports.
- **[`cc_plot_colors()`](https://calcofi.io/calcofi4r/reference/cc_plot_colors.md)
  carries v2’s tokens** (navy `#182b49` type / `#00629b` accent on
  white; `#e9edf3` / `#4fb6e6` on the navy dark ground);
  [`cc_plot_colors()`](https://calcofi.io/calcofi4r/reference/cc_plot_colors.md),
  [`cc_plotly_theme()`](https://calcofi.io/calcofi4r/reference/cc_plotly_theme.md)
  and
  [`cc_ggplot_theme()`](https://calcofi.io/calcofi4r/reference/cc_ggplot_theme.md)
  default to `is_dark = FALSE`.
- pkgdown site on brand v2 (light first, the lockup in the navbar).

## calcofi4r 1.17.0

### `obs` is a catalog view over `obs_bio` + `obs_env` (pre-release plan D-S1)

- **[`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  creates every view a release’s `catalog.json` carries** (`views`: name
  → SQL over `{{table}}` tokens; calcofi4db 3.31.0) after the tables it
  reads, in the same transaction. `obs` is the first: the UNION ALL over
  `obs_bio` + `obs_env` that reconstructs its 18 columns under their
  original names, so `FROM obs` keeps working while the observation rows
  ship once, as the pair. A deprecated table’s own objects (`obs` still
  ships them this release) are read only when the view’s sources are not
  loaded; naming a view in `tables =` pulls in the tables it reads
  (`tables = "obs"` loads `obs_bio`, `obs_env` and the view). The
  connect message says which.
- **`cc_catalog_views(catalog)`**, **`cc_view_tables(sql)`**,
  **`cc_view_sql(catalog, name, rp)`** — the view map, a view’s source
  tables, and its SQL with every token replaced by `rp(table)` (a quoted
  identifier by default, or a `read_parquet(...)` for a connection
  without the tables).
- **[`cc_release_sources()`](https://calcofi.io/calcofi4r/reference/cc_release_sources.md)
  errors clearly for a view**
  (`'obs' is a view … not a table with parquet objects`) and reports
  `deprecated` / `replaced_by` / `removed_in` for a table the catalog
  deprecates. `cc_match_*()` SQL (`.cc_read_parquet()`) expands a view
  to its parenthesised SQL over the objects it reads — 1:1 with db-query
  `lib/release.js`.
- **Consumers:** `SELECT * FROM obs` through
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  now returns the columns in `obs`’s table order (`dataset_key` third),
  where a remote view over the hive partitions returned it last;
  `obs.depth_min_m` / `depth_max_m` of an ichthyoplankton row is its
  tow’s span (482,250 rows that were NULL); `obs_bio` / `obs_env` are
  default tables (`sample_root` stays supplemental). Fixture catalogs
  (`tests/testthat/fixtures/catalog_canonical.json`, new
  `catalog_view_only.json`) are byte-identical with calcofi4py’s and
  db-query’s.

### `cc_cite()` — the attribution contract’s read side (plan 2026-09-03, WS-A2)

- **`cc_cite(x = NULL, version = "latest", format = c("text", "bibtex", "csl"), con = NULL)`**
  reads a release’s `dataset` table (`citation_main`, `license`, `doi`,
  `acknowledgement` — calcofi4db ≥ 3.30.0’s attribution contract) and
  its `catalog.json` `citation`, and formats them for a paper, a DMP or
  a `.bib` file: the release citation first, then one entry per dataset
  — every dataset in the release (`x = NULL`, alphabetical
  `dataset_key`), a character vector of `dataset_key`, or a data frame
  carrying one (so `cc_cite(cc_read_obs(...))` cites exactly what a
  query touched). An unknown `dataset_key` errors naming it.
- `format = "text"` appends a `License:` line (+ URL for a `custom`
  license), `DOI:` and `Acknowledgement:` lines to each dataset’s
  `citation_main`; `format = "bibtex"` builds one `@misc{...}` per entry
  **offline**, from the same fields — `resolve = TRUE` is the only
  network path, fetching a DOI’s own BibTeX from `doi.org` (falling back
  to the offline entry on failure); `format = "csl"` returns one
  CSL-JSON `"dataset"` item per entry.
- A release frozen before the attribution contract carries no
  `catalog.json` `citation`;
  [`cc_cite()`](https://calcofi.io/calcofi4r/reference/cc_cite.md)
  computes the same wording `calcofi4db::release_citation()` would have
  written, and says so on the result’s `source` attribute (`"release"`
  vs `"computed"`, mirroring \[cc_climatology()\]’s `source`) rather
  than erroring or citing nothing.
- Software citation stays separate: `citation("calcofi4r")` (from
  `DESCRIPTION`).
  [`cc_cite()`](https://calcofi.io/calcofi4r/reference/cc_cite.md) is
  for the data. `calcofi4py.cc_cite()` mirrors this byte-for-byte
  (`tests/testthat/fixtures/cite_text.txt` / `cite_bibtex.txt` /
  `cite_csl.json`, generated from a synthetic three-dataset table — one
  with a DOI + CC-BY-4.0, one `custom` license, one with an
  acknowledgement — copied byte-identical into calcofi4py).
- **A release frozen before the attribution contract cites without
  erroring.** `.cc_cite_rows()` selected `license_url`, `doi` and
  `acknowledgement` by name, so on v2026.08.25’s 18-column `dataset`
  table (calcofi4db \< 3.30.0) every
  [`cc_cite()`](https://calcofi.io/calcofi4r/reference/cc_cite.md) call
  was a DuckDB binder error instead of a citation. It now reads the
  columns the table has
  ([`DBI::dbListFields()`](https://dbi.r-dbi.org/reference/dbListFields.html))
  and treats an absent one as empty — the entry simply has no `DOI:` /
  `Acknowledgement:` line (found by WS-A4; tested against a
  legacy-shaped `dataset` table, `test-cite-legacy.R`).

## calcofi4r 1.16.0

### The bathymetry every position is inside (D29)

- **[`cc_bathy()`](https://calcofi.io/calcofi4r/reference/cc_bathy.md)**:
  the published crop `gebco_2025_calcofi.tif` was re-cut from lon −127 →
  −116.8 × lat 29.3 → 38.4 (Float32, 4.3 MB) to **lon −165 → −100 × lat
  15 → 56** (Int16 COG, ~129 MB) so that **every released bottle /
  PIC-zooplankton / CUFES / dungeness / DIC / euphausiid position
  samples a real depth** — 360,568 positions (24.7 %) were outside the
  old crop and read `NA` in silence. A cached copy now refreshes itself
  when its size no longer matches the published object (one `HEAD` per
  session; offline keeps the cache), so **the first call after this
  release re-downloads ~129 MB**.
- **`cc_bathy(remote = TRUE)`** reads the object in place over
  `/vsicurl/` — GDAL fetches only the blocks a query touches, so
  sampling a few far-field points needs no download at all.
- **`cc_bathy(extent = "full")`** answers the whole GEBCO source tile
  (lon −180 → −90 × lat 0 → 90, published as
  `gebco_2025_sub_ice_n90_w180_e90_cog.tif`), converted on read to the
  same positive-down / land-0 `depth_m` convention.
- **[`cc_bathy_depth()`](https://calcofi.io/calcofi4r/reference/cc_bathy_depth.md)
  warns** — count and bounding box — when positions fall outside the
  raster’s extent, instead of returning `NA` for them silently.

## calcofi4r 1.15.0

### One climatology for every anomaly

- **[`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)**
  returns the release’s own **`climatology`** table when the connection
  has one and `years` is its window (attribute `source = "release"`;
  `calcofi4db::build_climatology()` ≥ 3.26.0, shipped from the 2026-09
  releases) — the same cells ctd-transects and the CalCOFI Explorer
  subtract — and otherwise computes the identical definition from `obs`
  (`source = "computed"`). The definition changed with it: **10 m floor
  depth bins** (was 5 m rounded; the released CTD series is thinned to a
  10 m grid, so 5 m off-grid bins sampled only the profile’s inflection
  points), and the floor is **`min_cruises` distinct cruises** (default
  3; was `min_n` observations — a nearshore grid cell holds several
  stations’ casts from one cruise). Returns `n_cruises` too.
- **[`cc_transect_section()`](https://calcofi.io/calcofi4r/reference/cc_transect_section.md)**
  bins depth by the same 10 m floor bins (`depth_bin = 10`, labelled by
  the shallow edge), so
  [`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)
  joins the release’s cells exactly. Pass `depth_bin = 5` for the old
  width (still floor, not round).

## calcofi4r 1.14.2

- **[`cc_feedback_script()`](https://calcofi.io/calcofi4r/reference/cc_feedback_script.md)**
  also mails the **submitter** a copy of their report when they gave an
  email — the same text, screenshot inline and view link, with a
  thank-you line and the public issue URL — as a separate message, so
  the team’s recipient list is never exposed. Redeploy the Apps Script
  to pick it up.

## calcofi4r 1.14.1

- **[`cc_feedback_script()`](https://calcofi.io/calcofi4r/reference/cc_feedback_script.md)**
  mails the screenshot **inline** (`MailApp` `inlineImages`, `cid:shot`,
  linked to the view URL) so the annotated view is in the message
  itself; the Drive link stays as the archive copy. Redeploy the Apps
  Script (paste the regenerated `Code.gs`) to pick it up.

## calcofi4r 1.14.0

### In-app feedback endpoint (`cc_feedback_script()`)

- **[`cc_feedback_script()`](https://calcofi.io/calcofi4r/reference/cc_feedback_script.md)**
  generates the Apps Script for a *CalCOFI app feedback* Sheet — the
  sibling of
  [`cc_apps_script()`](https://calcofi.io/calcofi4r/reference/cc_apps_script.md)
  (the usage log): an app POSTs
  `{app, url, release, viewport, theme, text, email, image}` as
  `text/plain` JSON; per submission the script writes the PNG to a Drive
  folder, appends a row to the `feedback` tab, mails every address in
  the Sheet’s **`recipients`** tab (edit a cell, no redeploy) and files
  a **public GitHub issue** in the app’s repo with the view URL, the
  text and the screenshot committed under `feedback/<id>.png` — never
  the submitter’s email, which stays in the Sheet. A `GITHUB_TOKEN`
  script property enables the issue; without it the step is skipped and
  the row says so. Honeypot + hourly cap against spam. Built for the
  CalCOFI Explorer’s annotated-screenshot feedback dialog (explorer UI
  plan D17); the Shiny apps can reuse it.
- **[`cc_feedback_header()`](https://calcofi.io/calcofi4r/reference/cc_feedback_header.md)**
  — the `feedback` tab’s exact first row, so the Sheet, the script and
  the client cannot drift.

## calcofi4r 1.13.1

### `cc_get_db()` never hands back an empty database

- **`httpfs` is installed (once) and loaded explicitly** on every
  connection, before any view is created and on the cached path too. It
  used to rely on DuckDB autoloading, which only loads an extension that
  is *already installed* — true on a laptop that has ever read an https
  parquet, false on a fresh CI runner or a first install. The legacy
  `s3://` glob of a partitioned table happened to route through the
  anonymous-S3 setup that installs it; the first content-addressed
  release (v2026.08.25) had no glob left, and from that day every remote
  view on the pkgdown runner failed to bind.
- **A table that fails to load is an error** naming the table and
  DuckDB’s message — never a per-table
  [`warning()`](https://rdrr.io/r/base/warning.html), which a vignette’s
  `warning = FALSE` hid until `cc_describe_table("obs")` reported
  `Table 'obs' not found` three chunks later. The views are created in
  one transaction, so a failed call leaves no partial
  `calcofi_{version}.duckdb` for the next call to return as “cached”. A
  `tables =` selection that matches nothing is an error too.
- [`cc_list_tables()`](https://calcofi.io/calcofi4r/reference/cc_list_tables.md),
  [`cc_describe_table()`](https://calcofi.io/calcofi4r/reference/cc_describe_table.md)
  and
  [`cc_list_measurement_types()`](https://calcofi.io/calcofi4r/reference/cc_list_measurement_types.md)
  accept `con =` to reuse an open connection (as
  [`cc_get_dm()`](https://calcofi.io/calcofi4r/reference/cc_get_dm.md)
  already did); the vignette passes its own.
- pkgdown CI smoke-tests
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  with warnings visible before building the site.

## calcofi4r 1.13.0

### Effort and denominators (plan D8)

- [`cc_density_sql()`](https://calcofi.io/calcofi4r/reference/cc_density_sql.md)
  — the one SQL expression deriving `density_per_10m2` (areal:
  `count × std_haul_factor / prop_sorted` for C1/CB/CV/PV tows,
  published per-m² × 10), `density_per_1000m3` (volumetric:
  `count / prop_sorted / volume_sampled_m3 × 1000`, published per-1000
  m³ as is) and `effort_class`
  (`count_with_effort | raw_count_no_effort | density_as_published | other_unit`).
  Byte-identical to `calcofi4py.density_sql()` and the explorer’s
  `sql/density.sql`; the fixture pins it. Areal and volumetric are never
  converted into each other.
- [`cc_default_stage()`](https://calcofi.io/calcofi4r/reference/cc_default_stage.md)
  /
  [`cc_default_denominator()`](https://calcofi.io/calcofi4r/reference/cc_default_stage.md)
  — the picker’s rule-4 defaults (most rows with effort; most datasets
  with effort, never largest-n; `per_10m2` on a tie; `raw` only when
  nothing has effort). `CC_DENSITY_UNITS`, `CC_AREAL_GEARS` are the
  registry-owned vocabularies.

## calcofi4r 1.12.1

- `cc_get_db(local_data = TRUE)` keeps partitioned tables as remote
  views (as before 1.11.0), rather than downloading every partition —
  `obs` is all 16 datasets, and consumers rely on it being a view they
  can drop after copying one partition.

## calcofi4r 1.12.0

### The release chip

Every product on the integrated database showed *which* release its own
way (a muted span, a subtitle, a footer line, or nothing). The brand
header now carries one `release <b>vYYYY.MM.DD</b>` chip right after the
title, linking to that version’s schema and release notes.

- **[`cc_brand_header()`](https://calcofi.io/calcofi4r/reference/cc_brand_header.md)**
  gains `release =`.
- **`cc_release_chip(version)`** (new) — the chip on its own, for a
  framework-owned bar; `NULL`/`NA`/`""` renders nothing.
- **`cc_release_url(version)`** (new) —
  `https://calcofi.io/db-schema/#erd?v=…`.

## calcofi4r 1.11.0

### Content-addressed releases

- New
  [`cc_catalog()`](https://calcofi.io/calcofi4r/reference/cc_catalog.md),
  [`cc_release_sources()`](https://calcofi.io/calcofi4r/reference/cc_release_sources.md)
  and
  [`cc_read_parquet_sql()`](https://calcofi.io/calcofi4r/reference/cc_read_parquet_sql.md):
  the one place a release table is turned into parquet URLs. From the
  v2026.09 releases each table/partition is an immutable object under
  `gs://calcofi-db/ducklake/tables/{table}/{content_hash}/…` listed in
  the catalog’s `objects[]`; earlier catalogs still resolve to their
  per-release `releases/{version}/parquet/…` paths. Never build that
  path by hand — it is only guaranteed for the promoted and consolidated
  versions.
- [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  resolves every table through
  [`cc_release_sources()`](https://calcofi.io/calcofi4r/reference/cc_release_sources.md).
  Partitioned tables on a canonical release are read as an explicit
  https file list with `hive_partitioning = true` (no anonymous-S3
  glob), and `local_data = TRUE` keeps its content-addressed cache
  (`parquet/tables/{table}/{hash}/…`) for single-file tables, shared
  across pinned versions; a **partitioned** table stays a remote view
  under `local_data` (downloading every partition of `obs` to serve a
  pruned query is the wrong default, and consumers rely on it being a
  view).

## calcofi4r 1.10.0

### The calcofi.io brand contract, for Shiny apps

Every CalCOFI product now wears one theme (dark by default,
`?theme=dark|light` on any URL, the choice persisted across
`*.calcofi.io` by a cookie), one header (the CalCOFI logo far left
linking to calcofi.io, the app’s title beside it, a 🌓 switch) and one
favicon — see <https://calcofi.io/brand/v1/>. Three apps had been
carrying the same 30 lines of header/logo/theme CSS; one had a favicon.

- **`cc_brand_head(title, ga_app)`** (new) — `<title>`, the favicon set,
  the inline pre-paint theme snippet, `theme.css`/`theme.js`, the bslib
  bridge, and optionally
  [`cc_ga_head()`](https://calcofi.io/calcofi4r/reference/cc_ga_head.md).
- **`cc_brand_header(title, ..., subtitle, mode)`** (new) — the
  `.cc-header` bar with
  [`bslib::input_dark_mode()`](https://rstudio.github.io/bslib/reference/input_dark_mode.html)
  at the right.
- **`cc_theme(request)`** (new) — server-side theme resolution
  (`?theme=` → `cc_theme` cookie → dark) for `ui <- function(request)`,
  so the switch starts in the right state and the page never flashes the
  other colour.
- **`cc_is_dark(input)`** (new) — the switch’s state, for every
  `is_dark` argument.
- **`cc_tour_enabled(query)`** (new) — `?tour=off|false|0|no` suppresses
  a guided tour; the rule db-viz-hex had, now shared.
- **[`cc_plot_colors()`](https://calcofi.io/calcofi4r/reference/cc_plot_colors.md),
  `cc_plotly_theme(p, is_dark)`, `cc_ggplot_theme(is_dark)`** (new) — so
  plots stop lagging maps: text, grid and legend in the brand tokens,
  transparent backgrounds.
- **[`plot_ts()`](https://calcofi.io/calcofi4r/reference/plot_ts.md)**
  gains `is_dark` and `env_label` (promoted from db-viz-hex’s local
  fork, which had drifted ahead of the package); it no longer references
  the app-global `env_var_choices`.

## calcofi4r 1.9.0

### Quality flags are applied, not just carried

`obs.measurement_qual` has always been in the release and no consumer
looked at it: the station portal plotted a 1955 bottle oxygen at 2.18
ml/L between neighbours at 0.95 and 1.00 — a value the bottle database
had flagged `O_qual = 8` (suspect) all along. The vocabulary is per
dataset (bottle/CTD 8 = suspect, 9 = missing/bad; DIC WOCE 3 =
questionable, 4 = bad, 9 = missing).

- **`cc_qual_ok_sql(alias = NULL)`** (new) — the one SQL predicate to
  append to any `WHERE` over `obs` / `obs_ctd_full` /
  `sample_measurement` / `ctd_thin`; NULL-safe (an unflagged row is
  kept) and tolerant of the `"8.0"` spelling the bottle ingest used
  through v2026.08.14.
- **`cc_qual_ok(dataset_key, measurement_qual)`** (new) — its vectorised
  R twin.
- **`CC_QUAL_EXCLUDE`** (new) — the codes, per dataset.
- [`cc_match_bio_env()`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)’s
  env and ichthyo/zooplankton bio subqueries,
  [`cc_transect_section()`](https://calcofi.io/calcofi4r/reference/cc_transect_section.md)
  and
  [`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)
  now apply it. The db-query `lib/match.js` twin is updated in step.

## calcofi4r 1.8.0

### PostgreSQL helpers for the multi-user CTD QA/QC database

New: `cc_pg_connect()`, `cc_pg_tunnel()` / `cc_pg_tunnel_close()`,
`cc_pg_attach()`.

The public releases are Parquet and
[`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
reads them without credentials. The CTD team’s *working* database is
different: a multi-user PostgreSQL (`calcofi`) on the CalCOFI server,
reachable only through an SSH tunnel. These three helpers make that a
one-liner without putting a password in anyone’s script:

- `cc_pg_connect()` — `RPostgres` connection with every default
  resolved: host is `postgis` on the server (RStudio Server, Shiny) and
  `localhost` elsewhere (the tunnel), the role name is read from the
  `~/.pgpass` line you copied from the server, and the password is left
  to libpq, which reads the same file. `PGHOST`/`PGPORT`/`PGUSER`
  override.
- `cc_pg_tunnel()` — starts `ssh -N -L 5432:localhost:5432 calcofi` via
  `processx` using your `~/.ssh/config` alias, waits for the port, and
  is reused while alive; `cc_pg_connect(tunnel = TRUE)` calls it.
  Refuses to stomp on a port that is already open and says to use 15432
  instead.
- `cc_pg_attach()` — `INSTALL postgres; ATTACH … (TYPE postgres)` inside
  a DuckDB connection (e.g. from
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)),
  so one query joins release tables with `pg.ctd.*` / `pg.work.*`;
  `read_only = FALSE` allows bulk writes from Parquet into PostgreSQL.

[`cc_db_connect()`](https://calcofi.io/calcofi4r/reference/cc_db_connect.md)
stays deprecated and now points at `cc_pg_connect()` (it hard-coded
`gis`/`admin`/`~/.calcofi_db_pass.txt`). Account, tunnel and `.pgpass`
instructions for Mac and Windows live at
<https://calcofi.io/docs/server-access.html>.

## calcofi4r 1.7.0

### A time-series gap is drawn as a gap, not as a measured zero

[`prep_ts_sp()`](https://calcofi.io/calcofi4r/reference/prep_ts_sp.md)
now inserts `NA` rows at time steps with no observations, so the line
BREAKS there instead of running straight through.

A species series is mostly zeros and Highcharts connects consecutive
points, so an unsampled stretch rendered as a flat line along zero —
which reads as “we looked and found none” when the truth is “nobody
looked”. The two are different facts and the chart was showing the wrong
one.

The worked case is `cdfw_dungeness-crab`. Its sorted-archive effort
exists in nine years only — 1984, 1988, 1998, 2004-2009 — because the
sorting log records which archived jars have been examined, and most
have not. The chart drew a continuous zero from 1984 to 2008, asserting
measured absence across roughly 20 years in which not one jar was
opened.

Gaps are `NA` on `avg`/`std`/`upr`/`lwr` and `n = 0`, never `0` — zero
is a measurement, and collapsing the two is the bug. `n` lets a consumer
tell them apart.

Only resolutions that are a real time AXIS are filled (`year`,
`year_quarter`, `year_month`, `year_day`). `quarter`/`month`/`day` are
climatology CYCLES where every bin is populated by construction and an
absent one means something else, so they are untouched. Nothing is
padded beyond a
series`observed range, and each series gets its own range — one taxon`s
gap is never another\`s.

## calcofi4r 1.6.0

### The seafloor under a section is now sampled along the track, not at stations

New: [`cc_bathy()`](https://calcofi.io/calcofi4r/reference/cc_bathy.md),
[`cc_bathy_depth()`](https://calcofi.io/calcofi4r/reference/cc_bathy_depth.md)
and
[`cc_transect_bathy()`](https://calcofi.io/calcofi4r/reference/cc_transect_bathy.md).

Every app that draws a section draws a seafloor under it, and none of
them was drawing the seafloor that is there. `apps/ctd-viz` sampled
GEBCO **only at cast positions**; `CalCOFI/ctd-transects` sampled along
the line but at 2 km, against a grid whose own cell is ~390 m. Both
under-resolve the same real features into the same artifact — a bank
drawn as a spike, right at the depths where someone is reading the
thermocline.

Line 93.3 is the case. Fortymile Bank is a ~14 km rise from 652 m to a
**178 m** crest, with flanks on both sides. At 2 km it is four soundings
— 385, 344, 238, 370 — and draws as a triangle. Line 86.7 is the worse
version of it: station 50 sits on a Channel Islands bank at 80 m between
neighbours at 1,654 m and 1,190 m that are 37 km away, so station-only
sampling drew a mountain 74 km wide and 1.5 km tall that does not exist.

`cc_transect_bathy(lon, lat, interval_m = 500)` samples between the
positions, not only at them. The default sits just above GEBCO’s own
cell: fine enough to keep every cell the track crosses, coarse enough
not to imply detail the grid does not have.

Three things it does that the private helpers it replaces did not:

- **`dist_km`** puts the profile on the caller’s own x-axis,
  interpolated within each leg, so it is anchored exactly at every
  station and stretched between them. `ctd-transects` was doing this
  warp afterwards in Python.
- **`on_land`** is returned rather than the land samples being dropped.
  A cruise track — unlike a CalCOFI line — zigzags, and a leg between
  two casts can cross an island. That was `ctd-viz`’s stated reason for
  not sampling between casts at all; it is now a flag the consumer
  breaks its polygon on, so a crossing reads as coastline instead of
  being hidden.
- **Positions come from a great circle**, not a blend in lon/lat. The
  shortcut is within metres over a 40 km leg and not over the 400 km hop
  an arbitrary cast selection can produce.

[`cc_bathy()`](https://calcofi.io/calcofi4r/reference/cc_bathy.md)
fetches the GEBCO 2025 crop (4.3 MB, positive-down depth in metres, land
clamped to 0) from `gs://calcofi-db/bathymetry/` and caches it, so
`calcofi4r` no longer needs a sibling app checkout to know where the
bottom is. `options(calcofi4r.bathy=)` or `CALCOFI_BATHY` points it at a
local file instead.

## calcofi4r 1.5.4

### The anomaly vignette’s outlier screen is now two-sided

It screened only the upper bound, which would have sailed straight past
the cold artifact that motivated the whole exercise: a failed
temperature sensor averaged into `TempAve` produced values near **-47
degC**. A screen that can only catch the failure you already have in
front of you is not a screen.

The vignette is also rebuilt against the corrected release. The
published figure showed a -46 degC anomaly at the start of the series
and repeated +7 degC spikes in which all four depth layers moved in
lockstep — one cause with two symptoms, since a baseline cell containing
-47 degC readings is dragged so low that every other year at that
station reads as strongly positive.

The corrected series ranges **-0.97 to +1.79 degC** and reproduces
events we already know happened: 2014-15 is the marine heatwave, 2016
its El Nino tail, and 2026 is warm at every depth rather than only at
the surface. Baseline years sit near zero, as they must by construction.

## calcofi4r 1.5.3

### The getting-started vignette documented a schema that no longer exists

[`vignette("calcofi4r")`](https://calcofi.io/calcofi4r/articles/calcofi4r.md)
— the package’s front door — still described the pre-consolidation
database: `ichthyo`, `species`, `casts`, `bottle`, `bottle_measurement`,
`net`, `tow`, `site`. Every one of those tables is gone, replaced by the
core `obs` / `sample` / `obs_attribute` / `sample_measurement` family
plus the global `taxon`. It failed on `cc_describe_table("ichthyo")` and
would have failed on four more chunks.

Rewritten against the current schema, with every query run against the
live release before being committed. The schema section now explains the
consolidation rather than listing tables, and makes the point that
matters: a query written against ichthyoplankton now works unchanged
against CTD, zooplankton or seabirds.

### `cc_read_taxon()`, and `cc_read_species()` deprecated

- **[`cc_read_taxon()`](https://calcofi.io/calcofi4r/reference/cc_read_taxon.md)**
  reads the global `taxon` table — one row per taxon, keyed `worms:<id>`
  or `itis:<id>`, with cross-reference ids, `parent_taxon_key` and the
  flattened classification.
- **[`cc_read_species()`](https://calcofi.io/calcofi4r/reference/cc_read_species.md)**
  is deprecated. It called `tbl(con, "species")` and has failed with
  “Can’t query fields” against every release since the taxon
  consolidation. It now warns and forwards to
  [`cc_read_taxon()`](https://calcofi.io/calcofi4r/reference/cc_read_taxon.md),
  so existing scripts run — but check any code that joined on
  `species_id`, which is now `taxon_key`.

## calcofi4r 1.5.2

### `cc_latest_version()`, and a pkgdown build that fails when it fails

- **[`cc_latest_version()`](https://calcofi.io/calcofi4r/reference/cc_latest_version.md)**
  is now exported — it resolves the promoted release to a concrete
  version string from the same `latest.txt` every other CalCOFI consumer
  reads. Use it when you are about to pin: `version = "latest"` is not
  reproducible, but you cannot pin to a version you have not looked up.

#### The bio-env-matching vignette stopped building, and the site said it was fine

Two failures stacked, and the second hid the first.

**The pin rotted in a way a pin is not supposed to.** That vignette
pinned `v2026.05.14` to demonstrate archival reproducibility. The
release is still there — what is missing is `obs.parquet` *inside* it.
`v2026.05.14` predates the consolidation of the per-dataset tables into
the core `obs` / `sample` model, and
[`cc_match_bio_env()`](https://calcofi.io/calcofi4r/reference/cc_match_bio_env.md)
was later rewritten to query `obs`. The data was immutable exactly as
promised; the **code** moved to a schema that data does not have. The
vignette now says so, and pins to the release current at build time.

**And the site deployed anyway.** `pkgdown.yaml` carried
`continue-on-error: true`, so a failed build was a green tick. pkgdown
writes `articles/index.html` — the navbar — *before* rendering the
articles, so the site published listing every article while serving only
those built before the failure. The symptom is a 404 from a link in your
own navbar with nothing anywhere reporting it. Removed; a failed build
now fails the run and the deploy is skipped, which keeps the last good
site up instead of publishing a half-built one.

## calcofi4r 1.5.1

### New vignette: summer CTD temperature anomalies

[`vignette("ctd-temperature-anomalies")`](https://calcofi.io/calcofi4r/articles/ctd-temperature-anomalies.md)
walks a real request end to end — extract the summer cruise temperatures
and plot anomalies against a 1993-2013 baseline — using five of the
1.5.0 exports and no SQL. It doubles as their documentation, so the
functions and the worked example cannot drift apart.

It also demonstrates something worth doing regardless of the analysis:
**screening the source for physically impossible values before computing
a baseline, rather than after the result looks odd.** The released CTD
carries 18 temperature readings in 13.5 million that are not ocean
temperatures — the soak artifact, where the sensor is still warm from
the deck on the first metres of the downcast. They pass the release’s
declared bounds because those are set to “impossible” (-2 to 40 degC)
rather than “unusual”.

Eighteen rows sounds ignorable, and is not: they land on the
sparsely-sampled northern lines, where an April baseline cell may hold
2-7 observations across all of 1993-2013. One 38 degC reading moves that
cell’s mean by more than 10 degC, and every other April cruise at the
station then reads as a spurious ~11 degC *cold* anomaly. The vignette
screens them client-side and says why, rather than inheriting the
judgement invisibly.

## calcofi4r 1.5.0

### Transects, climatology and anomalies: one implementation, five new functions

Every app that draws a CalCOFI section had its own private helper.
`apps/ctd-viz` made the user click two stations on a map and ordered
them by ship track; `ctd-transects` needed the same section pre-rendered
for a browser with no R behind it. A fix to the ordering or the depth
binning had to be made twice, and the two had already drifted.

- **[`cc_transect_stations()`](https://calcofi.io/calcofi4r/reference/cc_transect_stations.md)**
  — stations on a line, ordered **nearshore → offshore by station
  number**. Well defined for every cruise with no endpoints to pick,
  which is what makes a whole archive of sections pre-renderable.
  Station order is deliberately not `order_occ`: that is the ship’s
  track, so its direction is whichever way the ship steamed, and it is
  NULL on roughly half the release’s cast rows.
- **[`cc_transect_section()`](https://calcofi.io/calcofi4r/reference/cc_transect_section.md)**
  — observations along that transect, binned by depth (default 5 m to
  500 m), long/tidy.
- **[`cc_climatology()`](https://calcofi.io/calcofi4r/reference/cc_climatology.md)**
  — a baseline mean per (station, depth bin, calendar month) over a
  stated year range, returned with `clim_n` so a thin cell can be
  filtered rather than silently trusted.
- **[`cc_anomaly()`](https://calcofi.io/calcofi4r/reference/cc_anomaly.md)**
  — `value - clim_mean`. A cell with no baseline comes back `NA`,
  **never 0**: an unsampled baseline is not a zero anomaly. Also returns
  `anomaly_sd`, the departure in baseline standard deviations, which is
  what makes 1 degC interpretable — large in the deep, unremarkable at
  the surface in spring.
- **[`cc_transect_matrix()`](https://calcofi.io/calcofi4r/reference/cc_transect_matrix.md)**
  — pivot to the station x depth matrix a heatmap wants.

These **prepare** data; they do not draw. Rendering stays with each app,
because `ctd-viz` can interpolate server-side and `ctd-transects`
cannot.

#### `x = "occupied"` vs `x = "line"`

`cc_transect_stations(x=)` chooses the horizontal ruler. `"occupied"`
(default) measures between the stations a cruise actually occupied, so
the section fills the plot; `"line"` measures along the full line
geometry, so cruises that sampled different subsets are comparable in
width.

This is not cosmetic. Line 93.3 has not been sampled past station 90
since 2025-01, though 113 of the 130 cruises before it reached station
120 — so under the default ruler a recent section spans a shorter
distance than a historical one at the same width, and comparing them by
eye overstates recent gradients.

Not to be confused with
[`buffer_transect()`](https://calcofi.io/calcofi4r/reference/buffer_transect.md),
which is a user-drawn line plus buffer corridor.

## calcofi4r 1.4.4

### `cc_tbl()` follows the spatial table rename, and keeps the old names working

Release v2026.08.02 renames `_spatial` → **`spatial`** and
`_spatial_attr` → **`spatial_attribute`**, and both now carry a real
primary key, `spatial_key = '{layer}:{id}'`. The old `id` is per-layer
sequential — a county and a sanctuary both have `id` 1 — so joining on
it alone silently mixed layers; `spatial_key` is namespaced the way
`sample_key` is.

[`cc_tbl()`](https://calcofi.io/calcofi4r/reference/cc_tbl.md) accepts
**either** name and picks the matching attribute table, so code pinned
to an older release keeps working:

``` r

cc_tbl(con, "spatial",  layer = "CA Counties")   # v2026.08.02 on
cc_tbl(con, "_spatial", layer = "CA Counties")   # older releases
```

## calcofi4r 1.4.3

*Don’t count automated browsers*

- **[`cc_ga_js()`](https://calcofi.io/calcofi4r/reference/cc_ga_js.md) /
  [`cc_ga_head()`](https://calcofi.io/calcofi4r/reference/cc_ga_head.md)
  /
  [`cc_ga_html()`](https://calcofi.io/calcofi4r/reference/cc_ga_html.md)
  skip `navigator.webdriver` clients.** GA4 filters known bots by user
  agent, so what gets through is exactly the automation that *renders* —
  Playwright, Puppeteer, Selenium, and our own `shot-scraper` screenshot
  runs — firing gtag like a real visitor. Each fetch arrives
  cookie-less, so a site sweep becomes N one-page “users” with no
  engagement; that is how `calcofi4db` came to top the usage table on
  169 users and 0% engagement. Both legs (GA4 and the Sheet) go silent
  under automation, while `window.ccTrack` stays defined and the message
  handlers still register, so a server-side
  [`cc_track()`](https://calcofi.io/calcofi4r/reference/cc_track.md) is
  a no-op rather than an unknown-message console warning.

## calcofi4r 1.4.2

*One GA4 snippet for apps that do not depend on calcofi4r*

- **[`cc_ga_html()`](https://calcofi.io/calcofi4r/reference/cc_ga_html.md)**
  New: writes \[cc_ga_js()\]’s snippet to a standalone HTML file, so an
  app can keep `includeHTML("google-analytics.html")` and gain nothing
  at runtime. Loading the calcofi4r namespace costs ~4 s of cold start
  (sf/terra/stars come with it), which a small app should not pay just
  to be counted. The file carries a banner spelling out the exact
  regeneration command — these files live in several repos and must not
  be hand-patched apart. Static by nature, so the Sheet leg and the
  per-request `ip` are off; GA4 is unaffected, since gtag resolves the
  client IP in the browser.

## calcofi4r 1.4.1

*Log the real client IP, not the proxy*

- **[`cc_ga_js()`](https://calcofi.io/calcofi4r/reference/cc_ga_js.md) /
  [`cc_ga_head()`](https://calcofi.io/calcofi4r/reference/cc_ga_head.md)
  gain `ip`** Stamps a client IP on every logged row from the **page**
  request. Behind shiny-server this is the only place a real one exists:
  shiny-server does not proxy the websocket upgrade — it opens a fresh
  localhost connection to the R worker — so `session$request` has no
  `X-Forwarded-For` and `REMOTE_ADDR` is always `127.0.0.1`, no matter
  how correctly the reverse proxy is configured. Make the app’s `ui` a
  `function(req)` and pass `ip = cc_client_ip(req)`.
- **[`cc_client_ip()`](https://calcofi.io/calcofi4r/reference/cc_client_ip.md)
  accepts a `ui(req)`** as well as a `session` — the argument is now
  `x`, and the request fields are read directly when there is no
  `$request`.
- **[`cc_track_session()`](https://calcofi.io/calcofi4r/reference/cc_track_session.md)’s
  IP is now a fallback**, not an override: the client keeps the
  page-supplied address rather than letting the session’s `127.0.0.1`
  clobber it.

## calcofi4r 1.4.0

*Non-blocking usage analytics for the Shiny apps*

- **[`cc_track()`](https://calcofi.io/calcofi4r/reference/cc_track.md)**
  New: send a usage event from the Shiny server to the browser over the
  session’s existing websocket. Makes **no HTTP request**, so
  instrumenting a hot control can never stall a reactive — replacing the
  synchronous
  [`httr2::req_perform()`](https://httr2.r-lib.org/reference/req_perform.html)
  per query that `db-viz-hex` used to run on every filter submit and
  download.
- **[`cc_track_query()`](https://calcofi.io/calcofi4r/reference/cc_track_query.md)**
  New: wrap a query expression to record its row count, duration, and
  any error (`n_rows` / `ms` / `status` / `error` get their own Sheet
  columns, so they stay numeric and chartable). The result — including a
  lazy `dbplyr` table — passes through untouched, and an error is
  re-raised after being logged.
- **[`cc_ga_head()`](https://calcofi.io/calcofi4r/reference/cc_ga_head.md)
  / [`cc_ga_js()`](https://calcofi.io/calcofi4r/reference/cc_ga_js.md)**
  New: the one `<head>` snippet every CalCOFI app installs. Emits GA4
  events for aggregate behavior and beacons full-cardinality detail to a
  Google Sheet, batched (10 events / 15 s / page-hide) via
  `navigator.sendBeacon()`. Also defines `window.ccTrack()` for pure UI
  events that never need to reach R.
- **[`cc_track_session()`](https://calcofi.io/calcofi4r/reference/cc_track_session.md),
  [`cc_client_ip()`](https://calcofi.io/calcofi4r/reference/cc_client_ip.md)**
  New: hand the browser the client IP and Shiny session token, which
  JavaScript cannot read, so the log’s `ip`/`session` columns survive
  the move to a browser-sent beacon.
- **[`cc_log_header()`](https://calcofi.io/calcofi4r/reference/cc_log_header.md),
  [`cc_apps_script()`](https://calcofi.io/calcofi4r/reference/cc_apps_script.md)**
  New: the Sheet’s column order and the generated `Code.gs` that appends
  a whole batch in one `setValues()` call — kept in one place so the
  Sheet, the Apps Script, and the client payload cannot drift.
- **testthat suite** The package now has tests (`devtools::test()`),
  starting with 18 for the analytics module.

## calcofi4r 1.3.0

*Dataset-driven ERD coloring (stroke-based)*

- **[`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md)
  stroke-only coloring** Entity `classDef`s now color the table outline
  (`stroke`) instead of the fill, so multi-row entities read cleanly.
  The `colors` argument is unchanged.
- **[`cc_erd_color_map()`](https://calcofi.io/calcofi4r/reference/cc_erd_color_map.md)**
  New exported helper that builds the `colors` list for
  [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md) from
  authoritative table → dataset metadata: single-owner tables take their
  dataset color, shared/multi-dataset tables take a neutral color, and
  per-table `overrides` win. Drives the dataset-source coloring on the
  schema site (calcofi.io/schema).

## calcofi4r 1.1.10

*Local data download and table filtering in cc_get_db()*

- **`local_data` parameter** `cc_get_db(local_data = TRUE)` now
  downloads parquet files to a local cache directory and creates
  `TABLE`s instead of remote `VIEW`s. Files are only downloaded if
  missing or if `refresh = TRUE`, making repeated calls idempotent.
- **`tables` parameter**
  `cc_get_db(tables = c("species", "ichthyo", ...))` filters which
  tables to load from the catalog. Useful for excluding large tables
  like CTD data when building app-specific databases.

## calcofi4r 1.1.9

*Native GEOMETRY storage in cc_get_db()*

- **`storage_compatibility_version = 'latest'`**
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  now uses a named DuckDB driver with `autoload_known_extensions` and
  latest storage format, matching calcofi4db’s `get_duckdb_con()`
  pattern. Ensures native GEOMETRY type is used for spatial queries.

## calcofi4r 1.1.8

*Require DuckDB \>= 1.5.1 for native GEOMETRY*

- **Requires `duckdb >= 1.5.1`** Added minimum version constraint to
  ensure the native built-in GEOMETRY type is available for spatial
  queries.

## calcofi4r 1.1.7

*ERD diagrams render as PNG in Quarto via mermaid-cli*

- **`knit_print.cc_erd()`** now renders Mermaid diagrams to PNG via
  `mmdc` (mermaid-cli) at 2x scale with transparent background, saving
  to [`knitr::fig_path()`](https://rdrr.io/pkg/knitr/man/fig_path.html)
  for proper Quarto HTML output. Lightbox applies automatically via
  `_quarto.yml` settings.
- **Fallback chain**: `mmdc` →
  [`DiagrammeR::mermaid()`](https://rich-iannone.github.io/DiagrammeR/reference/mermaid.html)
  htmlwidget → raw mermaid code block.

## calcofi4r 1.1.6

*New [`cc_tbl()`](https://calcofi.io/calcofi4r/reference/cc_tbl.md)
unified table accessor*

- **[`cc_tbl()`](https://calcofi.io/calcofi4r/reference/cc_tbl.md)** New
  function providing unified access to any CalCOFI database table.
  Returns lazy
  [`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html) for
  non-spatial tables, `sf` object for spatial tables (via DuckDB
  `EXCLUDE` + `ST_AsWKB`), and pivoted-wide `sf` for `_spatial` table
  (requires `layer` argument). Optional `geom_col` selects alternate
  geometry columns (e.g., `geom_ctr` for grid centroids).

## calcofi4r 1.1.5

- [`cc_erd()`](https://calcofi.io/calcofi4r/reference/cc_erd.md) gains a
  `rels` parameter to accept pre-parsed relationship lists inline (as
  alternative to `rels_path`), matching the `calcofi4db`
  `build_relationships_json()` list format.
- `knit_print.cc_erd()` now outputs raw mermaid code blocks for Quarto
  native rendering (respects `mermaid-format: png` and lightbox settings
  in `_quarto.yml`) instead of rendering via DiagrammeR widget.

## calcofi4r 1.1.4

- Enable reading of partitioned parquet files, eg table
  `ctd_measurement` (15 GB) partitioned by `cruise_key`, in online
  DuckDB for improved performance and scalability.

## calcofi4r 1.1.3

- Fixed database functions:
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md),
  [`cc_list_versions()`](https://calcofi.io/calcofi4r/reference/cc_list_versions.md)
- Updated vignette “Get started” to using the online DuckDB and latest
  functions.
- Added deprecation warnings to old functions that made API calls to
  Postgres database in favor of new direct data querying abilities with
  the online DuckDB.

## calcofi4r 1.1.2

- Added database functions to make views, starting with `casts_extra`:
  [`cc_make_view()`](https://calcofi.io/calcofi4r/reference/cc_make_view.md),
  [`cc_list_view_templates()`](https://calcofi.io/calcofi4r/reference/cc_list_view_templates.md)

## calcofi4r 1.1.1

- Added
  [`cc_read_sf()`](https://calcofi.io/calcofi4r/reference/cc_read_sf.md)
  to read spatial tables in DuckDB connection as sf objects.

## calcofi4r 1.1.0

- Highlights DuckDB as the primary data access method  
- Quick Start Section - Shows
  [`cc_get_db()`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
  as the main entry point
- Convenience Functions - Documents the new read functions:
  - [`cc_read_larvae()`](https://calcofi.io/calcofi4r/reference/cc_read_ichthyo.md)  
  - `cc_read_bottle()`
  - [`cc_read_cast()`](https://calcofi.io/calcofi4r/reference/cc_read_casts.md)
  - With filter examples using dplyr syntax
- Version Control Section - Shows how to:
  - List versions with
    [`cc_list_versions()`](https://calcofi.io/calcofi4r/reference/cc_list_versions.md)
  - Connect to specific versions
  - View release info and notes
- Custom Queries Section - Documents
  [`cc_query()`](https://calcofi.io/calcofi4r/reference/cc_query.md) and
  [`cc_describe_table()`](https://calcofi.io/calcofi4r/reference/cc_describe_table.md)
- API Functions - Kept the existing API functions as a secondary option

## calcofi4r 0.9.0

- Migrated
  [functions.R](https://github.com/CalCOFI/int-app/blob/0e6cc9bcb236be4073ee21533b59cb74ef496ef3/app/functions.R)
  from [CalCOFI Integrated Assessment Shiny
  App](https://app.calcofi.io/int/) that utilizes a local or remote
  duckdb of CalCOFI data (rather than an API).

- TODO: add `@concept` to functions (to move out of **Other** heading in
  [Reference](https://calcofi.io/calcofi4r/reference/)) and build
  vignette (like [Get
  started](https://calcofi.io/calcofi4r/news/articles/calcofi4r.md))
  demonstrating use of these new functions.

## calcofi4r 0.8.1

- Added
  [`cc_db_catalog()`](https://calcofi.io/calcofi4r/reference/cc_db_catalog.md)
  to list tables and columns in the database with descriptions (possibly
  formatted in markdown) by reading from new CalCOFI API endpoints:
  [api.calcofi.io/db_tables](https://api.calcofi.io/db_tables),
  [api.calcofi.io/db_columns](https://api.calcofi.io/db_columns).

## calcofi4r 0.8.0

- Removed non-ASCII characters to allow install of package on Windows.

- Used
  [`stars::st_as_stars()`](https://r-spatial.github.io/stars/reference/st_as_stars.html)
  to use
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
  SpatRaster with
  [`mapview::mapView()`](https://r-spatial.github.io/mapview/reference/mapView.html)
  (vs retired
  [`raster::raster()`](https://rdrr.io/pkg/raster/man/raster.html)).

## calcofi4r 0.7.0

- Added interpolation functions
  [`pts_to_rast_idw()`](https://calcofi.io/calcofi4r/reference/pts_to_rast_idw.md)
  and
  [`rast_to_contours()`](https://calcofi.io/calcofi4r/reference/rast_to_contours.md).
  Renamed `map_contours()` to
  [`pts_to_contours_gam()`](https://calcofi.io/calcofi4r/reference/pts_to_contours_gam.md)
  and moved concept from “visualize” to “analyze”.

- Added to `cc_places`:

  - “NOAA Aquaculture Opportunity Areas”
  - “BOEM Wind Planning Areas”
  - “National Marine Sanctuaries”: “Chumash Proposed Action”

## calcofi4r 0.6.0

- Added database connection functions
  [`cc_db_connect()`](https://calcofi.io/calcofi4r/reference/cc_db_connect.md)
  and
  [`create_index()`](https://calcofi.io/calcofi4r/reference/create_index.md).

## calcofi4r 0.5.5

- Fixed nearshore `cc_grid` to include `sta_pos == 60`. Renamed
  `cc_grid_areas` to `cc_grid_zones` with new categories for `sta_shore`
  (“nearshore” OR “offshore”) and `sta_pattern` (“standard”, “extended”,
  “historical”) per
  [\#4](https://github.com/calcofi/calcofi4r/issues/4). Updated
  `cc_places` to have the 6 combinations of `cc_grid_zones`.

## calcofi4r 0.5.4

- Added `cc_places` with three categories for places: 1) CalCOFI (Core,
  Extended, Nearshore, Offshore); 2) Integrated Ecosystem Assessment
  (California Current); and 3) National Marine Sanctuary (Cordell Bank,
  Channel Islands, Greater Farallones, Monterey Bay, Olympic Coast).
  Augmented `cc_grid*` with missing cells to reduce slivers when
  intersecting.

## calcofi4r 0.5.3

- `cc_grid_area` -\> `cc_grid_areas` data for showing study areas with
  combinations of `sta_dpos` nearshore (5), offshore (10) and outside
  (20); where `area_dpos` can be one of: `"5"`, `"10"`, `"20"`,
  `"5,10"`, `"10,20"` or `"5,10,20"`

## calcofi4r 0.5.2

- Added `cc_grid`, `cc_grid_ctrs` showing the CalCOFI station sampling
  at varying seperation distances of station positions (`sta_pos`) in
  the CalCOFI coordinate system from nearshore (`5`), to offshore (`10`)
  to outside the 113 station extended repeated area (`20`), per [Station
  Positions –
  CalCOFI](https://calcofi.org/sampling-info/station-positions/)}

## calcofi4r 0.5.1

- handle defaults with
  [`plot_depth()`](https://calcofi.io/calcofi4r/reference/plot_depth.md),
  streamline headings in article and descriptions in functions

## calcofi4r 0.5.0

- Added
  [`plot_depth()`](https://calcofi.io/calcofi4r/reference/plot_depth.md)
  and example data `bottle_temp_depth`
- `stations_t_degc` -\> `bottle_temp_lonlat`

## calcofi4r 0.4.1

- rename `tbl_to_contour_ply()` to `map_contours()`

## calcofi4r 0.4.0

- Added `tbl_to_contour_ply()` and example data `area_calcofi_extended`
  `stations_t_degc`

## calcofi4r 0.3.0

- Added
  [`get_cruises()`](https://calcofi.io/calcofi4r/reference/get_cruises.md)
  and
  [`get_raster()`](https://calcofi.io/calcofi4r/reference/get_raster.md)
  for reading from the CalCOFI API.
- Added
  [`map_raster()`](https://calcofi.io/calcofi4r/reference/map_raster.md)
  and
  [`plot_timeseries()`](https://calcofi.io/calcofi4r/reference/plot_timeseries.md)
  for visualizing.
- Added “Get started” vignette and README.Rmd -\> README.md with example
  usage

## calcofi4r 0.2.0

- Added
  [`get_variables()`](https://calcofi.io/calcofi4r/reference/get_variables.md),
  [`get_timeseries()`](https://calcofi.io/calcofi4r/reference/get_timeseries.md)
  for reading from the API at <https://api.calcofi.io>

## calcofi4r 0.1.2

- ∆ order of `stations` columns

## calcofi4r 0.1.1

- Added authors

## calcofi4r 0.1.0

- Bumped version. Have functions for Analyze
  ([`get_oceano_var_aoi()`](https://calcofi.io/calcofi4r/reference/get_oceano_var_aoi.md))
  and Visualize
  ([`plot_timeseries()`](https://calcofi.io/calcofi4r/reference/plot_timeseries.md)),
  plus Data (`bottle`, `dic`, `stations`).

## calcofi4r 0.0.0.9000

- Added a `NEWS.md` file to track changes to the package.
