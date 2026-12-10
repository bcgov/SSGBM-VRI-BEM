# SSGBM-VRI-BEM

![](https://img.shields.io/badge/Lifecycle-Experimental-339999)

`ssgbm` is an R package implementing the VRI-BEM / PEM (Vegetation Resource Inventory, Broad Ecosystem Mapping, and Predictive Ecosystem Mapping) workflow and Resource Ratings Model (RRM) habitat rating pipeline for British Columbia wildlife models (SkWERM — Moose and Grizzly Bear).

## Installation

Install the latest development version from GitHub via `{remotes}`:

```r
remotes::install_github("bcgov/SSGBM-VRI-BEM")
```

To test the 2026 hybrid DuckDB + 25m raster-RRM branch directly:

```r
remotes::install_github("Boostao/SSGBM-VRI-BEM", ref = "hybrid-rrm-2026")
```

## Hybrid DuckDB + 25m Raster-RRM Architecture (2026)

Large-area VRI-BEM runs historically faced two bottlenecks: in-memory `sf` polygon overlays exceeding laptop RAM, and polygon-averaged elevation/slope/aspect masking local topography (or requiring huge 60+ band raster stacks to work around it).

The 2026 hybrid pipeline solves both without compromise:

1. **Out-of-core DuckDB spatial overlays:** VRI, BEM (and optional PEM), lakes, glaciers, wetlands, disturbance/cutblocks (FDL / CCB), and fire perimeters are processed directly in DuckDB Spatial with bounded memory (`init_conn(memory_limit = ...)`).
2. **Single-pass 25m DEM + river-buffer scan:** `merge_elevation_duckdb()` reads the 25m DEM once, rasterizes `V_RIVERS` buffered by `river_buffer_m` (default `100` m), and packs each pixel's discrete terrain and river-proximity state into a lossless `terrain_bin` (`0..371`). It writes a lightweight 2-band `(poly_id, terrain_bin)` GeoTIFF index raster and a compact `POLY_TERRAIN_COUNTS` summary table in DuckDB.
3. **25m cell-group BEU rules & RRM ratings:** Expanding polygons to unique `(poly_id x terrain_bin)` cell-groups via `expand_vribem_to_terrain_cells_duckdb()` evaluates **both** terrain-dependent BEU rules (`apply_cell_group_terrain_rules_duckdb()`, forested BEU update rules) and the 2026 RRM ratings (`calc_rrm_species_ratings()` + `merge_rrm_on_cells_duckdb()`) at exact 25m resolution — avoiding 60-band raster stacks while preserving full 25m accuracy.
4. **25m GeoTIFF rasters + vector polygons:** `write_rrm_rasters()` streams the 2-band index raster block-by-block to write compressed 25m `*_6C*` and `*_RSI*` GeoTIFFs, while `merge_rrm_on_cells_duckdb(..., aggregate_to_polygons = TRUE)` also writes pixel-weighted ratings back to the `VRIBEM` polygon table for GeoPackage export.

For full technical details (bit-packing layout, exact formulas, PEM integration, and step-by-step data flow), see [vignettes/articles/hybrid_25m_architecture.Rmd](vignettes/articles/hybrid_25m_architecture.Rmd).

### 2026 Terrain Variables

| Variable | Classes / Cutoffs | Used in |
|---|---|---|
| `ELEV_BAND` | `<= 1200`: `"0-1200"`, `<= 1500`: `"1201-1500"`, `> 1500`: `"1501+"` | 2026 RRM lookup (replaces `ABOVE_ELEV_THOLD`) |
| `ASPECT_CAT` | `slope < 10%`: `"Flat"`, `> 315 \| < 45`: `"North"`, `< 135`: `"East"`, `< 225`: `"South"`, `<= 315`: `"West"` | 2026 RRM lookup |
| `SLOPE_CAT` | `< 10%`: `"Flat"`, `<= 40%`: `"VL"`, `<= 60%`: `"L"`, `<= 100%`: `"M"`, `> 100%`: `"H-VH"` | 2026 RRM lookup (replaces `SLOPE_MOD`) |
| `SLOPE_MOD` | `z` (`>100%`), `q`/`k` (`35-100%` warm/cool), `w`/`j` (`25-35%` warm/cool), `NULL` (`<25%`) | Upstream cliff (`CL`) & forested BEU update rules |

### Configurable River Buffer (`river_buffer_m`)

`merge_elevation_duckdb()` accepts `rivers_tbl = "V_RIVERS"` and `river_buffer_m = 100` (metres, default `100` m = 4 x 25m pixels):

- Pixels inside the buffer receive `SITE_M3A = 'a'` and are eligible for flat (`< 10%` slope) riparian floodplain BEU reclassification (`CR`/`PR`/`ER`/`RR`/`SR`/`WR` by `BGC_ZONE`) during `apply_cell_group_terrain_rules_duckdb()`.
- Set `river_buffer_m = NULL` (with `skip_river_adjacency = FALSE` in `vribem_corrections_view()`) to revert to the legacy whole-polygon river touch behavior.

## Quick Start

Use the step-by-step runner script **[scripts/SkWERM_hybrid_25m_run_example.R](scripts/SkWERM_hybrid_25m_run_example.R)**:

1. Edit the paths in Section 0 for your machine:
   - **Required local files:** Skeena BEM `.gdb`, 25m DEM GeoTIFF, and the 2026 Moose & Grizzly Bear RSI / RRM Excel templates.
   - **Bundled / optional files:** Forested BEU rules default to the bundled 2026 CSV (`inst/csv/Rules_for_scripting_improved_forested_BEUs_Skeena_15Sep2026.csv`, or override with a custom `.xlsx`/`.csv`); Forest Disturbance Layer (`fdl_dsn`; defaults to `NULL` which mocks from `V_CCB`); and PEM `.gpkg` (`use_pem = TRUE`, `pem_dsn`).
   - **Auto-fetched by `init_db()`:** VRI, wetlands, rivers, lakes, glaciers, consolidated cutblocks (CCB), fire perimeters, and TSA / Skeena boundaries from the BC Data Catalog.
2. On your first run, uncomment `init_db(bem_dsn = bem_dsn, pem_dsn = pem_dsn)` to populate the local DuckDB database.
3. Run the script on the default 2 km x 2 km test box to verify the full pipeline in seconds, then switch `aoi_wkt` to a full TSA (`get_aoi_wkt_from_tsa(conn, "Pacific")`) or custom AOI polygon.

## Acronym Index

- **BEM:** Broad Ecosystem Mapping
- **BEU:** Broad Ecosystem Unit
- **FDL:** Forest Disturbance Layer
- **HEM:** Habitat Effectiveness Models
- **PEM:** Predictive Ecosystem Mapping
- **RRM:** Resource Ratings Model
- **RSI:** Resource Suitability Index
- **VRI:** Vegetation Resource Inventory

## Contributing

Copyright 2021 Province of British Columbia

Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file except in compliance with the License. You may obtain a copy of the License at

http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the License for the specific language governing permissions and limitations under the License.
