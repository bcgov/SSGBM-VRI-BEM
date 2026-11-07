# SSGBM-VRI-BEM: Hybrid Vector–Raster RRM Architecture & Implementation Plan

## 1. Executive Summary & Core Insight

### The Problem
1. **Why the Client Wants Raster RRM:**
   When elevation (`ELEV`), slope (`MEAN_SLOPE`), and circular mean aspect (`MEAN_ASP`) are averaged over large VRI-BEM polygons, local topographical variation is lost. This biases `SLOPE_MOD` (`j`, `k`, `q`, `w`, `z`, `NA`) and `ABOVE_ELEV_THOLD` (`Y`, `N`), which directly drive Resource Suitability Index (`_RSI`) and 6-class Wildlife Habitat Ratings (`_6C`) in the Resource Ratings Model (RRM).
2. **Why the Previous Raster Pipeline (`raster26`) Struggled on a Laptop:**
   The `raster26` branch rasterized **60+ VRI-BEM columns** into 25m $\times$ 25m GeoTIFF stacks and chained `terra::ifel()` rules across 6 intermediate multi-band disk checkpoints (`T03` $\to$ `T12`), materializing 42 additional age-projection bands in `T11`. Across Skeena (~500 million 25m cells), this meant managing **>30 billion cell values (>100 GB of disk I/O)** and calling `terra::values()` on 50+ bands at once in `T13`.
3. **What the Client Agreed To (Oct 8 & Oct 10, 2026):**
   - Keep the upstream vector pipeline in **DuckDB** (`update_bem_from_wetlands` and `update_beu_from_rules` can use polygon-aggregated data).
   - Compute **`ABOVE_ELEV_THOLD` and `SLOPE_MOD` directly from the DEM raster** (not polygon-aggregated) for the RRM stage (`create_RRM_ecosystem` $\to$ `rrm_calc_ratings` $\to$ `merge_rrm_on_vri`).
   - Output **rasters of the wildlife habitat ratings / RSI values** (~10 rasters per wildlife habitat value), while keeping vector data available for the environmental attributes.

---

### The Breakthrough: Why We Do NOT Need a 60-Band Raster Stack (`Compressed Terrain-Cell / Index-Raster Architecture`)

Look closely at what actually enters the RRM calculation (`create_RRM_ecosystem`, `rrm_calc_ratings`, and `merge_rrm_on_vri`):

1. **All Non-Terrain RRM Inputs Are Polygon-Constant:**
   After `vribem_beu_rules_update`, `calc_forest_age_class_duckdb`, `merge_unique_ecosystem_fields_duckdb`, and `find_crown_area_dominant_values_duckdb` run in DuckDB, **none** of `calc_forest_age_class`, `merge_unique_ecosystem_fields`, or `find_crown_area_dominant_values` depends on `SLOPE_MOD`, `ABOVE_ELEV_THOLD`, `ELEV`, `MEAN_SLOPE`, or `MEAN_ASP`.
   Within any VRI-BEM polygon `poly_id`, the following RRM inputs are **100% constant across every pixel in that polygon**:
   - `ECO_SEC`, `BGC_ZONE`, `BGC_SUBZON`, `BGC_VRT`, `BGC_PHASE`
   - `SDEC_1:3`, `BEUMC_S1:3`, `SITE_M3A`, `Salmon`, `SNOW_CODE`
   - `FORESTED_1:3`, `CROWN_ALL_1:3`, `STRCT_S1:3`, `STAND_A1:3`
   - `STS_CLIMAX_1:3`, `VRI_AGE_CL_STS`, and the 11 capability projection pairs (`STS_{1:3}_Age_*`, `STAND_{1:3}_Age_*`)

2. **How DEM Enters RRM (Discrete Classification Only!):**
   Continuous `ELEV`, `MEAN_SLOPE`, and `MEAN_ASP` **never enter `rrm_calc_ratings` or `merge_rrm_on_vri` directly**. They only enter through two discrete per-pixel variables:
   - `SLOPE_MOD` $\in \{\text{'j'}, \text{'k'}, \text{'q'}, \text{'w'}, \text{'z'}, \text{NULL}\}$ (6 states)
   - `ABOVE_ELEV_THOLD` $\in \{\text{'Y'}, \text{'N'}\}$ (2 states)
   *(For Huckleberry: `HUCK_ASP` and `HUCK_ELEV_Thold`, also discrete states).*

3. **Mathematical Equivalence (2,000$\times$ Compression with Zero Loss of Resolution):**
   - Every 25m $\times$ 25m pixel $(x, y)$ inside polygon `poly_id` that has the same `(SLOPE_MOD, ABOVE_ELEV_THOLD)` pair has **100% identical RRM inputs** and therefore receives the **exact same** RRM suitability and capability `_RSI` and `_6C` values (`SU_1..3`, `CAP_1..3`, `HV`, `WA`)!
   - Within a single polygon `poly_id`, there are at most $6 \times 2 = 12$ possible `(SLOPE_MOD, ABOVE_ELEV_THOLD)` combinations (and in practice an average of **only 2 to 3 combinations per polygon**).
   - Therefore, instead of rasterizing 60 polygon attributes into 60 GeoTIFF layers (>100 GB), we ONLY need:
     1. **`poly_id.tif` (`INT4S`)**: A single-band integer raster mapping each 25m pixel to its DuckDB `poly_id` (already created inside `merge_elevation_duckdb`!).
     2. **`terrain_code.tif` (`INT1U`, 1 byte/pixel)**: A single-band byte raster encoding the pixel's raw terrain state (or `(SLOPE_MOD, ABOVE_ELEV_THOLD)` code `0..11`).
     3. **`POLY_TERRAIN_COUNTS` table in DuckDB**: `GROUP BY poly_id, slope_mod, above_elev_thold` with `n_pixels` (and `area_m2 = n_pixels * cell_area_m2`), computed in the **exact same single pass** over the DEM in `merge_elevation_duckdb`!

| Metric (Full Skeena Region) | Old `raster26` (60-band `terra` stack) | New Index-Raster + DuckDB RRM Architecture |
|---|---|---|
| **Rasters written during prep** | ~60–100 bands $\times$ 6 checkpoints (>100 GB) | **2 bands total**: `poly_id` (`INT4S`) + `terrain_code` (`INT1U`) (~250 MB compressed) |
| **Rows evaluated in RRM join** | ~500,000,000 pixels across 50+ bands in R RAM | **~1.2–1.5 million** `(poly_id, slope_mod, above_elev_thold)` rows in DuckDB SQL |
| **Unique ecosystems in `rrm_calc_ratings()`** | ~15,000–40,000 rows | **Identical** (~15,000–40,000 rows, runs in <5 sec) |
| **Final 25m rating rasters** | Never reached (OOM / disk bottleneck at `T13`) | Streamed block-by-block from `(poly_id, terrain_code)` lookup in minutes |
| **DEM passes required** | 2 passes (DuckDB + Terra) | **1 single pass** (computes both polygon stats AND per-pixel terrain counts) |

---

## 2. Current State Across Repository Branches

Before implementing, note what already exists across branches:

| Branch | What Is Implemented There |
|---|---|
| `origin/qwack` | Full DuckDB vector pipeline + **Terrain Roughness Index (`MEAN_TRI`)** (`R/terrain_utils.R`, `R/merge_elevation_duckdb.R`) + **RSI outputs & RSI-based Weighted Average (`_RSI_SU_1..3`, `_RSI_CAP_1..3`, `_RSI_SU_WA`, `_RSI_CAP_WA`, `_6C_SU_WA`, `_6C_CAP_WA`)** (`R/calc_capability_rating.R`, `R/merge_rrm_on_vri.R`, `R/merge_rrm_on_vri_duckdb.R`) + **Sliver merging (<1000 m²)** (`merge_small_polygon_slivers` in `R/clean_vri_bem_output.R`) + **FDL mock from CCB** (`MRSRD_Y`, `MRSRD_A`, `MRSRD_D`, `MRSRD_S`, `SIFA`, `DSTRB_HIST`). |
| `origin/BEM2PEM-2` | Everything in `origin/qwack` **PLUS** the **PEM integration** (`R/merge_vri_pem_duckdb.R`, single-decile support in `R/create_RRM_ecosystem_duckdb.R` and `R/merge_unique_ecosystem_fields_duckdb.R`, `scripts/SkWERM_PEM_run_example_duckdb.R`). |
| `raster26` (current HEAD) | Full `terra_rrm_*` raster functions and GDAL materialized rasterizers (`R/raterize_sf_gdal.R`), branched *before* `qwack` and `BEM2PEM-2` added `MEAN_TRI`, `_RSI` weighted averages, sliver merging, and PEM. |

> **Recommendation on Branch Base:** Start from **`origin/BEM2PEM-2`** (which is the most complete and up-to-date branch containing `qwack` + `PEM` + `_RSI` + `MEAN_TRI`) and add the lightweight Raster-RRM engine on top of it.

---

## 3. Two Architectural Flavors (Logic-Intact vs. Zero-Compromise Upgrade)

### Option 1: Exact Match to Client's Oct 10 Specification (100% Logic-Intact)
Follows Riley's Oct 10 email to the letter:
1. **Upstream Vector Steps (DuckDB):**
   - Run `merge_vri_bem_duckdb` $\to$ `amend_large_polygons_duckdb` $\to$ `vribem_corrections_view` $\to$ `correct_small_lakes_duckdb` $\to$ `vri_bem_wetlands_corrections_view` $\to$ `merge_elevation_duckdb` $\to$ `vribem_beu_rules_update` $\to$ `merge_geometry_duckdb` (FDL/CCB) $\to$ `merge_fire_perimeters_duckdb` $\to$ `calc_forest_age_class_duckdb` $\to$ `merge_unique_ecosystem_fields_duckdb` $\to$ `find_crown_area_dominant_values_duckdb`.
   - Here, `vri_bem_wetlands_corrections_view` and `vribem_beu_rules_update` use the polygon-aggregated `MEAN_SLOPE` and `SLOPE_MOD` (and optionally polygon-aggregated or per-pixel `ABOVE_ELEV_THOLD`; see Option 1b below).
2. **Single-Pass DEM Extraction (`merge_elevation_duckdb` enhanced):**
   - When `merge_elevation_duckdb` burns `raster_row_id` (`poly_id`) onto the DEM grid and reads blocks of `(elev, slope, aspect, TRI, row_id)`:
     - It computes the polygon-level `ELEV`, `MEAN_SLOPE`, `MEAN_ASP`, `MEAN_TRI`, `ABOVE_ELEV_THOLD`, `SLOPE_MOD` as usual.
     - **Simultaneously**, it writes out a compact 2-band index raster (`poly_id`, `raw_terrain_bin`) and aggregates `POLY_TERRAIN_COUNTS(poly_id, raw_terrain_bin, n_pixels)` in DuckDB.
     - Why `raw_terrain_bin` (1 byte, values `0..15`)?
       Because a pixel's terrain bin only depends on `(elev > threshold, slope_bin, aspect_is_warm)`:
       - `slope_bin`: `0` ($<10\%$), `1` ($10\text{–}25\%$), `2` ($25\text{–}35\%$), `3` ($35\text{–}100\%$), `4` ($>100\%$)
       - `aspect_warm`: `0` (cool: $285\text{–}359^\circ$ or $0\text{–}134^\circ$), `1` (warm: $135\text{–}284^\circ$)
       - `above_thold`: `0` ($\le \text{thold}$), `1` ($> \text{thold}$)
       From `(raw_terrain_bin, BGC_ZONE, BEUMC_S1:3)`, DuckDB deterministically derives the exact per-pixel `SLOPE_MOD` (`j, k, q, w, z, NULL`) and per-pixel `ABOVE_ELEV_THOLD` (`Y, N`) even if `BEUMC_S1:3` changes later in rules!
3. **Raster-Resolution RRM Calculation in DuckDB:**
   - Expand `VRIBEM_FDL` by joining with `POLY_TERRAIN_COUNTS` on `poly_id` to form a lightweight virtual view `V_VRIBEM_RRM_CELLS` (~1.2M rows for all of Skeena, **no geometry column needed**), where:
     - `SLOPE_MOD` = per-pixel `SLOPE_MOD`
     - `ABOVE_ELEV_THOLD` = per-pixel `ABOVE_ELEV_THOLD`
     - `area_m2` = `n_pixels * cell_area_m2` (exact pixel area in that terrain class!)
   - Run `create_RRM_ecosystem_moose_duckdb` and `create_RRM_ecosystem_bear_duckdb` on `V_VRIBEM_RRM_CELLS` (using `area_m2` instead of `ST_Area(Shape)`).
   - Run `rrm_calc_ratings()` in R (takes <5 seconds on unique ecosystem table).
   - Run `merge_rrm_on_vri_duckdb` on `V_VRIBEM_RRM_CELLS` to get all 10 metrics per wildlife value (`_6C_SU_1..3`, `_RSI_SU_1..3`, `_6C_SU_HV`, `_RSI_SU_WA`, `_6C_SU_WA`, `_6C_CAP_1..3`, `_RSI_CAP_1..3`, `_6C_CAP_HV`, `_RSI_CAP_WA`, `_6C_CAP_WA`) for every `(poly_id, raw_terrain_bin)`!
4. **Fast Materialization of Output Rasters & Vector Summary:**
   - **Raster Output:** Stream block-by-block over the 2-band index raster `(poly_id, raw_terrain_bin)`, lookup the computed ratings for each `(poly_id, raw_terrain_bin)` via a fast integer hash/array index in R/C++, and write out tiled, DEFLATE-compressed GeoTIFFs (`INT1U` for `_6C` ratings `1..6`, `FLT4S` for `_RSI` values `0..1`).
     - A `_6C` rating raster (`INT1U` + DEFLATE) for all of Skeena is only **~15–30 MB per layer**!
     - An `_RSI` raster (`FLT4S` + DEFLATE) for all of Skeena is only **~80–150 MB per layer**!
   - **Vector Output (`clean_vri_bem_output`):**
     - We also aggregate the pixel-level RRM ratings back to `poly_id` (or attach polygon-level RRM ratings) so the client gets the complete `sf` / GeoPackage vector dataset with all environmental columns (`clean_vri_bem_output` / `simplify_vri_bem_output`) **plus** the high-resolution rating rasters!

---

### Option 2: Zero-Upstream-Compromise Upgrade (Per-Pixel `ABOVE_ELEV_THOLD` & `SLOPE_MOD` in `update_beu_from_rules` Too!)
Notice what Riley said in his Oct 10 email:
> *"For the `ABOVE_ELEV_THOLD` variable, ideally it would be calculated as a raster directly from the DEM and not aggregated."*

Why did Nicolas warn Riley that `update_beu_from_rules` uses polygon-averaged `ABOVE_ELEV_THOLD` and `SLOPE_MOD`? Because previously, running `update_beu_from_rules` at raster resolution meant running `terra_rrm_apply_rules()` on a 60-band raster stack!
**With our `POLY_TERRAIN_COUNTS` architecture in DuckDB, we can actually run `vribem_beu_rules_update` on per-pixel `ABOVE_ELEV_THOLD` (and even per-pixel `SLOPE_MOD`!) in DuckDB in seconds, with zero raster stack overhead:**
- Before `vribem_beu_rules_update`, split each polygon's attribute row (excluding `Shape` geometry, which stays in `VRIBEM_GEOM(poly_id, Shape)`) into its `(poly_id, raw_terrain_bin)` sub-rows (1 to 2 rows per polygon if splitting by `ABOVE_ELEV_THOLD` only, or ~2.5 rows per polygon if splitting by both `SLOPE_MOD` and `ABOVE_ELEV_THOLD`).
- Run `vribem_beu_rules_update`, `calc_forest_age_class_duckdb`, `merge_unique_ecosystem_fields_duckdb`, `find_crown_area_dominant_values_duckdb`, `create_RRM_ecosystem_duckdb`, and `merge_rrm_on_vri_duckdb` directly on that DuckDB attribute table!
- **Result:** Even `BEUMC_S1`, `STRCT_S`, `STAND_A`, `SNOW_CODE`, and `CROWN_ALL` respect the exact per-pixel `ABOVE_ELEV_THOLD` (and optionally per-pixel `SLOPE_MOD`) at 25m DEM resolution—while still running in DuckDB in minutes on a normal laptop!

---

## 4. Point-by-Point Plan for All Client Deliverables

| # | Client Deliverable (from Riley's Emails) | Status & Implementation Plan |
|---|---|---|
| **1** | **Add Terrain Roughness Index (`MEAN_TRI`) aggregate to polygons** | **Done in `qwack` / `BEM2PEM-2`** (`prepare_terrain_raster()` in `R/terrain_utils.R`, `MEAN_TRI` in `R/merge_elevation_duckdb.R` and `R/clean_vri_bem_output.R`). Verify and preserve in unified branch. |
| **2** | **Output `_RSI` values (`SU_1..3`, `CAP_1..3`, `SU_WA`, `CAP_WA`) and compute `_6C_SU_WA` / `_6C_CAP_WA` from weighted-average RSI using predetermined breaks (`NA` if decile 1 is `NA`)** | **Done in `qwack` / `BEM2PEM-2`** (`R/calc_capability_rating.R`, `R/merge_rrm_on_vri.R`, `R/merge_rrm_on_vri_duckdb.R`). Verify column naming (`_6C_CAP_WA` vs Riley's typo `_6C_SU_CAP` in email). |
| **3** | **Hybrid Vector + Raster RRM Process (runs on a regular laptop, outputs rating/RSI rasters + environmental vector)** | **New Core Implementation:**<br>1. Enhance `merge_elevation_duckdb()` to optionally save the 2-band index raster `(poly_id, terrain_bin)` and `POLY_TERRAIN_COUNTS` table in DuckDB during the single DEM pass.<br>2. Add `create_RRM_ecosystem_raster_duckdb()` & `merge_rrm_on_vri_raster_duckdb()` that evaluate RRM per `(poly_id, terrain_bin)` cell-group in DuckDB (supporting both Option 1 and Option 2).<br>3. Add `write_rrm_rasters()` to stream block-by-block over the index raster and write compressed GeoTIFFs (`_6C` as `INT1U`, `_RSI` as `FLT4S`) for Moose & Bear.<br>4. Aggregate pixel-weighted RSI/ratings back to `VRIBEM` polygons so the vector output also reflects the high-resolution terrain ratings. |
| **4** | **Forest Disturbance Layer (`FDL`) / `CCB` fallback (`MRSRD_Y`, `MRSRD_A`, `MRSRD_D`, `MRSRD_S`, `SIFA`, `DSTRB_HIST`)** | **Done in `BEM2PEM-2`** (`scripts/SkWERM_PEM_run_example_duckdb.R` & `calc_forest_age_class_duckdb.R`). Wrap the CCB-to-FDL view creation into a clean helper function `prepare_fdl_view_duckdb(conn)` so scripts don't need manual SQL boilerplate. |
| **5** | **Merge small polygon slivers (< 1000 m²) weighted by ecosystem similarity** | **Implemented in `qwack` / `BEM2PEM-2`** (`merge_small_polygon_slivers()` in `R/clean_vri_bem_output.R`), **AND** Riley noted in Oct 10 email: *"Sliver polygons won't be as much of a concern with the raster approach."*<br>**Important Performance Note:** The current `repeat` loop in `merge_small_polygon_slivers()` uses `sf::st_touches` / `sf::st_union` one sliver at a time in R, which will be slow on large AOIs with thousands of slivers. We should make it optional (`merge_slivers = FALSE` by default when using raster RRM) AND optimize it using DuckDB / spatial indexing if enabled on large vector outputs. |
| **6** | **PEM Integration Pilot (Deception Lake AOI: single decile, fallback to `BEUMC_S1` when `.pred_class` is non-forested, keep `SITE_M3A` from BEM)** | **Implemented in `BEM2PEM-2`** (`R/merge_vri_pem_duckdb.R`, single-decile support in `create_RRM_ecosystem_duckdb.R` and `merge_unique_ecosystem_fields_duckdb.R`). Also ensure `merge_rrm_on_vri_duckdb` supports 1-decile PEM mode (no `_2`, `_3`, `_WA`, `_HV` columns when single-decile PEM is used, as Riley requested). |
| **7** | **Quarto / R Markdown Referral Report (separate project/workflow)** | Already drafted in repo; ready for reference layer list from Riley. |

---

## 5. Deep Dive: How the Index-Raster + DuckDB RRM Engine Works

```mermaid
flowchart TD
    subgraph Phase1["Phase 1: DuckDB Vector & Polygon Corrections"]
        A["VRI + BEM (or PEM) Intersection\n(merge_vri_bem_duckdb)"] --> B["Amend Large Polygons & Lake/River/Wetland Corrections\n(DuckDB Spatial)"]
        B --> C["Disturbance Merge (FDL/CCB + Fire)\n(merge_geometry_duckdb)"]
    end

    subgraph Phase2["Phase 2: Single-Pass DEM Bridge (merge_elevation_duckdb)"]
        C --> D["Rasterize poly_id (1 band INT4S) onto DEM Grid"]
        E["DEM Raster (Elev, Slope, Aspect, TRI)"] --> F["Stream Blocks in Single Pass"]
        D --> F
        F --> G1["Polygon Stats Table\n(ELEV, MEAN_SLOPE, MEAN_ASP, MEAN_TRI,\nSLOPE_MOD_POLY, ABOVE_ELEV_POLY)"]
        F --> G2["DuckDB Table: POLY_TERRAIN_COUNTS\n(poly_id, terrain_bin, n_pixels)\n~2.5 rows per polygon"]
        F --> G3["Disk Index Raster (2 bands, ~250MB):\nBand 1: poly_id (INT4S)\nBand 2: terrain_bin (INT1U)"]
    end

    subgraph Phase3["Phase 3: Rules, Ecosystem LUT & Raster-RRM in DuckDB"]
        G1 --> H["BEU Rules + Forest Age + Unique Ecosystem LUT + Crown\n(DuckDB Tabular SQL)"]
        G2 --> I["Join Polygon Attributes × POLY_TERRAIN_COUNTS\nDerive exact per-pixel (SLOPE_MOD, ABOVE_ELEV_THOLD)"]
        H --> I
        I --> J["create_RRM_ecosystem_duckdb\n(Exact pixel Hectares per unique ecosystem)"]
        J --> K["rrm_calc_ratings() in R\n(Moose & Grizzly Bear templates)"]
        K --> L["merge_rrm_on_vri_duckdb\non (poly_id, terrain_bin) table"]
    end

    subgraph Phase4["Phase 4: Outputs (Both Raster & Vector)"]
        L --> M1["write_rrm_rasters():\nStream (poly_id, terrain_bin) index raster\n→ Write 25m GeoTIFFs for _6C and _RSI"]
        L --> M2["Aggregate / Join back to Polygons\n→ clean_vri_bem_output() Vector GPKG"]
        G3 --> M1
    end
```

### Why `terrain_bin` (`INT1U`, 1 byte) Is So Clean
Every pixel on the DEM has:
- `elev` (numeric)
- `slope_pct` $= \text{slope\_rad} \times \frac{180}{\pi \cdot 90} \times 100$
- `aspect_deg` $= \text{aspect\_rad} \times \frac{180}{\pi}$

For any given `elevation_threshold` (e.g. 1400m or 1500m), any pixel's terrain behavior in `SLOPE_MOD` and `ABOVE_ELEV_THOLD` is completely determined by a 1-byte integer `terrain_bin` $\in \{0, \dots, 15\}$:
- **Bit 0 (`above_elev`)**: `1` if `elev > elevation_threshold`, `0` otherwise $\implies$ `ABOVE_ELEV_THOLD = 'Y'` vs `'N'`.
- **Bits 1–3 (`slope_aspect_class`)**:
  - `0`: `slope_pct < 10` or `slope_pct IS NULL` or `aspect_deg IS NULL` $\implies$ `SLOPE_MOD = NULL`
  - `1`: `10 <= slope_pct < 25` $\implies$ `SLOPE_MOD = 'j'` (for all BGC zones)
  - `2`: `25 <= slope_pct < 35` and **cool** aspect ($285\text{–}359^\circ$ or $0\text{–}134^\circ$) $\implies$ `'j'` if `BGC_ZONE IN ('CWH','MH')`, else `'k'`
  - `3`: `25 <= slope_pct < 35` and **warm** aspect ($135\text{–}284^\circ$) $\implies$ `'j'` if `BGC_ZONE IN ('CWH','MH')`, else `'w'`
  - `4`: `35 <= slope_pct <= 100` and **cool** aspect $\implies$ `'k'`
  - `5`: `35 <= slope_pct <= 100` and **warm** aspect $\implies$ `'w'`
  - `6`: `slope_pct > 100` and **cool** aspect $\implies$ `'q'`
  - `7`: `slope_pct > 100` and **warm** aspect $\implies$ `'z'`

*(Note: If Huckleberry is also run on rasters, 2 more bits can encode `HUCK_ASP` and `HUCK_ELEV_Thold`, still fitting inside a single `INT1U` byte $< 64$!)*

Look at what this gives us:
1. `terrain_bin` is **100% independent of `BGC_ZONE` and `BEUMC`**! It depends *only* on the DEM!
2. Once `(poly_id, terrain_bin)` is counted per polygon in `merge_elevation_duckdb`, even if `BEUMC_S1:3` is later modified by `vribem_beu_rules_update` (e.g., changing to/from a water code), DuckDB immediately knows the exact `SLOPE_MOD` and `ABOVE_ELEV_THOLD` of `(poly_id, terrain_bin)`!
3. And to write the final 25m $\times$ 25m rasters (`MALAN_WFD_6C_SU_WA.tif`, etc.), we just map `(poly_id, terrain_bin) -> value` in a single blockwise pass!
