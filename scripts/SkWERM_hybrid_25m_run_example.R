# ==============================================================================
# SkWERM Hybrid DuckDB + 25m Raster-RRM Workflow (2026)
# ==============================================================================
# Linear step-by-step workflow using the 2026 hybrid DuckDB + 25m pipeline:
#   - Out-of-core DuckDB spatial overlays (no RAM blowups on large AOIs)
#   - Single-pass 25m DEM scan producing the 2026 categorical terrain fields:
#       * ELEV_BAND  ("0-1200", "1201-1500", "1501+")
#       * ASPECT_CAT ("Flat", "North", "East", "South", "West")
#       * SLOPE_CAT  ("Flat", "VL", "L", "M", "H-VH")
#     while retaining SLOPE_MOD for upstream cliff / BEU update rules
#   - Configurable 25m river buffer (default 100 m; set NULL for legacy
#     whole-polygon river touch) restricting SITE_M3A = 'a' and flat (<10%)
#     riparian floodplain updates to pixels inside the river buffer
#   - Both BEU terrain rules and RRM ratings evaluated at exact 25m resolution
#   - Optional PEM override (use_pem = TRUE) with BEM non-forested fallback
#   - Exports 25m GeoTIFF RRM rating rasters + polygon GeoPackage
#
# INPUTS TO UPDATE BELOW BEFORE RUNNING:
#   [REQUIRED] bem_dsn          : Local Skeena BEM .gdb (used once by init_db())
#   [REQUIRED] dem_path         : Local 25m DEM GeoTIFF
#   [OPTIONAL] rules_xl         : Bundled 2026 forested BEU rules .csv (or custom .xlsx/.csv)
#   [OPTIONAL] fdl_dsn / layer  : Forest Disturbance Layer (NULL = V_CCB mock)
#   [OPTIONAL] pem_dsn          : PEM .gpkg (required only if use_pem = TRUE)
#   [REQUIRED] rsi_source_moose & moose_templates (2026 RRM Excel templates)
#   [REQUIRED] rsi_source_bear  & bear_templates  (2026 RRM Excel templates)
# ==============================================================================

library(ssgbm)      # Or devtools::load_all() when running from the repo folder
library(data.table)
library(DBI)

# ==============================================================================
# 0. Configuration — EDIT PATHS FOR YOUR LOCAL MACHINE
# ==============================================================================

# --- DuckDB memory / scratch settings ---
duckdb_tmpdir <- "./duckdb_tmp"
memory_limit  <- "14GB"
threads       <- 2L

# --- Local spatial & lookup inputs ---
data_dir       <- "../SSGBM-VRI-BEM-data"
bem_dsn        <- file.path(data_dir, "Skeena_BEM.gdb")
dem_path       <- file.path(data_dir, "DEM_tif", "dem.tif")
rules_xl       <- system.file("csv/Rules_for_scripting_improved_forested_BEUs_Skeena_15Sep2026.csv", package = "ssgbm")
fdl_dsn        <- NULL # Optional Forest Disturbance Layer (NULL = mock from V_CCB)
fdl_layer      <- NULL # Optional layer name if fdl_dsn is a multi-layer .gdb
use_pem        <- FALSE
pem_dsn        <- NULL # e.g. file.path(data_dir, "PEM", "PEM_Mar2026.gpkg")
unique_eco_csv <- system.file("csv/Skeena_VRIBEM_LUT.csv", package = "ssgbm")

# --- River buffer distance (metres) ---
# Default 100 m (4 x 25m pixels). Set to NULL to revert to legacy whole-polygon river touch.
river_buffer_m <- 100

# --- Output directory ---
output_dir        <- "./hybrid_25m_outputs"
index_raster_path <- file.path(output_dir, "vribem_index_poly_terrain.tif")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# --- 2026 Moose RRM templates & RSI workbook (set unused seasons to NULL) ---
rsi_source_moose <- file.path(data_dir, "SkWERM/MOOSE/RRM/RRM_inputs/RSI_SOURCE of Ratings for Initial Attributes Tab in Models_MALAN_Skeena_15May2023.xlsx")
moose_templates  <- list(
  MALAN_GFD = file.path(data_dir, "SkWERM/MOOSE/RRM/RRM_inputs/MALAN_GFD_WHR_SSGBM_template.xlsx"),
  MALAN_WFD = file.path(data_dir, "SkWERM/MOOSE/RRM/RRM_inputs/MALAN_WFD_WHR_SSGBM_template.xlsx"),
  MALAN_WST = file.path(data_dir, "SkWERM/MOOSE/RRM/RRM_inputs/MALAN_WST_WHR_SSGBM_template.xlsx")
)

# --- 2026 Grizzly Bear RRM templates & RSI workbook (set unused seasons to NULL) ---
rsi_source_bear  <- file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/GM_31-March-2023_GB_BEUMC_RRM_Ratings_Skeena_Region.xlsx")
bear_templates   <- list(
  MURAR_PEFD = file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/MURAR_PEFD_WHR_SSGBM_template.xlsx"),
  MURAR_PLFD = file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/MURAR_PLFD_WHR_SSGBM_template.xlsx"),
  MURAR_SFD  = file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/MURAR_SFD_WHR_SSGBM_template.xlsx"),
  MURAR_FFD  = file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/MURAR_FFD_WHR_SSGBM_template.xlsx"),
  MURAR_HI   = file.path(data_dir, "SkWERM/GRIZZLY_BEAR/RRM/MURAR_HI_WHR_SSGBM_template.xlsx")
)

# ==============================================================================
# Step 0: Initialize DuckDB (uncomment init_db() on your first run)
# ==============================================================================

# init_db(bem_dsn = bem_dsn, pem_dsn = pem_dsn)

conn <- init_conn(
  temp_dir     = duckdb_tmpdir,
  memory_limit = memory_limit,
  threads      = threads
)
on.exit(DBI::dbDisconnect(conn, shutdown = TRUE), add = TRUE)

# ==============================================================================
# Step 1: Define Area of Interest (AOI) and filter spatial layers
# ==============================================================================

# Option A — small 2 km x 2 km test box in EPSG:3005 (runs in a few seconds):
aoi_wkt <- "POLYGON ((1000000 960000, 1002000 960000, 1002000 962000, 1000000 962000, 1000000 960000))"

# Option B — filter by TSA name (e.g. "Pacific", "Bulkley", "Kalum"):
# aoi_wkt <- get_aoi_wkt_from_tsa(conn, aoi_name = "Pacific")

# Option C — read a custom boundary shapefile / GeoPackage / GDB:
# aoi_wkt <- sf::st_read("path/to/aoi.gpkg") |>
#   sf::st_transform(3005) |> sf::st_union() |> wk::as_wkt() |> as.character()

filter_views_aoi(conn, aoi_wkt, build_spatial_index = FALSE)

# ==============================================================================
# Step 1a: VRI + PEM (optional) + BEM intersection & large polygon amendment
# ==============================================================================

if (isTRUE(use_pem)) {
  merge_vri_pem_duckdb(conn)
}

merge_vri_bem_duckdb(conn, validate_intersect = FALSE)

amend_large_polygons_duckdb(
  conn,
  vri_bem_tbl  = "V_VRIBEM",
  lakes_tbl    = "V_LAKES",
  glaciers_tbl = "V_GLACIERS",
  wetlands_tbl = "V_WETLANDS",
  bem_tbl      = "V_BEM",
  result_tbl   = "VRIBEM"
)

# ==============================================================================
# Step 1b: Small lakes, disturbances (FDL / CCB) & fire perimeters BEFORE DEM
# ==============================================================================

correct_small_lakes_duckdb(
  conn,
  vri_bem_tbl = "VRIBEM",
  lakes_tbl   = "V_LAKES",
  batch_size  = 500L
)

fdl_tbl <- load_fdl_duckdb(conn, dsn = fdl_dsn, layer = fdl_layer, aoi_wkt = aoi_wkt)
if (!is.null(fdl_tbl)) {
  merge_geometry_duckdb(
    conn         = conn,
    x_tbl        = "VRIBEM",
    y_tbl        = fdl_tbl,
    tolerance_m2 = 10,
    result_tbl   = "VRIBEM"
  )
}

merge_fire_perimeters_duckdb(
  conn        = conn,
  vri_bem_tbl = "VRIBEM",
  fire_tbl    = "V_FIRE"
)

# ==============================================================================
# Step 2: Single-pass 25m DEM + River Buffer extraction
# ==============================================================================

elev_rast <- terra::rast(dem_path)

merge_elevation_duckdb(
  conn               = conn,
  vri_bem_tbl        = "VRIBEM",
  elev_raster        = elev_rast,
  result_tbl         = "VRIBEM",
  terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
  index_raster_path  = index_raster_path,
  rivers_tbl         = if (!is.null(river_buffer_m)) "V_RIVERS" else NULL,
  river_buffer_m     = river_buffer_m
)

# ==============================================================================
# Step 3: VRI-BEM corrections, wetlands, forested BEU rules & optional PEM
# ==============================================================================

duckdb::duckdb_read_csv(
  conn, "beu_bec_corr",
  system.file("csv/Allowed_BEC_BEUs_NE_ALL.csv", package = "ssgbm"),
  temporary = TRUE
)

vribem_corrections_view(
  conn,
  vri_bem_tbl          = "VRIBEM",
  beu_bec              = "beu_bec_corr",
  skip_river_adjacency = !is.null(river_buffer_m)
)

duckdb::duckdb_read_csv(
  conn, "beu_wetland_updates",
  system.file("csv/beu_wetland_updates.csv", package = "ssgbm"),
  temporary = TRUE
)

vri_bem_wetlands_corrections_view(
  conn,
  vri_bem             = "VRIBEM",
  beu_wetland_updates = "beu_wetland_updates",
  skip_riparian       = TRUE # Applied at 25m resolution on flat river-buffered cells in Step 5
)

if (!is.null(rules_xl) && file.exists(rules_xl)) {
  import_rules_to_duckdb(conn, rules_xl = rules_xl, tbl_name = "beu_update_rules")
  vribem_beu_rules_update(conn, vri_bem = "VRIBEM", rules_tbl = "beu_update_rules")
} else {
  warning("Forested BEU rules workbook not found (`rules_xl`): skipping vribem_beu_rules_update().")
}

if (isTRUE(use_pem)) {
  apply_pem_beu_duckdb(conn, vri_bem_tbl = "VRIBEM")
}

# ==============================================================================
# Step 4: Forest age class & Unique Ecosystem LUT fields
# ==============================================================================

calc_forest_age_class_duckdb(conn = conn, vri_bem_tbl = "VRIBEM")

unique_eco_dt <- read_unique_ecosystem_dt(unique_eco_csv)
merge_unique_ecosystem_fields_duckdb(conn, vri_bem_tbl = "VRIBEM", unique_ecosystem_dt = unique_eco_dt)
find_crown_area_dominant_values_duckdb(conn, vri_bem_tbl = "VRIBEM")

# ==============================================================================
# Step 5: Expand to 25m (poly_id x terrain_bin) cell-groups & apply 25m rules
# ==============================================================================

expand_vribem_to_terrain_cells_duckdb(
  conn               = conn,
  vri_bem_tbl        = "VRIBEM",
  terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
  result_tbl         = "VRIBEM_CELL_GROUPS",
  include_shape      = FALSE
)

apply_cell_group_terrain_rules_duckdb(
  conn            = conn,
  cell_groups_tbl = "VRIBEM_CELL_GROUPS",
  apply_cliff     = TRUE,
  apply_riparian  = TRUE
)

if (!is.null(rules_xl) && file.exists(rules_xl)) {
  vribem_beu_rules_update(conn, vri_bem = "VRIBEM_CELL_GROUPS", rules_tbl = "beu_update_rules")
}

if (isTRUE(use_pem)) {
  apply_pem_beu_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS")
}

merge_unique_ecosystem_fields_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS", unique_ecosystem_dt = unique_eco_dt)
find_crown_area_dominant_values_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS")

# ==============================================================================
# Step 6: Build 2026 RRM Ecosystem Table (SLOPE_CAT, ASPECT_CAT, ELEV_BAND)
# ==============================================================================

moose_export_dt <- create_RRM_ecosystem_moose_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS")
data.table::fwrite(moose_export_dt, file.path(output_dir, "RRM_ecosystem_2026.csv"))

# ==============================================================================
# Step 7a: Moose RRM Ratings -> 25m GeoTIFF Rasters + Polygon Ratings
# ==============================================================================

moose_rated_dt <- calc_rrm_species_ratings(
  export_dt  = moose_export_dt,
  rsi_source = rsi_source_moose,
  templates  = moose_templates,
  animal     = "moose"
)

merge_rrm_on_cells_duckdb(
  conn                  = conn,
  vri_bem_tbl           = "VRIBEM_CELL_GROUPS",
  rrm_dt                = moose_rated_dt,
  animal                = "moose",
  terrain_counts_tbl    = "POLY_TERRAIN_COUNTS",
  cell_rrm_tbl          = "RRM_CELLS_MOOSE",
  aggregate_to_polygons = TRUE,
  polygon_tbl           = "VRIBEM"
)

write_rrm_rasters(
  conn         = conn,
  cell_rrm_tbl = "RRM_CELLS_MOOSE",
  index_raster = index_raster_path,
  output_dir   = file.path(output_dir, "rasters_moose"),
  prefix       = "moose_"
)

# ==============================================================================
# Step 7b: Grizzly Bear RRM Ratings -> 25m GeoTIFF Rasters + Polygon Ratings
# ==============================================================================

bear_export_dt <- create_RRM_ecosystem_bear_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS")

bear_rated_dt <- calc_rrm_species_ratings(
  export_dt  = bear_export_dt,
  rsi_source = rsi_source_bear,
  templates  = bear_templates,
  animal     = "bear"
)

merge_rrm_on_cells_duckdb(
  conn                  = conn,
  vri_bem_tbl           = "VRIBEM_CELL_GROUPS",
  rrm_dt                = bear_rated_dt,
  animal                = "bear",
  terrain_counts_tbl    = "POLY_TERRAIN_COUNTS",
  cell_rrm_tbl          = "RRM_CELLS_BEAR",
  aggregate_to_polygons = TRUE,
  polygon_tbl           = "VRIBEM"
)

write_rrm_rasters(
  conn         = conn,
  cell_rrm_tbl = "RRM_CELLS_BEAR",
  index_raster = index_raster_path,
  output_dir   = file.path(output_dir, "rasters_bear"),
  prefix       = "bear_"
)

# ==============================================================================
# Step 8: Export final polygon output to GeoPackage
# ==============================================================================

gpkg_out <- file.path(output_dir, "SkWERM_hybrid_25m_polygons.gpkg")
DBI::dbExecute(conn, sprintf(
  "COPY (
     SELECT * EXCLUDE (VRI_Shape, Shape), Shape
     FROM VRIBEM
   ) TO '%s' WITH (FORMAT GDAL, DRIVER 'GPKG', SRS 'EPSG:3005');",
  gsub("\\\\", "/", gpkg_out)
))
