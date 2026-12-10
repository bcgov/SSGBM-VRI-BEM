# ==============================================================================
# Unified Hybrid Vector-DuckDB + 25m Raster-RRM Pipeline (2026)
# ==============================================================================
# Zero-Compromise Hybrid Architecture:
#   1. All expensive spatial overlays & ecosystem rules run in DuckDB on vectors.
#   2. Single-pass 25m DEM + river buffer scan writes a compact 2-band
#      (poly_id, terrain_bin) index raster and POLY_TERRAIN_COUNTS in DuckDB.
#   3. Expanding to (poly_id x terrain_bin) cell-groups evaluates BOTH BEU rules
#      (cliffs CL, flat river-buffered floodplains, forested BEU rules) AND
#      2026 RRM ratings (ELEV_BAND, ASPECT_CAT, SLOPE_CAT) at exact 25m
#      resolution, producing both 25m GeoTIFF rasters and vector tables.
#   4. Supports both BEM (3-decile) and PEM (1-decile with BEM non-forested
#      fallback).
# ==============================================================================

#' Run the hybrid vector-DuckDB + 25m raster-RRM pipeline
#'
#' @param conn A DuckDB connection created by `init_conn()`.
#' @param aoi_wkt WKT polygon string defining the Area of Interest.
#' @param elev_rast `terra::SpatRaster` or file path to the 25m DEM GeoTIFF.
#' @param use_pem Logical; if `TRUE`, runs `merge_vri_pem_duckdb()` and uses
#'   PEM as the primary ecosystem map with BEM fallback for non-forested units.
#' @param river_buffer_m Numeric buffer distance in metres around `V_RIVERS` for
#'   25m pixel-level `SITE_M3A = 'a'` and flat floodplain updates (default `100`).
#'   Set to `NULL` to disable per-pixel river buffering and keep legacy
#'   whole-polygon river adjacency.
#' @param rules_xl Optional path to the forested BEU rules Excel workbook.
#' @param fdl_dsn Optional path to a Forest Disturbance Layer dataset (falls back
#'   to `V_CCB` when `NULL`).
#' @param fdl_layer Optional layer name within `fdl_dsn`.
#' @param unique_eco_csv Path to the unique ecosystem LUT CSV.
#' @param output_raster_dir Directory where the 2-band index raster and final
#'   25m RRM GeoTIFFs will be written.
#' @return A list containing the table names, output paths, and 2026 RRM
#'   ecosystem table.
run_hybrid_vri_bem_rrm <- function(
  conn,
  aoi_wkt,
  elev_rast,
  use_pem = FALSE,
  river_buffer_m = 100,
  rules_xl = NULL,
  fdl_dsn = NULL,
  fdl_layer = NULL,
  unique_eco_csv = system.file("csv/Skeena_VRIBEM_LUT.csv", package = "ssgbm"),
  output_raster_dir = "./hybrid_rrm_outputs"
) {
  dir.create(output_raster_dir, recursive = TRUE, showWarnings = FALSE)
  index_raster_path <- file.path(output_raster_dir, "vribem_index_poly_terrain.tif")

  # 1. Filter spatial layers to AOI
  filter_views_aoi(conn, aoi_wkt, build_spatial_index = FALSE)

  # 2. Optional VRI + PEM intersection
  if (isTRUE(use_pem)) {
    merge_vri_pem_duckdb(conn)
  }

  # 3. VRI + BEM intersection & large polygon amendment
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

  # 4. Small lakes cut & disturbances (FDL / CCB) BEFORE DEM pass so poly_id is final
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

  # 5. Single-pass 25m DEM + river buffer extraction
  if (is.character(elev_rast)) {
    elev_rast <- terra::rast(elev_rast)
  }
  has_rivers <- nrow(DBI::dbGetQuery(
    conn,
    "SELECT 1 FROM duckdb_tables() WHERE table_name = 'V_RIVERS'
     UNION ALL
     SELECT 1 FROM duckdb_views() WHERE view_name = 'V_RIVERS'"
  )) > 0L
  use_riv_buf <- has_rivers && !is.null(river_buffer_m)

  merge_elevation_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRIBEM",
    elev_raster        = elev_rast,
    result_tbl         = "VRIBEM",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
    index_raster_path  = index_raster_path,
    rivers_tbl         = if (use_riv_buf) "V_RIVERS" else NULL,
    river_buffer_m     = river_buffer_m
  )

  # 6. Apply VRI/BEM corrections, wetlands, BEU rules & optional PEM override
  beu_bec_csv <- system.file("csv/Allowed_BEC_BEUs_NE_ALL.csv", package = "ssgbm")
  duckdb::duckdb_read_csv(conn, "beu_bec_corr", beu_bec_csv, temporary = TRUE)

  vribem_corrections_view(
    conn,
    vri_bem_tbl          = "VRIBEM",
    beu_bec              = "beu_bec_corr",
    skip_river_adjacency = use_riv_buf
  )

  if (!is.null(rules_xl) && file.exists(rules_xl)) {
    import_rules_to_duckdb(conn, rules_xl = rules_xl, tbl_name = "beu_update_rules")
    vribem_beu_rules_update(conn, vri_bem = "VRIBEM", rules_tbl = "beu_update_rules")
  }

  if (isTRUE(use_pem)) {
    apply_pem_beu_duckdb(conn, vri_bem_tbl = "VRIBEM")
  }

  # 7. Forest age class & Unique Ecosystem LUT fields
  calc_forest_age_class_duckdb(conn = conn, vri_bem_tbl = "VRIBEM")
  unique_eco_dt <- read_unique_ecosystem_dt(unique_eco_csv)

  # 8. Expand to 25m (poly_id x terrain_bin) cell-groups & apply 25m terrain/BEU rules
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

  merge_unique_ecosystem_fields_duckdb(conn, vri_bem_tbl = "VRIBEM", unique_ecosystem_dt = unique_eco_dt)
  find_crown_area_dominant_values_duckdb(conn, vri_bem_tbl = "VRIBEM")

  # 9. Export 2026 RRM unique ecosystem table weighted by exact 25m raster pixel counts
  moose_export_dt <- create_RRM_ecosystem_moose_duckdb(
    conn        = conn,
    vri_bem_tbl = "VRIBEM_CELL_GROUPS"
  )

  list(
    polygon_tbl        = "VRIBEM",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
    cell_groups_tbl    = "VRIBEM_CELL_GROUPS",
    index_raster_path  = index_raster_path,
    river_buffer_m     = if (use_riv_buf) river_buffer_m else NULL,
    moose_export_dt    = moose_export_dt
  )
}
