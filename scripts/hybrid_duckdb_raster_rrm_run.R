# ==============================================================================
# Unified Hybrid Vector-DuckDB + 25m Raster-RRM Pipeline (2026)
# ==============================================================================
# Satisfies Riley Waytes' (BC WLRS:EX) March–October 2026 requirements:
#   1. All expensive spatial overlays & ecosystem rules run in DuckDB on vectors.
#   2. Single-pass 25m DEM scan writes a compact 2-band (poly_id, terrain_bin)
#      index raster (~200 MB for all of Skeena) and a POLY_TERRAIN_COUNTS table
#      in DuckDB (~2.5 rows per polygon).
#   3. RRM ratings (Moose, Grizzly Bear) are evaluated at exact 25m pixel
#      resolution in DuckDB in seconds, producing both:
#        - 25m RRM suitability & capability GeoTIFF rasters (_6C & _RSI)
#        - Polygon vector tables with pixel-area-weighted RSI & ratings
#   4. Supports both:
#        - Option A (per-pixel terrain in RRM; polygon terrain in BEU rules)
#        - Option B (Zero-Compromise: per-pixel terrain in BOTH BEU rules & RRM)
#      and both BEM (3-decile) and PEM (1-decile with BEM non-forested fallback).
# ==============================================================================

#' Run the hybrid vector-DuckDB + 25m raster-RRM pipeline
#'
#' @param conn A DuckDB connection created by `init_conn()`.
#' @param aoi_wkt WKT polygon string defining the Area of Interest.
#' @param elev_rast `terra::SpatRaster` or file path to the 25m DEM GeoTIFF.
#' @param use_pem Logical; if `TRUE`, runs `merge_vri_pem_duckdb()` and uses
#'   PEM as the primary ecosystem map with BEM fallback for non-forested units.
#' @param terrain_mode Character: `"option_a"` (default: polygon terrain for
#'   BEU rules, exact 25m pixel terrain for RRM) or `"option_b"` (Zero-Compromise:
#'   exact 25m pixel terrain for both BEU rules and RRM).
#' @param elevation_threshold Numeric elevation threshold in metres (default `1400`).
#' @param rules_xl Optional path to the forested BEU rules Excel workbook.
#' @param unique_eco_csv Path to the unique ecosystem LUT CSV.
#' @param output_raster_dir Directory where the 2-band index raster and final
#'   25m RRM GeoTIFFs will be written.
#' @return A list containing the table names and output paths.
run_hybrid_vri_bem_rrm <- function(
  conn,
  aoi_wkt,
  elev_rast,
  use_pem = FALSE,
  terrain_mode = c("option_a", "option_b"),
  elevation_threshold = 1400,
  rules_xl = NULL,
  unique_eco_csv = system.file("csv/Skeena_VRIBEM_LUT.csv", package = "SSGBMVRI"),
  output_raster_dir = "./hybrid_rrm_outputs"
) {
  terrain_mode <- match.arg(terrain_mode)
  dir.create(output_raster_dir, recursive = TRUE, showWarnings = FALSE)
  index_raster_path <- file.path(output_raster_dir, "vribem_index_poly_terrain.tif")

  if (!nzchar(unique_eco_csv) || !file.exists(unique_eco_csv)) {
    unique_eco_csv <- "inst/csv/Skeena_VRIBEM_LUT.csv"
  }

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

  # 4. Small lakes cut & disturbances (CCB / FDL) BEFORE DEM pass so poly_id is 100% final
  correct_small_lakes_duckdb(
    conn,
    vri_bem_tbl = "VRIBEM",
    lakes_tbl   = "V_LAKES",
    batch_size  = 500L
  )

  has_ccb <- nrow(DBI::dbGetQuery(
    conn,
    "SELECT 1 FROM duckdb_tables() WHERE table_name = 'V_CCB'
     UNION ALL
     SELECT 1 FROM duckdb_views() WHERE view_name = 'V_CCB'"
  )) > 0L

  if (has_ccb) {
    DBI::dbExecute(conn, "
      CREATE OR REPLACE VIEW V_FDL AS (
        SELECT HARVEST_START_YEAR_CALENDAR AS MRSRD_Y,
               'CUT' AS MRSRD_A,
               'CON' AS MRSRD_D,
               'N' AS MRSRD_S,
               2026 - HARVEST_START_YEAR_CALENDAR AS SIFA,
               HARVEST_START_YEAR_CALENDAR || '_CUT_N_CON' AS DSTRB_HIST,
               Shape
        FROM V_CCB
      );")
    merge_geometry_duckdb(
      conn         = conn,
      x_tbl        = "VRIBEM",
      y_tbl        = "V_FDL",
      tolerance_m2 = 10,
      result_tbl   = "VRIBEM"
    )
  }

  # 5. Single-pass DEM extraction: computes polygon terrain summary + writes
  #    2-band (poly_id, terrain_bin) index raster + POLY_TERRAIN_COUNTS table
  if (is.character(elev_rast)) {
    elev_rast <- terra::rast(elev_rast)
  }
  merge_elevation_duckdb(
    conn                = conn,
    vri_bem_tbl         = "VRIBEM",
    elev_raster         = elev_rast,
    elevation_threshold = elevation_threshold,
    result_tbl          = "VRIBEM",
    terrain_counts_tbl  = "POLY_TERRAIN_COUNTS",
    index_raster_path   = index_raster_path
  )

  # 6. Apply VRI/BEM corrections & BEU rules (Option A on polygons, Option B on cell-groups)
  beu_bec_csv <- system.file("csv/Allowed_BEC_BEUs_NE_ALL.csv", package = "SSGBMVRI")
  if (!nzchar(beu_bec_csv) || !file.exists(beu_bec_csv)) {
    beu_bec_csv <- "inst/csv/Allowed_BEC_BEUs_NE_ALL.csv"
  }
  duckdb::duckdb_read_csv(conn, "beu_bec_corr", beu_bec_csv, temporary = TRUE)

  if (isTRUE(use_pem)) {
    apply_pem_beu_duckdb(conn, vri_bem_tbl = "VRIBEM")
  }

  vribem_corrections_view(conn, vri_bem_tbl = "VRIBEM", beu_bec = "beu_bec_corr")

  if (!is.null(rules_xl) && file.exists(rules_xl)) {
    import_rules_to_duckdb(conn, rules_xl = rules_xl, tbl_name = "beu_update_rules")
    vribem_beu_rules_update(conn, vri_bem = "VRIBEM", rules_tbl = "beu_update_rules")
  }

  # 7. Forest age class & Unique Ecosystem LUT fields
  calc_forest_age_class_duckdb(conn = conn, vri_bem_tbl = "VRIBEM")
  unique_eco_dt <- read_unique_ecosystem_dt(unique_eco_csv)

  if (terrain_mode == "option_b") {
    # Zero-Compromise Mode: expand to (poly_id, terrain_bin) cell-groups and
    # re-apply cliff/slope/elevation BEU rules + LUT fields per terrain bin
    expand_vribem_to_terrain_cells_duckdb(
      conn               = conn,
      vri_bem_tbl        = "VRIBEM",
      terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
      result_tbl         = "VRIBEM_CELL_GROUPS",
      include_shape      = FALSE
    )
    if (!is.null(rules_xl) && file.exists(rules_xl)) {
      vribem_beu_rules_update(conn, vri_bem = "VRIBEM_CELL_GROUPS", rules_tbl = "beu_update_rules")
    }
    merge_unique_ecosystem_fields_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS", unique_ecosystem_dt = unique_eco_dt)
    find_crown_area_dominant_values_duckdb(conn, vri_bem_tbl = "VRIBEM_CELL_GROUPS")
  }

  merge_unique_ecosystem_fields_duckdb(conn, vri_bem_tbl = "VRIBEM", unique_ecosystem_dt = unique_eco_dt)
  find_crown_area_dominant_values_duckdb(conn, vri_bem_tbl = "VRIBEM")

  # 8. Export RRM unique ecosystem table weighted by exact 25m raster pixel counts
  moose_export_dt <- create_RRM_ecosystem_moose_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRIBEM",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS"
  )

  list(
    polygon_tbl        = "VRIBEM",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
    cell_groups_tbl    = if (terrain_mode == "option_b") "VRIBEM_CELL_GROUPS" else NULL,
    index_raster_path  = index_raster_path,
    moose_export_dt    = moose_export_dt
  )
}
