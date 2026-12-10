library(testthat)
library(duckdb)
library(DBI)
library(sf)
library(terra)
library(data.table)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

make_test_conn <- function() {
  conn <- duckdb::dbConnect(duckdb::duckdb(), ":memory:")
  DBI::dbExecute(conn, "INSTALL spatial; LOAD spatial;")
  conn
}

# Build a 20x10 25m DEM covering two adjacent 250m x 250m polygons (10x10 pixels each):
# Polygon 1: x in [500000, 500250], y in [600000, 600250]
#   - West half (x < 500125): flat low elevation (800m, slope ~ 0%) -> terrain_bin 0
#   - East half (x >= 500125): high elevation (1600m) -> above_elev_bit = 1
# Polygon 2: x in [500250, 500500], y in [600000, 600250]
#   - Uniform steep south-facing slope above 1500m
make_two_poly_dem_and_tbl <- function(conn, tbl_name = "VRIBEM_HYB_TEST") {
  bc_crs <- "EPSG:3005"
  # Add a 1-pixel border around [500000, 500500] x [600000, 600250] so terra::terrain
  # has valid 3x3 neighbours for every interior cell
  r <- terra::rast(
    xmin = 499975, xmax = 500525,
    ymin = 599975, ymax = 600275,
    resolution = 25,
    crs = bc_crs
  )
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))

  # West polygon (x < 500250):
  #   if y >= 600125: elev = 1600 (flat high -> bin 1: slope < 10, above 1500)
  #   if y <  600125: elev = 800  (flat low  -> bin 0: slope < 10, below 1500)
  # East polygon (x >= 500250):
  #   steep south-facing slope (elev increases northward at 12m per 25m = 48% slope, aspect = 180 warm)
  elev <- ifelse(
    xy[, 1] < 500250,
    ifelse(xy[, 2] >= 600125, 1600, 800),
    900 + (xy[, 2] - 600000) * 0.48
  )
  terra::values(r) <- elev

  wkt1 <- "POLYGON ((500000 600000, 500250 600000, 500250 600250, 500000 600250, 500000 600000))"
  wkt2 <- "POLYGON ((500250 600000, 500500 600000, 500500 600250, 500250 600250, 500250 600000))"

  DBI::dbExecute(conn, sprintf(
    "CREATE OR REPLACE TABLE %s AS
     SELECT
       101 AS TEIS_ID, 'NRA' AS ECO_SEC,
       'SBS' AS BGC_ZONE, 'mc' AS BGC_SUBZON, '2' AS BGC_VRT, NULL::VARCHAR AS BGC_PHASE,
       10 AS SDEC_1, 'SB' AS BEUMC_S1, 'T' AS REALM_1, NULL::VARCHAR AS GROUP_1, NULL::VARCHAR AS CLASS_1, NULL::VARCHAR AS KIND_1,
       NULL::VARCHAR AS SITE_M1A, NULL::VARCHAR AS SITE_M1B, '7' AS STRCT_S1, 'C' AS STAND_A1,
       0 AS SDEC_2, NULL::VARCHAR AS BEUMC_S2, NULL::VARCHAR AS REALM_2, NULL::VARCHAR AS GROUP_2, NULL::VARCHAR AS CLASS_2, NULL::VARCHAR AS KIND_2,
       NULL::VARCHAR AS SITE_M2A, NULL::VARCHAR AS SITE_M2B, NULL::VARCHAR AS STRCT_S2, NULL::VARCHAR AS STAND_A2,
       0 AS SDEC_3, NULL::VARCHAR AS BEUMC_S3, NULL::VARCHAR AS REALM_3, NULL::VARCHAR AS GROUP_3, NULL::VARCHAR AS CLASS_3, NULL::VARCHAR AS KIND_3,
       NULL::VARCHAR AS SITE_M3A, NULL::VARCHAR AS SITE_M3B, NULL::VARCHAR AS STRCT_S3, NULL::VARCHAR AS STAND_A3,
       'VH' AS CROWN_ALL, 'M' AS SNOW_CODE,
       'V' AS BCLCS_LV_1, 'T' AS BCLCS_LV_2, 'U' AS BCLCS_LV_3, 'TC' AS BCLCS_LV_4, 'SP' AS BCLCS_LV_5,
       'SX' AS SPEC_CD_1, 80.0 AS SPEC_PCT_1, 'PL' AS SPEC_CD_2, 20.0 AS SPEC_PCT_2,
       NULL::VARCHAR AS SPEC_CD_3, NULL::DOUBLE AS SPEC_PCT_3, NULL::VARCHAR AS SPEC_CD_4, NULL::DOUBLE AS SPEC_PCT_4,
       NULL::VARCHAR AS SPEC_CD_5, NULL::DOUBLE AS SPEC_PCT_5, NULL::VARCHAR AS SPEC_CD_6, NULL::DOUBLE AS SPEC_PCT_6,
       120.0 AS PROJ_AGE_1, 65.0 AS CR_CLOSURE, 80.0 AS COV_PCT_1,
       '5' AS SOIL_MOISTURE_REGIME_1, 'C' AS SOIL_NUTRIENT_REGIME,
       62500.0 AS SHAPE_Area,
       ST_GeomFromText('%s') AS Shape
     UNION ALL
     SELECT
       102 AS TEIS_ID, 'NRA' AS ECO_SEC,
       'ESSF' AS BGC_ZONE, 'mc' AS BGC_SUBZON, NULL::VARCHAR AS BGC_VRT, NULL::VARCHAR AS BGC_PHASE,
       7 AS SDEC_1, 'EF' AS BEUMC_S1, 'T' AS REALM_1, NULL::VARCHAR AS GROUP_1, NULL::VARCHAR AS CLASS_1, NULL::VARCHAR AS KIND_1,
       NULL::VARCHAR AS SITE_M1A, NULL::VARCHAR AS SITE_M1B, '6' AS STRCT_S1, 'M' AS STAND_A1,
       3 AS SDEC_2, 'AV' AS BEUMC_S2, 'T' AS REALM_2, NULL::VARCHAR AS GROUP_2, NULL::VARCHAR AS CLASS_2, NULL::VARCHAR AS KIND_2,
       'a' AS SITE_M2A, NULL::VARCHAR AS SITE_M2B, '3b' AS STRCT_S2, NULL::VARCHAR AS STAND_A2,
       0 AS SDEC_3, NULL::VARCHAR AS BEUMC_S3, NULL::VARCHAR AS REALM_3, NULL::VARCHAR AS GROUP_3, NULL::VARCHAR AS CLASS_3, NULL::VARCHAR AS KIND_3,
       NULL::VARCHAR AS SITE_M3A, NULL::VARCHAR AS SITE_M3B, NULL::VARCHAR AS STRCT_S3, NULL::VARCHAR AS STAND_A3,
       'M' AS CROWN_ALL, 'H' AS SNOW_CODE,
       'V' AS BCLCS_LV_1, 'T' AS BCLCS_LV_2, 'U' AS BCLCS_LV_3, 'TM' AS BCLCS_LV_4, 'OP' AS BCLCS_LV_5,
       'BL' AS SPEC_CD_1, 60.0 AS SPEC_PCT_1, 'AT' AS SPEC_CD_2, 40.0 AS SPEC_PCT_2,
       NULL::VARCHAR AS SPEC_CD_3, NULL::DOUBLE AS SPEC_PCT_3, NULL::VARCHAR AS SPEC_CD_4, NULL::DOUBLE AS SPEC_PCT_4,
       NULL::VARCHAR AS SPEC_CD_5, NULL::DOUBLE AS SPEC_PCT_5, NULL::VARCHAR AS SPEC_CD_6, NULL::DOUBLE AS SPEC_PCT_6,
       90.0 AS PROJ_AGE_1, 35.0 AS CR_CLOSURE, 60.0 AS COV_PCT_1,
       '4' AS SOIL_MOISTURE_REGIME_1, 'B' AS SOIL_NUTRIENT_REGIME,
       62500.0 AS SHAPE_Area,
       ST_GeomFromText('%s') AS Shape",
    tbl_name, wkt1, wkt2
  ))

  list(dem = r, tbl = tbl_name)
}

# ---------------------------------------------------------------------------
# 1. merge_elevation_duckdb: terrain_counts_tbl + index_raster_path
# ---------------------------------------------------------------------------

test_that("merge_elevation_duckdb populates POLY_TERRAIN_COUNTS and writes 2-band index raster", {
  conn <- make_test_conn()
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  env <- make_two_poly_dem_and_tbl(conn)
  idx_tif <- tempfile(fileext = ".tif")
  on.exit(unlink(idx_tif), add = TRUE)

  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = env$dem,
    vri_bem_tbl         = env$tbl,
    elevation_threshold = 1500,
    result_tbl          = "VRIBEM_ELEV",
    terrain_counts_tbl  = "POLY_TERRAIN_COUNTS",
    index_raster_path   = idx_tif
  )

  # 1. Result table has poly_id and 2026 terrain columns
  res <- DBI::dbGetQuery(conn, "SELECT poly_id, TEIS_ID, ELEV, ELEV_BAND, ASPECT_CAT, SLOPE_CAT, ABOVE_ELEV_THOLD, SLOPE_MOD FROM VRIBEM_ELEV ORDER BY poly_id")
  expect_equal(nrow(res), 2L)
  expect_equal(res$poly_id, c(1L, 2L))
  expect_true(all(!is.na(res$ELEV_BAND)))
  expect_true(all(!is.na(res$ASPECT_CAT)))
  expect_true(all(!is.na(res$SLOPE_CAT)))

  # 2. POLY_TERRAIN_COUNTS has exact pixel counts summing to 100 pixels per polygon (10x10 = 100)
  tc <- DBI::dbGetQuery(conn, "SELECT * FROM POLY_TERRAIN_COUNTS ORDER BY poly_id, terrain_bin")
  expect_true(nrow(tc) >= 3L) # Polygon 1 has at least 2 terrain bins (low + high + transition)
  expect_true(all(tc$cell_area_m2 == 625))
  poly_sums <- DBI::dbGetQuery(
    conn,
    "SELECT poly_id, SUM(n_pixels) AS tot_px, SUM(n_pixels * cell_area_m2) AS tot_area
     FROM POLY_TERRAIN_COUNTS GROUP BY poly_id ORDER BY poly_id"
  )
  expect_equal(poly_sums$tot_px, c(100, 100))
  expect_equal(poly_sums$tot_area, c(62500, 62500))

  # 3. Index raster exists, has 2 bands (poly_id, terrain_bin), and matches counts
  expect_true(file.exists(idx_tif))
  idx_r <- terra::rast(idx_tif)
  expect_equal(terra::nlyr(idx_r), 2L)
  expect_equal(names(idx_r), c("poly_id", "terrain_bin"))

  vals <- terra::values(idx_r, dataframe = TRUE)
  valid_vals <- vals[!is.na(vals$poly_id), ]
  expect_equal(nrow(valid_vals), 200L)
  expect_true(all(valid_vals$terrain_bin >= 0 & valid_vals$terrain_bin <= 371))
})

# ---------------------------------------------------------------------------
# 2. Option A: Polygon preparation + Cell-Group RRM + Blockwise Raster Export
# ---------------------------------------------------------------------------

test_that("Option A: cell-group RRM evaluates per-pixel 2026 terrain_bin and exports exact 25m rasters", {
  conn <- make_test_conn()
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  env <- make_two_poly_dem_and_tbl(conn)
  idx_tif <- tempfile(fileext = ".tif")
  out_dir <- tempfile("rrm_rasters_")
  on.exit(unlink(c(idx_tif, out_dir), recursive = TRUE), add = TRUE)

  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = env$dem,
    vri_bem_tbl         = env$tbl,
    elevation_threshold = 1500,
    result_tbl          = "VRIBEM_ELEV",
    terrain_counts_tbl  = "POLY_TERRAIN_COUNTS",
    index_raster_path   = idx_tif
  )

  # Create a synthetic 2026 RRM rating table where rating depends on ELEV_BAND, SLOPE_CAT, and ASPECT_CAT
  # Polygon 1 (SBS/mc/2, BEUMC=SB):
  #   - Flat, ELEV_BAND = '0-1200' -> rating 1 (High, RSI = 1.0)
  #   - Flat, ELEV_BAND = '1501+'  -> rating 5 (Very Low, RSI = 0.05)
  # Polygon 2 (ESSF/mc, BEUMC=EF & AV):
  #   - South-facing slope (atan(0.48) = 25.6 deg -> 28.5% -> SLOPE_CAT = 'VL', ASPECT_CAT = 'South', ELEV_BAND = '0-1200')
  #     -> rating 2 (EF) / 3 (AV)
  rrm_dt <- data.table::data.table(
    Eco_sec       = rep("NRA", 6),
    Bgc_zone      = c("SBS",    "SBS",   "ESSF",   "ESSF",  "ESSF",   "ESSF"),
    Bgc_subzon    = c("mc",     "mc",    "mc",     "mc",    "mc",     "mc"),
    Bgc_vrt       = c("2",      "2",     NA,       NA,      NA,       NA),
    Bgc_phase     = as.character(rep(NA, 6)),
    Beumc         = c("SB",     "SB",    "EF",     "EF",    "AV",     "AV"),
    Site_m3a      = c(NA,       NA,      NA,       NA,      "a",      "a"),
    Slope_cat     = c("Flat",   "Flat",  "VL",     "Flat",  "VL",     "Flat"),
    Aspect_cat    = c("Flat",   "Flat",  "South",  "Flat",  "South",  "Flat"),
    Elev_band     = c("0-1200", "1501+", "0-1200", "0-1200","0-1200", "0-1200"),
    Crown_all     = c("VH",     "VH",    "M",      "M",     NA,       NA),
    Strct_d       = c("7",      "7",     "6",      "6",     "3b",     "3b"),
    Stand_d       = c("C",      "C",     "M",      "M",     NA,       NA),
    Snow_code     = c("M",      "M",     "H",      "H",     "H",      "H"),
    Hectares      = rep(10.0, 6),
    MALAN_WFD_6C  = c(1L,       5L,      2L,       4L,      3L,       4L),
    MALAN_WFD_RSI = c(1.0,      0.05,    0.75,     0.25,    0.50,     0.25),
    MALAN_WS_6C   = c(2L,       6L,      1L,       3L,      2L,       5L),
    MALAN_WS_RSI  = c(0.75,     0.0,     1.0,      0.50,    0.75,     0.05)
  )

  # Ensure FORESTED_1..3 and STS_CLIMAX_1..3 are present on VRIBEM_ELEV for merge_rrm_on_vri_duckdb
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN FORESTED_1 VARCHAR DEFAULT 'Y';")
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN FORESTED_2 VARCHAR DEFAULT 'N';")
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN FORESTED_3 VARCHAR DEFAULT 'N';")
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN STS_CLIMAX_1 VARCHAR DEFAULT '7';")
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN STS_CLIMAX_2 VARCHAR DEFAULT '3b';")
  DBI::dbExecute(conn, "ALTER TABLE VRIBEM_ELEV ADD COLUMN STS_CLIMAX_3 VARCHAR DEFAULT NULL;")

  # Evaluate cell-group RRM and aggregate back to VRIBEM_ELEV
  merge_rrm_on_cells_duckdb(
    conn                  = conn,
    vri_bem_tbl           = "VRIBEM_ELEV",
    rrm_dt                = rrm_dt,
    animal                = "moose",
    terrain_counts_tbl    = "POLY_TERRAIN_COUNTS",
    cell_rrm_tbl          = "VRIBEM_CELLS_RRM",
    aggregate_to_polygons = TRUE
  )

  # Verify cell-group ratings in Polygon 1 differ between Flat 0-1200 and Flat 1501+
  p1_cells <- DBI::dbGetQuery(
    conn,
    "SELECT terrain_bin, ELEV_BAND, SLOPE_CAT, ASPECT_CAT, MALAN_WFD_6C_SU_1, MALAN_WFD_RSI_SU_WA
     FROM VRIBEM_CELLS_RRM
     WHERE poly_id = 1 AND SLOPE_CAT = 'Flat' AND ELEV_BAND IN ('0-1200', '1501+')
     ORDER BY ELEV_BAND"
  )
  expect_equal(p1_cells$ELEV_BAND, c("0-1200", "1501+"))
  expect_equal(p1_cells$SLOPE_CAT, c("Flat", "Flat"))
  expect_equal(p1_cells$ASPECT_CAT, c("Flat", "Flat"))
  expect_equal(p1_cells$MALAN_WFD_6C_SU_1, c(1L, 5L))
  expect_equal(p1_cells$MALAN_WFD_RSI_SU_WA, c(1.0, 0.05), tolerance = 1e-6)

  # Verify polygon-level aggregation on VRIBEM_ELEV:
  # Polygon 1 has both RSI=1.0 pixels and RSI=0.05 pixels, so pixel-weighted mean RSI is strictly between 0.05 and 1.0,
  # while HV (best cell) is 1L!
  p1_poly <- DBI::dbGetQuery(
    conn,
    "SELECT MALAN_WFD_RSI_SU_WA, MALAN_WFD_6C_SU_HV, MALAN_WFD_6C_SU_WA FROM VRIBEM_ELEV WHERE poly_id = 1"
  )
  expect_gt(p1_poly$MALAN_WFD_RSI_SU_WA, 0.20)
  expect_lt(p1_poly$MALAN_WFD_RSI_SU_WA, 0.80)
  expect_equal(p1_poly$MALAN_WFD_6C_SU_HV, 1L)

  # Export 25m rasters via write_rrm_rasters
  written <- write_rrm_rasters(
    conn         = conn,
    cell_rrm_tbl = "VRIBEM_CELLS_RRM",
    index_raster = idx_tif,
    output_dir   = out_dir
  )

  expect_true(all(file.exists(unlist(written))))

  # Inspect exported 25m MALAN_WFD_6C_SU_WA raster: Polygon 1 must contain BOTH class 1 (low) and class 5 (high) pixels,
  # and Polygon 2 must contain class 2 (SLOPE_CAT = 'L', ASPECT_CAT = 'South')!
  r_wfd_6c <- terra::rast(written[["MALAN_WFD_6C_SU_WA"]])
  v_wfd_6c <- terra::values(r_wfd_6c, mat = FALSE)
  expect_true(1 %in% v_wfd_6c)
  expect_true(5 %in% v_wfd_6c)
  expect_true(2 %in% v_wfd_6c)

  # Inspect exported 25m MALAN_WFD_RSI_SU_WA raster:
  r_wfd_rsi <- terra::rast(written[["MALAN_WFD_RSI_SU_WA"]])
  v_wfd_rsi <- terra::values(r_wfd_rsi, mat = FALSE)
  expect_true(any(abs(v_wfd_rsi - 1.0) < 1e-5, na.rm = TRUE))
  expect_true(any(abs(v_wfd_rsi - 0.05) < 1e-5, na.rm = TRUE))
})

# ---------------------------------------------------------------------------
# 3. Option B: Expand to terrain cell-groups BEFORE rules + PEM 1-decile
# ---------------------------------------------------------------------------

test_that("Option B: expand_vribem_to_terrain_cells_duckdb + apply_pem_beu_duckdb works end-to-end", {
  conn <- make_test_conn()
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  env <- make_two_poly_dem_and_tbl(conn, tbl_name = "VRI_PEM_TEST")
  idx_tif <- tempfile(fileext = ".tif")
  on.exit(unlink(idx_tif), add = TRUE)

  # Add PEM_PRED_CLASS to simulate merge_vri_pem_duckdb output
  DBI::dbExecute(conn, "ALTER TABLE VRI_PEM_TEST ADD COLUMN PEM_PRED_CLASS VARCHAR")
  DBI::dbExecute(conn, "UPDATE VRI_PEM_TEST SET PEM_PRED_CLASS = 'SB' WHERE TEIS_ID = 101")
  DBI::dbExecute(conn, "UPDATE VRI_PEM_TEST SET PEM_PRED_CLASS = 'non-forested' WHERE TEIS_ID = 102")

  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = env$dem,
    vri_bem_tbl         = "VRI_PEM_TEST",
    elevation_threshold = 1500,
    result_tbl          = "VRI_PEM_ELEV",
    terrain_counts_tbl  = "POLY_TERRAIN_COUNTS",
    index_raster_path   = idx_tif
  )

  # Apply PEM BEU assignment (forested PEM overrides BEUMC_S1; 'non-forested' keeps BEM deciles)
  apply_pem_beu_duckdb(
    conn        = conn,
    vri_bem_tbl = "VRI_PEM_ELEV"
  )

  # Check 1-decile PEM columns populated for poly 1, while poly 2 ('non-forested') keeps BEM deciles (EF / AV)
  pem_check <- DBI::dbGetQuery(conn, "SELECT poly_id, SDEC_1, BEUMC_S1, SDEC_2, BEUMC_S2 FROM VRI_PEM_ELEV ORDER BY poly_id")
  expect_equal(pem_check$SDEC_1, c(10L, 7L))
  expect_equal(pem_check$BEUMC_S1, c("SB", "EF"))
  expect_equal(pem_check$SDEC_2, c(0L, 3L))

  # Expand to terrain cell-groups (Option B)
  expand_vribem_to_terrain_cells_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRI_PEM_ELEV",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
    result_tbl         = "VRIBEM_CELLS"
  )

  cells_df <- DBI::dbGetQuery(conn, "SELECT poly_id, terrain_bin, n_pixels, ABOVE_ELEV_THOLD, SLOPE_MOD, SHAPE_Area FROM VRIBEM_CELLS ORDER BY poly_id, terrain_bin")
  expect_true(nrow(cells_df) >= 3L)
  expect_equal(sum(cells_df$n_pixels), 200)
  expect_equal(sum(cells_df$SHAPE_Area), 125000)

  # Test create_RRM_ecosystem_moose_duckdb with terrain_counts_tbl
  calc_forest_age_class_duckdb(conn, "VRI_PEM_ELEV", most_recent_harvest_year = 2024L)
  unique_eco_dt <- create_unique_ecosystem_dt(conn = conn, vri_bem = "VRI_PEM_ELEV")
  unique_eco_dt[, `:=`(
    `Forested (Y/N)` = "Y",
    Strct_Climax     = "7",
    Stand_Climax     = "C",
    Snow_Code        = "M"
  )]
  merge_unique_ecosystem_fields_duckdb(conn, "VRI_PEM_ELEV", unique_eco_dt)

  eco_moose <- create_RRM_ecosystem_moose_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRI_PEM_ELEV",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS"
  )
  expect_s3_class(eco_moose, "data.frame")
  expect_gt(nrow(eco_moose), 0L)
  expect_true("Hectares" %in% names(eco_moose))
  expect_equal(sum(eco_moose$Hectares), 12.5, tolerance = 0.05)
})

# ---------------------------------------------------------------------------
# 4. sync_terrain_counts_duckdb when polygons split after DEM pass
# ---------------------------------------------------------------------------

test_that("sync_terrain_counts_duckdb reconciles split polygons proportionally", {
  conn <- make_test_conn()
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  env <- make_two_poly_dem_and_tbl(conn)
  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = env$dem,
    vri_bem_tbl         = env$tbl,
    elevation_threshold = 1500,
    result_tbl          = "VRIBEM_ELEV",
    terrain_counts_tbl  = "POLY_TERRAIN_COUNTS"
  )

  # Simulate a CCB split of polygon 1 into two halves (both inheriting poly_id = 1)
  DBI::dbExecute(conn, "
    CREATE OR REPLACE TABLE VRIBEM_SPLIT AS
    SELECT * EXCLUDE (Shape, SHAPE_Area),
           31250.0 AS SHAPE_Area,
           ST_GeomFromText('POLYGON ((500000 600000, 500125 600000, 500125 600250, 500000 600250, 500000 600000))') AS Shape
    FROM VRIBEM_ELEV WHERE poly_id = 1
    UNION ALL
    SELECT * EXCLUDE (Shape, SHAPE_Area),
           31250.0 AS SHAPE_Area,
           ST_GeomFromText('POLYGON ((500125 600000, 500250 600000, 500250 600250, 500125 600250, 500125 600000))') AS Shape
    FROM VRIBEM_ELEV WHERE poly_id = 1
    UNION ALL
    SELECT * EXCLUDE (Shape, SHAPE_Area),
           SHAPE_Area,
           Shape
    FROM VRIBEM_ELEV WHERE poly_id = 2
  ")

  sync_terrain_counts_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRIBEM_SPLIT",
    terrain_counts_tbl = "POLY_TERRAIN_COUNTS"
  )

  # Unsplit polygon 2 keeps poly_id = 2; the two split halves of polygon 1 get new poly_ids 3 and 4
  split_polys <- DBI::dbGetQuery(conn, "SELECT poly_id FROM VRIBEM_SPLIT ORDER BY poly_id")
  expect_equal(split_polys$poly_id, c(2L, 3L, 4L))

  tc_after <- DBI::dbGetQuery(
    conn,
    "SELECT poly_id, SUM(n_pixels) AS px, SUM(n_pixels * cell_area_m2) AS area
     FROM POLY_TERRAIN_COUNTS GROUP BY poly_id ORDER BY poly_id"
  )
  expect_equal(tc_after$poly_id, c(2L, 3L, 4L))
  expect_equal(tc_after$px, c(100, 50, 50), tolerance = 1e-6)
  expect_equal(tc_after$area, c(62500, 31250, 31250), tolerance = 1e-3)
})

# ---------------------------------------------------------------------------
# 5. Configurable river buffer (river_buffer_m) & per-pixel flat riparian rule
# ---------------------------------------------------------------------------

test_that("river_buffer_m restricts SITE_M3A='a' and flat floodplain updates to buffered pixels", {
  conn <- make_test_conn()
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  bc_crs <- "EPSG:3005"
  # 500m x 250m flat DEM (20 x 10 interior cells at 25m) + 1-cell border
  r <- terra::rast(
    xmin = 499975, xmax = 500525,
    ymin = 599975, ymax = 600275,
    resolution = 25,
    crs = bc_crs
  )
  terra::values(r) <- 800

  # Single large 500m x 250m flat SBS polygon touching a river on its western edge (x = 500000)
  DBI::dbExecute(conn, "
    CREATE OR REPLACE TABLE VRI_RIV_TEST AS
    SELECT
      201 AS TEIS_ID, 'NRA' AS ECO_SEC,
      'SBS' AS BGC_ZONE, 'mc' AS BGC_SUBZON, '2' AS BGC_VRT, NULL::VARCHAR AS BGC_PHASE,
      10 AS SDEC_1, 'SB' AS BEUMC_S1, 'Y' AS FORESTED_1, '7' AS STRCT_S1, 'C' AS STAND_A1,
      0 AS SDEC_2, NULL::VARCHAR AS BEUMC_S2, NULL::VARCHAR AS FORESTED_2, NULL::VARCHAR AS STRCT_S2, NULL::VARCHAR AS STAND_A2,
      0 AS SDEC_3, NULL::VARCHAR AS BEUMC_S3, NULL::VARCHAR AS FORESTED_3, NULL::VARCHAR AS STRCT_S3, NULL::VARCHAR AS STAND_A3,
      NULL::VARCHAR AS SITE_M3A, NULL::VARCHAR AS SMPL_TYPE,
      'VH' AS CROWN_ALL, 'M' AS SNOW_CODE,
      ST_GeomFromText('POLYGON ((500000 600000, 500500 600000, 500500 600250, 500000 600250, 500000 600000))') AS Shape;
  ")

  # River polygon immediately west of x = 500000 (x in [499950, 500000])
  DBI::dbExecute(conn, "
    CREATE OR REPLACE TABLE V_RIVERS AS
    SELECT
      1 AS RIVER_ID,
      ST_GeomFromText('POLYGON ((499950 600000, 500000 600000, 500000 600250, 499950 600250, 499950 600000))') AS Shape;
  ")

  # Default 100m buffer (4 columns x 10 rows = 40 pixels inside buffer; 160 pixels outside)
  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = r,
    vri_bem_tbl         = "VRI_RIV_TEST",
    elevation_threshold = 1500,
    result_tbl          = "VRI_RIV_100",
    terrain_counts_tbl  = "TC_RIV_100",
    rivers_tbl          = "V_RIVERS",
    river_buffer_m      = 100
  )

  expand_vribem_to_terrain_cells_duckdb(
    conn               = conn,
    vri_bem_tbl        = "VRI_RIV_100",
    terrain_counts_tbl = "TC_RIV_100",
    result_tbl         = "CELLS_RIV_100"
  )

  apply_cell_group_terrain_rules_duckdb(
    conn            = conn,
    cell_groups_tbl = "CELLS_RIV_100",
    apply_cliff     = TRUE,
    apply_riparian  = TRUE
  )

  c100 <- DBI::dbGetQuery(
    conn,
    "SELECT SITE_M3A, BEUMC_S1, SLOPE_CAT, n_pixels FROM CELLS_RIV_100 ORDER BY SITE_M3A NULLS FIRST"
  )
  expect_equal(nrow(c100), 2L)
  # Outside 100m buffer: SITE_M3A is NA, BEUMC_S1 remains 'SB', 160 pixels
  expect_true(is.na(c100$SITE_M3A[1]))
  expect_equal(c100$BEUMC_S1[1], "SB")
  expect_equal(c100$n_pixels[1], 160)
  # Inside 100m buffer & Flat in SBS: SITE_M3A = 'a', BEUMC_S1 updated to 'WR', 40 pixels
  expect_equal(c100$SITE_M3A[2], "a")
  expect_equal(c100$BEUMC_S1[2], "WR")
  expect_equal(c100$n_pixels[2], 40)

  # Configurable 200m buffer doubles the buffered floodplain area (80 pixels vs 120 pixels)
  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = r,
    vri_bem_tbl         = "VRI_RIV_TEST",
    elevation_threshold = 1500,
    result_tbl          = "VRI_RIV_200",
    terrain_counts_tbl  = "TC_RIV_200",
    rivers_tbl          = "V_RIVERS",
    river_buffer_m      = 200
  )
  expand_vribem_to_terrain_cells_duckdb(conn, "VRI_RIV_200", "TC_RIV_200", "CELLS_RIV_200")
  c200 <- DBI::dbGetQuery(conn, "SELECT SITE_M3A, n_pixels FROM CELLS_RIV_200 ORDER BY SITE_M3A NULLS FIRST")
  expect_equal(c200$n_pixels, c(120, 80))

  # Disabled buffer (river_buffer_m = NULL) keeps legacy whole-polygon SITE_M3A untouched
  DBI::dbExecute(conn, "UPDATE VRI_RIV_TEST SET SITE_M3A = 'a';")
  merge_elevation_duckdb(
    conn                = conn,
    elev_raster         = r,
    vri_bem_tbl         = "VRI_RIV_TEST",
    elevation_threshold = 1500,
    result_tbl          = "VRI_RIV_NULL",
    terrain_counts_tbl  = "TC_RIV_NULL",
    rivers_tbl          = "V_RIVERS",
    river_buffer_m      = NULL
  )
  expand_vribem_to_terrain_cells_duckdb(conn, "VRI_RIV_NULL", "TC_RIV_NULL", "CELLS_RIV_NULL")
  cnull <- DBI::dbGetQuery(conn, "SELECT SITE_M3A, n_pixels FROM CELLS_RIV_NULL")
  expect_equal(nrow(cnull), 1L)
  expect_equal(cnull$SITE_M3A, "a")
  expect_equal(cnull$n_pixels, 200)
})
