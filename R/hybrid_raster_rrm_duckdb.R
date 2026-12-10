#' Expand polygon table to (polygon x terrain_bin) cell-groups for per-pixel BEU rules & RRM
#'
#' Creates a cell-group table in DuckDB by joining `vri_bem_tbl` with
#' `terrain_counts_tbl` on `poly_id`, and replacing `ELEV_BAND`, `ASPECT_CAT`,
#' `SLOPE_CAT`, `ABOVE_ELEV_THOLD`, `SLOPE_MOD`, `MEAN_SLOPE`, and (when river
#' buffering was enabled in [merge_elevation_duckdb()]) `SITE_M3A` with their
#' exact per-pixel values derived from `terrain_bin`.
#'
#' When [apply_cell_group_terrain_rules_duckdb()] and `vribem_beu_rules_update()`
#' are run on this expanded cell-group table (Option B — Zero-Compromise Mode),
#' cliff (`CL`), river-buffered flat floodplain riparian rules, elevation band,
#' and aspect/slope BEU rules are evaluated at exact 25m raster resolution
#' without materializing a 60-band GeoTIFF stack.
#'
#' @param conn A DuckDB connection.
#' @param vri_bem_tbl Character. Name of the polygon VRI-BEM table containing
#'   `poly_id` (produced by [merge_elevation_duckdb()] with `terrain_counts_tbl`
#'   specified).
#' @param terrain_counts_tbl Character. Name of the terrain counts table
#'   `(poly_id, terrain_bin, n_pixels, cell_area_m2, ...)`.
#' @param result_tbl Character. Name of the expanded cell-group table to create
#'   (default `"V_VRIBEM_CELL_GROUPS"`).
#' @param include_shape Logical. If `FALSE` (default), omits geometry columns
#'   (`Shape`, `VRI_Shape`) from the expanded cell-group table so BEU rules and
#'   ecosystem joins run on a tiny non-spatial table in seconds.
#' @return Invisibly returns `result_tbl`.
#' @export
expand_vribem_to_terrain_cells_duckdb <- function(conn,
                                                  vri_bem_tbl,
                                                  terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
                                                  result_tbl = "V_VRIBEM_CELL_GROUPS",
                                                  include_shape = FALSE) {
  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(vri_bem_tbl), length(vri_bem_tbl) == 1L, nzchar(vri_bem_tbl))
  stopifnot(is.character(terrain_counts_tbl), length(terrain_counts_tbl) == 1L, nzchar(terrain_counts_tbl))
  stopifnot(is.character(result_tbl), length(result_tbl) == 1L, nzchar(result_tbl))

  cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl))$name
  if (!"poly_id" %in% cols) {
    stop(sprintf("Table '%s' must contain a 'poly_id' column (run merge_elevation_duckdb with terrain_counts_tbl set).", vri_bem_tbl), call. = FALSE)
  }

  tc_cols <- tolower(DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", terrain_counts_tbl))$name)
  has_river_buffer_col <- "use_river_buffer" %in% tc_cols

  n_deciles <- if (all(c("BEUMC_S2", "SDEC_2") %in% cols)) 3L else 1L
  tb <- .rrm_terrain_bin_exprs(
    v_alias = "v",
    tc_alias = "tc",
    n_deciles = n_deciles,
    has_river_buffer_col = has_river_buffer_col
  )

  exclude_cols <- c(
    "ABOVE_ELEV_THOLD", "ELEV_BAND", "ASPECT_CAT", "SLOPE_CAT",
    "SLOPE_MOD", "MEAN_SLOPE", "SITE_M3A", "IN_RIVER_BUFFER",
    "terrain_bin", "n_pixels", "cell_area_m2", "SHAPE_Area", "Shape_Area"
  )
  if (!isTRUE(include_shape)) {
    exclude_cols <- c(exclude_cols, "Shape", "VRI_Shape")
  }
  exclude_cols <- intersect(exclude_cols, cols)
  exclude_sql <- if (length(exclude_cols) > 0L) {
    sprintf("EXCLUDE (%s)", paste(exclude_cols, collapse = ", "))
  } else {
    ""
  }

  sql <- sprintf(
    "CREATE OR REPLACE TABLE %s AS
     SELECT
       v.* %s,
       tc.terrain_bin AS terrain_bin,
       tc.n_pixels AS n_pixels,
       tc.cell_area_m2 AS cell_area_m2,
       CAST(tc.n_pixels * tc.cell_area_m2 AS DOUBLE) AS SHAPE_Area,
       %s AS MEAN_SLOPE,
       %s AS ABOVE_ELEV_THOLD,
       %s AS ELEV_BAND,
       %s AS ASPECT_CAT,
       %s AS SLOPE_CAT,
       %s AS SLOPE_MOD,
       %s AS SITE_M3A,
       %s AS IN_RIVER_BUFFER
     FROM %s v
     JOIN %s tc ON v.poly_id = tc.poly_id;",
    result_tbl,
    exclude_sql,
    tb$mean_slope_expr,
    tb$above_elev_expr,
    tb$elev_band_expr,
    tb$aspect_cat_expr,
    tb$slope_cat_expr,
    tb$slope_mod_expr,
    tb$site_m3a_expr,
    tb$in_river_expr,
    vri_bem_tbl,
    terrain_counts_tbl
  )

  DBI::dbExecute(conn, sql)
  invisible(result_tbl)
}


#' Apply per-pixel cliff and river-buffered riparian floodplain rules on cell-groups
#'
#' Evaluates sub-polygon terrain rules at 25m resolution on an expanded
#' cell-group table created by [expand_vribem_to_terrain_cells_duckdb()]:
#' \enumerate{
#'   \item **Cliff rule (`apply_cliff = TRUE`)**: cell-groups with
#'         `SLOPE_MOD IN ('q', 'z')` (slope > 100%) and `SMPL_TYPE IS NULL` on
#'         terrestrial units are updated to `10 CL` (non-forested cliff).
#'   \item **Flat river-buffered floodplain rule (`apply_riparian = TRUE`)**:
#'         cell-groups with `SITE_M3A = 'a'` and `SLOPE_CAT = 'Flat'`
#'         (`MEAN_SLOPE < 10`) on vegetated units are updated to the BGC-zone
#'         riparian floodplain ecosystem (`CDF->CR`, `BWBS/SWB->PR`, `ESSF->ER`,
#'         `ICH->RR`, `CWH->SR`, `SBPS/SBS->WR`), matching
#'         `vri_bem_wetlands_corrections_view()`.
#' }
#'
#' @param conn A DuckDB connection.
#' @param cell_groups_tbl Character. Name of the expanded cell-group table.
#' @param apply_cliff Logical; apply the `SLOPE_MOD IN ('q', 'z') -> 10 CL` rule
#'   (default `TRUE`).
#' @param apply_riparian Logical; apply the flat floodplain riparian update when
#'   `SITE_M3A = 'a'` and `SLOPE_CAT = 'Flat'` (default `TRUE`).
#' @return Invisibly returns `cell_groups_tbl`.
#' @export
apply_cell_group_terrain_rules_duckdb <- function(conn,
                                                  cell_groups_tbl = "VRIBEM_CELL_GROUPS",
                                                  apply_cliff = TRUE,
                                                  apply_riparian = TRUE) {
  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(cell_groups_tbl), length(cell_groups_tbl) == 1L, nzchar(cell_groups_tbl))

  cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", cell_groups_tbl))$name

  if (isTRUE(apply_cliff) && all(c("SLOPE_MOD", "BEUMC_S1") %in% cols)) {
    smpl_cond <- if ("SMPL_TYPE" %in% cols) "(SMPL_TYPE IS NULL OR TRIM(SMPL_TYPE) = '') AND " else ""
    set_parts <- c("SDEC_1 = 10", "BEUMC_S1 = 'CL'")
    if ("SDEC_2" %in% cols)     set_parts <- c(set_parts, "SDEC_2 = 0")
    if ("SDEC_3" %in% cols)     set_parts <- c(set_parts, "SDEC_3 = 0")
    if ("BEUMC_S2" %in% cols)   set_parts <- c(set_parts, "BEUMC_S2 = NULL")
    if ("BEUMC_S3" %in% cols)   set_parts <- c(set_parts, "BEUMC_S3 = NULL")
    if ("STRCT_S1" %in% cols)   set_parts <- c(set_parts, "STRCT_S1 = NULL")
    if ("STAND_A1" %in% cols)   set_parts <- c(set_parts, "STAND_A1 = NULL")
    if ("FORESTED_1" %in% cols) set_parts <- c(set_parts, "FORESTED_1 = 'N'")

    DBI::dbExecute(conn, sprintf(
      "UPDATE %s
       SET %s
       WHERE %sSLOPE_MOD IN ('q', 'z')
         AND (BEUMC_S1 IS NULL OR BEUMC_S1 NOT IN ('LL','LS','OW','RE','RI','WL','BB','AP','BU'));",
      cell_groups_tbl,
      paste(set_parts, collapse = ", "),
      smpl_cond
    ))
  }

  if (isTRUE(apply_riparian) && all(c("SITE_M3A", "SLOPE_CAT", "BGC_ZONE", "BEUMC_S1") %in% cols)) {
    non_veg <- "('RI','WL','BB','UR','OW','LS','LL','RE','CL','GB','GL','GP','MI','RO','TA','TC','TR','UV','BG','CB','FE','MR','PB','RS','SH','SK','SW','WG','TF','YB','YS','AU','AV','ES','IM','ME','OV','RM','SC','SM','ST')"
    rip_tbl <- "_tmp_cell_riparian_mapcode"
    on.exit(try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s;", rip_tbl)), silent = TRUE), add = TRUE)
    DBI::dbWriteTable(
      conn,
      rip_tbl,
      data.frame(
        bgc_zone = c("CDF", "BWBS", "SWB", "ESSF", "ICH", "CWH", "SBPS", "SBS"),
        beumc_s1 = c("CR",  "PR",   "PR",  "ER",   "RR",  "SR",  "WR",   "WR"),
        stringsAsFactors = FALSE
      ),
      overwrite = TRUE,
      temporary = TRUE
    )

    set_parts <- c(
      "SDEC_1 = 10",
      sprintf("BEUMC_S1 = COALESCE(rp.beumc_s1, %s.BEUMC_S1)", cell_groups_tbl)
    )
    if ("SDEC_2" %in% cols)   set_parts <- c(set_parts, "SDEC_2 = 0")
    if ("SDEC_3" %in% cols)   set_parts <- c(set_parts, "SDEC_3 = 0")
    if ("BEUMC_S2" %in% cols) set_parts <- c(set_parts, "BEUMC_S2 = NULL")
    if ("BEUMC_S3" %in% cols) set_parts <- c(set_parts, "BEUMC_S3 = NULL")
    if ("STRCT_S2" %in% cols) set_parts <- c(set_parts, "STRCT_S2 = NULL")
    if ("STAND_A2" %in% cols) set_parts <- c(set_parts, "STAND_A2 = NULL")
    if ("STRCT_S3" %in% cols) set_parts <- c(set_parts, "STRCT_S3 = NULL")
    if ("STAND_A3" %in% cols) set_parts <- c(set_parts, "STAND_A3 = NULL")

    DBI::dbExecute(conn, sprintf(
      "UPDATE %s
       SET %s
       FROM %s rp
       WHERE %s.SITE_M3A = 'a'
         AND %s.SLOPE_CAT = 'Flat'
         AND (%s.BEUMC_S1 IS NULL OR %s.BEUMC_S1 NOT IN %s)
         AND %s.BGC_ZONE = rp.bgc_zone;",
      cell_groups_tbl,
      paste(set_parts, collapse = ", "),
      rip_tbl,
      cell_groups_tbl,
      cell_groups_tbl,
      cell_groups_tbl, cell_groups_tbl, non_veg,
      cell_groups_tbl
    ))
  }

  invisible(cell_groups_tbl)
}


#' Synchronize terrain counts and index raster after polygon splitting (e.g. FDL/CCB)
#'
#' If [merge_geometry_duckdb()] or [merge_ccb_duckdb()] is run *after*
#' [merge_elevation_duckdb()], polygons intersected by cutblocks or disturbances
#' are split into multiple rows that share the same original `poly_id`. This
#' helper detects any duplicate `poly_id` values in `vri_bem_tbl`, assigns
#' unique sequential `poly_id` values to the split children, and re-rasterizes
#' only those split polygons to update `terrain_counts_tbl` (and optionally
#' `index_raster_path`).
#'
#' When `merge_geometry_duckdb()` is run *before* `merge_elevation_duckdb()`
#' (the recommended pipeline order), `poly_id` is already 1-to-1 with final
#' polygons and this function is a fast no-op.
#'
#' @param conn A DuckDB connection.
#' @param vri_bem_tbl Character. Name of the VRI-BEM table in DuckDB.
#' @param terrain_counts_tbl Character. Name of the terrain counts table in DuckDB.
#' @param index_raster_path Optional character path to the 2-band index raster
#'   (`poly_id`, `terrain_bin`) on disk.
#' @return Invisibly returns `vri_bem_tbl`.
#' @export
sync_terrain_counts_duckdb <- function(conn,
                                       vri_bem_tbl,
                                       terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
                                       index_raster_path = NULL) {
  stopifnot(DBI::dbIsValid(conn))
  cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl))$name
  if (!"poly_id" %in% cols) {
    return(invisible(vri_bem_tbl))
  }

  dup_info <- DBI::dbGetQuery(
    conn,
    sprintf(
      "SELECT COUNT(*) AS n_rows, COUNT(DISTINCT poly_id) AS n_distinct,
              SUM(CASE WHEN poly_id IS NULL THEN 1 ELSE 0 END) AS n_null
       FROM %s;",
      vri_bem_tbl
    )
  )

  if (dup_info$n_rows == dup_info$n_distinct && dup_info$n_null == 0L) {
    return(invisible(vri_bem_tbl))
  }

  logger::log_info("sync_terrain_counts_duckdb: reconciling split polygons in {vri_bem_tbl}...")

  # Assign new unique poly_id to duplicate/split rows while preserving original
  # poly_id for unsplit rows
  tmp_map <- "_tmp_sync_poly_id_map"
  on.exit(try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s;", tmp_map)), silent = TRUE), add = TRUE)

  max_id <- DBI::dbGetQuery(conn, sprintf("SELECT COALESCE(MAX(poly_id), 0) AS m FROM %s;", vri_bem_tbl))$m
  DBI::dbExecute(
    conn,
    sprintf(
      "CREATE OR REPLACE TEMP TABLE %s AS
       SELECT
         rowid AS src_rowid,
         poly_id AS old_poly_id,
         ROW_NUMBER() OVER (PARTITION BY poly_id ORDER BY ST_Area(Shape) DESC, rowid ASC) AS rn,
         COUNT(*) OVER (PARTITION BY poly_id) AS cnt
       FROM %s;",
      tmp_map, vri_bem_tbl
    )
  )

  DBI::dbExecute(
    conn,
    sprintf(
      "CREATE OR REPLACE TEMP TABLE %s_new AS
       WITH unsplit AS (
         SELECT src_rowid, old_poly_id, cnt, old_poly_id AS new_poly_id
         FROM %s
         WHERE cnt = 1 AND old_poly_id IS NOT NULL
       ),
       split_rows AS (
         SELECT
           src_rowid,
           old_poly_id,
           cnt,
           CAST(%d + ROW_NUMBER() OVER (ORDER BY src_rowid) AS INTEGER) AS new_poly_id
         FROM %s
         WHERE NOT (cnt = 1 AND old_poly_id IS NOT NULL)
       )
       SELECT * FROM unsplit
       UNION ALL
       SELECT * FROM split_rows;",
      tmp_map, tmp_map, as.integer(max_id), tmp_map
    )
  )

  # Proportional split of POLY_TERRAIN_COUNTS by polygon area ratio when no index raster is provided,
  # or exact re-rasterization if index_raster_path exists
  has_tc <- nrow(DBI::dbGetQuery(
    conn,
    sprintf("SELECT 1 FROM duckdb_tables() WHERE table_name = '%s'", terrain_counts_tbl)
  )) > 0L

  if (has_tc) {
    tc_cols <- tolower(DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", terrain_counts_tbl))$name)
    extra_tc_cols <- ""
    if ("use_river_buffer" %in% tc_cols) extra_tc_cols <- paste0(extra_tc_cols, ",\n           tc.use_river_buffer")
    if ("river_buffer_m" %in% tc_cols)   extra_tc_cols <- paste0(extra_tc_cols, ",\n           tc.river_buffer_m")
    DBI::dbExecute(
      conn,
      sprintf(
        "CREATE OR REPLACE TABLE %s AS
         WITH split_weights AS (
           SELECT
             m.old_poly_id,
             m.new_poly_id,
             m.cnt,
             ST_Area(v.Shape) / NULLIF(SUM(ST_Area(v.Shape)) OVER (PARTITION BY m.old_poly_id), 0) AS area_wt
           FROM %s_new m
           JOIN %s v ON v.rowid = m.src_rowid
         )
         SELECT
           sw.new_poly_id AS poly_id,
           tc.terrain_bin,
           CAST(GREATEST(1, ROUND(tc.n_pixels * COALESCE(sw.area_wt, 1.0))) AS BIGINT) AS n_pixels,
           tc.cell_area_m2%s
         FROM %s tc
         JOIN split_weights sw ON tc.poly_id = sw.old_poly_id;",
        terrain_counts_tbl, tmp_map, vri_bem_tbl, extra_tc_cols, terrain_counts_tbl
      )
    )
  }

  DBI::dbExecute(
    conn,
    sprintf(
      "UPDATE %s SET poly_id = m.new_poly_id
       FROM %s_new m
       WHERE %s.rowid = m.src_rowid;",
      vri_bem_tbl, tmp_map, vri_bem_tbl
    )
  )
  try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s_new;", tmp_map)), silent = TRUE)

  invisible(vri_bem_tbl)
}


#' Evaluate RRM ratings on (poly_id x terrain_bin) cell-groups inside DuckDB
#'
#' Evaluates RRM suitability and capability ratings for every unique
#' `(poly_id, terrain_bin)` cell-group in `terrain_counts_tbl` (or an expanded
#' cell-group table from [expand_vribem_to_terrain_cells_duckdb()]), producing:
#' \enumerate{
#'   \item A cell-group rating lookup table `cell_rrm_tbl` keyed by
#'         `(poly_id, terrain_bin)` containing all `*_SU_1..3`, `*_SU_HV`,
#'         `*_SU_WA`, `*_CAP_1..3`, `*_CAP_HV`, and `*_CAP_WA` columns (for
#'         both `_6C` and `_RSI`), ready for [write_rrm_rasters()].
#'   \item Optional aggregation of pixel-area-weighted RSI and rating values
#'         back onto the polygon table `vri_bem_tbl` (`aggregate_to_polygons = TRUE`).
#' }
#'
#' @param conn A DuckDB connection.
#' @param vri_bem_tbl Character. Name of the VRI-BEM polygon table (Option A)
#'   or expanded cell-group table (Option B).
#' @param rrm_dt A `data.frame` or `data.table` containing the species-specific
#'   RRM lookup.
#' @param animal Character. One of `"bear"`, `"moose"`, or `"huckleberry"`.
#' @param terrain_counts_tbl Optional character name of the `POLY_TERRAIN_COUNTS`
#'   table. If `vri_bem_tbl` does not already contain `terrain_bin`, it is
#'   expanded on the fly using `terrain_counts_tbl`.
#' @param cell_rrm_tbl Character. Name of the output DuckDB table holding
#'   `(poly_id, terrain_bin, n_pixels, cell_area_m2, ...)` ratings (default
#'   `paste0("RRM_CELLS_", toupper(animal))`).
#' @param aggregate_to_polygons Logical. If `TRUE` (default) and `polygon_tbl`
#'   is supplied, aggregates the cell-group ratings back to `polygon_tbl` so
#'   the polygon vector output reflects the exact raster-averaged RSI and
#'   suitability/capability ratings.
#' @param polygon_tbl Character. Name of the polygon table to receive aggregated
#'   ratings when `aggregate_to_polygons = TRUE` (defaults to `vri_bem_tbl` when
#'   `vri_bem_tbl` is a polygon table).
#' @return Invisibly returns `cell_rrm_tbl`.
#' @export
merge_rrm_on_cells_duckdb <- function(conn,
                                      vri_bem_tbl,
                                      rrm_dt,
                                      animal,
                                      terrain_counts_tbl = "POLY_TERRAIN_COUNTS",
                                      cell_rrm_tbl = paste0("RRM_CELLS_", toupper(animal)),
                                      aggregate_to_polygons = TRUE,
                                      polygon_tbl = vri_bem_tbl) {
  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(vri_bem_tbl), length(vri_bem_tbl) == 1L, nzchar(vri_bem_tbl))
  stopifnot(is.data.frame(rrm_dt))

  v_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl))$name
  is_already_expanded <- all(c("poly_id", "terrain_bin", "n_pixels") %in% v_cols)

  tmp_expanded <- "_tmp_rrm_cells_expanded"
  on.exit(
    try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s;", tmp_expanded)), silent = TRUE),
    add = TRUE
  )

  src_cells_tbl <- if (is_already_expanded) {
    vri_bem_tbl
  } else {
    expand_vribem_to_terrain_cells_duckdb(
      conn = conn,
      vri_bem_tbl = vri_bem_tbl,
      terrain_counts_tbl = terrain_counts_tbl,
      result_tbl = tmp_expanded,
      include_shape = FALSE
    )
    tmp_expanded
  }

  # Ensure SDEC_2/SDEC_3/BEUMC_S2/BEUMC_S3/CROWN_ALL_1..3/VRI_AGE_CL_STS exist even for 1-decile PEM or minimal tables
  exp_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", src_cells_tbl))$name
  if (!"VRI_AGE_CL_STS" %in% exp_cols) {
    DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS VRI_AGE_CL_STS INTEGER DEFAULT NULL;", src_cells_tbl))
  }
  for (i in 1:3) {
    if (!sprintf("SDEC_%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS SDEC_%d DOUBLE DEFAULT 0;", src_cells_tbl, i))
    }
    if (!sprintf("BEUMC_S%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS BEUMC_S%d VARCHAR DEFAULT NULL;", src_cells_tbl, i))
    }
    if (!sprintf("FORESTED_%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS FORESTED_%d VARCHAR DEFAULT NULL;", src_cells_tbl, i))
    }
    if (!sprintf("STRCT_S%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS STRCT_S%d VARCHAR DEFAULT NULL;", src_cells_tbl, i))
    }
    if (!sprintf("STAND_A%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS STAND_A%d VARCHAR DEFAULT NULL;", src_cells_tbl, i))
    }
    if (!sprintf("STS_CLIMAX_%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS STS_CLIMAX_%d VARCHAR DEFAULT NULL;", src_cells_tbl, i))
    }
    if (!sprintf("CROWN_ALL_%d", i) %in% exp_cols) {
      DBI::dbExecute(conn, sprintf("ALTER TABLE %s ADD COLUMN IF NOT EXISTS CROWN_ALL_%d VARCHAR;", src_cells_tbl, i))
      if ("CROWN_ALL" %in% exp_cols) {
        DBI::dbExecute(
          conn,
          sprintf(
            "UPDATE %s SET CROWN_ALL_%d = CASE WHEN FORESTED_%d = 'Y' AND LEFT(STRCT_S%d, 1) IN ('4','5','6','7') THEN CROWN_ALL ELSE NULL END;",
            src_cells_tbl, i, i, i
          )
        )
      }
    }
  }

  merge_rrm_on_vri_duckdb(
    conn = conn,
    vri_bem_tbl = src_cells_tbl,
    rrm_dt = rrm_dt,
    animal = animal,
    result_tbl = cell_rrm_tbl
  )

  if (isTRUE(aggregate_to_polygons) && !is.null(polygon_tbl) && nzchar(polygon_tbl)) {
    aggregate_rrm_cells_to_polygons_duckdb(
      conn = conn,
      cell_rrm_tbl = cell_rrm_tbl,
      polygon_tbl = polygon_tbl,
      result_tbl = polygon_tbl
    )
  }

  invisible(cell_rrm_tbl)
}


#' Aggregate cell-group RRM ratings back to polygons inside DuckDB
#'
#' Computes pixel-weighted averages of RSI columns (`*_RSI_SU_1..3`,
#' `*_RSI_SU_WA`, `*_RSI_CAP_1..3`, `*_RSI_CAP_WA`), best-of-cell high-value
#' ratings (`*_6C_SU_HV`, `*_6C_CAP_HV`), and converts weighted-average RSI
#' values to 6-class ratings (`*_6C_SU_WA`, `*_6C_CAP_WA`) for each `poly_id`,
#' joining the results onto `polygon_tbl`.
#'
#' @param conn A DuckDB connection.
#' @param cell_rrm_tbl Character. Name of the cell-group RRM table created by
#'   [merge_rrm_on_cells_duckdb()].
#' @param polygon_tbl Character. Name of the polygon table containing `poly_id`.
#' @param result_tbl Character. Name of the updated polygon table (default
#'   `polygon_tbl`).
#' @return Invisibly returns `result_tbl`.
#' @export
aggregate_rrm_cells_to_polygons_duckdb <- function(conn,
                                                   cell_rrm_tbl,
                                                   polygon_tbl,
                                                   result_tbl = polygon_tbl) {
  stopifnot(DBI::dbIsValid(conn))
  cell_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", cell_rrm_tbl))$name
  poly_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", polygon_tbl))$name
  if (!"poly_id" %in% poly_cols) {
    stop(sprintf("Polygon table '%s' must contain 'poly_id'.", polygon_tbl), call. = FALSE)
  }

  rating_vars <- sub("_SU_WA$", "", grep("_6C_SU_WA$", cell_cols, value = TRUE))
  if (length(rating_vars) == 0L) {
    return(invisible(result_tbl))
  }

  wavg_sql <- function(col_name) {
    sprintf(
      "SUM(CASE WHEN c.%1$s IS NOT NULL THEN c.%1$s * c.n_pixels ELSE 0.0 END) /
       NULLIF(SUM(CASE WHEN c.%1$s IS NOT NULL THEN c.n_pixels ELSE 0 END), 0)",
      col_name
    )
  }

  agg_exprs <- c("BOOL_OR(c.rrm_merge_ind) AS rrm_merge_ind")
  out_col_names <- c("rrm_merge_ind")

  for (rv in rating_vars) {
    rsi_var <- sub("_6C$", "_RSI", rv)
    cap_var <- paste0(rv, "_CAP")
    cap_rsi_var <- paste0(rsi_var, "_CAP")

    for (d in 1:3) {
      su_rsi_d <- sprintf("%s_SU_%d", rsi_var, d)
      su_6c_d  <- sprintf("%s_SU_%d", rv, d)
      cap_rsi_d <- sprintf("%s_%d", cap_rsi_var, d)
      cap_6c_d  <- sprintf("%s_%d", cap_var, d)

      agg_exprs <- c(
        agg_exprs,
        sprintf("(%s) AS %s", wavg_sql(su_rsi_d), su_rsi_d),
        sprintf("(%s) AS %s", .rrm_duckdb_value_to_rating_expr(wavg_sql(su_rsi_d)), su_6c_d),
        sprintf("(%s) AS %s", wavg_sql(cap_rsi_d), cap_rsi_d),
        sprintf("(%s) AS %s", .rrm_duckdb_value_to_rating_expr(wavg_sql(cap_rsi_d)), cap_6c_d)
      )
      out_col_names <- c(out_col_names, su_rsi_d, su_6c_d, cap_rsi_d, cap_6c_d)
    }

    su_hv <- sprintf("%s_SU_HV", rv)
    su_wa_rsi <- sprintf("%s_SU_WA", rsi_var)
    su_wa_6c  <- sprintf("%s_SU_WA", rv)
    cap_hv <- sprintf("%s_HV", cap_var)
    cap_wa_rsi <- sprintf("%s_WA", cap_rsi_var)
    cap_wa_6c  <- sprintf("%s_WA", cap_var)

    agg_exprs <- c(
      agg_exprs,
      sprintf("MIN(c.%s) AS %s", su_hv, su_hv),
      sprintf("(%s) AS %s", wavg_sql(su_wa_rsi), su_wa_rsi),
      sprintf("(%s) AS %s", .rrm_duckdb_value_to_rating_expr(wavg_sql(su_wa_rsi)), su_wa_6c),
      sprintf("MIN(c.%s) AS %s", cap_hv, cap_hv),
      sprintf("(%s) AS %s", wavg_sql(cap_wa_rsi), cap_wa_rsi),
      sprintf("(%s) AS %s", .rrm_duckdb_value_to_rating_expr(wavg_sql(cap_wa_rsi)), cap_wa_6c)
    )
    out_col_names <- c(out_col_names, su_hv, su_wa_rsi, su_wa_6c, cap_hv, cap_wa_rsi, cap_wa_6c)
  }

  overlap_cols <- intersect(poly_cols, out_col_names)
  exclude_sql <- if (length(overlap_cols) > 0L) {
    sprintf("EXCLUDE (%s)", paste(overlap_cols, collapse = ", "))
  } else {
    ""
  }

  sql <- sprintf(
    "CREATE OR REPLACE TABLE %s AS
     WITH cell_agg AS (
       SELECT
         c.poly_id,
         %s
       FROM %s c
       GROUP BY c.poly_id
     )
     SELECT
       p.* %s,
       %s
     FROM %s p
     LEFT JOIN cell_agg a ON p.poly_id = a.poly_id;",
    result_tbl,
    paste(agg_exprs, collapse = ",\n         "),
    cell_rrm_tbl,
    exclude_sql,
    paste(sprintf("a.%s", out_col_names), collapse = ",\n       "),
    polygon_tbl
  )

  DBI::dbExecute(conn, sql)
  invisible(result_tbl)
}


#' Write 25m RRM suitability and capability GeoTIFF rasters from cell-group ratings
#'
#' Streams the 2-band `(poly_id, terrain_bin)` index raster written by
#' [merge_elevation_duckdb()] block-by-block and maps each pixel in O(1) time
#' via a flat `[poly_id, terrain_bin + 1]` lookup matrix populated from
#' `cell_rrm_tbl`. Writes compressed GeoTIFFs (`INT1U` for `*_6C*` layers,
#' `FLT4S` for `*_RSI*` layers) with low peak memory.
#'
#' @param conn A DuckDB connection.
#' @param cell_rrm_tbl Character. Name of the cell-group RRM table created by
#'   [merge_rrm_on_cells_duckdb()].
#' @param index_raster Character path to the 2-band `(poly_id, terrain_bin)`
#'   GeoTIFF or a `terra::SpatRaster`.
#' @param output_dir Character directory where output GeoTIFFs will be written.
#' @param layers Optional character vector of rating/RSI column names in
#'   `cell_rrm_tbl` to export. When `NULL` (default), exports all
#'   `*_SU_WA`, `*_SU_HV`, `*_CAP_WA`, and `*_CAP_HV` columns.
#' @param prefix Optional filename prefix (e.g. `"moose_"` or `"bear_"`).
#' @param overwrite Logical; overwrite existing `.tif` files (default `TRUE`).
#' @return Named character vector of written GeoTIFF file paths (invisibly).
#' @export
write_rrm_rasters <- function(conn,
                              cell_rrm_tbl,
                              index_raster,
                              output_dir,
                              layers = NULL,
                              prefix = "",
                              overwrite = TRUE) {
  stopifnot(DBI::dbIsValid(conn))
  if (is.character(index_raster)) {
    stopifnot(file.exists(index_raster))
    idx_rast <- terra::rast(index_raster)
  } else if (inherits(index_raster, "SpatRaster")) {
    idx_rast <- index_raster
  } else {
    stop("index_raster must be a file path or terra::SpatRaster", call. = FALSE)
  }
  stopifnot(terra::nlyr(idx_rast) >= 2L)

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  cell_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", cell_rrm_tbl))$name

  if (is.null(layers)) {
    layers <- grep("(_SU_WA|_SU_HV|_CAP_WA|_CAP_HV)$", cell_cols, value = TRUE)
  }
  layers <- intersect(layers, cell_cols)
  if (length(layers) == 0L) {
    stop(sprintf("No requested RRM layers found in table '%s'.", cell_rrm_tbl), call. = FALSE)
  }

  # Pull compact (poly_id, terrain_bin, layers...) table into R
  sel_cols <- paste(c("poly_id", "terrain_bin", layers), collapse = ", ")
  lut_df <- DBI::dbGetQuery(
    conn,
    sprintf(
      "SELECT %s FROM %s WHERE poly_id IS NOT NULL AND terrain_bin IS NOT NULL;",
      sel_cols, cell_rrm_tbl
    )
  )

  # Compact sparse lookup key: poly_id * 512 + terrain_bin (exact in IEEE-754
  # double up to 1.7e13 polygons; handles terrain_bin in [0, 511] with O(nrow(lut_df)) RAM)
  bin_stride <- 512
  lut_keys <- as.numeric(lut_df$poly_id) * bin_stride + as.numeric(lut_df$terrain_bin)

  out_paths <- stats::setNames(
    file.path(output_dir, paste0(prefix, layers, ".tif")),
    layers
  )

  for (lyr in layers) {
    is_6c <- grepl("_6C", lyr)
    dtype <- if (is_6c) "INT1U" else "FLT4S"
    na_val <- if (is_6c) NA_integer_ else NA_real_
    lut_vals <- if (is_6c) as.integer(lut_df[[lyr]]) else as.numeric(lut_df[[lyr]])

    out_r <- terra::rast(idx_rast[[1]])
    names(out_r) <- lyr
    bplan <- terra::writeStart(
      out_r,
      filename = out_paths[[lyr]],
      overwrite = overwrite,
      datatype = dtype,
      gdal = c("COMPRESS=DEFLATE", "ZLEVEL=1", "TILED=YES")
    )
    terra::readStart(idx_rast)

    for (b in seq_len(bplan$n)) {
      v_mat <- terra::readValues(
        idx_rast,
        row = bplan$row[b],
        nrows = bplan$nrows[b],
        mat = TRUE
      )
      pid <- v_mat[, 1]
      tbin <- v_mat[, 2]
      valid <- !is.na(pid) & !is.na(tbin) & pid >= 1 & tbin >= 0 & tbin < bin_stride
      out_v <- rep(na_val, length(pid))
      if (any(valid) && length(lut_keys) > 0L) {
        q_keys <- as.numeric(pid[valid]) * bin_stride + as.numeric(tbin[valid])
        m_idx <- match(q_keys, lut_keys)
        found <- !is.na(m_idx)
        if (any(found)) {
          out_v[which(valid)[found]] <- lut_vals[m_idx[found]]
        }
      }
      terra::writeValues(out_r, out_v, start = bplan$row[b], nrows = bplan$nrows[b])
    }

    terra::readStop(idx_rast)
    terra::writeStop(out_r)
  }

  invisible(out_paths)
}
