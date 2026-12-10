#' Compute slope, aspect, elevation, and terrain roughness inside DuckDB
#'
#' This is the DuckDB-optimised counterpart of [merge_elevation_raster_on_sf()].
#' Raster cells are exported to temporary **Parquet files on disk** via
#' [arrow::write_parquet()]. DuckDB then reads those files natively with
#' `read_parquet()` and performs the spatial join (`ST_Contains(polygon,
#' ST_Point(x, y))`), aggregation, and `SLOPE_MOD` / `ABOVE_ELEV_THOLD`
#' derivation entirely in SQL — R never holds the raster as an in-memory vector
#' object.
#'
#' @param conn A `duckdb_connection` object (as returned by [init_conn()]).
#' @param vri_bem_tbl Character. Name of the table / view in `conn` that holds
#'   the VRI-BEM polygons.  The table **must** contain a `Shape` geometry
#'   column and the fields `BEUMC_S1`, `BEUMC_S2`, `BEUMC_S3` and `BGC_ZONE`.
#' @param elev_raster `SpatRaster` representing the elevation model.
#' @param elevation_threshold Numeric. Elevation (m) above which
#'   `ABOVE_ELEV_THOLD` is set to `"Y"`. Default `1500`.
#' @param terrain_raster Optional `SpatRaster` with layers `slope` and
#'   `aspect` expressed in **radians**. If `TRI` is absent it is derived from
#'   `elev_raster` automatically. When `NULL` (default) the terrain raster is
#'   derived from `elev_raster` via [terra::terrain()].
#' @param result_tbl Character. Name given to the (temp) table written to
#'   `conn` that will hold the final result including the new columns.
#'   Defaults to `vri_bem_tbl`.
#' @param terrain_counts_tbl Optional character. When non-`NULL`, a DuckDB table
#'   with this name is created during the single DEM pass containing
#'   `(poly_id, terrain_bin, n_pixels, cell_area_m2)` for exact raster-resolution
#'   RRM and BEU rule evaluation without a 60-band raster stack. Also adds a
#'   persistent integer `poly_id` column (`1..N`) to `result_tbl`.
#' @param index_raster_path Optional character path to a `.tif` file. When
#'   non-`NULL`, a 2-band compressed GeoTIFF (`poly_id` as `INT4S`,
#'   `terrain_bin` as `INT4S`) is written block-by-block during the same DEM
#'   pass so that final 25m RRM rating/RSI rasters can be materialized in seconds.
#' @param rivers_tbl Optional character name of a DuckDB table or view holding
#'   river polygons (e.g. `"V_RIVERS"` with a `Shape` geometry column). When
#'   supplied together with a non-`NULL` `river_buffer_m`, pixels within
#'   `river_buffer_m` metres of a river polygon are flagged directly in
#'   `terrain_bin` (and summarized as `IN_RIVER_BUFFER` on `result_tbl`) so
#'   `SITE_M3A = 'a'` and riparian adjustments are restricted to the river buffer
#'   instead of the entire touching VRI polygon.
#' @param river_buffer_m Numeric buffer distance in metres around `rivers_tbl`
#'   polygons (default `100`). Set to `NULL` to disable per-pixel river buffering
#'   and retain legacy whole-polygon river adjacency (`INTERSECTS_RIVER`).
#' @return The name of the result table (`result_tbl`) invisibly.  The caller
#'   can query `conn` directly, e.g. `duckdb::dbReadTable(conn, result_tbl)`.
#' @details
#' **Memory model**: raster values are read block-by-block from terra and
#' written as Parquet parts on disk. DuckDB streams those files directly
#' from disk via `read_parquet()`, so peak R memory is bounded to one raster
#' block plus one polygon batch rather than the full cropped raster or three
#' full `SpatVector` polygon objects. Polygon-to-cell ID assignment is
#' rasterized in batches to avoid materializing all source polygons in memory
#' at once.
#'
#' **2026 categorical terrain variables** (computed at both polygon and 25m
#' `terrain_bin` resolution):
#'  * `ELEV_BAND` - `"0-1200"` (`<= 1200`), `"1201-1500"` (`<= 1500`), `"1501+"` (`> 1500`)
#'  * `ASPECT_CAT` - `"Flat"` (`slope < 10`), `"North"` (`> 315` or `< 45`),
#'    `"East"` (`< 135`), `"South"` (`< 225`), `"West"` (`<= 315`)
#'  * `SLOPE_CAT` - `"Flat"` (`< 10`), `"VL"` (`<= 40`), `"L"` (`<= 60`),
#'    `"M"` (`<= 100`), `"H-VH"` (`> 100`)
#'
#' **SLOPE_MOD** derivation rules (retained for upstream BEU/cliff rules,
#' identical to [merge_elevation_raster_on_sf()]):
#'  * `j` - gentle slope: 10-25 % (non CWH/MH) or 10-35 % (CWH/MH)
#'  * `k` - cool aspect (285-359 or 0-134 deg) AND moderate slope
#'  * `q` - very steep cool aspect (slope > 100 %)
#'  * `w` - warm aspect (135-284 deg) AND moderate slope
#'  * `z` - very steep warm aspect (slope > 100 %)
#'
#' Polygons whose `BEUMC_S1`, `BEUMC_S2`, or `BEUMC_S3` belongs to the
#' *no-slope-mod* list (water / non-terrestrial codes) receive `NULL`.
#'
#' @importFrom terra terrain `add<-`
#' @importFrom arrow write_parquet
#' @importFrom sf st_as_sfc st_crs<- st_sf
#' @import DBI
#' @import duckdb
#' @export
merge_elevation_duckdb <- function(conn,
                                   vri_bem_tbl,
                                   elev_raster,
                                   elevation_threshold = 1500,
                                   terrain_raster = NULL,
                                   result_tbl = vri_bem_tbl,
                                   terrain_counts_tbl = NULL,
                                   index_raster_path = NULL,
                                   rivers_tbl = NULL,
                                   river_buffer_m = 100) {

  stopifnot(inherits(conn, "duckdb_connection"))
  stopifnot(is.character(vri_bem_tbl), length(vri_bem_tbl) == 1L)
  if (!is.null(terrain_counts_tbl)) {
    stopifnot(is.character(terrain_counts_tbl), length(terrain_counts_tbl) == 1L, nzchar(terrain_counts_tbl))
  }
  if (!is.null(index_raster_path)) {
    stopifnot(is.character(index_raster_path), length(index_raster_path) == 1L, nzchar(index_raster_path))
  }
  use_river_buffer <- FALSE
  if (!is.null(rivers_tbl) && nzchar(rivers_tbl) && !is.null(river_buffer_m)) {
    stopifnot(is.character(rivers_tbl), length(rivers_tbl) == 1L)
    if (!is.numeric(river_buffer_m) || length(river_buffer_m) != 1L ||
        is.na(river_buffer_m) || !is.finite(river_buffer_m) || river_buffer_m < 0) {
      stop("river_buffer_m must be NULL or a single finite non-negative number (metres).", call. = FALSE)
    }
    has_rivers_rel <- nrow(DBI::dbGetQuery(
      conn,
      sprintf(
        "SELECT 1 FROM duckdb_tables() WHERE table_name = '%1$s'
         UNION ALL
         SELECT 1 FROM duckdb_views() WHERE view_name = '%1$s'",
        rivers_tbl
      )
    )) > 0L
    if (!has_rivers_rel) {
      stop(sprintf("rivers_tbl '%s' was not found in DuckDB connection.", rivers_tbl), call. = FALSE)
    }
    use_river_buffer <- TRUE
  }
  need_terrain_bin <- !is.null(terrain_counts_tbl) || !is.null(index_raster_path)

  t0_total <- proc.time()[["elapsed"]]
  logger::log_info(
    "merge_elevation_duckdb: starting (vri_bem_tbl={vri_bem_tbl}, threshold={elevation_threshold}m, river_buffer={if (use_river_buffer) paste0(river_buffer_m, 'm') else 'disabled'})"
  )

  on.exit({
    # Clean up temp parquet file and temp table even on error
    if (exists("terrain_dataset_dir", inherits = FALSE)) {
      try(unlink(terrain_dataset_dir, recursive = TRUE, force = TRUE), silent = TRUE)
    }
    try(DBI::dbExecute(conn, "DROP TABLE IF EXISTS _elev_vri_tmp;"), silent = TRUE)
  }, add = TRUE)

  # ------------------------------------------------------------------
  # 1. Build terrain raster (slope + aspect in radians, plus TRI) -----
  # ------------------------------------------------------------------
  t0 <- proc.time()[["elapsed"]]
  terrain_raster <- prepare_terrain_raster(elev_raster = elev_raster, terrain_raster = terrain_raster)
  terrain_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf("merge_elevation_duckdb: terrain computed (%.1fs)", terrain_secs))

  # ------------------------------------------------------------------
  # 2. Crop rasters to the VRI-BEM bounding box + 1-cell buffer ------
  #
  # For large AOIs the full raster can be enormous.  Cropping before
  # converting to Parquet means only the cells that can possibly fall
  # inside a VRI-BEM polygon are materialised on disk, dramatically
  # reducing both Parquet file size and the number of rows DuckDB
  # must evaluate in the spatial join.
  # ------------------------------------------------------------------
  t0 <- proc.time()[["elapsed"]]
  bbox_row <- DBI::dbGetQuery(conn, sprintf(
    "SELECT MIN(ST_XMin(Shape)) AS xmin, MAX(ST_XMax(Shape)) AS xmax,
            MIN(ST_YMin(Shape)) AS ymin, MAX(ST_YMax(Shape)) AS ymax
     FROM %s",
    vri_bem_tbl
  ))
  raster_res <- terra::res(elev_raster)[1L]
  crop_ext   <- terra::ext(
    bbox_row$xmin - raster_res,
    bbox_row$xmax + raster_res,
    bbox_row$ymin - raster_res,
    bbox_row$ymax + raster_res
  )
  elev_raster    <- terra::crop(elev_raster,    crop_ext)
  terrain_raster <- terra::crop(terrain_raster, crop_ext)
  crop_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf("merge_elevation_duckdb: raster cropped to bbox (%.1fs)", crop_secs))

  # ------------------------------------------------------------------
  # 3. Stack layers + materialize polygons + rasterize row_id --------
  #
  # Key insight: terra::rasterize() (C++ scanline fill) assigns each
  # raster cell a polygon row_id orders of magnitude faster than
  # DuckDB's per-cell ST_Intersects, even with an RTREE.  By burning
  # row_id into the Parquet, the DuckDB aggregation becomes a plain
  # GROUP BY integer — no geometry math at all.
  # ------------------------------------------------------------------
  t0 <- proc.time()[["elapsed"]]
  elev_col <- names(elev_raster)[1L]          # save before add() renames
  terra::add(elev_raster) <- terrain_raster   # stack: elev, slope, aspect, TRI

  rasterize_batch_size <- getOption("ssgbm.merge_elevation_batch_size", 10000L)
  if (!is.numeric(rasterize_batch_size) || length(rasterize_batch_size) != 1L ||
      is.na(rasterize_batch_size) || rasterize_batch_size < 1L) {
    rasterize_batch_size <- 10000L
  }
  rasterize_batch_size <- as.integer(rasterize_batch_size)

  # Materialize the view into a temp table so rowid is stable and we
  # only evaluate the view chain once. Sanitize geometry here so the
  # WKB export only contains polygonal features terra can rasterize.
  DBI::dbExecute(conn, "DROP TABLE IF EXISTS _elev_vri_tmp;")
  DBI::dbExecute(conn, sprintf(
    "CREATE TEMP TABLE _elev_vri_tmp AS
     WITH sanitized AS (
       SELECT
         rowid AS src_row_id,
         ST_CollectionExtract(ST_MakeValid(Shape), 3) AS Shape
       FROM %s
     )
     SELECT
       row_number() OVER () AS raster_row_id,
       src_row_id,
       Shape
     FROM sanitized
     WHERE NOT ST_IsEmpty(Shape);",
    vri_bem_tbl
  ))
  n_poly <- DBI::dbGetQuery(conn, "SELECT count(*) AS n FROM _elev_vri_tmp;")$n
  materialize_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf(
    "merge_elevation_duckdb: %d polygons materialized (%.1fs)",
    n_poly,
    materialize_secs
  ))

  # Export polygon geometries as WKB in batches, rasterize each chunk into the
  # same ID raster, and update only the cells touched by that batch. This keeps
  # peak R memory bounded even for million-polygon tables.
  t0 <- proc.time()[["elapsed"]]
  id_raster <- elev_raster[[1L]]
  terra::values(id_raster) <- NA_real_
  n_batches <- max(as.integer(ceiling(n_poly / rasterize_batch_size)), 1L)

  for (batch_idx in seq_len(n_batches)) {
    batch_start <- (batch_idx - 1L) * rasterize_batch_size + 1L
    batch_end <- min(batch_start + rasterize_batch_size - 1L, n_poly)

    poly_wkb <- DBI::dbGetQuery(conn, sprintf(
      "SELECT raster_row_id, ST_AsWKB(Shape) AS wkb
       FROM _elev_vri_tmp
       WHERE raster_row_id BETWEEN %d AND %d
       ORDER BY raster_row_id;",
      batch_start, batch_end
    ))

    if (nrow(poly_wkb) == 0L) {
      next
    }

    polys_sfc <- sf::st_as_sfc(poly_wkb$wkb)
    sf::st_crs(polys_sfc) <- terra::crs(elev_raster)
    polys_sv <- terra::vect(sf::st_sf(row_id = poly_wkb$raster_row_id, geometry = polys_sfc))
    id_raster <- terra::rasterize(polys_sv, id_raster, field = "row_id", update = TRUE)
    rm(poly_wkb, polys_sfc, polys_sv)

    if (batch_idx %% 10L == 0L || batch_idx == n_batches) {
      logger::log_info(
        "merge_elevation_duckdb: rasterized polygon batch {batch_idx}/{n_batches} ({batch_end}/{n_poly} rows)"
      )
      gc(verbose = FALSE)
    }
  }

  names(id_raster) <- "row_id"
  rasterize_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf(
    "merge_elevation_duckdb: %d polygons rasterized (%.1fs)",
    n_poly,
    rasterize_secs
  ))

  # Stack row_id as 5th layer (and optional river_buf as 6th layer).
  # na.rm = TRUE drops cells not in any polygon (row_id = NA) as well as raster
  # no-data, so the Parquet contains only cells inside polygons — smaller file,
  # faster hash join. Export is streamed block-by-block to avoid a full-raster
  # allocation.
  t0 <- proc.time()[["elapsed"]]
  terra::add(elev_raster) <- id_raster        # 5th layer: row_id
  rm(id_raster, terrain_raster)

  if (use_river_buffer) {
    t0_riv <- proc.time()[["elapsed"]]
    riv_buf_r <- elev_raster[[1L]]
    terra::values(riv_buf_r) <- 0L
    names(riv_buf_r) <- "river_buf"

    ext_vec <- as.vector(terra::ext(elev_raster))
    pad <- max(as.numeric(river_buffer_m), raster_res)
    riv_geom_sql <- if (river_buffer_m > 0) {
      sprintf("ST_Buffer(ST_MakeValid(Shape), %.6f)", as.numeric(river_buffer_m))
    } else {
      "ST_MakeValid(Shape)"
    }
    riv_wkb <- DBI::dbGetQuery(conn, sprintf(
      "WITH clipped AS (
         SELECT ST_CollectionExtract(%s, 3) AS geom
         FROM %s
         WHERE Shape IS NOT NULL
           AND ST_Intersects(Shape, ST_MakeEnvelope(%.6f, %.6f, %.6f, %.6f))
       )
       SELECT ST_AsWKB(geom) AS wkb
       FROM clipped
       WHERE geom IS NOT NULL AND NOT ST_IsEmpty(geom);",
      riv_geom_sql,
      rivers_tbl,
      ext_vec[["xmin"]] - pad,
      ext_vec[["ymin"]] - pad,
      ext_vec[["xmax"]] + pad,
      ext_vec[["ymax"]] + pad
    ))
    if (nrow(riv_wkb) > 0L) {
      riv_sfc <- sf::st_as_sfc(riv_wkb$wkb)
      sf::st_crs(riv_sfc) <- terra::crs(elev_raster)
      riv_sv <- terra::vect(sf::st_sf(riv_flag = rep(1L, length(riv_sfc)), geometry = riv_sfc))
      riv_buf_r <- terra::rasterize(riv_sv, riv_buf_r, field = "riv_flag", update = TRUE)
      rm(riv_sfc, riv_sv)
    }
    rm(riv_wkb)
    names(riv_buf_r) <- "river_buf"
    terra::add(elev_raster) <- riv_buf_r      # 6th layer: river_buf (0/1)
    rm(riv_buf_r)
    logger::log_info(sprintf(
      "merge_elevation_duckdb: river buffer (%.1fm from %s) rasterized (%.1fs)",
      as.numeric(river_buffer_m), rivers_tbl, round(proc.time()[["elapsed"]] - t0_riv, 1)
    ))
  }
  terrain_dataset_dir <- tempfile(pattern = "merge_elevation_parquet_")
  dir.create(terrain_dataset_dir)
  export_block_target <- getOption("ssgbm.merge_elevation_export_blocks", 64L)
  if (!is.numeric(export_block_target) || length(export_block_target) != 1L ||
      is.na(export_block_target) || export_block_target < 1L) {
    export_block_target <- 64L
  }
  export_block_target <- as.integer(export_block_target)

  block_plan <- terra::blocks(elev_raster, n = export_block_target)
  n_cells_inside <- 0L
  part_idx <- 0L
  read_started <- FALSE
  index_write_started <- FALSE
  constant1_r <- 57.29578 / 90 * 100
  rad2deg_r <- 57.29578

  if (!is.null(index_raster_path)) {
    dir.create(dirname(index_raster_path), recursive = TRUE, showWarnings = FALSE)
    index_rast_out <- terra::rast(elev_raster, nlyrs = 2L)
    names(index_rast_out) <- c("poly_id", "terrain_bin")
    index_block_plan <- terra::writeStart(
      index_rast_out,
      filename = index_raster_path,
      overwrite = TRUE,
      datatype = "INT4S",
      gdal = c("COMPRESS=DEFLATE", "ZLEVEL=1", "TILED=YES")
    )
    index_write_started <- TRUE
    block_plan <- index_block_plan
  }

  terra::readStart(elev_raster)
  read_started <- TRUE
  on.exit({
    if (exists("read_started", inherits = FALSE) && isTRUE(read_started)) {
      try(terra::readStop(elev_raster), silent = TRUE)
    }
    if (exists("index_write_started", inherits = FALSE) && isTRUE(index_write_started)) {
      try(terra::writeStop(index_rast_out), silent = TRUE)
    }
  }, add = TRUE)

  for (block_idx in seq_len(block_plan$n)) {
    block_vals <- terra::readValues(
      elev_raster,
      row = block_plan$row[block_idx],
      nrows = block_plan$nrows[block_idx],
      dataframe = TRUE,
      mat = FALSE
    )

    if (nrow(block_vals) == 0L) {
      next
    }

    keep_idx <- stats::complete.cases(block_vals)
    if (!any(keep_idx)) {
      if (isTRUE(index_write_started)) {
        n_blk <- nrow(block_vals)
        terra::writeValues(
          index_rast_out,
          v = cbind(rep(NA_integer_, n_blk), rep(NA_integer_, n_blk)),
          start = block_plan$row[block_idx],
          nrows = block_plan$nrows[block_idx]
        )
      }
      rm(block_vals, keep_idx)
      next
    }

    block_df <- block_vals[keep_idx, , drop = FALSE]
    block_df$row_id <- as.integer(block_df$row_id)

    if (need_terrain_bin) {
      elev_v <- block_df[[elev_col]]
      slope_pct <- block_df[["slope"]] * constant1_r
      asp_deg <- ((block_df[["aspect"]] * rad2deg_r) + 360) %% 360

      # Elevation class (0..5): combines ELEV_BAND (0=0-1200, 1=1201-1500, 2=1501+)
      # and ABOVE_ELEV_THOLD (0=N, 1=Y) so both 2026 bands and custom thresholds are exact.
      elev_band_cls <- integer(nrow(block_df))
      elev_band_cls[elev_v > 1200 & elev_v <= 1500] <- 1L
      elev_band_cls[elev_v > 1500] <- 2L
      above_bit <- as.integer(elev_v > elevation_threshold)
      elev_cls <- elev_band_cls * 2L + above_bit

      # Slope class (0..6): partitions [0, Inf) at all breakpoints needed by BOTH
      # SLOPE_CAT (10, 40, 60, 100) and SLOPE_MOD (10, 25, 35, 100).
      slope_cls <- integer(nrow(block_df))
      slope_cls[slope_pct >= 10 & slope_pct <  25]  <- 1L
      slope_cls[slope_pct >= 25 & slope_pct <  35]  <- 2L
      slope_cls[slope_pct >= 35 & slope_pct <= 40]  <- 3L
      slope_cls[slope_pct >  40 & slope_pct <= 60]  <- 4L
      slope_cls[slope_pct >  60 & slope_pct <= 100] <- 5L
      slope_cls[slope_pct >  100]                   <- 6L

      # Aspect class (0..4): partitions [0, 360) at all breakpoints needed by BOTH
      # ASPECT_CAT (45, 135, 225, 315) and SLOPE_MOD warm/cool (135..284 vs cool).
      asp_cls <- integer(nrow(block_df)) # 0: North (>315 or <45, cool)
      asp_cls[asp_deg >= 45  & asp_deg <  135] <- 1L # East (cool)
      asp_cls[asp_deg >= 135 & asp_deg <  225] <- 2L # South (warm)
      asp_cls[asp_deg >= 225 & asp_deg <= 284] <- 3L # West-warm (warm)
      asp_cls[asp_deg >  284 & asp_deg <= 315] <- 4L # West-cool (cool)

      # Combined slope x aspect class (0..30): flat pixels collapse to sa_cls = 0
      sa_cls <- ifelse(slope_cls == 0L, 0L, (slope_cls - 1L) * 5L + asp_cls + 1L)

      # River buffer bit (0/1)
      river_bit <- if (use_river_buffer) {
        as.integer(block_df[["river_buf"]] == 1L)
      } else {
        integer(nrow(block_df))
      }

      # Compact lossless terrain_bin in [0, 371]
      block_df$terrain_bin <- (sa_cls * 6L + elev_cls) * 2L + river_bit

      if (isTRUE(index_write_started)) {
        n_blk <- nrow(block_vals)
        poly_col <- rep(NA_integer_, n_blk)
        tbin_col <- rep(NA_integer_, n_blk)
        poly_col[keep_idx] <- block_df$row_id
        tbin_col[keep_idx] <- block_df$terrain_bin
        terra::writeValues(
          index_rast_out,
          v = cbind(poly_col, tbin_col),
          start = block_plan$row[block_idx],
          nrows = block_plan$nrows[block_idx]
        )
        rm(poly_col, tbin_col)
      }
    }

    part_idx <- part_idx + 1L
    arrow::write_parquet(
      tibble::as_tibble(block_df),
      sink = file.path(terrain_dataset_dir, sprintf("part-%05d.parquet", part_idx))
    )
    n_cells_inside <- n_cells_inside + nrow(block_df)
    rm(block_vals, keep_idx, block_df)

    if (block_idx %% 10L == 0L || block_idx == block_plan$n) {
      logger::log_info(
        "merge_elevation_duckdb: parquet export block {block_idx}/{block_plan$n} ({n_cells_inside} cells written)"
      )
      gc(verbose = FALSE)
    }
  }

  terra::readStop(elev_raster)
  read_started <- FALSE
  if (isTRUE(index_write_started)) {
    terra::writeStop(index_rast_out)
    index_write_started <- FALSE
    logger::log_info("merge_elevation_duckdb: index raster written -> {index_raster_path}")
  }
  parquet_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf(
    "merge_elevation_duckdb: parquet dataset written (%d cells inside polygons, %.1fs)",
    n_cells_inside,
    parquet_secs
  ))

  # ------------------------------------------------------------------
  # 4. Pure hash-join aggregation in DuckDB (no geometry) ------------
  #
  # The stats CTE groups the Parquet by integer row_id — no ST_*
  # functions, no RTREE, no geometry columns needed.  The joined CTE
  # and final SELECT are unchanged from before.
  # ------------------------------------------------------------------
  t0 <- proc.time()[["elapsed"]]
  logger::log_info("merge_elevation_duckdb: running hash-join aggregation (no geometry)...")
  constant1_sql <- 57.29578 / 90 * 100
  no_slope_mod_MC <- paste0(
    "'",
    paste(
      c("LL", "LS", "LA", "La", "OW", "Pd", "PD", "RE", "RI", "Ri", "Wa", "WE", "Wm", "Ww", "Ws", "WL"),
      collapse = "','"
    ),
    "'"
  )

  src_cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl))$name
  drop_existing <- intersect(
    src_cols,
    c("poly_id", "ELEV", "MEAN_SLOPE", "MEAN_TRI", "MEAN_ASP",
      "ABOVE_ELEV_THOLD", "ELEV_BAND", "ASPECT_CAT", "SLOPE_CAT", "SLOPE_MOD",
      if (use_river_buffer) "IN_RIVER_BUFFER" else character(0L))
  )
  v_exclude_sql <- if (length(drop_existing) > 0L) {
    sprintf("EXCLUDE (%s)", paste(drop_existing, collapse = ", "))
  } else {
    ""
  }
  riv_stats_sql <- if (use_river_buffer) ",\n        COALESCE(MAX(river_buf) > 0, FALSE) AS IN_RIVER_BUFFER" else ""
  riv_map_sql   <- if (use_river_buffer) ",\n        COALESCE(s.IN_RIVER_BUFFER, FALSE) AS IN_RIVER_BUFFER" else ""
  riv_join_sql  <- if (use_river_buffer) ",\n        COALESCE(m.IN_RIVER_BUFFER, FALSE) AS IN_RIVER_BUFFER" else ""
  riv_final_sql <- if (use_river_buffer) ",\n      IN_RIVER_BUFFER" else ""

  sql_result <- sprintf(
    "CREATE OR REPLACE TEMP TABLE _elev_out_tmp AS
    WITH stats AS (
      SELECT
        CAST(row_id AS INTEGER)                                           AS row_id,
        AVG(\"%s\")                                                       AS ELEV,
        AVG(slope) * %.10f                                                AS MEAN_SLOPE,
        AVG(TRI)                                                          AS MEAN_TRI,
        CASE
          WHEN SUM(CASE WHEN slope > 0 AND slope IS NOT NULL THEN 1 ELSE 0 END) = 0
            THEN NULL
          ELSE
            (degrees(
              atan2(
                SUM(CASE WHEN slope > 0 AND slope IS NOT NULL
                         THEN sin(aspect) ELSE 0.0 END)
                / SUM(CASE WHEN slope > 0 AND slope IS NOT NULL THEN 1 ELSE 0 END),
                SUM(CASE WHEN slope > 0 AND slope IS NOT NULL
                         THEN cos(aspect) ELSE 0.0 END)
                / SUM(CASE WHEN slope > 0 AND slope IS NOT NULL THEN 1 ELSE 0 END)
              )
            ) + 360) %% 360
        END                                                               AS MEAN_ASP%s
      FROM read_parquet('%s/*.parquet')
      GROUP BY CAST(row_id AS INTEGER)
    ),
    mapstats AS (
      SELECT
        src_row_id,
        CAST(m.raster_row_id AS INTEGER) AS poly_id,
        s.ELEV,
        s.MEAN_SLOPE,
        s.MEAN_TRI,
        s.MEAN_ASP%s
      FROM _elev_vri_tmp m
      LEFT JOIN stats s ON m.raster_row_id = s.row_id
    ),
    joined AS (
      SELECT
        v.* %s,
        m.poly_id,
        m.ELEV,
        m.MEAN_SLOPE,
        m.MEAN_TRI,
        m.MEAN_ASP%s
      FROM %s v
      LEFT JOIN mapstats m ON v.rowid = m.src_row_id
    )
    SELECT
      * EXCLUDE (poly_id, ELEV, MEAN_SLOPE, MEAN_TRI, MEAN_ASP%s),
      poly_id,
      ELEV,
      MEAN_SLOPE,
      MEAN_TRI,
      MEAN_ASP,
      CASE
        WHEN ELEV > %s THEN 'Y'
        ELSE 'N'
      END AS ABOVE_ELEV_THOLD,
      CASE
        WHEN ELEV IS NULL THEN NULL
        WHEN ELEV <= 1200 THEN '0-1200'
        WHEN ELEV <= 1500 THEN '1201-1500'
        ELSE '1501+'
      END AS ELEV_BAND,
      CASE
        WHEN MEAN_SLOPE IS NULL THEN NULL
        WHEN MEAN_SLOPE < 10 THEN 'Flat'
        WHEN MEAN_ASP IS NULL THEN NULL
        WHEN MEAN_ASP > 315 OR MEAN_ASP < 45 THEN 'North'
        WHEN MEAN_ASP < 135 THEN 'East'
        WHEN MEAN_ASP < 225 THEN 'South'
        WHEN MEAN_ASP <= 315 THEN 'West'
        ELSE NULL
      END AS ASPECT_CAT,
      CASE
        WHEN MEAN_SLOPE IS NULL THEN NULL
        WHEN MEAN_SLOPE < 10 THEN 'Flat'
        WHEN MEAN_SLOPE <= 40 THEN 'VL'
        WHEN MEAN_SLOPE <= 60 THEN 'L'
        WHEN MEAN_SLOPE <= 100 THEN 'M'
        ELSE 'H-VH'
      END AS SLOPE_CAT,
      CASE
        -- Exclude water / non-terrestrial map codes
        WHEN BEUMC_S1 IN (%s) OR BEUMC_S2 IN (%s) OR BEUMC_S3 IN (%s) THEN NULL
        WHEN MEAN_SLOPE IS NULL OR MEAN_ASP IS NULL                     THEN NULL

        -- CWH / MH zones, cool aspect
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND (MEAN_SLOPE >= 10  AND MEAN_SLOPE < 35)              THEN 'j'
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND (MEAN_SLOPE >= 35  AND MEAN_SLOPE <= 100)            THEN 'k'
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND MEAN_SLOPE > 100                                     THEN 'q'

        -- CWH / MH zones, warm aspect
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND (MEAN_SLOPE >= 10  AND MEAN_SLOPE < 35)              THEN 'j'
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND (MEAN_SLOPE >= 35  AND MEAN_SLOPE <= 100)            THEN 'w'
        WHEN BGC_ZONE IN ('CWH','MH')
             AND (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND MEAN_SLOPE > 100                                     THEN 'z'

        -- Other zones, cool aspect
        WHEN (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND (MEAN_SLOPE >= 10  AND MEAN_SLOPE < 25)              THEN 'j'
        WHEN (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND (MEAN_SLOPE >= 25  AND MEAN_SLOPE <= 100)            THEN 'k'
        WHEN (MEAN_ASP >= 285 OR MEAN_ASP <= 134)
             AND MEAN_SLOPE > 100                                     THEN 'q'

        -- Other zones, warm aspect
        WHEN (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND (MEAN_SLOPE >= 10  AND MEAN_SLOPE < 25)              THEN 'j'
        WHEN (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND (MEAN_SLOPE >= 25  AND MEAN_SLOPE <= 100)            THEN 'w'
        WHEN (MEAN_ASP >= 135 AND MEAN_ASP <= 284)
             AND MEAN_SLOPE > 100                                     THEN 'z'

        ELSE NULL
      END AS SLOPE_MOD%s
    FROM joined",
    elev_col,
    constant1_sql,
    riv_stats_sql,
    gsub("\\\\", "/", terrain_dataset_dir),
    riv_map_sql,
    v_exclude_sql,
    riv_join_sql,
    vri_bem_tbl,
    if (use_river_buffer) ", IN_RIVER_BUFFER" else "",
    elevation_threshold,
    no_slope_mod_MC, no_slope_mod_MC, no_slope_mod_MC,
    riv_final_sql
  )

  DBI::dbExecute(conn, sql_result)
  try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS temp.main.%s;", result_tbl)), silent = TRUE)
  DBI::dbExecute(conn, sprintf("CREATE OR REPLACE TABLE %s AS SELECT * FROM _elev_out_tmp;", result_tbl))
  try(DBI::dbExecute(conn, "DROP TABLE IF EXISTS _elev_out_tmp;"), silent = TRUE)
  if (is.null(terrain_counts_tbl)) {
    # Keep schema identical when terrain_counts_tbl is not requested
    try(DBI::dbExecute(conn, sprintf("ALTER TABLE %s DROP COLUMN IF EXISTS poly_id;", result_tbl)), silent = TRUE)
  } else {
    cell_area_m2 <- prod(terra::res(elev_raster))
    riv_buf_val_sql <- if (use_river_buffer) sprintf("%.6f", as.numeric(river_buffer_m)) else "NULL"
    sql_counts <- sprintf(
      "CREATE OR REPLACE TABLE %s AS
       SELECT
         CAST(row_id AS INTEGER)      AS poly_id,
         CAST(terrain_bin AS INTEGER) AS terrain_bin,
         CAST(COUNT(*) AS BIGINT)     AS n_pixels,
         CAST(%.6f AS DOUBLE)         AS cell_area_m2,
         CAST(%s AS BOOLEAN)          AS use_river_buffer,
         CAST(%s AS DOUBLE)           AS river_buffer_m
       FROM read_parquet('%s/*.parquet')
       GROUP BY CAST(row_id AS INTEGER), CAST(terrain_bin AS INTEGER);",
      terrain_counts_tbl,
      cell_area_m2,
      if (use_river_buffer) "TRUE" else "FALSE",
      riv_buf_val_sql,
      gsub("\\\\", "/", terrain_dataset_dir)
    )
    DBI::dbExecute(conn, sql_counts)
    n_groups <- DBI::dbGetQuery(conn, sprintf("SELECT COUNT(*) AS n FROM %s;", terrain_counts_tbl))$n
    logger::log_info(sprintf(
      "merge_elevation_duckdb: terrain counts table %s created (%d poly x terrain groups)",
      terrain_counts_tbl, n_groups
    ))
  }
  hash_secs <- round(proc.time()[["elapsed"]] - t0, 1)
  logger::log_info(sprintf("merge_elevation_duckdb: hash-join aggregation done (%.1fs)", hash_secs))

  # Warn about polygons with no elevation
  no_elev_rows <- DBI::dbGetQuery(
    conn,
    sprintf("SELECT rowid FROM %s WHERE ELEV IS NULL", result_tbl)
  )
  if (nrow(no_elev_rows) > 0L) {
    warning("could not calculate elevation for the following row ids: ",
            paste(no_elev_rows$rowid, collapse = ", "))
  }

  total_secs <- round(proc.time()[["elapsed"]] - t0_total, 1)
  logger::log_info(sprintf("merge_elevation_duckdb: done -> %s (total %.1fs)", result_tbl, total_secs))
  invisible(result_tbl)
}
