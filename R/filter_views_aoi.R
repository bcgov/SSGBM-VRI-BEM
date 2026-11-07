#'  Create the filtered views from the source table for the analysis
#'
#' @param conn A database connection.
#' @param wkt_filter A well-known text geometry of the area of interest.
#' @param tables A character vector of tables to create views from.
#' @param materialize Logical (default `TRUE`). When `TRUE` each filtered
#'   result is written to a temporary **table** with an RTREE spatial index
#'   instead of a view. Materialization requires a one-time scan of each base
#'   table but every subsequent spatial join — VRI×BEM intersection, wetland
#'   area aggregation, fire polygon overlay, CCB union-split, etc. — can
#'   exploit the index rather than re-evaluating the AOI filter on each access.
#'   Set to `FALSE` to restore the original view-only behaviour.
#' @export
filter_views_aoi <- function(conn = init_conn(), wkt_filter,
                             tables = c("BEM", "BURN", "CCB", "FIRE", "GLACIERS", "LAKES", "RIVERS", "VRI", "WETLANDS"),
                             materialize = TRUE,
                             build_spatial_index = TRUE,
                             large_table_rows = 1e6,
                             vri_mem_limit = "6GB") {
  
  t0_total <- proc.time()[["elapsed"]]
  logger::log_info("filter_views_aoi: starting ({length(tables)} tables, materialize={materialize})")

  # Guard: detect geographic (lat/lon) coordinates and abort with a clear
  # message.  All database tables are stored in BC Albers (EPSG:3005) with
  # metre-scale coordinates (~500 000 – 1 600 000).  A WKT whose X or Y values
  # fall inside the lat/lon range (−180..180 / −90..90) will never overlap those
  # bboxes and would silently return 0 rows.
  aoi_bbox <- tryCatch(
    DBI::dbGetQuery(conn, sprintf(
      "SELECT ST_XMin(g) AS xmin, ST_XMax(g) AS xmax,
              ST_YMin(g) AS ymin, ST_YMax(g) AS ymax
       FROM (SELECT ST_GeomFromText('%s') AS g) _t",
      wkt_filter
    )),
    error = function(e) NULL
  )
  if (!is.null(aoi_bbox) && nrow(aoi_bbox) == 1L &&
      !is.na(aoi_bbox$xmax) && aoi_bbox$xmax <= 181 && aoi_bbox$ymax <= 91) {
    stop(
      "filter_views_aoi: AOI bounding box (",
      round(aoi_bbox$xmin, 2), ", ", round(aoi_bbox$ymin, 2), ", ",
      round(aoi_bbox$xmax, 2), ", ", round(aoi_bbox$ymax, 2),
      ") looks like geographic (lat/lon) coordinates. ",
      "Database tables are stored in BC Albers (EPSG:3005). ",
      "Transform your AOI first, e.g.:\n",
      "  sf::st_read(...) |> sf::st_transform(3005) |> sf::st_union() |> wk::as_wkt() |> paste0()"
    )
  }

  DBI::dbExecute(conn, sprintf("SET VARIABLE AOI = (SELECT ST_GeomFromText('%s'));", wkt_filter))
  # Inline the WKT literal for CREATE TABLE so the DuckDB query planner can
  # extract a bbox from the constant geometry and use any RTREE index on the
  # source table.  getvariable() is opaque to the planner; a literal is not.
  aoi_literal <- sprintf("ST_GeomFromText('%s')", wkt_filter)

  # NOTE: use ST_Intersects rather than the && bounding-box operator for the
  # WHERE predicate.  The && operator has a known interaction with DuckDB's
  # CHECKPOINT routine that can silently return 0 matching rows for source
  # tables whose RTREE index pages were written before the last checkpoint
  # (observed with DuckDB 1.5.x on large persistent databases).
  # ST_Intersects is pushed through the RTREE index by the DuckDB ≥1.0
  # optimizer and does not exhibit that behaviour.
  #
  # NOTE: preserve_insertion_order=false is safe here (used for large tables
  # below) because we use ST_Intersects, not &&.  The 0-row interaction only
  # occurred when && + CHECKPOINT were combined with that setting.

  for (t in tables) {
    t0 <- proc.time()[["elapsed"]]
    v_name <- sprintf("V_%s", t)

    # Skip if the source table does not exist in this database
    exists_rows <- DBI::dbGetQuery(
      conn,
      sprintf("SELECT count(*) AS n FROM information_schema.tables WHERE table_name = '%s';", t)
    )
    if (exists_rows$n == 0L) {
      logger::log_info("filter_views_aoi: skipping {t} (not found in database)")
      next
    }

    if (materialize) {
      # Use a persistent TABLE (not TEMP) so pages are flushed to the .duckdb
      # file via CHECKPOINT below.  Checkpointed pages are "clean": the buffer
      # manager can evict them at zero I/O cost when later (larger) tables need
      # memory.  TEMP TABLE pages are never flushed by the buffer manager, so
      # they pin the entire buffer pool and cause OOM on large AOIs.
      #
      # Explicit DROP ensures a clean slate.  DROP VIEW IF EXISTS handles any
      # remnant from a materialize=FALSE run; DROP TABLE IF EXISTS clears the
      # persistent table from a previous materialize=TRUE run.  CREATE TABLE
      # (no OR REPLACE) avoids a DuckDB edge-case where CREATE OR REPLACE on a
      # checkpointed table can silently produce an empty result.
      try(DBI::dbExecute(conn, sprintf("DROP VIEW  IF EXISTS %s;", v_name)), silent = TRUE)
      try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s;", v_name)), silent = TRUE)

      # For large source tables the bbox-filtered CREATE TABLE AS SELECT
      # requires more memory than a typical limit because DuckDB must read the
      # entire geometry column to evaluate the && predicate (even when an RTREE
      # index exists, nearly all rows match on a large AOI, so the index walk
      # itself is the bottleneck).
      # We temporarily raise memory_limit to `vri_mem_limit` for any source
      # table whose estimated_size exceeds `large_table_rows`, then restore the
      # original limit via on.exit after the CREATE TABLE completes.
      n_src_est <- tryCatch(
        DBI::dbGetQuery(conn, sprintf(
          "SELECT estimated_size AS n FROM duckdb_tables() WHERE table_name = '%s';", t
        ))$n,
        error = function(e) NA_real_
      )
      is_large <- isTRUE(!is.na(n_src_est) && length(n_src_est) == 1L &&
        n_src_est >= large_table_rows)
      if (is_large) {
        cur_limit <- tryCatch(
          DBI::dbGetQuery(
            conn,
            "SELECT value FROM duckdb_settings() WHERE name = 'memory_limit'"
          )$value,
          error = function(e) NULL
        )
        # Only raise the memory limit, never lower it.  vri_mem_limit is a
        # floor (useful when the connection was opened with a low default), but
        # if the connection already has a higher limit (e.g. 14GB) lowering it
        # to vri_mem_limit would leave almost no headroom once the earlier
        # V_* tables have filled the buffer pool.
        cur_bytes <- if (!is.null(cur_limit)) parse_duckdb_bytes(cur_limit) else NA_real_
        vri_bytes <- parse_duckdb_bytes(vri_mem_limit)
        should_raise <- isTRUE(!is.na(cur_bytes) && !is.na(vri_bytes) && vri_bytes > cur_bytes)
        if (should_raise) {
          try(DBI::dbExecute(conn, sprintf("SET memory_limit = '%s';", vri_mem_limit)),
            silent = TRUE
          )
          on.exit(
            try(DBI::dbExecute(conn, sprintf("SET memory_limit = '%s';", cur_limit)),
              silent = TRUE
            ),
            add = TRUE
          )
        }
        # Disabling insertion-order preservation frees the large sort-buffer
        # DuckDB normally allocates to preserve row order during CTAS, cutting
        # peak memory use significantly on multi-million-row sources.
        # Safe here because we use ST_Intersects (not &&), so the CHECKPOINT
        # interaction that caused 0-row results no longer applies.
        cur_pio <- tryCatch(
          DBI::dbGetQuery(
            conn,
            "SELECT current_setting('preserve_insertion_order') AS v"
          )$v,
          error = function(e) NULL
        )
        try(DBI::dbExecute(conn, "SET preserve_insertion_order = false;"), silent = TRUE)
        on.exit(
          try(DBI::dbExecute(conn,
            sprintf("SET preserve_insertion_order = %s;",
                    if (!is.null(cur_pio) && tolower(cur_pio) == "false") "false" else "true")
          ), silent = TRUE),
          add = TRUE
        )
        if (should_raise) {
          logger::log_info("filter_views_aoi: {t} has ~{n_src_est} rows, raising memory_limit to {vri_mem_limit} and disabling preserve_insertion_order for this table")
        } else {
          logger::log_info("filter_views_aoi: {t} has ~{n_src_est} rows, disabling preserve_insertion_order (memory_limit kept at {if (!is.null(cur_limit)) cur_limit else 'default'})")
        }
      }

      DBI::dbExecute(conn, sprintf(
        "CREATE TABLE %s AS (SELECT * FROM %s WHERE ST_Intersects(Shape, %s));",
        v_name, t, aoi_literal
      ))
      n_rows <- DBI::dbGetQuery(conn, sprintf("SELECT count(*) AS n FROM %s;", v_name))$n

      # Build RTREE index only when requested and the table is non-empty.
      # Skipping indexes for empty tables avoids pointless memory overhead.
      # Set build_spatial_index=FALSE on memory-constrained systems; the
      # filtered tables are already small so sequential scans are acceptable.
      if (build_spatial_index && n_rows > 0L) {
        DBI::dbExecute(conn, sprintf(
          "CREATE INDEX %s_rtree ON %s USING RTREE (Shape);",
          v_name, v_name
        ))
      }
      # Flush to disk: makes V_ table pages clean and evictable by the buffer
      # pool when subsequent larger tables need memory.
      # Only checkpoint non-empty tables: checkpointing an empty spatial table
      # can corrupt bounding-box statistics for other source tables.
      if (n_rows > 0L) try(DBI::dbExecute(conn, "CHECKPOINT;"), silent = TRUE)
      logger::log_info("filter_views_aoi: {t} -> {v_name} materialized ({n_rows} rows, {round(proc.time()[['elapsed']] - t0, 1)}s)")
    } else {
      DBI::dbExecute(conn, sprintf(
        "CREATE OR REPLACE TEMP VIEW %s AS (SELECT * FROM %s WHERE ST_Intersects(Shape, getvariable('AOI')));",
        v_name, t
      ))
      logger::log_info("filter_views_aoi: {t} -> {v_name} view created ({round(proc.time()[['elapsed']] - t0, 1)}s)")
    }
  }

  logger::log_info("filter_views_aoi: done (total {round(proc.time()[['elapsed']] - t0_total, 1)}s)")
}
