#' Create VRIBEM view
#' @param conn A duckdb connection.
#' @param validate_intersect Boolean, display a message for non intersecting VRI and BEM shape.
#' @param vri_tbl Optional character name of the VRI table/view to join against
#'   `V_BEM`. When `NULL` (default), automatically uses `"VRI_AND_PEM"` if
#'   present on `conn`, otherwise `"V_VRI"`.
#' @details
#' This function will create view `V_VRIBEM` and `V_VRIBEM_INTERSECTION` on `conn`.
#' It will contain all VRI and BEM fields.
#' BGC fields from VRI will have priority over matching BEM fields.
#' @export
merge_vri_bem_duckdb <- function(conn, validate_intersect = FALSE, vri_tbl = NULL) {

  # check if BEM contains duplicate TEIS_ID
  res <- DBI::dbGetQuery(conn, "
  SELECT COUNT(1) NB
  FROM (
    SELECT TEIS_ID,
           COUNT(1) NB
    FROM V_BEM
    GROUP BY TEIS_ID
    HAVING COUNT(1) > 1
  )")
  if (res$NB > 0) {
    warning(
      sprintf(
        "merge_vri_bem_duckdb: %d duplicate TEIS_ID(s) found in V_BEM — deduplicating in-place (keeping first occurrence). Consider reloading BEM with `init_bem()`.",
        res$NB
      ),
      call. = FALSE
    )
    # V_BEM is a persistent TABLE when filter_views_aoi() ran with materialize=TRUE
    # (the default).  For the materialize=FALSE view case we replace the view
    # with a one-time deduplicated TEMP TABLE so the join below is always clean.
    # Check views first: a TEMP VIEW shadows a base TABLE of the same name, so
    # duckdb_tables() would still report the base TABLE as present even when a
    # VIEW is actually in scope.
    is_view <- nrow(DBI::dbGetQuery(
      conn,
      "SELECT 1 FROM duckdb_views() WHERE view_name = 'V_BEM'"
    )) > 0L
    if (!is_view) {
      DBI::dbExecute(
        conn,
        "DELETE FROM V_BEM WHERE rowid NOT IN (SELECT MIN(rowid) FROM V_BEM GROUP BY TEIS_ID)"
      )
    } else {
      # View path: materialise a deduplicated copy, drop the view, expose it
      # under the same name so all downstream references still work.
      DBI::dbExecute(conn,
        "CREATE TEMP TABLE _v_bem_dedup AS
         SELECT * FROM V_BEM
         QUALIFY ROW_NUMBER() OVER (PARTITION BY TEIS_ID ORDER BY (SELECT NULL)) = 1")
      DBI::dbExecute(conn, "DROP VIEW IF EXISTS V_BEM")
      DBI::dbExecute(conn, "ALTER TABLE _v_bem_dedup RENAME TO V_BEM")
    }
  }

  if (is.null(vri_tbl)) {
    has_vri_pem <- nrow(DBI::dbGetQuery(
      conn,
      "SELECT 1 FROM duckdb_tables() WHERE table_name = 'VRI_AND_PEM'
       UNION ALL
       SELECT 1 FROM duckdb_views() WHERE view_name = 'VRI_AND_PEM'"
    )) > 0L
    vri_tbl <- if (has_vri_pem) "VRI_AND_PEM" else "V_VRI"
  }

  vri_src_columns <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_tbl))$name |> setdiff("Shape")
  bem_columns <- DBI::dbGetQuery(conn, "PRAGMA table_info('V_BEM')")$name |> setdiff("Shape")
  has_pem_col <- "PEM_PRED_CLASS" %in% vri_src_columns
  vri_select_cols <- setdiff(
    vri_src_columns,
    c("VRI_BEC_ZONE", "VRI_BEC_SUBZON", "VRI_BEC_VRT", "VRI_BEC_PHASE", "Shape_Area", "Area_Ha", "PEM_PRED_CLASS")
  )
  pem_select_sql <- if (has_pem_col) ",\n          VRI.PEM_PRED_CLASS AS PEM_PRED_CLASS" else ""

  DBI::dbExecute(conn, paste0("
    CREATE OR REPLACE TEMP VIEW V_VRIBEM AS ( 
      SELECT * , 
        round(ST_Area(a.Shape)/10000, 2) AS Area_Ha,
        EXISTS (SELECT 1 FROM V_RIVERS riv WHERE ST_Intersects(riv.Shape, a.Shape)) AS INTERSECTS_RIVER
      FROM  (  
        SELECT 
          ", paste0("VRI.", vri_select_cols, collapse = ","),",
          coalesce(VRI.VRI_BEC_ZONE, BEM.BGC_ZONE) BGC_ZONE,
          coalesce(VRI.VRI_BEC_SUBZON, BEM.BGC_SUBZON) BGC_SUBZON,
          coalesce(VRI.VRI_BEC_VRT, BEM.BGC_VRT::VARCHAR) BGC_VRT,
          coalesce(VRI.VRI_BEC_PHASE, BEM.BGC_PHASE) BGC_PHASE,
          ", paste0("BEM.", setdiff(bem_columns, c("BGC_ZONE","BGC_SUBZON","BGC_VRT","BGC_PHASE")), collapse = ","),",
          ST_Intersection(BEM.Shape, VRI.Shape) Shape,
          ST_Area(ST_Intersection(BEM.Shape, VRI.Shape)) Shape_Area,
          VRI.Shape AS VRI_Shape, 
          ST_Area(VRI.Shape) AS VRI_Area",
          pem_select_sql, "
        FROM ", vri_tbl, " VRI
        JOIN V_BEM BEM
            ON ST_Intersects(BEM.Shape, VRI.Shape)
      ) a
    );
    CREATE OR REPLACE TEMP VIEW V_VRIBEM_INTERSECTION AS (    
      SELECT 
        FEATURE_ID,
        TEIS_ID,
        ST_Area(Shape) AREA,
        RANK() OVER (PARTITION BY FEATURE_ID ORDER BY AREA DESC) RK
      FROM V_VRIBEM
    );
  "))
  

  if (isTRUE(validate_intersect)) {
    DBI::dbExecute(conn, sprintf("
      CREATE OR REPLACE TEMP VIEW V_MISSINGBEM AS (
        SELECT V1.FEATURE_ID
        FROM %s V1
        LEFT JOIN V_VRIBEM V2
          ON V1.FEATURE_ID = V2.FEATURE_ID
        WHERE V2.FEATURE_ID IS NULL
      );
    ", vri_tbl))
    fid <- DBI::dbGetQuery(conn, "SELECT FEATURE_ID FROM V_MISSINGBEM")
    .n <- length(fid$FEATURE_ID)
    msg <- if (length(fid$FEATURE_ID) > 50) " (first 50)" else ""
    if (nchar(msg)) fid <- head(fid, 50)
    logger::log_warn("The following VRI FEATURE_ID%s had no overlaping BEM Shape [%s]:\n%s" |> sprintf(msg, .n, paste(fid$FEATURE_ID, collapse = ", ")))
  }

}