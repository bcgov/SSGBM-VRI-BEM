#' Merge VRI and PEM data in DuckDB
#' 
#' This function merges VRI and PEM data in DuckDB, creating a new table called `VRI_AND_PEM`. 
#' It performs spatial operations to intersect VRI and PEM geometries, sanitize the resulting geometries, 
#' and handle any remainder polygons that are not covered by PEM. 
#' 
#' The function also checks for any null values in the `PEM_PRED_CLASS` column and logs warnings if necessary.
#' 
#' @inheritParams init_conn
#' @return None. The function creates a new table `VRI_AND_PEM`
#' @export
#' 

merge_vri_pem_duckdb <- function(conn) {
  logger::log_info("Merging VRI and PEM data...")
  
  tmp_intersect_raw <- "_merge_vri_pem_intersect_raw"
  tmp_intersect_san <- "_merge_vri_pem_intersect_san"
  tmp_pem_union <- "_merge_vri_pem_union"
  tmp_remainder <- "_merge_vri_pem_remainder"

  on.exit({
    for (tbl in c(tmp_intersect_raw, tmp_intersect_san, tmp_pem_union, tmp_remainder)) {
      try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS %s", tbl)), silent = TRUE)
    }
  }, add = TRUE)

  DBI::dbExecute(conn, sprintf(" 
    CREATE OR REPLACE TEMP TABLE %s AS (
      SELECT
        vri.rowid AS vri_rowid,
        vri.FEATURE_ID,
        vri.BCLCS_LV_1,
        vri.BCLCS_LV_2,
        vri.BCLCS_LV_3,
        vri.BCLCS_LV_4,
        vri.BCLCS_LV_5,
        vri.VRI_BEC_PHASE,
        vri.VRI_BEC_SUBZON,
        vri.VRI_BEC_VRT,
        vri.VRI_BEC_ZONE,
        vri.CR_CLOSURE,
        vri.COV_PCT_1,
        vri.HRVSTDT,
        vri.INVENTORY_STANDARD_CD,
        vri.LAND_CD_1,
        vri.LBL_VEGCOV,
        vri.PROJ_AGE_1,
        vri.VRI_SURVEY_YEAR,
        vri.SOIL_MOISTURE_REGIME_1,
        vri.SOIL_NUTRIENT_REGIME,
        vri.SPEC_CD_1,
        vri.SPEC_CD_2,
        vri.SPEC_CD_3,
        vri.SPEC_CD_4,
        vri.SPEC_CD_5,
        vri.SPEC_CD_6,
        vri.SPEC_PCT_1,
        vri.SPEC_PCT_2,
        vri.SPEC_PCT_3,
        vri.SPEC_PCT_4,
        vri.SPEC_PCT_5,
        vri.SPEC_PCT_6,
        pem.PEM_PRED_CLASS,
        ST_Intersection(ST_MakeValid(pem.Shape), ST_MakeValid(vri.Shape)) AS Shape,
        ST_Area(vri.Shape) AS VRI_Area
      FROM V_VRI vri
      JOIN PEM pem
        ON ST_Intersects(pem.Shape, vri.Shape)
    );", tmp_intersect_raw))

  sanitize_geometry_duckdb(conn, tmp_intersect_raw, tmp_intersect_san, tolerance_m2 = 0)

  DBI::dbExecute(conn, sprintf(" 
    CREATE OR REPLACE TEMP TABLE %s AS (
      SELECT
        vri_rowid,
        ST_Union_Agg(ST_MakeValid(Shape)) AS pem_union
      FROM %s
      GROUP BY vri_rowid
    );", tmp_pem_union, tmp_intersect_raw))

  DBI::dbExecute(conn, sprintf(" 
    CREATE OR REPLACE TEMP TABLE %s AS (
      SELECT *
      FROM (
        SELECT
          vri.FEATURE_ID,
          vri.BCLCS_LV_1,
          vri.BCLCS_LV_2,
          vri.BCLCS_LV_3,
          vri.BCLCS_LV_4,
          vri.BCLCS_LV_5,
          vri.VRI_BEC_PHASE,
          vri.VRI_BEC_SUBZON,
          vri.VRI_BEC_VRT,
          vri.VRI_BEC_ZONE,
          vri.CR_CLOSURE,
          vri.COV_PCT_1,
          vri.HRVSTDT,
          vri.INVENTORY_STANDARD_CD,
          vri.LAND_CD_1,
          vri.LBL_VEGCOV,
          vri.PROJ_AGE_1,
          vri.VRI_SURVEY_YEAR,
          vri.SOIL_MOISTURE_REGIME_1,
          vri.SOIL_NUTRIENT_REGIME,
          vri.SPEC_CD_1,
          vri.SPEC_CD_2,
          vri.SPEC_CD_3,
          vri.SPEC_CD_4,
          vri.SPEC_CD_5,
          vri.SPEC_CD_6,
          vri.SPEC_PCT_1,
          vri.SPEC_PCT_2,
          vri.SPEC_PCT_3,
          vri.SPEC_PCT_4,
          vri.SPEC_PCT_5,
          vri.SPEC_PCT_6,
          CAST(NULL AS VARCHAR) AS PEM_PRED_CLASS,
          ST_CollectionExtract(
            ST_MakeValid(
              CASE
                WHEN pem.pem_union IS NULL THEN vri.Shape
                ELSE ST_Difference(ST_MakeValid(vri.Shape), pem.pem_union)
              END
            ),
            3
          ) AS Shape,
          ST_Area(vri.Shape) AS VRI_Area
        FROM V_VRI vri
        LEFT JOIN %s pem
          ON vri.rowid = pem.vri_rowid
      ) remainder
      WHERE NOT ST_IsEmpty(Shape) AND ST_Area(Shape) > 0
    );", tmp_remainder, tmp_pem_union))

  DBI::dbExecute(conn, sprintf(" 
    CREATE OR REPLACE TABLE VRI_AND_PEM AS (
      SELECT
        *,
        round(ST_Area(Shape) / 10000, 2) AS Area_Ha,
        ST_Area(Shape) AS Shape_Area
      FROM (
        SELECT
          FEATURE_ID,
          BCLCS_LV_1,
          BCLCS_LV_2,
          BCLCS_LV_3,
          BCLCS_LV_4,
          BCLCS_LV_5,
          VRI_BEC_PHASE,
          VRI_BEC_SUBZON,
          VRI_BEC_VRT,
          VRI_BEC_ZONE,
          CR_CLOSURE,
          COV_PCT_1,
          HRVSTDT,
          INVENTORY_STANDARD_CD,
          LAND_CD_1,
          LBL_VEGCOV,
          PROJ_AGE_1,
          VRI_SURVEY_YEAR,
          SOIL_MOISTURE_REGIME_1,
          SOIL_NUTRIENT_REGIME,
          SPEC_CD_1,
          SPEC_CD_2,
          SPEC_CD_3,
          SPEC_CD_4,
          SPEC_CD_5,
          SPEC_CD_6,
          SPEC_PCT_1,
          SPEC_PCT_2,
          SPEC_PCT_3,
          SPEC_PCT_4,
          SPEC_PCT_5,
          SPEC_PCT_6,
          PEM_PRED_CLASS,
          Shape,
          VRI_Area
        FROM %s
        UNION ALL
        SELECT
          FEATURE_ID,
          BCLCS_LV_1,
          BCLCS_LV_2,
          BCLCS_LV_3,
          BCLCS_LV_4,
          BCLCS_LV_5,
          VRI_BEC_PHASE,
          VRI_BEC_SUBZON,
          VRI_BEC_VRT,
          VRI_BEC_ZONE,
          CR_CLOSURE,
          COV_PCT_1,
          HRVSTDT,
          INVENTORY_STANDARD_CD,
          LAND_CD_1,
          LBL_VEGCOV,
          PROJ_AGE_1,
          VRI_SURVEY_YEAR,
          SOIL_MOISTURE_REGIME_1,
          SOIL_NUTRIENT_REGIME,
          SPEC_CD_1,
          SPEC_CD_2,
          SPEC_CD_3,
          SPEC_CD_4,
          SPEC_CD_5,
          SPEC_CD_6,
          SPEC_PCT_1,
          SPEC_PCT_2,
          SPEC_PCT_3,
          SPEC_PCT_4,
          SPEC_PCT_5,
          SPEC_PCT_6,
          PEM_PRED_CLASS,
          Shape,
          VRI_Area
        FROM %s
      ) vri_pem
    );", tmp_intersect_san, tmp_remainder))

  any_null_pem <- duckdb_any_null(conn, "VRI_AND_PEM", "PEM_PRED_CLASS")

  if (isTRUE(any_null_pem)) {
    logger::log_warn("Some VRI geometry is not covered by PEM. VRI_AND_PEM includes those remainder polygons with PEM_PRED_CLASS = NULL.")
  }


  any_non_forested_pem <- duckdb_any_value(conn, "VRI_AND_PEM", "PEM_PRED_CLASS", "non-forested")
  invisible("VRI_AND_PEM")
}


#' Apply PEM predicted class as BEUMC_S1 with BEM fallback for non-forested units
#'
#' When `PEM_PRED_CLASS` is present on `vri_bem_tbl` and is neither `NULL` nor
#' `'non-forested'`, sets `BEUMC_S1 = PEM_PRED_CLASS`, `SDEC_1 = 10`, and zeroes
#' out `SDEC_2` / `SDEC_3`. Polygons (or 25m terrain cell-groups) where
#' `PEM_PRED_CLASS IS NULL`, `LOWER(PEM_PRED_CLASS) = 'non-forested'`, or where
#' the BEM corrections identified a non-forested feature (e.g. lake, wetland,
#' river, glacier, cliff `CL`, rock, talus, anthropogenic) retain their BEM
#' assignment.
#'
#' @param conn A DuckDB connection.
#' @param vri_bem_tbl Character. Name of the VRI-BEM polygon or cell-group table in DuckDB.
#' @return Invisibly returns `vri_bem_tbl`.
#' @export
apply_pem_beu_duckdb <- function(conn, vri_bem_tbl = "VRIBEM") {
  stopifnot(DBI::dbIsValid(conn))
  cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl))$name
  if (!"PEM_PRED_CLASS" %in% cols) {
    return(invisible(vri_bem_tbl))
  }

  DBI::dbExecute(
    conn,
    sprintf(
      "UPDATE %s
       SET BEUMC_S1 = PEM_PRED_CLASS,
           SDEC_1   = 10,
           SDEC_2   = 0,
           SDEC_3   = 0,
           BEUMC_S2 = NULL,
           BEUMC_S3 = NULL
       WHERE PEM_PRED_CLASS IS NOT NULL
         AND TRIM(PEM_PRED_CLASS) != ''
         AND LOWER(TRIM(PEM_PRED_CLASS)) != 'non-forested'
         AND (BEUMC_S1 IS NULL OR BEUMC_S1 NOT IN (
           'LL', 'LS', 'OW', 'RE', 'RI', 'WL', 'BB', 'CL',
           'GB', 'GL', 'GP', 'MI', 'RO', 'TA', 'TC', 'TR', 'UV', 'UR', 'AP', 'BU'
         ));",
      vri_bem_tbl
    )
  )
  invisible(vri_bem_tbl)
}
