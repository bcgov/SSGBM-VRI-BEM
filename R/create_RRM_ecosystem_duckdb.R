# Internal helper ─────────────────────────────────────────────────────────────
# Returns SQL expressions for pixel-level ABOVE_ELEV_THOLD and SLOPE_MOD
# derived from a cell-group table alias `tc` (with column `terrain_bin` 0..15)
# and polygon table alias `v`.
.rrm_terrain_bin_exprs <- function(v_alias = "v", tc_alias = "tc", n_deciles = 3L) {
  no_slope_mod_MC <- paste0(
    "'",
    paste(
      c("LL", "LS", "LA", "La", "OW", "Pd", "PD", "RE", "RI", "Ri", "Wa", "WE", "Wm", "Ww", "Ws", "WL"),
      collapse = "','"
    ),
    "'"
  )
  water_cond <- paste(
    sprintf("%s.BEUMC_S%d IN (%s)", v_alias, seq_len(n_deciles), no_slope_mod_MC),
    collapse = " OR "
  )
  above_expr <- sprintf(
    "CASE WHEN (%s.terrain_bin %% 2) = 1 THEN 'Y' ELSE 'N' END",
    tc_alias
  )
  cls_expr <- sprintf("CAST(%s.terrain_bin / 2 AS INTEGER)", tc_alias)
  slope_expr <- sprintf(
    "CASE
       WHEN %s THEN NULL
       WHEN (%s) = 0 THEN NULL
       WHEN (%s) = 1 THEN 'j'
       WHEN (%s) IN (2, 3) AND %s.BGC_ZONE IN ('CWH','MH') THEN 'j'
       WHEN (%s) = 2 THEN 'k'
       WHEN (%s) = 3 THEN 'w'
       WHEN (%s) = 4 THEN 'k'
       WHEN (%s) = 5 THEN 'w'
       WHEN (%s) = 6 THEN 'q'
       WHEN (%s) = 7 THEN 'z'
       ELSE NULL
     END",
    water_cond,
    cls_expr,
    cls_expr,
    cls_expr, v_alias,
    cls_expr,
    cls_expr,
    cls_expr,
    cls_expr,
    cls_expr,
    cls_expr
  )
  list(above_elev_expr = above_expr, slope_mod_expr = slope_expr)
}


# Internal helper ─────────────────────────────────────────────────────────────
# Builds the UNION ALL body for the moose/bear variants.
# Each decile contributes one "actual" row (real area) plus 11 projections
# (area = 0) covering the full age-class range.
.rrm_union_sql <- function(v,
                           salmon = FALSE,
                           n_deciles = 3L,
                           has_crown_i = TRUE,
                           terrain_counts_tbl = NULL,
                           poly_id_col = "poly_id") {

  sal_sel <- if (salmon) "v.Salmon AS Salmon, " else ""

  # 11 (STRCT template, STAND template) pairs; %d → decile index
  proj_pairs <- list(
    list("STS_%d_Age_0_3",    "STAND_%d_Age_0_15"),
    list("STS_%d_Age_4_10",   "STAND_%d_Age_0_15"),
    list("STS_%d_Age_11_30",  "STAND_%d_Age_0_15"),
    list("STS_%d_Age_11_30",  "STAND_%d_Age_16_30"),
    list("STS_%d_Age_31_40",  "STAND_%d_Age_31_50"),
    list("STS_%d_Age_41_60",  "STAND_%d_Age_31_50"),
    list("STS_%d_Age_41_60",  "STAND_%d_Age_51_80"),
    list("STS_%d_Age_61_80",  "STAND_%d_Age_51_80"),
    list("STS_%d_Age_81_139", "STAND_%d_Age_gt_80"),
    list("STS_%d_Age_140_249","STAND_%d_Age_gt_80"),
    list("STS_%d_Age_gt_249", "STAND_%d_Age_gt_80")
  )

  use_tc <- !is.null(terrain_counts_tbl) && nzchar(terrain_counts_tbl)
  if (use_tc) {
    tb <- .rrm_terrain_bin_exprs("v", "tc", n_deciles = n_deciles)
    slope_sel <- sprintf("%s AS SLOPE_MOD", tb$slope_mod_expr)
    above_sel <- sprintf("%s AS ABOVE_ELEV_THOLD", tb$above_elev_expr)
    from_sql  <- sprintf("%s v JOIN %s tc ON v.%s = tc.poly_id", v, terrain_counts_tbl, poly_id_col)
    base_area <- "CAST(tc.n_pixels AS DOUBLE) * CAST(tc.cell_area_m2 AS DOUBLE)"
  } else {
    slope_sel <- "v.SLOPE_MOD AS SLOPE_MOD"
    above_sel <- "v.ABOVE_ELEV_THOLD AS ABOVE_ELEV_THOLD"
    from_sql  <- sprintf("%s v", v)
    base_area <- "ST_Area(v.Shape)"
  }

  one_part <- function(i, strct_col, stand_col, area_expr, proj_val) {
    crown_col <- if (has_crown_i) sprintf("v.CROWN_ALL_%d", i) else "v.CROWN_ALL"
    sprintf(
      "SELECT v.ECO_SEC, v.BGC_ZONE, v.BGC_SUBZON, v.BGC_VRT, v.BGC_PHASE,
              v.BEUMC_S%d AS BEUMC, %s, v.SITE_M3A, %sv.SNOW_CODE,
              %s, %s AS CROWN_ALL,
              v.%s AS STRCT, v.%s AS STAND, v.FORESTED_%d AS FORESTED,
              CAST(%s AS DOUBLE) AS area_sum, %s AS projection
       FROM %s
       WHERE v.SDEC_%d > 0 AND v.BEUMC_S%d IS NOT NULL AND v.FORESTED_%d IS NOT NULL",
      i, slope_sel, sal_sel,
      above_sel, crown_col,
      strct_col, stand_col, i,
      area_expr, proj_val,
      from_sql, i, i, i
    )
  }

  parts <- character(0L)
  for (i in seq_len(n_deciles)) {
    dec_area_expr <- if (n_deciles == 1L) {
      base_area
    } else {
      sprintf("(%s) * CAST(v.SDEC_%d AS DOUBLE) / 10.0", base_area, i)
    }
    # Actual decile row (real area)
    parts <- c(parts, one_part(
      i, sprintf("STRCT_S%d", i), sprintf("STAND_A%d", i),
      dec_area_expr,
      "FALSE"
    ))
    # 11 projected age-class rows (area = 0)
    for (pp in proj_pairs) {
      parts <- c(parts, one_part(
        i, sprintf(pp[[1]], i), sprintf(pp[[2]], i), "0.0", "TRUE"
      ))
    }
  }

  paste(parts, collapse = "\nUNION ALL\n")
}


# Internal helper ─────────────────────────────────────────────────────────────
# Executes the full moose / bear query and returns a data.frame.
.rrm_eco_query <- function(conn,
                           v,
                           salmon = FALSE,
                           n_deciles = NULL,
                           terrain_counts_tbl = NULL,
                           poly_id_col = "poly_id") {
  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(v), nchar(v) > 0L)

  cols <- toupper(DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", v))$name)
  if (is.null(n_deciles)) {
    n_deciles <- if (all(c("BEUMC_S2", "SDEC_2") %in% cols)) 3L else 1L
  }
  n_deciles <- as.integer(n_deciles)
  has_crown_i <- "CROWN_ALL_1" %in% cols

  union_sql <- .rrm_union_sql(
    v,
    salmon = salmon,
    n_deciles = n_deciles,
    has_crown_i = has_crown_i,
    terrain_counts_tbl = terrain_counts_tbl,
    poly_id_col = poly_id_col
  )

  # Group-by key columns (ordered to match the R source)
  gc_fixed <- c("ECO_SEC", "BGC_ZONE", "BGC_SUBZON", "BGC_VRT", "BGC_PHASE",
                "BEUMC", "SLOPE_MOD", "SITE_M3A")
  if (salmon) gc_fixed <- c(gc_fixed, "Salmon")
  gc_fixed <- c(gc_fixed, "SNOW_CODE", "ABOVE_ELEV_THOLD", "CROWN_ALL")

  gc_all      <- c(gc_fixed, "STRCT", "STAND", "FORESTED")
  gc_no_stand <- c(gc_fixed, "STRCT", "FORESTED")

  gc_all_str      <- paste(gc_all, collapse = ", ")
  gc_no_stand_str <- paste(gc_no_stand, collapse = ", ")

  inner_sel <- paste(
    c(gc_no_stand_str,
      "CASE WHEN projection AND STAND IN ('B','C','M')
                  AND STRCT NOT IN ('4','5','6','7')
             THEN NULL ELSE STAND END AS STAND",
      "area_sum"),
    collapse = ",\n             "
  )

  sql <- sprintf(
    "SELECT %s, SUM(area_sum) / 10000.0 AS Hectares
     FROM (
       SELECT %s
       FROM ( %s ) AS raw
     ) AS corrected
     GROUP BY %s",
    gc_all_str, inner_sel, union_sql, gc_all_str
  )

  DBI::dbGetQuery(conn, sql)
}


# ── Exported functions ────────────────────────────────────────────────────────

#' Create RRM ecosystem summary for moose inside DuckDB
#'
#' Replicates \code{create_RRM_ecosystem()} entirely inside DuckDB, returning a
#' \code{data.frame} with one row per unique ecosystem combination.
#'
#' @param conn A DuckDB connection with the spatial extension loaded.
#' @param vri_bem_tbl Character. Name of the VRI-BEM table. Must contain a
#'   \code{Shape} geometry column, decile fields (\code{SDEC_1–3},
#'   \code{BEUMC_S1–3}, \code{FORESTED_1–3}, \code{CROWN_ALL_1–3},
#'   \code{STRCT_S1–3}, \code{STAND_A1–3}), projected age-class columns
#'   (\code{STS_i_Age_*}, \code{STAND_i_Age_*} for \code{i} in 1–3), and
#'   grouping columns (\code{ECO_SEC}, \code{BGC_ZONE}, \code{BGC_SUBZON},
#'   \code{BGC_VRT}, \code{BGC_PHASE}, \code{SLOPE_MOD}, \code{SITE_M3A},
#'   \code{SNOW_CODE}, \code{ABOVE_ELEV_THOLD}).
#' @param n_deciles Optional integer (`1` or `3`). Auto-detected when `NULL`.
#' @param terrain_counts_tbl Optional character name of a DuckDB cell-group
#'   terrain table (`POLY_TERRAIN_COUNTS`) produced by
#'   \code{merge_elevation_duckdb()}. When supplied, `SLOPE_MOD`,
#'   `ABOVE_ELEV_THOLD`, and `Hectares` are evaluated at exact 25m raster pixel
#'   resolution.
#' @param poly_id_col Character column in `vri_bem_tbl` linking to
#'   `terrain_counts_tbl$poly_id` (default `"poly_id"`).
#' @return A \code{data.frame} with columns \code{ECO_SEC}, \code{BGC_ZONE},
#'   \code{BGC_SUBZON}, \code{BGC_VRT}, \code{BGC_PHASE}, \code{BEUMC},
#'   \code{SLOPE_MOD}, \code{SITE_M3A}, \code{SNOW_CODE},
#'   \code{ABOVE_ELEV_THOLD}, \code{CROWN_ALL}, \code{STRCT}, \code{STAND},
#'   \code{FORESTED}, \code{Hectares}.
#' @details
#' For each decile 1–3, one "actual" row (real polygon area weighted by
#' \code{SDEC_i}) and 11 projected age-class rows (area = 0) are generated.
#' A \code{STAND} correction is applied before aggregation: projected rows
#' where \code{STAND} is \code{"B"}, \code{"C"}, or \code{"M"} and \code{STRCT}
#' is not in \code{("4","5","6","7")} have \code{STAND} set to \code{NULL}.
#' @export
create_RRM_ecosystem_duckdb <- function(conn,
                                        vri_bem_tbl,
                                        n_deciles = NULL,
                                        terrain_counts_tbl = NULL,
                                        poly_id_col = "poly_id") {
  .rrm_eco_query(
    conn,
    vri_bem_tbl,
    salmon = FALSE,
    n_deciles = n_deciles,
    terrain_counts_tbl = terrain_counts_tbl,
    poly_id_col = poly_id_col
  )
}


#' Create RRM ecosystem summary for moose inside DuckDB
#'
#' Thin wrapper around \code{create_RRM_ecosystem_duckdb()}.
#'
#' @inheritParams create_RRM_ecosystem_duckdb
#' @return See \code{\link{create_RRM_ecosystem_duckdb}}.
#' @export
create_RRM_ecosystem_moose_duckdb <- function(conn,
                                              vri_bem_tbl,
                                              n_deciles = NULL,
                                              terrain_counts_tbl = NULL,
                                              poly_id_col = "poly_id") {
  create_RRM_ecosystem_duckdb(
    conn = conn,
    vri_bem_tbl = vri_bem_tbl,
    n_deciles = n_deciles,
    terrain_counts_tbl = terrain_counts_tbl,
    poly_id_col = poly_id_col
  )
}


#' Create RRM ecosystem summary for bear inside DuckDB
#'
#' Replicates \code{create_RRM_ecosystem_bear()} entirely inside DuckDB.
#' Identical to \code{create_RRM_ecosystem_duckdb()} but includes \code{Salmon}
#' as an additional group-by key.
#'
#' @inheritParams create_RRM_ecosystem_duckdb
#' @return A \code{data.frame} like \code{\link{create_RRM_ecosystem_duckdb}}
#'   with an additional \code{Salmon} column.
#' @export
create_RRM_ecosystem_bear_duckdb <- function(conn,
                                             vri_bem_tbl,
                                             n_deciles = NULL,
                                             terrain_counts_tbl = NULL,
                                             poly_id_col = "poly_id") {
  .rrm_eco_query(
    conn,
    vri_bem_tbl,
    salmon = TRUE,
    n_deciles = n_deciles,
    terrain_counts_tbl = terrain_counts_tbl,
    poly_id_col = poly_id_col
  )
}


#' Create RRM ecosystem summary for huckleberry inside DuckDB
#'
#' Replicates \code{create_RRM_ecosystem_huckleberry()} entirely inside DuckDB.
#' Only actual (non-projected) ecosystems are included, and the group-by keys
#' differ from the moose/bear variants.
#' 
#' The table must additionally contain \code{HUCK_ASP} and
#'   \code{HUCK_ELEV_Thold} columns.
#'
#' @inheritParams create_RRM_ecosystem_duckdb
#' @return A \code{data.frame} with columns \code{ECO_SEC}, \code{BGC_ZONE},
#'   \code{BGC_SUBZON}, \code{BGC_VRT}, \code{BGC_PHASE}, \code{HUCK_ASP},
#'   \code{HUCK_ELEV_Thold}, \code{CROWN_ALL}, \code{STRCT}, \code{STAND},
#'   \code{FORESTED}, \code{Hectares}.
#' @export
create_RRM_ecosystem_huckleberry_duckdb <- function(conn, vri_bem_tbl, n_deciles = NULL) {
  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(vri_bem_tbl), nchar(vri_bem_tbl) > 0L)

  v <- vri_bem_tbl
  cols <- toupper(DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", v))$name)
  if (is.null(n_deciles)) {
    n_deciles <- if (all(c("BEUMC_S2", "SDEC_2") %in% cols)) 3L else 1L
  }
  n_deciles <- as.integer(n_deciles)
  has_crown_i <- "CROWN_ALL_1" %in% cols

  gc <- c("ECO_SEC", "BGC_ZONE", "BGC_SUBZON", "BGC_VRT", "BGC_PHASE",
          "HUCK_ASP", "HUCK_ELEV_Thold", "CROWN_ALL", "STRCT", "STAND",
          "FORESTED")
  gc_str <- paste(gc, collapse = ", ")

  part <- function(i) {
    crown_col <- if (has_crown_i) sprintf("CROWN_ALL_%d", i) else "CROWN_ALL"
    area_expr <- if (n_deciles == 1L) "ST_Area(Shape)" else sprintf("ST_Area(Shape) * CAST(SDEC_%d AS DOUBLE) / 10.0", i)
    sprintf(
      "SELECT ECO_SEC, BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE,
              HUCK_ASP, HUCK_ELEV_Thold,
              %s AS CROWN_ALL,
              STRCT_S%d AS STRCT, STAND_A%d AS STAND,
              FORESTED_%d AS FORESTED,
              %s AS area_sum
       FROM %s
       WHERE SDEC_%d > 0 AND BEUMC_S%d IS NOT NULL AND FORESTED_%d IS NOT NULL",
      crown_col, i, i, i, area_expr,
      v, i, i, i
    )
  }

  union_sql <- paste(sapply(seq_len(n_deciles), part), collapse = "\nUNION ALL\n")

  sql <- sprintf(
    "SELECT %s, SUM(area_sum) / 10000.0 AS Hectares
     FROM ( %s ) AS raw
     GROUP BY %s",
    gc_str, union_sql, gc_str
  )

  DBI::dbGetQuery(conn, sql)
}
