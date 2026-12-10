# Internal helper ─────────────────────────────────────────────────────────────
# Returns SQL expressions for pixel-level 2026 terrain variables
# (ELEV_BAND, ASPECT_CAT, SLOPE_CAT, ABOVE_ELEV_THOLD, SLOPE_MOD, MEAN_SLOPE,
# and optional river-buffered SITE_M3A) derived from `terrain_bin` (0..371).
#
# Bit-packing layout produced by merge_elevation_duckdb():
#   terrain_bin = (sa_cls * 6 + elev_cls) * 2 + river_bit
#   river_bit   = terrain_bin % 2                        (0 = outside, 1 = inside river buffer)
#   te          = CAST(FLOOR(terrain_bin / 2) AS INTEGER) (0..185)
#   elev_cls    = te % 6                                  (elev_band * 2 + above_bit)
#   above_bit   = elev_cls % 2                            (0 = N, 1 = Y)
#   elev_band   = CAST(FLOOR(elev_cls / 2) AS INTEGER)    (0 = 0-1200, 1 = 1201-1500, 2 = 1501+)
#   sa_cls      = CAST(FLOOR(te / 6) AS INTEGER)          (0 = Flat, 1..30 = (slope_cls-1)*5 + asp_cls + 1)
#   slope_cls   = 0 (<10), 1 (10-25), 2 (25-35), 3 (35-40), 4 (40-60), 5 (60-100), 6 (>100)
#   asp_cls     = 0 (North/cool), 1 (East/cool), 2 (South/warm), 3 (West/warm), 4 (West/cool)
.rrm_terrain_bin_exprs <- function(v_alias = "v",
                                   tc_alias = "tc",
                                   n_deciles = 3L,
                                   has_river_buffer_col = FALSE) {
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

  river_bit_expr <- sprintf("(%s.terrain_bin %% 2)", tc_alias)
  te_expr        <- sprintf("CAST(FLOOR(%s.terrain_bin / 2) AS INTEGER)", tc_alias)
  elev_cls_expr  <- sprintf("((%s) %% 6)", te_expr)
  elev_band_int  <- sprintf("CAST(FLOOR((%s) / 2) AS INTEGER)", elev_cls_expr)
  sa_cls_expr    <- sprintf("CAST(FLOOR((%s) / 6) AS INTEGER)", te_expr)
  slope_cls_expr <- sprintf(
    "(CASE WHEN (%1$s) = 0 THEN 0 ELSE CAST(FLOOR(((%1$s) - 1) / 5) AS INTEGER) + 1 END)",
    sa_cls_expr
  )
  asp_cls_expr <- sprintf(
    "(CASE WHEN (%1$s) = 0 THEN -1 ELSE (((%1$s) - 1) %% 5) END)",
    sa_cls_expr
  )

  above_expr <- sprintf(
    "CASE WHEN ((%s) %% 2) = 1 THEN 'Y' ELSE 'N' END",
    elev_cls_expr
  )

  elev_band_expr <- sprintf(
    "CASE (%s) WHEN 0 THEN '0-1200' WHEN 1 THEN '1201-1500' WHEN 2 THEN '1501+' ELSE NULL END",
    elev_band_int
  )

  slope_cat_expr <- sprintf(
    "CASE (%s) WHEN 0 THEN 'Flat' WHEN 1 THEN 'VL' WHEN 2 THEN 'VL' WHEN 3 THEN 'VL' WHEN 4 THEN 'L' WHEN 5 THEN 'M' WHEN 6 THEN 'H-VH' ELSE NULL END",
    slope_cls_expr
  )

  aspect_cat_expr <- sprintf(
    "CASE (%s) WHEN -1 THEN 'Flat' WHEN 0 THEN 'North' WHEN 1 THEN 'East' WHEN 2 THEN 'South' WHEN 3 THEN 'West' WHEN 4 THEN 'West' ELSE NULL END",
    asp_cls_expr
  )

  mean_slope_expr <- sprintf(
    "CASE (%s) WHEN 0 THEN 5.0 WHEN 1 THEN 17.5 WHEN 2 THEN 30.0 WHEN 3 THEN 37.5 WHEN 4 THEN 50.0 WHEN 5 THEN 80.0 WHEN 6 THEN 110.0 ELSE NULL END",
    slope_cls_expr
  )

  slope_mod_expr <- sprintf(
    "CASE
       WHEN %s THEN NULL
       WHEN (%s) = 0 THEN NULL
       WHEN (%s) = 1 THEN 'j'
       WHEN (%s) = 2 AND %s.BGC_ZONE IN ('CWH','MH') THEN 'j'
       WHEN (%s) IN (2, 3, 4, 5) AND (%s) IN (0, 1, 4) THEN 'k'
       WHEN (%s) IN (2, 3, 4, 5) AND (%s) IN (2, 3) THEN 'w'
       WHEN (%s) = 6 AND (%s) IN (0, 1, 4) THEN 'q'
       WHEN (%s) = 6 AND (%s) IN (2, 3) THEN 'z'
       ELSE NULL
     END",
    water_cond,
    slope_cls_expr,
    slope_cls_expr,
    slope_cls_expr, v_alias,
    slope_cls_expr, asp_cls_expr,
    slope_cls_expr, asp_cls_expr,
    slope_cls_expr, asp_cls_expr,
    slope_cls_expr, asp_cls_expr
  )

  site_m3a_expr <- if (isTRUE(has_river_buffer_col)) {
    sprintf(
      "CASE WHEN COALESCE(%s.use_river_buffer, FALSE) THEN (CASE WHEN %s = 1 THEN 'a' ELSE NULL END) ELSE %s.SITE_M3A END",
      tc_alias, river_bit_expr, v_alias
    )
  } else {
    sprintf("%s.SITE_M3A", v_alias)
  }

  list(
    above_elev_expr = above_expr,
    elev_band_expr  = elev_band_expr,
    slope_cat_expr  = slope_cat_expr,
    aspect_cat_expr = aspect_cat_expr,
    mean_slope_expr = mean_slope_expr,
    slope_mod_expr  = slope_mod_expr,
    site_m3a_expr   = site_m3a_expr,
    in_river_expr   = sprintf("(%s = 1)", river_bit_expr)
  )
}


# Internal helper ─────────────────────────────────────────────────────────────
# Builds the UNION ALL body for the moose/bear variants (2026 schema:
# SLOPE_CAT, ASPECT_CAT, ELEV_BAND replace SLOPE_MOD and ABOVE_ELEV_THOLD).
# Each decile contributes one "actual" row (real area) plus 11 projections
# (area = 0) covering the full age-class range.
.rrm_union_sql <- function(v,
                           n_deciles = 3L,
                           has_crown_i = TRUE,
                           terrain_counts_tbl = NULL,
                           poly_id_col = "poly_id",
                           has_river_buffer_col = FALSE,
                           is_cell_groups_tbl = FALSE) {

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
    tb <- .rrm_terrain_bin_exprs(
      "v", "tc",
      n_deciles = n_deciles,
      has_river_buffer_col = has_river_buffer_col
    )
    slope_cat_sel  <- sprintf("%s AS SLOPE_CAT", tb$slope_cat_expr)
    aspect_cat_sel <- sprintf("%s AS ASPECT_CAT", tb$aspect_cat_expr)
    elev_band_sel  <- sprintf("%s AS ELEV_BAND", tb$elev_band_expr)
    site_m3a_sel   <- sprintf("%s AS SITE_M3A", tb$site_m3a_expr)
    from_sql       <- sprintf("%s v JOIN %s tc ON v.%s = tc.poly_id", v, terrain_counts_tbl, poly_id_col)
    base_area      <- "CAST(tc.n_pixels AS DOUBLE) * CAST(tc.cell_area_m2 AS DOUBLE)"
  } else {
    slope_cat_sel  <- "v.SLOPE_CAT AS SLOPE_CAT"
    aspect_cat_sel <- "v.ASPECT_CAT AS ASPECT_CAT"
    elev_band_sel  <- "v.ELEV_BAND AS ELEV_BAND"
    site_m3a_sel   <- "v.SITE_M3A AS SITE_M3A"
    from_sql       <- sprintf("%s v", v)
    base_area      <- if (isTRUE(is_cell_groups_tbl)) {
      "CAST(v.n_pixels AS DOUBLE) * CAST(v.cell_area_m2 AS DOUBLE)"
    } else {
      "ST_Area(v.Shape)"
    }
  }

  one_part <- function(i, strct_col, stand_col, area_expr, proj_val) {
    crown_col <- if (has_crown_i) sprintf("v.CROWN_ALL_%d", i) else "v.CROWN_ALL"
    sprintf(
      "SELECT v.ECO_SEC, v.BGC_ZONE, v.BGC_SUBZON, v.BGC_VRT, v.BGC_PHASE,
              v.BEUMC_S%d AS BEUMC, %s, %s, %s, v.SNOW_CODE,
              %s, %s AS CROWN_ALL,
              v.%s AS STRCT, v.%s AS STAND, v.FORESTED_%d AS FORESTED,
              CAST(%s AS DOUBLE) AS area_sum, %s AS projection
       FROM %s
       WHERE v.SDEC_%d > 0 AND v.BEUMC_S%d IS NOT NULL AND v.FORESTED_%d IS NOT NULL",
      i, slope_cat_sel, aspect_cat_sel, site_m3a_sel,
      elev_band_sel, crown_col,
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
  is_cell_groups_tbl <- all(c("N_PIXELS", "CELL_AREA_M2") %in% cols) && !"SHAPE" %in% cols

  has_river_buffer_col <- FALSE
  if (!is.null(terrain_counts_tbl) && nzchar(terrain_counts_tbl)) {
    tc_cols <- tolower(DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", terrain_counts_tbl))$name)
    has_river_buffer_col <- "use_river_buffer" %in% tc_cols
  }

  union_sql <- .rrm_union_sql(
    v,
    n_deciles = n_deciles,
    has_crown_i = has_crown_i,
    terrain_counts_tbl = terrain_counts_tbl,
    poly_id_col = poly_id_col,
    has_river_buffer_col = has_river_buffer_col,
    is_cell_groups_tbl = is_cell_groups_tbl
  )

  # Group-by key columns (2026 schema matching upstream/June_2026_updates)
  gc_fixed <- c("ECO_SEC", "BGC_ZONE", "BGC_SUBZON", "BGC_VRT", "BGC_PHASE",
                "BEUMC", "SLOPE_CAT", "ASPECT_CAT", "SITE_M3A",
                "SNOW_CODE", "ELEV_BAND", "CROWN_ALL")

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
#' Replicates \code{create_RRM_ecosystem()} (2026 schema) entirely inside DuckDB,
#' returning a \code{data.frame} with one row per unique ecosystem combination.
#'
#' @param conn A DuckDB connection with the spatial extension loaded.
#' @param vri_bem_tbl Character. Name of the VRI-BEM polygon or cell-group table.
#'   Must contain decile fields (\code{SDEC_1–3}, \code{BEUMC_S1–3},
#'   \code{FORESTED_1–3}, \code{CROWN_ALL_1–3}, \code{STRCT_S1–3},
#'   \code{STAND_A1–3}), projected age-class columns (\code{STS_i_Age_*},
#'   \code{STAND_i_Age_*} for \code{i} in 1–3), and grouping columns
#'   (\code{ECO_SEC}, \code{BGC_ZONE}, \code{BGC_SUBZON}, \code{BGC_VRT},
#'   \code{BGC_PHASE}, \code{SLOPE_CAT}, \code{ASPECT_CAT}, \code{SITE_M3A},
#'   \code{SNOW_CODE}, \code{ELEV_BAND}).
#' @param n_deciles Optional integer (`1` or `3`). Auto-detected when `NULL`.
#' @param terrain_counts_tbl Optional character name of a DuckDB cell-group
#'   terrain table (`POLY_TERRAIN_COUNTS`) produced by
#'   \code{merge_elevation_duckdb()}. When supplied, `SLOPE_CAT`, `ASPECT_CAT`,
#'   `ELEV_BAND`, river-buffered `SITE_M3A`, and `Hectares` are evaluated at
#'   exact 25m raster pixel resolution. When `vri_bem_tbl` is already an expanded
#'   cell-group table (from [expand_vribem_to_terrain_cells_duckdb()]), pass
#'   `terrain_counts_tbl = NULL` so post-rule cell-group BEUMCs and exact pixel
#'   areas (`n_pixels * cell_area_m2`) are used directly.
#' @param poly_id_col Character column in `vri_bem_tbl` linking to
#'   `terrain_counts_tbl$poly_id` (default `"poly_id"`).
#' @return A \code{data.frame} with columns \code{ECO_SEC}, \code{BGC_ZONE},
#'   \code{BGC_SUBZON}, \code{BGC_VRT}, \code{BGC_PHASE}, \code{BEUMC},
#'   \code{SLOPE_CAT}, \code{ASPECT_CAT}, \code{SITE_M3A}, \code{SNOW_CODE},
#'   \code{ELEV_BAND}, \code{CROWN_ALL}, \code{STRCT}, \code{STAND},
#'   \code{FORESTED}, \code{Hectares}.
#' @details
#' For each decile 1–3, one "actual" row (real area weighted by \code{SDEC_i})
#' and 11 projected age-class rows (area = 0) are generated. A \code{STAND}
#' correction is applied before aggregation: projected rows where \code{STAND}
#' is \code{"B"}, \code{"C"}, or \code{"M"} and \code{STRCT} is not in
#' \code{("4","5","6","7")} have \code{STAND} set to \code{NULL}.
#' @export
create_RRM_ecosystem_duckdb <- function(conn,
                                        vri_bem_tbl,
                                        n_deciles = NULL,
                                        terrain_counts_tbl = NULL,
                                        poly_id_col = "poly_id") {
  .rrm_eco_query(
    conn,
    vri_bem_tbl,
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
#' Replicates \code{create_RRM_ecosystem_bear()} (2026 schema) entirely inside
#' DuckDB using \code{SLOPE_CAT}, \code{ASPECT_CAT}, and \code{ELEV_BAND}.
#'
#' @inheritParams create_RRM_ecosystem_duckdb
#' @return See \code{\link{create_RRM_ecosystem_duckdb}}.
#' @export
create_RRM_ecosystem_bear_duckdb <- function(conn,
                                             vri_bem_tbl,
                                             n_deciles = NULL,
                                             terrain_counts_tbl = NULL,
                                             poly_id_col = "poly_id") {
  .rrm_eco_query(
    conn,
    vri_bem_tbl,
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
