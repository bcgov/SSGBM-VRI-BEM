#' Compute forest age class variables inside DuckDB (in-place)
#'
#' @param conn A DuckDB connection.
#' @param vri_bem_tbl Character. Name of the VRI-BEM table to modify in-place.
#' @param most_recent_harvest_year Integer or character. Either an integer
#'   harvest year used to override \code{PROJ_AGE_1} from \code{MRSRD_Y}
#'   (default: current calendar year via
#'   \code{as.integer(format(Sys.Date(), "\%Y"))}), or a character string
#'   naming a CCB table in \code{conn} from which \code{MAX(harvest_year_col)}
#'   is queried.
#' @param harvest_year_col Character. Column name in the CCB table when
#'   \code{most_recent_harvest_year} is a table name (default:
#'   \code{"HARVEST_START_YEAR_CALENDAR"}).
#' @return Invisibly returns \code{vri_bem_tbl}.
#' @details
#' The function modifies \code{vri_bem_tbl} **in-place** by:
#' \enumerate{
#'   \item Adding columns \code{VRI_AGE_CL_STS} and \code{VRI_AGE_CL_STD}
#'         (idempotent — no-op when they already exist).
#'   \item If \code{MRSRD_Y} is present in \code{vri_bem_tbl}, updating
#'         \code{PROJ_AGE_1 = most_recent_harvest_year - MRSRD_Y} for rows
#'         where \code{MRSRD_Y} is not \code{NULL}.
#'   \item Computing \code{VRI_AGE_CL_STS} and \code{VRI_AGE_CL_STD} via
#'         \code{CASE WHEN} logic matching \code{calc_forest_age_class()}.
#' }
#'
#'
#' Age-class breakpoints:
#'
#' | PROJ_AGE_1 | VRI_AGE_CL_STS | VRI_AGE_CL_STD |
#' |:----------:|---------------:|---------------:|
#' | < 0        |  -1            |  -1            |
#' | 0–3        |   2            |  15            |
#' | 4–10       |   7            |  15            |
#' | 11–15      |  20            |  15            |
#' | 16–30      |  20            |  30            |
#' | 31–40      |  35            |  50            |
#' | 41–50      |  50            |  50            |
#' | 51–60      |  50            |  80            |
#' | 61–80      |  70            |  80            |
#' | 81–140     | 125            |9999            |
#' | 141–249    | 195            |9999            |
#' | > 249      | 301            |9999            |
#' | NULL       |  -1            |  -1            |
#'
#' @export
calc_forest_age_class_duckdb <- function(conn,
                                         vri_bem_tbl,
                                         most_recent_harvest_year = as.integer(format(Sys.Date(), "%Y")),
                                         harvest_year_col = "HARVEST_START_YEAR_CALENDAR") {

  stopifnot(DBI::dbIsValid(conn))
  stopifnot(is.character(vri_bem_tbl), nchar(vri_bem_tbl) > 0L)

  if (is.character(most_recent_harvest_year) && length(most_recent_harvest_year) == 1L) {
    ccb_tbl <- most_recent_harvest_year
    mrhy_df <- DBI::dbGetQuery(
      conn,
      sprintf("SELECT CAST(MAX(%s) AS INTEGER) AS max_yr FROM %s", harvest_year_col, ccb_tbl)
    )
    mrhy <- as.integer(mrhy_df$max_yr[1L])
    if (is.na(mrhy)) {
      mrhy <- as.integer(format(Sys.Date(), "%Y"))
    }
  } else {
    mrhy <- as.integer(most_recent_harvest_year)
    stopifnot(is.integer(mrhy), length(mrhy) == 1L, !is.na(mrhy))
  }

  # ── 1. Add output columns (no-op if they already exist) ─────────────────
  DBI::dbExecute(conn, sprintf(
    "ALTER TABLE %s ADD COLUMN IF NOT EXISTS VRI_AGE_CL_STS DOUBLE",
    vri_bem_tbl
  ))
  DBI::dbExecute(conn, sprintf(
    "ALTER TABLE %s ADD COLUMN IF NOT EXISTS VRI_AGE_CL_STD DOUBLE",
    vri_bem_tbl
  ))

  # ── 2. Override PROJ_AGE_1 from SIFA / MRSRD_Y (matching calc_forest_age_class) ──
  existing_cols <- toupper(DBI::dbGetQuery(
    conn, sprintf("PRAGMA table_info('%s')", vri_bem_tbl)
  )$name)

  if ("MRSRD_Y" %in% existing_cols) {
    if ("SIFA" %in% existing_cols) {
      DBI::dbExecute(conn, sprintf(
        "UPDATE %s
           SET PROJ_AGE_1 = CASE
             WHEN MRSRD_Y IS NULL THEN TRY_CAST(PROJ_AGE_1 AS DOUBLE)
             WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) IS NULL AND SIFA IS NOT NULL THEN TRY_CAST(SIFA AS DOUBLE)
             WHEN SIFA IS NOT NULL AND TRY_CAST(SIFA AS DOUBLE) < TRY_CAST(PROJ_AGE_1 AS DOUBLE) THEN TRY_CAST(SIFA AS DOUBLE)
             WHEN SIFA IS NOT NULL AND TRY_CAST(SIFA AS DOUBLE) >= TRY_CAST(PROJ_AGE_1 AS DOUBLE) THEN TRY_CAST(PROJ_AGE_1 AS DOUBLE)
             ELSE %s - TRY_CAST(MRSRD_Y AS DOUBLE)
           END
         WHERE MRSRD_Y IS NOT NULL",
        vri_bem_tbl, mrhy
      ))
    } else {
      DBI::dbExecute(conn, sprintf(
        "UPDATE %s
           SET PROJ_AGE_1 = %s - TRY_CAST(MRSRD_Y AS DOUBLE)
         WHERE MRSRD_Y IS NOT NULL",
        vri_bem_tbl, mrhy
      ))
    }
  }

  # ── 3. Compute VRI_AGE_CL_STS ────────────────────────────────────────────
  DBI::dbExecute(conn, sprintf(
    "UPDATE %s SET VRI_AGE_CL_STS = CASE
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <   0 THEN   -1
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <=  3 THEN    2
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 10 THEN    7
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 30 THEN   20
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 40 THEN   35
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 60 THEN   50
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 80 THEN   70
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 140 THEN 125
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <= 249 THEN 195
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) >  249 THEN 301
       ELSE -1
     END",
    vri_bem_tbl
  ))

  # ── 4. Compute VRI_AGE_CL_STD ────────────────────────────────────────────
  DBI::dbExecute(conn, sprintf(
    "UPDATE %s SET VRI_AGE_CL_STD = CASE
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <   0 THEN   -1
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <=  15 THEN   15
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <=  30 THEN   30
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <=  50 THEN   50
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) <=  80 THEN   80
       WHEN TRY_CAST(PROJ_AGE_1 AS DOUBLE) >   80 THEN 9999
       ELSE -1
     END",
    vri_bem_tbl
  ))

  invisible(vri_bem_tbl)
}
