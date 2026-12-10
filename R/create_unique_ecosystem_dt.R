#' Create summary data of unique ecosystem
#'
#' Generates a data of unique BGC label and habitat combinations for the Look up Table starting point
#'
#' @param vri_bem Either an `sf`/`data.frame`/`data.table` object representing BEM
#'   features (legacy workflow), or a character table/view name in `conn` (DuckDB workflow).
#' @param current_unique_ecosystem_csv string, file path of current unique ecosystem csv. Defaults to NULL
#' @param conn Optional DuckDB `DBIConnection` when `vri_bem` is a DuckDB table/view name.
#' @param n_deciles Optional integer (`1` or `3`) for the DuckDB workflow; auto-detected when `NULL`.
#' @return data.table that contains the frequency of each unique ecosystem and generates the following empty column to be feed later on:
#'
#'   * Forested (Y/N),
#'   * Strict_Climax,
#'   * Stand_Climax,
#'   * Stand_Age_0-15, Stand_Age_16-30, Stand_Age_31-50, Stand_Age_51-80, Stand_Age_80+,
#'   * Struct_Age_0-3, Struct_Age_4-10, Struct_Age_11-30, Struct_Age_31-40, Struct_Age_41-60, Struct_Age_61-80, Struct_Age_81-139, Struct_Age_140_249, Struct_Age_250+,
#'   * Snow_code
#'
#'
#' @import data.table
#' @export
create_unique_ecosystem_dt <- function(vri_bem,
                                       current_unique_ecosystem_csv = NULL,
                                       conn = NULL,
                                       n_deciles = NULL) {

  if (FALSE) {
    FREQ<-merge_ind<-merge_ind.x<-merge_ind.y<-NULL
  }

  # Support positional (conn, vri_bem, current_unique_ecosystem_csv, n_deciles) calls
  if (inherits(vri_bem, "DBIConnection")) {
    tmp_conn <- vri_bem
    vri_bem <- current_unique_ecosystem_csv
    current_unique_ecosystem_csv <- if (is.character(conn)) conn else NULL
    conn <- tmp_conn
  }

  if (!is.null(conn)) {
    cols <- DBI::dbGetQuery(conn, sprintf("PRAGMA table_info('%s')", vri_bem))$name
    if (is.null(n_deciles)) {
      n_deciles <- if (all(c("BEUMC_S2", "SDEC_2") %in% cols)) 3L else 1L
    }
    n_deciles <- as.integer(n_deciles)

    if (n_deciles == 1L) {
      unique_ecosystem_dt <- DBI::dbGetQuery(conn, 
        paste0("
          SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC, SITE_M3A, count(*) AS FREQ
          FROM (
            SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC_S1 AS BEU_MC, SITE_M3A
            FROM ", vri_bem, " 
          ) AS sq
          GROUP BY 1, 2, 3, 4, 5, 6;")) |> setDT()
    } else {
      unique_ecosystem_dt <- DBI::dbGetQuery(conn, 
        paste0("
          SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC, count(*) AS FREQ
          FROM (
            SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC_S1 AS BEU_MC
            FROM ", vri_bem, " 
            WHERE SDEC_1 > 0
            UNION ALL
            SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC_S2 AS BEU_MC 
            FROM ", vri_bem, " 
            WHERE SDEC_2 > 0
            UNION ALL
            SELECT BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC_S3 AS BEU_MC 
            FROM ", vri_bem, " 
            WHERE SDEC_3 > 0
          ) AS sq
          GROUP BY 1, 2, 3, 4, 5;")) |> setDT()
    }
  } else {
    vri_bem <- as.data.table(vri_bem)
    unique_ecosystem_dt <- summarize_unique_ecosystem(vri_bem)
  }
  format_unique_ecosystem_dt(unique_ecosystem_dt)

  if (!is.null(current_unique_ecosystem_csv)) {
    current_unique_ecosysteme_dt <- fread(current_unique_ecosystem_csv)
    format_unique_ecosystem_dt(current_unique_ecosysteme_dt)

    unique_ecosystem_dt[, merge_ind := 1]
    current_unique_ecosysteme_dt[, merge_ind := 1]
    new_unique_ecosystem_dt <- merge(current_unique_ecosysteme_dt, unique_ecosystem_dt, by = c("BGC_ZONE", "BGC_SUBZON", "BGC_VRT", "BGC_PHASE", "BEU_MC"), all = TRUE)

    #cases of missing variables should be NA, not ""
    for(j in seq_along(new_unique_ecosystem_dt)){
      set(new_unique_ecosystem_dt,i=which(new_unique_ecosystem_dt[[j]]==""),j=j,value=NA)
    }

    nbr_missing <- sum(is.na(new_unique_ecosystem_dt$merge_ind.x) & new_unique_ecosystem_dt$merge_ind.y == 1)
    if (nbr_missing > 0) {
      warning(paste0("Some ecoystem are not present in the current unique ecosystem csv. \n Use fwrite to export the result of this function to csv and fill in the missing values \n line 1 to ", nbr_missing, " need to be filled in"))
      new_unique_ecosystem_dt[, merge_ind.x := NULL]
      #only include instances of ecosystems in the aoi
      new_unique_ecosystem_dt <- dplyr::filter(new_unique_ecosystem_dt,!is.na(FREQ))
      return(new_unique_ecosystem_dt[order(merge_ind.y)][ , merge_ind.y := NULL])
    } else {
     message("current unique ecosystem csv covers all case")
      new_unique_ecosystem_dt[, merge_ind.y := NULL]
      new_unique_ecosystem_dt[, merge_ind.x := NULL]
      #only include instances of ecosystems in the aoi
      new_unique_ecosystem_dt <- dplyr::filter(new_unique_ecosystem_dt,!is.na(FREQ))
      return(new_unique_ecosystem_dt)
    }
  } else {
    return(create_empty_forest_structure_variables(unique_ecosystem_dt))
  }
  
}