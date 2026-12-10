#' Initialize SSGBM-VRI-BEM database
#'
#' Functions to initialize and populate a DuckDB database with spatial layers
#' (VRI, BEM, wetlands, rivers, lakes, etc.) for the SSGBM workflow.
#'
#' @rdname init
#' @param dbdir Location for database files. Should be a path to an existing
#'   directory in the file system. With the default (or ""), all data is kept
#'   in RAM.
#' @param ask Boolean, whether to ask before re-initializing existing tables.
#' @param bem_dsn data source name for BEM data.
#' @param pem_dsn data source name for PEM data.
#' @export
#' @import duckdb
#' @details
#' `init_db()` creates a new database and initializes all required tables.
#' This needs to be run once to create the database and load the required
#' spatial dataset into it. The database can be stored locally for faster
#' processing.
#'
#' `init_conn()` creates a database connection with optional performance tuning.
#'
#' `init_vri()`, `init_bem()`, and other `init_*()` functions populate individual tables.
init_db <- function(dbdir = defdb(),
                    ask = interactive(),
                    bem_dsn = NULL,
                    pem_dsn = NULL) {
  conn <- init_conn(dbdir)
  init_vri(conn, ask = ask)
  if (!is.null(bem_dsn) || tbl_exists(conn, "BEM")) {
    init_bem(conn, ask = ask, dsn = bem_dsn)
  } else {
    logger::log_warn("No BEM data source name (dsn) provided. Skipping BEM initialization.")
    logger::log_info("See `?init_bem` to initialize BEM data.")
  }
  init_wetlands(conn, ask = ask)
  init_rivers(conn, ask = ask)
  init_lakes(conn, ask = ask)
  init_glaciers(conn, ask = ask)
  init_ccb(conn, ask = ask)
  init_burn(conn, ask = ask)
  init_fire(conn, ask = ask)
  init_pem(conn, ask = ask, dsn = pem_dsn)
  init_tsa(conn, ask = ask)
  duckdb::dbDisconnect(conn, shutdown = TRUE)
}

#' @rdname init
#' @param conn Connection to database.
#' @param dsn data source name (interpretation varies by driver - for some
#'   drivers, dsn is a file name, but may also be a folder, or contain the name
#'   and access credentials of a database); in case of GeoJSON, dsn may be the
#'   character string holding the geojson data. It can also be an open database
#'   connection. When dsn is left empty/NULL the polygons will be fetched from
#'   the BC Data Catalog.
#' @param layer layer name (varies by driver, may be a file name without
#'   extension); in case layer is missing, st_read will read the first layer of
#'   dsn, give a warning and (unless quiet = TRUE) print a message when there
#'   are multiple layers, or give an error if there are no layers in dsn. If dsn
#'   is a database connection, then layer can be a table name or a database
#'   identifier (see Id). It is also possible to omit layer and rather use the
#'   query argument.
#' @param geom geometry field name to use. Default to `Shape`.
#' @importFrom bcdata bcdc_tidy_resources
#' @export
init_vri <- function(conn = init_conn(),
                     ask = interactive(),
                     dsn = NULL,
                     layer = "VEG_COMP_LYR_R1_POLY",
                     geom = "Shape") {
  # vegetation resources inventory  (VRI)
  vri_record <- "2ebb35d8-c82f-4a17-9c96-612ac3532d55"
  vri_resources <- bcdata::bcdc_tidy_resources(vri_record)

  if (tbl_exists(conn, "VRI")) {
    logger::log_info("VRI table already exists in database.")
    if (interactive() && ask) {
      answer <- readline("Re-initialize VRI table (deletes all data)? (y/n): ")
      if (tolower(answer) %in% c("y", "yes")) {
        DBI::dbExecute(conn, "DROP TABLE IF EXISTS VRI;")
      } else {
        logger::log_info("Skipping VRI initialization.")
        return(invisible())
      }
    } else {
      logger::log_info("Skipping VRI initialization.")
      return(invisible())
    }
  }

  vri_vars <- c(
    "FEATURE_ID",
    "BCLCS_LEVEL_1" = "BCLCS_LV_1",
    "BCLCS_LEVEL_2" = "BCLCS_LV_2",
    "BCLCS_LEVEL_3" = "BCLCS_LV_3",
    "BCLCS_LEVEL_4" = "BCLCS_LV_4",
    "BCLCS_LEVEL_5" = "BCLCS_LV_5",
    "BEC_PHASE" = "VRI_BEC_PHASE",
    "BEC_SUBZONE" = "VRI_BEC_SUBZON",
    "BEC_VARIANT" = "VRI_BEC_VRT",
    "BEC_ZONE_CODE" = "VRI_BEC_ZONE",
    "CROWN_CLOSURE" = "CR_CLOSURE",
    "EST_COVERAGE_PCT_1" = "COV_PCT_1",
    "HARVEST_DATE" = "HRVSTDT",
    "INVENTORY_STANDARD_CD",
    "LAND_COVER_CLASS_CD_1" = "LAND_CD_1",
    "LINE_5_VEGETATION_COVER" = "LBL_VEGCOV",
    "PROJ_AGE_1",
    "REFERENCE_YEAR" = "VRI_SURVEY_YEAR",
    "SOIL_MOISTURE_REGIME_1",
    "SOIL_NUTRIENT_REGIME",
    "SPECIES_CD_1" = "SPEC_CD_1",
    "SPECIES_CD_2" = "SPEC_CD_2",
    "SPECIES_CD_3" = "SPEC_CD_3",
    "SPECIES_CD_4" = "SPEC_CD_4",
    "SPECIES_CD_5" = "SPEC_CD_5",
    "SPECIES_CD_6" = "SPEC_CD_6",
    "SPECIES_PCT_1" = "SPEC_PCT_1",
    "SPECIES_PCT_2" = "SPEC_PCT_2",
    "SPECIES_PCT_3" = "SPEC_PCT_3",
    "SPECIES_PCT_4" = "SPEC_PCT_4",
    "SPECIES_PCT_5" = "SPEC_PCT_5",
    "SPECIES_PCT_6" = "SPEC_PCT_6"
  )

  vri_geom <- "ST_GeomFromWKB(ST_AsWKB(%s)) Shape" |> sprintf(geom)

  if (is.null(dsn)) {
    dsn <- resolve_resource(vri_resources)
    on.exit(unlink(dsn, recursive = TRUE), add = TRUE)
  }

  layer_proj4 <- meta_proj4(dsn, layer, geom)

  if (layer_proj4 != target_proj4) {
    vri_geom <-
      "ST_GeomFromWKB(ST_AsWKB(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true)))) Shape" |>
      sprintf(geom, layer_proj4, target_proj4)
  }

  logger::log_info("Loading VRI into duckdb database.")

  DBI::dbExecute(
    conn,
    "
    CREATE OR REPLACE TABLE VRI AS (
      SELECT %s, %s FROM ST_Read('%s', layer := '%s')
    );" |>
      sprintf(paste0(
        paste(names(vri_vars), vri_vars) |> trimws(), collapse = ","
      ), vri_geom, dsn, layer)
  )

  logger::log_info("Creating VRI spatial index.")

  DBI::dbExecute(conn, "DROP INDEX IF EXISTS VRI_IDX;")
  DBI::dbExecute(conn, "CREATE INDEX VRI_IDX ON VRI USING RTREE (Shape);")

  logger::log_info("VRI initialization complete.")

  return(invisible())
}

#' @rdname init
#' @export
init_bem <- function(conn = init_conn(),
                     ask = interactive(),
                     dsn = NULL,
                     layer = sf::st_layers(dsn)$name[1],
                     geom = "shape") {
  if (tbl_exists(conn, "BEM")) {
    logger::log_info("BEM table already exists in database.")
    if (interactive() && ask) {
      answer <- readline("Re-initialize BEM table (deletes all data)? (y/n): ")
      if (tolower(answer) %in% c("y", "yes")) {
        DBI::dbExecute(conn, "DROP TABLE IF EXISTS BEM;")
      } else {
        logger::log_info("Skipping BEM initialization.")
        return(invisible())
      }
    } else {
      logger::log_info("Skipping BEM initialization.")
      return(invisible())
    }
  }

  # broad ecosystem mapping (BEM)
  bem_geom <- "ST_GeomFromWKB(ST_AsWKB(%s)) Shape" |> sprintf(geom)

  if (is.null(dsn)) {
    logger::log_error("No value for dsn to read `BEM` from.")
  }

  if (!file.exists(dsn)) {
    logger::log_error(sprintf("Provided value for dsn does not exist [%s].", dsn))
  }

  layer_proj4 <- meta_proj4(dsn, layer, geom)

  if (layer_proj4 != target_proj4) {
    bem_geom <-
      "ST_GeomFromWKB(ST_AsWKB(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true)))) Shape" |>
      sprintf(geom, layer_proj4, target_proj4)
  }

  logger::log_info("Loading BEM into duckdb database.")

  bem_vars <- DBI::dbGetQuery(
    conn,
    sprintf("DESCRIBE SELECT * FROM ST_Read('%s', layer := '%s');", dsn, layer)
  )$column_name |>
    (\(x) x[!tolower(x) %in% tolower(geom)])()

  DBI::dbExecute(
    conn,
    "
    CREATE OR REPLACE TABLE BEM AS (
      SELECT %s, %s FROM ST_Read('%s', layer := '%s')
    );" |>
      sprintf(paste0(
        paste(names(bem_vars), bem_vars) |> trimws(), collapse = ","
      ), bem_geom, dsn, layer)
  )
  # Deduplicate by TEIS_ID: the source GDB/shapefile can contain multiple
  # features with the same TEIS_ID.  Keep only the first occurrence per ID
  # (minimum rowid) so that downstream joins on V_BEM produce clean one-to-one
  # matches.
  n_dup <- DBI::dbGetQuery(
    conn,
    "SELECT count(*) AS n FROM (SELECT TEIS_ID FROM BEM GROUP BY TEIS_ID HAVING count(*) > 1)"
  )$n
  if (n_dup > 0L) {
    warning(
      sprintf(
        "init_bem: %d duplicate TEIS_ID(s) found in source data \u2014 keeping first occurrence per ID.",
        n_dup
      ),
      call. = FALSE
    )
    DBI::dbExecute(
      conn,
      "DELETE FROM BEM WHERE rowid NOT IN (SELECT MIN(rowid) FROM BEM GROUP BY TEIS_ID)"
    )
  }
  logger::log_info("Creating BEM spatial index.")

  DBI::dbExecute(conn, "DROP INDEX IF EXISTS BEM_IDX;")
  DBI::dbExecute(conn, "CREATE INDEX BEM_IDX ON BEM USING RTREE (Shape);")

  logger::log_info("BEM initialization complete.")

  return(invisible())
}

#' @noRd
init_generic <- function(conn = init_conn(),
                         ask = interactive(),
                         dsn = NULL,
                         layer = NULL,
                         geom = "geom",
                         recordid,
                         filter1 = identity,
                         .include = c(),
                         tablename,
                         geom_as_wkt = FALSE) {
  if (tbl_exists(conn, tablename)) {
    logger::log_info("%s table already exists in database." |>
                       sprintf(tablename))
    if (interactive() && ask) {
      answer <- readline("Re-initialize %s table (deletes all data)? (y/n): " |>
                           sprintf(tablename))
      if (tolower(answer) %in% c("y", "yes")) {
        DBI::dbExecute(conn, "DROP TABLE IF EXISTS %s;" |>
                              sprintf(tablename))
      } else {
        logger::log_info("Skipping %s initialization." |> sprintf(tablename))
        return(invisible())
      }
    } else {
      logger::log_info(
        "Non-interactive session detected. Skipping %s initialization." |>
          sprintf(tablename)
      )
      return(invisible())
    }
  }

  gen_geom <- if (geom_as_wkt) {
    "ST_AsText(%s) Shape" |> sprintf(geom)
  } else {
    "ST_GeomFromWKB(ST_AsWKB(%s)) Shape" |> sprintf(geom)
  }

  # If dsn is null read information from bcdata
  if (is.null(dsn)) {
    select1 <- if (length(.include)) {
      \(x) {
        bcdata::select(x, .include = .include)
      }
    } else {
      bcdata::select
    }
    dsn <- bcdata::bcdc_query_geodata(record = recordid) |>
      select1() |>
      filter1() |>
      collect_geojson()
    on.exit(unlink(dsn), add = TRUE)

    layer_proj4 <- meta_proj4(dsn[1], geom_f = geom)
    if (layer_proj4 != target_proj4) {
      gen_geom <- if (geom_as_wkt) {
        "ST_AsText(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true))) Shape" |>
          sprintf(geom, layer_proj4, target_proj4)
      } else {
        "ST_GeomFromWKB(ST_AsWKB(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true)))) Shape" |>
          sprintf(geom, layer_proj4, target_proj4)
      }
    }
    query <- "SELECT %s FROM (%s)" |>
      sprintf(
        paste0(c(.include, gen_geom), collapse = ","),
        paste0(
          "SELECT ",
          paste0(c(.include, geom), collapse = ","),
          " FROM ST_Read('",
          dsn,
          "')",
          collapse = " UNION ALL "
        )
      )
  } else {
    layer_proj4 <- if (!is.null(layer)) {
      meta_proj4(dsn, layer = layer, geom_f = geom)
    } else {
      meta_proj4(dsn, geom_f = geom)
    }
    if (layer_proj4 != target_proj4) {
      gen_geom <- if (geom_as_wkt) {
        "ST_AsText(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true))) Shape" |>
          sprintf(geom, layer_proj4, target_proj4)
      } else {
        "ST_GeomFromWKB(ST_AsWKB(ST_MakeValid(ST_Transform(%s, '%s', '%s', always_xy := true)))) Shape" |>
          sprintf(geom, layer_proj4, target_proj4)
      }
    }
    query <- if (!is.null(layer)) {
      "SELECT %s FROM ST_Read('%s', layer := '%s')" |>
        sprintf(paste0(c(.include, gen_geom), collapse = ","), dsn, layer)
    } else {
      "SELECT %s FROM ST_Read('%s')" |>
        sprintf(paste0(c(.include, gen_geom), collapse = ","), dsn)
    }
  }

  logger::log_info("Loading %s into duckdb database." |> sprintf(tablename))

  DBI::dbExecute(conn,
                      "CREATE OR REPLACE TABLE %s AS (%s);" |>
                        sprintf(tablename, query))

  if (!geom_as_wkt) {
    logger::log_info("Creating %s spatial index." |> sprintf(tablename))
    DBI::dbExecute(conn, "DROP INDEX IF EXISTS %s_IDX;" |> sprintf(tablename))
    DBI::dbExecute(conn, "CREATE INDEX %s_IDX ON %s USING RTREE (Shape);" |> sprintf(tablename, tablename))
  }

  logger::log_info("%s initialization complete." |> sprintf(tablename))

  return(invisible())
}

#' @rdname init
#' @export
init_wetlands <- function(conn = init_conn(),
                          ask = interactive(),
                          dsn = NULL,
                          layer = "FWA_WETLANDS_POLY",
                          geom = "geom") {
  init_generic(conn,
               ask,
               dsn,
               layer,
               geom,
               recordid = "93b413d8-1840-4770-9629-641d74bd1cc6",
               tablename = "WETLANDS")
}

#' @rdname init
#' @export
init_rivers <- function(conn = init_conn(),
                        ask = interactive(),
                        dsn = NULL,
                        layer = "FWA_RIVERS_POLY",
                        geom = "geom") {
  init_generic(conn,
               ask,
               dsn,
               layer,
               geom,
               recordid = "f7dac054-efbf-402f-ab62-6fc4b32a619e",
               tablename = "RIVERS")
}

#' @rdname init
#' @export
init_lakes <- function(conn = init_conn(),
                       ask = interactive(),
                       dsn = NULL,
                       layer = "FWA_LAKES_POLY",
                       geom = "geom") {
  init_generic(conn,
               ask,
               dsn,
               layer,
               geom,
               recordid = "cb1e3aba-d3fe-4de1-a2d4-b8b6650fb1f6",
               tablename = "LAKES")
}


#' @rdname init
#' @export
# from WHSE_BASEMAPPING.BTM_PRESENT_LAND_USE_V1_SVW,
# which CEF Human Disturbance 2021 BTM glaciers and snow is based on
init_glaciers <- function(conn = init_conn(),
                          ask = interactive(),
                          dsn = NULL,
                          layer = "BTM_PLU_V1",
                          geom = "geom") {
  filter1 <- \(x) {
    bcdata::filter(x, PRESENT_LAND_USE_LABEL == "Glaciers and Snow")
  }
  init_generic(
    conn,
    ask,
    dsn,
    layer,
    geom,
    recordid = "134fdc69-7b0c-4c50-b77c-e8f2553a1d40",
    tablename = "GLACIERS",
    filter1 = filter1
  )
}


#' @rdname init
#' @export
init_ccb <- function(conn = init_conn(),
                     ask = interactive(),
                     dsn = NULL,
                     layer = "Cut_Block_all_BC",
                     geom = "geom") {
  init_generic(
    conn,
    ask,
    dsn,
    layer,
    geom,
    recordid = "b1b647a6-f271-42e0-9cd0-89ec24bce9f7",
    tablename = "CCB",
    .include = c("HARVEST_START_YEAR_CALENDAR")
  )
}

#' @rdname init
#' @export
init_burn <- function(conn = init_conn(),
                      ask = interactive(),
                      dsn = NULL,
                      layer = "WHSE_FOREST_VEGETATION_VEG_BURN_SEVERITY_SP",
                      geom = "geom") {
  filter1 <- \(x) {
    bcdata::filter(x, BURN_SEVERITY_RATING %in% c("High", "Low", "Medium"))
  }
  init_generic(
    conn,
    ask,
    dsn,
    layer,
    geom,
    recordid = "c58a54e5-76b7-4921-94a7-b5998484e697",
    tablename = "BURN",
    filter1 = filter1,
    .include = "BURN_SEVERITY_RATING"
  )
}

#' @rdname init
#' @export
init_pem <- function(conn = init_conn(), 
                     ask = interactive(),
                     dsn = NULL,
                     layer = sf::st_layers(dsn)$name[1],
                     geom = "geom") {
  init_generic(conn,
               ask,
               dsn,
               layer,
               geom,
               tablename = "PEM", 
              .include = c('PRED_NO', '".PRED_CLASS"', 'MODEL', '"MAP.RESPONSE"', 'AREA_M2'))
  
  DBI::dbExecute(conn, "DROP INDEX IF EXISTS PEM_IDX;")
  DBI::dbExecute(conn, "ALTER TABLE PEM RENAME COLUMN \".PRED_CLASS\" TO PEM_PRED_CLASS;")
  DBI::dbExecute(conn, "CREATE INDEX PEM_IDX ON PEM USING RTREE (Shape);")

}

#' @rdname init
#' @export
init_fire <- function(conn = init_conn(),
                      ask = interactive(),
                      dsn = NULL,
                      layer = "WHSE_LAND_AND_NATURAL_RESOURCE.PROT_HISTORICAL_FIRE_POLYS_SP",
                      geom = "geom") {
  init_generic(conn,
               ask,
               dsn,
               layer,
               geom,
               recordid = "22c7cb44-1463-48f7-8e47-88857f207702",
               tablename = "FIRE", 
               .include = c("FIRE_YEAR"))
}

#' @param tsa_name Character vector.
#'   A vector of TSA_NUMBER_DESCRIPTION values to filter.
#' @param Skeena_boundary Boolean. Restrict tsa to Skeena region.
#' @rdname init
#' @export
init_tsa <- function(conn = init_conn(),
                     ask = interactive(),
                     tsa_name = c(),
                     Skeena_boundary = TRUE,
                     tsa_dsn = NULL) {
  filter1 <- identity
  if (length(tsa_name)) {
    filter1 <- \(x) {
      bcdata::filter(x, TSA_NUMBER_DESCRIPTION %in% tsa_name)
    }
  }
  init_generic(
    conn,
    ask,
    dsn = tsa_dsn,
    recordid = "dab3daa4-d502-4b95-b39e-5f746a1041ed",
    filter1 = filter1,
    .include = "TSA_NUMBER_DESCRIPTION",
    tablename = "TSA",
    geom_as_wkt = TRUE
  )

  # make sure aoi within Skeena boundary (if needed)
  if (isTRUE(Skeena_boundary)) {
    filter1 <- \(x) {
      bcdata::filter(x, ORG_UNIT_NAME == "Skeena Natural Resource Region")
    }
    init_generic(
      conn,
      ask,
      recordid = "dfc492c0-69c5-4c20-a6de-2c9bc999301f",
      filter1 = filter1,
      .include = "ORG_UNIT_NAME",
      tablename = "SKEENA",
      geom_as_wkt = TRUE
    )
  }
}

#' @noRd
.open_duckdb_connection <- function(dbdir, cfg) {
  try(
    duckdb::dbConnect(duckdb::duckdb(dbdir = dbdir, config = cfg)),
    silent = TRUE
  )
}

#' @noRd
.duckdb_locking_pid <- function(msg) {
  m <- regexec("\\(PID ([0-9]+)\\)", msg)
  parts <- regmatches(msg, m)[[1L]]
  if (length(parts) < 2L) return(NA_integer_)
  as.integer(parts[2L])
}

#' @noRd
.terminate_pid <- function(pid) {
  if (is.na(pid) || length(pid) != 1L) return(FALSE)
  if (.Platform$OS.type == "windows") {
    status <- tryCatch(
      suppressWarnings(system2(
        "taskkill", c("/PID", as.character(pid), "/F", "/T"),
        stdout = FALSE, stderr = FALSE
      )),
      error = function(e) 1L
    )
  } else {
    status <- tryCatch(
      suppressWarnings(system2(
        "kill", c("-9", as.character(pid)), stdout = FALSE, stderr = FALSE
      )),
      error = function(e) 1L
    )
  }
  is.numeric(status) && identical(as.integer(status), 0L)
}

#' @rdname init
#' @param temp_dir Optional character path for DuckDB's temp directory (used
#'   for spill-to-disk during large spatial queries).  Created automatically
#'   if it does not exist.  When `NULL` (default) the DuckDB default is used.
#' @param threads Optional integer number of threads for DuckDB to use.
#'   Defaults to `parallel::detectCores()` when `NULL`.
#' @param memory_limit Optional DuckDB memory limit string, e.g. `"8GB"`.
#'   When `NULL` (default) the DuckDB default (~80\% of RAM) applies.  Set to
#'   ~70\% of available RAM for large AOIs to leave headroom for R and terra.
#' @param force_unlock Logical. When `TRUE`, and DuckDB reports that the
#'   database file is locked by another process with a specific PID, terminate
#'   that process and retry opening the database once. This is intentionally
#'   forceful and should only be used when it is safe to kill the locking
#'   process. Default `FALSE`.
#' @export
init_conn <- function(dbdir = defdb(), temp_dir = NULL, threads = NULL, memory_limit = NULL,
                      force_unlock = FALSE) {
  cfg <- list(storage_compatibility_version = "v1.5.0")
  if (!is.null(temp_dir)) {
    dir.create(temp_dir, showWarnings = FALSE, recursive = TRUE)
    cfg$temp_directory <- normalizePath(temp_dir, mustWork = FALSE)
  }
  conn <- .open_duckdb_connection(dbdir, cfg)
  if (inherits(conn, "try-error")) {
    msg <- conditionMessage(attr(conn, "condition"))
    if (grepl("Missing Extension", msg)) {
      if (file.exists(paste0(dbdir, ".wal"))) {
        answer <- readline("Stale .wal lock file detected. Delete it? (y/n/c): ")
        if (tolower(answer) %in% c("y", "yes")) {
          unlink(paste0(dbdir, ".wal"))
          conn <- .open_duckdb_connection(dbdir, cfg)
        } else {
          logger::log_error("Could not create a connection to the database.")
          return(invisible())
        }
      }
    }
    if (inherits(conn, "try-error") && isTRUE(force_unlock)) {
      pid <- .duckdb_locking_pid(msg)
      if (!is.na(pid)) {
        logger::log_warn(
          "init_conn: database file is locked by PID {pid}; terminating it because force_unlock=TRUE"
        )
        if (.terminate_pid(pid)) {
          conn <- .open_duckdb_connection(dbdir, cfg)
        } else {
          stop(
            sprintf("init_conn: failed to terminate locking process PID %d for %s", pid, dbdir),
            call. = FALSE
          )
        }
      }
    }
  }
  if (inherits(conn, "try-error")) {
    stop(conditionMessage(attr(conn, "condition")), call. = FALSE)
  }
  DBI::dbExecute(conn, "INSTALL spatial; LOAD spatial;")
  # Apply thread / memory tuning.  threads defaults to all logical cores;
  # memory_limit must be a DuckDB size string e.g. '8GB' or NULL to leave
  # the DuckDB default (~80 % of RAM) in place.
  n_threads <- if (!is.null(threads)) threads else parallel::detectCores()
  if (!is.na(n_threads)) DBI::dbExecute(conn, paste0("SET threads TO ", n_threads, ";"))
  if (!is.null(memory_limit)) DBI::dbExecute(conn, paste0("SET memory_limit = '", memory_limit, "';"))
  return(conn)
}

resolve_resource <- function(x) {
  logger::log_info("Retrieving resource from BCDC.")
  x <- x[x$format == "fgdb", c("url", "id")][1, ]
  path <- file.path(tempdir(), "ssgbm")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(path, basename(x$url))

  invisible(suppressMessages(
    trace(
      curl:::print_progress,
      at = list(2),
      print = FALSE,
      tracer = quote({
        finalize <- FALSE
      })
    )
  ))

  invisible(suppressMessages(
    trace(
      curl:::print_stream,
      at = list(2),
      print = FALSE,
      tracer = quote({
        prefix <- paste0(
          "\r",
          attr(logger::INFO, "level"),
          " [",
          format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          "]",
          sep = ""
        )
        args <- list(...)
        args[[1]] <- gsub("\r", "", args[[1]])
        cat(prefix, do.call(sprintf, args), file = stderr())
        sprintf <- \(...) character()
      })
    )
  ))

  curl::multi_download(urls = x$url, destfiles = file)

  suppressMessages(untrace(curl:::print_stream))
  suppressMessages(untrace(curl:::print_progress))

  cat(" done!             \n", file = stderr())
  flush(stderr())

  if (tools::file_ext(file) |> tolower() == "zip") {
    logger::log_info("Decompressing resource.")
    unzip(file, exdir = path)
    unlink(file)
    file <- file.path(path, gsub("\\.zip$", "", basename(x$url), ignore.case = TRUE))
  } else {
    file <- file.path(path, basename(x$url))
  }

  # If the path is a plain directory (not .gdb), look for a .gdb inside it.
  if (dir.exists(file) && !grepl("\\.gdb$", file, ignore.case = TRUE)) {
    gdb <- Sys.glob(file.path(file, "*.gdb"))
    if (length(gdb)) file <- gdb[1]
  }

  file
}

#' Cache directory
#' @rdname cache
#' @export
cache_dir <- function() {
  d <- tools::R_user_dir("ssgbm", "cache")
  if (!dir.exists(d)) {
    logger::log_info("Creating directory to cache package assets at ", d)
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
  }
  d
}

#' Remove cache
#' @rdname cache
#' @export
cache_remove <- function() {
  unlink(cache_dir(), recursive = TRUE)
}

#' @noRd
meta_proj4 <- function(dsn, layer, geom_f) {
  if (file.info(dsn)$isdir & grepl(".gdb", dsn, fixed = TRUE)) {
    dsn <- list.files(dsn, full.names = TRUE, pattern = "gdbtable")
  }

  conn <- init_conn(":memory:")
  on.exit(duckdb::dbDisconnect(conn), add = TRUE)

  expr <- expression({
    DBI::dbGetQuery(conn, "
    SELECT *
    FROM ST_Read_Meta([%s])" |> sprintf(paste0("'", dsn, "'", collapse = ",")))
  })

  res <- try(eval(expr), silent = TRUE)
  while (inherits(res, "try-error")) {
    res <- try(eval(expr), silent = TRUE)
  }


  if (!length(res$layers)) {
    logger::log_warn(sprintf("No layer found in dsn for proj4 [%s].", dsn))
    return("")
  }

  if (missing(layer)) {
    l <- 1L
    layer <- res$layers[[1]]$name
    logger::log_info("Using the first layer found for proj4 [%s]." |>
                       sprintf(layer))
  } else {
    l <- which(vapply(res$layers, `[[`, character(1), "name") == layer)
    if (!length(l)) {
      logger::log_warn("Layer not found in dsn for proj4 [%s: %s]." |>
                         sprintf(dsn, layer))
      return("")
    }
  }

  if (!length(res$layers[[l]]$geometry_fields)) {
    logger::log_warn(sprintf(
      "Geometry field not found for layer in dsn for proj4 [%s: %s].",
      dsn,
      layer
    ))
    return("")
  }

  if (missing(geom_f)) {
    g <- 1L
    geom_f <- res$layers[[l]]$geometry_fields[[g]]$name
    logger::log_info(sprintf(
      "Using the first geometry field found in layer for proj4 [%s: %s].",
      layer,
      geom_f
    ))
  } else {
    g <- which(tolower(geom_f) == tolower(vapply(res$layers[[l]]$geometry_fields, `[[`, character(1), "name")))
    if (!length(g)) {
      logger::log_warn(sprintf(
        "Specified geometry field not found in layer for proj4 [%s: %s].",
        layer,
        geom_f
      ))
      return("")
    }
  }

  res$layers[[l]]$geometry_fields[[g]]$crs$proj4
}


#' @noRd
collect_geojson_start_indexes <- function(number_of_records, chunk_size = 10000L) {
  if (!is.numeric(number_of_records) || length(number_of_records) != 1L || is.na(number_of_records)) {
    stop("number_of_records must be a single non-missing numeric value.", call. = FALSE)
  }

  if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) || chunk_size < 1) {
    stop("chunk_size must be a single positive numeric value.", call. = FALSE)
  }

  number_of_records <- as.integer(number_of_records)
  chunk_size <- as.integer(chunk_size)

  if (number_of_records <= 0L) {
    return(0L)
  }

  seq.int(from = 0L, to = max(number_of_records - 1L, 0L), by = chunk_size)
}


#' @noRd
collect_geojson_batches <- function(x, batch_size = 25L) {
  if (!is.numeric(batch_size) || length(batch_size) != 1L || is.na(batch_size) || batch_size < 1) {
    stop("batch_size must be a single positive numeric value.", call. = FALSE)
  }

  split(x, ceiling(seq_along(x) / as.integer(batch_size)))
}


#' @noRd
collect_geojson_retry_tracker <- function(paths) {
  stats::setNames(integer(length(paths)), paths)
}


#' @noRd
collect_geojson_readable <- function(path) {
  if (!file.exists(path)) {
    return(FALSE)
  }

  info <- file.info(path)
  if (is.na(info$size) || info$size <= 0) {
    return(FALSE)
  }

  tryCatch({
    sf::st_layers(path)
    TRUE
  }, error = function(e) FALSE)
}


#' @noRd
collect_geojson <- function(x, sort_field = NULL, max_retries = 3L, ...) {
  x$query_list$CQL_FILTER <- bcdata:::finalize_cql(x$query_list$CQL_FILTER)
  query_list <- x$query_list
  current_sort <- query_list$sortBy
  if (is.null(current_sort)) {
    current_sort <- ""
  }
  if (!is.null(sort_field) && !nzchar(current_sort)) {
    query_list$sortBy <- sort_field
  }
  if (!is.numeric(max_retries) || length(max_retries) != 1L || is.na(max_retries) || max_retries < 1) {
    stop("max_retries must be a single positive numeric value.", call. = FALSE)
  }
  max_retries <- as.integer(max_retries)
  cli <- x$cli
  ## Determine total number of records for pagination purposes
  number_of_records <- bcdata:::bcdc_number_wfs_records(query_list, cli)

  target <- query_list |>
    {
      \(x) paste0(names(x), "=", URLencode(x, reserved = TRUE), collapse = "&")
    }()
  if (number_of_records > 10000) {
    si <- collect_geojson_start_indexes(number_of_records)
    urls <- "https://openmaps.gov.bc.ca/geo/pub/wfs?startIndex=%s&count=10000" |>
      sprintf(si) |>
      paste(target, sep = "&")
  } else {
    urls <- "https://openmaps.gov.bc.ca/geo/pub/wfs?" |> paste(target, sep = "&")
  }

  invisible(suppressMessages(
    trace(
      curl:::print_progress,
      at = list(2),
      print = FALSE,
      tracer = quote({
        finalize <- FALSE
      })
    )
  ))

  invisible(suppressMessages(
    trace(
      curl:::print_stream,
      at = list(2),
      print = FALSE,
      tracer = quote({
        prefix <- paste0(
          "\r",
          attr(logger::INFO, "level"),
          " [",
          format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          "]",
          sep = ""
        )
        args <- list(...)
        args[[1]] <- gsub("\r", "", args[[1]])
        cat(prefix, do.call(sprintf, args), file = stderr())
        sprintf <- \(...) character()
      })
    )
  ))

  destfiles <- tempfile(rep("bcdatageo", length(urls)), fileext = ".geojson")

  url_batches <- collect_geojson_batches(urls)
  destfile_batches <- collect_geojson_batches(destfiles)
  retry_counts <- collect_geojson_retry_tracker(destfiles)

  for (batch_index in seq_along(url_batches)) {
    allurls <- url_batches[[batch_index]]
    alldestfiles <- destfile_batches[[batch_index]]

    while (length(allurls)) {
      res <- curl::multi_download(
        urls = allurls,
        destfiles = alldestfiles,
        resume = FALSE,
        progress = TRUE,
        multiplex = TRUE,
        httpheader = curl:::format_request_headers(
          list(
            "Accept-Encoding" = "gzip, deflate",
            "Accept" = "application/json",
            "User-Agent" = "https://github.com/bcgov/bcdata"
          )
        )
      )

      failed_downloads <- !res$success
      unreadable_downloads <- vapply(alldestfiles, function(path) !collect_geojson_readable(path), logical(1))
      retry_downloads <- failed_downloads | unreadable_downloads

      if (any(retry_downloads)) {
        stale_files <- alldestfiles[retry_downloads]
        retry_counts[stale_files] <- retry_counts[stale_files] + 1L

        exceeded_retries <- stale_files[retry_counts[stale_files] >= max_retries]
        if (length(exceeded_retries)) {
          stop(
            sprintf(
              "GeoJSON download failed after %s attempts: %s",
              max_retries,
              paste(exceeded_retries, collapse = ", ")
            ),
            call. = FALSE
          )
        }

        unlink(stale_files[file.exists(stale_files)])
      }

      allurls <- allurls[retry_downloads]
      alldestfiles <- alldestfiles[retry_downloads]
    }
  }

  invalid_destfiles <- !vapply(destfiles, collect_geojson_readable, logical(1))
  if (any(invalid_destfiles)) {
    stop(
      sprintf(
        "Downloaded GeoJSON files could not be opened: %s",
        paste(destfiles[invalid_destfiles], collapse = ", ")
      ),
      call. = FALSE
    )
  }

  suppressMessages(untrace(curl:::print_stream))
  suppressMessages(untrace(curl:::print_progress))

  cat(" done!             \n", file = stderr())
  flush(stderr())

  return(destfiles)
}

#' @noRd
defdb <- function() {
  file.path(cache_dir(), "ssgbm.duckdb")
}

#' @noRd
tbl_exists <- function(conn, name) {
  nrow(DBI::dbGetQuery(
    conn,
    sprintf(
      "SELECT 1 FROM information_schema.tables WHERE table_name = '%s'",
      name
    )
  )) > 0
}

#' @noRd
target_proj4 <- "+proj=aea +lat_0=45 +lon_0=-126 +lat_1=50 +lat_2=58.5 +x_0=1000000 +y_0=0 +datum=NAD83 +units=m +no_defs"
