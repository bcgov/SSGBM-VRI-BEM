#' Calculate WHR ratings based on RRM
#' @details Calculates WHR ratings based on an RRM Excel file
#' that contains RSI, AVE and RRT worksheets in their expected
#' formats. Worksheet names must contain prefix RSI_, AVE_ or RRT_.
#' The RRT_ worksheet will be modified with added columns containing
#' the calculated ratings.
#' @param rrm_input A data.table.
#' @param template A character. Path to an RRM Excel file.
#' @param rsi_source A data.table.
#' @param output A character. Either `value/rating` or `full` for the full
#' details with all variables from the formula sheet.
#' @return A data.table matching RRT sheet with two additional columns for each
#' formula. Attribute `missing_lines` contains a list of missing lines for each
#' component sheet.
#' @export
rrm_calc_ratings <- function(rrm_input, template, rsi_source, output = c("value/rating", "full")) {

  output <- match.arg(output)

  data.table::setnames(
    rsi_source,
    c(tools::toTitleCase(tolower(names(rsi_source)))[-ncol(rsi_source)], tail(names(rsi_source), 1))
  )

  logger::log_info("Initializing...")
  # Time already in log
  # logger::log_info("Start Time: ", format(Sys.time()))

  dt_calc_script_start <- Sys.time()

  # ---------------------------------------------------------------------------------------------------------
  # Check that input feature class exists and contains the required worksheets
  # ---------------------------------------------------------------------------------------------------------

  # Already checked by readxl functions via `readxl:::check_file`, redundant
  if (!file.exists(template)) {
    logger::log_error("File %s does not exist." |> sprintf(template))
    return()
  }

  logger::log_info("Loading file.")
  sheet_names <- readxl::excel_sheets(path = template)

  if (!any(rrt_idx <- grepl("^RRT_", sheet_names))) {
    logger::log_error("File does not contain an RRT sheet.")
    return()
  }

  if (!any(grepl("^RSI_", sheet_names)) && !any(grepl("^AVE_", sheet_names))) {
    logger::log_error("File does not contain any RSI or AVE sheets.")
    return()
  }

  # ---------------------------------------------------------------------------------------------------------
  # Read the RRT worksheet to determine if is has the necessary info: A "Hectares" header and a valid formula
  # header.
  # ---------------------------------------------------------------------------------------------------------

  if (sum(rrt_idx) > 1L) {
    logger::log_error("Multiple RRT sheets found. Expected only one.")
    return()
  }

  logger::log_info(
    "Checking headers in RRT worksheet %s." |>
      sprintf(sheet_names[rrt_idx])
  )
  rrt_sheet <- readxl::read_excel(
    path = template,
    sheet = which(rrt_idx),
    n_max = 1
  )
  rrt_col <- names(rrt_sheet)

  # Read the headers in row 1, look for one header named "Hectares"
  if (!"Hectares" %in% rrt_col) {
    logger::log_error(
      "No 'Hectares' column found in worksheet %s." |>
        sprintf(sheet_names[rrt_idx])
    )
    return()
  } else {
    logger::log_info(
      "'Hectares' found in column %s." |>
        sprintf(
          which(rrt_idx) |> cellranger::num_to_letter()
        )
    )
  }

  # All non-null headers to the right of Hectares are potential formula columns
  # Header is considered a formula if it contains a * (multiplication symbol).
  # Strings on either side of each * should be names of RSI or AVE worksheets.
  # Keep a list of "ignore" columns that have a non-null header that isn't a valid formula. We'll leave these
  # columns alone.

  formula_columns <- rrt_col[-seq_len(which(rrt_col == "Hectares"))]
  all_data_column_headers = setdiff(rrt_col, formula_columns)
  formulas <- grep("[^*]+\\*[^*]+", formula_columns, value = TRUE) |>
    setNames(nm = _)
  ignore_columns <- grep("[^*]+\\*[^*]+", formula_columns, value = TRUE, invert = TRUE)
  rsi_ave_sheets <- grep("^AVE_|^RSI_", sheet_names, value = TRUE)

  if (!length(formulas)) {
    logger::log_error(
      "No formula columns after 'Hectares' column in sheet %s." |>
        sprintf(sheet_names[rrt_idx])
    )
    return()
  }

  if (length(ignore_columns)) {
    logger::log_info(
      "Invalid %s sheet header formula. Ignoring column(s): [%s]." |>
        sprintf(
          sheet_names[rrt_idx],
          ignore_columns |>
            match(rrt_col) |>
            cellranger::num_to_letter() |>
            paste0(collapse = ", ")
        )
    )
  }

  formulas_components <- strsplit(formulas, ":", fixed = TRUE) |>
    lapply(tail, n = 1) |>
    lapply(strsplit, "*", fixed = TRUE) |>
    lapply(unlist)

  for (i in seq_along(formulas_components)) {
    components <- formulas_components[[i]]
    formula_ref <- names(formulas_components)[i]
    column_ref <- formula_ref |>
      match(rrt_col) |>
      cellranger::num_to_letter()
    if (any(missing_component <- !components %in% rsi_ave_sheets)) {
      logger::log_error(
        "Formula in column %s contains component(s) '%s' without a matching RSI or AVE sheet name." |>
          sprintf(column_ref, components[missing_component] |> paste0(collapse = ", "))
      )
      return()
    } else {
      logger::log_info(
        "Found valid formula in column %s: %s" |>
          sprintf(column_ref, formula_ref)
      )
    }
  }

  # ---------------------------------------------------------------------------------------------------------
  # Read each RSI and AVE table to determine which ones are IAV-assigning and which are not.
  # Basically, if a table has IAV fields to the right of the non-IAV fields, then it is IAV-assigning.
  # If a table has an IAV field in column A, or no IAV fields at all, then it is not IAV-assigning.
  # ---------------------------------------------------------------------------------------------------------

  rsi_ave_sheets_with_assigned_iav <- all_assigned_iav_headers <- character()
  data <- all_data_iav_headers <- list()
  for (sht in rsi_ave_sheets) {

    logger::log_info("Reading sheet name %s." |> sprintf(sht))

    first_row <- readxl::read_excel(
      path = template,
      sheet = sht,
      n_max = 1
    )

    rsi_ave_col <- substr(sht, 1,3)

    if (!rsi_ave_col %in% names(first_row)) {
      logger::log_error(
        "No %s column found in sheet %s." |>
          sprintf(rsi_ave_col, sht)
      )
      return()
    }

    empty_pos <- which(names(first_row) %in% "")
    if (length(empty_pos) && any(empty_pos < match(rsi_ave_col, names(first_row)))) {
      logger::log_error(
        "Sheet %s contains blank header(s) before the %s column." |>
          sprintf(sht, rsi_ave_col)
      )
      return()
    }

    rsi_ave_pos <- which(names(first_row) %in% rsi_ave_col)
    iav_pos <- grepl("^IAV", names(first_row), ignore.case = TRUE) |> which()
    data_pos <- setdiff(seq_len(rsi_ave_pos - 1L), c(empty_pos, iav_pos))

    if (any(missing_data_columns <- !names(first_row)[data_pos] %in% all_data_column_headers)) {
      logger::log_error(
        "Sheet %s, column header(s) do(es) not exist in RRT table : [%s]." |>
          sprintf(
            sht,
            paste0(
              names(first_row)[data_pos][missing_data_columns],
              collapse = ", "
            )
          )
      )
      return()
    }

    first_col <- readxl::read_excel(
      path = template,
      sheet = sht,
      range = readxl::cell_cols("A")
    )

    last_nonblank_row <- which(first_col[[1]] %in% "#") |> head(1)
    if (sht %in% "RSI_BGC_BEU") last_nonblank_row <- 1L

    if (!length(last_nonblank_row)) {
      logger::log_error(
        "Sheet %s contains no # at the end of the data in column A." |>
          sprintf(sht)
      )
      return()
    }

    logger::log_info(
      "Data found in row(s) 1 to %s, column(s): [%s]." |>
        sprintf(
          last_nonblank_row,
          paste0(names(first_row)[data_pos], collapse = ", ")
        )
    )

    # IAV values are "assigned" if the IAV columns come after the data columns.
    # IAV values are "referenced" if the IAV columns come before the data columns, and then they can be
    # treated like regular data columns.
    if (length(iav_pos) && !(1 %in% iav_pos)) {
      rsi_ave_sheets_with_assigned_iav <- c(rsi_ave_sheets_with_assigned_iav, sht)
      all_assigned_iav_headers <- c(all_assigned_iav_headers, names(first_row)[iav_pos])
      data[["iav"]][[sht]][["key"]] <- names(first_row)[data_pos]
      data[["iav"]][[sht]][["range"]] <- readxl::cell_limits(
        ul = c(1L,1L),
        lr = c(last_nonblank_row, rsi_ave_pos - 1L)
      )
    }

    # Store data range for further use in the next code blocks
    data[["rsi_ave"]][[sht]][["key"]] <- names(first_row)[seq_len(rsi_ave_pos - 1L)]
    data[["rsi_ave"]][[sht]][["range"]] <- readxl::cell_limits(
      ul = c(1L,1L),
      lr = c(last_nonblank_row, rsi_ave_pos)
    )

  }

  logger::log_info(
    "Found the following RSI/AVE worksheets with IAV values assigned : [%s]." |>
      sprintf(paste0(rsi_ave_sheets_with_assigned_iav, collapse = ", "))
  )

  logger::log_info(
    "Found the following RSI/AVE worksheets: [%s]" |>
      sprintf(paste0(rsi_ave_sheets, collapse = ", "))
  )

  # ---------------------------------------------------------------------------------------------------------
  # Read each of the IAV-assigning RSI and AVE tables into data.table for looking up IAV field values.
  # ---------------------------------------------------------------------------------------------------------

  # Data.table keys will be the stringified lists of non-IAV values found in each row.
  # e.g. Bgc_zone  Bgc_subzon  Bgc_vrt  Bgc_phase  Sitemc_s  Iav_strct_s  Iav_Slope_mod  Iav_Snow  Iav_Solar  RSI
  #      CDF       mm                              AS                                    1         1          0.50
  # Key would be the string "['CDF', 'mm', '', '', 'AS']"
  # rsi_ave_iav_list_dict["['CDF', 'mm', '', '', 'AS']"] = {"Iav_strct_s": "", "Iav_Slope_mod": "",
  #                                                         "Iav_Snow": "1", "Iav_Solar": "1"}

  for (sht in names(data[["iav"]])) {

    use_init <- sht %in% "RSI_BGC_BEU"

    logger::log_info(
      "Reading sheet named %s to assign IAV values to ecosystem units" |>
        sprintf(sht)
    )

    k <- data[["iav"]][[sht]][["key"]]
    r <- data[["iav"]][[sht]][["range"]]

    data[["iav"]][[sht]] <- readxl::read_excel(path = template, sheet = sht, range = r) |>
      data.table::setDT(key = k)

    if (use_init) {
      data[["iav"]][[sht]] <- data.table::rbindlist(
        list(data[["iav"]][[sht]], rsi_source[,intersect(names(rsi_source), names(data[["iav"]][[sht]])), with = FALSE]),
        use.names = TRUE,
        fill = TRUE
      ) |>
        data.table::setDT(key = k)
    }

    dup_rows <- duplicated(data[["iav"]][[sht]][, k, with = FALSE])

    if (any(dup_rows)) {
      logger::log_error(
        "Duplicated rows found in sheet %s: [%s]." |>
          sprintf(sht, paste0(which(dup_rows) + 1L, collapse = ", "))
      )
      return()
    }

  }

  # ---------------------------------------------------------------------------------------------------------
  # Read each of the RSI and AVE tables into data.table for looking up RSI or AVE values.
  # ---------------------------------------------------------------------------------------------------------

  # Data.table keys will be the stringified lists of all values found in each row.
  # e.g. Bgc_zone  Bgc_subzon  Bgc_vrt  Bgc_phase  Sitemc_s  Iav_strct_s  Iav_Slope_mod  Iav_Snow  Iav_Solar  RSI
  #      CDF       mm                              AS                                    1         1          0.50
  # Key would be the string "['CDF', 'mm', '', '', 'AS', '', '', '1', '1']"
  # rsi_ave_list_dict["['CDF', 'mm', '', '', 'AS', '', '', '1', '1']"] = 0.50

  for (sht in rsi_ave_sheets) {

    use_init <- sht %in% "RSI_BGC_BEU"

    logger::log_info(
      "Reading worksheet name %s to assign RSI/AVE values to ecosystem units" |>
        sprintf(sht)
    )

    k <- data[["rsi_ave"]][[sht]][["key"]]
    r <- data[["rsi_ave"]][[sht]][["range"]]
    data[["rsi_ave"]][[sht]] <- readxl::read_excel(path = template, sheet = sht, range = r) |>
      data.table::setDT(key = k)

    if (use_init) {
      data[["rsi_ave"]][[sht]] <- data.table::rbindlist(
        list(data[["rsi_ave"]][[sht]], rsi_source[,intersect(names(rsi_source), names(data[["rsi_ave"]][[sht]])), with = FALSE]),
        use.names = TRUE,
        fill = TRUE
      ) |>
        data.table::setDT(key = k)
    }

    iav_columns <- grep(pattern = "^IAV", x = k, ignore.case = TRUE, value = TRUE)
    if (any(missing_iav <- which(!iav_columns %in% all_assigned_iav_headers))) {
      logger::log_error(
        "In sheet %s, IAV field(s) named %s not found in any RSI/AVE sheets where IAV values assigned." |>
          sprintf(sht, paste0(iav_columns[missing_iav], collapse = ", "))
      )
      return()
    }

    dup_rows <- duplicated(data[["rsi_ave"]][[sht]][, k, with = FALSE])

    if (any(dup_rows)) {
      logger::log_error(
        "Duplicated rows found in sheet %s: [%s]." |>
          sprintf(sht, paste0(which(dup_rows) + 1L, collapse = ", "))
      )
      return()
    }

    # RSI/AVE values should always be numeric values, or blank, so we'll test them.
    val_pos <- length(data[["rsi_ave"]][[sht]])
    if (!is.numeric(val <- data[["rsi_ave"]][[sht]][[val_pos]])) {
      invalid <- !val %in% c("", NA) & as.numeric(val) %in% NA
      if (any(invalid)) {
        logger::log_error(
          "Values in RSI or AVE columns must be numeric or blank. Invalid value types found in sheet %s, rows : []." |>
            sprintf(
              sht,
              paste0(
                cellranger::num_to_letter(val_pos),
                which(invalid) + 1L,
                collapse = ", "
              )
            )
        )
        return()
      }
      # But if the RSI/AVE value is blank, assign a NA which will act as a flag later to not calculate.
      data.table::set(data[["rsi_ave"]][[sht]], j = val_pos, value = as.numeric(data[["rsi_ave"]][[sht]][[val_pos]]))
    }

    # Rename RSI/AVE to sheet name
    data.table::setnames(data[["rsi_ave"]][[sht]], names(data[["rsi_ave"]][[sht]])[val_pos], sht)

  }

  # ---------------------------------------------------------------------------------------------------------
  # Save a backup of the Excel file
  # ---------------------------------------------------------------------------------------------------------

  # bak_xlsx <- "%s_BACKUP_%s.xlsx" |>
  #   sprintf(
  #     tools::file_path_sans_ext(template),
  #     format(Sys.time(), "%Y%m%d_%H%M%S")
  #   )
  # logger::log_info("Creating backup Excel file %s." |> sprintf(bak_xlsx))
  # file.copy(from = template, to = bak_xlsx)

  # ---------------------------------------------------------------------------------------------------------
  # Read the RRT table(s) and calculate formula results and ratings for each row.
  # ---------------------------------------------------------------------------------------------------------

  logger::log_info("Reading RRT sheet name %s." |> sprintf(sheet_names[rrt_idx]))

  rrt_sheet <- readxl::read_excel(
    path = template,
    sheet = which(rrt_idx),
  ) |> data.table::setDT()

  data.table::setnames(rrm_input, match_labels(rrm_input, rrt_sheet))

  rrt_sheet <- data.table::rbindlist(
    list(rrt_sheet, rrm_input[,intersect(names(rrm_input), names(rrt_sheet)), with = FALSE]),
    use.names = TRUE,
    fill = TRUE
  )

  # Now read each RRT table and assign all of those IAV values from the IAV-assigning RSI/AVE table to each
  # RRT row.

  missing_lines <- list()
  for (sht in names(data[["iav"]])) {
    iav <- data[["iav"]][[sht]]
    # Making sure keys have the same type
    k <- data.table::key(iav)
    for (col in k) {
      if (!inherits(rrt_sheet[[col]], class(iav[[col]]))) {
        data.table::set(rrt_sheet, j = col, value = as(rrt_sheet[[col]], class(iav[[col]])))
      }
    }
    rrt_sheet <- iav[rrt_sheet, on = k]
    miss <- rrt_sheet[!iav, on = k]
    if (nrow(miss)) {
      missing_lines[["iav"]][[sht]] <- miss
    }
  }

  # Now for each RSI or AVE table, look up the RSI/AVE values.

  for (sht in names(data[["rsi_ave"]])) {
    rsi_ave <- data[["rsi_ave"]][[sht]]
    # Making sure keys have the same type
    k <- data.table::key(rsi_ave)
    for (col in k) {
      if (!inherits(rrt_sheet[[col]], class(rsi_ave[[col]]))) {
        data.table::set(rrt_sheet, j = col, value = as(rrt_sheet[[col]], class(rsi_ave[[col]])))
      }
    }
    rrt_sheet <- rsi_ave[rrt_sheet, on = k]
    miss <- rrt_sheet[!rsi_ave, on = k]
    if (nrow(miss)) {
      missing_lines[["rsi_ave"]][[sht]] <- miss
    }
  }

  rating <- function(x) {
    b <- c(-Inf, 0, 0.05, 0.25, 0.5, 0.75, Inf)
    cut(signif(x,digits=3), breaks = b,labels = c(6,5,4,3,2,1), right = TRUE) |> as.character() |> as.integer()
  }

  res <- list()
  for (fml in formulas) {
    rrt_sheet[, paste(
      c("RESULT", "RATING"),
      "FROM COLUMN",
      match(fml, rrt_col) |>
        cellranger::num_to_letter(),
      format(Sys.time(),"(%Y-%m-%d %H:%M:%S)")
    ) := {
      x <- eval(parse(text = fml))
      r <- rating(x)
      logger::log_info(
        "Processed %s rows. Found %s calculable ratings." |>
          sprintf(length(r), sum(!is.na(r)))
      )
      res[[fml]] <<- list("VALUE" = x, "RATING" = r)
      list(x, r)
    }]
  }

  # # Save back to xlsx file (writing back is a more CPU expensive operation in R)
  # wb <- openxlsx::loadWorkbook(template)
  #
  # openxlsx::writeData(
  #   wb = wb,
  #   sheet = which(rrt_idx),
  #   startCol = length(rrt_col) + 1L,
  #   keepNA = TRUE,
  #   na.string = "",
  #   x = rrt_sheet[,(length(rrt_sheet)-length(formulas)*2+1):length(rrt_sheet), with = FALSE]
  # )
  #
  # openxlsx::saveWorkbook(wb, template, overwrite = TRUE)

  # ---------------------------------------------------------------------------------------------------------
  # Add new rows to the RSI/AVE tables for missing combinations from the RRT table, if needed.
  # ---------------------------------------------------------------------------------------------------------

  # If there were any RRT rows with no matching rows in an IAV-assigning RSI/AVE worksheet, we will add new rows
  # to that RSI/AVE worksheet and then finish updating the spreadsheet.
  # Then the user must go into Excel and add new IAV values to these new rows in the IAV-assigning RSI/AVE worksheet.
  # The IAV-assigning RSI/AVE worksheets must be completed before we can add new rows to any IAV-referencing RSI/AVE
  # worksheets. Otherwise we would end up adding unnecessary new rows to the IAV-referencing worksheets with empty
  # strings in the IAV fields.

  # Use missing_lines, no R lib to insert rows in excel files at the moment

  dt_calc_script_elapsed <- Sys.time() - dt_calc_script_start
  logger::log_info("Script complete after %s" |> sprintf(format(dt_calc_script_elapsed)))

  structure(
    if (output == "full") rrt_sheet else {res},
    missing_lines = if (length(missing_lines)) {missing_lines},
    class = c("rrm_calc_ratings", class(rrt_sheet))
  )

}

#' Extract missing lines from the result of `rrm_calc_ratings`.
#' @param x Result of `rrm_calc_ratings`.
#' @return A list of missing lines by sheet or `NULL` if none.
#' @rdname rrm_calc_ratings
#' @export
rrm_missing_lines <- function(x) {
  if (inherits(x, "rrm_calc_ratings")) {
    attr(x, "missing_lines")
  }
}


#' Calculate seasonal RRM ratings for moose or grizzly bear from Excel templates
#'
#' Encapsulates the RSI source sheet preparation and seasonal template loop
#' around [rrm_calc_ratings()], appending `<CODE>_6C` and `<CODE>_RSI` columns
#' to a copy of `export_dt` (ready for [merge_rrm_on_cells_duckdb()] or
#' [merge_rrm_on_vri_duckdb()]).
#'
#' @param export_dt A `data.frame` or `data.table` produced by
#'   [create_RRM_ecosystem_moose_duckdb()] or [create_RRM_ecosystem_bear_duckdb()].
#' @param rsi_source Character path to the species RSI Excel workbook.
#' @param templates Named list of RRM Excel template paths, e.g.
#'   `list(MALAN_GFD = "...", MALAN_WFD = "...", MALAN_WST = "...")` for moose
#'   or `list(MURAR_PEFD = "...", MURAR_PLFD = "...", MURAR_SFD = "...",
#'   MURAR_FFD = "...", MURAR_HI = "...")` for bear. `NULL` entries are skipped
#'   so a subset of seasons can be run.
#' @param animal Character; `"moose"` or `"bear"`.
#' @return A `data.table` copy of `export_dt` with `<CODE>_6C` and `<CODE>_RSI`
#'   columns added for each provided template.
#' @export
calc_rrm_species_ratings <- function(export_dt,
                                     rsi_source,
                                     templates,
                                     animal = c("moose", "bear")) {
  animal <- match.arg(animal)
  stopifnot(is.data.frame(export_dt))
  if (is.null(rsi_source) || !is.character(rsi_source) || length(rsi_source) != 1L || !file.exists(rsi_source)) {
    stop(sprintf("`rsi_source` Excel file not found for %s: %s", animal, paste(rsi_source, collapse = "")), call. = FALSE)
  }
  if (!is.list(templates) || is.null(names(templates)) || any(!nzchar(names(templates)))) {
    stop("`templates` must be a named list of Excel template paths (e.g. list(MALAN_GFD = '...')).", call. = FALSE)
  }

  active_templates <- Filter(function(p) !is.null(p) && is.character(p) && nzchar(p), templates)
  if (length(active_templates) == 0L) {
    stop(sprintf("No template paths provided in `templates` for %s.", animal), call. = FALSE)
  }
  missing_files <- names(active_templates)[!vapply(active_templates, file.exists, logical(1))]
  if (length(missing_files) > 0L) {
    stop(
      sprintf(
        "Missing RRM template file(s) for %s: %s",
        animal,
        paste(sprintf("%s (%s)", missing_files, unlist(active_templates[missing_files])), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  base_dt <- data.table::copy(data.table::as.data.table(export_dt))

  # Build unique BGC x BEU key table for joining initial RSI ratings
  rsi_bgc_beu <- unique(base_dt[, list(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC)])[
    order(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC)
  ]
  data.table::set(rsi_bgc_beu, j = "BGC_VRT",   value = data.table::fifelse(is.na(rsi_bgc_beu$BGC_VRT),   "", as.character(rsi_bgc_beu$BGC_VRT)))
  data.table::set(rsi_bgc_beu, j = "BGC_PHASE", value = data.table::fifelse(is.na(rsi_bgc_beu$BGC_PHASE), "", as.character(rsi_bgc_beu$BGC_PHASE)))
  data.table::setkey(rsi_bgc_beu, BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC)

  rating_sheet <- grep("rating", readxl::excel_sheets(rsi_source), value = TRUE, ignore.case = TRUE)[1L]
  if (is.na(rating_sheet)) {
    stop(sprintf("No sheet matching 'rating' found in %s.", rsi_source), call. = FALSE)
  }
  rsi_rating <- data.table::as.data.table(readxl::read_xlsx(rsi_source, rating_sheet))
  data.table::set(rsi_rating, j = "BGC_VRT",   value = data.table::fifelse(is.na(rsi_rating$BGC_VRT),   "", as.character(rsi_rating$BGC_VRT)))
  data.table::set(rsi_rating, j = "BGC_PHASE", value = data.table::fifelse(is.na(rsi_rating$BGC_PHASE), "", as.character(rsi_rating$BGC_PHASE)))
  data.table::setkey(rsi_rating, BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_Mapcode)

  no_match <- rsi_bgc_beu[!rsi_rating][, data.table::key(rsi_bgc_beu), with = FALSE]
  if (nrow(no_match) > 0L) {
    logger::log_warn("{animal}: {nrow(no_match)} BGC/BEU combinations have no matching RSI rating in '{basename(rsi_source)}'.")
  }

  if (animal == "moose") {
    rsi_cols <- grep("_RSI$", names(rsi_rating), value = TRUE)
    opt_cols <- grep("_Optimal Structural Stage$", names(rsi_rating), value = TRUE)
    init_list <- mapply(
      function(x, y) {
        res <- rsi_rating[rsi_bgc_beu]
        res[, list(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC = BEU_Mapcode, Iav_strct_d = res[[y]], RSI = res[[x]])]
      },
      rsi_cols, opt_cols,
      SIMPLIFY = FALSE
    )
    names(init_list) <- rsi_cols |>
      tolower() |> gsub("_rsi", "", x = _) |> trimws() |> gsub("\\s+", "_", x = _) |>
      paste("moose", ... = _, sep = "_")

    season_map <- c(
      MALAN_GFD = "moose_growing_season_forage",
      MALAN_WFD = "moose_winter_forage",
      MALAN_WST = "moose_winter_shelter"
    )
  } else {
    rsi_cols <- grep("^Grizzly_RSI", names(rsi_rating), value = TRUE)
    sts_cols <- grep("^Grizzly_IAV_Structural", names(rsi_rating), value = TRUE)
    mod_cols <- grep("^Grizzly_IAV_Site Modifier", names(rsi_rating), value = TRUE)
    if (length(mod_cols) == length(rsi_cols)) {
      init_list <- mapply(
        function(x, y, z) {
          res <- rsi_rating[rsi_bgc_beu]
          res[, list(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC = BEU_Mapcode,
                     Iav_strct_d = res[[y]], Iav_slope_mod = res[[z]], RSI = res[[x]])]
        },
        rsi_cols, sts_cols, mod_cols,
        SIMPLIFY = FALSE
      )
    } else {
      init_list <- mapply(
        function(x, y) {
          res <- rsi_rating[rsi_bgc_beu]
          res[, list(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEUMC = BEU_Mapcode,
                     Iav_strct_d = res[[y]], RSI = res[[x]])]
        },
        rsi_cols, sts_cols,
        SIMPLIFY = FALSE
      )
    }
    names(init_list) <- rsi_cols |>
      tolower() |> gsub("^grizzly_rsi_", "", x = _) |> trimws() |> gsub("\\s+", "_", x = _) |>
      paste("grizzly", ... = _, sep = "_")

    season_map <- c(
      MURAR_PEFD = "grizzly_early_spring_forage",
      MURAR_PLFD = "grizzly_late_spring_forage",
      MURAR_SFD  = "grizzly_summer_forage",
      MURAR_FFD  = "grizzly_fall_forage",
      MURAR_HI   = "grizzly_hibernation"
    )
  }

  rated_dt <- data.table::copy(base_dt)
  for (code in names(active_templates)) {
    init_key <- season_map[[code]]
    if (is.null(init_key) || !init_key %in% names(init_list)) {
      stop(
        sprintf(
          "Unknown template key '%s' for %s (expected one of: %s).",
          code, animal, paste(names(season_map), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    # Pass a copy so rrm_calc_ratings() in-place column renames do not affect subsequent seasons
    calc_res <- rrm_calc_ratings(
      rrm_input  = data.table::copy(base_dt),
      template   = active_templates[[code]],
      rsi_source = init_list[[init_key]]
    )
    miss <- rrm_missing_lines(calc_res)
    if (!is.null(miss)) {
      logger::log_warn("{animal} {code}: missing lookup lines detected in RRM template.")
    }
    data.table::set(rated_dt, j = paste0(code, "_6C"),  value = calc_res[[1L]]$RATING)
    data.table::set(rated_dt, j = paste0(code, "_RSI"), value = calc_res[[1L]]$VALUE)
  }

  rated_dt
}
