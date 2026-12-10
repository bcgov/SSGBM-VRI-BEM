#' Compute slope, aspect, and terrain roughness from elevation by polygon
#'
#' This function overlays the user-specified polygon feature class with terrain
#' rasters derived from elevation to add mean aspect, mean slope, mean terrain
#' roughness index, and slope modifiers to the polygon attributes.
#'
#' @param elev_raster SpatRaster object that represent the elevation
#' @param vri_bem sf object containing VRI-BEM
#' @param elevation_threshold numeric elevation threshold used to create above elevation indicator (`ABOVE_ELEV_THOLD`)
#' @param terrain_raster Optional SpatRaster that contains `slope` and `aspect`
#'   computed in radians. If `TRI` is absent it is derived from `elev_raster`
#'   automatically.
#' @return VRI-BEM augmented of the following variables: `MEAN_ASP`,
#'   `MEAN_SLOPE`, `MEAN_TRI`, `SLOPE_MOD`, and `ABOVE_ELEV_THOLD`.
#' @details
#' Aspect, slope, and terrain roughness index are calculated by extracting the
#' information from terrain rasters derived from the elevation raster.
#'
#' Based on whether the the elevation is above the selected threshold then ABOLVE_ELEV_THOLD is created with either "Y" or "N".
#'
#' The SLOPE_MOD is then defined using the following logic:
#'  * k - _cool aspect_:  if aspect is 285-359 or 0-134 AND slope is 25%-100% (except in CWH and MH zones, it's 35%-100%)
#'  * q - _very steep cool aspect_:  if aspect is 285-359 or 0-134 AND slope > 100%
#'  * w - _warm aspect_:  if aspect is 135-284 AND slope is 25%-100% (except in CWH and MH zones, it's 35%-100%)
#'  * z - _very steep warm aspect_: if aspect is 135-284 AND slope > 100%
#'
#' @import data.table
#' @importFrom terra extract terrain `add<-` vect
#' @export
#'
merge_elevation_raster_on_sf <- function(elev_raster, vri_bem, elevation_threshold = 1500, terrain_raster = NULL) {

  vri_bem <- downscale_elevation(elev_raster = elev_raster,
                                 vri_bem = vri_bem,
                                 terrain_raster = terrain_raster)

  vri_bem <- compute_elevation_ind_and_slope_mod(vri_bem,
                                                 elevation_threshold = elevation_threshold)

  return(sf::st_as_sf(vri_bem))

}


downscale_elevation <- function(elev_raster, vri_bem, terrain_raster = NULL) {
  if (FALSE) {
    .<-aspect<-BEUMC_S1<-BEUMC_S2<-BEUMC_S3<-BGC_ZONE<-dem<-ID<-MEAN_ASP<-MEAN_SLOPE<-slope<-
      TRI<-MEAN_TRI<-SLOPE_MOD<-NULL
  }

  # Compute slope, aspect, and terrain roughness ----
  terrain_raster <- prepare_terrain_raster(elev_raster = elev_raster, terrain_raster = terrain_raster)

  # Combine elevation, slope, aspect, and TRI into one layered raster
  add(terrain_raster) <- elev_raster

  # Extract raster values for each of vri_bem polygons ----
  # ARCGIS default aspect for flat slope is -1 (not exactly north) degree (we use radians for sin and cos so 6.265732 radiants)  whereas in terra it's 90 degree (east)
  # we excluded all points that had a slope of 0 when computing the mean aspect to avoid creating bias towards the default value when the slope is 0 (in rivers for example)
  # compute mean slope in pct (0 degree is 0% and 90 degree is 100%) by vri_bem
  # compute mean aspect using circular mean by vri_bem and converting to positive degrees ( to 360)
  vg <- sf::st_geometry(vri_bem)

  felev <- function(i) {
    constant1 <- 57.29578 / 90 * 100
    data.table::setDT(
      terra::extract(
        terrain_raster,
        terra::vect(vg[i]),
      )
    )[, .(
      ELEV = mean(dem, na.rm = TRUE),
      MEAN_SLOPE = mean(slope, na.rm = TRUE ) * constant1,
      MEAN_TRI = mean(TRI, na.rm = TRUE),
      MEAN_ASP = {zslope <- slope > 0; zslope_sum <- sum(zslope, na.rm = T); (
        (
          atan2(
            sum(sin(aspect) * zslope, na.rm = T)/zslope_sum,
            sum(cos(aspect) * zslope, na.rm = T)/zslope_sum
          ) * 57.29578
        ) + 360) %% 360
      }
    ),
      by = .(vri_bem_index = as.integer(ID))
    ][, vri_bem_index := i]
  }

  if (Sys.info()[["sysname"]] == "Windows") {
    mean_raster_by_vri_bem <- felev(seq_along(vg))
  } else {
    mc.cores <- getOption("mc.cores", parallel::detectCores())
    grp <- split(seq_along(vg), ceiling(seq_along(vg)/(length(vg) %/% mc.cores + 1)))
    mean_raster_by_vri_bem <- parallel::mclapply(grp, felev, mc.cores = mc.cores) |>
      data.table::rbindlist(use.names = TRUE, fill = TRUE)
  }

  data.table::setDT(vri_bem)

  # Merge info into VRI-BEM ----
  for (variable in c("ELEV", "MEAN_SLOPE", "MEAN_TRI", "MEAN_ASP")) {
    # remove variables if they already exist in vri_bem
    if (!is.null(vri_bem[[variable]])){
      set(vri_bem, j = variable, value = NULL)
    }

    # Add variables to vri_bem
    set(vri_bem, i = mean_raster_by_vri_bem[["vri_bem_index"]], j = variable, value = mean_raster_by_vri_bem[[variable]])
  }

  which_no_elev <- which(is.na(vri_bem[["ELEV"]]))
  if (length(which_no_elev) > 0) {
    warning("could not calculate elevation for the following lines : ", paste(which_no_elev, collapse = ", "))
  }

  return(vri_bem)
}

compute_elevation_ind_and_slope_mod <- function(vri_bem, elevation_threshold) {
  # Create elevation above threshold indicator ----
  if (!is.null(vri_bem[["ABOVE_ELEV_THOLD"]])){
    set(vri_bem, j = "ABOVE_ELEV_THOLD", value = NULL)
  }
  value_map <- c("N", "Y")
  set(vri_bem, j = "ABOVE_ELEV_THOLD", value = value_map[(vri_bem[["ELEV"]] > elevation_threshold) + 1])

  # Create elevation band categories (2026) ----
  vri_bem[, ELEV_BAND := data.table::fcase(
    ELEV <= 1200, "0-1200",
    ELEV <= 1500, "1201-1500",
    ELEV >  1500, "1501+",
    default = NA_character_
  )]

  # Create cardinal aspect categories (Flat when slope < 10%) ----
  vri_bem[, ASPECT_CAT := data.table::fcase(
    MEAN_SLOPE < 10, "Flat",
    MEAN_ASP > 315 | MEAN_ASP < 45, "North",
    MEAN_ASP < 135, "East",
    MEAN_ASP < 225, "South",
    MEAN_ASP <= 315, "West",
    default = NA_character_
  )]

  # Create slope breakdown categories (2026) ----
  vri_bem[, SLOPE_CAT := data.table::fcase(
    MEAN_SLOPE < 10, "Flat",
    MEAN_SLOPE <= 40, "VL",
    MEAN_SLOPE <= 60, "L",
    MEAN_SLOPE <= 100, "M",
    MEAN_SLOPE > 100, "H-VH",
    default = NA_character_
  )]


  # Populate SLOPE_MOD field ----
  ## "k" (cool aspect) if aspect is 285-359 or 0-134 AND slope is 25%-100% (except in CWH and MH zones, it's 35%-100%)
  ## "q" (very steep cool aspect) if aspect is 285-359 or 0-134 AND slope > 100%
  ## "w" (warm aspect) if aspect is 135-284 AND slope is 25%-100% (except in CWH and MH zones, it's 35%-100%)
  ## "z" (very steep warm aspect) if aspect is 135-284 AND slope > 100%


  set(vri_bem, j = "SLOPE_MOD", value = NA_character_)

  no_slope_mod_MC <- c("LL","LS","LA","La","OW","Pd","PD","RE","RI","Ri","Wa","WE","Wm","Ww","Ws","WL")
  vri_bem[!is.na(MEAN_SLOPE) & !is.na(MEAN_ASP) & !BEUMC_S1 %in% no_slope_mod_MC & !BEUMC_S2 %in% no_slope_mod_MC & !BEUMC_S3 %in% no_slope_mod_MC,
          SLOPE_MOD:=fcase(BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE >= 10 & MEAN_SLOPE < 35), "j",
                           BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE >= 35 & MEAN_SLOPE <= 100), "k",
                           BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE > 100), "q",

                           BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE >= 10 & MEAN_SLOPE < 35), "j",
                           BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE >= 35 & MEAN_SLOPE <= 100), "w",
                           BGC_ZONE %in% c("CWH", "MH") & (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE > 100), "z",

                           (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE >= 10 & MEAN_SLOPE < 25), "j",
                           (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE >= 25 & MEAN_SLOPE <= 100), "k",
                           (MEAN_ASP >= 285 | MEAN_ASP <= 134) & (MEAN_SLOPE > 100), "q",

                           (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE >= 10 & MEAN_SLOPE < 25), "j",
                           (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE >= 25 & MEAN_SLOPE <= 100), "w",
                           (MEAN_ASP >= 135 & MEAN_ASP <= 284) & (MEAN_SLOPE > 100), "z",

                           default = NA_character_)]

  return(vri_bem)

}