#' @title DETER - Forest Degradation in the Brazilian Amazon, Cerrado and Pantanal
#'
#' @description Loads data on changes in forest cover and vegetation detected by DETER,
#' across four biome/coverage products: the Legal Amazon, the Cerrado biome, the Pantanal
#' biome, and non-forest areas within the Legal Amazon.
#'
#' @param dataset A dataset name ("deter_amz", "deter_cerrado", "deter_pantanal",
#' "deter_non_forest") with information about the Legal Amazon, Cerrado, Pantanal, and
#' non-forest areas within the Legal Amazon, respectively. Note that the raw source data
#' uses different class-name vocabularies across these four products (upper-snake-case
#' codes for deter_amz/deter_cerrado, e.g. "DESMATAMENTO_CR"; lowercase Portuguese labels
#' for deter_pantanal/deter_non_forest, e.g. "cicatriz de queimada") -- this is not
#' normalized by \code{load_deter()}, the returned \code{alert_type} column keeps
#' whichever vocabulary the source used for that biome.
#' @inheritParams load_baci
#'
#' @return An \code{sf} object with one row per alert and municipality.
#' Every product is cut at the boundaries of the package's municipal mesh, so
#' all of them share one geography. \code{intersection_area_m2} (and
#' \code{area}, the same value as a \code{units} object) is the area of the
#' alert inside that municipality; \code{source_area_m2} is the area of the
#' source polygon, repeated for every municipality it reaches and therefore
#' not additive. Both are measured on the geometry in IBGE's equal-area Albers
#' projection, in square metres. \code{is_sliver} flags pieces under
#' 1,000 square metres or under 0.1\% of the source polygon: they count in
#' area sums but should not count as an alert in that municipality. An alert
#' that reaches no municipality is kept once with missing municipality fields.
#'
#' \code{alert_id} is the source's identifier: the UUID for
#' \code{"deter_pantanal"} and \code{"deter_non_forest"}, the FID for
#' \code{"deter_amz"} and \code{"deter_cerrado"}, which have no UUID.
#'
#' \code{"deter_amz"} and \code{"deter_cerrado"} are published by INPE
#' already cut by INPE's own municipal boundaries, one row per
#' alert-municipality part, with nothing linking the parts of one alert. For
#' them the source polygon is that part, and the municipality INPE declares is
#' kept in \code{code_muni_source}; \code{muni_divergent} is \code{TRUE}
#' where it differs from the municipality found with the package's mesh. The
#' other two products declare no municipality, so both columns are missing.
#'
#' Treated geometries are cut in the equal-area projection and returned in
#' SIRGAS 2000 (EPSG:4674); raw output is returned as published.
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated DETER Amazon data
#' deter_amz <- load_deter(
#'   dataset = "deter_amz",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
#'
#' # download treated DETER Cerrado data
#' deter_cerrado <- load_deter(
#'   dataset = "deter_cerrado",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
#'
#' # download treated DETER Pantanal data
#' deter_pantanal <- load_deter(
#'   dataset = "deter_pantanal",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
#'
#' # download treated DETER non-forest (Legal Amazon) data
#' deter_non_forest <- load_deter(
#'   dataset = "deter_non_forest",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
#'
#' @export

load_deter <- function(dataset, raw_data = FALSE,
                       language = "eng") {
  ###########################
  ## Bind Global Variables ##
  ###########################

  .data <- view_date <- name_muni <- code_muni <- sensor <- satellite <- abbrev_state <- NULL
  uc <- classname <- path_row <- area <- quadrant <- geometry <- id_alerta <- NULL
  source_area_m2 <- intersection_area_m2 <- NULL
  code_muni_fonte <- muni_divergent <- is_sliver <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "deter"
  param$dataset <- dataset
  param$language <- language
  param$raw_data <- raw_data

  # check if dataset is valid
  check_params(param)

  #################
  ## Downloading ##
  #################

  dat <- external_download(
    dataset = param$dataset,
    source = param$source
  )

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Engineering ##
  ######################

  dat <- dat %>%
    janitor::clean_names() %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.character),
        ~ stringi::stri_trans_general(., id = "Latin-ASCII")
      )
    )

  # FRAGILE: deter_pantanal and deter_non_forest ship the class column as
  # CLASS_NAME (class_name after clean_names()), not CLASSNAME like
  # deter_amz and deter_cerrado do -- confirmed live during the 2026-10
  # onboarding (without this rename the select() below silently drops
  # alert_type for those two: classname is bound to NULL above, which
  # tidyselect reads as "select nothing" rather than as a missing column,
  # so the output looked fine except for one vanished column). If
  # TerraBrasilis ever renames the column again, or a fifth DETER product
  # ships yet another spelling, this check doesn't widen itself -- it only
  # recognizes exactly "class_name" vs "classname".
  if ("class_name" %in% names(dat) && !("classname" %in% names(dat))) {
    dat <- dplyr::rename(dat, classname = "class_name")
  }
  # FRAGILE: the alert identifier comes from the source, so that it survives
  # a new download. deter_pantanal and deter_non_forest carry a UUID, unique
  # per alert. deter_amz and deter_cerrado have none, only FID, unique per row
  # (checked live 2026-12-12) but shaped like "10000_hist" or "9_curr": it
  # names a partition of INPE's database, so an alert that moves from the
  # current to the historical partition may get a new FID. Not checked across
  # downloads.
  if ("uuid" %in% names(dat)) {
    dat$id_alerta <- as.character(dat$uuid)
  } else if ("fid" %in% names(dat)) {
    dat$id_alerta <- as.character(dat$fid)
  } else {
    stop("The DETER file has neither a UUID nor a FID column to identify its alerts.", call. = FALSE)
  }

  # FRAGILE: deter_amz and deter_cerrado declare, for each row, the
  # municipality INPE assigned it (GEOCODIBGE). It is kept as
  # `code_muni_fonte`, next to the municipality found with the package's mesh.
  # The other two products declare none. If INPE renames the column, the
  # declared municipality goes missing: warn instead of losing it silently.
  if ("geocodibge" %in% names(dat)) {
    dat$code_muni_fonte <- suppressWarnings(as.numeric(dat$geocodibge))
  } else {
    if (param$dataset %in% c("deter_amz", "deter_cerrado")) {
      warning(
        "The ", param$dataset, " file has no GEOCODIBGE column: ",
        "the municipality declared by INPE is not available.",
        call. = FALSE
      )
    }
    dat$code_muni_fonte <- NA_real_
  }

  # Loading municipal map data
  geo_br <- external_download(
    dataset = "geo_municipalities",
    source = "internal"
  )

  ################################
  ## Municipality of each alert ##
  ################################

  # The package's shared framework for polygon sources (R/municipal_overlay.R):
  # every alert is cut at the boundaries of the package's municipal mesh, in
  # IBGE's equal-area Albers CRS, giving one row per alert-municipality pair
  # with `source_area_m2` (the whole source polygon), `intersection_area_m2`
  # (the part inside the municipality) and `is_sliver`.
  #
  # FRAGILE: what a "source polygon" is differs between the products.
  # deter_pantanal and deter_non_forest publish whole alerts. deter_amz and
  # deter_cerrado publish each alert already cut by INPE's own municipal
  # boundaries, one row per alert-municipality part, with nothing linking the
  # parts of one alert (no UUID or AREATOTKM). For those two the source
  # polygon is the part: `source_area_m2` is its area, and cutting it again
  # with the package's mesh splits it only where INPE's boundaries and the
  # package's disagree. `muni_divergent` marks the rows whose municipality
  # differs from the one INPE declares. Measured live 2026-12-12: 18,421 of
  # deter_amz's 484,797 output rows diverge (5,131 km2, 1.89% of the area;
  # 2,684 of them are slivers), and 4,436 of deter_cerrado's 141,138 (301 km2,
  # 0.61%; 1,625 slivers). Count alerts with alert_id, never rows.
  #
  # History of the CRS, kept here because it changed this function's output:
  # until 2026-10-08 the overlay used a hardcoded string that was IBGE's
  # non-equal-area "SIRGAS 2000 / Brazil Polyconic" (EPSG:5880) with its
  # ellipsoid mistyped to the legacy preset "aust_SA". It biased `area` by up
  # to +5% west of -70 degrees without ever erroring (see NEWS.md).
  dat <- municipal_overlay(dat, geo_br, id_column = "id_alerta")
  dat$muni_divergent <- municipal_divergence(dat$code_muni, dat$code_muni_fonte)

  # `area` is the column this function has always returned: the area of the
  # alert inside the municipality, as a units object.
  dat$area <- units::set_units(dat$intersection_area_m2, "m^2")

  dat <- dat %>%
    dplyr::select(
      view_date, name_muni, code_muni, abbrev_state, classname,
      code_muni_fonte, muni_divergent, area, source_area_m2,
      intersection_area_m2, is_sliver, geometry, id_alerta
    )

  ###################
  ## Renaming Data ##
  ###################

  if (param$language == "pt") {
    dat_mod <- dat %>%
      dplyr::rename(
        "data" = view_date,
        "municipio" = name_muni,
        "cod_municipio" = code_muni,
        "uf" = abbrev_state,
        "tipo_de_alerta" = classname,
        "cod_municipio_fonte" = code_muni_fonte,
        "divergencia_municipio" = muni_divergent,
        "area_fonte_m2" = source_area_m2,
        "area_intersecao_m2" = intersection_area_m2,
        "e_lasca" = is_sliver
      )
  }

  if (param$language == "eng") {
    dat_mod <- dat %>%
      dplyr::rename(
        "date" = view_date,
        "municipality" = name_muni,
        "municipality_code" = code_muni,
        "state" = abbrev_state,
        "code_muni_source" = code_muni_fonte,
        "alert_id" = id_alerta,
        "alert_type" = classname
      )
  }

  #################
  ## Return Data ##
  #################

  return(dat_mod)
}
