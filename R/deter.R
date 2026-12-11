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
#' \code{intersection_area_m2} (and \code{area}, the same value as a
#' \code{units} object) is the area of the alert inside that municipality;
#' \code{source_area_m2} is the area of the whole alert, repeated for every
#' municipality it reaches and therefore not additive. Both are measured on
#' the geometry in IBGE's equal-area Albers projection, in square metres.
#'
#' The municipality comes from the source whenever the source provides it.
#' \code{"deter_amz"} and \code{"deter_cerrado"} are published by INPE
#' already cut by municipality, so the municipality is the one INPE declares
#' and no spatial intersection is made. Those files do not tell which rows are
#' parts of the same alert: \code{source_area_m2} is missing for them and
#' \code{alert_id} identifies an alert-municipality part.
#' \code{"deter_pantanal"} and \code{"deter_non_forest"} carry no
#' municipality, so each alert is cut at the boundaries of the package's
#' municipal mesh; \code{alert_id} identifies the alert, \code{source_uuid}
#' keeps the source's own identifier, and an alert that reaches no
#' municipality is kept once with missing municipality fields.
#'
#' Treated geometries are returned in the equal-area projection; raw output
#' is returned as published.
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
  if ("uuid" %in% names(dat)) {
    dat <- dplyr::rename(dat, source_uuid = "uuid")
  }

  # Row number of the source file: identifies each source row in the output.
  dat <- dat %>%
    dplyr::mutate(id_alerta = dplyr::row_number())

  # Loading municipal map data
  geo_br <- external_download(
    dataset = "geo_municipalities",
    source = "internal"
  )

  ################################
  ## Municipality of each alert ##
  ################################

  # Both paths below are the package's shared framework for polygon sources
  # (R/municipal_overlay.R): geometries projected to IBGE's equal-area Albers
  # CRS, one row per alert-municipality pair, `source_area_m2` for the whole
  # alert and `intersection_area_m2` for the part inside the municipality.
  #
  # History of the CRS, kept here because it changed this function's output:
  # until 2026-10-08 the overlay used a hardcoded string that was IBGE's
  # non-equal-area "SIRGAS 2000 / Brazil Polyconic" (EPSG:5880) with its
  # ellipsoid mistyped to the legacy preset "aust_SA". It biased `area` by up
  # to +5% west of -70 degrees without ever erroring (see NEWS.md).

  if ("geocodibge" %in% names(dat)) {
    # FRAGILE: deter_amz and deter_cerrado are published by INPE already cut
    # by municipality: each source row is the part of an alert inside one
    # municipality, with that municipality's IBGE code in GEOCODIBGE and the
    # area of the part in AREAMUNKM. The source's own cut is used and nothing
    # is intersected here. Verified live 2026-12-08: the geometry area equals
    # AREAMUNKM in 473,411 of deter_amz's 473,418 rows and in all 136,955 of
    # deter_cerrado's. Nothing in these files tells which rows are parts of
    # the same alert (no UUID, no AREATOTKM; FID is unique per row), so the
    # whole alert cannot be rebuilt: `source_area_m2` is missing for these two
    # datasets and `alert_id` identifies a source row, i.e. an
    # alert-municipality part, not an alert. This branch is chosen by the
    # presence of the GEOCODIBGE column: if INPE renames it, the function
    # falls back to cutting the rows with the package's mesh without warning.
    # INPE's municipal boundaries are not the package's: re-cutting
    # deter_cerrado with IBGE's 2020 mesh puts 0.6% of the area (290 of
    # 49,300 km2) in a municipality other than the one INPE declares.
    dat <- municipal_fields_from_code(dat, geo_br, code_muni = dat$geocodibge)
  } else {
    # FRAGILE: deter_pantanal and deter_non_forest carry no municipality, so
    # each alert is cut at the municipal boundaries of the package's mesh. An
    # alert that crosses a boundary becomes one row per municipality: count
    # alerts with alert_id (or source_uuid), never rows. `source_area_m2` is
    # measured on the geometry; verified live 2026-12-08 that it equals the
    # source's own AREA_KM in every row of both datasets. An alert that
    # reaches no municipality (2 of deter_pantanal's 24,545 on that date) is
    # kept once with missing municipality fields.
    dat <- municipal_overlay(dat, geo_br, id_column = "id_alerta")
  }

  # `area` is the column this function has always returned: the area of the
  # alert inside the municipality, as a units object.
  dat$area <- units::set_units(dat$intersection_area_m2, "m^2")

  dat <- dat %>%
    dplyr::select(
      view_date, name_muni, code_muni, abbrev_state, classname,
      area, source_area_m2, intersection_area_m2, geometry, id_alerta,
      dplyr::any_of("source_uuid")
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
        "area_fonte_m2" = source_area_m2,
        "area_intersecao_m2" = intersection_area_m2
      )
  }

  if (param$language == "eng") {
    dat_mod <- dat %>%
      dplyr::rename(
        "date" = view_date,
        "municipality" = name_muni,
        "municipality_code" = code_muni,
        "state" = abbrev_state,
        "alert_id" = id_alerta,
        "alert_type" = classname
      )
  }

  #################
  ## Return Data ##
  #################

  return(dat_mod)
}
