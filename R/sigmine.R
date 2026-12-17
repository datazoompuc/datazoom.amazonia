#' @title SIGMINE - Mining Geographic Information System
#'
#' @description Loads the registry of mining processes maintained by Brazil's National Mining Agency (ANM). Each record is a polygon. \code{"sigmine_active"} covers active processes in any phase (research authorizations, mining concessions, licensing, among others), not only mines in operation; \code{"sigmine_inactive"} covers processes that are no longer active.
#'
#' @param dataset A dataset name ("sigmine_active" or "sigmine_inactive"). Note that "sigmine_inactive" has fewer columns available than "sigmine_active" (no mineral, company, phase, last event, or state information at the source) -- this reflects what ANM publishes for closed/inactive processes, not a limitation of this function.
#' @inheritParams load_baci
#' @param geo_level A \code{string} that defines the geographic level of the data. Can be "state" or "municipality". With "state" (the default) there is no aggregation and no spatial join: the function returns one row per polygon, with the state reported at the source. With "municipality" each process is assigned to the municipality that contains the centroid of its polygon, and the result has one row per process and no geometry. Ignored when \code{raw_data = TRUE}.
#'
#' @details With \code{raw_data = TRUE} the function returns the ANM shapefile as published (an \code{sf} object), with only the column names cleaned; \code{geo_level} and \code{language} are ignored. With \code{raw_data = FALSE} the columns are renamed according to \code{language}, the area is converted from hectares (\code{area_ha}) to square meters (\code{area_m2}) and, for "sigmine_active", fields registered as "DADO NAO CADASTRADO" at the source become \code{NA}. The process description column (\code{ds_processo} in the ANM file) is returned as \code{process_description} when \code{language = "eng"} and as \code{descricao_processo} when \code{language = "pt"}. A process can appear in more than one polygon of the ANM file: in the October 2026 data, 4,028 of the 261,025 active processes (1.5%) and 7,447 of the 652,652 inactive ones (1.1%) have more than one polygon. With \code{geo_level = "state"} every polygon is a row; with \code{"municipality"} only the first polygon of each process is kept (see Value).
#'
#' @return An \code{sf} object (one row per polygon, with a \code{geometry} column) when \code{raw_data = TRUE} or \code{geo_level = "state"}; a \code{tibble} without geometry (one row per process) when \code{geo_level = "municipality"}. At the municipality level, \code{area_m2} is the area of the polygon kept for each process, not the sum of all its polygons, and processes whose centroid falls outside every municipality are kept with missing municipality fields. Because only the first polygon is kept, the total area of the active processes is understated by about 1.2% (the area of the other polygons of the same process is dropped), and in the October 2026 data 2,691 of the 261,025 active processes (about 1%) have a missing municipality.
#'
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated active mining data in portuguese, by state
#' mining_active <- load_sigmine(
#'   dataset = "sigmine_active",
#'   raw_data = FALSE,
#'   geo_level = "state",
#'   language = "pt"
#' )
#'
#' # download treated active mining data in portuguese, by municipality
#' mining_active_munic <- load_sigmine(
#'   dataset = "sigmine_active",
#'   raw_data = FALSE,
#'   geo_level = "municipality",
#'   language = "pt"
#' )
#'
#' # download treated inactive (closed) mining data, by municipality
#' mining_inactive_munic <- load_sigmine(
#'   dataset = "sigmine_inactive",
#'   raw_data = FALSE,
#'   geo_level = "municipality",
#'   language = "pt"
#' )
#'
#' # download the raw ANM shapefile for the inactive processes
#' mining_inactive_raw <- load_sigmine(
#'   dataset = "sigmine_inactive",
#'   raw_data = TRUE
#' )
#'
#' @export

load_sigmine <- function(dataset = "sigmine_active",
                         raw_data = FALSE,
                         geo_level = "state",
                         language = "eng") {
  ##############################
  ## Binding Global Variables ##
  ##############################

  survey <- link <- nome <- uf <- processo <- geometry <- NULL
  code_muni <- name_muni <- abbrev_state <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "sigmine"
  param$dataset <- dataset
  param$geo_level <- geo_level
  param$language <- language
  param$raw_data <- raw_data

  # check if dataset and geo_level are supported

  check_params(param)

  ######################
  ## Downloading Data ##
  ######################

  dat <- external_download(dataset = param$dataset, source = param$source) %>%
    janitor::clean_names()

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################################################
  ## Data Engineering -- dataset == "sigmine_active"   ##
  ######################################################

  if (dataset == "sigmine_active") {
    # FRAGILE: positional across(nome:uf, ...) assumes BRASIL.dbf keeps the
    # column sequence nome, subs, uso, uf (verified live 2026-11-17) and that
    # ANM encodes missing attributes as "DADO NAO CADASTRADO".
    a <- dat %>%
      dplyr::mutate(dplyr::across(
        nome:uf,
        ~ ifelse(stringr::str_detect(.x, "DADO N.O CADASTRADO"),
                 NA, .x
        )
      ))

    a$area_ha <- a$area_ha * 10000
    names(a)[names(a) == "area_ha"] <- "area_m2"

    #########################################
    ## Municipality-level spatial matching ##
    #########################################

    if (geo_level == "municipality") {
      munic_shp <- external_download(source = "internal", dataset = "geo_municipalities")

      a_sf <- a %>%
        sf::st_zm(drop = TRUE, what = "ZM") %>%
        sf::st_make_valid()

      # FRAGILE: hand-transcribed IBGE Albers equal-area proj4 string (GRS80,
      # central meridian -54, standard parallels -2/-22) used instead of a named
      # EPSG code, and municipality attribution keeps only the first polygon per
      # processo after computing the centroid in meters (multi-polygon processes
      # drop secondary polygons' areas).
      operation_crs <- sf::st_crs("+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=5000000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs")

      a_sf_proj     <- sf::st_transform(a_sf, operation_crs)
      munic_shp_proj <- sf::st_transform(munic_shp, operation_crs)

      a_centroid <- sf::st_centroid(a_sf_proj)
      a_munic <- sf::st_join(a_centroid, munic_shp_proj, join = sf::st_intersects)

      a_munic <- a_munic %>%
        dplyr::distinct(processo, .keep_all = TRUE)

      a <- a_munic %>%
        sf::st_drop_geometry() %>%
        tibble::as_tibble() %>%
        dplyr::select(-uf) # Remove a coluna uf nativa para evitar duplicidade com abbrev_state
    }

    # FRAGILE: hardcodes the raw ANM shapefile column names (processo, numero,
    # ano, area_ha, id, fase, ult_evento, nome, subs, uso, uf, ds_processo)
    # verified live 2026-11-17 in BRASIL.dbf and PROCESSOS_INATIVOS.dbf; an
    # upstream column rename would silently skip the rename maps below.
    if (language == "pt") {
      names(a)[names(a) == "ult_evento"] <- "ultimo_evento"
      names(a)[names(a) == "ds_processo"] <- "descricao_processo"
      names(a)[names(a) == "nome"]       <- "empresa"
      names(a)[names(a) == "subs"]       <- "mineral"
      names(a)[names(a) == "uso"]        <- "uso"

      if (geo_level == "municipality") {
        names(a)[names(a) == "code_muni"]     <- "cod_municipio"
        names(a)[names(a) == "name_muni"]     <- "municipio"
        names(a)[names(a) == "code_state"]    <- "cod_uf"
        names(a)[names(a) == "abbrev_state"]  <- "uf"
        names(a)[names(a) == "name_state"]    <- "nome_uf"
        names(a)[names(a) == "code_region"]   <- "cod_regiao"
        names(a)[names(a) == "name_region"]   <- "nome_regiao"
      }
    } else if (language == "eng") {
      names(a)[names(a) == "numero"]     <- "number"
      names(a)[names(a) == "ult_evento"] <- "last_event"
      names(a)[names(a) == "uf"]         <- "state"
      names(a)[names(a) == "ano"]        <- "year"
      names(a)[names(a) == "processo"]   <- "process"
      names(a)[names(a) == "ds_processo"] <- "process_description"
      names(a)[names(a) == "id"]         <- "id"
      names(a)[names(a) == "fase"]       <- "phase"
      names(a)[names(a) == "nome"]       <- "company"
      names(a)[names(a) == "subs"]       <- "mineral"
      names(a)[names(a) == "uso"]        <- "use"

      if (geo_level == "municipality") {
        names(a)[names(a) == "code_muni"]     <- "municipality_code"
        names(a)[names(a) == "name_muni"]     <- "municipality"
        names(a)[names(a) == "code_state"]    <- "state_code"
        names(a)[names(a) == "abbrev_state"]  <- "state"
        names(a)[names(a) == "name_state"]    <- "state_name"
        names(a)[names(a) == "code_region"]   <- "region_code"
        names(a)[names(a) == "name_region"]   <- "region_name"
      }
    }
  }

  ########################################################
  ## Data Engineering -- dataset == "sigmine_inactive"   ##
  ########################################################

  if (dataset == "sigmine_inactive") {
    a <- dat
    a$area_ha <- a$area_ha * 10000
    names(a)[names(a) == "area_ha"] <- "area_m2"

    if (geo_level == "municipality") {
      munic_shp <- external_download(source = "internal", dataset = "geo_municipalities")

      a_sf <- a %>%
        sf::st_zm(drop = TRUE, what = "ZM") %>%
        sf::st_make_valid()

      operation_crs <- sf::st_crs("+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +x_0=5000000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs")

      a_sf_proj     <- sf::st_transform(a_sf, operation_crs)
      munic_shp_proj <- sf::st_transform(munic_shp, operation_crs)

      a_centroid <- sf::st_centroid(a_sf_proj)
      a_munic <- sf::st_join(a_centroid, munic_shp_proj, join = sf::st_intersects)

      a_munic <- a_munic %>%
        dplyr::distinct(processo, .keep_all = TRUE)

      a <- a_munic %>%
        sf::st_drop_geometry() %>%
        tibble::as_tibble()

      # Remove a coluna 'uf' nativa (se existir) para evitar duplicidade com a vinda do IBGE ('abbrev_state')
      if ("uf" %in% names(a)) {
        a <- dplyr::select(a, -uf)
      }
    }

    if (language == "pt") {
      names(a)[names(a) == "ds_processo"] <- "descricao_processo"
      if (geo_level == "municipality") {
        names(a)[names(a) == "code_muni"]     <- "cod_municipio"
        names(a)[names(a) == "name_muni"]     <- "municipio"
        names(a)[names(a) == "code_state"]    <- "cod_uf"
        names(a)[names(a) == "abbrev_state"]  <- "uf"
        names(a)[names(a) == "name_state"]    <- "nome_uf"
        names(a)[names(a) == "code_region"]   <- "cod_regiao"
        names(a)[names(a) == "name_region"]   <- "nome_regiao"
      }
    } else if (language == "eng") {
      names(a)[names(a) == "numero"]        <- "number"
      names(a)[names(a) == "ano"]           <- "year"
      names(a)[names(a) == "processo"]      <- "process"
      names(a)[names(a) == "ds_processo"]   <- "process_description"
      if (geo_level == "municipality") {
        names(a)[names(a) == "code_muni"]    <- "municipality_code"
        names(a)[names(a) == "name_muni"]    <- "municipality"
        names(a)[names(a) == "code_state"]   <- "state_code"
        names(a)[names(a) == "abbrev_state"] <- "state"
        names(a)[names(a) == "name_state"]   <- "state_name"
        names(a)[names(a) == "code_region"]  <- "region_code"
        names(a)[names(a) == "name_region"]  <- "region_name"
      }
    }
  }

  return(a)
}
