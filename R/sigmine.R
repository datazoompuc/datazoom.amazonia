# Municipality-level SIGMINE: one row per process-municipality pair, without
# geometry. The overlay itself is the package's shared municipal_overlay()
# (R/municipal_overlay.R); what is specific to SIGMINE is that a process can
# come as several polygons, which are merged into one geometry first.
sigmine_municipality_intersection <- function(polygons, municipalities) {
  if (is.na(sf::st_crs(polygons))) {
    stop("The SIGMINE polygons do not have a defined CRS.", call. = FALSE)
  }

  # FRAGILE: the union below needs valid, projected geometries, so the ANM
  # polygons are projected to IBGE's Albers equal-area CRS (a hand-transcribed
  # proj4 string, see municipal_overlay_crs()) and repaired with
  # st_make_valid() before anything else. Some ANM polygons are invalid as
  # published; if a future file carries one that st_make_valid() cannot
  # repair, the union or the overlay stops with a GEOS TopologyException.
  polygons <- municipal_overlay_prepare(polygons)

  # A process may have several source polygons. They are merged before the
  # overlay, so that a process-municipality pair is one row and overlapping
  # polygons of one process are not counted twice in the intersection area.
  # Processes with no number are kept apart, one per source row.
  key <- as.character(polygons$processo)
  missing_key <- is.na(key) | !nzchar(key)
  key[missing_key] <- paste0(".source_row_", which(missing_key))
  keys <- unique(key)
  group <- match(key, keys)

  processes <- polygons[!duplicated(key), ]
  processes$.process_key <- keys
  processes$source_polygon_count <- tabulate(group, nbins = length(keys))

  # Source area of the process: the sum over its polygons, missing only when
  # every polygon's area is missing.
  known <- !is.na(polygons$area_m2)
  area_sum <- as.numeric(rowsum(ifelse(known, polygons$area_m2, 0), group, reorder = TRUE))
  area_sum[as.numeric(rowsum(as.integer(known), group, reorder = TRUE)) == 0] <- NA_real_
  processes$area_m2 <- area_sum

  # Only the processes that do have more than one polygon need a union (under
  # 2% of them in the ANM files).
  multi <- which(processes$source_polygon_count > 1)
  if (length(multi)) {
    source_geometry <- sf::st_geometry(polygons)
    rows <- split(seq_along(group), group)[as.character(multi)]
    merged <- lapply(rows, function(ix) sf::st_union(source_geometry[ix])[[1]])
    process_geometry <- sf::st_geometry(processes)
    process_geometry[multi] <- sf::st_sfc(merged, crs = sf::st_crs(processes))
    sf::st_geometry(processes) <- process_geometry
  }

  result <- municipal_overlay(processes, municipalities, id_column = ".process_key")

  result <- tibble::as_tibble(sf::st_drop_geometry(result))
  result$.process_key <- NULL
  if ("uf" %in% names(result)) result$uf <- NULL
  result
}

#' @title SIGMINE - Mining Geographic Information System
#'
#' @description Loads the registry of mining processes maintained by Brazil's National Mining Agency (ANM). Each record is a polygon. \code{"sigmine_active"} covers active processes in any phase (research authorizations, mining concessions, licensing, among others), not only mines in operation; \code{"sigmine_inactive"} covers processes that are no longer active.
#'
#' @param dataset A dataset name ("sigmine_active" or "sigmine_inactive"). Note that "sigmine_inactive" has fewer columns available than "sigmine_active" (no mineral, company, phase, last event, or state information at the source) -- this reflects what ANM publishes for closed/inactive processes, not a limitation of this function.
#' @inheritParams load_baci
#' @param geo_level A \code{string} that defines the geographic level of the data. Can be "state" or "municipality". With "state" (the default) there is no aggregation and no spatial join: the function returns one row per polygon, with the state reported at the source. With "municipality" each process is associated with every municipality that has a positive-area intersection with its polygons, and the result has one row per process-municipality pair and no geometry. A process value is repeated in each municipality it reaches, so municipal values are not additive across municipalities. Ignored when \code{raw_data = TRUE}.
#'
#' @details With \code{raw_data = TRUE} the function returns the ANM shapefile as published (an \code{sf} object), with only the column names cleaned; \code{geo_level} and \code{language} are ignored. With \code{raw_data = FALSE} the columns are renamed according to \code{language}, the area is converted from hectares (\code{area_ha}) to square meters (\code{area_m2}) and, for "sigmine_active", fields registered as "DADO NAO CADASTRADO" at the source become \code{NA}. The process description column (\code{ds_processo} in the ANM file) is returned as \code{process_description} when \code{language = "eng"} and as \code{descricao_processo} when \code{language = "pt"}. A process can appear in more than one polygon of the ANM file: in the October 2026 data, 4,028 of the 261,025 active processes (1.5%) and 7,447 of the 652,652 inactive ones (1.1%) have more than one polygon. At the municipality level, \code{area_m2} is the sum of the source polygon area values for the process and is repeated for each municipality reached. \code{source_area_m2} and \code{intersection_area_m2} are separate geometric measures, taken on the union of that process's polygons in IBGE's equal-area Albers projection: the area of the whole process (repeated for each municipality, like \code{area_m2}) and the area inside that municipality. They can differ from \code{area_m2}, which is the area ANM declares. They are not used to apportion source attributes such as production. \code{is_sliver} (\code{e_lasca} in Portuguese) flags pieces under 1,000 square metres or under 0.1\% of the process geometry: they count in area sums but should not count as a process in that municipality. Municipal rows are not additive when summed across municipalities.
#'
#' @return An \code{sf} object (one row per polygon, with a \code{geometry} column) when \code{raw_data = TRUE} or \code{geo_level = "state"}; a \code{tibble} without geometry (one row per process-municipality pair) when \code{geo_level = "municipality"}. Processes without a positive-area intersection with a municipality are retained once with missing municipality fields.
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

    if (geo_level == "municipality") {
      munic_shp <- external_download(source = "internal", dataset = "geo_municipalities")
      a <- sigmine_municipality_intersection(a, munic_shp)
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
        names(a)[names(a) == "source_area_m2"] <- "area_fonte_m2"
        names(a)[names(a) == "intersection_area_m2"] <- "area_intersecao_m2"
        names(a)[names(a) == "is_sliver"] <- "e_lasca"
        names(a)[names(a) == "source_polygon_count"] <- "numero_poligonais_origem"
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
      a <- sigmine_municipality_intersection(a, munic_shp)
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
        names(a)[names(a) == "source_area_m2"] <- "area_fonte_m2"
        names(a)[names(a) == "intersection_area_m2"] <- "area_intersecao_m2"
        names(a)[names(a) == "is_sliver"] <- "e_lasca"
        names(a)[names(a) == "source_polygon_count"] <- "numero_poligonais_origem"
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
