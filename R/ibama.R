#' @title IBAMA - Brazilian Institute for the Environment and Renewable Natural Resources
#'
#' @description Loads information on environmental fines and on embargoed areas, from IBAMA's open data.
#'
#' @param dataset A dataset name ("embargoed_areas", "distributed_fines", or "collected_fines")
#' @inheritParams load_baci
#' @param states A \code{string} specifying for which states to download the data. It is "all" by default, but can be a single state such as "AC" or any vector such as c("AC", "AM"). Does not apply to the "embargoed_areas" dataset.
#' @param language A \code{string} that indicates in which language the data will be returned. Currently, only Portuguese ("pt") and English ("eng") are supported.
#'
#' @return A \code{tibble}. For \code{dataset = "embargoed_areas"} it is an \code{sf} object (a \code{tibble} with a \code{geometry} column holding the embargoed polygons, in SIRGAS 2000, EPSG:4674), unless \code{raw_data = TRUE}, which returns the table as IBAMA publishes it, with every column as text.
#'
#' @details \code{"embargoed_areas"} is IBAMA's open-data table of embargo terms (\emph{termos de embargo}): one row per term, updated daily, with the polygon of the embargoed area as geometry. \code{"collected_fines"} and \code{"distributed_fines"} are IBAMA's per-state CSVs of fines, one file per state, bound together; their municipality is matched by name, and in Portuguese the IBGE code is the column \code{cod_municipio}.
#'
#' About half of the terms have no polygon in the source. They are kept, with an empty geometry (see \code{sf::st_is_empty()}), because their other columns still describe the embargo; \code{data[!sf::st_is_empty(data), ]} keeps the terms that have one. The geometry is \code{MULTIPOLYGON}, the polygons are returned as IBAMA registers them, and a small share of them is invalid for \code{sf::st_is_valid()} (\code{sf::st_make_valid()} repairs them).
#'
#' \code{municipality_code} is IBAMA's own IBGE code, kept only where it is one (\code{NA} for the few terms registered with a code IBGE does not have, such as a "provisional municipality"). Dates and times are returned as IBAMA registers them, typing errors included (a few terms have an embargo date in the 17th century or in the year 2925).
#'
#' Until this version \code{"embargoed_areas"} was read from a shapefile that IBAMA took offline, and returned a plain \code{tibble} with a point (\code{longitude}, \code{latitude}) per area. The point is still there, as the reference location of the term, next to the polygons.
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated embargoed areas data in english (an sf object)
#' data <- load_ibama(
#'   dataset = "embargoed_areas",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
#'
#' # keep only the terms that come with a polygon
#' polygons <- data[!sf::st_is_empty(data), ]
#'
#' # download treated collected fines data from Bahia
#' data <- load_ibama(
#'   dataset = "collected_fines",
#'   raw_data = FALSE,
#'   states = "BA",
#'   language = "pt"
#' )
#'
#' @export

load_ibama <- function(dataset,
                       raw_data = FALSE,
                       states = "all",
                       language = "eng") {
  ##############################
  ## Binding Global Variables ##
  ##############################

  survey <- link <- legal_amazon <- codigo_ibge_municipio_embargo <- NULL
  municipio_embargo <- uf_embargo <- julgamento <- infracao <- data_de_insercao_na_lista <- NULL
  cpf_ou_cnpj <- ano <- mes <- month <- year <- NULL
  n_infracoes <- n_ja_julgado <- n_cpf_cnpj_unicos <- NULL
  municipio_infracao <- uf_infracao <- uf <- NULL
  municipio <- name_muni <- code_muni <- NULL
  data_auto <- abbrev_state <- ultima_atualizacao_relatorio <- tipo_auto <- valor_do_auto <- NULL
  acao_fiscalizatoria <- cod_tipo_bioma <- cod_uf_tad <- cpf_cnpj_embargado <- NULL
  dat_embargo <- dat_impressao <- dat_ult_alter_geom <- NULL
  des_infracao <- des_localizacao <- NULL
  nome_pessoa_embargada <- NULL
  num_auto_infracao <- ser_auto_infracao <- ser_tad <- NULL
  num_processo <- ordem_fiscalizacao <- NULL
  qtd_area_desmatada <- qtd_area_embargada <- NULL
  sit_desmatamento <- sit_desmat <- location_description <- NULL
  tad_description <- embargo_date <- embargo_time <- print_date <- print_time <- NULL
  last_geom_update_date <- last_geom_update_time <- infringement_number <- infringement_series <- NULL
  deforested_area_amount <- embargoed_area_amount <- biome_type_code <- fiscal_action <- fiscal_order <- NULL
  infringement_description <- longitude <- latitude <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "ibama"
  param$dataset <- dataset
  param$language <- language
  param$raw_data <- raw_data
  param$states <- states

  # check if dataset is valid

  check_params(param)

  if (any(states == "all")) {
    param$states <- ibama_states
  }
  if (dataset == "embargoed_areas") {
    param$states <- "all"
  }

  ##############
  ## Download ##
  ##############

  # Downloads each state separately

  dat <- param$states %>%
    purrr::imap(
      function(uf, iteration) {
        base::message(paste0("Downloading ", uf, " (", iteration, " out of ", length(param$states), ")"))

        external_download(
          source = param$source,
          dataset = param$dataset,
          state = uf
        )
      }
    )

  names(dat) <- param$states

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Engineering ##
  ######################

  # embargoed_areas is a different table from the fines: IBAMA's open-data CSV of
  # embargo terms, with IBGE municipality codes and the polygons as WKT
  if (dataset == "embargoed_areas") {
    return(ibama_embargoed_areas(dat[["all"]], language = param$language))
  }

  # What follows is the fines' treatment.

  if (dataset %in% c("collected_fines", "distributed_fines")) {
    dat <- dat %>%
      purrr::map(
        ~ dplyr::mutate(
          .x,
          dplyr::across(dplyr::starts_with("valor"), as.character)
        )
      )
  }

  dat <- dat %>%
    dplyr::bind_rows() %>%
    janitor::clean_names()

  # FRAGILE: the fines' columns are found by IBAMA's own names (lowercased by
  # janitor::clean_names()): the six in ibama_fines_required are used by name below, and a
  # missing one used to stop with a message about subsetting columns that don't exist.
  # data_pagamento (collected_fines only) and every valor* column are optional; any other
  # column is returned as it comes. resolve_ibama.R reads every state's header every run and
  # keeps a copy of this list (as IBAMA's raw names) that a test holds equal to it.
  lacking <- setdiff(ibama_fines_required, names(dat))
  if (length(lacking) > 0) {
    stop(
      "IBAMA's ", dataset, " table has no column ", paste(lacking, collapse = ", "),
      " (after janitor::clean_names(); it has: ", paste(names(dat), collapse = ", "), "). ",
      "load_ibama() reads it by those names -- please report it at ",
      "https://github.com/datazoompuc/datazoom.amazonia/issues.",
      call. = FALSE
    )
  }

  # data come without municipality codes, only their names. +so we turn everything lowercase and remove accents to try and match.
  dat <- dat %>%
    dplyr::mutate(
      name_muni = municipio,
      # removing accents from municipality names
      dplyr::across(municipio, ~ stringi::stri_trans_general(., id = "Latin-ASCII"))
    ) %>%
    dplyr::mutate(dplyr::across(municipio, tolower)) # making all municipality names lowercase

  geo <- datazoom.amazonia::municipalities %>%
    dplyr::select(
      code_muni,
      "municipio" = name_muni,
      "uf" = abbrev_state,
      legal_amazon
    )

  # 41 municipalities don't match due to spelling inconsistencies
  dat <- dat %>%
    dplyr::mutate(
      municipio = dplyr::case_when(
        municipio == "sao luiz do anuaa" & uf == "RR" ~ "sao luiz",
        municipio == "eldorado dos carajas" & uf == "PA" ~ "eldorado do carajas",
        municipio == "santa isabel do para" & uf == "PA" ~ "santa izabel do para",
        municipio == "couto de magalhaes" & uf == "TO" ~ "couto magalhaes",
        municipio == "fortaleza do tabocao" & uf == "TO" ~ "tabocao",
        municipio == "pau d arco" & uf == "TO" ~ "pau d'arco",
        municipio == "sao valerio da natividade" & uf == "TO" ~ "sao valerio",
        municipio == "governador edson lobao" & uf == "MA" ~ "governador edison lobao",
        municipio == "assu" & uf == "RN" ~ "acu",
        municipio == "presidente juscelino" & uf == "RN" ~ "serra caiada",
        municipio == "olho-d'agua do borges" & uf == "RN" ~ "olho d'agua do borges",
        municipio == "augusto severo" & uf == "RN" ~ "campo grande",
        municipio == "campo de santana" & uf == "PB" ~ "tacima",
        municipio == "santarem" & uf == "PB" ~ "joca claudino",
        municipio == "sao domingos de pombal" & uf == "PB" ~ "sao domingos",
        municipio == "lagoa do itaenga" & uf == "PE" ~ "lagoa de itaenga",
        municipio == "iguaraci" & uf == "PE" ~ "iguaracy",
        municipio == "belem de sao francisco" & uf == "PE" ~ "belem do sao francisco",
        municipio == "amparo de sao francisco" & uf == "SE" ~ "amparo do sao francisco",
        municipio == "santa teresinha" & uf == "BA" ~ "santa terezinha",
        municipio == "muquem de sao francisco" & uf == "BA" ~ "muquem do sao francisco",
        municipio == "brasopolis" & uf == "MG" ~ "brazopolis",
        municipio == "passa-vinte" & uf == "MG" ~ "passa vinte",
        municipio == "sao thome das letras" & uf == "MG" ~ "sao tome das letras",
        municipio == "dona eusebia" & uf == "MG" ~ "dona euzebia",
        municipio == "justinopolis" & uf == "MG" ~ "ribeirao das neves",
        municipio == "trajano de morais" & uf == "RJ" ~ "trajano de moraes",
        municipio == "embu" & uf == "SP" ~ "embu das artes",
        municipio == "moji mirim" & uf == "SP" ~ "mogi mirim",
        municipio == "florinia" & uf == "SP" ~ "florinea",
        municipio == "biritiba-mirim" & uf == "SP" ~ "biritiba mirim",
        municipio == "sao luis do paraitinga" & uf == "SP" ~ "sao luiz do paraitinga",
        municipio == "grao para" & uf == "SC" ~ "grao-para",
        municipio == "presidente castelo branco" & uf == "SC" ~ "presidente castello branco",
        municipio == "passos de torres" & uf == "SC" ~ "passo de torres",
        municipio == "santana do livramento" & uf == "RS" ~ "sant'ana do livramento",
        municipio == "poxoreo" & uf == "MT" ~ "poxoreu",
        municipio == "colinas de goiais" & uf == "GO" ~ "colinas do sul",
        TRUE ~ municipio
      )
    )

  dat <- dat %>%
    dplyr::mutate(uf = dplyr::case_when(
      municipio == "ponte alta do norte" & uf == "GO" ~ "SC",
      TRUE ~ uf
    ))

  # Merging with IBGE municipalities
  dat <- dat %>%
    dplyr::left_join(geo, by = c("municipio", "uf"))


  if (dataset %in% c("collected_fines", "distributed_fines")) {
    # FRAGILE: the valor* columns are converted as Brazilian numbers ("1.185.000", "15.002,7":
    # the dots dropped, the comma made a point), after as.character() of whatever fread() typed
    # them as. That is exact for the national zips IBAMA publishes now (text, Brazilian), but
    # not for collected_fines' Valor do Auto in the per-state files the manifest still points
    # at: a decimal POINT ("500.0", "5588.04"), which fread() types numeric, so that "500"
    # is right and "5588.04" becomes 558804 (10x for one decimal, 100x for two: 43 of Acre's
    # 2,891 autos, checked 2026-11-30). resolve_ibama.R (points 8-9) fails the row for it.
    # The reader in external_download() therefore leaves the types to fread(): forcing text
    # would make every value of that column 10x too big.
    # Changing dates to date format
    dat <- dat %>%
      dplyr::mutate(
        dplyr::across(dplyr::any_of(c("data_auto", "data_pagamento")), \(x) as.Date(x, format = "%d/%m/%Y"))
      ) %>%
      dplyr::mutate(
        dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")),
        dplyr::across(ultima_atualizacao_relatorio, \(x) as.POSIXct(x, format = "%d/%m/%Y %H:%M"))
      ) %>%
      dplyr::mutate(dplyr::across(dplyr::starts_with("valor"), .fns = ~ gsub("[.]", "", as.character(.x)))) %>%
      dplyr::mutate(dplyr::across(dplyr::starts_with("valor"), ~ gsub("[,]", ".", as.character(.x)) %>% as.numeric()))
  }

  dat <- dat %>%
    tibble::as_tibble()

  ################################
  ## Harmonizing Variable Names ##
  ################################

  if (dataset %in% c("collected_fines", "distributed_fines")) {
    dat <- dat %>%
      dplyr::select(-municipio) %>%
      dplyr::relocate(code_muni, name_muni, uf, data_auto)

    if (param$language == "pt") {
      dat_mod <- dat %>%
        dplyr::rename(
          # was `"cod_municipio" = name_muni`, the NAME column twice: dplyr applies only the
          # last of two renames of one column, so the code kept its name, `code_muni`, and
          # there was no `cod_municipio` (the name every other dataset's code column has)
          "cod_municipio" = code_muni,
          "municipio" = name_muni,
          "penalidade" = tipo_auto,
          "data_penalidade" = data_auto,
          "valor_penalidade" = valor_do_auto,
          "amazonia_legal" = legal_amazon
        )
    }

    if (param$language == "eng") {
      dat_mod <- dat %>%
        dplyr::rename_with(dplyr::recode,
          code_muni = "municipality_code",
          name_muni = "municipality",
          uf = "state",
          data_auto = "penalty_date",
          no_ai = "report_number",
          nome_ou_razao_social = "name_or_corporate_name",
          status_debito = "debt_status",
          tipo_auto = "penalty",
          tipo_infracao = "infraction",
          enquadramento_legal = "legal_framework",
          valor_do_auto = "penalty_value",
          moeda = "currency",
          parcela = "installment",
          quantidade_de_parcelas = "number_of_installments",
          valor_base_da_parcela = "base_installment_value",
          valor_pago = "value_paid",
          data_pagamento = "payment_date",
          ultima_atualizacao_relatorio = "report_last_update"
        )
    }
  }

  ####################
  ## Returning Data ##
  ####################

  return(dat_mod)
}

# ---- collected_fines and distributed_fines --------------------------------------
#
# Per-state CSVs on dadosabertos.ibama.gov.br (the manifest's `$state$` urls). Checked live
# 2026-11-30: ";"-delimited, UTF-8, no BOM, CRLF, the same header in all 27 states (18 columns
# for collected_fines, 13 for distributed_fines), no column with a municipality code (only
# the name, in capitals and without accents), so the join in load_ibama() is on names.

# The 27 states `states = "all"` asks for, in the order the files are downloaded.
# resolve_ibama.R checks the 27 files of each dataset every run, and keeps a copy of this
# vector (IBAMA_STATES) that a test holds equal to it.
ibama_states <- c(
  "RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN",
  "PB", "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC",
  "RS", "MS", "MT", "GO", "DF"
)

# The columns load_ibama() uses by name for the fines, as janitor::clean_names() writes them
# ("Municipio", "UF", "Data Auto", "Tipo Auto", "Valor do Auto", "Ultima Atualizacao Relatorio"
# in IBAMA's header, with their accents).
ibama_fines_required <- c(
  "municipio", "uf", "data_auto", "tipo_auto", "valor_do_auto", "ultima_atualizacao_relatorio"
)

# ---- embargoed_areas -----------------------------------------------------------
#
# The table is IBAMA's open-data CSV of embargo terms (the manifest's url; checked live
# 2026-11-28): UTF-8 with a BOM, ";"-delimited, every field quoted, one term per line, 51
# columns. external_download() hands it over with every column as text (R/download.R:
# read as numbers, the process numbers lose their leading zero). What this treats:
#
#   * municipalities: COD_MUNICIPIO is IBGE's 7-digit code (IBAMA's data dictionary says so,
#     and 117,413 of the 117,453 terms have a code municipalities has). It is joined on that
#     code, not on the name, which the shapefile this replaced needed 41 spelling fixes for;
#   * dates: ISO 8601 timestamps ("2026-10-26 15:48:09"), split into a date and a time as
#     the shapefile's were. They are IBAMA's own, typing errors included (see load_ibama()'s
#     details), so nothing is "corrected";
#   * numbers: QTD_AREA_EMBARGADA (hectares) has a decimal comma, the coordinates a point;
#   * geometry: GEOM_AREA_EMBARGADA is WKT, POLYGON or MULTIPOLYGON, in degrees. IBAMA does
#     not name the datum; SIRGAS 2000 (EPSG:4674) is Brazil's official one, and the polygon
#     areas, projected to an equal-area SIRGAS 2000 projection, match QTD_AREA_EMBARGADA (ha)
#     within 0.6% for 98% of the 60,382 terms that have both (median ratio 1.000). The
#     datum matters to under a metre between SIRGAS 2000 and WGS 84. 48.6% of the terms have no geometry:
#     they get an EMPTY one, because sf::st_as_sfc() stops on a blank (the 60,395 that have
#     one parse). POLYGONs are cast to MULTIPOLYGON so that the column has a single type.
#
# FRAGILE: the columns are found by IBAMA's own names (lowercased by janitor::clean_names()).
# The ones in ibama_embargo_required stop the function with a message that names them; the
# others are renamed when present (dplyr::any_of()) and are left out of the output, without
# an error, when IBAMA drops them. A column IBAMA adds comes through under its lowercase
# name. resolve_ibama.R reads the header and a sample of the file every run, and keeps a
# copy of ibama_embargo_required that a test holds equal to this one.
ibama_embargo_required <- c(
  "COD_MUNICIPIO", "MUNICIPIO", "UF", "GEOM_AREA_EMBARGADA", "DAT_EMBARGO", "QTD_AREA_EMBARGADA"
)

# The timestamp columns, by their lowercase source name -> the date and the time they are
# split into (English and Portuguese).
ibama_embargo_timestamps <- list(
  eng = list(
    dat_embargo = c("embargo_date", "embargo_time"),
    dat_impressao = c("print_date", "print_time"),
    dat_ult_alter_geom = c("last_geom_update_date", "last_geom_update_time"),
    dat_desembargo = c("embargo_lifted_date", "embargo_lifted_time"),
    dat_ult_alteracao = c("last_change_date", "last_change_time")
  ),
  pt = list(
    dat_embargo = c("data_embargo", "hora_embargo"),
    dat_impressao = c("data_impressao", "hora_impressao"),
    dat_ult_alter_geom = c("data_ult_alter_geom", "hora_ult_alter_geom"),
    dat_desembargo = c("data_desembargo", "hora_desembargo"),
    dat_ult_alteracao = c("data_ult_alteracao", "hora_ult_alteracao")
  )
)

# new name = lowercase source name. The English names are the shapefile's output names
# wherever the new table has the same thing; everything else keeps its source name.
ibama_embargo_renames <- list(
  eng = c(
    municipality = "municipio", municipality_code = "cod_municipio", state = "uf",
    location_description = "des_localizacao", embargoed_person_name = "nome_embargado",
    embargoed_cpf_cnpj = "cpf_cnpj_embargado", process_number = "num_processo",
    tad_description = "des_tad", infringement_number = "num_auto_infracao",
    embargoed_area_amount = "qtd_area_embargada", fiscal_action = "cd_acao_fiscalizatoria",
    fiscal_order = "ordem_fiscalizacao", longitude = "num_longitude_tad",
    latitude = "num_latitude_tad", report_last_update = "ultima_atualizacao_relatorio"
  ),
  pt = c(amazonia_legal = "legal_amazon")
)

#' The treated embargo terms, as an sf object. `dat` is the CSV with every column as text.
#' @noRd
ibama_embargoed_areas <- function(dat, language = "eng") {
  cod_municipio <- code_muni <- legal_amazon <- NULL

  dat <- dat %>%
    tibble::as_tibble() %>%
    janitor::clean_names()
  attr(dat, ".internal.selfref") <- NULL # data.table's bookkeeping, which as_tibble() keeps

  lacking <- setdiff(tolower(ibama_embargo_required), names(dat))
  if (length(lacking) > 0) {
    stop(
      "IBAMA's embargo table has no column ", paste(toupper(lacking), collapse = ", "),
      " (it has: ", paste(toupper(names(dat)), collapse = ", "), "). ",
      "load_ibama() reads it by those names -- please report it at ",
      "https://github.com/datazoompuc/datazoom.amazonia/issues.",
      call. = FALSE
    )
  }

  dat <- dat %>%
    dplyr::mutate(dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")))

  ## Geometry: WKT -> sfc, an empty geometry where there is none

  wkt <- dat$geom_area_embargada
  wkt[is.na(wkt)] <- "MULTIPOLYGON EMPTY"
  geometry <- sf::st_as_sfc(wkt, crs = 4674)
  if (all(sf::st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON"))) {
    geometry <- sf::st_cast(geometry, "MULTIPOLYGON")
  }
  dat$geom_area_embargada <- NULL

  ## Municipality: IBAMA's IBGE code, kept where IBGE has it

  geo <- datazoom.amazonia::municipalities %>%
    dplyr::select(code_muni, legal_amazon)

  dat <- dat %>%
    dplyr::mutate(cod_municipio = suppressWarnings(as.numeric(cod_municipio))) %>%
    dplyr::mutate(cod_municipio = dplyr::if_else(cod_municipio %in% geo$code_muni, cod_municipio, NA_real_)) %>%
    dplyr::left_join(geo, by = c("cod_municipio" = "code_muni"))

  ## Numbers

  dat <- dat %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::any_of(c("qtd_area_embargada", "num_longitude_tad", "num_latitude_tad")),
        ~ as.numeric(sub(",", ".", .x, fixed = TRUE))
      ),
      dplyr::across(
        dplyr::any_of("ultima_atualizacao_relatorio"),
        ~ as.POSIXct(.x, format = "%Y-%m-%d %H:%M:%S")
      )
    )

  ## Dates: "YYYY-MM-DD HH:MM:SS" -> a date and a time

  lang <- if (language == "pt") "pt" else "eng"
  for (col in names(ibama_embargo_timestamps[[lang]])) {
    if (col %in% names(dat)) {
      into <- ibama_embargo_timestamps[[lang]][[col]]
      # (tidyr::separate() does the same in 10 s for these 5 columns of 117 thousand rows; this takes 1)
      stamp <- dat[[col]]
      time <- sub("^[^ ]* *", "", stamp)
      time[!nzchar(time)] <- NA_character_
      pieces <- stats::setNames(list(as.Date(sub(" .*$", "", stamp)), time), into)
      dat <- tibble::add_column(dat, !!!pieces, .after = col)
      dat[[col]] <- NULL
    }
  }

  ## Names

  dat <- dat %>%
    dplyr::rename(dplyr::any_of(ibama_embargo_renames[[lang]]))

  if (lang == "pt") {
    dat <- dplyr::relocate(dat, dplyr::any_of(c("municipio", "cod_municipio", "amazonia_legal")), .before = dplyr::any_of("uf"))
  } else {
    dat <- dplyr::relocate(dat, dplyr::any_of(c("municipality", "municipality_code", "legal_amazon")), .before = dplyr::any_of("state"))
  }

  sf::st_sf(dat, geometry = geometry)
}
