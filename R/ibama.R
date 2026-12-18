#' @title IBAMA - Brazilian Institute for the Environment and Renewable Natural Resources
#'
#' @description Loads information on environmental fines and on embargoed areas, from IBAMA's open data.
#'
#' @param dataset A dataset name ("embargoed_areas", "distributed_fines", or "collected_fines")
#' @inheritParams load_baci
#' @param states A \code{string} specifying for which states to return data. It is "all" by default, but can be a single state such as "AC" or any vector such as c("AC", "AM"). The fines are published as one national file, which is downloaded whole (about 25 to 30 MB, once per R session) whatever \code{states} is; \code{states} chooses which states are read from it. Does not apply to the "embargoed_areas" dataset.
#' @param language A \code{string} that indicates in which language the data will be returned. Currently, only Portuguese ("pt") and English ("eng") are supported.
#'
#' @return A \code{tibble}. For \code{dataset = "embargoed_areas"} it is an \code{sf} object (a \code{tibble} with a \code{geometry} column holding the embargoed polygons, in SIRGAS 2000, EPSG:4674), with one row per term, or per term and municipality for a polygon that reaches several: each row's polygon is the piece inside its municipality, as in \code{load_deter()} and \code{load_degrad()}. With \code{raw_data = TRUE} it is instead a \code{list} of tibbles, one per state (a single one, named "all", for \code{"embargoed_areas"}), each holding the table as IBAMA publishes it, with every column as text.
#'
#' @details \code{"embargoed_areas"} is IBAMA's open-data table of embargo terms (\emph{termos de embargo}): one row per term, updated daily, with the polygon of the embargoed area as geometry. \code{"collected_fines"} and \code{"distributed_fines"} are IBAMA's open-data tables of fines, published as one zip with a CSV per state; the requested states are bound together, their municipality is matched by name, and in Portuguese the IBGE code is the column \code{cod_municipio}. Until this version they were read from per-state files that IBAMA stopped updating in April 2026, and in which some penalty values of \code{"collected_fines"} came out 10 or 100 times too big.
#'
#' About half of the terms have no polygon in the source. They are kept, with an empty geometry (see \code{sf::st_is_empty()}), because their other columns still describe the embargo; \code{data[!sf::st_is_empty(data), ]} keeps the terms that have one. The geometry is \code{MULTIPOLYGON}: IBAMA's polygons, repaired and cut at the municipal boundaries in IBGE's equal-area Albers projection, where the areas are measured, and returned in SIRGAS 2000. A term without a usable polygon keeps its own geometry, or an empty one. Some of IBAMA's polygons repeat the same outline two or more times, as parts of one \\code{MULTIPOLYGON}; the repair merges the copies, so the geometry and \\code{source_area_m2} cover the area once, while \\code{embargoed_area_amount}, IBAMA's own figure, counts it once per copy (twice or more).
#'
#' The municipality comes from the package's municipal mesh, in three tiers recorded in \code{muni_method} (\code{metodo_municipio}): "intersection", the polygon crossed with the mesh, one row per municipality it reaches, each row with the term's whole polygon and with \code{source_area_m2}, \code{intersection_area_m2} and \code{is_sliver}; "point", for a term without a polygon, the municipality that contains its reference point; "declared", otherwise, IBAMA's own IBGE code where the mesh has it. \code{code_muni_source} (\code{cod_municipio_fonte}) is IBAMA's code, and \code{muni_divergent} (\code{divergencia_municipio}) flags a placed municipality that differs from it. A term none of the tiers places (a code IBGE does not have, such as a "provisional municipality", and no polygon or point) keeps \code{NA} municipality fields. Dates and times are returned as IBAMA registers them, typing errors included (a few terms have an embargo date in the 17th century or in the year 2925).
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
  dat_embarg <- dat_impres <- dat_ult_al <- cod_tipo_b <- des_infrac <- num_longit <- num_latitu <- NULL
  code_muni_fonte <- muni_divergent <- muni_method <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "ibama"
  param$dataset <- dataset
  param$language <- language
  param$raw_data <- raw_data
  param$states <- states

  if (dataset == "embargoed_areas" && !raw_data) {
    if (!requireNamespace("sf", quietly = TRUE)) {
      stop("Package \"sf\" must be installed to use `embargoed_areas`.", call. = FALSE)
    }
  }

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

  if (dataset == "embargoed_areas") {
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
  } else {
    # The fines are one national zip with a CSV per state: it is downloaded once (the session
    # cache serves later calls, whatever their states) and only the requested states are read.
    unknown <- setdiff(param$states, ibama_states)
    if (length(unknown) > 0) {
      stop(
        "'", paste(unknown, collapse = "', '"), "' is not a state load_ibama() has: use \"all\" or any of ",
        paste(ibama_states, collapse = ", "), ".",
        call. = FALSE
      )
    }
    # A manifest from before this version (the one published on GitHub until it is merged) still
    # has the per-state files, which this function no longer reads: say so rather than read one
    if (grepl("$state$", dataset_url(param$source, param$dataset), fixed = TRUE)) {
      stop(
        "The links table points at IBAMA's old per-state files, which this version no longer reads. ",
        "Set options(datazoom.amazonia.use_remote_manifest = FALSE) to use the table shipped with the package.",
        call. = FALSE
      )
    }
    base::message(paste0(
      "Reading ", length(param$states), " state(s) from IBAMA's national file of ", param$dataset,
      " (downloaded once per session)"
    ))
    dat <- external_download(source = param$source, dataset = param$dataset, state = param$states)
  }

  names(dat) <- param$states

  ## Return Raw Data

  if (param$raw_data) {
    return(purrr::map(dat, tibble::as_tibble))
  }

  ######################
  ## Data Engineering ##
  ######################

  # embargoed_areas is a different table from the fines: IBAMA's open-data CSV of embargo terms,
  # one row per term, with the polygon as WKT. ibama_embargoed_areas() (below) treats it.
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
  # column is returned as it comes. resolve_ibama.R checks the header every run and keeps a
  # copy of this list (as IBAMA's raw names) that a test holds equal to it.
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
    # the dots dropped, the comma made a point), which is what IBAMA's national zips write (all
    # 5.5 million values, checked 2026-12-02). ibama_read_fines_zip() reads them as text, because
    # fread() would type a column holding only values like "1.000" as a number and read it as 1.
    # A decimal point would be misread ("5588.04" -> 558804, as in the per-state files read until
    # this version): resolve_ibama.R checks the format every run.
    # FRAGILE: the dates are dd/mm/yyyy (the stamp with HH:MM), although IBAMA's data dictionary
    # says ISO 8601 (checked 2026-12-04). fread() reads ISO dates as dates by itself, and they
    # pass through the conversion right (the stamp then in UTC); other text would come back as
    # NA, or in the year 26, so ibama_check_fines_dates() stops first.
    ibama_check_fines_dates(dat, dataset)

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
      # FRAGILE: exact column names, as in R/aneel.R's maps: recode() leaves a name it does not know
      # as it is, with no error and no warning, so a column IBAMA renames comes out in Portuguese.
      # One shared map serves both datasets, and the two spell the debt column differently
      # (status_debito in collected_fines, situacao_debito in distributed_fines): the second was
      # missing, and distributed_fines' debt_status came out as situacao_debito until 2026-12-15.
      # tests/testthat/test-ibama-load.R holds each dataset's English names.
      dat_mod <- dat %>%
        dplyr::rename_with(dplyr::recode,
          code_muni = "municipality_code",
          name_muni = "municipality",
          uf = "state",
          data_auto = "penalty_date",
          no_ai = "report_number",
          nome_ou_razao_social = "name_or_corporate_name",
          status_debito = "debt_status",
          situacao_debito = "debt_status",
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
# One national zip per dataset on IBAMA's open-data storage (the manifest's url), with a CSV
# per state in it, named by the manifest's archive_file with `$state$` replaced by the state.
# Checked live 2026-12-02: both zips regenerated that day, 27 CSVs each, ";"-delimited, UTF-8
# with a BOM, LF, the same header in all 27 (18 columns for collected_fines, 13 for
# distributed_fines), no column with a municipality code (only the name, in capitals and without
# accents), so the join in load_ibama() is on names.

# The 27 states `states = "all"` asks for, in the order they are read.
# resolve_ibama.R checks that each has its CSV in the zip every run, and keeps a copy of this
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

# The fines' date columns, as janitor::clean_names() writes them, and the format of each.
ibama_fines_date_formats <- c(
  data_auto = "%d/%m/%Y", data_pagamento = "%d/%m/%Y", ultima_atualizacao_relatorio = "%d/%m/%Y %H:%M"
)

#' Stops when a date column of the fines holds text that load_ibama() would not convert right:
#' as.Date() and as.POSIXct() give NA for another format and read "26/01/26" as the year 26,
#' without a word. Blanks are no date, and a column fread() already read as dates is not text.
#' @noRd
ibama_check_fines_dates <- function(dat, dataset) {
  for (column in intersect(names(ibama_fines_date_formats), names(dat))) {
    if (!is.character(dat[[column]])) next

    values <- unique(dat[[column]]) # a few thousand, however many rows
    values <- values[!is.na(values) & nzchar(values)]
    format <- ibama_fines_date_formats[[column]]
    unread <- values[
      !grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}( |$)", values) | is.na(as.POSIXct(values, format = format, tz = "UTC"))
    ]

    if (length(unread) > 0) {
      stop(
        "IBAMA's ", dataset, " table has dates that load_ibama() cannot read in ", column,
        ", such as '", unread[1], "' (it expects ", if (grepl("%H", format)) "dd/mm/yyyy HH:MM" else "dd/mm/yyyy",
        "): IBAMA may have changed the format. raw_data = TRUE returns the table as IBAMA publishes it. ",
        "Please report this at https://github.com/datazoompuc/datazoom.amazonia/issues.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

#' The requested states' tables of one of IBAMA's national fines zips, as a list named by state.
#' `entry` is the manifest's archive_file: the name of a state's CSV in the zip, with `$state$`
#' where the state goes. Only the requested states' files are extracted (the whole zip is about
#' 390 MB unzipped), into a folder of their own that is removed once they are read.
#' @noRd
ibama_read_fines_zip <- function(zip, states, entry) {
  listed <- tryCatch(utils::unzip(zip, list = TRUE)$Name, error = function(e) NULL, warning = function(w) NULL)
  if (is.null(listed)) {
    stop("IBAMA's download is not a zip file: the server may have answered with an error page. Try again.", call. = FALSE)
  }
  files <- vapply(states, function(state) sub("$state$", state, entry, fixed = TRUE), "")
  absent <- setdiff(files, listed)
  if (length(absent) > 0) {
    stop(
      "IBAMA's zip has no ", paste(absent, collapse = ", "), " (it has ", length(listed), " files, such as ",
      paste(utils::head(listed, 3), collapse = ", "), "). Please report it at ",
      "https://github.com/datazoompuc/datazoom.amazonia/issues.",
      call. = FALSE
    )
  }

  dir <- tempfile("ibama-fines-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(zip, files = unique(files), exdir = dir)

  lapply(files, function(file) {
    path <- file.path(dir, file)
    # encoding: the files are UTF-8, and fread() only marks the strings so (unmarked, they would
    # be read in the session's own encoding). The money columns are read as text (see the FRAGILE
    # note in load_ibama()); fread() types the rest as it did for the per-state files.
    money <- grep("^Valor", names(data.table::fread(path, nrows = 0, encoding = "UTF-8")), value = TRUE)
    data.table::fread(path, encoding = "UTF-8", colClasses = list(character = money))
  })
}

# ---- embargoed_areas -----------------------------------------------------------
#
# The table is IBAMA's open-data CSV of embargo terms (the manifest's url; checked live
# 2026-11-28): UTF-8 with a BOM, ";"-delimited, every field quoted, one term per line, 51
# columns. external_download() hands it over with every column as text (R/download.R:
# read as numbers, the process numbers lose their leading zero). What this treats:
#
#   * municipalities: placed by the polygon, else the reference point, else COD_MUNICIPIO (IBGE's
#     7-digit code, which 117,413 of the 117,453 terms have), never by the name, which the
#     shapefile this replaced needed 41 spelling fixes for. See ibama_embargo_municipalities();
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
# wherever the new table has the same thing; everything else keeps its source name. The
# municipality's fields come from the municipal mesh instead (ibama_embargo_muni_renames).
ibama_embargo_renames <- list(
  eng = c(
    location_description = "des_localizacao", embargoed_person_name = "nome_embargado",
    embargoed_cpf_cnpj = "cpf_cnpj_embargado", process_number = "num_processo",
    tad_description = "des_tad", infringement_number = "num_auto_infracao",
    embargoed_area_amount = "qtd_area_embargada", fiscal_action = "cd_acao_fiscalizatoria",
    fiscal_order = "ordem_fiscalizacao", longitude = "num_longitude_tad",
    latitude = "num_latitude_tad", report_last_update = "ultima_atualizacao_relatorio"
  ),
  pt = character(0)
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

  ## Municipality: the polygon crossed with the municipal mesh, else the reference point, else
  ## IBAMA's declared code (ibama_embargo_municipalities()). A polygon that reaches several
  ## municipalities is one row per term and municipality, each with the piece inside it, as
  ## DETER and DEGRAD return them (cut in IBGE's Albers projection, returned in SIRGAS 2000).

  code_declared <- suppressWarnings(as.numeric(dat$cod_municipio))
  pairs <- ibama_embargo_municipalities(
    geometry = geometry,
    lon = if ("num_longitude_tad" %in% names(dat)) dat$num_longitude_tad else rep(NA_real_, nrow(dat)),
    lat = if ("num_latitude_tad" %in% names(dat)) dat$num_latitude_tad else rep(NA_real_, nrow(dat)),
    code_declared = code_declared
  )

  # IBAMA's own municipality fields give way to the mesh's; its code is kept as code_muni_fonte
  geometry <- pairs$geometry
  pairs <- pairs$pairs
  dat <- dat[pairs$row, setdiff(names(dat), c("municipio", "cod_municipio", "uf")), drop = FALSE]
  pairs$code_muni_fonte <- code_declared[pairs$row]
  pairs$row <- NULL
  pairs$legal_amazon <- datazoom.amazonia::municipalities$legal_amazon[
    match(pairs$code_muni, datazoom.amazonia::municipalities$code_muni)
  ]
  # NA where the municipality IS the declared one: there is nothing independent to compare it with
  pairs$muni_divergent <- ifelse(
    pairs$muni_method %in% "declared", NA, municipal_divergence(pairs$code_muni, pairs$code_muni_fonte)
  )
  if (language == "pt") {
    pairs$muni_method <- unname(c(intersection = "intersecao", point = "ponto", declared = "declarado")[pairs$muni_method])
  }
  dat <- dplyr::bind_cols(tibble::as_tibble(pairs), dat)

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
    dplyr::rename(dplyr::any_of(c(ibama_embargo_renames[[lang]], ibama_embargo_muni_renames[[lang]]))) %>%
    dplyr::relocate(dplyr::any_of(ibama_embargo_muni_order[[lang]]))

  # one geometry type when the pieces allow it (a cut can leave a POLYGON beside MULTIPOLYGONs)
  if (all(sf::st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON"))) {
    geometry <- sf::st_cast(geometry, "MULTIPOLYGON")
  }
  sf::st_sf(dat, geometry = geometry)
}

# The municipality fields (from the municipal mesh) and the overlay's own columns: new name =
# the name ibama_embargo_municipalities() gives them. Kept apart from ibama_embargo_renames,
# whose values are all IBAMA's column names (test-ibama-resolver.R checks that).
ibama_embargo_muni_renames <- list(
  eng = c(
    municipality_code = "code_muni", municipality = "name_muni", legal_amazon = "legal_amazon",
    state_code = "code_state", state = "abbrev_state", state_name = "name_state",
    region_code = "code_region", region = "name_region", code_muni_source = "code_muni_fonte"
  ),
  pt = c(
    cod_municipio = "code_muni", municipio = "name_muni", amazonia_legal = "legal_amazon",
    cod_uf = "code_state", uf = "abbrev_state", nome_uf = "name_state",
    cod_regiao = "code_region", regiao = "name_region", cod_municipio_fonte = "code_muni_fonte",
    divergencia_municipio = "muni_divergent", metodo_municipio = "muni_method",
    area_fonte_m2 = "source_area_m2", area_intersecao_m2 = "intersection_area_m2", e_lasca = "is_sliver"
  )
)

# The municipality's columns go first, municipality, its code and legal_amazon before state.
ibama_embargo_muni_order <- list(
  eng = c(
    "municipality", "municipality_code", "legal_amazon", "state", "state_code", "state_name",
    "region_code", "region", "code_muni_source", "muni_method", "muni_divergent",
    "source_area_m2", "intersection_area_m2", "is_sliver"
  ),
  pt = c(
    "municipio", "cod_municipio", "amazonia_legal", "uf", "cod_uf", "nome_uf", "cod_regiao", "regiao",
    "cod_municipio_fonte", "metodo_municipio", "divergencia_municipio",
    "area_fonte_m2", "area_intersecao_m2", "e_lasca"
  )
)

# Each term's municipality, in three tiers (#388; see the wiki's Spatial-Overlay page):
#   1. "intersection": the term's polygon cut at the municipal mesh's boundaries by
#      municipal_overlay() -- one row per municipality it reaches, with source_area_m2,
#      intersection_area_m2 and is_sliver; a polygon outside the mesh falls back to the
#      declared code (the wiki's IBAMA exception to its rules 4 and 5);
#   2. "point": for a term without a usable polygon, its reference point (lon, lat) inside a
#      municipality of the mesh;
#   3. "declared": IBAMA's COD_MUNICIPIO, where it is a code the mesh has.
# Polygons are projected first and only then repaired, as municipal_overlay() itself does (the
# wiki's step 4); see ibama_embargo_prepare(). A polygon that is still invalid or empty after
# repair goes to tiers 2 and 3.
#
# Returns list(pairs, geometry). `pairs` is a data.frame with `row` (the term's position,
# repeated for each of its municipalities, in the terms' order), the mesh's municipality fields,
# muni_method, source_area_m2, intersection_area_m2 and is_sliver; a term none of the tiers places
# is one row of NAs. `geometry` (an sfc in SIRGAS 2000, EPSG:4674, parallel to `pairs`) is what
# DETER and DEGRAD return too: the piece of the polygon inside the row's municipality, the whole
# polygon when it reaches none, and the term's own geometry for a row placed by point or
# declared code (empty when IBAMA gives none).
ibama_embargo_municipalities <- function(geometry, lon, lat, code_declared) {
  munic <- external_download(source = "internal", dataset = "geo_municipalities")
  muni_cols <- municipal_overlay_columns()
  lookup <- as.data.frame(sf::st_drop_geometry(munic))[, muni_cols, drop = FALSE]
  n <- length(geometry)

  blank <- function(rows) {
    out <- lookup[rep(NA_integer_, length(rows)), , drop = FALSE]
    rownames(out) <- NULL
    out$row <- rows
    out$muni_method <- rep(NA_character_, length(rows))
    out$source_area_m2 <- rep(NA_real_, length(rows))
    out$intersection_area_m2 <- rep(NA_real_, length(rows))
    out$is_sliver <- rep(NA, length(rows))
    out
  }
  declare <- function(out, which) {
    idx <- match(code_declared[out$row[which]], as.numeric(lookup$code_muni))
    for (col in muni_cols) out[[col]][which] <- lookup[[col]][idx]
    out$muni_method[which] <- ifelse(is.na(idx), NA_character_, "declared")
    out
  }

  # 1. polygons
  usable <- rep(FALSE, n)
  candidates <- which(!sf::st_is_empty(geometry) & sf::st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON"))
  prepared <- NULL
  if (length(candidates)) {
    prepared <- ibama_embargo_prepare(geometry, candidates)
    usable[prepared$row] <- TRUE
  }

  pieces <- list()
  shapes <- list()
  if (any(usable)) {
    over <- municipal_overlay(prepared, munic, id_column = "row", prepared = TRUE)
    out <- blank(over$row)
    for (col in c(muni_cols, "source_area_m2", "intersection_area_m2", "is_sliver")) out[[col]] <- over[[col]]
    out$muni_method <- ifelse(is.na(out$code_muni), NA_character_, "intersection")
    outside <- is.na(out$code_muni)
    if (any(outside)) out <- declare(out, outside)
    pieces[[1]] <- out
    shapes[[1]] <- sf::st_geometry(over)
  }

  # 2. points, 3. the declared code
  rest <- which(!usable)
  if (length(rest)) {
    out <- blank(rest)
    ok <- !is.na(lon[rest]) & !is.na(lat[rest]) &
      lon[rest] >= -75 & lon[rest] <= -28 & lat[rest] >= -35 & lat[rest] <= 6
    if (any(ok)) {
      points <- sf::st_as_sf(
        data.frame(row = rest[ok], lon = lon[rest][ok], lat = lat[rest][ok]),
        coords = c("lon", "lat"), crs = 4674
      )
      points <- sf::st_transform(points, municipal_overlay_crs())
      mesh <- municipal_overlay_prepare(munic[, muni_cols])
      hit <- sf::st_drop_geometry(sf::st_join(points, mesh, join = sf::st_within, left = TRUE))
      hit <- hit[!duplicated(hit$row) & !is.na(hit$code_muni), , drop = FALSE]
      at <- match(hit$row, out$row)
      for (col in muni_cols) out[[col]][at] <- hit[[col]]
      out$muni_method[at] <- "point"
    }
    left <- is.na(out$code_muni)
    if (any(left)) out <- declare(out, left)
    pieces[[length(pieces) + 1]] <- out
    shapes[[length(shapes) + 1]] <- geometry[rest]
  }

  out <- do.call(rbind, pieces)
  shape <- do.call(c, shapes)
  order_rows <- order(out$row)
  out <- out[order_rows, , drop = FALSE]
  rownames(out) <- NULL
  list(
    pairs = out[, c("row", muni_cols, "muni_method", "source_area_m2", "intersection_area_m2", "is_sliver")],
    geometry = shape[order_rows]
  )
}

# The terms' polygons at `rows`, as municipal_overlay_prepare() would leave them (Z/M dropped,
# projected to municipal_overlay_crs(), then repaired), keeping only the ones that come out valid
# and not empty, with their position in `row`. Not municipal_overlay_prepare() itself: some of
# IBAMA's polygons make GEOS stop instead of returning invalid (a ring whose last point is not its
# first: "Points of LinearRing do not form a closed linestring", in the file of 2026-12-18), and
# one such polygon would stop the repair of all of them. So validity is checked first, an error
# counting as invalid, and only the invalid ones are repaired: in one call, or one at a time if
# that call stops too (a polygon GEOS cannot repair is left out, and its term goes to the point).
ibama_embargo_prepare <- function(geometry, rows) {
  x <- sf::st_sf(row = rows, geometry = geometry[rows])
  x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  x <- sf::st_transform(x, municipal_overlay_crs())
  g <- sf::st_geometry(x)
  fix <- which(!sf::st_is_valid(g, NA_on_exception = TRUE) %in% TRUE)
  if (length(fix)) {
    repaired <- tryCatch(sf::st_make_valid(g[fix]), error = function(e) NULL)
    if (is.null(repaired)) {
      one <- lapply(fix, function(i) tryCatch(sf::st_make_valid(g[i])[[1]], error = function(e) sf::st_polygon()))
      repaired <- sf::st_sfc(one, crs = sf::st_crs(g))
    }
    g[fix] <- repaired
    sf::st_geometry(x) <- g
  }
  # only the repaired ones need checking again (the check is most of this function's time)
  ok <- rep(TRUE, nrow(x))
  if (length(fix)) {
    ok[fix] <- !sf::st_is_empty(g[fix]) & sf::st_is_valid(g[fix], NA_on_exception = TRUE) %in% TRUE
  }
  x[ok, ]
}
