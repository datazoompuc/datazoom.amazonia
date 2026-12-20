#' @title IMAZON - Deforestation and forest degradation alerts by municipality (SAD), and threat and pressure on protected areas
#'
#' @description Loads two kinds of data that Imazon publishes on its own dashboards.
#' \strong{SAD} (Sistema de Alerta de Desmatamento): the area of forest cleared
#' (deforestation) or degraded (fire, selective logging) that Imazon's satellite monitoring
#' detected in each municipality of the Legal Amazon, month by month, since 2008
#' (\url{https://dashboards.imazongeo.org.br/sad/}). \strong{Ameaça e Pressão} (threat and
#' pressure): each quarter, the ten Indigenous Lands and conservation units with the most
#' deforestation near them or inside them, since 2020
#' (\url{https://dashboards.imazongeo.org.br/ap/}).
#'
#' @param dataset A dataset name: "sad_deforestation" or "sad_degradation" (the SAD deforestation
#' or forest degradation alerts, by municipality and month), or "threat_pressure" (Imazon's
#' quarterly rankings of protected areas by threat and pressure of deforestation).
#' @param raw_data A \code{boolean} setting the return of raw (\code{TRUE}) or processed (\code{FALSE}) data.
#' With \code{TRUE}, the rows are exactly as Imazon publishes them, for the years in \code{time_period}:
#' one per month, municipality and satellite sensor for SAD; one per quarter, ranking, indicator and
#' position for "threat_pressure".
#' @param time_period A \code{numeric} indicating for which years the data will be loaded, in the format YYYY.
#' Can be any vector of numbers, such as 2010:2012. By default (\code{NULL}) every year is returned.
#' @param language A \code{string} that indicates in which language the data will be returned. Portuguese ("pt") and English ("eng") are supported.
#'
#' @return For the SAD datasets, a \code{tibble} with one row per municipality and month in which an
#' alert was detected: the year, the month, the municipality's IBGE code, its name and state, and the
#' area of the alerts in square kilometers (summed over the satellite sensors that reported it).
#' A municipality-month with no alert has no row.
#'
#' For "threat_pressure", a \code{tibble} with one row per quarter, ranking, indicator and position:
#' the year, the quarter and its period, the ranking, the indicator (threat or pressure), the
#' position (1 to 10), the number of 10 km cells with deforestation, and the name, type, category,
#' use, jurisdiction and states of the protected area.
#'
#' @details Imazon publishes SAD's municipalities by name and state only, so the IBGE code
#' (\code{municipality_code}) is added here by matching them with the package's
#' \code{municipalities} table. A name Imazon writes with a state the table does not have
#' for it (a few in the degradation alerts) keeps \code{NA} as its code, with a warning.
#'
#' "threat_pressure" is about protected areas, not municipalities. Imazon divides the Legal
#' Amazon into cells of 10 km by 10 km and counts, each quarter, the cells with deforestation,
#' each cell going to the closest protected area: a \emph{threat} when
#' the deforestation is outside the area but within 10 km of it, a \emph{pressure} when it is
#' inside. Imazon publishes only the ten areas with the most cells in each ranking (all areas,
#' Indigenous Lands, federal conservation units and state conservation units, for threat and for
#' pressure), so an area that does not appear in a quarter is not necessarily without
#' deforestation, and no municipal version exists: the cell counts are not published per
#' municipality (see the IMAZON vignette). The "overall" ranking repeats areas that are also in the
#' other three, with the same counts: do not add the rankings together. The quarters are Imazon's:
#' 2020 is a single period (August 2019 to July 2020), and 2021 has three periods that are not
#' calendar quarters; the \code{period} column says which.
#'
#' This replaces the data \code{load_imazon()} returned until version 1.2.0
#' ("imazon_shp", a 0 to 3 classification of the municipalities, 2020), which was a file
#' Datazoom kept in a private Google Drive and not something Imazon publishes.
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated Imazon deforestation alerts, by municipality and month
#' data <- load_imazon(
#'   dataset = "sad_deforestation",
#'   raw_data = FALSE,
#'   time_period = 2020:2024,
#'   language = "eng"
#' )
#'
#' # download the quarterly rankings of protected areas by threat and pressure
#' rankings <- load_imazon(
#'   dataset = "threat_pressure",
#'   raw_data = FALSE,
#'   time_period = 2025,
#'   language = "eng"
#' )
#'
#' @export

load_imazon <- function(dataset, raw_data = FALSE, time_period = NULL, language = "eng") {
  ##############################
  ## Binding Global Variables ##
  ##############################

  ANO <- MES <- ESTADO <- MUNICIPIO <- AREAKM2 <- area <- municipality_code <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "imazon"
  param$dataset <- dataset
  param$time_period <- time_period
  param$language <- language
  param$raw_data <- raw_data

  # check if dataset and time_period are valid

  check_params(param)

  # The protected-area rankings are a different shape of data (no municipality, one file
  # per quarter): they have their own function below.
  if (param$dataset == "threat_pressure") {
    return(imazon_threat_pressure(param))
  }

  ######################
  ## Downloading Data ##
  ######################

  # FRAGILE: the data are the two CSV files behind Imazon's own SAD dashboard
  # (the manifest's imazon rows: .../sad/api/sad/desmatamento/municipios.csv and
  # .../degradacao/municipios.csv), already summed by Imazon's server into
  # month x municipality x sensor. They are the dashboard's data feed, not a
  # documented API: Imazon can change or retire them without notice. The
  # alternative copies on its S3 bucket are one row per alert polygon, with the
  # municipality blank for 99% of them, so they are no substitute.
  # resolve_imazon.R fetches both every week and checks the columns, the months
  # and the years against the dashboard's own /periodo endpoint.
  dat <- external_download(
    dataset = param$dataset,
    source = param$source
  )

  dat <- tibble::as_tibble(dat)

  if (!is.null(param$time_period)) {
    dat <- dat %>%
      dplyr::filter(ANO %in% param$time_period)
  }

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Engineering ##
  ######################

  # FRAGILE: the raw columns named here -- ANO, MES, ESTADO, MUNICIPIO and
  # AREAKM2 -- are the ones Imazon's files carry today (ALERTA and SENSOR too,
  # unused). A renamed column stops dplyr loudly; one that changed meaning (the
  # area in hectares, say) would not, which is why resolve_imazon.R also checks
  # the values (month 1-12, year within the dashboard's period, area in
  # square kilometers within what SAD has ever reported).

  # Several satellite sensors can report in the same municipality and month; the
  # alerts are different polygons, so the municipality-month's area is their sum.
  dat <- dat %>%
    dplyr::group_by(ANO, MES, ESTADO, MUNICIPIO) %>%
    dplyr::summarise(area = sum(AREAKM2), .groups = "drop") %>%
    dplyr::arrange(ANO, MES, ESTADO, MUNICIPIO)

  dat <- imazon_add_municipality_code(dat)

  ################################
  ## Harmonizing Variable Names ##
  ################################

  if (param$language == "eng") {
    dat_mod <- dat %>%
      dplyr::select(
        "year" = ANO, "month" = MES, "municipality_code" = municipality_code,
        "municipality" = MUNICIPIO, "state" = ESTADO, "area" = area
      )
  }
  if (param$language == "pt") {
    dat_mod <- dat %>%
      dplyr::select(
        "ano" = ANO, "mes" = MES, "cod_municipio" = municipality_code,
        "municipio" = MUNICIPIO, "uf" = ESTADO, "area" = area
      )
  }

  ####################
  ## Returning Data ##
  ####################

  return(tibble::as_tibble(dat_mod))
}

# The IBGE code of each row's municipality, from the package's `municipalities`
# table by name and state (Imazon gives no code). `dat` has ESTADO (two letters)
# and MUNICIPIO (the name, accents and all) and gets a `municipality_code` column.
#
# FRAGILE: the match is by name and state, not by code, so a name Imazon spells
# differently from the table (beyond accents, case and punctuation, which are
# ignored), or a state that is not the municipality's, finds no row.
# Those rows keep NA and the call warns. Checked 2026-10-30 on the whole
# history: the 624 municipalities of the deforestation alerts all match; of the
# 474 of the degradation alerts, 18 do not -- Imazon lists them under another
# state (Machadinho D'Oeste under MT, Porto Velho under AM, ...), 0.06% of the
# area. They are not guessed from the name alone: Imazon's state or its
# municipality could be the wrong one.
imazon_add_municipality_code <- function(dat) {
  ESTADO <- key <- code_muni <- name_muni <- abbrev_state <- municipality_code <- MUNICIPIO <- area <- NULL

  reference <- tibble::as_tibble(as.data.frame(datazoom.amazonia::municipalities)) %>%
    dplyr::transmute(
      municipality_code = code_muni,
      key = imazon_municipality_key(name_muni),
      ESTADO = abbrev_state
    )

  dat <- dat %>%
    dplyr::mutate(key = imazon_municipality_key(MUNICIPIO)) %>%
    dplyr::left_join(reference, by = c("key", "ESTADO")) %>%
    dplyr::select(-key)

  unmatched <- dat %>%
    dplyr::filter(is.na(municipality_code))

  if (nrow(unmatched) > 0) {
    names_unmatched <- unmatched %>%
      dplyr::distinct(MUNICIPIO, ESTADO)
    example <- utils::head(paste0(names_unmatched$MUNICIPIO, " (", names_unmatched$ESTADO, ")"), 5)
    warning(
      nrow(unmatched), " row(s), ", round(sum(unmatched$area), 1), " km2 (",
      round(100 * sum(unmatched$area) / sum(dat$area), 2), "% of the area), name ",
      nrow(names_unmatched), " municipality/state pair(s) that the package's municipalities table does not have, e.g. ",
      paste(example, collapse = ", "), ". Their municipality code is NA.",
      call. = FALSE
    )
  }

  dat
}

# "Querencia", "QUERÊNCIA" and "Querência" are one key; so are "Machadinho D'Oeste"
# and "MACHADINHO D’OESTE" (accents, case and punctuation are ignored; spaces are not).
imazon_municipality_key <- function(x) {
  toupper(gsub("[^A-Za-z0-9 ]", "", stringi::stri_trans_general(trimws(x), "Latin-ASCII")))
}

# ---------------------------------------------------------------------------
# Ameaça e Pressão (dataset "threat_pressure"): Imazon's quarterly rankings of
# protected areas by threat and pressure of deforestation.
# ---------------------------------------------------------------------------

# The columns of Imazon's quarterly CSV (what imazon_ap_check_file() requires).
imazon_ap_columns <- function() {
  c(
    "ano", "trimestre", "legenda", "recorte", "classe", "posicao", "celulas",
    "nome", "modalidade", "categoria", "uso", "jurisdicao", "estado"
  )
}

# Imazon's coded words -> the package's, for the three coded columns. A word that is not
# listed (a ranking Imazon may add) keeps Imazon's own text instead of turning into NA.
imazon_ap_labels <- function(language) {
  if (language == "eng") {
    return(list(
      ranking = c(
        geral = "overall", categ_ti = "indigenous_land",
        categ_uce = "state_conservation_unit", categ_ucf = "federal_conservation_unit"
      ),
      area_type = c(
        ti = "indigenous_land", uce = "state_conservation_unit", ucf = "federal_conservation_unit"
      ),
      indicator = c(ameaca = "threat", pressao = "pressure")
    ))
  }
  list(
    ranking = c(
      geral = "geral", categ_ti = "terra_indigena", categ_uce = "uc_estadual", categ_ucf = "uc_federal"
    ),
    area_type = c(ti = "terra_indigena", uce = "uc_estadual", ucf = "uc_federal"),
    indicator = c(ameaca = "ameaca", pressao = "pressao")
  )
}

imazon_ap_recode <- function(x, map) {
  x <- as.character(x)
  out <- unname(map[x])
  out[is.na(out)] <- x[is.na(out)]
  out
}

imazon_ap_blank_to_na <- function(x) {
  x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA_character_
  x
}

imazon_threat_pressure <- function(param) {
  if (!param$language %in% c("eng", "pt")) {
    stop("language must be \"eng\" or \"pt\".", call. = FALSE)
  }

  # FRAGILE: the data are the quarterly CSV files behind Imazon's own Ameaça e Pressão
  # dashboard (https://dashboards.imazongeo.org.br/ap/api/ap/download/<year>/<quarter>.csv),
  # and the quarters that exist come from the same dashboard's /periodo endpoint. Both are
  # the dashboard's data feed, not a documented API: Imazon can change or retire them
  # without notice. resolve_imazon.R fetches every quarter every week and checks them.
  # The manifest's url carries the year in $year$ and the quarter in $file_name$ (the file's
  # name in that url: 1 to 4); /periodo's url is derived from it.
  url <- dataset_url(source = param$source, dataset = param$dataset)
  quarters <- imazon_ap_quarters(url)

  if (!is.null(param$time_period)) {
    quarters <- quarters[quarters$year %in% param$time_period, , drop = FALSE]
  }

  files <- purrr::map2(quarters$year, quarters$quarter, function(year, quarter) {
    one <- tibble::as_tibble(external_download(
      dataset = param$dataset,
      source = param$source,
      year = year,
      file_name = as.character(quarter)
    ))
    imazon_ap_check_file(one, year, quarter)
    one
  })

  if (length(files) > 0) {
    dat <- tibble::as_tibble(data.table::rbindlist(files, use.names = TRUE))
  } else {
    # a time_period with no quarter (check_params() has already warned): no rows, same columns
    dat <- tibble::as_tibble(rlang::rep_named(imazon_ap_columns(), list(character(0))))
  }

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Engineering ##
  ######################

  # FRAGILE: the raw columns and the words in them -- recorte (geral, categ_ti, categ_uce,
  # categ_ucf), classe (ameaca, pressao), modalidade (ti, uce, ucf) -- are the ones Imazon's
  # files carry today. A renamed column stops loudly (imazon_ap_check_file()); a new word in a
  # coded column is kept as Imazon writes it, not dropped, so it shows up in the data.
  labels <- imazon_ap_labels(param$language)

  dat <- dat[order(
    dat$ano, dat$trimestre,
    match(dat$recorte, names(labels$ranking)),
    match(dat$classe, names(labels$indicator)),
    dat$posicao
  ), ]

  out <- tibble::tibble(
    year = as.integer(dat$ano),
    quarter = as.integer(dat$trimestre),
    period = as.character(dat$legenda),
    ranking = imazon_ap_recode(dat$recorte, labels$ranking),
    indicator = imazon_ap_recode(dat$classe, labels$indicator),
    rank = as.integer(dat$posicao),
    cells = as.integer(dat$celulas),
    protected_area = as.character(dat$nome),
    area_type = imazon_ap_recode(dat$modalidade, labels$area_type),
    category = imazon_ap_blank_to_na(dat$categoria),
    use = imazon_ap_blank_to_na(dat$uso),
    jurisdiction = imazon_ap_blank_to_na(dat$jurisdicao),
    states = imazon_ap_blank_to_na(dat$estado)
  )

  ################################
  ## Harmonizing Variable Names ##
  ################################

  if (param$language == "pt") {
    names(out) <- c(
      "ano", "trimestre", "periodo", "ranking", "indicador", "posicao", "celulas",
      "area_protegida", "tipo_area", "categoria", "uso", "jurisdicao", "estados"
    )
  }

  ####################
  ## Returning Data ##
  ####################

  return(out)
}

# The (year, quarter) pairs Imazon has published, from the dashboard's /periodo endpoint
# (derived from the manifest's url: .../ap/api/ap/download/$year$/$file_name$.csv ->
# .../ap/api/ap/periodo). The year 2026 may have quarters 1-3 only, 2021 has 1-3 and 2020
# has 1: which exist is Imazon's to say, so they are asked rather than assumed.
imazon_ap_quarters <- function(url) {
  period_url <- imazon_ap_period_url(url)
  imazon_ap_parse_periods(imazon_ap_fetch_periods(period_url), period_url)
}

imazon_ap_period_url <- function(url) {
  period_url <- sub("/download/.*$", "/periodo", url)
  if (identical(period_url, url)) {
    stop(
      "Cannot derive Imazon's list of periods from the manifest's url (", url, "): ",
      "it should contain '/download/'.",
      call. = FALSE
    )
  }
  period_url
}

# The one network call besides the downloads (tests replace it).
imazon_ap_fetch_periods <- function(period_url) {
  resp <- tryCatch(
    curl::curl_fetch_memory(
      period_url,
      handle = curl::new_handle(timeout = 60, connecttimeout = 20)
    ),
    error = function(e) e
  )
  if (inherits(resp, "error")) {
    stop("Could not read Imazon's list of periods (", period_url, "): ", conditionMessage(resp), call. = FALSE)
  }
  if (resp$status_code != 200L) {
    stop(
      "Could not read Imazon's list of periods (", period_url, "): HTTP ", resp$status_code,
      ". The dashboard's data feed may have moved.",
      call. = FALSE
    )
  }
  rawToChar(resp$content[resp$content != as.raw(0)])
}

# /periodo's JSON -> a tibble of year and quarter. The shape it expects is
# {"anos": [{"ano": 2025, "trimestres": [1, 2, 3, 4], ...}, ...], ...}.
imazon_ap_parse_periods <- function(text, period_url = "Imazon's list of periods") {
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  years <- if (is.list(parsed)) parsed$anos else NULL
  well_formed <- is.list(years) && length(years) > 0 && all(vapply(years, function(entry) {
    is.list(entry) && length(entry$ano) == 1L && is.numeric(entry$ano) &&
      length(entry$trimestres) > 0L && all(vapply(entry$trimestres, is.numeric, logical(1)))
  }, logical(1)))
  if (!well_formed) {
    stop(
      period_url, " did not answer a list of years with their quarters (\"anos\", each with ",
      "\"ano\" and \"trimestres\"): Imazon may have changed the dashboard's data feed.",
      call. = FALSE
    )
  }

  out <- tibble::tibble(
    year = rep(
      vapply(years, function(entry) as.integer(entry$ano), integer(1)),
      times = vapply(years, function(entry) length(entry$trimestres), integer(1))
    ),
    quarter = as.integer(unlist(lapply(years, function(entry) entry$trimestres)))
  )
  out[order(out$year, out$quarter), ]
}

# One downloaded quarter must have the columns above and be the period that was asked for
# (an answer for another period would be silently mixed into the result otherwise).
imazon_ap_check_file <- function(dat, year, quarter) {
  missing <- setdiff(imazon_ap_columns(), names(dat))
  if (length(missing) > 0) {
    stop(
      "Imazon's threat and pressure file for ", year, ", quarter ", quarter, " no longer has the ",
      "columns load_imazon() reads (missing: ", paste(missing, collapse = ", "), "). ",
      "Imazon may have changed the dashboard's data feed.",
      call. = FALSE
    )
  }
  if (nrow(dat) == 0L || !all(dat$ano == year) || !all(dat$trimestre == quarter)) {
    stop(
      "Imazon's threat and pressure file for ", year, ", quarter ", quarter, " is empty or holds ",
      "another period (years ", paste(unique(dat$ano), collapse = ", "), "; quarters ",
      paste(unique(dat$trimestre), collapse = ", "), ").",
      call. = FALSE
    )
  }
  invisible(dat)
}
