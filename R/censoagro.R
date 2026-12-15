#' @title Censo Agropecuario
#'
#' @description Loads information on agricultural establishments and activities
#'
#' @param dataset A dataset name ("agricultural_land_area", "agricultural_area_use", "agricultural_employees_tractors", "agricultural_producer_condition", "animal_production", "animal_products", "vegetable_production_area", "vegetable_production_permanent", "vegetable_production_temporary", "livestock_production").
#' @inheritParams load_baci
#' @param geo_level A \code{string} that defines the geographic level of the data. Can be of "country" or "state".
#'    * For dataset "livestock_production", can only be "municipality"
#'
#' @return A \code{tibble}.
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated land area data at the country level in 2006
#' data <- load_censoagro(
#'   dataset = "agricultural_land_area",
#'   raw_data = FALSE,
#'   geo_level = "country",
#'   time_period = 2006,
#'   language = "eng"
#' )
#'
#' # download treated temporary crop data by state in 1995
#' data <- load_censoagro(
#'   dataset = "vegetable_production_temporary",
#'   raw_data = FALSE,
#'   geo_level = "state",
#'   time_period = 1995,
#'   language = "pt"
#' )
#'
#' @export

load_censoagro <- function(dataset, raw_data = FALSE,
                           geo_level, time_period, language = "eng") {
  ###########################
  ## Bind Global Variables ##
  ###########################

  sidra_code <- available_time <- legal_amazon <- municipio_codigo <- ano <- NULL
  ano_codigo <- geo_id <- nivel_territorial <- nivel_territorial_codigo <- NULL
  unidade_de_medida <- unidade_de_medida_codigo <- valor <- variavel <- variavel_codigo <- NULL
  group_id <- unit_id <- NULL


  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "censoagro"
  param$dataset <- dataset
  param$raw_data <- raw_data
  param$geo_level <- geo_level
  param$time_period <- time_period
  param$language <- language

  if (is.numeric(param$dataset)) {
    known <- sidra_dataset_of_table(param$source, param$dataset)
    if (!is.null(known)) {
      param$dataset <- known
    }
  }

  if (!is.numeric(param$dataset)) {
    raw_code <- datasets_link(source = param$source, dataset = param$dataset) %>%
      purrr::pluck("sidra_code")
    code_parts <- sidra_code_parts(raw_code)
    param$code <- code_parts$table
    param$classific <- code_parts$classific
    param$category <- code_parts$category
  } else {
    # Unlisted SIDRA table number: keep sidra_download()'s legacy default
    # (classific = "all", category = "all") instead of dropping classifications.
    param$code <- param$dataset
    param$classific <- "all"
    param$category <- "all"
  }

  # check if dataset and time_period are valid

  check_params(param)

  ##############
  ## Download ##
  ##############

  # FRAGILE: every Censo Agro dataset's SIDRA table id and classification
  # (`263/c220/all`, `264/c222/all`, `265`, `280/c12441/all`, `281/c12443/all`,
  # `282/c12444/all`, `283/c12445/all`, `1730/c227/all`, `1731/c226/all`,
  # `6907/c12443/110056`) comes from the manifest via sidra_code_parts().
  # A bare code (265) means "no classification" and routes through
  # sidra_get_table() to avoid sidrar scraping IBGE's Cloudflare-challenged
  # HTML page. Verified every run by actions/scrapers/resolve_censoagro.R.
  dat <- as.list(as.character(param$time_period)) %>%
    purrr::map(function(year_num) {
      suppressWarnings(
        sidra_download(
          sidra_code = param$code,
          year = year_num,
          geo_level = param$geo_level,
          classific = param$classific,
          category = param$category
        )
      )
    }) %>%
    dplyr::bind_rows() %>%
    tibble::as_tibble()

  ## Return Raw Data

  if (param$raw_data) {
    return(dat)
  }

  ######################
  ## Data Enginnering ##
  ######################

  dat <- dat %>%
    janitor::clean_names() %>%
    dplyr::mutate_all(function(var) {
      stringi::stri_trans_general(str = var, id = "Latin-ASCII")
    })

  dat <- dat %>%
    dplyr::select(-c(nivel_territorial_codigo, nivel_territorial, ano_codigo)) %>%
    dplyr::mutate(valor = as.numeric(valor))

  # FRAGILE: relies on the classification label appearing as the last column
  # of sidrar's response (renamed to `group_id`) for all classified historical
  # tables, on unit code 1620 ("Mil cabecas") in `animal_production`, and on
  # variable id 216 ("Area colhida") being excluded when filling `unit_id`.
  # Table variables and classifications are re-verified by
  # actions/scrapers/resolve_censoagro.R.
  if (param$dataset %in% c(
    "agricultural_land_area", "agricultural_area_use", "agricultural_producer_condition",
    "animal_production", "animal_products", "vegetable_production_area",
    "vegetable_production_temporary", "vegetable_production_permanent"
  )) {
    dat <- dat %>%
      dplyr::rename("group_id" = dplyr::last_col())
  }

  # standardizing measuring units

  if (param$dataset == "animal_production") {
    dat <- dat %>%
      dplyr::mutate(
        valor = dplyr::case_when(
          unidade_de_medida_codigo == 1620 ~ 1000 * valor,
          .default = valor
        )
      )
  }
  if (param$dataset %in% c(
    "animal_production", "vegetable_production_area",
    "vegetable_production_temporary", "vegetable_production_permanent"
  )) {
    dat <- dat %>%
      dplyr::mutate(
        "unit_id" = dplyr::case_when(variavel_codigo != 216 ~ unidade_de_medida)
      ) %>%
      dplyr::group_by(ano, group_id) %>%
      tidyr::fill(unit_id) %>%
      dplyr::ungroup()
  }

  ## Only Keep Valid Observations

  dat <- dat %>%
    tidyr::drop_na(valor)

  #########################################
  ## Create Geographical Unit Identifier ##
  #########################################

  if (geo_level == "country") {
    dat$geo_id <- dat$brasil
    dat <- dplyr::select(dat, -"brasil_codigo", -"brasil")
  }

  if (geo_level == "state") {
    dat$geo_id <- dat$unidade_da_federacao_codigo
    dat <- dplyr::select(dat, -"unidade_da_federacao_codigo", -"unidade_da_federacao")
  }

  if (geo_level == "municipality") {
    dat$geo_id <- dat$municipio_codigo
    dat <- dplyr::select(dat, -"municipio", -"municipio_codigo")
  }

  dat <- dat %>%
    dplyr::select(-unidade_de_medida, -unidade_de_medida_codigo)

  dat <- dat %>%
    dplyr::arrange(variavel_codigo, variavel) %>%
    tidyr::pivot_wider(
      id_cols = dplyr::any_of(c("ano", "geo_id", "group_id", "unit_id")),
      names_from = variavel:variavel_codigo,
      values_from = valor,
      names_sep = "_V",
      values_fill = NA
    ) %>%
    janitor::clean_names()

  ################################
  ## Harmonizing Variable Names ##
  ################################

  dat_mod <- dat

  ##########################
  ## Returning Data Frame ##
  ##########################

  return(dat_mod)
}
