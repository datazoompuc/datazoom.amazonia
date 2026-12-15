#' @title BACI - Global foreign trade
#'
#' @description Loads disaggregated data on bilateral trade flows for more than 5000 products and 200 countries.
#'
#' @param dataset A dataset name ("HS92").
#' @param raw_data A \code{boolean} setting the return of raw (\code{TRUE}) or processed (\code{FALSE}) data.
#' @param time_period A \code{numeric} indicating for which years the data will be loaded, in the format YYYY. Can be any vector of numbers, such as 2010:2012.
#' @param language A \code{string} that indicates in which language the data will be returned. Portuguese ("pt") and English ("eng") are supported.
#'
#' @return A \code{list} of tibbles (if \code{raw_data} = \code{TRUE}) or a tibble (if \code{raw_data} = \code{FALSE}).
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated trade data for 2016 (HS92 classification)
#' trade_2016 <- load_baci(
#'   dataset = "HS92",
#'   raw_data = FALSE,
#'   time_period = 2016,
#'   language = "eng"
#' )
#'
#' @export

load_baci <- function(dataset = "HS92", raw_data = FALSE, time_period,
                      language = "eng") {
  ###########################
  ## Bind Global Variables ##
  ###########################

  available_time <- i <- j <- k <- v <- co_sh6 <- no_sh6_por <- NULL
  produto <- no_sh6 <- valor <- product <- code <- NULL
  country <- country_code <- exporter <- importer <- no_sh6_por <- product_code <- NULL

  #############################
  ## Define Basic Parameters ##
  #############################

  param <- list()
  param$source <- "baci"
  param$dataset <- dataset
  param$raw_data <- raw_data
  param$time_period <- time_period
  param$language <- language

  # check if dataset and time_period are valid

  check_params(param)

  #################
  ## Downloading ##
  #################

  base::message("The download can take some time (~10-30mins)")

  dat <- external_download(
    source = param$source,
    dataset = param$dataset,
    year = param$time_period,
  )

  ## Return Raw Data

  if (param$raw_data) {
    return(purrr::map(dat, tibble::as_tibble))
  }

  ######################
  ## Data Engineering ##
  ######################

  # Binding elements
  dat <- dat %>%
    data.table::rbindlist() %>%
    tibble::as_tibble()

  ## Turning country codes into names

  # Transforming country codes into country names
  countries_dict <- load_dictionary(dataset = "baci_countries")

  # picking only country names in the chosen language
  countries_dict <- countries_dict %>%
    dplyr::select(c(country_code, "country" = paste0("country_", param$language)))

  # converting exporters ("i" column)
  dat <- dat %>%
    dplyr::left_join(countries_dict, by = c("i" = "country_code")) %>%
    dplyr::rename("exporter" = country)

  # converting importers ("j" column)
  dat <- dat %>%
    dplyr::left_join(countries_dict, by = c("j" = "country_code")) %>%
    dplyr::rename("importer" = country)

  # removing the old columns
  dat <- dat %>%
    dplyr::select(-c(i, j))

  ## Turning product codes into names

  dic <- load_baci_dic(language = param$language)

  dat <- dat %>%
    dplyr::left_join(dic, by = c("k" = "product_code"))


  ################################
  ## Harmonizing Variable Names ##
  ################################

  # FRAGILE: both rename blocks below assume BACI's raw column names are
  # exactly t/k/v/q (plus i/j/product from the joins above) -- CEPII's own
  # documented schema, but nothing here re-verifies it against the actual
  # downloaded file. A column rename or reorder upstream would make
  # dplyr::rename() error on a missing column (loud) or, worse, silently
  # rename the WRONG column if CEPII ever reused one of these single letters
  # for something else.
  if (param$language == "eng") {
    dat_mod <- dat %>%
      dplyr::rename(
        "year" = t,
        "product_code" = k,
        "value" = v,
        "quantity" = q,
        "product_name" = product
      )
  }
  if (param$language == "pt") {
    dat_mod <- dat %>%
      dplyr::rename(
        "ano" = t,
        "cod_produto" = k,
        "valor" = v,
        "quantidade" = q,
        "exportador" = exporter,
        "importador" = importer,
        "nome_produto" = product
      )
  }

  return(dat_mod)
}



load_baci_dic <- function(language) {
  # Bind Global Variables

  locale <- co_sh6 <- co_sh4 <- co_sh2 <- co_ncm_secrom <- no_sh6_ing <- no_sh4_ing <- no_sh2_ing <- no_sec_ing <- NULL
  no_sh6_por <- product_code <- NULL

  #########################
  ## Download Dictionary ##
  #########################

  # This table is Brazilian COMEX's own product-code dictionary (NCM_SH.csv on
  # the ministry's balanca host, balanca.mdic.gov.br since 2026-10-19), not
  # part of CEPII's BACI archive itself -- so it is not a "baci" dataset
  # (check_params() would accept it as one for load_baci()) but the manifest's
  # comex_dic/hs_codes row, the very file R/comex.R's load_trade_dic("hs")
  # reads. Until 2026-10-28 it had a duplicate row of its own,
  # baci_dic/product_codes, owned by resolve_baci.R: two rows for one file.
  # Reading it via dataset_url() (never a literal) is what lets a host change be
  # fixed through the manifest alone, for installed versions too. Its row is
  # owned by resolve_comex.R, which re-checks it every run, including the
  # columns selected below; until 2026-10-19 nothing did, so nothing noticed the
  # old host's TLS certificate expire (2026-10-03) and load_baci() stopped here,
  # after the multi-GB download (issue #353).
  url <- dataset_url(source = "comex_dic", dataset = "hs_codes")
  if (is.na(url)) {
    stop(
      "No download URL found for source 'comex_dic', dataset 'hs_codes' -- ",
      "the manifest has no such row (an outdated manifest or package snapshot?)."
    )
  }

  base::message("Downloading dictionary for product codes")

  # balanca_read_delim() is readr::read_delim() with a certificate-error
  # fallback for this host, which omits its intermediate CA -- R/balanca_tls.R.
  dic <- base::suppressMessages(balanca_read_delim(url, delim = ";", locale = readr::locale(encoding = "Latin1"), progress = TRUE))

  #####################
  ## Data Processing ##
  #####################

  dic <- dic %>%
    dplyr::mutate_if(is.character, function(var) {
      stringi::stri_trans_general(str = var, id = "Latin-ASCII")
    }) %>%
    janitor::clean_names()

  # Harmonizing names

  # FRAGILE: co_sh6/no_sh6_por/no_sh6_ing are NCM_SH.csv's column names (a
  # Brazilian COMEX table, not CEPII's) after janitor::clean_names() --
  # checked on the live header 2026-10-19 ("CO_SH6";"NO_SH6_POR";
  # "NO_SH6_ESP";"NO_SH6_ING";"CO_SH4";...). This select() is NOT a guard:
  # the "Bind Global Variables" NULLs at the top of this function make
  # tidyselect resolve a missing column name to nothing, with only a
  # deprecation warning, instead of erroring (measured 2026-10-19). So a
  # renamed co_sh6 or no_sh6_ing vanishes here and fails one select() later
  # under a misleading name ("Column `product_eng` doesn't exist" -- the same
  # message the server's placeholder gets, see below), and a renamed
  # no_sh6_por under language = "eng" would vanish without any error at all.
  # The real guard is resolve_comex.R's COMEX_DICTIONARIES$hs_codes$baci_required
  # check of the live header, once per run. That resolver also guards two things
  # nothing here can: the file is Latin-1, not UTF-8 (verified at the byte level
  # 2026-10-18; hence the Latin1 locale above), and a path that no longer
  # exists does not 404 -- the host answers 200/206 with a text/plain Joomla
  # placeholder, which read_delim() parses into a one-column table.
  dic <- dic %>%
    dplyr::select(
      "product_code" = co_sh6,
      "product_pt" = no_sh6_por,
      "product_eng" = no_sh6_ing
    )

  dic <- dic %>%
    dplyr::select(c(product_code, "product" = paste0("product_", language)))

  # FRAGILE: as.integer() on a non-numeric product_code (e.g. if the source
  # ever ships a code with a letter or leading zero lost) coerces to NA
  # silently, per R's usual as.integer() behavior -- no warning surfaces
  # here, and the row just fails to join later instead of erroring where the
  # actual problem is.
  dic <- dic %>%
    dplyr::mutate(dplyr::across(product_code, as.integer))

  return(dic)
}
