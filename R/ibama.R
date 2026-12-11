#' @title IBAMA - Brazilian Institute for the Environment and Renewable Natural Resources
#'
#' @description Loads information on environmental fines in the Amazon region
#'
#' @param dataset A dataset name ("embargoed_areas", "distributed_fines", or "collected_fines")
#' @inheritParams load_baci
#' @param states A \code{string} specifying for which states to download the data. It is "all" by default, but can be a single state such as "AC" or any vector such as c("AC", "AM"). Does not apply to the "embargoed_areas" dataset.
#' @param language A \code{string} that indicates in which language the data will be returned. Currently, only Portuguese ("pt") and English ("eng") are supported.
#'
#' @return A \code{tibble}.
#'
#' @examplesIf interactive()
#' ### DO NOT RUN ###
#' # download treated embargoed areas data in english
#' data <- load_ibama(
#'   dataset = "embargoed_areas",
#'   raw_data = FALSE,
#'   language = "eng"
#' )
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
  cpf_ou_cnpj <- cod_municipio <- ano <- mes <- month <- year <- municipality_code <- NULL
  n_infracoes <- n_ja_julgado <- n_cpf_cnpj_unicos <- NULL
  municipio_infracao <- uf_infracao <- uf <- NULL
  municipio <- name_muni <- code_muni <- municipality <- NULL
  data_auto <- abbrev_state <- ultima_atualizacao_relatorio <- tipo_auto <- valor_do_auto <- NULL
  acao_fiscalizatoria <- amazonia_legal <- cod_tipo_bioma <- cod_uf_tad <- cpf_cnpj_embargado <- NULL
  dat_embargo <- dat_impressao <- dat_ult_alter_geom <- data_embargo <- data_impressao <- NULL
  data_ult_alter_geom <- des_infracao <- des_localizacao <- des_locali <- des_tad <- hora_embargo <- NULL
  hora_impressao <- hora_ult_alter_geom <- nome_pessoa_embargada <- nome_embar <- cpf_cnpj_e <- NULL
  num_auto_infracao <- num_auto_i <- serie_auto <- ser_auto_infracao <- ser_tad <- NULL
  num_processo <- num_proces <- ordem_fiscalizacao <- ordem_fisc <- cd_acao_fi <- NULL
  qtd_area_desmatada <- qtd_area_d <- qtd_area_embargada <- qtd_area_e <- NULL
  sit_desmatamento <- sit_desmat <- state <- location_description <- NULL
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
    param$states <- c(
      "RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN",
      "PB", "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC",
      "RS", "MS", "MT", "GO", "DF"
    )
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

  if (dataset == "embargoed_areas") {
    dat <- dat %>%
      dplyr::bind_rows() %>%
      janitor::clean_names() %>%
      dplyr::mutate(dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")))

    for (col_dt in intersect(c("dat_embargo", "dat_impressao", "dat_ult_alter_geom"), names(dat))) {
      date_col <- sub("^dat_", "data_", col_dt)
      time_col <- sub("^dat_", "hora_", col_dt)
      parts <- strsplit(as.character(dat[[col_dt]]), " ", fixed = TRUE)
      dat[[date_col]] <- as.Date(vapply(parts, function(p) if (length(p) >= 1) p[1] else NA_character_, character(1)), format = "%Y-%m-%d")
      dat[[time_col]] <- vapply(parts, function(p) if (length(p) >= 2) p[2] else NA_character_, character(1))
    }

    if ("qtd_area_embargada" %in% names(dat)) {
      dat$qtd_area_embargada <- suppressWarnings(as.numeric(gsub(",", ".", as.character(dat$qtd_area_embargada), fixed = TRUE)))
    }

    dat$code_muni_fonte <- if ("cod_municipio" %in% names(dat)) {
      suppressWarnings(as.numeric(dat$cod_municipio))
    } else {
      NA_real_
    }
    dat$ibama_row_id <- seq_len(nrow(dat))

    munic <- external_download(source = "internal", dataset = "geo_municipalities")
    muni_cols <- municipal_overlay_columns()
    munic_lookup <- sf::st_drop_geometry(munic)[, muni_cols, drop = FALSE]

    has_wkt <- if ("geom_area_embargada" %in% names(dat)) {
      !is.na(dat$geom_area_embargada) & nzchar(trimws(dat$geom_area_embargada))
    } else {
      rep(FALSE, nrow(dat))
    }

    valid_idx <- integer(0)
    valid_geoms <- list()
    if (any(has_wkt)) {
      cand_idx <- which(has_wkt)
      for (k in seq_along(cand_idx)) {
        i <- cand_idx[k]
        g <- tryCatch({
          sfc <- sf::st_as_sfc(dat$geom_area_embargada[i], crs = 4674)
          sfc <- sf::st_make_valid(sfc)
          if (length(sfc) == 1 && !sf::st_is_empty(sfc) && all(sf::st_is_valid(sfc))) sfc[[1]] else NULL
        }, error = function(e) NULL)
        if (!is.null(g)) {
          valid_idx <- c(valid_idx, i)
          valid_geoms[[length(valid_geoms) + 1L]] <- g
        }
      }
    }

    overlay_df <- NULL
    if (length(valid_idx)) {
      poly_sf <- sf::st_sf(
        dat[valid_idx, , drop = FALSE],
        geometry = sf::st_sfc(valid_geoms, crs = 4674)
      )
      overlay_df <- sf::st_drop_geometry(
        municipal_overlay(polygons = poly_sf, municipalities = munic, id_column = "ibama_row_id")
      )
      overlay_df$muni_method <- ifelse(is.na(overlay_df$code_muni), NA_character_, "intersection")
      unmatched_overlay <- is.na(overlay_df$code_muni) & !is.na(overlay_df$code_muni_fonte)
      if (any(unmatched_overlay)) {
        idx_m <- match(overlay_df$code_muni_fonte[unmatched_overlay], as.numeric(munic_lookup$code_muni))
        for (col in muni_cols) {
          overlay_df[[col]][unmatched_overlay] <- munic_lookup[[col]][idx_m]
        }
        overlay_df$code_muni[unmatched_overlay] <- overlay_df$code_muni_fonte[unmatched_overlay]
        overlay_df$muni_method[unmatched_overlay] <- "declared"
      }
    }

    no_geom_idx <- setdiff(seq_len(nrow(dat)), valid_idx)
    no_geom_df <- NULL
    if (length(no_geom_idx)) {
      no_geom_df <- dat[no_geom_idx, , drop = FALSE]
      for (col in muni_cols) {
        no_geom_df[[col]] <- munic_lookup[[col]][NA_integer_]
      }
      no_geom_df$code_muni <- NA_real_
      no_geom_df$source_area_m2 <- NA_real_
      no_geom_df$intersection_area_m2 <- NA_real_
      no_geom_df$is_sliver <- NA
      no_geom_df$muni_method <- NA_character_

      # 2nd tier: point-in-polygon using NUM_LONGITUDE_TAD / NUM_LATITUDE_TAD
      lon_pt <- if ("num_longitude_tad" %in% names(no_geom_df)) {
        suppressWarnings(as.numeric(gsub(",", ".", as.character(no_geom_df$num_longitude_tad), fixed = TRUE)))
      } else {
        rep(NA_real_, nrow(no_geom_df))
      }
      lat_pt <- if ("num_latitude_tad" %in% names(no_geom_df)) {
        suppressWarnings(as.numeric(gsub(",", ".", as.character(no_geom_df$num_latitude_tad), fixed = TRUE)))
      } else {
        rep(NA_real_, nrow(no_geom_df))
      }
      valid_pt <- !is.na(lon_pt) & !is.na(lat_pt) &
        lon_pt >= -75 & lon_pt <= -28 & lat_pt >= -35 & lat_pt <= 6

      if (any(valid_pt)) {
        pt_sf <- sf::st_as_sf(
          data.frame(
            ibama_row_id = no_geom_df$ibama_row_id[valid_pt],
            lon = lon_pt[valid_pt],
            lat = lat_pt[valid_pt]
          ),
          coords = c("lon", "lat"),
          crs = 4674
        )
        pt_sf <- sf::st_transform(pt_sf, municipal_overlay_crs())
        munic_albers <- municipal_overlay_prepare(munic[, muni_cols])
        pt_joined <- sf::st_drop_geometry(
          sf::st_join(pt_sf, munic_albers, join = sf::st_within, left = TRUE)
        )
        pt_joined <- pt_joined[!duplicated(pt_joined$ibama_row_id), , drop = FALSE]
        matched_pt <- !is.na(pt_joined$code_muni)
        if (any(matched_pt)) {
          target_rows <- match(pt_joined$ibama_row_id[matched_pt], no_geom_df$ibama_row_id)
          for (col in muni_cols) {
            no_geom_df[[col]][target_rows] <- pt_joined[[col]][matched_pt]
          }
          no_geom_df$muni_method[target_rows] <- "point"
        }
      }

      # 3rd tier: fallback to source-declared COD_MUNICIPIO
      still_unmatched <- is.na(no_geom_df$code_muni) & !is.na(no_geom_df$code_muni_fonte)
      if (any(still_unmatched)) {
        idx_m <- match(no_geom_df$code_muni_fonte[still_unmatched], as.numeric(munic_lookup$code_muni))
        for (col in muni_cols) {
          no_geom_df[[col]][still_unmatched] <- munic_lookup[[col]][idx_m]
        }
        no_geom_df$code_muni[still_unmatched] <- no_geom_df$code_muni_fonte[still_unmatched]
        no_geom_df$muni_method[still_unmatched] <- "declared"
      }
    }

    dat <- dplyr::bind_rows(overlay_df, no_geom_df) %>%
      dplyr::select(-dplyr::any_of(c("ibama_row_id", "geom_area_embargada"))) %>%
      dplyr::left_join(
        datazoom.amazonia::municipalities %>% dplyr::select(code_muni, legal_amazon),
        by = "code_muni"
      ) %>%
      dplyr::mutate(
        muni_divergent = !is.na(code_muni) & !is.na(code_muni_fonte) &
          (as.numeric(code_muni) != as.numeric(code_muni_fonte))
      ) %>%
      tibble::as_tibble()

    if (param$language == "pt") {
      dat <- dat %>%
        dplyr::mutate(
          muni_method = dplyr::recode(
            muni_method,
            "intersection" = "intersecao",
            "point" = "ponto",
            "declared" = "declarado",
            .default = muni_method
          )
        )
      dat_mod <- dat %>%
        dplyr::select(-dplyr::any_of(c("municipio", "cod_municipio", "cod_uf_tad", "uf"))) %>%
        dplyr::rename(dplyr::any_of(c(
          cod_municipio = "code_muni",
          municipio = "name_muni",
          cod_uf = "code_state",
          uf = "abbrev_state",
          nome_uf = "name_state",
          cod_regiao = "code_region",
          regiao = "name_region",
          cod_municipio_fonte = "code_muni_fonte",
          divergencia_municipio = "muni_divergent",
          metodo_municipio = "muni_method",
          area_fonte_m2 = "source_area_m2",
          area_intersecao_m2 = "intersection_area_m2",
          e_lasca = "is_sliver",
          amazonia_legal = "legal_amazon"
        )))
    } else {
      dat_mod <- dat %>%
        dplyr::select(-dplyr::any_of(c("municipio", "cod_municipio", "cod_uf_tad", "uf"))) %>%
        dplyr::rename(dplyr::any_of(c(
          municipality_code = "code_muni",
          municipality = "name_muni",
          state_code = "code_state",
          state = "abbrev_state",
          state_name = "name_state",
          region_code = "code_region",
          region = "name_region",
          code_muni_source = "code_muni_fonte",
          location_description = "des_localizacao",
          embargoed_person_name = "nome_embargado",
          embargoed_cpf_cnpj = "cpf_cnpj_embargado",
          process_number = "num_processo",
          tad_description = "des_tad",
          embargo_date = "data_embargo",
          embargo_time = "hora_embargo",
          print_date = "data_impressao",
          print_time = "hora_impressao",
          last_geom_update_date = "data_ult_alter_geom",
          last_geom_update_time = "hora_ult_alter_geom",
          infringement_number = "num_auto_infracao",
          embargoed_area_amount = "qtd_area_embargada",
          fiscal_action = "cd_acao_fiscalizatoria",
          fiscal_order = "ordem_fiscalizacao",
          longitude = "num_longitude_tad",
          latitude = "num_latitude_tad"
        )))
    }

    return(dat_mod)
  }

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

  if (dataset == "embargoed_areas") {
    ## Minor corrections
    dat <- dat %>%
      tidyr::separate(col = dat_embarg, into = c("data_embargo", "hora_embargo"), sep = " ") %>%
      tidyr::separate(col = dat_impres, into = c("data_impressao", "hora_impressao"), sep = " ") %>%
      tidyr::separate(col = dat_ult_al, into = c("data_ult_alter_geom", "hora_ult_alter_geom"), sep = " ") %>%
      suppressWarnings() %>%
      dplyr::mutate(dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")),
        data_embargo = as.Date(data_embargo, "%d/%m/%y"),
        data_impressao = as.Date(data_impressao, "%d/%m/%y"),
        data_ult_alter_geom = as.Date(data_ult_alter_geom, "%d/%m/%y"),
        dplyr::across(dplyr::starts_with("qtd"), ~ gsub("[,]", ".", .x) %>% as.numeric())
      )
  }

  dat <- dat %>%
    tibble::as_tibble()

  ################################
  ## Harmonizing Variable Names ##
  ################################

  if (dataset == "embargoed_areas") {
    if (param$language == "pt") {
      dat_mod <- dat %>%
        dplyr::select(-municipio, -dplyr::any_of("cod_uf_tad")) %>%
        dplyr::rename(
          municipio      = name_muni,
          cod_municipio  = code_muni,
          amazonia_legal = legal_amazon
        ) %>%
        dplyr::relocate(c(municipio, cod_municipio, amazonia_legal), .before = uf)
    }

    if (param$language == "eng") {
      dat_mod <- dat %>%
        dplyr::select(-municipio, -dplyr::any_of("cod_uf_tad")) %>%
        dplyr::rename(
          municipality              = name_muni,
          municipality_code         = code_muni,
          state                     = uf,
          location_description      = des_locali,
          embargoed_person_name     = nome_embar,
          embargoed_cpf_cnpj        = cpf_cnpj_e,
          process_number            = num_proces,
          tad_description           = des_tad,
          embargo_date              = data_embargo,
          embargo_time              = hora_embargo,
          print_date                = data_impressao,
          print_time                = hora_impressao,
          last_geom_update_date     = data_ult_alter_geom,
          last_geom_update_time     = hora_ult_alter_geom,
          infringement_number       = num_auto_i,
          infringement_series       = serie_auto,
          deforested_area_amount    = qtd_area_d,
          embargoed_area_amount     = qtd_area_e,
          biome_type_code           = cod_tipo_b,
          fiscal_action             = cd_acao_fi,
          fiscal_order              = ordem_fisc,
          infringement_description  = des_infrac,
          longitude                 = num_longit,
          latitude                  = num_latitu
        ) %>%
        dplyr::relocate(c(municipality, municipality_code, legal_amazon), .before = state)
    }
  }

  if (dataset %in% c("collected_fines", "distributed_fines")) {
    dat <- dat %>%
      dplyr::select(-municipio) %>%
      dplyr::relocate(code_muni, name_muni, uf, data_auto)

    if (param$language == "pt") {
      dat_mod <- dat %>%
        dplyr::rename(
          "cod_municipio" = name_muni,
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
