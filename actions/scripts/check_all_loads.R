# actions/scripts/check_all_loads.R

args_cli <- commandArgs(trailingOnly = TRUE)
target_fn <- NULL

 if (length(args_cli) >= 2 && args_cli[1] == "--fn") target_fn <- args_cli[2]


if (!requireNamespace("datazoom.amazonia", quietly = TRUE)) {
  stop("Pacote datazoom.amazonia não está instalado. Verifique o step setup-r-dependencies.")
}
library(datazoom.amazonia)

# Avoid iterative authentication in CI (googledrive)
if (requireNamespace("googledrive", quietly = TRUE)) {
  options(gargle_oauth_cache = FALSE)
  googledrive::drive_deauth()
}

# Config
TIME_PERIOD <- 2022  # ano conservador com boa cobertura na maioria das fontes; atualizar a cada 1-2 anos
LANGUAGE    <- "pt"
RAW_DATA    <- FALSE
GEO_LEVEL   <- "state"

# Overrides de time_period para funções com cadência não-anual ou anos válidos restritos
# load_degrad: programa descontinuado, dados apenas até 2016; um único ano não
#   exercita o harmonize_degrad_year_crs() de R/degrad.R -- os shapefiles brutos
#   têm 3 grupos de CRS (2007-2009 sem CRS, 2010-2014 SAD69, 2015-2016 SIRGAS 2000),
#   então c(2009, 2010, 2016) cruza os dois limites entre grupos numa só chamada
#   (issue #350; sem a correção, esta chamada falha com "arguments have different crs")
# load_ips: anos válidos são 2014, 2018, 2021, 2023 — usar o mais recente
# load_population: a série está em quatro tabelas do SIDRA (R/population.R,
#   population_special_tables): 793 (2007), 1378 (2010), 4714 (2022) e 6579 (estimativas,
#   o resto); c(2007, 2010, 2021, 2022) pede cada uma delas uma vez
# load_cempre: a série está em duas tabelas do SIDRA (R/cempre.R, cempre_closed_tables): 6449 (2006-2021,
#   série encerrada) e 9418 (2022 em diante); c(2021, 2022) pede cada uma delas uma vez. Com o ano padrão
#   (2022) esta verificação falhava enquanto o load_cempre() só conhecia a tabela 6449
# load_censoagro: Censo Agropecuário; anos disponíveis 1995, 2006, 2017 — usar o mais recente
TIME_PERIOD_BY_FN <- list(
  load_degrad    = c(2009, 2010, 2016),
  load_ips       = 2023,
  load_population = c(2007, 2010, 2021, 2022),
  load_cempre    = c(2021, 2022),
  load_censoagro = 2017,
  load_pibmunic  = 2021   # último ano com todas as variáveis (valor adicionado por atividade, impostos); o SIDRA tem 2022 e 2023 só com PIB e participações (resolve_pibmunic.R, ponto 3)
)

# Overrides de raw_data por dataset
# seeg: o dataset agregado só funciona com raw_data = TRUE
RAW_DATA_BY_DS <- list(
  seeg = TRUE
)

# Overrides de geo_level por dataset
# livestock_production: só aceita geo_level = "municipality"
# mapbiomas_transition: "biome" é muito menor que "municipality"
# mapbiomas_mining: "indigenous_land" é menor que "municipality"
# ppm_cow_farming: tabela 94 não tem classificação e vai por sidra_get_table()
#   (R/download.R); em "municipality" cobre também o ramo "City" dessa rota (~10 s).
#   O ramo "State" dela segue coberto por ppm_sheep_farming (tabela 95).
GEO_LEVEL_BY_DS <- list(
  livestock_production                  = "municipality",
  mapbiomas_transition                  = "biome",
  mapbiomas_mining                      = "indigenous_land",
  ppm_cow_farming                       = "municipality"
)



datasets_by_fn <- list(
  load_aneel = c(
    "energy_development_budget",
    "energy_generation",
    "energy_enterprises_distributed"
  ),
  load_baci  = "HS92",
  load_br_trade = c("export_mun",
                    "import_mun",
                    "export_prod",
                    "import_prod"
  ),
  load_cempre   = "cempre",
  load_censoagro = c(
    "agricultural_land_area",
    "agricultural_area_use",
    "agricultural_employees_tractors",
    "agricultural_producer_condition",
    "animal_production",
    "animal_products",
    "vegetable_production_area",
    "vegetable_production_permanent",
    "vegetable_production_temporary",
    "livestock_production"
  ),
  load_climate = c(
    "max_temperature",
    "min_temperature",
    "wind_speed",
    "vapor_pressure_deficit",
    "vapor_pressure",
    "snow_water_equivalent",
    "shortwave_radiation_flux",
    "soil_moisture",
    "runoff",
    "precipitation",
    "potential_evaporation",
    "climatic_water_deficit",
    "water_evaporation",
    "palmer_drought_severity_index"
  ),
  load_degrad = "degrad",
  load_deter = c("deter_amz",
                 "deter_cerrado",
                 "deter_pantanal",
                 "deter_non_forest"
  ),
  load_epe = c(
    "consumer_energy_consumption",
    "industrial_energy_consumption",
    "national_energy_balance"
  ),
  load_ibama = c("embargoed_areas",
                 "distributed_fines",
                 "collected_fines"
  ),
  load_iema = "iema",
  load_imazon = c("sad_deforestation", "sad_degradation", "threat_pressure"),
  load_ips = "all",
  load_mapbiomas = c(
    # "mapbiomas_cover",                    # arquivo ~578MB causa OOM no runner (opções: runner pago com mais RAM ou n_max em load_mapbiomas)
    "mapbiomas_transition",
    "mapbiomas_irrigation",
    # "mapbiomas_deforestation_regeneration", # arquivo ~578MB causa OOM no runner (opções: runner pago com mais RAM ou n_max em load_mapbiomas)
    "mapbiomas_mining",
    "mapbiomas_water",
    "mapbiomas_fire"
  ),
  # um dataset por ramo de R/pam.R: all_crops (tabela 5457), soybean (1612, uma
  # lavoura temporária), banana (1613, permanente) e corn (839, tabela com mais
  # de uma safra)
  load_pam = c(
    "all_crops",
    "soybean",
    "banana",
    "corn"
  ),
  load_pevs = c(
    "pevs_forest_crops",
    "pevs_silviculture",
    "pevs_silviculture_area"
  ),
  load_pibmunic = "pibmunic",
  load_population = "population",
  load_ppm = c(
    "ppm_livestock_inventory",
    "ppm_sheep_farming",
    "ppm_animal_origin_production",
    "ppm_cow_farming",
    "ppm_aquaculture"
  ),
  load_prodes = c(
    "deforestation",
    "residual_deforestation",
    "native_vegetation",
    "hydrography",
    "non_forest",
    "clouds"
  ),
  load_seeg = c(
    "seeg",           # raw_data = TRUE via RAW_DATA_BY_DS (conjunto bruto de todos os setores)
    "seeg_farming",
    "seeg_industry",
    "seeg_energy",
    "seeg_land",
    "seeg_residuals"
  ),
  load_sigmine = c("sigmine_active", "sigmine_inactive")
)

# -- Helper -- #
call_with_geo <- function(fn, args, geo_level = "state") {

  if (!"geo_level" %in% names(formals(fn))) {
    return(do.call(fn, args))
  }

  # tenta com geo_level = "state"
  res <- tryCatch(
    do.call(fn, c(args, list(geo_level = geo_level))),
    error = function(e) e
  )

  # se funcionou, retorna
  if (!inherits(res, "error")) {
    return(res)
  }

  # fallback: tenta sem geo_level (para funções onde geo_level é opcional)
  res2 <- tryCatch(
    do.call(fn, args),
    error = function(e) e
  )

  if (!inherits(res2, "error")) {
    return(res2)
  }

  # ambos falharam: propaga o erro ORIGINAL (com geo_level), não o do fallback
  stop(conditionMessage(res))
}


get_fns <- names(datasets_by_fn)

if (!is.null(target_fn)) {
  if (!target_fn %in% get_fns) {
    stop("Função especificada em --fn não encontrada: ", target_fn)
  }
  get_fns <- target_fn
}

results <- data.frame(
  function_name = character(),
  dataset       = character(),
  status        = character(),
  n_rows        = integer(),
  n_cols        = integer(),
  message       = character(),
  stringsAsFactors = FALSE
)


for (fn_name in get_fns) {
  fn <- get(fn_name, envir = asNamespace("datazoom.amazonia"))
  arg_names <- names(formals(fn))

  cat("\nTestando", fn_name, "...\n")

  ds_vec <- datasets_by_fn[[fn_name]]
  if (is.null(ds_vec)) {
    results <- rbind(results, data.frame(
      function_name = fn_name,
      dataset       = NA_character_,
      status        = "SKIP",
      n_rows        = NA_integer_,
      n_cols        = NA_integer_,
      message       = "Sem datasets_by_fn definido para esta função",
      stringsAsFactors = FALSE
    ))
    next
  }

  for (ds in ds_vec) {
    cat("  - dataset =", ds, "\n")

    args <- list()
    tp  <- if (!is.null(TIME_PERIOD_BY_FN[[fn_name]])) TIME_PERIOD_BY_FN[[fn_name]] else TIME_PERIOD
    raw <- if (!is.null(RAW_DATA_BY_DS[[ds]])) RAW_DATA_BY_DS[[ds]] else RAW_DATA
    geo <- if (!is.null(GEO_LEVEL_BY_DS[[ds]])) GEO_LEVEL_BY_DS[[ds]] else GEO_LEVEL
    if ("dataset"     %in% arg_names) args$dataset     <- ds
    if ("time_period" %in% arg_names) args$time_period <- tp
    if ("year"        %in% arg_names) args$year        <- tp  # ex: load_aneel usa "year" em vez de "time_period"
    if ("raw_data"    %in% arg_names) args$raw_data    <- raw
    if ("language"    %in% arg_names) args$language    <- LANGUAGE

    out <- NULL
    warn_msgs <- character(0)

    res <- tryCatch(
      withCallingHandlers(
        {
          out <- call_with_geo(fn, args, geo_level = geo)
          "OK"
        },
        warning = function(w) {
          warn_msgs <<- c(warn_msgs, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) paste("ERROR:", conditionMessage(e))
    )

    # decide status
    status <- if (startsWith(res, "ERROR:")) {
      "FAIL"
    } else if (length(warn_msgs) > 0) {
      "WARN"
    } else {
      "OK"
    }

    # dims
    n_rows <- NA_integer_
    n_cols <- NA_integer_
    if (!is.null(out) && (is.data.frame(out) || inherits(out, "tbl_df"))) {
      n_rows <- nrow(out)
      n_cols <- ncol(out)
    } else if (status != "FAIL") {
      status <- "WEIRD"
    }

    # empty
    if (status %in% c("OK", "WARN") && !is.na(n_rows) && n_rows == 0) {
      status <- "EMPTY"
    }

    # mensagem
    msg <- ""
    if (status == "FAIL") {
      msg <- res
    } else if (status %in% c("WARN","WEIRD","EMPTY")) {
      msg <- paste(c(warn_msgs, if (status=="EMPTY") "EMPTY: data.frame retornado com 0 linhas" else NULL), collapse = " | ")
    }

    # Classificar falta de disco como FAIL (mesmo vindo como warning)
    # if (grepl("Estimated disk space needed", msg, fixed = TRUE)) {
    #   status <- "FAIL"
    #   msg <- paste("DISK:", msg)
    # }


    results <- rbind(results, data.frame(
      function_name = fn_name,
      dataset       = ds,
      status        = status,
      n_rows        = n_rows,
      n_cols        = n_cols,
      message       = msg,
      stringsAsFactors = FALSE
    ))
  }
}

print(results)

# salva resultados
out_name <- if (!is.null(target_fn)) {
  sprintf("check_results_%s_%s.csv", target_fn, Sys.Date())
} else {
  sprintf("check_results_all_%s.csv", Sys.Date())
}

write.csv(results, out_name, row.names = FALSE)

cat("Resultados salvos em:", out_name, "\n")


if (any(results$status %in% c("FAIL", "EMPTY"))) {
  stop("Uma ou mais funções load_ falharam (FAIL/EMPTY). Veja o log/CSV.")
}
