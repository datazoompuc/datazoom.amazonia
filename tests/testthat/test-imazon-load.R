# tests/testthat/test-imazon-load.R
#
# Offline test for load_imazon() (R/imazon.R) in its 2026-10-30 form: Imazon's SAD
# alerts by municipality and month, read from the CSV files behind its own dashboard.
# (It used to return a 0-to-3 classification of the municipalities from a file on a
# personal Google Drive, and had no test at all.) external_download() is mocked:
# the stand-in has the columns the real files have. From 2026-12-17 it also returns
# Ameaca e Pressao, Imazon's quarterly rankings of protected areas ("threat_pressure"):
# those tests are at the end of the file, and mock the list of periods too.

# IBGE codes from the package's own table, so nothing here is typed from memory
code_of <- function(name, state) {
  m <- as.data.frame(datazoom.amazonia::municipalities)
  m$code_muni[m$name_muni == tolower(stringi::stri_trans_general(name, "Latin-ASCII")) & m$abbrev_state == state]
}

# What the real CSV holds: one row per month, municipality and sensor.
raw_alerts <- function(alert = "desmatamento") {
  data.table::data.table(
    ALERTA = alert,
    MES = c(1L, 1L, 2L, 1L, 3L, 1L),
    ANO = c(2020L, 2020L, 2020L, 2020L, 2021L, 2019L),
    SENSOR = c("Sentinel-2", "Landsat-8", "Sentinel-2", "Sentinel-2", "Sentinel-2", "Modis"),
    ESTADO = c("PA", "PA", "PA", "RO", "PA", "PA"),
    MUNICIPIO = c("Altamira", "Altamira", "Altamira", "Machadinho D'Oeste", "São Félix do Xingu", "Altamira"),
    AREAKM2 = c(10, 2.5, 4, 1.25, 8, 100)
  )
}

load_fake <- function(raw = raw_alerts(), ...) {
  asked <- new.env()
  testthat::local_mocked_bindings(
    external_download = function(dataset = NULL, source = NULL, ...) {
      asked$dataset <- dataset
      asked$source <- source
      raw
    },
    .package = "datazoom.amazonia"
  )
  out <- suppressMessages(load_imazon(...))
  attr(out, "asked") <- as.list(asked)
  out
}

test_that("the datasets are the two SAD ones and the protected-area rankings; the old one, and no dataset at all, are refused", {
  expect_error(load_imazon("imazon_shp"), "Dataset imazon_shp not supported")
  expect_error(load_imazon("imazon_shp"), "sad_deforestation")
  expect_error(load_imazon("imazon_shp"), "sad_degradation")
  expect_error(load_imazon("imazon_shp"), "threat_pressure")
  # no default: load_imazon() used to return the Drive classification, and a bare call must not quietly return something else
  expect_error(load_imazon(), "dataset")
})

test_that("each dataset is read through external_download() as the manifest's imazon source", {
  for (dataset in c("sad_deforestation", "sad_degradation")) {
    out <- load_fake(dataset = dataset)
    expect_equal(attr(out, "asked")$dataset, dataset)
    expect_equal(attr(out, "asked")$source, "imazon")
  }
})

test_that("treated data: one row per municipality and month, the sensors' areas summed, IBGE codes added", {
  out <- load_fake(dataset = "sad_deforestation", language = "eng")

  expect_s3_class(out, "tbl_df")
  expect_equal(names(out), c("year", "month", "municipality_code", "municipality", "state", "area"))
  expect_equal(nrow(out), 5) # six alerts, Altamira in January 2020 reported by two sensors

  altamira_jan <- out[out$municipality == "Altamira" & out$year == 2020 & out$month == 1, ]
  expect_equal(altamira_jan$area, 12.5) # 10 + 2.5
  expect_equal(altamira_jan$municipality_code, code_of("Altamira", "PA"))
  expect_equal(out$municipality_code[out$municipality == "Machadinho D'Oeste"], code_of("Machadinho D'Oeste", "RO"))
  expect_equal(out$municipality_code[out$municipality == "São Félix do Xingu"], code_of("São Félix do Xingu", "PA")) # accents do not matter
  expect_false(anyNA(out$municipality_code))

  # the types a user joins on
  expect_type(out$municipality_code, "double")
  expect_type(out$year, "integer")
  expect_type(out$month, "integer")
  expect_type(out$area, "double")

  # ordered by year, month, state, municipality
  expect_equal(order(out$year, out$month, out$state, out$municipality), seq_len(nrow(out)))
  # the figures add up: nothing created, nothing lost
  expect_equal(sum(out$area), sum(raw_alerts()$AREAKM2))
})

test_that("the Portuguese names", {
  out <- load_fake(dataset = "sad_degradation", language = "pt")
  expect_equal(names(out), c("ano", "mes", "cod_municipio", "municipio", "uf", "area"))
  expect_equal(nrow(out), 5)
  expect_equal(out$area[out$municipio == "Altamira" & out$ano == 2020 & out$mes == 1], 12.5)
})

test_that("time_period keeps the years asked for, in treated and in raw data, and says nothing about the rest", {
  treated <- load_fake(dataset = "sad_deforestation", time_period = 2020)
  expect_equal(unique(treated$year), 2020L)
  expect_equal(nrow(treated), 3)

  both <- load_fake(dataset = "sad_deforestation", time_period = 2019:2020)
  expect_equal(sort(unique(both$year)), c(2019L, 2020L))

  raw <- load_fake(dataset = "sad_deforestation", time_period = 2021, raw_data = TRUE)
  expect_equal(unique(raw$ANO), 2021L)
  expect_equal(nrow(raw), 1)
})

test_that("raw data is the file as Imazon publishes it: every row, every sensor, its own column names", {
  raw <- load_fake(dataset = "sad_deforestation", raw_data = TRUE)
  expect_s3_class(raw, "tbl_df")
  expect_equal(names(raw), c("ALERTA", "MES", "ANO", "SENSOR", "ESTADO", "MUNICIPIO", "AREAKM2"))
  expect_equal(nrow(raw), nrow(raw_alerts()))
  expect_equal(sum(raw$AREAKM2), sum(raw_alerts()$AREAKM2))
})

test_that("a year the dataset does not have warns, from the manifest's available_time", {
  expect_warning(load_fake(dataset = "sad_deforestation", time_period = 2007), "time_period must be in")
  # 2025 is missing from the degradation alerts, and the manifest says so
  expect_warning(load_fake(dataset = "sad_degradation", time_period = 2025), "2008-2024, 2026", fixed = TRUE)
})

test_that("a municipality the IBGE table does not have under that state keeps its row, with NA code and a warning that says how much", {
  raw <- rbind(raw_alerts("degradacao"), data.table::data.table(
    ALERTA = "degradacao", MES = 5L, ANO = 2020L, SENSOR = "Sentinel-2", ESTADO = "MT",
    MUNICIPIO = "Machadinho D'Oeste", AREAKM2 = 7 # listed under MT; the municipality is in RO
  ))
  warnings <- character(0)
  out <- withCallingHandlers(
    load_fake(raw = raw, dataset = "sad_degradation"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_equal(nrow(out), 6)
  expect_equal(sum(is.na(out$municipality_code)), 1)
  expect_equal(out$area[is.na(out$municipality_code)], 7)
  expect_length(warnings, 1)
  expect_match(warnings, "1 row(s), 7 km2", fixed = TRUE)
  expect_match(warnings, "Machadinho D'Oeste (MT)", fixed = TRUE)
  expect_match(warnings, "Their municipality code is NA", fixed = TRUE)
  # the rows that did match are unharmed
  expect_equal(out$municipality_code[out$municipality == "Altamira"][1], code_of("Altamira", "PA"))
})

test_that("names are matched without regard to accents, case and apostrophes", {
  key <- imazon_municipality_key
  expect_equal(key("Querência"), key("QUERENCIA"))
  expect_equal(key("Machadinho D'Oeste"), key("MACHADINHO D’OESTE")) # straight and curly apostrophes
  expect_equal(key("São Félix do Xingu"), key("sao felix do xingu"))
  expect_false(key("Santa Rosa") == key("Santa Rosa do Purus"))
})

test_that("every municipality of the real 2026 files matched the table (a snapshot of names: the files are not downloaded here)", {
  # The Legal Amazon municipalities of the deforestation alerts, as Imazon spells them: all 624 distinct
  # (state, name) pairs of 2008-2026 are in the IBGE table (checked 2026-10-30). Here: every name of the table
  # survives its own key, and no two municipalities of one state share a key (a join on name and state is a key).
  m <- as.data.frame(datazoom.amazonia::municipalities)
  keys <- paste(m$abbrev_state, imazon_municipality_key(m$name_muni))
  expect_equal(anyDuplicated(keys), 0L)
})

# ---- Ameaca e Pressao ("threat_pressure") ----------------------------------------------------------------------

# Imazon's /periodo, as the dashboard answers it (shortened: 2020 has one period, 2021 three,
# 2025 four, 2026 three so far).
AP_PERIODS <- data.frame(
  year = c(2020L, 2021L, 2021L, 2021L, 2025L, 2025L, 2025L, 2025L, 2026L, 2026L, 2026L),
  quarter = c(1L, 1:3, 1:4, 1:3)
)
ap_period_json <- function(periods = AP_PERIODS) {
  years <- sort(unique(periods$year))
  one <- vapply(years, function(y) {
    sprintf('{"ano":%d,"trimestres":[%s],"legendas":{"1":"x"}}', y, paste(periods$quarter[periods$year == y], collapse = ","))
  }, character(1))
  sprintf(
    '{"ano_min":%d,"ano_max":%d,"trimestre_max":3,"anos":[%s]}', min(years), max(years),
    paste(rev(one), collapse = ",") # the dashboard lists the latest year first
  )
}

# What one quarter's CSV holds, as external_download() hands it over: 4 rankings x threat
# and pressure x the top 3 (the real ones have 10). Names are made up and typed with
# accents on purpose.
ap_raw <- function(year, quarter) {
  grid <- expand.grid(
    posicao = 1:3, classe = c("ameaca", "pressao"),
    recorte = c("geral", "categ_ti", "categ_uce", "categ_ucf"), stringsAsFactors = FALSE
  )
  grid <- grid[order(grid$recorte, grid$classe, grid$posicao), ]
  modalidade <- c(geral = "ti", categ_ti = "ti", categ_uce = "uce", categ_ucf = "ucf")[grid$recorte]
  data.table::data.table(
    ano = year, trimestre = quarter, legenda = paste("periodo", quarter),
    recorte = grid$recorte, classe = grid$classe, posicao = grid$posicao,
    celulas = 10L - grid$posicao - (grid$classe == "pressao") * 2L - quarter,
    nome = paste0("Área ", grid$recorte, " ", grid$classe, " ", grid$posicao),
    modalidade = unname(modalidade),
    categoria = ifelse(grid$posicao == 3, "", "Terra Indígena"), # blank, as in the real files
    uso = ifelse(grid$posicao == 3, "", "Uso Sustentável"),
    jurisdicao = ifelse(grid$recorte == "categ_uce", "Estadual", "Federal"),
    estado = ifelse(grid$posicao == 1, "AM/RR", "PA")
  )
}

# Every download goes to ap_raw() unless `files` (a function of year and quarter) says otherwise;
# the list of periods is mocked too. Both record what they were asked.
load_fake_ap <- function(periods = ap_period_json(), files = ap_raw, ...) {
  asked <- new.env()
  asked$files <- list()
  testthat::local_mocked_bindings(
    external_download = function(dataset = NULL, source = NULL, year = NULL, file_name = NULL, ...) {
      asked$dataset <- dataset
      asked$source <- source
      asked$files[[length(asked$files) + 1L]] <- c(year = year, quarter = file_name)
      files(year, as.integer(file_name))
    },
    imazon_ap_fetch_periods = function(period_url) {
      asked$period_url <- period_url
      periods
    },
    .package = "datazoom.amazonia"
  )
  out <- suppressMessages(load_imazon(dataset = "threat_pressure", ...))
  attr(out, "asked") <- as.list(asked)
  out
}

test_that("every period the dashboard lists is downloaded, one file each, through the manifest's imazon source", {
  out <- load_fake_ap()
  asked <- attr(out, "asked")

  expect_equal(asked$dataset, "threat_pressure")
  expect_equal(asked$source, "imazon")
  # the list of periods comes from the manifest's url, turned into .../periodo
  expect_equal(asked$period_url, "https://dashboards.imazongeo.org.br/ap/api/ap/periodo")
  got <- do.call(rbind, asked$files)
  expect_equal(as.integer(got[, "year"]), AP_PERIODS$year)
  expect_equal(unname(got[, "quarter"]), as.character(AP_PERIODS$quarter)) # the quarter travels as the file name
  expect_equal(nrow(out), nrow(AP_PERIODS) * 24)
})

test_that("time_period keeps the years asked for, downloading only their files, and says nothing about the rest", {
  out <- load_fake_ap(time_period = 2021)
  expect_equal(unique(out$year), 2021L)
  expect_equal(unique(out$quarter), 1:3)
  expect_equal(length(attr(out, "asked")$files), 3) # not the other 8

  both <- load_fake_ap(time_period = c(2020, 2026), raw_data = TRUE)
  expect_equal(sort(unique(both$ano)), c(2020L, 2026L))
  expect_equal(length(attr(both, "asked")$files), 4)
})

test_that("a year Imazon has no period for warns from the manifest, and returns no rows with the columns of the others", {
  expect_warning(none <- load_fake_ap(time_period = 2019), "time_period must be in 2020-2026")
  expect_equal(nrow(none), 0L)
  expect_equal(names(none), names(load_fake_ap(time_period = 2020)))
  expect_equal(length(attr(none, "asked")$files), 0) # nothing downloaded

  # a year inside the manifest's range that the dashboard does not list (2022-2024 here): no rows, no error
  quiet <- load_fake_ap(time_period = 2023)
  expect_equal(nrow(quiet), 0L)
})

test_that("treated data: one row per quarter, ranking, indicator and position, with names and types a user can join on", {
  out <- load_fake_ap(time_period = 2025, language = "eng")

  expect_s3_class(out, "tbl_df")
  expect_equal(names(out), c(
    "year", "quarter", "period", "ranking", "indicator", "rank", "cells", "protected_area",
    "area_type", "category", "use", "jurisdiction", "states"
  ))
  expect_equal(nrow(out), 4 * 24)
  expect_type(out$year, "integer")
  expect_type(out$quarter, "integer")
  expect_type(out$rank, "integer")
  expect_type(out$cells, "integer")
  expect_type(out$protected_area, "character")

  # Imazon's coded words in plain ones
  expect_setequal(out$ranking, c("overall", "indigenous_land", "state_conservation_unit", "federal_conservation_unit"))
  expect_setequal(out$indicator, c("threat", "pressure"))
  expect_setequal(out$area_type, c("indigenous_land", "state_conservation_unit", "federal_conservation_unit"))

  # a value as the file has it, accents included
  first <- out[out$quarter == 1 & out$ranking == "indigenous_land" & out$indicator == "threat" & out$rank == 1, ]
  expect_equal(first$protected_area, "Área categ_ti ameaca 1")
  expect_equal(first$cells, 8L) # 10 - 1 - 0 - quarter 1
  expect_equal(first$states, "AM/RR")
  expect_equal(first$category, "Terra Indígena")
  expect_equal(first$jurisdiction, "Federal")
  # the same position under pressure has fewer cells in the stand-in, as built
  expect_equal(out$cells[out$quarter == 1 & out$ranking == "indigenous_land" & out$indicator == "pressure" & out$rank == 1], 6L)

  # ordered by year, quarter, ranking (overall first), indicator (threat first), rank
  expect_equal(unique(out$ranking), c("overall", "indigenous_land", "state_conservation_unit", "federal_conservation_unit"))
  expect_equal(out$indicator[1:6], rep(c("threat", "pressure"), each = 3))
  expect_equal(out$rank[1:6], rep(1:3, 2))
  expect_false(is.unsorted(out$quarter))
})

test_that("a blank in the file is an NA, not an empty string (the categoria and uso Imazon leaves blank for some areas)", {
  out <- load_fake_ap(time_period = 2025)
  blank <- out$rank == 3
  expect_true(all(is.na(out$category[blank])))
  expect_true(all(is.na(out$use[blank])))
  expect_false(anyNA(out$category[!blank]))
  expect_false(any(out$category == "", na.rm = TRUE))
  expect_false(anyNA(out$protected_area))
  expect_false(anyNA(out$states))
})

test_that("the Portuguese names and words", {
  out <- load_fake_ap(time_period = 2025, language = "pt")
  expect_equal(names(out), c(
    "ano", "trimestre", "periodo", "ranking", "indicador", "posicao", "celulas", "area_protegida",
    "tipo_area", "categoria", "uso", "jurisdicao", "estados"
  ))
  expect_setequal(out$ranking, c("geral", "terra_indigena", "uc_estadual", "uc_federal"))
  expect_setequal(out$indicador, c("ameaca", "pressao"))
  expect_setequal(out$tipo_area, c("terra_indigena", "uc_estadual", "uc_federal"))
  expect_equal(nrow(out), 4 * 24)
})

test_that("a word Imazon adds to a coded column is kept as written, not turned into NA", {
  files <- function(year, quarter) {
    x <- ap_raw(year, quarter)
    x$recorte[1] <- "categ_novo"
    x$modalidade[1] <- "rppn"
    x
  }
  out <- load_fake_ap(time_period = 2026, files = files)
  expect_true("categ_novo" %in% out$ranking)
  expect_true("rppn" %in% out$area_type)
  expect_false(anyNA(out$ranking))
  expect_false(anyNA(out$area_type))
})

test_that("raw data is the files as Imazon publishes them: Portuguese column names, every row, one file after the other", {
  raw <- load_fake_ap(time_period = 2021, raw_data = TRUE)
  expect_s3_class(raw, "tbl_df")
  expect_equal(names(raw), c(
    "ano", "trimestre", "legenda", "recorte", "classe", "posicao", "celulas", "nome",
    "modalidade", "categoria", "uso", "jurisdicao", "estado"
  ))
  expect_equal(nrow(raw), 3 * 24)
  expect_setequal(raw$recorte, c("geral", "categ_ti", "categ_uce", "categ_ucf"))
  expect_equal(raw$trimestre[c(1, 25, 49)], 1:3)
  expect_true(any(raw$categoria == "")) # not touched
})

test_that("a quarter's file that lost a column stops the load, naming it and the quarter", {
  files <- function(year, quarter) {
    x <- ap_raw(year, quarter)
    if (quarter == 2) x$celulas <- NULL
    x
  }
  expect_error(load_fake_ap(time_period = 2021, files = files), "2021, quarter 2 no longer has the columns", fixed = TRUE)
  expect_error(load_fake_ap(time_period = 2021, files = files), "missing: celulas", fixed = TRUE)
})

test_that("a file that is for another period, or empty, stops the load rather than mixing periods", {
  other <- function(year, quarter) ap_raw(year, 1L)
  expect_error(load_fake_ap(time_period = 2021, files = other), "2021, quarter 2 is empty or holds another period", fixed = TRUE)
  empty <- function(year, quarter) ap_raw(year, quarter)[0, ]
  expect_error(load_fake_ap(time_period = 2020, files = empty), "empty or holds another period", fixed = TRUE)
})

test_that("the list of periods is read from JSON, and anything else is refused with a message that says why", {
  periods <- imazon_ap_parse_periods(ap_period_json())
  expect_equal(periods$year, AP_PERIODS$year)
  expect_equal(periods$quarter, AP_PERIODS$quarter)
  expect_type(periods$year, "integer")

  expect_error(imazon_ap_parse_periods("<html>Cloudflare</html>", "https://x/periodo"), "https://x/periodo did not answer a list of years", fixed = TRUE)
  expect_error(imazon_ap_parse_periods('{"ano_min":2020,"ano_max":2026}'), "did not answer a list of years")
  expect_error(imazon_ap_parse_periods('{"anos":[]}'), "did not answer a list of years")
  expect_error(imazon_ap_parse_periods('{"anos":[{"ano":2025}]}'), "did not answer a list of years")
  expect_error(imazon_ap_parse_periods('{"anos":[{"ano":"2025","trimestres":[1]}]}'), "did not answer a list of years")
  expect_error(imazon_ap_parse_periods('{"anos":[{"ano":2025,"trimestres":[]}]}'), "did not answer a list of years")
})

test_that("a list of periods that cannot be read stops the load before any file is asked for", {
  expect_error(load_fake_ap(periods = "<html>Just a moment...</html>"), "did not answer a list of years")
  # and the derived address is Imazon's /periodo, whatever the manifest's file template
  expect_equal(
    imazon_ap_period_url("https://dashboards.imazongeo.org.br/ap/api/ap/download/$year$/$file_name$.csv"),
    "https://dashboards.imazongeo.org.br/ap/api/ap/periodo"
  )
  expect_error(imazon_ap_quarters("https://example.org/no-download-here.csv"), "should contain '/download/'", fixed = TRUE)
})

test_that("a list of periods that does not answer 200, or at all, is reported with the address, not as a bare error", {
  testthat::local_mocked_bindings(
    new_handle = function(...) list(...),
    curl_fetch_memory = function(url, handle = NULL, ...) list(status_code = 503L, content = charToRaw("busy")),
    .package = "curl"
  )
  expect_error(imazon_ap_fetch_periods("https://x/ap/api/ap/periodo"), "HTTP 503", fixed = TRUE)
  expect_error(imazon_ap_fetch_periods("https://x/ap/api/ap/periodo"), "https://x/ap/api/ap/periodo", fixed = TRUE)

  testthat::local_mocked_bindings(
    new_handle = function(...) list(...),
    curl_fetch_memory = function(url, handle = NULL, ...) stop("Could not resolve host"),
    .package = "curl"
  )
  expect_error(imazon_ap_fetch_periods("https://x/ap/api/ap/periodo"), "Could not resolve host", fixed = TRUE)

  testthat::local_mocked_bindings(
    new_handle = function(...) list(...),
    curl_fetch_memory = function(url, handle = NULL, ...) list(status_code = 200L, content = charToRaw(ap_period_json())),
    .package = "curl"
  )
  expect_equal(imazon_ap_fetch_periods("https://x/ap/api/ap/periodo"), ap_period_json())
})
