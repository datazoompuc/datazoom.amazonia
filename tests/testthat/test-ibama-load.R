# tests/testthat/test-ibama-load.R
#
# Offline tests for load_ibama(dataset = "embargoed_areas") (R/ibama.R, and the CSV reader of
# external_download() in R/download.R). Until 2026-11-28 it read a shapefile from pamgia.ibama.gov.br
# that IBAMA took offline (HTTP 404), dropped the polygons and returned a tibble. It now reads IBAMA's
# open-data CSV of embargo terms and returns an sf object, with the polygons parsed from the WKT column.
#
# Only perform_download() is mocked (it writes a small CSV in the shape of IBAMA's real one -- UTF-8
# with a BOM, ";"-delimited, every field quoted, the 51 columns, measured live 2026-11-28), so the
# reader of external_download() and the treatment of load_ibama() both run. The fines
# (collected_fines, distributed_fines) are tested in the second half of this file, from
# "collected_fines and distributed_fines" down: there was no test of them at all before 2026-11-30.

withr::defer(clear_download_cache(), teardown_env())

# the 51 columns of the real file, in IBAMA's order
COLUMNS <- c(
  "SEQ_TAD", "DES_STATUS_FORMULARIO", "DES_STATUS_FORMULARIO_AIE", "SIT_CANCELADO", "NUM_TAD",
  "SER_TAD", "COD_SUBSTITUICAO", "DAT_EMBARGO", "DAT_IMPRESSAO", "FORMA_ENTREGA",
  "NUM_PESSOA_EMBARGO", "NOME_EMBARGADO", "CPF_CNPJ_EMBARGADO", "NUM_PROCESSO", "DES_TAD",
  "COD_MUNICIPIO", "MUNICIPIO", "UF", "DES_LOCALIZACAO", "NUM_LONGITUDE_TAD", "NUM_LATITUDE_TAD",
  "DETER_PRODES", "ID_POLIGONO", "EMBARGA_POLIGONO", "QTD_AREA_EMBARGADA", "NOME_IMOVEL",
  "TIPO_AREA", "GEOM_AREA_EMBARGADA", "DAT_ULT_ALTER_GEOM", "UNID_APRESENTACAO", "UNID_CONTROLE",
  "SIT_DESEMBARGO", "TIPO_DESEMBARGO", "DAT_DESEMBARGO", "DES_DESEMBARGO", "SEQ_AUTO_INFRACAO",
  "NUM_AUTO_INFRACAO", "SEQ_NOTIFICACAO", "SEQ_ACAO_FISCALIZATORIA", "CD_ACAO_FISCALIZATORIA",
  "OPERACAO", "SEQ_ORDEM_FISCALIZACAO", "ORDEM_FISCALIZACAO", "UNID_ORDENADORA",
  "SEQ_SOLICITACAO_RECURSO", "SOLICITACAO_RECURSO", "OPERACAO_SOL_RECURSO", "DAT_ULT_ALTERACAO",
  "TIPO_ALTERACAO", "JUSTIFICATIVA_ALTERACAO", "ULTIMA_ATUALIZACAO_RELATORIO"
)

POLYGON <- "POLYGON ((-67.80 -9.97, -67.79 -9.97, -67.79 -9.96, -67.80 -9.97))"
MULTIPOLYGON <- "MULTIPOLYGON (((-48.1 -10.1, -48.0 -10.1, -48.0 -10.0, -48.1 -10.1)), ((-47.9 -10.1, -47.8 -10.1, -47.8 -10.0, -47.9 -10.1)))"

term <- function(...) {
  values <- stats::setNames(as.list(rep("", length(COLUMNS))), COLUMNS)
  defaults <- list(
    SEQ_TAD = "1875850", NUM_TAD = "0278399", DAT_EMBARGO = "2026-10-26 15:48:09",
    NOME_EMBARGADO = "EDMILSON ALVES DOS SANTOS", CPF_CNPJ_EMBARGADO = "01234567890",
    NUM_PROCESSO = "02013003599202667", DES_TAD = "Ficam embargadas todas as atividades.",
    COD_MUNICIPIO = "1200401", MUNICIPIO = "Rio Branco", UF = "AC",
    NUM_LONGITUDE_TAD = "-67.8", NUM_LATITUDE_TAD = "-9.97", QTD_AREA_EMBARGADA = "71,9994",
    GEOM_AREA_EMBARGADA = POLYGON, DAT_ULT_ALTER_GEOM = "2026-01-21 12:52:44",
    ULTIMA_ATUALIZACAO_RELATORIO = "2026-11-27 00:50:45"
  )
  for (n in names(defaults)) values[[n]] <- defaults[[n]]
  given <- list(...)
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

# the file's bytes: BOM, header, terms; every field quoted, LF line ends
csv_bytes <- function(terms, columns = COLUMNS) {
  quote_line <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"', collapse = ";")
  lines <- c(quote_line(columns), vapply(terms, function(t) quote_line(unlist(t[columns])), ""))
  c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))))
}

TERMS <- list(
  term(),
  term(
    SEQ_TAD = "674856", MUNICIPIO = "Palmas", UF = "TO", COD_MUNICIPIO = "1721000", GEOM_AREA_EMBARGADA = MULTIPOLYGON,
    DAT_EMBARGO = "2925-09-25 15:10:00", DAT_DESEMBARGO = "2026-09-10 00:00:00", SIT_DESEMBARGO = "S"
  ),
  term(
    SEQ_TAD = "1454499", MUNICIPIO = "São Luiz do Anuaã", UF = "RR", COD_MUNICIPIO = "1400505",
    GEOM_AREA_EMBARGADA = "", QTD_AREA_EMBARGADA = "", NUM_LONGITUDE_TAD = "", NUM_LATITUDE_TAD = "",
    DAT_IMPRESSAO = "2014-04-21 12:08:35", NUM_PROCESSO = "NA", CPF_CNPJ_EMBARGADO = ""
  ),
  term(SEQ_TAD = "9", MUNICIPIO = "Município Provisório", UF = "DF", COD_MUNICIPIO = "9999999", GEOM_AREA_EMBARGADA = ""),
  term(SEQ_TAD = "10", MUNICIPIO = "Manoel Viana", UF = "RS", COD_MUNICIPIO = "431173 ", GEOM_AREA_EMBARGADA = "")
)

# loads embargoed_areas with perform_download() writing `bytes` where the real file would be
load_fake <- function(..., bytes = csv_bytes(TERMS)) {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- new.env()
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, download_method, source, ...) {
      seen$path <- c(seen$path, path)
      seen$temp <- c(seen$temp, temp)
      writeBin(bytes, temp)
    }
  )
  out <- suppressMessages(load_ibama(dataset = "embargoed_areas", ...))
  list(result = out, seen = seen)
}

test_that("the manifest says what these tests assume: embargoed_areas is IBAMA's open-data CSV", {
  url <- datasets_link(source = "ibama", dataset = "embargoed_areas", url = TRUE)
  expect_match(url, "^https://stibamadadosabertosprd\\.blob\\.core\\.windows\\.net/dados-abertos/.*/termo_de_embargo\\.csv$")
})

# ---- what is downloaded, and how it is read ---------------------------------------------------

test_that("all three ibama datasets are downloaded to a .csv, the extension read off their urls (no override needed any more)", {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  temps <- character(0)
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, ...) {
      temps <<- c(temps, temp)
      writeLines(c("a;b", "1;2"), temp)
    }
  )
  embargoed <- external_download(source = "ibama", dataset = "embargoed_areas", state = "all")
  collected <- external_download(source = "ibama", dataset = "collected_fines", state = "AC")
  external_download(source = "ibama", dataset = "distributed_fines", state = "AC")
  expect_length(temps, 3)
  expect_true(all(grepl("\\.csv$", temps)))
  # and only embargoed_areas has a reader of its own (all text); the fines go through the generic fread()
  expect_true(is.character(embargoed$a))
  expect_true(is.numeric(collected$a))
})

test_that("embargoed_areas is read as text, from UTF-8: the process number keeps its leading zero, accents survive, a blank is a blank", {
  got <- load_fake(raw_data = TRUE)$result
  expect_named(got, "all")
  raw <- got$all
  expect_equal(ncol(raw), 51)
  expect_equal(nrow(raw), length(TERMS))
  expect_true(all(vapply(raw, is.character, NA)))
  expect_equal(raw$NUM_PROCESSO[1], "02013003599202667") # an integer64 for fread's default, without the 0
  expect_equal(raw$CPF_CNPJ_EMBARGADO[1], "01234567890")
  expect_equal(raw$NUM_TAD[1], "0278399")
  expect_equal(raw$MUNICIPIO[3], "São Luiz do Anuaã")
  expect_equal(raw$QTD_AREA_EMBARGADA[3], "") # blank stays "", not NA
  expect_equal(raw$NUM_PROCESSO[3], "NA") # the literal text "NA" is data, not a missing value
  expect_equal(names(raw)[1], "SEQ_TAD") # the BOM is not in the first name
  expect_equal(Encoding(raw$MUNICIPIO[3]), "UTF-8") # marked, so it is the same text in a session that is not UTF-8
})

test_that("fread turns nothing into a missing value, not even an unquoted NA: the loader decides what is missing (the empty strings)", {
  txt <- rawToChar(csv_bytes(TERMS))
  txt <- sub('"NA"', "NA", txt, fixed = TRUE) # the row-3 process number, now written without quotes
  raw <- load_fake(raw_data = TRUE, bytes = charToRaw(txt))$result$all
  expect_equal(raw$NUM_PROCESSO[3], "NA")
  expect_false(anyNA(raw$NUM_PROCESSO))
})

test_that("fread's defaults would have damaged this file: the reason the reader sets every column to text", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeBin(csv_bytes(list(term(), term(SEQ_TAD = "2"))), f) # as the real file: process numbers that are all digits
  d <- data.table::fread(f)
  expect_false(is.character(d$NUM_PROCESSO)) # integer64: "02013003599202667" -> 2013003599202667
  expect_false(identical(as.character(d$NUM_PROCESSO[1]), "02013003599202667"))
})

# ---- what load_ibama() returns --------------------------------------------------------------------

test_that("the treated table is an sf object: one row per term, MULTIPOLYGON in SIRGAS 2000, an empty geometry for a term without a polygon", {
  out <- load_fake()$result
  expect_s3_class(out, "sf")
  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), length(TERMS))
  expect_equal(attr(out, "sf_column"), "geometry")
  expect_equal(sf::st_crs(out)$epsg, 4674)
  expect_equal(as.character(unique(sf::st_geometry_type(out))), "MULTIPOLYGON") # POLYGONs are cast, one type
  expect_equal(sf::st_is_empty(out), c(FALSE, FALSE, TRUE, TRUE, TRUE))
  # the polygons are the WKT, not the point
  bb <- sf::st_bbox(out$geometry[[1]])
  expect_equal(unname(round(bb[c("xmin", "xmax", "ymin", "ymax")], 2)), c(-67.80, -67.79, -9.97, -9.96))
  expect_length(out$geometry[[2]], 2) # a MULTIPOLYGON of two parts
  expect_false("geom_area_embargada" %in% names(out))
  expect_null(attr(out, ".internal.selfref")) # data.table's bookkeeping does not leak into the tibble
})

test_that("a column of blanks only in the geometry (no term with a polygon) still gives an sf object, all empty", {
  out <- load_fake(bytes = csv_bytes(list(term(GEOM_AREA_EMBARGADA = ""), term(GEOM_AREA_EMBARGADA = ""))))$result
  expect_s3_class(out, "sf")
  expect_true(all(sf::st_is_empty(out)))
})

test_that("the municipality is joined on IBAMA's IBGE code, not on its name; a code IBGE does not have gives NA, and the name stays IBAMA's", {
  out <- load_fake()$result
  expect_equal(out$municipality_code, c(1200401, 1721000, NA, NA, NA))
  expect_equal(out$legal_amazon[1:2], c(1, 1))
  expect_true(all(is.na(out$legal_amazon[3:5])))
  expect_equal(out$municipality[3], "São Luiz do Anuaã") # the old spelling, as IBAMA writes it: a name join needed a fix for it
  expect_equal(out$municipality[4], "Município Provisório")
  # municipality_code is numeric like every other datazoom.amazonia municipality code, so it joins municipalities
  expect_true(is.numeric(out$municipality_code))
  expect_equal(out$municipality[1:2], c("Rio Branco", "Palmas"))
  expect_equal(out$state[1:2], c("AC", "TO"))
})

test_that("dates and times: ISO timestamps become a Date and a time; IBAMA's impossible dates are kept as they are, blanks are NA", {
  out <- load_fake()$result
  expect_s3_class(out$embargo_date, "Date")
  expect_equal(out$embargo_date[1], as.Date("2026-10-26"))
  expect_equal(out$embargo_time[1], "15:48:09")
  expect_equal(out$embargo_date[2], as.Date("2925-09-25")) # a typing error in the source, not corrected
  expect_equal(out$print_date[3], as.Date("2014-04-21"))
  expect_equal(out$print_time[3], "12:08:35")
  expect_true(is.na(out$print_date[1]) && is.na(out$print_time[1]))
  expect_equal(out$embargo_lifted_date[2], as.Date("2026-09-10"))
  expect_equal(out$last_geom_update_date[1], as.Date("2026-01-21"))
  expect_s3_class(out$report_last_update, "POSIXct")
  expect_equal(format(out$report_last_update[1], "%Y-%m-%d %H:%M:%S"), "2026-11-27 00:50:45")
  # no original timestamp column is left behind
  expect_false(any(c("dat_embargo", "dat_impressao", "dat_ult_alter_geom", "dat_desembargo", "dat_ult_alteracao") %in% names(out)))
})

test_that("numbers: the area has a decimal comma and is numeric in hectares; the reference point is numeric; blanks are NA", {
  out <- load_fake()$result
  expect_equal(out$embargoed_area_amount, c(71.9994, 71.9994, NA, 71.9994, 71.9994))
  expect_equal(out$longitude[1], -67.8)
  expect_equal(out$latitude[1], -9.97)
  expect_true(is.na(out$longitude[3]) && is.na(out$latitude[3]))
})

test_that("identifiers stay text, leading zeros and all, and no column is lost: the 51 of the file, the dates split in two, the geometry and legal_amazon added", {
  out <- load_fake()$result
  expect_equal(out$process_number[1], "02013003599202667")
  expect_equal(out$process_number[3], "NA") # the text "NA" is data
  expect_equal(out$embargoed_cpf_cnpj[1], "01234567890")
  expect_true(is.na(out$embargoed_cpf_cnpj[3])) # "" -> NA
  expect_equal(out$num_tad[1], "0278399")
  expect_equal(ncol(out), 51 - 1 + 5 + 1 + 1) # - geom_area_embargada + 5 time columns + legal_amazon + geometry
})

test_that("the English names are the shapefile's output names wherever the new table has the same thing; municipality, its code and legal_amazon sit before state", {
  out <- load_fake()$result
  expected <- c(
    "municipality", "municipality_code", "legal_amazon", "state", "location_description", "embargoed_person_name",
    "embargoed_cpf_cnpj", "process_number", "tad_description", "embargo_date", "embargo_time", "print_date",
    "print_time", "last_geom_update_date", "last_geom_update_time", "infringement_number", "embargoed_area_amount",
    "fiscal_action", "fiscal_order", "longitude", "latitude", "report_last_update", "geometry"
  )
  expect_true(all(expected %in% names(out)))
  expect_equal(which(names(out) == "municipality") + 1:3, which(names(out) %in% c("municipality_code", "legal_amazon", "state")))
  # what the shapefile had and the new table does not: no column for it
  expect_false(any(c("deforested_area_amount", "biome_type_code", "infringement_description", "infringement_series") %in% names(out)))
  # the columns with no English name keep their lowercase source name
  expect_true(all(c("seq_tad", "des_status_formulario", "sit_desembargo", "tipo_desembargo", "id_poligono") %in% names(out)))
})

test_that("in Portuguese the source's own lowercase names are kept, with municipio, cod_municipio and amazonia_legal before uf", {
  out <- load_fake(language = "pt")$result
  expect_s3_class(out, "sf")
  expect_true(all(c(
    "municipio", "cod_municipio", "amazonia_legal", "uf", "des_localizacao", "nome_embargado", "cpf_cnpj_embargado",
    "num_processo", "des_tad", "data_embargo", "hora_embargo", "data_impressao", "hora_impressao",
    "data_ult_alter_geom", "hora_ult_alter_geom", "data_desembargo", "qtd_area_embargada", "num_longitude_tad",
    "num_latitude_tad", "ultima_atualizacao_relatorio", "geometry"
  ) %in% names(out)))
  expect_equal(which(names(out) == "municipio") + 1:3, which(names(out) %in% c("cod_municipio", "amazonia_legal", "uf")))
  expect_equal(out$cod_municipio[1:2], c(1200401, 1721000))
  expect_s3_class(out$data_embargo, "Date")
  expect_equal(ncol(out), 57)
  expect_equal(nrow(out), length(TERMS))
})

# ---- when IBAMA changes the table -----------------------------------------------------------------------

test_that("a missing required column stops with a message that names it, and what the file has", {
  columns <- setdiff(COLUMNS, "COD_MUNICIPIO")
  expect_error(
    load_fake(bytes = csv_bytes(TERMS, columns = columns)),
    "IBAMA's embargo table has no column COD_MUNICIPIO",
    fixed = TRUE
  )
  expect_error(
    load_fake(bytes = csv_bytes(TERMS, columns = setdiff(COLUMNS, "GEOM_AREA_EMBARGADA"))),
    "no column GEOM_AREA_EMBARGADA",
    fixed = TRUE
  )
})

test_that("a column IBAMA adds comes through under its lowercase name; one it drops (not required) is left out, without an error", {
  with_new <- lapply(TERMS, function(t) c(t, list(NUM_TERMO_NOVO = "7")))
  out <- load_fake(bytes = csv_bytes(with_new, columns = c(COLUMNS, "NUM_TERMO_NOVO")))$result
  expect_true("num_termo_novo" %in% names(out))
  expect_equal(out$num_termo_novo[1], "7")

  out <- load_fake(bytes = csv_bytes(TERMS, columns = setdiff(COLUMNS, c("OPERACAO", "CD_ACAO_FISCALIZATORIA", "DAT_IMPRESSAO"))))$result
  expect_false(any(c("operacao", "fiscal_action", "print_date", "print_time") %in% names(out)))
  expect_s3_class(out, "sf")
})

test_that("a geometry that is not WKT stops sf, loudly, rather than coming back wrong", {
  expect_error(load_fake(bytes = csv_bytes(list(term(GEOM_AREA_EMBARGADA = "not wkt at all")))))
})

test_that("a polygon type other than POLYGON/MULTIPOLYGON is kept as it is instead of failing the cast", {
  out <- load_fake(bytes = csv_bytes(list(term(), term(GEOM_AREA_EMBARGADA = "POINT (-67.8 -9.97)"))))$result
  expect_s3_class(out, "sf")
  expect_equal(as.character(sf::st_geometry_type(out)), c("POLYGON", "POINT"))
})

test_that("the loader makes no warning on a normal table", {
  expect_no_warning(load_fake())
  expect_no_warning(load_fake(language = "pt"))
})

# ---- the periodic check ------------------------------------------------------------------------------------

test_that("check_all_loads.R still checks all three ibama datasets", {
  script <- file.path(normalizePath(test_path("..", ".."), mustWork = FALSE), "actions", "scripts", "check_all_loads.R")
  skip_if_not(file.exists(script), "actions/ not present (stripped build)")
  exprs <- parse(script, keep.source = FALSE)
  settings <- new.env()
  for (e in exprs) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("datasets_by_fn")) eval(e, settings)
  }
  expect_equal(settings$datasets_by_fn$load_ibama, c("embargoed_areas", "distributed_fines", "collected_fines"))
})

# =============================================================================================
# collected_fines and distributed_fines (added 2026-11-30)
#
# The per-state CSVs of the manifest's `$state$` urls, as measured live that day: ";"-delimited,
# UTF-8, CRLF, no BOM, unquoted, 18 (collected) and 13 (distributed) columns, municipality names in
# capitals without accents, dates dd/mm/yyyy, money in Brazilian numbers ("1.185.000", "15.002,7")
# -- except the legacy collected_fines' Valor do Auto, a decimal POINT ("500.0"). Only
# perform_download() is mocked: external_download()'s reader and load_ibama() both run.
# =============================================================================================

FINES_COLUMNS <- list(
  collected_fines = c(
    "Nº AI", "Nome ou Razão Social", "CPF/CNPJ", "UF", "Município", "Status Débito", "Tipo Auto", "Tipo Infração",
    "Enquadramento Legal", "Data Auto", "Valor do Auto", "Moeda", "Parcela", "Quantidade de Parcelas",
    "Valor (Base) da Parcela", "Valor Pago", "Data Pagamento", "Última Atualização Relatório"
  ),
  distributed_fines = c(
    "Nº AI", "Data Auto", "Nome ou Razão Social", "CPF/CNPJ", "UF", "Município", "Tipo Auto", "Tipo Infração",
    "Enquadramento Legal", "Valor do Auto", "Moeda", "Situação Débito", "Última Atualização Relatório"
  )
)

fines_rec <- function(...) {
  values <- list(
    "Nº AI" = "0QRNTRF2 - A", "Nome ou Razão Social" = "SINÉZIO JOSÉ FALCÃO", "CPF/CNPJ" = "***.123.456-**", "UF" = "AC",
    "Município" = "RIO BRANCO", "Status Débito" = "Pago", "Situação Débito" = "Em aberto", "Tipo Auto" = "Multa",
    "Tipo Infração" = "Flora", "Enquadramento Legal" = "Art. 70 da Lei 9.605/98", "Data Auto" = "26/01/2026",
    "Valor do Auto" = "1.185.000", "Moeda" = "Real", "Parcela" = "1", "Quantidade de Parcelas" = "12",
    "Valor (Base) da Parcela" = "5588,04", "Valor Pago" = "15.002,7", "Data Pagamento" = "20/02/2026",
    "Última Atualização Relatório" = "30/11/2026 06:12"
  )
  given <- list(...)
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

# the bytes of one state's file, in the format of the files the manifest points at (or the zips': bom, LF)
fines_file <- function(dataset, rows, columns = NULL, crlf = TRUE, bom = FALSE) {
  columns <- columns %||% FINES_COLUMNS[[dataset]]
  eol <- if (crlf) "\r\n" else "\n"
  lines <- c(paste(columns, collapse = ";"), vapply(rows, function(r) paste(unlist(r[columns]), collapse = ";"), ""))
  c(if (bom) as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(paste0(paste(lines, collapse = eol), eol))))
}

# one or two terms per state, the state in UF
default_state_rows <- function(state) {
  list(
    fines_rec(UF = state, "Município" = if (state == "RR") "SAO LUIZ DO ANUAA" else "RIO BRANCO", "Nº AI" = paste0(state, "1")),
    fines_rec(
      UF = state, "Município" = "MUNICIPIO PROVISORIO", "Nº AI" = paste0(state, "2"), "Data Pagamento" = "", "Valor Pago" = "",
      "Valor do Auto" = "65.000", "Valor (Base) da Parcela" = "6", "Status Débito" = "Em aberto"
    )
  )
}

# loads `dataset` with perform_download() writing what `files(dataset, state)` says for the state in the
# url (default: two terms per state). Returns list(result, paths): the urls it was asked for, in order.
load_fines <- function(dataset, ..., files = function(dataset, state) fines_file(dataset, default_state_rows(state))) {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  paths <- character(0)
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, download_method, source, ...) {
      paths <<- c(paths, path)
      state <- sub("^.*/SICAFI/([A-Z]{2})/.*$", "\\1", path)
      writeBin(files(dataset, state), temp)
    }
  )
  out <- suppressMessages(load_ibama(dataset = dataset, ...))
  list(result = out, paths = paths)
}

test_that("collected_fines in English: a tibble, one row per fine, the municipality matched by name to its IBGE code", {
  got <- load_fines("collected_fines", states = "AC", language = "eng")$result
  expect_false(inherits(got, "sf"))
  expect_s3_class(got, "tbl_df")
  expect_equal(nrow(got), 2)
  expect_equal(
    names(got),
    c(
      "municipality_code", "municipality", "state", "penalty_date", "report_number", "name_or_corporate_name", "cpf_cnpj",
      "debt_status", "penalty", "infraction", "legal_framework", "penalty_value", "currency", "installment",
      "number_of_installments", "base_installment_value", "value_paid", "payment_date", "report_last_update", "legal_amazon"
    )
  )
  rio_branco <- datazoom.amazonia::municipalities$code_muni[datazoom.amazonia::municipalities$name_muni == "rio branco" &
    datazoom.amazonia::municipalities$abbrev_state == "AC"]
  expect_equal(got$municipality_code[1], rio_branco)
  expect_equal(got$municipality[1], "RIO BRANCO") # IBAMA's own spelling, not the table's
  expect_equal(got$legal_amazon[1], 1)
  expect_true(is.na(got$municipality_code[2]) && is.na(got$legal_amazon[2])) # "Municipio Provisorio" is in no municipalities table
  expect_equal(got$state, c("AC", "AC"))
})

test_that("the dates, the stamp and the money are converted: Date, POSIXct, numbers from Brazilian numbers, blanks NA", {
  got <- load_fines("collected_fines", states = "AC", language = "eng")$result
  expect_s3_class(got$penalty_date, "Date")
  expect_equal(got$penalty_date[1], as.Date("2026-01-26"))
  expect_s3_class(got$payment_date, "Date")
  expect_equal(got$payment_date, as.Date(c("2026-02-20", NA)))
  expect_s3_class(got$report_last_update, "POSIXct")
  expect_equal(format(got$report_last_update[1], "%Y-%m-%d %H:%M"), "2026-11-30 06:12")
  expect_equal(got$penalty_value, c(1185000, 65000)) # "1.185.000", "65.000": the dots are thousands separators
  expect_equal(got$base_installment_value, c(5588.04, 6))
  expect_equal(got$value_paid, c(15002.7, NA))
  expect_true(is.numeric(got$penalty_value))
})

test_that("a name IBAMA spells the old way still gets its code through the 41 spelling fixes (Sao Luiz do Anuaa -> Sao Luiz, RR)", {
  got <- load_fines("collected_fines", states = "RR", language = "eng")$result
  sao_luiz <- datazoom.amazonia::municipalities$code_muni[datazoom.amazonia::municipalities$name_muni == "sao luiz" &
    datazoom.amazonia::municipalities$abbrev_state == "RR"]
  expect_length(sao_luiz, 1)
  expect_equal(got$municipality_code[1], sao_luiz)
  expect_equal(got$municipality[1], "SAO LUIZ DO ANUAA")
})

test_that("in Portuguese the IBGE code is cod_municipio, a number, the same as the English municipality_code -- it was named code_muni, and cod_municipio did not exist", {
  for (dataset in c("collected_fines", "distributed_fines")) {
    pt <- load_fines(dataset, states = "AC", language = "pt")$result
    eng <- load_fines(dataset, states = "AC", language = "eng")$result
    expect_true("cod_municipio" %in% names(pt), info = dataset)
    expect_false("code_muni" %in% names(pt), info = dataset)
    expect_true(is.numeric(pt$cod_municipio), info = dataset)
    expect_equal(pt$cod_municipio, eng$municipality_code, info = dataset)
    # the name column is still the name, and the code is not a copy of it (the old rename wrote one over the other)
    expect_equal(pt$municipio, eng$municipality, info = dataset)
    expect_false(identical(as.character(pt$cod_municipio), pt$municipio), info = dataset)
    # the code, the name and the state come first, then the date, as before
    expect_equal(names(pt)[1:3], c("cod_municipio", "municipio", "uf"), info = dataset)
  }
})

test_that("the rest of the Portuguese names, and every value, are the English output's", {
  pt <- load_fines("collected_fines", states = "AC", language = "pt")$result
  eng <- load_fines("collected_fines", states = "AC", language = "eng")$result
  expect_equal(
    names(pt),
    c(
      "cod_municipio", "municipio", "uf", "data_penalidade", "no_ai", "nome_ou_razao_social", "cpf_cnpj", "status_debito",
      "penalidade", "tipo_infracao", "enquadramento_legal", "valor_penalidade", "moeda", "parcela", "quantidade_de_parcelas",
      "valor_base_da_parcela", "valor_pago", "data_pagamento", "ultima_atualizacao_relatorio", "amazonia_legal"
    )
  )
  expect_equal(ncol(pt), ncol(eng))
  expect_equal(unname(as.list(pt)), unname(as.list(eng)))
})

test_that("distributed_fines: 13 columns, the money in Brazilian numbers, the same treatment", {
  eng <- load_fines("distributed_fines", states = "AC", language = "eng")$result
  expect_equal(nrow(eng), 2)
  expect_equal(
    names(eng),
    c(
      "municipality_code", "municipality", "state", "penalty_date", "report_number", "name_or_corporate_name", "cpf_cnpj",
      "penalty", "infraction", "legal_framework", "penalty_value", "currency", "situacao_debito", "report_last_update", "legal_amazon"
    )
  )
  expect_equal(eng$penalty_value, c(1185000, 65000))
  expect_s3_class(eng$penalty_date, "Date")
  pt <- load_fines("distributed_fines", states = "AC", language = "pt")$result
  expect_equal(names(pt)[1:5], c("cod_municipio", "municipio", "uf", "data_penalidade", "no_ai"))
})

test_that("states: one download per state in the order asked, and `states = \"all\"` reads the 27 of ibama_states, each at its own url", {
  got <- load_fines("collected_fines", states = c("RR", "AC"), language = "eng")
  expect_equal(sub("^.*/SICAFI/([A-Z]{2})/.*$", "\\1", got$paths), c("RR", "AC"))
  expect_equal(got$result$state, c("RR", "RR", "AC", "AC"))
  expect_true(all(grepl("^https://dadosabertos\\.ibama\\.gov\\.br/dados/SICAFI/[A-Z]{2}/Arrecadacao/arrecadacaobenstutelados\\.csv$", got$paths)))

  all <- load_fines("distributed_fines", language = "eng")
  expect_equal(sub("^.*/SICAFI/([A-Z]{2})/.*$", "\\1", all$paths), ibama_states)
  expect_equal(nrow(all$result), 2 * 27)
  expect_true(all(grepl("/Quantidade/multasDistribuidasBensTutelados\\.csv$", all$paths)))
})

test_that("raw data is the files as read, one table per state, named by state; the strings are marked UTF-8", {
  got <- load_fines("collected_fines", states = c("AC", "RR"), raw_data = TRUE)$result
  expect_named(got, c("AC", "RR"))
  expect_equal(ncol(got$AC), 18)
  expect_true(all(c("Nº AI", "Município", "Última Atualização Relatório") %in% names(got$AC)))
  # the accents are right and marked as UTF-8, so that they are the same in a session that is not UTF-8
  nome <- got$AC[["Nome ou Razão Social"]][1]
  expect_equal(nome, "SINÉZIO JOSÉ FALCÃO")
  expect_equal(Encoding(nome), "UTF-8")
})

test_that("the zips' format (a BOM, LF line ends) reads the same as the per-state files'", {
  zipped <- function(dataset, state) fines_file(dataset, default_state_rows(state), crlf = FALSE, bom = TRUE)
  a <- load_fines("collected_fines", states = "AC", language = "eng", files = zipped)$result
  b <- load_fines("collected_fines", states = "AC", language = "eng")$result
  expect_equal(a, b)
  expect_false(any(grepl("\ufeff", names(a))))
})

test_that("Valor do Auto in the zips' format (text, Brazilian) is converted exactly; the legacy per-state files' decimal point is not -- a known bug (resolve_ibama.R, point 9)", {
  brazilian <- function(dataset, state) {
    fines_file(dataset, list(fines_rec(UF = state, "Valor do Auto" = "500"), fines_rec(UF = state, "Valor do Auto" = "5.588,04"), fines_rec(UF = state, "Valor do Auto" = "1.240,5")))
  }
  exact <- load_fines("collected_fines", states = "AC", language = "eng", files = brazilian)$result
  expect_equal(exact$penalty_value, c(500, 5588.04, 1240.5))

  # what the per-state collected_fines files carry today: fread() types the column numeric and the loader's
  # gsub("[.]", "", ) drops the decimal point -- right for "500.0" (as.character() gives "500"), 100x for "5588.04"
  legacy <- function(dataset, state) {
    fines_file(dataset, list(fines_rec(UF = state, "Valor do Auto" = "500.0"), fines_rec(UF = state, "Valor do Auto" = "5588.04"), fines_rec(UF = state, "Valor do Auto" = "1240.5")))
  }
  wrong <- load_fines("collected_fines", states = "AC", language = "eng", files = legacy)$result
  expect_equal(wrong$penalty_value, c(500, 558804, 12405)) # the true values are 500, 5588.04 and 1240.5
})

test_that("a column the loader needs, missing, stops with a message that names it and what the file has", {
  for (lacking in c("Município", "UF", "Data Auto", "Tipo Auto", "Valor do Auto", "Última Atualização Relatório")) {
    columns <- setdiff(FINES_COLUMNS$collected_fines, lacking)
    expect_error(
      load_fines("collected_fines", states = "AC", files = function(dataset, state) fines_file(dataset, default_state_rows(state), columns = columns)),
      sprintf("table has no column %s", janitor::make_clean_names(lacking)),
      fixed = TRUE, info = lacking
    )
  }
})

test_that("a column IBAMA adds comes through under its clean name; Data Pagamento (collected_fines only) and the other optional ones may be absent", {
  with_new <- function(dataset, state) {
    fines_file(dataset, lapply(default_state_rows(state), function(r) c(r, list("Novo Campo" = "x"))), columns = c(FINES_COLUMNS[[dataset]], "Novo Campo"))
  }
  got <- load_fines("collected_fines", states = "AC", language = "eng", files = with_new)$result
  expect_true("novo_campo" %in% names(got))

  without <- function(dataset, state) fines_file(dataset, default_state_rows(state), columns = setdiff(FINES_COLUMNS[[dataset]], c("Data Pagamento", "Moeda")))
  got <- load_fines("collected_fines", states = "AC", language = "eng", files = without)$result
  expect_false(any(c("payment_date", "currency") %in% names(got)))
})

test_that("no warning on a normal table, in either language", {
  expect_no_warning(load_fines("collected_fines", states = "AC", language = "eng"))
  expect_no_warning(load_fines("distributed_fines", states = "AC", language = "pt"))
})
