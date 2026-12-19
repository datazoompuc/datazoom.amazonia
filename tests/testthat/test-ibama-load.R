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
# "collected_fines and distributed_fines" down.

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

# A stand-in for data-raw/geo_municipalities.rds, the municipal mesh load_ibama() downloads to place
# each embargo polygon (source = "internal"): Rio Branco and Palmas, as squares that contain the
# fixture's two polygons, with the columns municipal_overlay_columns() reads.
fake_municipalities <- function() {
  square <- function(xmin, ymin, xmax, ymax) {
    sf::st_polygon(list(rbind(c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin))))
  }
  sf::st_sf(
    code_muni = c(1200401, 1721000),
    name_muni = c("Rio Branco", "Palmas"),
    code_state = c(12, 17),
    abbrev_state = c("AC", "TO"),
    name_state = c("Acre", "Tocantins"),
    code_region = c(1, 1),
    name_region = c("Norte", "Norte"),
    geometry = sf::st_sfc(square(-68.0, -10.1, -67.6, -9.8), square(-48.3, -10.3, -47.6, -9.8), crs = 4674)
  )
}

# loads embargoed_areas with perform_download() writing `bytes` where the real file would be (and
# fake_municipalities() where the municipal mesh would be)
load_fake <- function(..., bytes = csv_bytes(TERMS)) {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- new.env()
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, download_method, source, ...) {
      seen$path <- c(seen$path, path)
      seen$temp <- c(seen$temp, temp)
      if (grepl("\\.rds$", temp)) {
        saveRDS(fake_municipalities(), temp)
      } else {
        writeBin(bytes, temp)
      }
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

test_that("embargoed_areas is downloaded to a .csv and read all text; the extensions are read off the urls (no override needed)", {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  temps <- character(0)
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, ...) {
      temps <<- c(temps, temp)
      writeLines(c("a;b", "1;2"), temp)
    }
  )
  embargoed <- external_download(source = "ibama", dataset = "embargoed_areas", state = "all")
  expect_match(temps, "\\.csv$")
  expect_true(is.character(embargoed$a)) # its own reader (all text), not the generic fread()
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

test_that("the treated table is an sf object: one row per term here, MULTIPOLYGON in SIRGAS 2000, cut in Albers (as DETER and DEGRAD), an empty geometry for a term without a polygon", {
  out <- load_fake()$result
  expect_s3_class(out, "sf")
  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), length(TERMS))
  expect_equal(attr(out, "sf_column"), "geometry")
  expect_equal(sf::st_crs(out)$epsg, 4674)
  expect_equal(as.character(unique(sf::st_geometry_type(out))), "MULTIPOLYGON") # POLYGONs are cast, one type
  expect_equal(sf::st_is_empty(out), c(FALSE, FALSE, TRUE, TRUE, TRUE))
  # the polygons are the WKT, not the point (each inside one municipality of the fixture, so its piece is all of it)
  bb <- sf::st_bbox(out$geometry[1])
  expect_equal(unname(round(bb[c("xmin", "xmax", "ymin", "ymax")], 2)), c(-67.80, -67.79, -9.97, -9.96))
  expect_length(out$geometry[[2]], 2) # a MULTIPOLYGON of two parts
  # a row's polygon is the piece its intersection_area_m2 measures
  albers_area <- function(g) as.numeric(sf::st_area(sf::st_transform(g, municipal_overlay_crs())))
  expect_equal(albers_area(out$geometry[1:2]), out$intersection_area_m2[1:2], tolerance = 1e-6)
  expect_false("geom_area_embargada" %in% names(out))
  expect_null(attr(out, ".internal.selfref")) # data.table's bookkeeping does not leak into the tibble
})

test_that("a column of blanks only in the geometry (no term with a polygon) still gives an sf object, all empty", {
  out <- load_fake(bytes = csv_bytes(list(term(GEOM_AREA_EMBARGADA = ""), term(GEOM_AREA_EMBARGADA = ""))))$result
  expect_s3_class(out, "sf")
  expect_true(all(sf::st_is_empty(out)))
})

test_that("the municipality is the polygon's, else the reference point's, else IBAMA's declared code; never found by name", {
  # the fixture: terms 1 and 2 have polygons in Rio Branco and Palmas; 3 to 5 have none. Term 3 has no
  # point either and declares RR's 1400505, which the fake mesh does not have; terms 4 and 5 keep the
  # default point, in Rio Branco, while declaring a fake DF code and an RS one.
  out <- load_fake()$result
  expect_equal(out$muni_method, c("intersection", "intersection", NA, "point", "point"))
  expect_equal(out$municipality_code, c(1200401, 1721000, NA, 1200401, 1200401))
  expect_equal(out$municipality, c("Rio Branco", "Palmas", NA, "Rio Branco", "Rio Branco")) # the mesh's names
  expect_equal(out$state, c("AC", "TO", NA, "AC", "AC"))
  expect_equal(out$code_muni_source, c(1200401, 1721000, 1400505, 9999999, 431173)) # IBAMA's own, as numbers
  expect_equal(out$legal_amazon, c(1, 1, NA, 1, 1))
  expect_equal(out$muni_divergent, c(FALSE, FALSE, NA, TRUE, TRUE))
  # the overlay's measures are the polygons' only
  expect_true(all(out$intersection_area_m2[1:2] > 0) && all(is.na(out$intersection_area_m2[3:5])))
  expect_equal(out$is_sliver[1:2], c(FALSE, FALSE))
  # municipality_code is numeric like every other datazoom.amazonia municipality code, so it joins municipalities
  expect_true(is.numeric(out$municipality_code))
})

test_that("a term with neither a polygon nor a point takes IBAMA's declared code, and is not compared with it", {
  bytes <- csv_bytes(list(term(GEOM_AREA_EMBARGADA = "", NUM_LONGITUDE_TAD = "", NUM_LATITUDE_TAD = "")))
  out <- load_fake(bytes = bytes)$result
  expect_equal(out$muni_method, "declared")
  expect_equal(out$municipality_code, 1200401)
  expect_equal(out$municipality, "Rio Branco")
  expect_true(is.na(out$muni_divergent))
})

test_that("a polygon GEOS refuses (a ring that does not close) does not stop the others: its term falls to the next tier", {
  # IBAMA's term 1543288 (file of 2026-12-18): its last point is not its first, and once projected GEOS
  # stops ("Points of LinearRing do not form a closed linestring") instead of answering
  open_ring <- paste0(
    "POLYGON ((-51.041598 -23.350747, -51.041629 -23.350809, -51.04167 -23.350864, -51.041747 -23.350975, ",
    "-51.041897 -23.351006, -51.041731 -23.351047, -51.041712 -23.351023, -51.041657 -23.35094, ",
    "-51.04162 -23.350897, -51.041576 -23.350799, -51.041569 -23.350785, -51.041573 -23.350391, ",
    "-51.041622 -23.350399, -51.041606 -23.35071))"
  )
  g <- sf::st_transform(sf::st_as_sfc(open_ring, crs = 4674), municipal_overlay_crs())
  # GEOS cannot even say whether it is valid (an exception, NA here); st_make_valid() stops on it,
  # which made the repair of every polygon stop
  expect_true(is.na(sf::st_is_valid(g, NA_on_exception = TRUE)))
  terms <- list(term(), term(SEQ_TAD = "1543288", GEOM_AREA_EMBARGADA = open_ring, NUM_LONGITUDE_TAD = "", NUM_LATITUDE_TAD = ""))
  out <- load_fake(bytes = csv_bytes(terms))$result
  expect_equal(out$seq_tad, c("1875850", "1543288"))
  expect_equal(out$muni_method, c("intersection", "declared")) # no point either: IBAMA's code
  expect_equal(out$municipality_code, c(1200401, 1200401))
  expect_false(sf::st_is_empty(out$geometry[2])) # the term keeps its own polygon, as IBAMA drew it
})

test_that("a polygon across two municipalities is one row for each, each with the piece inside it", {
  across <- "POLYGON ((-67.65 -9.97, -67.55 -9.97, -67.55 -9.90, -67.65 -9.90, -67.65 -9.97))" # crosses -67.6
  wide <- fake_municipalities()
  wide$geometry[2] <- sf::st_polygon(list(rbind(c(-67.6, -10.1), c(-67.2, -10.1), c(-67.2, -9.8), c(-67.6, -9.8), c(-67.6, -10.1))))
  withr::local_options(datazoom.amazonia.cache = FALSE)
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, ...) {
      if (grepl("\\.rds$", temp)) saveRDS(wide, temp) else writeBin(csv_bytes(list(term(GEOM_AREA_EMBARGADA = across))), temp)
    }
  )
  out <- suppressMessages(load_ibama(dataset = "embargoed_areas"))
  expect_equal(nrow(out), 2)
  expect_setequal(out$municipality_code, c(1200401, 1721000))
  expect_equal(out$seq_tad, c("1875850", "1875850"))
  expect_false(sf::st_equals(out$geometry[1], out$geometry[2], sparse = FALSE)[1, 1])
  expect_equal(sf::st_crs(out)$epsg, 4674)
  albers <- sf::st_transform(out$geometry, municipal_overlay_crs())
  expect_equal(as.numeric(sf::st_area(albers)), out$intersection_area_m2, tolerance = 1e-6)
  expect_equal(sum(out$intersection_area_m2), out$source_area_m2[1], tolerance = 1e-6)
  # put back together, the pieces are the term's polygon
  whole <- sf::st_transform(sf::st_as_sfc(across, crs = 4674), municipal_overlay_crs())
  expect_equal(as.numeric(sf::st_area(sf::st_union(albers))), as.numeric(sf::st_area(whole)), tolerance = 1e-6)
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
  # - geom_area_embargada - municipio, cod_municipio and uf (the mesh's replace them) + 5 time columns
  # + 7 municipality fields + muni_method, the 3 overlay measures, code_muni_source, legal_amazon, muni_divergent
  # + geometry
  expect_equal(ncol(out), 51 - 1 - 3 + 5 + 7 + 7 + 1)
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
  expect_equal(ncol(out), 67) # as in English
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
# collected_fines and distributed_fines: one national zip each, with a CSV per state (since
# 2026-12-02; before, the 27 per-state CSVs IBAMA stopped updating in April 2026). The CSVs, as
# measured live that day: UTF-8 with a BOM, ";"-delimited, LF, unquoted, 18 (collected) and 13
# (distributed) columns, municipality names in capitals without accents, dates dd/mm/yyyy, money
# in Brazilian numbers ("1.185.000", "15.002,7"). Only perform_download() is mocked: it writes a
# real zip, built here, so external_download(), the zip reader and load_ibama() all run.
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
    "Valor (Base) da Parcela" = "5.588,04", "Valor Pago" = "15.002,7", "Data Pagamento" = "20/02/2026",
    "Última Atualização Relatório" = "02/12/2026 06:06"
  )
  given <- list(...)
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

# the bytes of one state's CSV, as in the zips: a BOM, ";", LF
fines_file <- function(dataset, rows, columns = NULL) {
  columns <- columns %||% FINES_COLUMNS[[dataset]]
  lines <- c(paste(columns, collapse = ";"), vapply(rows, function(r) paste(unlist(r[columns]), collapse = ";"), ""))
  c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))))
}

# two terms per state, the state in UF
default_state_rows <- function(state) {
  list(
    fines_rec(UF = state, "Município" = if (state == "RR") "SAO LUIZ DO ANUAA" else "RIO BRANCO", "Nº AI" = paste0(state, "1")),
    fines_rec(
      UF = state, "Município" = "MUNICIPIO PROVISORIO", "Nº AI" = paste0(state, "2"), "Data Pagamento" = "", "Valor Pago" = "",
      "Valor do Auto" = "65.000", "Valor (Base) da Parcela" = "6", "Status Débito" = "Em aberto"
    )
  )
}
default_file <- function(dataset, state) fines_file(dataset, default_state_rows(state))

# the bytes of the dataset's zip: `files(dataset, state)` gives each state's CSV (NULL: left out),
# each named as the manifest's archive_file says
fines_zip <- function(dataset, files = default_file, states = ibama_states) {
  skip_if(!nzchar(Sys.which("zip")) && !nzchar(Sys.getenv("R_ZIPCMD")), "no zip program")
  work <- withr::local_tempdir()
  entry <- datazoom.amazonia:::dataset_field("ibama", dataset, "archive_file")
  made <- character(0)
  for (state in states) {
    bytes <- files(dataset, state)
    if (is.null(bytes)) next
    name <- sub("$state$", state, entry, fixed = TRUE)
    writeBin(bytes, file.path(work, name))
    made <- c(made, name)
  }
  zip <- file.path(work, "out.zip")
  withr::with_dir(work, utils::zip(zip, made, flags = "-q"))
  readBin(zip, "raw", file.size(zip))
}

# mocks perform_download() to write `bytes`; returns an environment that records each download
mock_zip_download <- function(bytes, env = parent.frame()) {
  seen <- new.env()
  seen$path <- character(0)
  seen$temp <- character(0)
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, download_method, source, ...) {
      seen$path <- c(seen$path, path)
      seen$temp <- c(seen$temp, temp)
      writeBin(if (is.function(bytes)) bytes(path) else bytes, temp)
    },
    .env = env
  )
  seen
}

# loads `dataset` (cache off) from a zip whose state files are `files(dataset, state)`.
# Returns list(result, seen).
load_fines <- function(dataset, ..., files = default_file, bytes = fines_zip(dataset, files)) {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- mock_zip_download(bytes)
  out <- suppressMessages(load_ibama(dataset = dataset, ...))
  list(result = out, seen = seen)
}

test_that("the manifest says what these tests assume: each fines dataset is a national zip, with a CSV per state named by archive_file", {
  for (dataset in c("collected_fines", "distributed_fines")) {
    url <- datasets_link(source = "ibama", dataset = dataset, url = TRUE)
    expect_match(url, "^https://stibamadadosabertosprd\\.blob\\.core\\.windows\\.net/dados-abertos/.*_csv\\.zip$", info = dataset)
    entry <- datazoom.amazonia:::dataset_field("ibama", dataset, "archive_file")
    expect_match(entry, "_$state$.csv", fixed = TRUE, info = dataset)
  }
})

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
  expect_equal(got$report_number, c("AC1", "AC2"))
})

test_that("the dates, the stamp and the money are converted: Date, POSIXct, numbers from Brazilian numbers, blanks NA", {
  got <- load_fines("collected_fines", states = "AC", language = "eng")$result
  expect_s3_class(got$penalty_date, "Date")
  expect_equal(got$penalty_date[1], as.Date("2026-01-26"))
  expect_s3_class(got$payment_date, "Date")
  expect_equal(got$payment_date, as.Date(c("2026-02-20", NA)))
  expect_s3_class(got$report_last_update, "POSIXct")
  expect_equal(format(got$report_last_update[1], "%Y-%m-%d %H:%M"), "2026-12-02 06:06")
  expect_equal(got$penalty_value, c(1185000, 65000)) # "1.185.000", "65.000": the dots are thousands separators
  expect_equal(got$base_installment_value, c(5588.04, 6))
  expect_equal(got$value_paid, c(15002.7, NA))
  expect_true(is.numeric(got$penalty_value))
})

test_that("a penalty keeps its cents: the values the old per-state files read 10 or 100 times too big come out right", {
  values <- function(dataset, state) {
    fines_file(dataset, lapply(c("500", "5.588,04", "1.240,5", "49.253,3", "1.185.000"), function(v) fines_rec(UF = state, "Valor do Auto" = v)))
  }
  for (dataset in c("collected_fines", "distributed_fines")) {
    got <- load_fines(dataset, states = "AC", language = "eng", files = values)$result
    expect_equal(got$penalty_value, c(500, 5588.04, 1240.5, 49253.3, 1185000), info = dataset)
  }
})

test_that("a money column holding only values like \"1.000\" is not read as 1: the Valor columns are read as text", {
  round_values <- function(dataset, state) {
    fines_file(dataset, list(
      fines_rec(UF = state, "Valor do Auto" = "1.000", "Valor (Base) da Parcela" = "1.500", "Valor Pago" = "2.000"),
      fines_rec(UF = state, "Valor do Auto" = "13.000", "Valor (Base) da Parcela" = "2.500", "Valor Pago" = "")
    ))
  }
  got <- load_fines("collected_fines", states = "AC", language = "eng", files = round_values)$result
  expect_equal(got$penalty_value, c(1000, 13000))
  expect_equal(got$base_installment_value, c(1500, 2500))
  expect_equal(got$value_paid, c(2000, NA))

  # what the reader guards against: fread() on its own types such a column as a number, and 1.000 is 1
  f <- withr::local_tempfile(fileext = ".csv")
  writeBin(round_values("collected_fines", "AC"), f)
  typed <- data.table::fread(f, encoding = "UTF-8")
  expect_true(is.numeric(typed[["Valor do Auto"]]))
  expect_equal(typed[["Valor do Auto"]], c(1, 13))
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
      "penalty", "infraction", "legal_framework", "penalty_value", "currency", "debt_status", "report_last_update", "legal_amazon"
    )
  )
  expect_equal(eng$penalty_value, c(1185000, 65000))
  expect_s3_class(eng$penalty_date, "Date")
  pt <- load_fines("distributed_fines", states = "AC", language = "pt")$result
  expect_equal(names(pt)[1:5], c("cod_municipio", "municipio", "uf", "data_penalidade", "no_ai"))
})

test_that("the debt column is debt_status in both datasets' English output, from Status Débito in one and Situação Débito in the other", {
  # distributed_fines' came out as situacao_debito: recode() leaves a name it does not know as it was
  debts <- function(dataset, state) {
    fines_file(dataset, list(
      fines_rec(UF = state, "Status Débito" = "Pago", "Situação Débito" = "Quitado"),
      fines_rec(UF = state, "Nº AI" = "AC2", "Status Débito" = "Em aberto", "Situação Débito" = "Parcelado")
    ))
  }
  want <- list(collected_fines = c("Pago", "Em aberto"), distributed_fines = c("Quitado", "Parcelado"))
  portuguese <- c(collected_fines = "status_debito", distributed_fines = "situacao_debito")
  for (dataset in names(want)) {
    eng <- load_fines(dataset, states = "AC", language = "eng", files = debts)$result
    pt <- load_fines(dataset, states = "AC", language = "pt", files = debts)$result
    expect_equal(eng$debt_status, want[[dataset]], info = dataset)
    expect_equal(sum(names(eng) == "debt_status"), 1, info = dataset)
    expect_false(portuguese[[dataset]] %in% names(eng), info = dataset)
    expect_equal(pt[[portuguese[[dataset]]]], want[[dataset]], info = dataset)
    # the whole class of the mistake: a column the English map did not know keeps its Portuguese name,
    # so the only name the two languages share is the one that is the same in both
    expect_equal(intersect(names(pt), names(eng)), "cpf_cnpj", info = dataset)
  }
})

test_that("states: one download of the national zip whatever is asked, the states bound in the order asked, `states = \"all\"` the 27 of ibama_states", {
  got <- load_fines("collected_fines", states = c("RR", "AC"), language = "eng")
  expect_length(got$seen$path, 1)
  expect_equal(got$seen$path, datasets_link(source = "ibama", dataset = "collected_fines", url = TRUE))
  expect_match(got$seen$temp, "\\.zip$")
  expect_equal(got$result$state, c("RR", "RR", "AC", "AC"))

  all <- load_fines("distributed_fines", language = "eng")
  expect_length(all$seen$path, 1)
  expect_equal(nrow(all$result), 2 * 27)
  expect_equal(unique(all$result$state), ibama_states)
})

test_that("within a session the zip is downloaded once and serves calls for other states; the cache keeps the zip alone", {
  withr::local_options(datazoom.amazonia.cache = TRUE)
  datazoom.amazonia:::clear_download_cache()
  withr::defer(datazoom.amazonia:::clear_download_cache())
  zips <- list(collected = fines_zip("collected_fines"), distributed = fines_zip("distributed_fines"))
  seen <- mock_zip_download(function(path) if (grepl("ARRECADACAO", path)) zips$collected else zips$distributed)

  a <- suppressMessages(load_ibama(dataset = "collected_fines", states = "AC"))
  b <- suppressMessages(load_ibama(dataset = "collected_fines", states = c("RR", "SE")))
  c <- suppressMessages(load_ibama(dataset = "collected_fines", states = "AC", raw_data = TRUE))
  expect_length(seen$path, 1)
  expect_equal(unique(a$state), "AC")
  expect_equal(unique(b$state), c("RR", "SE"))
  expect_named(c, "AC")
  # nothing is unzipped next to the cached zip: 390 MB for collected_fines
  expect_equal(list.files(dirname(seen$temp[1]), recursive = TRUE), basename(seen$temp[1]))

  suppressMessages(load_ibama(dataset = "distributed_fines", states = "AC"))
  suppressMessages(load_ibama(dataset = "distributed_fines", states = "RR"))
  expect_length(seen$path, 2) # its own zip, once
})

test_that("with the cache off each call downloads the zip, once, for all its states", {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- mock_zip_download(fines_zip("collected_fines"))
  suppressMessages(load_ibama(dataset = "collected_fines", states = c("AC", "RR", "SE")))
  expect_length(seen$path, 1)
  suppressMessages(load_ibama(dataset = "collected_fines", states = "AC"))
  expect_length(seen$path, 2)
})

test_that("the files extracted from the zip are removed once they are read, also when reading fails", {
  leftovers <- function() list.files(tempdir(), pattern = "^ibama-fines-")
  expect_length(leftovers(), 0)
  load_fines("collected_fines", states = c("AC", "RR"))
  expect_length(leftovers(), 0)

  testthat::local_mocked_bindings(fread = function(...) stop("boom"), .package = "data.table")
  expect_error(load_fines("collected_fines", states = "AC"), "boom")
  expect_length(leftovers(), 0)
})

test_that("raw data is the files as read, one table per state, named by state; money as IBAMA writes it, the strings marked UTF-8", {
  got <- load_fines("collected_fines", states = c("AC", "RR"), raw_data = TRUE)$result
  expect_named(got, c("AC", "RR"))
  expect_equal(ncol(got$AC), 18)
  expect_true(all(c("Nº AI", "Município", "Última Atualização Relatório") %in% names(got$AC)))
  # the BOM is not in the first column's name
  expect_equal(names(got$AC)[1], "Nº AI")
  # the money columns are text, IBAMA's Brazilian numbers as they are
  expect_equal(got$AC[["Valor do Auto"]], c("1.185.000", "65.000"))
  expect_equal(got$AC[["Valor (Base) da Parcela"]], c("5.588,04", "6"))
  expect_true(is.character(got$AC[["Valor Pago"]]))
  # the accents are right and marked as UTF-8, so that they are the same in a session that is not UTF-8
  nome <- got$AC[["Nome ou Razão Social"]][1]
  expect_equal(nome, "SINÉZIO JOSÉ FALCÃO")
  expect_equal(Encoding(nome), "UTF-8")
})

test_that("a state that is none of ibama_states stops before anything is downloaded", {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- mock_zip_download(raw(0))
  expect_error(load_ibama(dataset = "collected_fines", states = "XX"), "'XX' is not a state load_ibama() has", fixed = TRUE)
  expect_error(load_ibama(dataset = "distributed_fines", states = c("AC", "ac")), "'ac' is not a state", fixed = TRUE)
  expect_length(seen$path, 0)
})

test_that("a links table that still points at the old per-state files stops with a message that says what to do", {
  withr::local_options(datazoom.amazonia.cache = FALSE)
  seen <- mock_zip_download(raw(0))
  testthat::local_mocked_bindings(
    dataset_url = function(...) "https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Arrecadacao/arrecadacaobenstutelados.csv"
  )
  expect_error(
    load_ibama(dataset = "collected_fines", states = "AC"),
    "points at IBAMA's old per-state files",
    fixed = TRUE
  )
  expect_error(load_ibama(dataset = "collected_fines", states = "AC"), "use_remote_manifest = FALSE", fixed = TRUE)
  expect_length(seen$path, 0)
})

test_that("a zip without the state's file, and a download that is no zip, stop with their own message", {
  without_rr <- fines_zip("collected_fines", states = setdiff(ibama_states, "RR"))
  expect_error(
    load_fines("collected_fines", states = c("AC", "RR"), bytes = without_rr),
    "IBAMA's zip has no arrecadacao_de_multas_ambientais_por_bens_tutelados_RR.csv (it has 26 files",
    fixed = TRUE
  )
  expect_equal(unique(load_fines("collected_fines", states = "AC", bytes = without_rr)$result$state), "AC")
  expect_error(
    load_fines("collected_fines", states = "AC", bytes = charToRaw("<html><body>Service unavailable</body></html>")),
    "IBAMA's download is not a zip file",
    fixed = TRUE
  )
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

# ---- the date format --------------------------------------------------------------------------

# state files with one row per element of `...`, each a list of values that replace fines_rec()'s
dated_files <- function(...) {
  rows <- list(...)
  function(dataset, state) fines_file(dataset, lapply(rows, function(r) do.call(fines_rec, c(list(UF = state), r))))
}

test_that("a date the loader cannot read stops, naming the column and the value, instead of coming back NA or in the year 26", {
  cases <- list(
    list("Data Auto", "data_auto", "2026/01/26"),
    list("Data Auto", "data_auto", "26-01-2026"),
    list("Data Auto", "data_auto", "26/01/26"), # as.Date() reads the year 26
    list("Data Auto", "data_auto", "31/02/2026"),
    list("Data Pagamento", "data_pagamento", "20-02-2026"),
    list("Última Atualização Relatório", "ultima_atualizacao_relatorio", "2026-12-02 06:06"), # ISO without seconds: fread() leaves it text
    list("Última Atualização Relatório", "ultima_atualizacao_relatorio", "02-12-2026 06:06"),
    list("Última Atualização Relatório", "ultima_atualizacao_relatorio", "02/12/2026")
  )
  for (case in cases) {
    files <- dated_files(stats::setNames(list(case[[3]]), case[[1]]))
    expect_error(
      load_fines("collected_fines", states = "AC", files = files),
      sprintf("cannot read in %s, such as '%s'", case[[2]], case[[3]]),
      fixed = TRUE, info = case[[3]]
    )
  }
  expect_error(
    load_fines("distributed_fines", states = "AC", language = "pt", files = dated_files(list("Data Auto" = "26-01-2026"))),
    "IBAMA's distributed_fines table has dates that load_ibama() cannot read in data_auto",
    fixed = TRUE
  )
})

test_that("two formats mixed in one column stop: fread() leaves it text, and the ISO values would be NA", {
  files <- dated_files(list("Data Auto" = "26/01/2026"), list("Data Auto" = "2026-02-05"))
  expect_error(load_fines("collected_fines", states = "AC", files = files), "such as '2026-02-05' (it expects dd/mm/yyyy)", fixed = TRUE)
})

test_that("the date check lets through blanks, a column with no value at all, and IBAMA's typing errors in the year", {
  typos <- dated_files(list("Data Auto" = "15/11/0997", "Data Pagamento" = ""), list("Data Auto" = "01/01/2919", "Data Pagamento" = ""))
  got <- load_fines("collected_fines", states = "AC", language = "eng", files = typos)$result
  expect_equal(got$penalty_date, as.Date(c("0997-11-15", "2919-01-01")))
  expect_true(all(is.na(got$payment_date)))
})

test_that("ISO 8601 dates, which IBAMA's data dictionary describes, are not stopped: fread() reads them and they come out right", {
  iso <- dated_files(
    list("Data Auto" = "2026-01-26", "Data Pagamento" = "2026-02-20", "Última Atualização Relatório" = "2026-12-02 06:06:00"),
    list("Data Auto" = "2026-02-05", "Data Pagamento" = "", "Última Atualização Relatório" = "2026-12-02 06:06:00")
  )
  got <- load_fines("collected_fines", states = "AC", language = "eng", files = iso)$result
  expect_equal(got$penalty_date, as.Date(c("2026-01-26", "2026-02-05")))
  expect_equal(got$payment_date, as.Date(c("2026-02-20", NA)))
  expect_equal(format(got$report_last_update[1], "%Y-%m-%d %H:%M"), "2026-12-02 06:06")
})

test_that("raw_data = TRUE returns the table whatever its dates look like", {
  got <- load_fines("collected_fines", states = "AC", raw_data = TRUE, files = dated_files(list("Data Auto" = "26-01-2026")))$result
  expect_equal(got$AC[["Data Auto"]], "26-01-2026")
})
