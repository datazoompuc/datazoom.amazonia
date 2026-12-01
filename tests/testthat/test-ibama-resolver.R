# tests/testthat/test-ibama-resolver.R
#
# Offline test for actions/scrapers/resolve_ibama.R (added 2026-11-28; see that file's header for
# what was measured live). IBAMA's embargoed areas are one static CSV on Azure Blob Storage (the
# manifest row's url), 206 MB: the resolver reads its first 3 MB with a Range request and checks
# that R/ibama.R can still treat what it serves -- the header, the timestamp format, the IBGE
# codes, a WKT geometry that sf parses as a polygon in degrees inside Brazil. Nothing is derived,
# so the resolver returns the row's url as it is (and no available_time, which
# manifest_validate.R exempts for the row).
#
# curl::curl_fetch_memory is mocked (no network). The fake IBAMA serves what was measured live on
# 2026-11-28: HTTP 206 with a Content-Range, a UTF-8 text starting with a BOM, ";"-delimited,
# every field quoted, the 51 columns, and a last line cut short by the Range.

pkg_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
actions_dir <- file.path(pkg_root, "actions")

skip_if_not(
  dir.exists(actions_dir),
  "actions/ not present (stripped build, e.g. installed package or CRAN tarball)"
)
skip_if_not_installed("curl")
skip_if_not_installed("sf")

resolver_env <- new.env()
source(file.path(actions_dir, "scrapers", "resolve_ibama.R"), local = resolver_env)
list2env(as.list(resolver_env), environment())

# The real committed rows, not hand-made copies: the embargo row (the default of most tests
# below), the two fines rows, and all three, as build_manifest.R hands them to the resolver.
all_rows <- link_table()[link_table()$survey == "ibama" & link_table()$resolver %in% "ibama", ]
manifest_rows <- all_rows[all_rows$dataset == "embargoed_areas", ]
fines_rows <- all_rows[all_rows$dataset %in% c("collected_fines", "distributed_fines"), ]

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- a fake IBAMA ---------------------------------------------------------------

RIO_BRANCO <- "POLYGON ((-67.80 -9.97, -67.79 -9.97, -67.79 -9.96, -67.80 -9.97))"
TOTAL_BYTES <- 215568743

# One term: every column of the file, blank unless given
term <- function(...) {
  values <- stats::setNames(as.list(rep("", length(IBAMA_EMBARGO_KNOWN_COLUMNS))), IBAMA_EMBARGO_KNOWN_COLUMNS)
  defaults <- list(
    SEQ_TAD = "1875850", DAT_EMBARGO = "2026-10-26 15:48:09", COD_MUNICIPIO = "1200401", MUNICIPIO = "Rio Branco",
    UF = "AC", QTD_AREA_EMBARGADA = "71,9994", GEOM_AREA_EMBARGADA = RIO_BRANCO,
    DAT_ULT_ALTER_GEOM = "2026-01-21 12:52:44", ULTIMA_ATUALIZACAO_RELATORIO = "2026-11-27 00:50:45"
  )
  given <- list(...)
  for (n in names(defaults)) values[[n]] <- defaults[[n]]
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

csv_line <- function(x) paste0('"', gsub('"', '""', unlist(x), fixed = TRUE), '"', collapse = ";")

# The text of the sample: a BOM, the header, the terms, and a last line the Range cut short
sample_text <- function(terms = list(term(), term(SEQ_TAD = "674856", GEOM_AREA_EMBARGADA = "", COD_MUNICIPIO = "1712702")),
                        columns = IBAMA_EMBARGO_KNOWN_COLUMNS, sep = ";", cut = TRUE) {
  header <- paste0('"', columns, '"', collapse = sep)
  body <- vapply(terms, function(t) {
    paste0('"', gsub('"', '""', unlist(t[columns]), fixed = TRUE), '"', collapse = sep)
  }, "")
  paste0("\ufeff", paste(c(header, body), collapse = "\n"), "\n", if (cut) '"1454499";"Lavrado";"Impr' else "")
}

resp <- function(status, body = "", headers = character(0)) {
  list(
    status_code = status,
    headers = charToRaw(paste0("HTTP/1.1 ", status, " X\r\n", paste0(headers, "\r\n", collapse = ""), "\r\n")),
    content = if (is.character(body)) charToRaw(enc2utf8(body)) else body
  )
}

partial <- function(text, total = TOTAL_BYTES, modified = "Fri, 27 Nov 2026 03:52:54 GMT") {
  resp(206L, text, c(
    sprintf("Content-Range: bytes 0-%d/%.0f", nchar(text, "bytes") - 1L, total),
    paste("Last-Modified:", modified), "Content-Type: application/octet-stream"
  ))
}

# `answer(url)` -> a response (or throws like curl does)
fake_ibama <- function(answer = function(url) partial(sample_text()), seen = NULL) {
  function(url, handle = NULL, ...) {
    if (!is.null(seen)) seen$urls <- c(seen$urls, url)
    answer(url)
  }
}
with_ibama <- function(server, expr) {
  testthat::with_mocked_bindings(expr, curl_fetch_memory = server, .package = "curl")
}
# `now` is when the fines files' age is measured: the day after the fake files were written
NOW <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")
run <- function(server = fake_ibama(), rows = manifest_rows, now = NOW) {
  with_ibama(server, suppressMessages(resolve_ibama(rows, now = now)))
}
error_message <- function(server, rows = manifest_rows, now = NOW) {
  tryCatch(
    {
      run(server, rows, now)
      "NO ERROR"
    },
    error = function(e) conditionMessage(e)
  )
}
serving <- function(text, total = TOTAL_BYTES) fake_ibama(function(url) partial(text, total))

# ---- the healthy path -------------------------------------------------------------

test_that("a healthy IBAMA verifies the row with ONE ranged request and hands the url back, unchanged, with no available_time", {
  seen <- new.env()
  out <- run(fake_ibama(seen = seen))

  expect_equal(nrow(out), 1)
  expect_equal(out$survey, "ibama")
  expect_equal(out$dataset, "embargoed_areas")
  expect_equal(out$resolver, "ibama")
  expect_true(is.na(out$geo_level) && is.na(out$year))
  expect_equal(out$url, manifest_rows$url)
  expect_false("available_time" %in% names(out))
  expect_null(attr(out, "partial_failures"))
  expect_equal(seen$urls, manifest_rows$url)
})

test_that("the committed embargo row: the open-data CSV, owned by this resolver, with the portal page as docs_url", {
  expect_equal(nrow(manifest_rows), 1)
  expect_equal(manifest_rows$dataset, "embargoed_areas")
  expect_equal(
    manifest_rows$url,
    "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/TERMOS_DE_EMBARGO/TERMO_EMBARGO/termo_de_embargo.csv"
  )
  expect_equal(manifest_rows$docs_url, "https://dadosabertos.ibama.gov.br/dataset/fiscalizacao-termo-de-embargo")
  expect_true(is.na(manifest_rows$available_time))
  expect_equal(manifest_rows$available_geo, "municipality")

  # and all three ibama rows are owned by it
  expect_setequal(all_rows$dataset, c("embargoed_areas", "collected_fines", "distributed_fines"))
})

test_that("the resolver defines exactly one resolve_* binding (build_manifest.R registers every one it finds)", {
  expect_equal(grep("^(resolve|watch)_", ls(resolver_env), value = TRUE), "resolve_ibama")
})

test_that("the rows have no available_time and manifest_validate.R's exemption says that is on purpose -- for these three datasets only", {
  validate_env <- new.env()
  source(file.path(actions_dir, "scripts", "manifest_validate.R"), local = validate_env)
  owned_rows <- tibble::tibble(
    survey = "ibama", dataset = c("embargoed_areas", "collected_fines", "distributed_fines", "a_future_dataset"),
    geo_level = NA_character_, year = NA_character_
  )
  out <- run()
  expect_equal(validate_env$available_time_not_refreshed(owned_rows[1:3, ], out), character(0))
  expect_equal(validate_env$available_time_not_refreshed(owned_rows[4, ], out), "ibama/a_future_dataset")
})

# ---- the copies of the loader's lists ------------------------------------------------

test_that("IBAMA_EMBARGO_REQUIRED_COLUMNS and the timestamps are copies of the loader's own: ibama_embargo_required and ibama_embargo_timestamps", {
  expect_equal(IBAMA_EMBARGO_REQUIRED_COLUMNS, ibama_embargo_required)
  expect_setequal(
    setdiff(IBAMA_EMBARGO_TIMESTAMP_COLUMNS, "ULTIMA_ATUALIZACAO_RELATORIO"),
    toupper(names(ibama_embargo_timestamps$eng))
  )
  expect_setequal(names(ibama_embargo_timestamps$eng), names(ibama_embargo_timestamps$pt))
  # everything the loader reads by name is a column of the file, as the resolver knows it
  read_by_loader <- toupper(c(unname(unlist(ibama_embargo_renames)), names(ibama_embargo_timestamps$eng), "ultima_atualizacao_relatorio"))
  read_by_loader <- setdiff(read_by_loader, c("LEGAL_AMAZON"))
  expect_true(all(read_by_loader %in% IBAMA_EMBARGO_KNOWN_COLUMNS), info = paste(setdiff(read_by_loader, IBAMA_EMBARGO_KNOWN_COLUMNS), collapse = ", "))
  expect_true(all(IBAMA_EMBARGO_REQUIRED_COLUMNS %in% IBAMA_EMBARGO_KNOWN_COLUMNS))
  expect_length(IBAMA_EMBARGO_KNOWN_COLUMNS, 51)
})

# ---- the answer's shape -----------------------------------------------------------------

test_that("an HTTP error says so, with the page's own words and the url (the dead shapefile's IIS page, an Azure XML error)", {
  iis <- resp(404L, "<!DOCTYPE html><html><head><title>IIS</title></head><body><h2>404 - File or directory not found.</h2></body></html>")
  msg <- error_message(fake_ibama(function(url) iis))
  expect_match(msg, "all 1 row(s) failed verification", fixed = TRUE)
  expect_match(msg, "HTTP 404 for https://stibamadadosabertosprd", fixed = TRUE)
  expect_match(msg, "404 - File or directory not found", fixed = TRUE)

  azure <- resp(404L, "\ufeff<?xml version=\"1.0\"?><Error><Code>BlobNotFound</Code><Message>The specified blob does not exist.</Message></Error>")
  expect_match(error_message(fake_ibama(function(url) azure)), "BlobNotFound", fixed = TRUE)
})

test_that("a transport error is a reason, not an exception, and names the url", {
  msg <- error_message(fake_ibama(function(url) stop("Could not resolve host: stibamadadosabertosprd.blob.core.windows.net")))
  expect_match(msg, "request failed for https://stibamadadosabertosprd", fixed = TRUE)
  expect_match(msg, "Could not resolve host", fixed = TRUE)
})

test_that("a server that ignores Range and starts the 206 MB file is cut off by the size limit, and the message says why", {
  msg <- error_message(fake_ibama(function(url) stop("Maximum file size exceeded")))
  expect_match(msg, "no longer supports ranges", fixed = TRUE)
})

test_that("an HTML page answered with HTTP 200 (a portal page, a challenge) is not a CSV", {
  html <- paste0("<!DOCTYPE html><html><head><title>Just a moment...</title></head><body>", strrep("x", 50), "</body></html>")
  msg <- error_message(fake_ibama(function(url) partial(html)))
  expect_match(msg, "the response is not a CSV; it starts with: <!DOCTYPE html>", fixed = TRUE)
})

test_that("a file no bigger than the sample is not the national table, and a response with no size is refused", {
  msg <- error_message(fake_ibama(function(url) partial(sample_text(), total = 20000)))
  expect_match(msg, "not the national table", fixed = TRUE)
  expect_match(msg, "20,000 bytes", fixed = TRUE)

  # a whole-file 200 (no Range honoured) of a small file: same refusal
  small <- resp(200L, sample_text(cut = FALSE))
  expect_match(error_message(fake_ibama(function(url) small)), "not the national table", fixed = TRUE)

  # a 206 with no Content-Range cannot say how big the file is
  no_range <- resp(206L, sample_text())
  expect_match(error_message(fake_ibama(function(url) no_range)), "no way to tell the size of the file", fixed = TRUE)
})

test_that("a last line cut short by the Range is dropped, not read as a term (and a sample of one line is refused)", {
  out <- ibama_check_sample(sample_text(), TOTAL_BYTES)
  expect_equal(out$n_rows, 2)
  expect_match(error_message(fake_ibama(function(url) partial(paste0(strrep("x", 100))))), "no complete line", fixed = TRUE)
})

# ---- the columns ------------------------------------------------------------------------

test_that("a missing column the loader needs FAILS the row, naming it and listing what the header has", {
  for (lacking in IBAMA_EMBARGO_REQUIRED_COLUMNS) {
    columns <- setdiff(IBAMA_EMBARGO_KNOWN_COLUMNS, lacking)
    msg <- error_message(serving(sample_text(columns = columns)))
    expect_match(msg, sprintf("the header has no column %s, which load_ibama() needs", lacking), fixed = TRUE, info = lacking)
  }
})

test_that("a delimiter change (a header with no ';') FAILS the row and the message says that", {
  msg <- error_message(serving(sample_text(sep = ",")))
  expect_match(msg, "the header line has no ';' -- the delimiter is probably no longer ';'", fixed = TRUE)
})

test_that("a column IBAMA adds is a NOTE: the row is still verified, and the note says where to map it", {
  extra <- c(IBAMA_EMBARGO_KNOWN_COLUMNS, "NUM_TERMO_NOVO")
  terms <- lapply(list(term(), term()), function(t) c(t, list(NUM_TERMO_NOVO = "1")))
  out <- run(serving(sample_text(terms = terms, columns = extra)))
  expect_equal(out$url, manifest_rows$url)
  notes <- attr(out, "partial_failures")
  expect_length(notes, 1)
  expect_match(notes, "ibama/embargoed_areas: IBAMA added column(s) NUM_TERMO_NOVO", fixed = TRUE)
  expect_match(notes, "ibama_embargo_renames", fixed = TRUE)
})

test_that("a known column IBAMA drops is a NOTE too: the loader leaves it out of its output", {
  columns <- setdiff(IBAMA_EMBARGO_KNOWN_COLUMNS, "OPERACAO")
  out <- run(serving(sample_text(columns = columns)))
  expect_match(attr(out, "partial_failures"), "IBAMA no longer has column(s) OPERACAO", fixed = TRUE)
})

# ---- the formats --------------------------------------------------------------------------

test_that("a timestamp that is not 'YYYY-MM-DD HH:MM:SS' FAILS the row, naming the column and a value", {
  for (col in IBAMA_EMBARGO_TIMESTAMP_COLUMNS) {
    terms <- list(term(), do.call(term, stats::setNames(list("26/10/2026 15:48"), col)))
    msg <- error_message(serving(sample_text(terms = terms)))
    expect_match(msg, sprintf("of %s are not 'YYYY-MM-DD HH:MM:SS' (e.g. '26/10/2026 15:48')", col), fixed = TRUE, info = col)
  }
})

test_that("impossible dates that ARE in the right format -- IBAMA's typing errors: 1667, 2925 -- are not the resolver's business", {
  terms <- list(term(DAT_EMBARGO = "2925-09-25 15:10:00"), term(DAT_EMBARGO = "1667-05-31 11:10:00"), term())
  expect_null(attr(run(serving(sample_text(terms = terms))), "partial_failures"))
})

test_that("COD_MUNICIPIO that stopped being IBGE's 7-digit code FAILS the row; a few bad codes (there are 40 in 117,453) do not", {
  terms <- lapply(1:10, function(i) term(COD_MUNICIPIO = "12004"))
  msg <- error_message(serving(sample_text(terms = terms)))
  expect_match(msg, "only 0% of the sample's COD_MUNICIPIO are 7-digit codes (e.g. '12004')", fixed = TRUE)

  terms <- c(lapply(1:99, function(i) term()), list(term(COD_MUNICIPIO = "9999999"), term(COD_MUNICIPIO = "431173 ")))
  expect_null(attr(run(serving(sample_text(terms = terms))), "partial_failures"))
})

# ---- the geometry --------------------------------------------------------------------------

test_that("a sample with no geometry at all FAILS the row", {
  terms <- list(term(GEOM_AREA_EMBARGADA = ""), term(GEOM_AREA_EMBARGADA = ""))
  expect_match(error_message(serving(sample_text(terms = terms))), "none of the 2 terms in the sample has a geometry", fixed = TRUE)
})

test_that("a geometry that is not WKT, or not a polygon, or not degrees inside Brazil FAILS the row", {
  msg <- error_message(serving(sample_text(terms = list(term(GEOM_AREA_EMBARGADA = "{\"type\":\"Polygon\",\"coordinates\":[]}")))))
  expect_match(msg, "is not WKT that sf can read", fixed = TRUE)

  msg <- error_message(serving(sample_text(terms = list(term(GEOM_AREA_EMBARGADA = "POINT (-67.8 -9.97)")))))
  expect_match(msg, "holds a POINT, not a POLYGON or MULTIPOLYGON", fixed = TRUE)

  utm <- "POLYGON ((612000 8900000, 613000 8900000, 613000 8901000, 612000 8900000))"
  msg <- error_message(serving(sample_text(terms = list(term(GEOM_AREA_EMBARGADA = utm)))))
  expect_match(msg, "are not degrees inside Brazil: the projection may have changed", fixed = TRUE)

  # latitude and longitude swapped
  swapped <- "POLYGON ((-9.97 -67.80, -9.96 -67.80, -9.96 -67.79, -9.97 -67.80))"
  expect_match(error_message(serving(sample_text(terms = list(term(GEOM_AREA_EMBARGADA = swapped))))), "not degrees inside Brazil", fixed = TRUE)

  # MULTIPOLYGON is as good as POLYGON
  multi <- "MULTIPOLYGON (((-67.80 -9.97, -67.79 -9.97, -67.79 -9.96, -67.80 -9.97)))"
  expect_null(attr(run(serving(sample_text(terms = list(term(GEOM_AREA_EMBARGADA = multi))))), "partial_failures"))
})

# ---- the input ----------------------------------------------------------------------------

test_that("the resolver refuses input it does not understand", {
  expect_error(resolve_ibama(manifest_rows[0, ]), "no manifest rows tagged resolver == 'ibama'")
  expect_error(resolve_ibama(NULL), "no manifest rows tagged resolver == 'ibama'")

  other <- manifest_rows
  other$dataset <- "a_future_dataset"
  expect_error(resolve_ibama(other), "only knows how to verify embargoed_areas, collected_fines and distributed_fines")

  no_url <- manifest_rows
  no_url$url <- NA_character_
  expect_error(resolve_ibama(no_url), "every row needs a url")
})

test_that("a changed ibama row lists the FRAGILE notes of the two files that treat it (build_manifest.R reads FRAGILITY_SOURCES)", {
  frag_env <- new.env()
  source(file.path(actions_dir, "scripts", "fragility_notes.R"), local = frag_env)
  entries <- Filter(function(e) identical(e$changed_prefix, "ibama"), frag_env$FRAGILITY_SOURCES)
  expect_setequal(vapply(entries, function(e) e$label, ""), c("R/ibama.R", "R/download.R"))
  for (e in entries) {
    expect_true(file.exists(file.path(pkg_root, e$r_path)), info = e$label)
    expect_gt(length(frag_env$collect_fragility_notes(file.path(pkg_root, e$r_path), e$label)), 0)
  }
})

test_that("the resolver run on the committed row and a healthy IBAMA changes nothing the manifest already says", {
  out <- run()
  expect_equal(out$url, manifest_rows$url)
  expect_equal(out$dataset, manifest_rows$dataset)
})

# =============================================================================================
# collected_fines and distributed_fines (added 2026-11-30): 27 per-state files each, behind the
# manifest's `$state$` urls. Measured live that day: ";"-delimited, UTF-8, CRLF, no BOM, 18 and
# 13 columns, the same header in every state, dates dd/mm/yyyy, money in Brazilian numbers
# ("1.185.000", "15.002,7") -- except collected_fines' Valor do Auto, a decimal point ("500.0").
# =============================================================================================

COLLECTED_COLUMNS <- IBAMA_FINES_KNOWN_COLUMNS$collected_fines
DISTRIBUTED_COLUMNS <- IBAMA_FINES_KNOWN_COLUMNS$distributed_fines

# One row of a state's file, every column of both datasets (a dataset keeps its own)
fines_row <- function(state = "AC", ...) {
  values <- list(
    "Nº AI" = "0QRNTRF2 - A", "Nome ou Razão Social" = "SINÉZIO JOSÉ FALCÃO", "CPF/CNPJ" = "***.123.456-**",
    "UF" = state, "Município" = "RIO BRANCO", "Status Débito" = "Pago", "Situação Débito" = "Em aberto",
    "Tipo Auto" = "Multa", "Tipo Infração" = "Flora", "Enquadramento Legal" = "Art. 70 da Lei 9.605/98",
    "Data Auto" = "26/01/2026", "Valor do Auto" = "1.185.000", "Moeda" = "Real", "Parcela" = "1",
    "Quantidade de Parcelas" = "1", "Valor (Base) da Parcela" = "5588,04", "Valor Pago" = "15.002,7",
    "Data Pagamento" = "20/02/2026", "Última Atualização Relatório" = "30/11/2026 06:12"
  )
  given <- list(...)
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

# The first bytes of a state's file: header, rows, and a last line the Range cut short. Like the
# files the manifest points at (CRLF, no BOM) unless `crlf = FALSE, bom = TRUE` (the zips' format).
fines_text <- function(dataset = "collected_fines", state = "AC", rows = NULL, columns = NULL, crlf = TRUE, bom = FALSE, sep = ";") {
  columns <- columns %||% IBAMA_FINES_KNOWN_COLUMNS[[dataset]]
  rows <- rows %||% lapply(1:6, function(i) fines_row(state, "Nº AI" = paste0("A", i)))
  eol <- if (crlf) "\r\n" else "\n"
  lines <- c(paste(columns, collapse = sep), vapply(rows, function(r) paste(unlist(r[columns]), collapse = sep), ""))
  paste0(if (bom) "\ufeff" else "", paste(lines, collapse = eol), eol, "A9;Nome ou Raz")
}

fines_dataset_of <- function(url) if (grepl("/Arrecadacao/", url, fixed = TRUE)) "collected_fines" else "distributed_fines"
fines_state_of <- function(url) sub("^.*/SICAFI/([A-Z]{2})/.*$", "\\1", url)
FINES_TOTAL <- 5000000
FRESH <- "Mon, 30 Nov 2026 09:15:10 GMT"
STALE <- "Mon, 20 Apr 2026 01:03:14 GMT"

# A fake IBAMA with all three datasets. `fines(dataset, state)` -> text of the file (default: a healthy
# one), `override(dataset, state, url)` may answer instead of it, `modified` is the fines' Last-Modified.
fake_all <- function(fines = function(dataset, state) fines_text(dataset, state), override = function(dataset, state, url) NULL,
                     modified = FRESH, seen = NULL) {
  function(url, handle = NULL, ...) {
    if (!is.null(seen)) seen$urls <- c(seen$urls, url)
    if (!grepl("/SICAFI/", url, fixed = TRUE)) {
      return(partial(sample_text()))
    }
    dataset <- fines_dataset_of(url)
    state <- fines_state_of(url)
    override(dataset, state, url) %||% partial(fines(dataset, state), FINES_TOTAL, modified)
  }
}

# ---- the healthy path ---------------------------------------------------------------------

test_that("a healthy IBAMA verifies all three rows: the 27 files of each fines dataset, one ranged request each, the url templates handed back unchanged", {
  seen <- new.env()
  out <- run(fake_all(seen = seen), all_rows)

  expect_equal(nrow(out), 3)
  expect_setequal(out$dataset, c("embargoed_areas", "collected_fines", "distributed_fines"))
  expect_equal(unique(out$resolver), "ibama")
  expect_equal(out$url[match(all_rows$dataset, out$dataset)], all_rows$url) # nothing is rewritten, templates included
  expect_false("available_time" %in% names(out))
  expect_null(attr(out, "partial_failures"))

  # 1 + 27 + 27 requests, every state of both datasets exactly once
  expect_length(seen$urls, 1 + 2 * 27)
  expect_false(anyDuplicated(seen$urls) > 0)
  for (dataset in c("collected_fines", "distributed_fines")) {
    mine <- seen$urls[vapply(seen$urls, function(u) grepl("/SICAFI/", u, fixed = TRUE) && fines_dataset_of(u) == dataset, NA)]
    expect_setequal(vapply(mine, fines_state_of, ""), IBAMA_STATES)
    expect_true(all(grepl("^https://dadosabertos\\.ibama\\.gov\\.br/dados/SICAFI/[A-Z]{2}/", mine)))
  }
})

test_that("the committed fines rows: per-state templates owned by this resolver, the portal's dataset pages as docs_url, no available_time", {
  expect_equal(nrow(fines_rows), 2)
  expect_equal(
    fines_rows$url[match(c("collected_fines", "distributed_fines"), fines_rows$dataset)],
    c(
      "https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Arrecadacao/arrecadacaobenstutelados.csv",
      "https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Quantidade/multasDistribuidasBensTutelados.csv"
    )
  )
  expect_equal(
    fines_rows$docs_url[match(c("collected_fines", "distributed_fines"), fines_rows$dataset)],
    c(
      "https://dadosabertos.ibama.gov.br/dataset/arrecadacao-de-multas-ambientais-bens-tutelados",
      "https://dadosabertos.ibama.gov.br/dataset/multas-ambientais-distribuidas-por-bens-tutelados"
    )
  )
  expect_true(all(is.na(fines_rows$available_time)))
  expect_equal(unique(fines_rows$resolver), "ibama")
})

test_that("a fines file in the zips' format -- BOM, LF, Brazilian money in Valor do Auto -- is verified as well as the per-state files'", {
  zipped <- function(dataset, state) fines_text(dataset, state, crlf = FALSE, bom = TRUE)
  out <- run(fake_all(fines = zipped), fines_rows)
  expect_equal(nrow(out), 2)
  expect_null(attr(out, "partial_failures"))
})

test_that("the sample's last line is dropped together with the CR before it: CRLF files are not read with a stray CR in the last field", {
  # without that, the last stamp would be "30/11/2026 06:12\r" and fail its pattern -- it did, in the first live run
  text <- fines_text("collected_fines", "AC", crlf = TRUE)
  res <- ibama_check_fines_sample(text, FINES_TOTAL, "collected_fines", "AC")
  expect_length(res$problem, 0)
  expect_equal(res$n_rows, 6)
})

# ---- the copies of the loader's lists ---------------------------------------------------------

test_that("IBAMA_STATES and IBAMA_FINES_REQUIRED_COLUMNS are copies of the loader's own: ibama_states and ibama_fines_required", {
  expect_equal(IBAMA_STATES, ibama_states)
  expect_length(IBAMA_STATES, 27)
  expect_equal(janitor::make_clean_names(IBAMA_FINES_REQUIRED_COLUMNS), ibama_fines_required)
  expect_equal(janitor::make_clean_names(IBAMA_FINES_STAMP_COLUMN), "ultima_atualizacao_relatorio")
  for (dataset in names(IBAMA_FINES_KNOWN_COLUMNS)) {
    known <- IBAMA_FINES_KNOWN_COLUMNS[[dataset]]
    expect_true(all(IBAMA_FINES_REQUIRED_COLUMNS %in% known), info = dataset)
    expect_true(IBAMA_FINES_STAMP_COLUMN %in% known, info = dataset)
  }
  expect_length(IBAMA_FINES_KNOWN_COLUMNS$collected_fines, 18)
  expect_length(IBAMA_FINES_KNOWN_COLUMNS$distributed_fines, 13)
  expect_true("Data Pagamento" %in% IBAMA_FINES_KNOWN_COLUMNS$collected_fines)
  expect_false("Data Pagamento" %in% IBAMA_FINES_KNOWN_COLUMNS$distributed_fines)
})

# ---- the files ----------------------------------------------------------------------------------

test_that("one state's file that cannot be read fails the row, naming the state and the url -- and the other rows are still verified", {
  gone <- resp(404L, "<html><body>404 Not Found</body></html>")
  server <- fake_all(override = function(dataset, state, url) if (dataset == "collected_fines" && state == "MG") gone else NULL)
  out <- run(server, all_rows)
  expect_setequal(out$dataset, c("embargoed_areas", "distributed_fines"))
  failures <- attr(out, "partial_failures")
  expect_length(failures, 1)
  expect_match(failures, "ibama/collected_fines: 1 of 27 state files failed: MG: HTTP 404 for https://dadosabertos.ibama.gov.br/dados/SICAFI/MG/Arrecadacao/", fixed = TRUE)
  expect_match(failures, "404 Not Found", fixed = TRUE)
})

test_that("every state failing is reported as such, three examples and a count; all rows failing stops the resolver", {
  msg <- error_message(fake_all(override = function(dataset, state, url) resp(503L, "unavailable")), fines_rows)
  expect_match(msg, "all 2 row(s) failed verification", fixed = TRUE)
  expect_match(msg, "27 of 27 state files failed", fixed = TRUE)
  expect_match(msg, "and 24 more", fixed = TRUE)
  expect_match(msg, "HTTP 503", fixed = TRUE)
})

test_that("a transport error in one state is a reason, not an exception", {
  server <- fake_all(override = function(dataset, state, url) if (state == "AM") stop("Connection reset by peer") else NULL)
  msg <- error_message(server, fines_rows)
  expect_match(msg, "AM: request failed for https://dadosabertos.ibama.gov.br/dados/SICAFI/AM/", fixed = TRUE)
  expect_match(msg, "Connection reset by peer", fixed = TRUE)
})

test_that("a server that ignores Range (a 58 MB file sent whole) is cut off by the size limit, and the message says why", {
  server <- fake_all(override = function(dataset, state, url) if (state == "MG") stop("Maximum file size exceeded") else NULL)
  msg <- error_message(server, fines_rows[fines_rows$dataset == "collected_fines", ])
  expect_match(msg, "no longer supports ranges", fixed = TRUE)
})

test_that("an HTML page answered with HTTP 200, and a file no bigger than the sample, are not a state's table", {
  html <- paste0("<!DOCTYPE html><html><head><title>Just a moment...</title></head><body>", strrep("x", 80), "</body></html>")
  msg <- error_message(fake_all(fines = function(dataset, state) html), fines_rows[1, ])
  expect_match(msg, "the response is not a CSV; it starts with: <!DOCTYPE html>", fixed = TRUE)

  tiny <- fake_all(override = function(dataset, state, url) partial(fines_text(fines_dataset_of(url), fines_state_of(url)), 20000, FRESH))
  msg <- error_message(tiny, fines_rows[1, ])
  expect_match(msg, "not bigger than the 65,536-byte sample: not a state's table", fixed = TRUE)
})

test_that("a sample with no complete line, a header with no ';', and a header with no row each fail with their own reason", {
  expect_match(ibama_check_fines_sample(strrep("x", 100), FINES_TOTAL, "collected_fines", "AC")$problem, "no complete line", fixed = TRUE)
  expect_match(ibama_check_fines_sample(fines_text(sep = ","), FINES_TOTAL, "collected_fines", "AC")$problem, "the delimiter is probably no longer ';'", fixed = TRUE)
  header_only <- paste0(paste(COLLECTED_COLUMNS, collapse = ";"), "\r\n", "A9;cut")
  expect_match(ibama_check_fines_sample(header_only, FINES_TOTAL, "collected_fines", "AC")$problem, "header and no row", fixed = TRUE)
})

# ---- the columns ---------------------------------------------------------------------------------

test_that("a column the loader needs, missing from the header, FAILS the row: each of the six, named, with what the header has", {
  for (lacking in IBAMA_FINES_REQUIRED_COLUMNS) {
    for (dataset in c("collected_fines", "distributed_fines")) {
      columns <- setdiff(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], lacking)
      res <- ibama_check_fines_sample(fines_text(dataset, "AC", columns = columns), FINES_TOTAL, dataset, "AC")
      expect_match(res$problem, sprintf("the header has no column %s, which load_ibama() needs", lacking), fixed = TRUE, info = paste(dataset, lacking))
    }
  }
})

test_that("a column added or dropped against what a dataset has is a NOTE, once -- not once per state", {
  extra <- function(dataset, state) fines_text(dataset, state, columns = c(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], "Novo Campo"), rows = lapply(1:4, function(i) c(fines_row(state), list("Novo Campo" = "x"))))
  out <- run(fake_all(fines = extra), fines_rows)
  notes <- attr(out, "partial_failures")
  expect_length(notes, 2) # one per dataset, not 27 each
  expect_match(notes[grepl("collected_fines", notes)], "IBAMA added column(s) Novo Campo to the collected_fines files", fixed = TRUE)
  expect_equal(nrow(out), 2)

  fewer <- function(dataset, state) fines_text(dataset, state, columns = setdiff(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], "Moeda"))
  notes <- attr(run(fake_all(fines = fewer), fines_rows), "partial_failures")
  expect_length(notes, 2)
  expect_match(notes[1], "IBAMA no longer has column(s) Moeda in the", fixed = TRUE)

  # Data Pagamento belongs to collected_fines: its absence from distributed_fines is nothing
  expect_null(attr(run(fake_all(), fines_rows), "partial_failures"))
})

# ---- the formats ----------------------------------------------------------------------------------

test_that("Brazilian money passes in every shape the files have, and a decimal POINT fails the row: that is what the loader misreads (10x for one decimal, 100x for two)", {
  ok <- c("500", "1.000", "65.000", "1.185.000", "15.002,7", "5588,04", "0", "6")
  for (v in ok) {
    res <- ibama_check_fines_sample(fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Valor do Auto" = v))), FINES_TOTAL, "collected_fines", "AC")
    expect_length(res$problem, 0)
  }
  for (v in c("500.0", "5588.04", "49253.3", "174000.0", "12.5", "1234.5678")) {
    res <- ibama_check_fines_sample(fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Valor do Auto" = v))), FINES_TOTAL, "collected_fines", "AC")
    expect_match(res$problem, sprintf("3 of 3 values of Valor do Auto are not Brazilian numbers like 1.185.000 or 15.002,7 (e.g. '%s')", v), fixed = TRUE, info = v)
  }
  # the same rule for the other money columns
  res <- ibama_check_fines_sample(fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Valor Pago" = "353.5"))), FINES_TOTAL, "collected_fines", "AC")
  expect_match(res$problem, "values of Valor Pago are not Brazilian numbers", fixed = TRUE)
})

test_that("the legacy per-state collected_fines (a decimal point in Valor do Auto) fails all 27 states of that row, and distributed_fines is unaffected", {
  legacy <- function(dataset, state) {
    if (dataset == "collected_fines") fines_text(dataset, state, rows = lapply(1:6, function(i) fines_row(state, "Valor do Auto" = "500.0"))) else fines_text(dataset, state)
  }
  out <- run(fake_all(fines = legacy), all_rows)
  expect_setequal(out$dataset, c("embargoed_areas", "distributed_fines"))
  expect_match(attr(out, "partial_failures"), "ibama/collected_fines: 27 of 27 state files failed", fixed = TRUE)
})

test_that("a date or the stamp in another format FAILS the row, naming the column and a value", {
  iso <- fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Data Auto" = "2026-01-26")))
  expect_match(ibama_check_fines_sample(iso, FINES_TOTAL, "collected_fines", "AC")$problem, "3 of 3 values of Data Auto are not dd/mm/yyyy (e.g. '2026-01-26')", fixed = TRUE)
  paid <- fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Data Pagamento" = "26/01/26")))
  expect_match(ibama_check_fines_sample(paid, FINES_TOTAL, "collected_fines", "AC")$problem, "values of Data Pagamento are not dd/mm/yyyy", fixed = TRUE)
  stamp <- fines_text("distributed_fines", rows = lapply(1:3, function(i) fines_row("AC", "Última Atualização Relatório" = "2026-11-30 06:12:00")))
  expect_match(ibama_check_fines_sample(stamp, FINES_TOTAL, "distributed_fines", "AC")$problem, "of Última Atualização Relatório are not dd/mm/yyyy HH:MM", fixed = TRUE)
  # an empty Data Pagamento (an unpaid fine) is no format problem
  unpaid <- fines_text(rows = lapply(1:3, function(i) fines_row("AC", "Data Pagamento" = "", "Valor Pago" = "")))
  expect_length(ibama_check_fines_sample(unpaid, FINES_TOTAL, "collected_fines", "AC")$problem, 0)
})

test_that("implausible dates IBAMA's files really have (a Data Auto in year 997, a Data Pagamento in 2919) are in the right format and are not the resolver's business", {
  odd <- fines_text(rows = list(fines_row("AC", "Data Auto" = "15/11/0997", "Data Pagamento" = "01/01/2919"), fines_row("AC")))
  expect_length(ibama_check_fines_sample(odd, FINES_TOTAL, "collected_fines", "AC")$problem, 0)
})

test_that("a state's file that is another state's (UF) FAILS the row; a few odd rows (the loader fixes some UFs) do not", {
  wrong <- fines_text(rows = lapply(1:6, function(i) fines_row("RR")))
  expect_match(ibama_check_fines_sample(wrong, FINES_TOTAL, "collected_fines", "AC")$problem, "only 0% of the sample's UF are 'AC' (e.g. 'RR'): this may be another state's file", fixed = TRUE)
  mostly <- fines_text(rows = c(lapply(1:19, function(i) fines_row("AC")), list(fines_row("GO"))))
  expect_length(ibama_check_fines_sample(mostly, FINES_TOTAL, "collected_fines", "AC")$problem, 0)
})

# ---- the age of the files ------------------------------------------------------------------------

test_that("files not modified for more than 90 days are a NOTE with the dates and a pointer to docs_url -- the row is still verified", {
  out <- run(fake_all(modified = STALE), fines_rows, now = as.POSIXct("2026-11-30 12:00:00", tz = "UTC"))
  expect_equal(nrow(out), 2)
  notes <- attr(out, "partial_failures")
  expect_length(notes, 2)
  expect_match(notes[1], "27 of the 27 ", fixed = TRUE)
  expect_match(notes[1], "files were last modified more than 90 days ago (the oldest on 2026-04-20, 224 days; the newest on 2026-04-20)", fixed = TRUE)
  expect_match(notes[1], "see docs_url", fixed = TRUE)
})

test_that("the age limit: exactly 90 days is fine, 91 is a note, and an unreadable Last-Modified is no note and no failure", {
  # an HTTP date written with English names whatever the session's locale (format() would use its own)
  edge <- function(days) {
    t <- as.POSIXlt(NOW - days * 86400, tz = "UTC")
    sprintf(
      "%s, %02d %s %d %02d:%02d:%02d GMT", c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[t$wday + 1], t$mday,
      month.abb[t$mon + 1], t$year + 1900, t$hour, t$min, as.integer(t$sec)
    )
  }
  expect_null(attr(run(fake_all(modified = edge(90)), fines_rows), "partial_failures"))
  expect_length(attr(run(fake_all(modified = edge(91)), fines_rows), "partial_failures"), 2)
  expect_null(attr(run(fake_all(modified = "not a date"), fines_rows), "partial_failures"))
})

test_that("a changed row lists the notes and the fines' FRAGILE tags reach it: the money conversion and the reader are tagged", {
  frag_env <- new.env()
  source(file.path(actions_dir, "scripts", "fragility_notes.R"), local = frag_env)
  notes <- frag_env$collect_fragility_notes(file.path(pkg_root, "R", "ibama.R"), "R/ibama.R")
  expect_true(any(grepl("valor", notes, fixed = TRUE)))
  expect_true(any(grepl("ibama_fines_required", notes, fixed = TRUE)))
  dl <- frag_env$collect_fragility_notes(file.path(pkg_root, "R", "download.R"), "R/download.R")
  expect_true(any(grepl("collected_fines and distributed_fines", dl, fixed = TRUE)))
})

test_that("a fines row whose url has no $state$ is refused with that said", {
  bad <- fines_rows[1, ]
  bad$url <- "https://dadosabertos.ibama.gov.br/dados/SICAFI/AC/Arrecadacao/arrecadacaobenstutelados.csv"
  expect_match(error_message(fake_all(), bad), "has no $state$ placeholder", fixed = TRUE)
})
