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

# The real committed rows, not hand-made copies.
manifest_rows <- link_table()[link_table()$survey == "ibama" & link_table()$resolver %in% "ibama", ]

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
  paste0("﻿", paste(c(header, body), collapse = "\n"), "\n", if (cut) '"1454499";"Lavrado";"Impr' else "")
}

resp <- function(status, body = "", headers = character(0)) {
  list(
    status_code = status,
    headers = charToRaw(paste0("HTTP/1.1 ", status, " X\r\n", paste0(headers, "\r\n", collapse = ""), "\r\n")),
    content = if (is.character(body)) charToRaw(enc2utf8(body)) else body
  )
}

partial <- function(text, total = TOTAL_BYTES) {
  resp(206L, text, c(
    sprintf("Content-Range: bytes 0-%d/%.0f", nchar(text, "bytes") - 1L, total),
    "Last-Modified: Fri, 27 Nov 2026 03:52:54 GMT", "Content-Type: application/octet-stream"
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
run <- function(server = fake_ibama(), rows = manifest_rows) with_ibama(server, suppressMessages(resolve_ibama(rows)))
error_message <- function(server, rows = manifest_rows) {
  tryCatch(
    {
      run(server, rows)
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

test_that("the committed row: the open-data CSV, owned by this resolver, with the portal page as docs_url -- and only that row", {
  expect_equal(nrow(manifest_rows), 1)
  expect_equal(manifest_rows$dataset, "embargoed_areas")
  expect_equal(
    manifest_rows$url,
    "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/TERMOS_DE_EMBARGO/TERMO_EMBARGO/termo_de_embargo.csv"
  )
  expect_equal(manifest_rows$docs_url, "https://dadosabertos.ibama.gov.br/dataset/fiscalizacao-termo-de-embargo")
  expect_true(is.na(manifest_rows$available_time))
  expect_equal(manifest_rows$available_geo, "municipality")

  # the two fines datasets keep their rows exactly: no resolver, their per-state urls
  fines <- link_table()[link_table()$survey == "ibama" & link_table()$dataset %in% c("collected_fines", "distributed_fines"), ]
  expect_equal(nrow(fines), 2)
  expect_true(all(is.na(fines$resolver)))
  expect_setequal(fines$url, c(
    "https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Arrecadacao/arrecadacaobenstutelados.csv",
    "https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Quantidade/multasDistribuidasBensTutelados.csv"
  ))
})

test_that("the resolver defines exactly one resolve_* binding (build_manifest.R registers every one it finds)", {
  expect_equal(grep("^(resolve|watch)_", ls(resolver_env), value = TRUE), "resolve_ibama")
})

test_that("the row has no available_time and manifest_validate.R's exemption says that is on purpose -- for this row only", {
  validate_env <- new.env()
  source(file.path(actions_dir, "scripts", "manifest_validate.R"), local = validate_env)
  owned_rows <- tibble::tibble(survey = "ibama", dataset = c("embargoed_areas", "collected_fines"), geo_level = NA_character_, year = NA_character_)
  out <- run()
  expect_equal(validate_env$available_time_not_refreshed(owned_rows[1, ], out), character(0))
  expect_equal(validate_env$available_time_not_refreshed(owned_rows[2, ], out), "ibama/collected_fines")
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

  azure <- resp(404L, "﻿<?xml version=\"1.0\"?><Error><Code>BlobNotFound</Code><Message>The specified blob does not exist.</Message></Error>")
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
  other$dataset <- "collected_fines"
  expect_error(resolve_ibama(other), "only knows how to verify embargoed_areas")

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
