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
  expect_null(attr(out, "notes"))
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

test_that("a column IBAMA adds is a NOTE, not a failure: the row is still verified, and the note says where to map it", {
  extra <- c(IBAMA_EMBARGO_KNOWN_COLUMNS, "NUM_TERMO_NOVO")
  terms <- lapply(list(term(), term()), function(t) c(t, list(NUM_TERMO_NOVO = "1")))
  out <- run(serving(sample_text(terms = terms, columns = extra)))
  expect_equal(out$url, manifest_rows$url)
  notes <- attr(out, "notes")
  expect_length(notes, 1)
  expect_match(notes, "ibama/embargoed_areas: IBAMA added column(s) NUM_TERMO_NOVO", fixed = TRUE)
  expect_match(notes, "ibama_embargo_renames", fixed = TRUE)
  # build_manifest.R turns partial_failures into an exit code and an issue: a note must not reach it
  expect_null(attr(out, "partial_failures"))
})

test_that("a known column IBAMA drops is a NOTE too: the loader leaves it out of its output", {
  columns <- setdiff(IBAMA_EMBARGO_KNOWN_COLUMNS, "OPERACAO")
  out <- run(serving(sample_text(columns = columns)))
  expect_match(attr(out, "notes"), "IBAMA no longer has column(s) OPERACAO", fixed = TRUE)
  expect_null(attr(out, "partial_failures"))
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
# collected_fines and distributed_fines: one national zip each, with a CSV per state (since
# 2026-12-02; before, 27 per-state files each). Measured live that day: 27 entries per zip, UTF-8
# with a BOM, ";"-delimited, LF, 18 and 13 columns, dates dd/mm/yyyy, money in Brazilian numbers.
# The resolver reads the zip's age with a HEAD, its list of files and ONE entry with ranged
# requests (zip_remote_listing.R, tested for itself in test-zip-remote-listing.R). Here the zips
# are real, built locally; the helper's two HTTP functions read them through its own parsers.
# =============================================================================================

skip_if(!nzchar(Sys.which("zip")) && !nzchar(Sys.getenv("R_ZIPCMD")), "no zip program")

source(file.path(actions_dir, "scripts", "zip_remote_listing.R"), local = resolver_env)

COLLECTED_COLUMNS <- IBAMA_FINES_KNOWN_COLUMNS$collected_fines

# one row of a state's table, every column of both datasets (a dataset keeps its own)
fines_row <- function(state = "AC", ...) {
  values <- list(
    "Nº AI" = "0QRNTRF2 - A", "Nome ou Razão Social" = "SINÉZIO JOSÉ FALCÃO", "CPF/CNPJ" = "***.123.456-**",
    "UF" = state, "Município" = "RIO BRANCO", "Status Débito" = "Pago", "Situação Débito" = "Em aberto",
    "Tipo Auto" = "Multa", "Tipo Infração" = "Flora", "Enquadramento Legal" = "Art. 70 da Lei 9.605/98",
    "Data Auto" = "26/01/2026", "Valor do Auto" = "1.185.000", "Moeda" = "Real", "Parcela" = "1",
    "Quantidade de Parcelas" = "1", "Valor (Base) da Parcela" = "5.588,04", "Valor Pago" = "15.002,7",
    "Data Pagamento" = "20/02/2026", "Última Atualização Relatório" = "02/12/2026 06:06"
  )
  given <- list(...)
  for (n in names(given)) values[[n]] <- given[[n]]
  values
}

# one state's CSV, as in the zips: a BOM, ";", LF. Enough rows to be more than the resolver's floor.
state_csv <- function(dataset, state, rows = NULL, columns = NULL, sep = ";", n = 80) {
  columns <- columns %||% IBAMA_FINES_KNOWN_COLUMNS[[dataset]]
  rows <- rows %||% lapply(seq_len(n), function(i) fines_row(state, "Nº AI" = paste0(state, i)))
  lines <- c(paste(columns, collapse = sep), vapply(rows, function(r) paste(unlist(r[columns]), collapse = sep), ""))
  paste0(intToUtf8(0xFEFF), paste(lines, collapse = "\n"), "\n")
}

PREFIX <- c(
  collected_fines = "arrecadacao_de_multas_ambientais_por_bens_tutelados_",
  distributed_fines = "multas_ambientais_distribuidas_por_bens_tutelados_"
)
entry_name <- function(dataset, state) paste0(PREFIX[[dataset]], state, ".csv")

# a zip of the dataset, as bytes. `csv(dataset, state)` makes each state's text (NULL leaves the
# state out); `extra` are more files, name -> text.
make_zip <- function(dataset, csv = function(dataset, state) state_csv(dataset, state), extra = list(), states = IBAMA_STATES) {
  work <- withr::local_tempdir()
  files <- character(0)
  for (state in states) {
    text <- csv(dataset, state)
    if (is.null(text)) next
    file <- entry_name(dataset, state)
    writeBin(charToRaw(enc2utf8(text)), file.path(work, file))
    files <- c(files, file)
  }
  for (name in names(extra)) {
    writeLines(extra[[name]], file.path(work, name))
    files <- c(files, name)
  }
  zip <- file.path(work, "out.zip")
  withr::with_dir(work, utils::zip(zip, files, flags = "-q"))
  readBin(zip, "raw", file.size(zip))
}

HEALTHY <- list(collected_fines = make_zip("collected_fines"), distributed_fines = make_zip("distributed_fines"))
FRESH <- "Wed, 02 Dec 2026 09:09:37 GMT"

dataset_of <- function(url) if (grepl("ARRECADACAO", url, fixed = TRUE)) "collected_fines" else "distributed_fines"

# Runs the resolver with the zips' helper reading local bytes and curl answering the HEAD of a zip (and
# the embargo table's ranged GET). `seen` collects what was asked.
run_zips <- function(rows = fines_rows, zips = HEALTHY, now = NOW + 86400 * 2, modified = FRESH, head = NULL,
                     extract = NULL, seen = new.env(), quiet = TRUE) {
  real_entries <- resolver_env$zip_remote_entries
  real_extract <- resolver_env$zip_remote_extract_entry
  on.exit({
    resolver_env$zip_remote_entries <- real_entries
    resolver_env$zip_remote_extract_entry <- real_extract
  })
  range_of <- function(bytes) function(from, to) bytes[(from + 1):min(to + 1, length(bytes))]
  resolver_env$zip_remote_entries <- function(url, timeout_s = 30, ...) {
    seen$listed <- c(seen$listed, url)
    resolver_env$zip_entries_from_range_fn(range_of(zips[[dataset_of(url)]]), length(zips[[dataset_of(url)]]))
  }
  resolver_env$zip_remote_extract_entry <- extract %||% function(url, entry, timeout_s = 30, ...) {
    seen$extracted <- c(seen$extracted, rawToChar(entry$fname_raw))
    resolver_env$zip_extract_entry_from_range_fn(range_of(zips[[dataset_of(url)]]), entry)
  }
  server <- function(url, handle = NULL, ...) {
    if (!grepl("\\.zip$", url)) {
      return(partial(sample_text()))
    }
    seen$heads <- c(seen$heads, url)
    if (!is.null(head)) {
      return(head(url))
    }
    resp(200L, "", c(sprintf("Content-Length: %d", length(zips[[dataset_of(url)]])), paste("Last-Modified:", modified)))
  }
  with_ibama(server, if (quiet) suppressMessages(resolve_ibama(rows, now = now)) else resolve_ibama(rows, now = now))
}
# what the resolver reports as a failure (build_manifest.R: an exit code and an issue), and as a note (neither)
failures_of <- function(...) attr(run_zips(...), "partial_failures")
notes_of <- function(...) attr(run_zips(...), "notes")
zip_error <- function(...) tryCatch({ run_zips(...); "NO ERROR" }, error = function(e) conditionMessage(e))
# the collected_fines zip replaced, the distributed one healthy
with_collected <- function(csv = NULL, ...) {
  zips <- HEALTHY
  zips$collected_fines <- make_zip("collected_fines", csv = csv %||% function(dataset, state) state_csv(dataset, state), ...)
  zips
}
all_states <- function(rows) function(dataset, state) state_csv(dataset, state, rows = lapply(1:80, rows))

# ---- the healthy path ---------------------------------------------------------------------

test_that("a healthy IBAMA verifies all three rows: for each zip a HEAD, its list of files and ONE state's CSV; urls handed back unchanged", {
  seen <- new.env()
  out <- run_zips(all_rows, seen = seen)

  expect_equal(nrow(out), 3)
  expect_setequal(out$dataset, c("embargoed_areas", "collected_fines", "distributed_fines"))
  expect_equal(unique(out$resolver), "ibama")
  expect_equal(out$url[match(all_rows$dataset, out$dataset)], all_rows$url)
  expect_false("available_time" %in% names(out))
  expect_null(attr(out, "partial_failures"))

  expect_setequal(seen$heads, fines_rows$url)
  expect_setequal(seen$listed, fines_rows$url)
  expect_length(seen$extracted, 2) # one entry per zip, not 27
})

test_that("the committed fines rows: the national zips, the per-state file name as archive_file, the portal's pages as docs_url", {
  expect_equal(nrow(fines_rows), 2)
  rows <- fines_rows[match(c("collected_fines", "distributed_fines"), fines_rows$dataset), ]
  blob <- "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/"
  expect_equal(rows$url, paste0(blob, c(
    "ARRECADACAO_DE_MULTAS_AMBIENTAIS_POR_BENS_TUTELADOS/arrecadacao_de_multas_ambientais_por_bens_tutelados_csv.zip",
    "MULTAS_AMBIENTAIS_DISTRIBUIDAS_POR_BENS_TUTELADOS/multas_ambientais_distribuidas_por_bens_tutelados_csv.zip"
  )))
  expect_equal(rows$archive_file, paste0(PREFIX, "$state$.csv"), ignore_attr = TRUE)
  expect_equal(rows$docs_url, c(
    "https://dadosabertos.ibama.gov.br/dataset/arrecadacao-de-multas-ambientais-bens-tutelados",
    "https://dadosabertos.ibama.gov.br/dataset/multas-ambientais-distribuidas-por-bens-tutelados"
  ))
  expect_true(all(is.na(fines_rows$available_time)))
  expect_equal(unique(fines_rows$resolver), "ibama")
  expect_false(any(grepl("$", fines_rows$url, fixed = TRUE))) # no placeholder: the validator HEAD-checks them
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
  }
  expect_length(IBAMA_FINES_KNOWN_COLUMNS$collected_fines, 18)
  expect_length(IBAMA_FINES_KNOWN_COLUMNS$distributed_fines, 13)
})

# ---- the zip's list of files ------------------------------------------------------------------

test_that("a state with no file in the zip FAILS the row, naming the states and what the zip has", {
  zips <- with_collected(function(dataset, state) if (state %in% c("MG", "SP")) NULL else state_csv(dataset, state))
  failures <- failures_of(zips = zips, rows = all_rows)
  expect_length(failures, 1)
  expect_match(failures, "ibama/collected_fines: the zip has no file for 2 of the 27 states (MG, SP)", fixed = TRUE)
  expect_match(failures, "it has 25 file(s)", fixed = TRUE)
})

test_that("a state's file too small to be its table FAILS the row", {
  zips <- with_collected(function(dataset, state) if (state == "RR") state_csv(dataset, state, n = 1) else state_csv(dataset, state))
  expect_match(failures_of(zips = zips), "the file of RR in the zip is", fixed = TRUE)
})

test_that("a file in the zip that is no state's is a NOTE: the row is verified and the note names it", {
  zips <- with_collected(extra = list("leia-me.txt" = "novo"))
  out <- run_zips(zips = zips)
  expect_equal(nrow(out), 2)
  expect_match(attr(out, "notes"), "the collected_fines zip also holds leia-me.txt, which load_ibama() does not read", fixed = TRUE)
  expect_null(attr(out, "partial_failures"))
})

test_that("an archive_file with no $state$ cannot name the states' files and FAILS the row", {
  bad <- fines_rows[fines_rows$dataset == "collected_fines", ]
  bad$archive_file <- "arrecadacao_AC.csv"
  expect_match(zip_error(bad), "has no $state$ placeholder", fixed = TRUE)
  bad$archive_file <- NA_character_
  expect_match(zip_error(bad), "has no $state$ placeholder", fixed = TRUE)
})

# ---- the one CSV that is read ----------------------------------------------------------------

test_that("a column the loader needs, missing from the header, FAILS the row: each of the six, named", {
  for (lacking in IBAMA_FINES_REQUIRED_COLUMNS) {
    for (dataset in c("collected_fines", "distributed_fines")) {
      columns <- setdiff(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], lacking)
      res <- ibama_check_fines_csv(state_csv(dataset, "AC", columns = columns), dataset, "AC")
      expect_match(res$problem, sprintf("the header has no column %s, which load_ibama() needs", lacking), fixed = TRUE, info = paste(dataset, lacking))
    }
  }
})

test_that("a column added or dropped is a NOTE; Data Pagamento's absence from distributed_fines is nothing", {
  extra <- function(dataset, state) {
    state_csv(dataset, state, columns = c(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], "Novo Campo"),
      rows = lapply(1:80, function(i) c(fines_row(state), list("Novo Campo" = "x"))))
  }
  out <- run_zips(zips = with_collected(extra))
  expect_length(attr(out, "notes"), 1)
  expect_match(attr(out, "notes"), "IBAMA added column(s) Novo Campo to the collected_fines files", fixed = TRUE)
  expect_null(attr(out, "partial_failures"))
  expect_equal(nrow(out), 2)

  fewer <- function(dataset, state) state_csv(dataset, state, columns = setdiff(IBAMA_FINES_KNOWN_COLUMNS[[dataset]], "Moeda"))
  out <- run_zips(zips = with_collected(fewer))
  expect_match(attr(out, "notes"), "IBAMA no longer has column(s) Moeda in the collected_fines files", fixed = TRUE)
  expect_null(attr(out, "partial_failures"))
  expect_null(notes_of())
  expect_null(failures_of())
})

test_that("a header with no ';', and a file with a header and no row, fail with their own reason", {
  expect_match(ibama_check_fines_csv(state_csv("collected_fines", "AC", sep = ","), "collected_fines", "AC")$problem, "the delimiter is probably no longer ';'", fixed = TRUE)
  header_only <- paste0(paste(COLLECTED_COLUMNS, collapse = ";"), "\n")
  expect_match(ibama_check_fines_csv(header_only, "collected_fines", "AC")$problem, "header and no row", fixed = TRUE)
})

test_that("Brazilian money passes in every shape the files have; a decimal POINT FAILS the row (load_ibama() would read it 10 or 100 times too big)", {
  for (v in c("500", "1.000", "65.000", "1.185.000", "15.002,7", "5588,04", "0", "6")) {
    res <- ibama_check_fines_csv(state_csv("collected_fines", "AC", rows = list(fines_row("AC", "Valor do Auto" = v))), "collected_fines", "AC")
    expect_length(res$problem, 0)
  }
  for (v in c("500.0", "5588.04", "49253.3", "12.5", "1234.5678")) {
    res <- ibama_check_fines_csv(state_csv("collected_fines", "AC", rows = list(fines_row("AC", "Valor do Auto" = v))), "collected_fines", "AC")
    expect_match(res$problem, sprintf("values of Valor do Auto are not Brazilian numbers like 1.185.000 or 15.002,7 (e.g. '%s')", v), fixed = TRUE, info = v)
  }
  # end to end: the legacy per-state format in the zip fails the row
  legacy <- all_states(function(i) fines_row("AC", "Valor do Auto" = "500.0"))
  expect_match(failures_of(zips = with_collected(legacy), rows = all_rows), "values of Valor do Auto are not Brazilian numbers", fixed = TRUE)
})

test_that("a date or the stamp in another format FAILS the row, naming the column and a value; an empty Data Pagamento is nothing", {
  check <- function(...) ibama_check_fines_csv(state_csv("collected_fines", "AC", rows = list(fines_row("AC", ...))), "collected_fines", "AC")$problem
  expect_match(check("Data Auto" = "2026-01-26"), "values of Data Auto are not dd/mm/yyyy (e.g. '2026-01-26')", fixed = TRUE)
  expect_match(check("Data Pagamento" = "26/01/26"), "values of Data Pagamento are not dd/mm/yyyy", fixed = TRUE)
  expect_match(check("Última Atualização Relatório" = "2026-12-02 06:06:00"), "of Última Atualização Relatório are not dd/mm/yyyy HH:MM", fixed = TRUE)
  expect_length(check("Data Pagamento" = "", "Valor Pago" = ""), 0)
  # IBAMA's typing errors are in the right format: not the resolver's business
  expect_length(check("Data Auto" = "15/11/0997", "Data Pagamento" = "01/01/2919"), 0)
})

test_that("a CSV that is another state's (UF) FAILS the row; a few odd rows do not", {
  wrong <- state_csv("collected_fines", "AC", rows = lapply(1:6, function(i) fines_row("RR")))
  expect_match(ibama_check_fines_csv(wrong, "collected_fines", "AC")$problem, "only 0% of its UF are 'AC' (e.g. 'RR'): this may be another state's file", fixed = TRUE)
  mostly <- state_csv("collected_fines", "AC", rows = c(lapply(1:19, function(i) fines_row("AC")), list(fines_row("GO"))))
  expect_length(ibama_check_fines_csv(mostly, "collected_fines", "AC")$problem, 0)
})

test_that("the smallest state's CSV is the one read", {
  zips <- with_collected(function(dataset, state) state_csv(dataset, state, n = if (state == "SE") 70 else 200))
  seen <- new.env()
  run_zips(fines_rows[fines_rows$dataset == "collected_fines", ], zips = zips, seen = seen)
  expect_equal(seen$extracted, entry_name("collected_fines", "SE"))
})

# ---- the zip as a whole -----------------------------------------------------------------------

test_that("a HEAD that fails, a download that is no zip, and an entry that cannot be extracted are each a reason; other rows are still verified", {
  gone <- function(url) resp(404L, "BlobNotFound")
  expect_match(zip_error(head = gone), "HTTP 404 for https://stibamadadosabertosprd", fixed = TRUE)
  expect_match(zip_error(head = function(url) stop("Could not resolve host")), "request failed for https://stibamadadosabertosprd", fixed = TRUE)

  notzip <- list(collected_fines = charToRaw(strrep("<html>not a zip</html>", 200)), distributed_fines = HEALTHY$distributed_fines)
  failures <- failures_of(zips = notzip, rows = all_rows)
  expect_length(failures, 1)
  expect_match(failures, "could not read the list of files of the zip", fixed = TRUE)

  broken <- function(url, entry, timeout_s = 30, ...) stop("zip_remote_extract_entry(): expected HTTP 206, got 200")
  expect_match(zip_error(extract = broken), "could not extract", fixed = TRUE)
})

# ---- the age of the zip ------------------------------------------------------------------------

test_that("a zip not modified for more than 90 days is a NOTE with the date and a pointer to docs_url -- the row is still verified", {
  out <- run_zips(modified = "Mon, 20 Apr 2026 01:03:14 GMT", now = as.POSIXct("2026-12-02 12:00:00", tz = "UTC"))
  expect_equal(nrow(out), 2)
  notes <- attr(out, "notes")
  expect_length(notes, 2)
  expect_match(notes[1], "zip was last modified on 2026-04-20, 226 days ago (over 90)", fixed = TRUE)
  expect_match(notes[1], "see docs_url", fixed = TRUE)
  # a stale zip is the case that matters: as a partial failure it would open an issue every Monday
  expect_null(attr(out, "partial_failures"))
})

test_that("the age limit: exactly 90 days is fine, 91 is a note, and an unreadable Last-Modified is no note and no failure", {
  base <- as.POSIXct("2026-12-02 12:00:00", tz = "UTC")
  http_date <- function(days) {
    t <- as.POSIXlt(base - days * 86400, tz = "UTC")
    sprintf(
      "%s, %02d %s %d %02d:%02d:%02d GMT", c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[t$wday + 1], t$mday,
      month.abb[t$mon + 1], t$year + 1900, t$hour, t$min, as.integer(t$sec)
    )
  }
  expect_null(notes_of(modified = http_date(90), now = base))
  expect_length(notes_of(modified = http_date(91), now = base), 2)
  expect_null(notes_of(modified = "not a date", now = base))
  for (modified in c(http_date(90), http_date(91), "not a date")) {
    expect_null(failures_of(modified = modified, now = base), info = modified)
  }
})

# ---- notes and failures, kept apart ------------------------------------------------------------

test_that("a failed row and a noted row in one run: partial_failures holds only the failure, notes only the note", {
  # collected_fines: RR's file is too small (a failure); distributed_fines: an extra file (a note); the embargo is fine
  zips <- HEALTHY
  zips$collected_fines <- make_zip("collected_fines", csv = function(dataset, state) {
    if (state == "RR") state_csv(dataset, state, n = 1) else state_csv(dataset, state)
  })
  zips$distributed_fines <- make_zip("distributed_fines", extra = list("leia-me.txt" = "novo"))
  out <- run_zips(rows = all_rows, zips = zips)

  expect_setequal(out$dataset, c("embargoed_areas", "distributed_fines")) # the failed row is held back, the noted one is not
  failures <- attr(out, "partial_failures")
  expect_length(failures, 1)
  expect_match(failures, "^ibama/collected_fines: .*the file of RR in the zip is")
  expect_false(grepl("leia-me.txt", failures, fixed = TRUE))
  notes <- attr(out, "notes")
  expect_length(notes, 1)
  expect_match(notes, "^ibama/distributed_fines: the distributed_fines zip also holds leia-me.txt")
})

test_that("a run that only has notes returns them in `notes`, announces each with a message, and has no partial_failures", {
  msgs <- testthat::capture_messages(out <- run_zips(modified = "Mon, 20 Apr 2026 01:03:14 GMT", now = as.POSIXct("2026-12-02 12:00:00", tz = "UTC"), quiet = FALSE))
  expect_null(attr(out, "partial_failures"))
  expect_length(attr(out, "notes"), 2)
  expect_equal(sum(grepl("note (not a failure) -- ibama/", msgs, fixed = TRUE)), 2)
  expect_match(msgs[grepl("collected_fines: the collected_fines zip", msgs, fixed = TRUE)], "was last modified on 2026-04-20", fixed = TRUE)
})

# ---- the FRAGILE notes --------------------------------------------------------------------------

test_that("the fines' FRAGILE tags reach a changed row: the columns, the money conversion and the zip reader are tagged", {
  frag_env <- new.env()
  source(file.path(actions_dir, "scripts", "fragility_notes.R"), local = frag_env)
  notes <- frag_env$collect_fragility_notes(file.path(pkg_root, "R", "ibama.R"), "R/ibama.R")
  expect_true(any(grepl("valor", notes, fixed = TRUE)))
  expect_true(any(grepl("ibama_fines_required", notes, fixed = TRUE)))
  dl <- frag_env$collect_fragility_notes(file.path(pkg_root, "R", "download.R"), "R/download.R")
  expect_true(any(grepl("collected_fines and distributed_fines", dl, fixed = TRUE)))
})
