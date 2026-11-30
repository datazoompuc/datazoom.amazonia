# actions/scrapers/resolve_ibama.R
#
# IBAMA's embargoed areas ("embargoed_areas", the only IBAMA dataset this resolver owns) are
# read from IBAMA's open-data table of embargo terms, one static CSV on Azure Blob Storage:
#
#   https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/
#     TERMOS_DE_EMBARGO/TERMO_EMBARGO/termo_de_embargo.csv
#
# There is nothing to discover (unlike DETER's TerraBrasilis listing, which resolve_deter.R
# searches for a slug), so this is a VERIFICATION resolver, like resolve_cempre.R: every run
# reads what the manifest row's url serves and checks that R/ibama.R can still treat it. A row
# that fails stops the resolver; nothing is rewritten, because nothing is derived.
#
# VERIFIED LIVE (2026-11-28):
#
#   1. THE OLD SOURCE IS GONE. The manifest said
#      https://pamgia.ibama.gov.br/geoservicos/arquivos/adm_embargo_ibama_a.shp.zip: HTTP 404,
#      with IIS's own "404 - File or directory not found" page, through Cloudflare (the host's
#      home page still answers HTTP 200), so load_ibama(dataset = "embargoed_areas") could not
#      download anything.
#
#   2. THE NEW SOURCE. IBAMA's open-data portal (https://dadosabertos.ibama.gov.br/dataset/
#      fiscalizacao-termo-de-embargo, the row's docs_url) lists the CSV above as the "Termos de
#      embargo" resource, with the same table as XML and JSON, and a data dictionary
#      (metadados_termo-de-embargo.csv: Latin-1, unlike the data) that says: one row per term;
#      COD_MUNICIPIO is the IBGE code; QTD_AREA_EMBARGADA is hectares; GEOM_AREA_EMBARGADA is
#      the polygons as WKT; dates are ISO 8601; "frequencia de atualizacao: diaria". The file:
#      HTTP 200 with a Content-Length of 215,568,743 bytes (206 MB), Last-Modified the day
#      before, and HTTP 206 for a Range request (Content-Range: bytes 0-2999999/215568743).
#      Its format, read from the raw bytes: UTF-8 with a BOM, ";"-delimited, every field
#      quoted, LF line ends, no newline inside a field, 51 columns, 117,453 rows.
#
#   3. WHAT THIS CHECKS, AND WHY A 3 MB RANGE. The whole file is 206 MB (20 s to download from
#      the machine it was checked on), and the one thing it would give -- the years of
#      DAT_EMBARGO -- is not worth it here (point 4). The first 3 MB hold the header and about
#      460 terms, enough to check, loudly, what R/ibama.R and R/download.R depend on:
#        - the response is a 200/206 and the file is bigger than the sample (it is the
#          national table, not a placeholder or an error page that answered 200);
#        - the header has the columns the loader needs (ibama_embargo_required there; a copy
#          here, IBAMA_EMBARGO_REQUIRED_COLUMNS, that tests/testthat/test-ibama-resolver.R holds
#          equal) -- a missing one FAILS the row; a column IBAMA adds, or drops from the 51 known
#          ones, is a NOTE, because the loader copes with both (a new one comes through under
#          its lowercase name);
#        - every timestamp the loader splits is "YYYY-MM-DD HH:MM:SS" (as.Date() would stop, or
#          return NA, otherwise);
#        - COD_MUNICIPIO still holds IBGE's 7-digit codes (the join is on them, not on names);
#        - the geometry column has WKT in the sample and the first of it parses with sf, as
#          POLYGON or MULTIPOLYGON, in degrees of longitude and latitude inside Brazil -- so a
#          change of format, of geometry type or of projection (UTM metres, say) is caught
#          before a user gets an sf object in the wrong place.
#      A sample that happens to carry no geometry fails too: 77% of the first 467 terms have
#      one today, 51% of the whole file.
#
#   4. available_time IS NOT REFRESHED (manifest_validate.R's AVAILABLE_TIME_EXEMPT lists the
#      row). load_ibama() has no time_period: embargoed_areas is one cumulative table, so the
#      cell gates nothing and would only inform. Deriving it needs the whole 206 MB every run,
#      and the dates are not clean: of 117,453 DAT_EMBARGO values eight are impossible (1667,
#      1987-1988, 2063, 2080, 2090, 2925), and the file is not sorted, so no partial read
#      gives the first or the last year. resolve_deter.R and resolve_aneel.R do derive a window
#      from their data; the cost here (a 206 MB download for a number nobody reads) is what
#      differs. If a time_period is ever added, read DAT_EMBARGO's years, between IBAMA's
#      creation (1989) and the year of ULTIMA_ATUALIZACAO_RELATORIO, from the whole file.
#
#   5. WHAT THIS DOES NOT CHECK: the whole file (a column that is clean for 460 terms and not
#      for the 117,453 -- the loader reads the whole table as text and is tolerant of
#      blanks), the encoding beyond "decodes as UTF-8", the share of terms with a polygon,
#      or the 40 terms whose COD_MUNICIPIO is not an IBGE code (the loader leaves their
#      municipality_code NA).
#
# collected_fines and distributed_fines (per-state CSVs on dadosabertos.ibama.gov.br) have
# resolver blank in the manifest and are not touched; build_manifest.R only hands this
# resolver the rows tagged "ibama".
#
# Naming: build_manifest.R registers EVERY top-level binding called resolve_* (or watch_*) as a
# resolver, so everything else in this file is ibama_* or IBAMA_*.

# The first IBAMA_SAMPLE_BYTES of the file are read with a Range request. The curl handle also
# refuses a response that announces more than IBAMA_MAX_SAMPLE_BYTES, so a server that ignores
# Range and starts to send the 206 MB is cut off instead of downloaded.
IBAMA_SAMPLE_BYTES <- 3000000L
IBAMA_MAX_SAMPLE_BYTES <- 10000000

# The columns R/ibama.R cannot work without: a copy of ibama_embargo_required there.
IBAMA_EMBARGO_REQUIRED_COLUMNS <- c(
  "COD_MUNICIPIO", "MUNICIPIO", "UF", "GEOM_AREA_EMBARGADA", "DAT_EMBARGO", "QTD_AREA_EMBARGADA"
)

# The 51 columns of the file on 2026-11-28, in IBAMA's order (the data dictionary lists the same
# 51). Anything else in the header is new.
IBAMA_EMBARGO_KNOWN_COLUMNS <- c(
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

# The timestamps R/ibama.R splits into a date and a time (the five of ibama_embargo_timestamps
# there) and parses (ULTIMA_ATUALIZACAO_RELATORIO).
IBAMA_EMBARGO_TIMESTAMP_COLUMNS <- c(
  "DAT_EMBARGO", "DAT_IMPRESSAO", "DAT_ULT_ALTER_GEOM", "DAT_DESEMBARGO", "DAT_ULT_ALTERACAO",
  "ULTIMA_ATUALIZACAO_RELATORIO"
)

IBAMA_TIMESTAMP_PATTERN <- "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$"

# Lowest share of the sample's COD_MUNICIPIO that must be 7 digits: 117,451 of 117,453 are today.
IBAMA_MIN_CODE_SHARE <- 0.95

# A short, single-line excerpt of a response body (an error page's own words), or "".
ibama_snippet <- function(content, n = 120) {
  if (length(content) == 0) {
    return("")
  }
  txt <- tryCatch(rawToChar(content[seq_len(min(length(content), 4 * n))]), error = function(e) "")
  txt <- gsub("<[^>]*>", " ", txt)
  txt <- gsub("[[:space:]]+", " ", trimws(iconv(txt, "UTF-8", "UTF-8", sub = "")))
  substr(txt, 1, n)
}

# Reads the first IBAMA_SAMPLE_BYTES of `url`. Returns list(problem = character(0), text, total_bytes,
# last_modified) or list(problem = "<reason>"). Never throws.
ibama_fetch_sample <- function(url) {
  fail <- function(msg) list(problem = msg)
  h <- curl::new_handle(
    followlocation = TRUE, timeout = 180,
    range = sprintf("0-%d", IBAMA_SAMPLE_BYTES - 1L), maxfilesize = IBAMA_MAX_SAMPLE_BYTES
  )
  resp <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
  if (inherits(resp, "error")) {
    msg <- conditionMessage(resp)
    hint <- if (grepl("size", msg, ignore.case = TRUE) && grepl("exceed", msg, ignore.case = TRUE)) {
      " (the server answered a Range request with the whole file: it no longer supports ranges)"
    } else {
      ""
    }
    return(fail(sprintf("request failed for %s: %s%s", url, msg, hint)))
  }
  if (!resp$status_code %in% c(200L, 206L)) {
    snippet <- ibama_snippet(resp$content)
    return(fail(sprintf(
      "HTTP %d for %s%s", resp$status_code, url, if (nzchar(snippet)) paste0("; the body starts with: ", snippet) else ""
    )))
  }

  headers <- tryCatch(curl::parse_headers_list(resp$headers), error = function(e) list())
  names(headers) <- tolower(names(headers))
  total <- NA_real_
  if (resp$status_code == 206L && !is.null(headers[["content-range"]])) {
    total <- suppressWarnings(as.numeric(sub("^.*/", "", headers[["content-range"]])))
  } else if (resp$status_code == 200L) {
    total <- length(resp$content)
  }
  if (is.na(total)) {
    return(fail(sprintf("HTTP %d for %s, but no way to tell the size of the file (no Content-Range)", resp$status_code, url)))
  }

  text <- tryCatch(rawToChar(resp$content), error = function(e) NA_character_)
  if (is.na(text)) {
    return(fail(sprintf("the response from %s is not text (it holds a NUL byte)", url)))
  }
  Encoding(text) <- "UTF-8"
  # a Range cut can end inside a multi-byte character: drop what does not decode
  text <- iconv(text, "UTF-8", "UTF-8", sub = "")
  text <- sub("^﻿", "", text)

  list(
    problem = character(0), text = text, total_bytes = total,
    last_modified = if (is.null(headers[["last-modified"]])) NA_character_ else headers[["last-modified"]]
  )
}

# Pure: what is wrong with the sample of the CSV, and what is worth a note. The last line of the
# sample is cut short by the Range, and is dropped (fread() would discard it too, with a warning;
# done here so as not to depend on that). Returns
# list(problem = character(0), notes = character(0), n_rows, geometry_type) or list(problem = "<reason>").
ibama_check_sample <- function(text, total_bytes) {
  fail <- function(msg) list(problem = msg)

  if (grepl("^[[:space:]]*<", text)) {
    return(fail(sprintf("the response is not a CSV; it starts with: %s", substr(gsub("[[:space:]]+", " ", text), 1, 120))))
  }
  if (total_bytes <= IBAMA_SAMPLE_BYTES) {
    return(fail(sprintf(
      "the file is only %s bytes, not bigger than the %s-byte sample: not the national table",
      format(total_bytes, big.mark = ",", scientific = FALSE), format(IBAMA_SAMPLE_BYTES, big.mark = ",")
    )))
  }
  if (!grepl("\n", text, fixed = TRUE)) {
    return(fail(sprintf("no complete line in the first %s bytes", format(IBAMA_SAMPLE_BYTES, big.mark = ","))))
  }
  text <- sub("\n[^\n]*$", "", text)
  header_line <- sub("\n.*$", "", text)
  if (!grepl(";", header_line, fixed = TRUE)) {
    return(fail(sprintf(
      "the header line has no ';' -- the delimiter is probably no longer ';' (it starts with: %s)", substr(header_line, 1, 80)
    )))
  }

  d <- tryCatch(
    suppressWarnings(data.table::fread(
      text = text, sep = ";", encoding = "UTF-8", colClasses = "character", na.strings = NULL, showProgress = FALSE
    )),
    error = function(e) e
  )
  if (inherits(d, "error")) {
    return(fail(sprintf("the sample does not read as a ';'-delimited CSV: %s", conditionMessage(d))))
  }

  lacking <- setdiff(IBAMA_EMBARGO_REQUIRED_COLUMNS, names(d))
  if (length(lacking) > 0) {
    return(fail(sprintf(
      "the header has no column %s, which load_ibama() needs (it has: %s)",
      paste(lacking, collapse = ", "), paste(names(d), collapse = ", ")
    )))
  }
  if (nrow(d) == 0) {
    return(fail("the sample has a header and no row"))
  }

  for (col in intersect(IBAMA_EMBARGO_TIMESTAMP_COLUMNS, names(d))) {
    v <- d[[col]][nzchar(d[[col]])]
    bad <- v[!grepl(IBAMA_TIMESTAMP_PATTERN, v)]
    if (length(bad) > 0) {
      return(fail(sprintf(
        "%d of %d values of %s are not 'YYYY-MM-DD HH:MM:SS' (e.g. '%s'); load_ibama() would stop or return NA dates",
        length(bad), length(v), col, bad[1]
      )))
    }
  }

  codes <- d$COD_MUNICIPIO[nzchar(d$COD_MUNICIPIO)]
  share <- if (length(codes) == 0) 0 else mean(grepl("^[0-9]{7}$", codes))
  if (share < IBAMA_MIN_CODE_SHARE) {
    return(fail(sprintf(
      "only %.0f%% of the sample's COD_MUNICIPIO are 7-digit codes (e.g. '%s'); load_ibama() joins on IBGE's code",
      100 * share, if (length(codes)) codes[1] else ""
    )))
  }

  wkt <- d$GEOM_AREA_EMBARGADA[nzchar(d$GEOM_AREA_EMBARGADA)]
  if (length(wkt) == 0) {
    return(fail(sprintf("none of the %d terms in the sample has a geometry (GEOM_AREA_EMBARGADA is blank)", nrow(d))))
  }
  geom <- tryCatch(sf::st_as_sfc(wkt[1], crs = 4674), error = function(e) e)
  if (inherits(geom, "error")) {
    return(fail(sprintf("GEOM_AREA_EMBARGADA is not WKT that sf can read (%s): '%s'", conditionMessage(geom), substr(wkt[1], 1, 80))))
  }
  type <- as.character(sf::st_geometry_type(geom))
  if (!type %in% c("POLYGON", "MULTIPOLYGON")) {
    return(fail(sprintf("GEOM_AREA_EMBARGADA holds a %s, not a POLYGON or MULTIPOLYGON", type)))
  }
  bb <- as.numeric(sf::st_bbox(geom))
  if (bb[1] < -75 || bb[3] > -30 || bb[2] < -35 || bb[4] > 6) {
    return(fail(sprintf(
      "the first geometry's coordinates (x %.5f to %.5f, y %.5f to %.5f) are not degrees inside Brazil: the projection may have changed",
      bb[1], bb[3], bb[2], bb[4]
    )))
  }

  notes <- character(0)
  added <- setdiff(names(d), IBAMA_EMBARGO_KNOWN_COLUMNS)
  if (length(added) > 0) {
    notes <- c(notes, sprintf(
      "IBAMA added column(s) %s: load_ibama() returns them under their lowercase names; map them in R/ibama.R (ibama_embargo_renames) and add them to IBAMA_EMBARGO_KNOWN_COLUMNS if they matter",
      paste(added, collapse = ", ")
    ))
  }
  dropped <- setdiff(IBAMA_EMBARGO_KNOWN_COLUMNS, names(d))
  if (length(dropped) > 0) {
    notes <- c(notes, sprintf("IBAMA no longer has column(s) %s: load_ibama() leaves them out of its output", paste(dropped, collapse = ", ")))
  }

  list(problem = character(0), notes = notes, n_rows = nrow(d), geometry_type = type)
}

resolve_ibama <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0) {
    stop(
      "resolve_ibama(): no manifest rows tagged resolver == 'ibama' -- ",
      "cannot tell which url to verify. Check the resolver column."
    )
  }
  if (!requireNamespace("curl", quietly = TRUE) || !requireNamespace("data.table", quietly = TRUE) ||
      !requireNamespace("sf", quietly = TRUE)) {
    stop("resolve_ibama() needs the 'curl', 'data.table' and 'sf' packages.")
  }
  unknown <- setdiff(rows$dataset, "embargoed_areas")
  if (length(unknown) > 0) {
    stop(
      "resolve_ibama(): this resolver only knows how to verify embargoed_areas; the manifest tags ",
      paste(unknown, collapse = ", "), " with resolver == 'ibama' too. ",
      "(collected_fines and distributed_fines are per-state CSVs, read by a different shape of code.)"
    )
  }
  if (any(is.na(rows$url) | rows$url == "")) {
    stop("resolve_ibama(): every row needs a url to verify -- this resolver doesn't invent one.")
  }

  n <- nrow(rows)
  problems <- rep(NA_character_, n)
  notes <- vector("list", n)
  for (i in seq_len(n)) {
    got <- ibama_fetch_sample(rows$url[i])
    if (length(got$problem) > 0) {
      problems[i] <- got$problem
      next
    }
    res <- ibama_check_sample(got$text, got$total_bytes)
    if (length(res$problem) > 0) {
      problems[i] <- sprintf("%s: %s", rows$url[i], res$problem)
      next
    }
    notes[[i]] <- res$notes
    message(
      "resolve_ibama(): ", rows$dataset[i], " ok -- ", format(got$total_bytes, big.mark = ",", scientific = FALSE),
      " bytes, last modified ", got$last_modified, "; ", res$n_rows, " terms in the first ",
      format(IBAMA_SAMPLE_BYTES, big.mark = ","), " bytes, geometry ", res$geometry_type
    )
  }

  failed <- !is.na(problems)
  note_lines <- unlist(lapply(seq_len(n), function(i) {
    if (length(notes[[i]]) == 0) character(0) else sprintf("ibama/%s: %s", rows$dataset[i], notes[[i]])
  }))
  failure_lines <- c(sprintf("ibama/%s: %s", rows$dataset[failed], problems[failed]), note_lines)

  if (all(failed)) {
    stop(
      "resolve_ibama(): all ", n, " row(s) failed verification. Reasons:\n- ",
      paste(failure_lines, collapse = "\n- ")
    )
  }

  # Only verified rows come back, with the url as it is (nothing is derived) and no
  # available_time (see point 4 of the header: the row is in AVAILABLE_TIME_EXEMPT).
  ok <- !failed
  out <- tibble::tibble(
    survey = "ibama", dataset = rows$dataset[ok],
    geo_level = rows$geo_level[ok], year = rows$year[ok],
    url = rows$url[ok], resolver = "ibama"
  )
  if (length(failure_lines) > 0) {
    attr(out, "partial_failures") <- failure_lines
  }
  out
}
