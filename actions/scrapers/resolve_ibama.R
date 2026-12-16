# actions/scrapers/resolve_ibama.R
#
# This resolver owns the three manifest rows tagged "ibama": embargoed_areas (points 1-5 below),
# and collected_fines and distributed_fines (the section after point 5).
#
# IBAMA's embargoed areas are read from IBAMA's open-data table of embargo terms, one static CSV
# on Azure Blob Storage:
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
# COLLECTED_FINES AND DISTRIBUTED_FINES (onto this resolver 2026-11-30; moved to the national zips
# 2026-12-02) are the other two rows tagged "ibama". build_manifest.R hands this one function every
# row tagged "ibama" (it registers one resolver per source), so it dispatches on the dataset.
#
#   6. THE SOURCE. IBAMA publishes each as one zip on the same Azure Blob Storage as the embargo
#      table (.../dados-abertos/dados/):
#        ARRECADACAO_DE_MULTAS_AMBIENTAIS_POR_BENS_TUTELADOS/
#          arrecadacao_de_multas_ambientais_por_bens_tutelados_csv.zip      (28 MB, 393 MB unzipped)
#        MULTAS_AMBIENTAIS_DISTRIBUIDAS_POR_BENS_TUTELADOS/
#          multas_ambientais_distribuidas_por_bens_tutelados_csv.zip        (25 MB, 150 MB unzipped)
#      linked from the portal pages that are the rows' docs_url (JSON and XML zips too). Each holds
#      27 CSVs, one per state, named as the row's archive_file with `$state$` replaced by the state.
#      VERIFIED LIVE 2026-12-02: both zips Last-Modified that day (09:08-09:09 GMT; the CSVs stamped
#      06:06 that morning); UTF-8 with a BOM, ";"-delimited, LF line ends, 18 columns
#      (collected_fines, 1,593,645 rows) and 13 (distributed_fines, 726,382 rows), the same header
#      in all 27 files; every date dd/mm/yyyy and the last column a dd/mm/yyyy HH:MM stamp; all 5.5
#      million money values Brazilian numbers ("1.185.000", "15.002,7"); UF the state of the file in
#      every row; no municipality code (names in capitals, without accents). Read in a session whose
#      text encoding is not UTF-8, fread() returned the accented names garbled (4,107 of the 18,000
#      names of Acre's collected fines, 2026-11-30), so R/ibama.R tells it the files are UTF-8.
#
#   7. WHY NOT THE PER-STATE FILES (read until 2026-12-02,
#      dadosabertos.ibama.gov.br/dados/SICAFI/$state$/...): IBAMA stopped updating them on
#      2026-04-20 and no longer links them; collected_fines' Valor do Auto was written there with a
#      decimal point ("5588.04"), which load_ibama() read as 558804 (10 or 100 times too big: 1.5%
#      of Acre's autos, 14% of Roraima's); and distributed_fines' money was rounded to one decimal.
#
#   8. HOW A ZIP IS VERIFIED WITHOUT DOWNLOADING IT. A zip's catalogue is at its END, so reading its
#      first bytes, as for the embargo table, would show nothing. zip_remote_listing.R (the helper
#      PRODES and BACI use, sourced before this file) reads the catalogue with ranged requests and
#      can extract ONE entry the same way. The Azure storage honours explicit ranges, not suffix
#      ones ("bytes=-N" gets the whole file), and that helper asks for explicit ones. Per dataset:
#      a HEAD (the helper does one of its own), the catalogue (a few KB), and the smallest state's
#      CSV (160 to 190 KB compressed), every row of which is checked -- some 0.4 MB for the two
#      datasets, against 53 MB for the two zips.
#
#   9. WHAT IS CHECKED: the catalogue has a CSV for each of the 27 states, none implausibly small
#      (IBAMA_FINES_MIN_ENTRY_BYTES: a header-only or truncated file); a file that is none of them
#      is a note. In the smallest state's CSV: the columns load_ibama() uses by name
#      (IBAMA_FINES_REQUIRED_COLUMNS, a copy of ibama_fines_required that a test holds equal) -- a
#      missing one FAILS the row, one added or dropped against what the dataset has today is a note;
#      the dates and the stamp; the money columns as Brazilian numbers (load_ibama() reads them as
#      text and drops the dots, so a decimal point would be read 10 or 100 times too big, as in the
#      per-state files); and UF being the state of the file in 90% of the rows. The 27 CSVs come
#      from one generator (one header, one format in all of them, checked on every row of both zips
#      on 2026-12-02), so one state's content stands for them; the catalogue covers the others'
#      presence and size.
#
#  10. FRESHNESS. A zip whose Last-Modified is more than IBAMA_FINES_STALE_DAYS (90) old is a NOTE:
#      the per-state files went stale unnoticed for seven months. The portal states no update
#      frequency for these two datasets; both zips were regenerated on each day they were checked
#      (2026-11-30 and 2026-12-02), and 90 days is slack on purpose.
#
#  11. available_time IS NOT REFRESHED (manifest_validate.R's AVAILABLE_TIME_EXEMPT lists the two
#      rows), and the reason is not the one of point 4. These fines HAVE years (Data Auto, from as
#      early as 1977 to 2026), so the exemption's usual ground, "no years", does not hold; what
#      holds is that the span cannot be derived honestly. load_ibama() has no time_period, so the
#      cell would only inform, and what it would say is a guess. MEASURED 2026-12-15, the year of
#      Data Auto in the 27 CSVs of each zip:
#        - the END is easy: 2026 in both (the year of the zip's last fines);
#        - the START has no edge. The fines thin out going back, unevenly (collected_fines: 707 in
#          1990, 143 in 1988, 25 in 1984, 4 in 1981; distributed_fines: 2,755 in 1988, 297 in 1982,
#          15 in 1980, 2 in 1977), with typing errors among them (years 997 and 1195, in
#          distributed_fines) and nothing that tells a real 1981 from a mistyped one. A floor would
#          be a number picked by hand, and IBAMA's creation (1989, point 4) is not one: 2,755 fines
#          of distributed_fines alone are dated 1988, not obviously typing errors;
#        - the one CSV this resolver reads is no stand-in for the zip: the smallest state's (SE, in
#          both) starts in 1991 in collected_fines and 1985 in distributed_fines, against 1981 and
#          1977 for the whole zip.
#      Deriving it properly reads both zips whole every run (53 MB, 540 MB unzipped, 35 s to parse
#      here, against the 0.4 MB of point 8) AND still needs that floor, written down as a rule: the
#      first year with at least N fines, say, up to the year of the zip's Last-Modified. Cost alone
#      would not justify leaving the cell blank; a number nobody can defend does. If a time_period is
#      ever added, or the cell is wanted, that is the work to do, here, with the rule in this point.
#
#  12. WHAT THIS DOES NOT CHECK: the content of the other 26 states' CSVs, or their checksums, or the
#      join (a municipality IBAMA spells differently, which leaves its code NA: 250 of 1.59 million
#      and 221 of 726 thousand rows, "Municipio Provisorio" in DF and "Roraima" in RR).
#
#  13. NOTES ARE NOT FAILURES. Points 3, 9 and 10 say "a NOTE" for a column added or dropped, a file
#      in the zip that is no state's, a zip not updated for 90 days: the row is verified and
#      handed back, and the note says what a person should look at. Notes leave through the
#      "notes" attribute of the result and a message() each, never through "partial_failures",
#      which build_manifest.R counts as a failure (exit code 11 or 30, and an issue every Monday
#      for as long as the zip stays old). build_manifest.R prints the attribute in the step summary,
#      the JSON report and the PR body of a run that opens one; an unrecognised attribute is
#      ignored, so on a build_manifest.R without that, the note is in the log only. Only a real
#      problem (a missing column, a state without a file, a failed request) is a partial failure.
#      resolve_pevs.R and resolve_ppm.R send theirs as partial failures ("a note is reported like a
#      failure (exit 11, an issue) but does not hold back the row's refresh"), because theirs ask
#      for a follow-up in the repository; IBAMA's only inform, so this one differs on purpose.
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

# ---- collected_fines and distributed_fines: what is checked in each zip ----------------

# The 27 states load_ibama(states = "all") asks for, in its order: a copy of ibama_states in
# R/ibama.R. (Accented names below are written with unicode escapes, so that the file is ASCII.)
IBAMA_STATES <- c(
  "RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN",
  "PB", "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC",
  "RS", "MS", "MT", "GO", "DF"
)

# A state's CSV smaller than this (uncompressed) is not its table: the smallest is 1 MB today.
IBAMA_FINES_MIN_ENTRY_BYTES <- 10000

# The columns R/ibama.R uses by name for the fines: a copy of ibama_fines_required there (which
# is janitor::clean_names() of these), as IBAMA writes them.
IBAMA_FINES_REQUIRED_COLUMNS <- c(
  "Munic\u00edpio", "UF", "Data Auto", "Tipo Auto", "Valor do Auto",
  "\u00daltima Atualiza\u00e7\u00e3o Relat\u00f3rio"
)

# The columns of each dataset's files on 2026-12-02 (the same in all 27 states). Anything else in
# a header is new; anything missing from it is gone.
IBAMA_FINES_KNOWN_COLUMNS <- list(
  collected_fines = c(
    "N\u00ba AI", "Nome ou Raz\u00e3o Social", "CPF/CNPJ", "UF", "Munic\u00edpio", "Status D\u00e9bito",
    "Tipo Auto", "Tipo Infra\u00e7\u00e3o", "Enquadramento Legal", "Data Auto", "Valor do Auto", "Moeda",
    "Parcela", "Quantidade de Parcelas", "Valor (Base) da Parcela", "Valor Pago", "Data Pagamento",
    "\u00daltima Atualiza\u00e7\u00e3o Relat\u00f3rio"
  ),
  distributed_fines = c(
    "N\u00ba AI", "Data Auto", "Nome ou Raz\u00e3o Social", "CPF/CNPJ", "UF", "Munic\u00edpio", "Tipo Auto",
    "Tipo Infra\u00e7\u00e3o", "Enquadramento Legal", "Valor do Auto", "Moeda", "Situa\u00e7\u00e3o D\u00e9bito",
    "\u00daltima Atualiza\u00e7\u00e3o Relat\u00f3rio"
  )
)

# The dates the loader parses with "%d/%m/%Y" (Data Pagamento is collected_fines' only), and the
# stamp it parses with "%d/%m/%Y %H:%M".
IBAMA_FINES_DATE_COLUMNS <- c("Data Auto", "Data Pagamento")
IBAMA_FINES_STAMP_COLUMN <- "\u00daltima Atualiza\u00e7\u00e3o Relat\u00f3rio"
IBAMA_FINES_DATE_PATTERN <- "^[0-9]{2}/[0-9]{2}/[0-9]{4}$"
IBAMA_FINES_STAMP_PATTERN <- "^[0-9]{2}/[0-9]{2}/[0-9]{4} [0-9]{2}:[0-9]{2}$"

# Brazilian money, as in the Valor* columns: "65.000", "15.002,7", "6" (dots every three digits,
# an optional decimal comma). A point followed by anything but three digits ("1234.56", "12.5")
# is a dot-decimal number, which the loader's gsub("[.]", "") would make 123456 and 125.
IBAMA_FINES_MONEY_PATTERN <- "^-?[0-9]{1,3}(\\.[0-9]{3})*(,[0-9]+)?$|^-?[0-9]+(,[0-9]+)?$"

# Lowest share of a state's rows whose UF is that state (100% today, in 2.3 million rows).
IBAMA_FINES_MIN_UF_SHARE <- 0.9

# A zip last modified more than this many days ago is a NOTE (header, point 10).
IBAMA_FINES_STALE_DAYS <- 90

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
  text <- sub("^\ufeff", "", text)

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

# Pure: what is wrong with one state's CSV (the whole text of its entry in the zip), and what is
# worth a note (a column added or dropped). Returns list(problem = character(0), notes, n_rows) or
# list(problem = "<reason>").
ibama_check_fines_csv <- function(text, dataset, state) {
  fail <- function(msg) list(problem = msg)

  text <- sub("^\ufeff", "", text)
  header_line <- sub("\r?\n.*$", "", text)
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
    return(fail(sprintf("it does not read as a ';'-delimited CSV: %s", conditionMessage(d))))
  }

  lacking <- setdiff(IBAMA_FINES_REQUIRED_COLUMNS, names(d))
  if (length(lacking) > 0) {
    return(fail(sprintf(
      "the header has no column %s, which load_ibama() needs (it has: %s)",
      paste(lacking, collapse = ", "), paste(names(d), collapse = ", ")
    )))
  }
  if (nrow(d) == 0) {
    return(fail("it has a header and no row"))
  }

  bad_format <- function(col, pattern, shape) {
    v <- d[[col]][nzchar(d[[col]])]
    bad <- v[!grepl(pattern, v)]
    if (length(bad) == 0) {
      return(character(0))
    }
    sprintf("%d of %d values of %s are not %s (e.g. '%s')", length(bad), length(v), col, shape, bad[1])
  }
  problems <- c(
    unlist(lapply(intersect(IBAMA_FINES_DATE_COLUMNS, names(d)), function(col) bad_format(col, IBAMA_FINES_DATE_PATTERN, "dd/mm/yyyy"))),
    bad_format(IBAMA_FINES_STAMP_COLUMN, IBAMA_FINES_STAMP_PATTERN, "dd/mm/yyyy HH:MM"),
    unlist(lapply(grep("^Valor", names(d), value = TRUE), function(col) bad_format(col, IBAMA_FINES_MONEY_PATTERN, "Brazilian numbers like 1.185.000 or 15.002,7")))
  )
  if (length(problems) > 0) {
    return(fail(paste0(problems[1], "; load_ibama() would stop or return NA or wrong values")))
  }

  uf_share <- mean(d$UF == state)
  if (uf_share < IBAMA_FINES_MIN_UF_SHARE) {
    return(fail(sprintf(
      "only %.0f%% of its UF are '%s' (e.g. '%s'): this may be another state's file", 100 * uf_share, state, d$UF[d$UF != state][1]
    )))
  }

  notes <- character(0)
  known <- IBAMA_FINES_KNOWN_COLUMNS[[dataset]]
  added <- setdiff(names(d), known)
  if (length(added) > 0) {
    notes <- c(notes, sprintf(
      "IBAMA added column(s) %s to the %s files: load_ibama() returns them under their clean_names() names; add them to IBAMA_FINES_KNOWN_COLUMNS (and to the renames in R/ibama.R if they matter)",
      paste(added, collapse = ", "), dataset
    ))
  }
  dropped <- setdiff(known, names(d))
  if (length(dropped) > 0) {
    notes <- c(notes, sprintf("IBAMA no longer has column(s) %s in the %s files: load_ibama() leaves them out of its output", paste(dropped, collapse = ", "), dataset))
  }

  list(problem = character(0), notes = notes, n_rows = nrow(d))
}

# Verifies one fines dataset's zip without downloading it (header, point 8): its age, its list of
# files, and the smallest state's CSV. `archive_file` is the manifest's name of a state's CSV, with
# `$state$` for the state. Returns list(problem = character(0), notes, zip_bytes, files,
# last_modified, checked, n_rows) or list(problem = "<reason>"). `now` is when the age is measured (a
# parameter so that a test can say).
ibama_verify_fines_zip <- function(dataset, url, archive_file, now = Sys.time()) {
  fail <- function(msg) list(problem = msg)
  if (is.na(archive_file) || !grepl("$state$", archive_file, fixed = TRUE)) {
    return(fail(sprintf("the manifest's archive_file '%s' has no $state$ placeholder to name the states' files with", archive_file)))
  }

  # the zip's size and age: a HEAD (zip_remote_entries() does its own, but keeps the headers)
  head <- tryCatch(
    curl::curl_fetch_memory(url, handle = curl::new_handle(nobody = TRUE, followlocation = TRUE, timeout = 60)),
    error = function(e) e
  )
  if (inherits(head, "error")) {
    return(fail(sprintf("request failed for %s: %s", url, conditionMessage(head))))
  }
  if (head$status_code != 200) {
    return(fail(sprintf("HTTP %d for %s", head$status_code, url)))
  }
  headers <- tryCatch(curl::parse_headers_list(head$headers), error = function(e) list())
  names(headers) <- tolower(names(headers))

  entries <- tryCatch(zip_remote_entries(url, timeout_s = 60), error = function(e) e)
  if (inherits(entries, "error")) {
    return(fail(sprintf("could not read the list of files of the zip at %s: %s", url, conditionMessage(entries))))
  }

  expected <- vapply(IBAMA_STATES, function(state) sub("$state$", state, archive_file, fixed = TRUE), "")
  absent <- IBAMA_STATES[!expected %in% names(entries)]
  if (length(absent) > 0) {
    return(fail(sprintf(
      "the zip has no file for %d of the %d states (%s), named as %s; it has %d file(s), such as %s",
      length(absent), length(IBAMA_STATES), paste(absent, collapse = ", "), archive_file, length(entries),
      paste(utils::head(names(entries), 3), collapse = ", ")
    )))
  }
  sizes <- vapply(expected, function(file) as.numeric(entries[[file]]$uncomp_size), 1)
  small <- IBAMA_STATES[sizes < IBAMA_FINES_MIN_ENTRY_BYTES]
  if (length(small) > 0) {
    return(fail(sprintf(
      "the file of %s in the zip is %s bytes, less than %s: not a state's table",
      paste(small, collapse = ", "), paste(format(sizes[small], big.mark = ","), collapse = ", "),
      format(IBAMA_FINES_MIN_ENTRY_BYTES, big.mark = ",", scientific = FALSE)
    )))
  }

  notes <- character(0)
  extra <- setdiff(names(entries), expected)
  if (length(extra) > 0) {
    notes <- c(notes, sprintf("the %s zip also holds %s, which load_ibama() does not read", dataset, paste(utils::head(extra, 5), collapse = ", ")))
  }

  compressed <- vapply(expected, function(file) as.numeric(entries[[file]]$comp_size), 1)
  i <- which.min(compressed)
  file <- expected[[i]]
  bytes <- tryCatch(zip_remote_extract_entry(url, entries[[file]], timeout_s = 120), error = function(e) e)
  if (inherits(bytes, "error")) {
    return(fail(sprintf("could not extract %s from the zip at %s: %s", file, url, conditionMessage(bytes))))
  }
  text <- tryCatch(rawToChar(bytes), error = function(e) NA_character_)
  if (is.na(text)) {
    return(fail(sprintf("%s in the zip is not text (it holds a NUL byte)", file)))
  }
  Encoding(text) <- "UTF-8"
  res <- ibama_check_fines_csv(text, dataset, names(expected)[i])
  if (length(res$problem) > 0) {
    return(fail(sprintf("%s (in the zip): %s", file, res$problem)))
  }
  notes <- c(notes, res$notes)

  modified <- if (is.null(headers[["last-modified"]])) as.POSIXct(NA) else curl::parse_date(headers[["last-modified"]])
  if (!is.na(modified)) {
    age <- as.numeric(difftime(now, modified, units = "days"))
    if (age > IBAMA_FINES_STALE_DAYS) {
      notes <- c(notes, sprintf(
        "the %s zip was last modified on %s, %.0f days ago (over %d): IBAMA may have stopped updating it -- see docs_url for what its portal lists now",
        dataset, format(modified, "%Y-%m-%d", tz = "UTC"), age, IBAMA_FINES_STALE_DAYS
      ))
    }
  }

  list(
    problem = character(0), notes = notes,
    zip_bytes = if (is.null(headers[["content-length"]])) NA_real_ else as.numeric(headers[["content-length"]]),
    files = length(expected), last_modified = modified, checked = file, n_rows = res$n_rows
  )
}

resolve_ibama <- function(rows, now = Sys.time()) {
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
  unknown <- setdiff(rows$dataset, c("embargoed_areas", "collected_fines", "distributed_fines"))
  if (length(unknown) > 0) {
    stop(
      "resolve_ibama(): this resolver only knows how to verify embargoed_areas, collected_fines and ",
      "distributed_fines; the manifest tags ", paste(unknown, collapse = ", "), " with resolver == 'ibama' too."
    )
  }
  if (any(is.na(rows$url) | rows$url == "")) {
    stop("resolve_ibama(): every row needs a url to verify -- this resolver doesn't invent one.")
  }

  n <- nrow(rows)
  problems <- rep(NA_character_, n)
  notes <- vector("list", n)
  for (i in seq_len(n)) {
    if (rows$dataset[i] %in% c("collected_fines", "distributed_fines")) {
      # one national zip: its list of files and one state's CSV (header, points 6-10)
      ver <- ibama_verify_fines_zip(rows$dataset[i], rows$url[i], rows$archive_file[i], now = now)
      if (length(ver$problem) > 0) {
        problems[i] <- ver$problem
        next
      }
      notes[[i]] <- ver$notes
      message(
        "resolve_ibama(): ", rows$dataset[i], " ok -- a zip of ", format(ver$zip_bytes, big.mark = ",", scientific = FALSE),
        " bytes, modified ", if (is.na(ver$last_modified)) "(no readable Last-Modified)" else format(ver$last_modified, "%Y-%m-%d", tz = "UTC"),
        "; ", ver$files, " state files, ", ver$checked, " checked (", format(ver$n_rows, big.mark = ","), " rows)"
      )
      next
    }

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

  # A row that failed stops at its problem, so the notes come only from rows that were verified.
  # They are kept apart from the failures (header, point 13): build_manifest.R turns a
  # partial_failures attribute into an exit code and an issue, and a note is neither.
  failed <- !is.na(problems)
  failure_lines <- sprintf("ibama/%s: %s", rows$dataset[failed], problems[failed])
  note_lines <- as.character(unlist(lapply(seq_len(n), function(i) {
    if (length(notes[[i]]) == 0) character(0) else sprintf("ibama/%s: %s", rows$dataset[i], notes[[i]])
  })))

  if (all(failed)) {
    stop(
      "resolve_ibama(): all ", n, " row(s) failed verification. Reasons:\n- ",
      paste(failure_lines, collapse = "\n- ")
    )
  }
  for (line in note_lines) {
    message("resolve_ibama(): note (not a failure) -- ", line)
  }

  # Only verified rows come back, with the url as it is (nothing is derived) and no
  # available_time (see points 4 and 11 of the header: the rows are in AVAILABLE_TIME_EXEMPT).
  ok <- !failed
  out <- tibble::tibble(
    survey = "ibama", dataset = rows$dataset[ok],
    geo_level = rows$geo_level[ok], year = rows$year[ok],
    url = rows$url[ok], resolver = "ibama"
  )
  if (length(failure_lines) > 0) {
    attr(out, "partial_failures") <- failure_lines
  }
  if (length(note_lines) > 0) {
    attr(out, "notes") <- note_lines
  }
  out
}
