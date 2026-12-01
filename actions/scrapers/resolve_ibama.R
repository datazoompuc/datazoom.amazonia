# actions/scrapers/resolve_ibama.R
#
# This resolver owns the three manifest rows tagged "ibama": embargoed_areas (points 1-5 below),
# and, since 2026-11-30, collected_fines and distributed_fines (the section after point 5).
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
# COLLECTED_FINES AND DISTRIBUTED_FINES (added 2026-11-30) are the other two rows tagged "ibama".
# Their urls are `$state$` templates, one CSV per state, which load_ibama(states = "all") reads
# one by one:
#   https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Arrecadacao/arrecadacaobenstutelados.csv
#   https://dadosabertos.ibama.gov.br/dados/SICAFI/$state$/Quantidade/multasDistribuidasBensTutelados.csv
# build_manifest.R hands this one function every row tagged "ibama" (it registers one resolver
# per source), so it dispatches on the dataset. VERIFIED LIVE (2026-11-30):
#
#   6. THE FILES. All 54 (27 states x 2) answer HTTP 200, through Cloudflare, and honour a Range
#      request (206; 64 KB of the 57.7 MB file of Minas Gerais in 0.1 s). collected_fines is
#      389 MB in all (2.6 MB for Sergipe to 57.7 MB for Minas Gerais), 1,592,676 rows;
#      distributed_fines 148 MB (1.0 to 21.7 MB), 726,228 rows. Format: ";"-delimited, UTF-8,
#      no BOM, CRLF; 18 columns (collected_fines) and 13 (distributed_fines), the SAME header in
#      all 27 states of each. Dates are dd/mm/yyyy, the last column a dd/mm/yyyy HH:MM stamp.
#      Money is a Brazilian number ("1.185.000", "15.002,7": dots for thousands, an optional
#      comma for the decimals), which the loader reads by dropping the dots and turning the
#      comma into a point -- EXCEPT collected_fines' Valor do Auto, which these files write with a
#      decimal POINT ("500.0", "5588.04": all rows, in the four states compared), next to a
#      Valor (Base) da Parcela that says "5588,04" for the same auto (point 9). UF equals the
#      state of the file in every row. THERE IS NO
#      MUNICIPALITY CODE: only the name (capitals, no accents: not one of 2.3 million rows has a
#      non-ASCII character), so the join stays on names, and with the loader's 41 spelling
#      fixes 250 and 221 rows (0.016% and 0.030%: "Municipio Provisorio" in DF, and "Roraima" in
#      RR) are left without a code. A candidate for a later task, not done here.
#
#   7. EVERY STATE IS VERIFIED, NOT A SAMPLE. One request of IBAMA_FINES_SAMPLE_BYTES (64 KB) per
#      file, 54 in all: 3.5 MB and about 6 s, so there is nothing to save by sampling, and a
#      sample would miss what matters: load_ibama(states = "all") reads every state, so one dead
#      or reformatted file breaks the default call (the Cloudflare front, or the file server, may
#      also answer one state differently from the others).
#
#   8. WHAT IS CHECKED, PER FILE: a 200/206 and a file bigger than the sample; the columns
#      load_ibama() reads by name (IBAMA_FINES_REQUIRED_COLUMNS; a copy of ibama_fines_required in
#      R/ibama.R that a test holds equal) -- a missing one FAILS the row, a column added or
#      dropped against what the dataset has today is a NOTE (the loader copes); the formats the
#      loader parses (dates, the stamp, the money columns: a dot-decimal "5588.04" is read by the
#      loader as 558804, see point 9, so that is checked, not trusted); that UF is the state of
#      the file for 90% of the sample (a state's file swapped for another's). A failing state
#      fails the row and is named. TODAY THIS FAILS collected_fines, for the Valor do Auto of
#      point 6 -- in all 27 states, and rightly: see the next point.
#
#   9. THE LOADER MISREADS PART OF collected_fines' Valor do Auto, and this is why the check above
#      fails it. fread() types that column numeric (every value is a dot-decimal number), the
#      loader's as.character() gives "500" or "5588.04", and its gsub("[.]", "", x) -- right for
#      a Brazilian number -- is right for the first and makes the second 558804. Compared with the
#      same autos in the zip of point 10 (Acre, 2,891 autos in both): 2,848 agree, 36 are 10 times
#      too big (one decimal: "1240.5"), 7 are 100 times too big (two: "5588.04"), 1.5% in all;
#      Acre's total over autos is 22.2 million through the loader on the old file, 21.0 million on
#      the zip (which also has 47 more autos). The other two money columns of that file, and all
#      of distributed_fines, are Brazilian numbers and read correctly. The loader is not changed
#      here (its conversion is exact for the zips' format, point 10, which moving the rows there
#      would also fix) but the failure is real, not a quirk of the check.
#
#  10. THE FILES ARE STALE, AND THIS REPORTS IT (a note, not a failure). All 54 have Last-Modified
#      Mon, 20 Apr 2026 (and "19/04/2026" in the last column of the four states compared below),
#      224 days before they were checked. IBAMA's portal pages for the two datasets (the rows' docs_url) no longer list
#      them: they list, for each dataset, a national zip of the same 27 per-state CSVs on the
#      Azure Blob Storage of the embargo table --
#        .../dados/ARRECADACAO_DE_MULTAS_AMBIENTAIS_POR_BENS_TUTELADOS/
#          arrecadacao_de_multas_ambientais_por_bens_tutelados_csv.zip (28 MB)
#        .../dados/MULTAS_AMBIENTAIS_DISTRIBUIDAS_POR_BENS_TUTELADOS/
#          multas_ambientais_distribuidas_por_bens_tutelados_csv.zip (25 MB)
#      (JSON and XML too), regenerated on the day it was checked (Last-Modified 2026-11-30 09:15
#      GMT, a stamp of 30/11/2026 06:12 in the files), with the same headers and the rows of the
#      last seven months: Acre's collected_fines has 18,421 rows there against 18,000 in the old
#      file, and every row of the old file is in the new one (AC, AP, RR and SE compared, both
#      datasets: 47 to 334 autos, by number, that the old file lacks). The manifest's
#      urls are a frozen copy that the portal does not link, so load_ibama() returns fines up to
#      April 2026 only, and the files can vanish the way the embargo shapefile did. Pointing the
#      rows at the zips is a change of source for the loader (one zip, one CSV per state, a BOM
#      and LF line ends), which is not made here. The note fires when a file is more than
#      IBAMA_FINES_STALE_DAYS (90) old -- there is no stated update frequency on the portal for
#      these two, and 90 days is deliberately slack -- and will keep firing until the rows move
#      (or the limit is raised). It is derived from the same requests: no extra cost.
#
#  11. available_time IS NOT REFRESHED (manifest_validate.R's AVAILABLE_TIME_EXEMPT lists the two
#      rows). load_ibama() has no time_period, so the cell gates nothing; and deriving it needs
#      the dates of all 54 files -- 537 MB per run, about a minute of download from the machine
#      this was checked on, for two numbers nobody reads -- because the rows are not in date order
#      (Acre's first rows run from 2026 back to 1998), so no part of a file gives the first or
#      last year, and the dates are not clean (Data Auto years from 997 and 1195 in distributed_fines; Data Pagamento
#      from year 2 to 2919 in collected_fines). Were the rows moved to the zips (53 MB), a window
#      from Data Auto would be cheap, and worth deriving then.
#
#  12. WHAT THIS DOES NOT CHECK for the fines: more than the first 64 KB of each file (a column
#      that is clean for 300 rows and not for 1.6 million; the loader is tolerant of blanks),
#      the join (a municipality name IBAMA writes differently, which leaves its code NA), or
#      the encoding beyond "decodes as UTF-8".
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

# ---- collected_fines and distributed_fines: what is read of each state's file ---------

# The 27 states load_ibama(states = "all") asks for, in its order: a copy of ibama_states in
# R/ibama.R. (Accented names below are written with unicode escapes, so that the file is ASCII.)
IBAMA_STATES <- c(
  "RO", "AC", "AM", "RR", "PA", "AP", "TO", "MA", "PI", "CE", "RN",
  "PB", "PE", "AL", "SE", "BA", "MG", "ES", "RJ", "SP", "PR", "SC",
  "RS", "MS", "MT", "GO", "DF"
)

# The head of each state's file that is read: the header and a few hundred rows (the rows are
# 200 to 250 bytes). maxfilesize (IBAMA_MAX_SAMPLE_BYTES, 10 MB) cuts off a server that ignores
# Range, whose smallest state's file is 1 MB but the biggest 58.
IBAMA_FINES_SAMPLE_BYTES <- 65536L

# The columns R/ibama.R uses by name for the fines: a copy of ibama_fines_required there (which
# is janitor::clean_names() of these), as IBAMA writes them.
IBAMA_FINES_REQUIRED_COLUMNS <- c(
  "Munic\u00edpio", "UF", "Data Auto", "Tipo Auto", "Valor do Auto",
  "\u00daltima Atualiza\u00e7\u00e3o Relat\u00f3rio"
)

# The columns of each dataset's files on 2026-11-30 (the same in all 27 states). Anything else in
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

# Lowest share of a sample's rows whose UF is the state of the file (100% today, in 2.3 million rows).
IBAMA_FINES_MIN_UF_SHARE <- 0.9

# A file last modified more than this many days ago is a NOTE (header, point 10). The portal states
# no frequency for these two datasets; 90 days is slack on purpose.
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

# Reads the first `bytes` (IBAMA_SAMPLE_BYTES for the embargo table, IBAMA_FINES_SAMPLE_BYTES for a
# state's fines) of `url`. Returns list(problem = character(0), text, total_bytes, last_modified) or
# list(problem = "<reason>"). Never throws.
ibama_fetch_sample <- function(url, bytes = IBAMA_SAMPLE_BYTES) {
  fail <- function(msg) list(problem = msg)
  h <- curl::new_handle(
    followlocation = TRUE, timeout = 180,
    range = sprintf("0-%d", bytes - 1L), maxfilesize = IBAMA_MAX_SAMPLE_BYTES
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

# Pure: what is wrong with the first IBAMA_FINES_SAMPLE_BYTES of `state`'s file of `dataset`, and what
# is worth a note (a column added or dropped). Returns list(problem = character(0), notes, n_rows) or
# list(problem = "<reason>").
ibama_check_fines_sample <- function(text, total_bytes, dataset, state) {
  fail <- function(msg) list(problem = msg)

  if (grepl("^[[:space:]]*<", text)) {
    return(fail(sprintf("the response is not a CSV; it starts with: %s", substr(gsub("[[:space:]]+", " ", text), 1, 120))))
  }
  if (total_bytes <= IBAMA_FINES_SAMPLE_BYTES) {
    return(fail(sprintf(
      "the file is only %s bytes, not bigger than the %s-byte sample: not a state's table",
      format(total_bytes, big.mark = ",", scientific = FALSE), format(IBAMA_FINES_SAMPLE_BYTES, big.mark = ",")
    )))
  }
  if (!grepl("\n", text, fixed = TRUE)) {
    return(fail(sprintf("no complete line in the first %s bytes", format(IBAMA_FINES_SAMPLE_BYTES, big.mark = ","))))
  }
  # the last line is cut short by the Range: drop it, and the CR of the line before it (the files
  # have CRLF line ends; left there, the last field of the last row would end in a CR)
  text <- sub("\r?\n[^\n]*$", "", text)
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
    return(fail(sprintf("the sample does not read as a ';'-delimited CSV: %s", conditionMessage(d))))
  }

  lacking <- setdiff(IBAMA_FINES_REQUIRED_COLUMNS, names(d))
  if (length(lacking) > 0) {
    return(fail(sprintf(
      "the header has no column %s, which load_ibama() needs (it has: %s)",
      paste(lacking, collapse = ", "), paste(names(d), collapse = ", ")
    )))
  }
  if (nrow(d) == 0) {
    return(fail("the sample has a header and no row"))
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
      "only %.0f%% of the sample's UF are '%s' (e.g. '%s'): this may be another state's file", 100 * uf_share, state, d$UF[d$UF != state][1]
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

# Verifies every state's file of one fines dataset (the `$state$` url template of its manifest row):
# one ranged request per state. Returns list(problem = character(0), notes, total_bytes, files) or
# list(problem = "<reason>"). A state that fails fails the dataset and is named. `now` is when the
# age of the files is measured (a parameter so that a test can say).
ibama_verify_fines <- function(dataset, url_template, now = Sys.time()) {
  if (!grepl("$state$", url_template, fixed = TRUE)) {
    return(list(problem = sprintf("the url '%s' has no $state$ placeholder to read the 27 states' files with", url_template)))
  }
  problems <- character(0)
  notes <- character(0)
  total <- 0
  modified <- list()
  for (state in IBAMA_STATES) {
    url <- sub("$state$", state, url_template, fixed = TRUE)
    got <- ibama_fetch_sample(url, bytes = IBAMA_FINES_SAMPLE_BYTES)
    if (length(got$problem) > 0) {
      problems <- c(problems, sprintf("%s: %s", state, got$problem))
      next
    }
    res <- ibama_check_fines_sample(got$text, got$total_bytes, dataset, state)
    if (length(res$problem) > 0) {
      problems <- c(problems, sprintf("%s (%s): %s", state, url, res$problem))
      next
    }
    notes <- c(notes, res$notes)
    total <- total + got$total_bytes
    modified[[state]] <- got$last_modified
  }
  if (length(problems) > 0) {
    return(list(problem = sprintf(
      "%d of %d state files failed: %s%s", length(problems), length(IBAMA_STATES), paste(utils::head(problems, 3), collapse = "; "),
      if (length(problems) > 3) sprintf("; and %d more", length(problems) - 3) else ""
    )))
  }

  # the files' age, from the Last-Modified of the same requests
  when <- tryCatch(
    do.call(c, lapply(modified, function(x) if (is.na(x)) as.POSIXct(NA) else curl::parse_date(x))),
    error = function(e) as.POSIXct(rep(NA, length(modified)))
  )
  when <- when[!is.na(when)]
  if (length(when) > 0) {
    age <- as.numeric(difftime(now, when, units = "days"))
    stale <- sum(age > IBAMA_FINES_STALE_DAYS)
    if (stale > 0) {
      notes <- c(notes, sprintf(
        paste(
          "%d of the %d %s files were last modified more than %d days ago (the oldest on %s, %.0f days; the newest on %s):",
          "IBAMA may have stopped updating them -- see docs_url for what its portal lists now"
        ),
        stale, length(when), dataset, IBAMA_FINES_STALE_DAYS,
        format(min(when), "%Y-%m-%d", tz = "UTC"), max(age), format(max(when), "%Y-%m-%d", tz = "UTC")
      ))
    }
  }

  list(
    problem = character(0), notes = unique(notes), total_bytes = total, files = length(IBAMA_STATES),
    newest = if (length(when)) max(when) else as.POSIXct(NA)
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
      # one `$state$` url template: its 27 files are verified (header, points 6-10)
      ver <- ibama_verify_fines(rows$dataset[i], rows$url[i], now = now)
      if (length(ver$problem) > 0) {
        problems[i] <- ver$problem
        next
      }
      notes[[i]] <- ver$notes
      message(
        "resolve_ibama(): ", rows$dataset[i], " ok -- ", ver$files, " state files, ",
        format(ver$total_bytes, big.mark = ",", scientific = FALSE), " bytes in all; the newest modified ",
        if (is.na(ver$newest)) "(no readable Last-Modified)" else format(ver$newest, "%Y-%m-%d", tz = "UTC")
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
  out
}
