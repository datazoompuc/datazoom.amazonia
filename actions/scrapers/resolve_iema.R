# actions/scrapers/resolve_iema.R
#
# IEMA ("Amazonia Legal: Quem esta sem energia eletrica", 2020 report using
# 2018 reference data) has no upstream tabular download: the institute's
# publication page (https://energiaeambiente.org.br/produto/
# amazonia-legal-quem-esta-sem-energia-eletrica) distributes only a PDF report.
# The `.xlsx` loaded by R/iema.R (`AMAZONIA_nao_atendidos.xlsx`) lives on
# Datazoom's own Google Drive (`datazoom@econ.puc-rio.br`).
#
# VERIFIED LIVE (2026-12-13):
#   - Google Drive file ID `10JMRtzu3k95vl8cQmHkVMQ9nJovvIeNl`:
#       name:         AMAZONIA_nao_atendidos.xlsx
#       size:         17,856 bytes
#       owner:        datazoom@econ.puc-rio.br
#       createdTime:  2022-06-29T16:50:25.674Z (same day load_iema() was added)
#       modifiedTime: 2022-06-01T20:23:45.000Z
#       md5Checksum:  750e07bebd1be117a3e3bbc82335c72a (matches local tools::md5sum)
#       trashed:      FALSE
#   - Upstream page https://energiaeambiente.org.br/produto/amazonia-legal-quem-esta-sem-energia-eletrica
#     still publishes only the PDF study (no spreadsheet download).
#   - Workbook layout: 1 sheet ("Planilha1"), 345 rows x 2 columns (`MUNICÍPIO`,
#     `POPULAÇÃO NÃO ATENDIDA`), 335 municipality rows formatted as "CITY (UF)"
#     spanning all 9 Legal Amazon UFs plus 10 summary/total rows without
#     parentheses (which R/iema.R filters out via tidyr::drop_na(uf)).
#
# Because there is no publisher-maintained spreadsheet upstream to follow and
# the workbook carries no year column (frozen 2018 study, exempt in
# manifest_validate.R's AVAILABLE_TIME_EXEMPT), this resolver performs pure
# VERIFICATION:
#   1. Confirm the Drive file is reachable without authentication, not trashed,
#      and reports a valid md5Checksum.
#   2. Download the workbook via googledrive::drive_download() and verify the
#      local MD5 matches Drive's md5Checksum.
#   3. Read the workbook via readxl::read_xlsx() and verify the exact layout
#      R/iema.R relies on after janitor::make_clean_names(): sheet present,
#      cleaned columns `municipio` and `populacao_nao_atendida`, non-negative
#      numeric values with zero NAs, and "CITY (UF)" municipality entries
#      covering all 9 Legal Amazon states.
#   4. Emit `version` = md5Checksum so any replacement/corruption of the Drive
#      object becomes visible in the weekly diff, alongside `docs_url`.

IEMA_DOCS_URL <- "https://energiaeambiente.org.br/produto/amazonia-legal-quem-esta-sem-energia-eletrica"
IEMA_REQUIRED_COLS <- c("municipio", "populacao_nao_atendida")
IEMA_LEGAL_AMAZON_UFS <- c("AC", "AM", "AP", "MA", "MT", "PA", "RO", "RR", "TO")

# Extracts the Google Drive file ID from uc?export=download&id=<id> or /file/d/<id>.
iema_extract_drive_id <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url) ||
      !grepl("^https://(docs|drive)\\.google\\.com/", url)) {
    stop("iema_extract_drive_id(): not a Google Drive URL: ", url)
  }
  hit <- regmatches(url, regexec("[?&]id=([A-Za-z0-9_-]+)", url, perl = TRUE))[[1]]
  if (length(hit) == 2L && nzchar(hit[2L])) {
    return(hit[2L])
  }
  hit <- regmatches(url, regexec("/d/([A-Za-z0-9_-]+)", url, perl = TRUE))[[1]]
  if (length(hit) == 2L && nzchar(hit[2L])) {
    return(hit[2L])
  }
  stop("iema_extract_drive_id(): could not extract Drive file id from URL: ", url)
}

# Validates that `xlsx_path` satisfies all structural assumptions made by R/iema.R.
iema_verify_workbook <- function(xlsx_path) {
  if (!file.exists(xlsx_path) || file.info(xlsx_path)$size == 0) {
    stop("iema_verify_workbook(): workbook file missing or empty: ", xlsx_path)
  }
  sheets <- tryCatch(
    readxl::excel_sheets(xlsx_path),
    error = function(e) stop("iema_verify_workbook(): unreadable .xlsx: ", conditionMessage(e), call. = FALSE)
  )
  if (length(sheets) == 0L) {
    stop("iema_verify_workbook(): workbook contains no sheets.")
  }

  df <- tryCatch(
    suppressMessages(readxl::read_xlsx(xlsx_path, sheet = sheets[1L])),
    error = function(e) stop("iema_verify_workbook(): failed reading sheet '", sheets[1L], "': ", conditionMessage(e), call. = FALSE)
  )
  if (nrow(df) == 0L) {
    stop("iema_verify_workbook(): sheet '", sheets[1L], "' has zero rows.")
  }

  cols <- janitor::make_clean_names(names(df))
  missing_cols <- setdiff(IEMA_REQUIRED_COLS, cols)
  if (length(missing_cols) > 0L) {
    stop(
      "iema_verify_workbook(): missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      " (found: ", paste(cols, collapse = ", "), ")"
    )
  }

  pop_col <- df[[match("populacao_nao_atendida", cols)]]
  if (!is.numeric(pop_col) || anyNA(pop_col) || any(pop_col < 0)) {
    stop("iema_verify_workbook(): populacao_nao_atendida must be non-negative numeric with no NAs.")
  }

  # Matches R/iema.R's `stringr::str_extract(municipio, "(?<=\\().+?(?=\\))")`:
  # grabs the first parenthesised group per row.
  muni_col <- as.character(df[[match("municipio", cols)]])
  uf_matches <- regmatches(muni_col, regexec("\\(([^()]+)\\)", muni_col, perl = TRUE))
  ufs <- vapply(uf_matches, function(m) if (length(m) >= 2L) toupper(trimws(m[2L])) else NA_character_, character(1))
  muni_ufs <- ufs[!is.na(ufs)]
  if (length(muni_ufs) == 0L) {
    stop("iema_verify_workbook(): no 'CITY (UF)' rows found in municipio column.")
  }

  unexpected_ufs <- setdiff(unique(muni_ufs), IEMA_LEGAL_AMAZON_UFS)
  if (length(unexpected_ufs) > 0L) {
    stop(
      "iema_verify_workbook(): unexpected UF tag(s) in municipio column: ",
      paste(unexpected_ufs, collapse = ", ")
    )
  }

  missing_ufs <- setdiff(IEMA_LEGAL_AMAZON_UFS, unique(muni_ufs))
  if (length(missing_ufs) > 0L) {
    stop(
      "iema_verify_workbook(): missing Legal Amazon state(s) in municipio column: ",
      paste(missing_ufs, collapse = ", ")
    )
  }

  list(
    sheet = sheets[1L],
    n_rows = nrow(df),
    n_municipalities = length(muni_ufs)
  )
}

# Returns list(name, size, md5, trashed). Validation of `trashed` and empty
# `md5` lives once in resolve_iema() so mocked `meta_fn` in tests goes through
# the exact same guards.
iema_fetch_drive_meta <- function(drive_id) {
  googledrive::drive_deauth()
  meta <- tryCatch(
    googledrive::drive_get(googledrive::as_id(drive_id)),
    error = function(e) {
      stop(
        "resolve_iema(): failed fetching Drive metadata for ", drive_id, ": ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  if (nrow(meta) != 1L || length(meta$drive_resource) < 1L) {
    stop("resolve_iema(): Drive returned unexpected metadata row count for ", drive_id)
  }
  resource <- meta$drive_resource[[1L]]
  list(
    name = if (is.null(resource$name)) "" else resource$name,
    size = if (is.null(resource$size)) "" else resource$size,
    md5 = if (is.null(resource$md5Checksum)) "" else tolower(as.character(resource$md5Checksum)),
    trashed = isTRUE(resource$trashed)
  )
}

iema_download_drive_xlsx <- function(drive_id, dest_path) {
  googledrive::drive_deauth()
  tryCatch(
    googledrive::drive_download(googledrive::as_id(drive_id), path = dest_path, overwrite = TRUE),
    error = function(e) {
      stop("resolve_iema(): failed downloading ", drive_id, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  invisible(dest_path)
}

resolve_iema <- function(rows,
                         meta_fn = iema_fetch_drive_meta,
                         download_fn = iema_download_drive_xlsx) {
  if (missing(rows) || is.null(rows) || nrow(rows) == 0L) {
    stop(
      "resolve_iema(): no manifest rows tagged resolver == 'iema' -- ",
      "cannot tell which datasets to update. Check the resolver column."
    )
  }
  for (pkg in c("googledrive", "readxl", "janitor")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("resolve_iema() needs the '", pkg, "' package.")
    }
  }
  if (nrow(rows) != 1L || !identical(rows$dataset[1L], "iema")) {
    stop("resolve_iema(): expected exactly one row for dataset 'iema'.")
  }

  r <- rows[1L, ]
  url <- r$url
  drive_id <- iema_extract_drive_id(url)
  meta <- meta_fn(drive_id)

  if (isTRUE(meta$trashed)) {
    stop("resolve_iema(): Google Drive file ", drive_id, " is trashed.")
  }
  drive_md5 <- tolower(if (is.null(meta$md5)) "" else meta$md5)
  if (!nzchar(drive_md5)) {
    stop("resolve_iema(): Drive metadata missing md5Checksum for ", drive_id)
  }

  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp), add = TRUE)
  download_fn(drive_id, tmp)

  if (!file.exists(tmp) || file.info(tmp)$size == 0) {
    stop("resolve_iema(): downloaded file missing or empty for ", url)
  }
  actual_md5 <- tolower(unname(tools::md5sum(tmp)))
  if (!identical(actual_md5, drive_md5)) {
    stop(
      "resolve_iema(): MD5 mismatch for ", drive_id,
      " (expected ", drive_md5, ", got ", actual_md5, ")."
    )
  }

  iema_verify_workbook(tmp)

  tibble::tibble(
    survey = r$survey,
    dataset = r$dataset,
    geo_level = r$geo_level,
    year = r$year,
    url = url,
    docs_url = IEMA_DOCS_URL,
    version = drive_md5,
    resolver = "iema"
  )
}
