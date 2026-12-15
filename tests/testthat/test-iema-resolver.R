# tests/testthat/test-iema-resolver.R
#
# Offline unit tests for actions/scrapers/resolve_iema.R.
# Exercises Google Drive ID extraction, synthetic .xlsx workbook verification,
# MD5 mismatch/trashed guards, and column parity against parsed R/iema.R code.

pkg_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
actions_dir <- file.path(pkg_root, "actions")

skip_if_not(
  dir.exists(actions_dir),
  "actions/ not present (stripped build, e.g. installed package or CRAN tarball)"
)
skip_if_not_installed("googledrive")
skip_if_not_installed("janitor")
skip_if_not_installed("openxlsx")
skip_if_not_installed("readxl")

resolver_env <- new.env(parent = globalenv())
source(file.path(actions_dir, "scrapers", "resolve_iema.R"), local = resolver_env)

make_iema_xlsx <- function(df, path = tempfile(fileext = ".xlsx")) {
  openxlsx::write.xlsx(list(Planilha1 = df), path)
  path
}

valid_iema_df <- function() {
  data.frame(
    `MUNICÍPIO` = c(
      "AC",
      # Two parenthesised groups: proves resolver takes the first group just like R/iema.R
      "SENA MADUREIRA (AC) (ZONA RURAL)",
      "MANAUS (AM)",
      "MACAPA (AP)",
      "SAO LUIS (MA)",
      "CUIABA (MT)",
      "BELEM (PA)",
      "PORTO VELHO (RO)",
      "BOA VISTA (RR)",
      "PALMAS (TO)",
      "TOTAL"
    ),
    `POPULAÇÃO NÃO ATENDIDA` = c(100, 10, 20, 5, 15, 8, 12, 9, 4, 17, 100),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

iema_rows <- function(url = "https://drive.google.com/uc?export=download&id=10JMRtzu3k95vl8cQmHkVMQ9nJovvIeNl") {
  tibble::tibble(
    survey = "iema",
    dataset = "iema",
    geo_level = NA_character_,
    year = NA_character_,
    url = url
  )
}

test_that("iema_extract_drive_id parses both Drive URL formats and stops on invalid inputs", {
  expect_equal(
    resolver_env$iema_extract_drive_id("https://drive.google.com/uc?export=download&id=ABC_123-xyz"),
    "ABC_123-xyz"
  )
  expect_equal(
    resolver_env$iema_extract_drive_id("https://docs.google.com/spreadsheets/d/ABC_123-xyz/edit"),
    "ABC_123-xyz"
  )
  expect_error(resolver_env$iema_extract_drive_id("https://example.org/file.xlsx"), "not a Google Drive URL")
  expect_error(resolver_env$iema_extract_drive_id("https://drive.google.com/drive/my-drive"), "could not extract")
})

test_that("iema_verify_workbook validates valid workbooks (including two parenthesised groups) and rejects malformed ones", {
  good_xlsx <- make_iema_xlsx(valid_iema_df())
  on.exit(unlink(good_xlsx), add = TRUE)

  check <- resolver_env$iema_verify_workbook(good_xlsx)
  expect_equal(check$sheet, "Planilha1")
  expect_equal(check$n_municipalities, 9L)

  bad_cols <- make_iema_xlsx(data.frame(MUNICIPIO = "SENA MADUREIRA (AC)", OUTRA = 1))
  on.exit(unlink(bad_cols), add = TRUE)
  expect_error(resolver_env$iema_verify_workbook(bad_cols), "missing required column")

  neg_df <- valid_iema_df()
  neg_df[[2]][2] <- -1
  bad_neg <- make_iema_xlsx(neg_df)
  on.exit(unlink(bad_neg), add = TRUE)
  expect_error(resolver_env$iema_verify_workbook(bad_neg), "non-negative numeric")

  no_uf_df <- valid_iema_df()
  no_uf_df[[1]] <- "AC"
  bad_uf <- make_iema_xlsx(no_uf_df)
  on.exit(unlink(bad_uf), add = TRUE)
  expect_error(resolver_env$iema_verify_workbook(bad_uf), "no 'CITY \\(UF\\)' rows")

  bad_state_df <- valid_iema_df()
  bad_state_df[[1]][2] <- "SAO PAULO (SP)"
  bad_state <- make_iema_xlsx(bad_state_df)
  on.exit(unlink(bad_state), add = TRUE)
  expect_error(resolver_env$iema_verify_workbook(bad_state), "unexpected UF tag")
})

test_that("resolve_iema verifies Drive metadata, MD5, and workbook offline without hardcoding available_time", {
  expect_error(resolver_env$resolve_iema(), "no manifest rows tagged")
  expect_error(resolver_env$resolve_iema(tibble::tibble()), "no manifest rows tagged")

  xlsx_fixture <- make_iema_xlsx(valid_iema_df())
  on.exit(unlink(xlsx_fixture), add = TRUE)
  fixture_md5 <- unname(tools::md5sum(xlsx_fixture))

  res <- resolver_env$resolve_iema(
    rows = iema_rows(),
    meta_fn = function(id) {
      list(name = "AMAZONIA_nao_atendidos.xlsx", size = "1024", md5 = fixture_md5, trashed = FALSE)
    },
    download_fn = function(id, dest) file.copy(xlsx_fixture, dest, overwrite = TRUE)
  )

  expect_equal(nrow(res), 1L)
  expect_equal(res$survey, "iema")
  expect_equal(res$dataset, "iema")
  expect_equal(res$docs_url, resolver_env$IEMA_DOCS_URL)
  expect_false("available_time" %in% names(res))
  expect_equal(res$version, fixture_md5)
  expect_equal(res$resolver, "iema")

  expect_error(
    resolver_env$resolve_iema(
      rows = iema_rows(),
      meta_fn = function(id) list(md5 = fixture_md5, trashed = TRUE),
      download_fn = function(id, dest) file.copy(xlsx_fixture, dest, overwrite = TRUE)
    ),
    "trashed"
  )

  expect_error(
    resolver_env$resolve_iema(
      rows = iema_rows(),
      meta_fn = function(id) list(md5 = "00000000000000000000000000000000", trashed = FALSE),
      download_fn = function(id, dest) file.copy(xlsx_fixture, dest, overwrite = TRUE)
    ),
    "MD5 mismatch"
  )
})

test_that("IEMA_REQUIRED_COLS matches symbols actually referenced in parsed R/iema.R code", {
  parsed_symbols <- all.names(parse(file.path(pkg_root, "R", "iema.R"), keep.source = FALSE))
  for (col in resolver_env$IEMA_REQUIRED_COLS) {
    expect_true(col %in% parsed_symbols, info = paste("missing symbol in R/iema.R:", col))
  }
})
