# tests/testthat/test-censoagro-resolver.R
#
# Offline unit tests for actions/scrapers/resolve_censoagro.R and parser parity
# with R/download.R's sidra_code_parts().

pkg_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
actions_dir <- file.path(pkg_root, "actions")

skip_if_not(
  dir.exists(actions_dir),
  "actions/ not present (stripped build, e.g. installed package or CRAN tarball)"
)
skip_if_not_installed("curl")
skip_if_not_installed("jsonlite")

resolver_env <- new.env(parent = globalenv())
source(file.path(actions_dir, "scripts", "sidra_api.R"), local = resolver_env)
source(file.path(actions_dir, "scrapers", "resolve_censoagro.R"), local = resolver_env)

make_tab <- function(table,
                     classifications = list("220" = c("1", "2")),
                     levels = c("N1", "N2", "N3"),
                     variables = c("183", "184"),
                     years = list("1" = c(1920L, 1940L, 2006L))) {
  list(
    problem = character(0),
    classifications = classifications,
    levels = levels,
    variables = variables,
    url = paste0("https://sidra.ibge.gov.br/tabela/", table),
    years = years
  )
}

test_that("censoagro_parse_code agrees with R/download.R's sidra_code_parts()", {
  codes <- c("265", "263/c220/all", "6907/c12443/110056")
  for (cd in codes) {
    a <- resolver_env$censoagro_parse_code(cd)
    b <- sidra_code_parts(cd)
    expect_equal(as.numeric(a$table), b$table)
    if (is.na(a$classific)) {
      expect_null(b$classific)
      expect_null(b$category)
    } else {
      expect_equal(a$classific, b$classific)
      expect_equal(a$category, b$category[[1L]])
    }
  }
  expect_null(resolver_env$censoagro_parse_code("not-a-code"))
  expect_null(resolver_env$censoagro_parse_code(NA_character_))
})

test_that("censoagro_verify_row checks classifications, geo levels, variables, and years", {
  row_classified <- tibble::tibble(
    survey = "censoagro", dataset = "agricultural_land_area",
    geo_level = NA_character_, year = NA_character_,
    sidra_code = "263/c220/all", available_geo = "country, state"
  )
  tab_263 <- make_tab("263")
  ok <- resolver_env$censoagro_verify_row(row_classified, resolver_env$censoagro_parse_code("263/c220/all"), tab_263)
  expect_length(ok$problem, 0L)
  expect_equal(ok$available_time, "1920, 1940, 2006")
  expect_equal(ok$docs_url, "https://sidra.ibge.gov.br/tabela/263")

  # Reject bare code on a classified table
  bad_bare <- resolver_env$censoagro_verify_row(row_classified, resolver_env$censoagro_parse_code("263"), tab_263)
  expect_match(bad_bare$problem, "sidra_code is bare")

  # Reject missing expected variable
  bad_var <- resolver_env$censoagro_verify_row(
    row_classified,
    resolver_env$censoagro_parse_code("263/c220/all"),
    make_tab("263", variables = "183")
  )
  expect_match(bad_var$problem, "missing expected variable")

  # Accept bare code on unclassified table 265
  row_265 <- tibble::tibble(
    survey = "censoagro", dataset = "agricultural_employees_tractors",
    geo_level = NA_character_, year = NA_character_,
    sidra_code = "265", available_geo = "country, state"
  )
  tab_265 <- make_tab("265", classifications = list(), variables = c("185", "1862"), years = list("(none)" = c(1970L, 2006L)))
  ok_265 <- resolver_env$censoagro_verify_row(row_265, resolver_env$censoagro_parse_code("265"), tab_265)
  expect_length(ok_265$problem, 0L)
  expect_equal(ok_265$available_time, "1970, 2006")

  # Accept 3-classification table 6907 with explicit category
  row_6907 <- tibble::tibble(
    survey = "censoagro", dataset = "livestock_production",
    geo_level = NA_character_, year = NA_character_,
    sidra_code = "6907/c12443/110056", available_geo = "municipality"
  )
  tab_6907 <- make_tab(
    "6907",
    classifications = list("829" = "1", "12443" = "110056", "218" = "2"),
    levels = c("N1", "N3", "N6"),
    variables = c("10010", "2209"),
    years = list("110056" = 2017L)
  )
  ok_6907 <- resolver_env$censoagro_verify_row(row_6907, resolver_env$censoagro_parse_code("6907/c12443/110056"), tab_6907)
  expect_length(ok_6907$problem, 0L)
  expect_equal(ok_6907$available_time, "2017")
})

test_that("resolve_censoagro isolates partial failures across tables", {
  expect_error(resolver_env$resolve_censoagro(), "no manifest rows tagged")
  expect_error(resolver_env$resolve_censoagro(tibble::tibble()), "no manifest rows tagged")

  rows <- tibble::tibble(
    survey = c("censoagro", "censoagro"),
    dataset = c("agricultural_employees_tractors", "agricultural_land_area"),
    geo_level = c(NA_character_, NA_character_),
    year = c(NA_character_, NA_character_),
    sidra_code = c("265", "263/c220/all"),
    available_geo = c("country, state", "country, state")
  )

  res <- resolver_env$resolve_censoagro(
    rows = rows,
    check_table_fn = function(table, classific, category) {
      if (table == "265") {
        make_tab("265", classifications = list(), variables = c("185", "1862"), years = list("(none)" = c(1970L, 2006L)))
      } else {
        list(problem = "IBGE returned HTTP 500")
      }
    }
  )

  expect_equal(res$dataset, "agricultural_employees_tractors")
  expect_equal(res$available_time, "1970, 2006")
  pf <- attr(res, "partial_failures")
  expect_length(pf, 1L)
  expect_match(pf, "agricultural_land_area.*HTTP 500")
})
