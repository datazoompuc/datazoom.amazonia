# tests/testthat/test-censoagro-resolver.R
#
# Offline unit tests for actions/scrapers/resolve_censoagro.R, parser parity
# with R/download.R's sidra_code_parts(), and R/censoagro.R's numeric table
# lookup + group_id rename behavior.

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

test_that("censoagro_verify_row checks classifications, geo levels, variables in both directions, and years", {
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
  bad_missing_var <- resolver_env$censoagro_verify_row(
    row_classified,
    resolver_env$censoagro_parse_code("263/c220/all"),
    make_tab("263", variables = "183")
  )
  expect_match(bad_missing_var$problem, "missing expected variable")

  # Reject unexpected new variable added by IBGE
  bad_extra_var <- resolver_env$censoagro_verify_row(
    row_classified,
    resolver_env$censoagro_parse_code("263/c220/all"),
    make_tab("263", variables = c("183", "184", "9999"))
  )
  expect_match(bad_extra_var$problem, "unexpected new variable")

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

test_that("resolve_censoagro enforces input guards, caches per table, omits unchanged sidra_code, and isolates partial failures", {
  expect_error(resolver_env$resolve_censoagro(), "no manifest rows tagged")
  expect_error(resolver_env$resolve_censoagro(tibble::tibble()), "no manifest rows tagged")

  keyed_row <- tibble::tibble(
    survey = "censoagro", dataset = "agricultural_employees_tractors",
    geo_level = "state", year = NA_character_,
    sidra_code = "265", available_geo = "country, state"
  )
  expect_error(resolver_env$resolve_censoagro(keyed_row), "unexpected keyed row")

  empty_code <- tibble::tibble(
    survey = "censoagro", dataset = "agricultural_employees_tractors",
    geo_level = NA_character_, year = NA_character_,
    sidra_code = "", available_geo = "country, state"
  )
  expect_error(resolver_env$resolve_censoagro(empty_code), "empty sidra_code")

  rows <- tibble::tibble(
    survey = c("censoagro", "censoagro"),
    dataset = c("agricultural_employees_tractors", "agricultural_land_area"),
    geo_level = c(NA_character_, NA_character_),
    year = c(NA_character_, NA_character_),
    sidra_code = c("265", "263/c220/all"),
    available_geo = c("country, state", "country, state")
  )

  res <- suppressMessages(resolver_env$resolve_censoagro(
    rows = rows,
    check_table_fn = function(table, classific, category) {
      if (table == "265") {
        make_tab("265", classifications = list(), variables = c("185", "1862"), years = list("(none)" = c(1970L, 2006L)))
      } else {
        list(problem = "IBGE returned HTTP 500")
      }
    }
  ))

  expect_equal(res$dataset, "agricultural_employees_tractors")
  expect_equal(res$available_time, "1970, 2006")
  expect_false("sidra_code" %in% names(res))
  pf <- attr(res, "partial_failures")
  expect_length(pf, 1L)
  expect_match(pf, "^censoagro/agricultural_land_area \\(263/c220/all\\): IBGE returned HTTP 500$")
})

test_that("CENSOAGRO_EXPECTED_VARS stays aligned with R/censoagro.R datasets and variable 216", {
  # Variable 216 ("Area colhida") is explicitly referenced in R/censoagro.R's unit_id logic
  expect_true("216" %in% resolver_env$CENSOAGRO_EXPECTED_VARS$vegetable_production_area)
  censo_datasets <- datasets_link(source = "censoagro")$dataset
  expect_setequal(names(resolver_env$CENSOAGRO_EXPECTED_VARS), censo_datasets)
})

test_that("load_censoagro(dataset = <table number>) resolves to its named dataset and preserves group_id", {
  fake_sidra <- tibble::tibble(
    nivel_territorial_codigo = "1",
    nivel_territorial = "Brasil",
    unidade_de_medida_codigo = c("1", "1", "2", "2"),
    unidade_de_medida = c("Unidades", "Unidades", "Hectares", "Hectares"),
    valor = c("10", "20", "100", "200"),
    brasil_codigo = "1",
    brasil = "Brasil",
    ano_codigo = "2006",
    ano = "2006",
    variavel_codigo = c("183", "183", "184", "184"),
    variavel = c("Estabelecimentos", "Estabelecimentos", "Area", "Area"),
    grupos_de_area_total = c("Menos de 1 ha", "1 a menos de 2 ha", "Menos de 1 ha", "1 a menos de 2 ha")
  )

  seen_args <- new.env()
  testthat::local_mocked_bindings(
    sidra_download = function(sidra_code, year, geo_level, classific = "all", category = "all") {
      seen_args$sidra_code <- sidra_code
      seen_args$classific <- classific
      seen_args$category <- category
      fake_sidra
    }
  )

  res <- load_censoagro(dataset = 263, geo_level = "country", time_period = 2006)
  expect_equal(seen_args$sidra_code, 263)
  expect_equal(seen_args$classific, "c220")
  expect_equal(seen_args$category, list("all"))
  expect_equal(nrow(res), 2L)
  expect_true("group_id" %in% names(res))
  expect_false(any(vapply(res, is.list, logical(1))))
})
