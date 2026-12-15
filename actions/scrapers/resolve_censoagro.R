# actions/scrapers/resolve_censoagro.R
#
# Censo Agropecuario (IBGE) is read LIVE from IBGE's SIDRA API across 10 tables
# in inst/extdata/manifest/v1/datasets_link.csv. Built on
# actions/scripts/sidra_api.R (same verification model as resolve_ppm.R and
# resolve_cempre.R): every run verifies each row's sidra_code, territorial
# levels, and expected variable set against IBGE's metadata, and refreshes
# available_time from IBGE's data API and docs_url from each table's metadata
# URL (https://sidra.ibge.gov.br/tabela/<table>, which answers HTTP 200 without
# Cloudflare challenges unlike /pesquisa/censo-agropecuario/series-temporais).
#
# VERIFIED LIVE (2026-12-15):
#   1. NINE HISTORICAL-SERIES TABLES (1920/1940/1970-2006, levels N1/N2/N3):
#        263  agricultural_land_area           c220   (6 cat)  vars: 183, 184
#        264  agricultural_area_use            c222   (7 cat)  vars: 184
#        265  agricultural_employees_tractors  none   (bare)   vars: 185, 1862
#        280  agricultural_producer_condition  c12441 (5 cat)  vars: 183, 184
#        281  animal_production                c12443 (9 cat)  vars: 1863
#        282  animal_products                  c12444 (4 cat)  vars: 1864
#        283  vegetable_production_area        c12445 (13 cat) vars: 1865, 216
#        1730 vegetable_production_permanent   c227   (14 cat) vars: 214
#        1731 vegetable_production_temporary   c226   (20 cat) vars: 214
#      Every table's years match the manifest's committed available_time.
#      Checked all variables on every multi-variable table (263, 265, 280, 283,
#      6907): on 263, 265, 280 and 6907 both variables have identical year
#      coverage; on 283, variable 1865 ("Producao vegetal") covers 1940 while
#      216 ("Area colhida") omits 1940. Passing CENSOAGRO_PREFERRED_VARIABLES =
#      "1865" (with fall_back_to_first = TRUE) ensures 283 always measures
#      coverage on 1865.
#
#   2. TABLE 6907 (livestock_production, Censo Agro 2017, levels N1/N2/N3/N6/N8/N9):
#      This is the first SIDRA table in the manifest with multiple
#      classifications: c829 (8 cat), c12443 (15 cat), and c218 (8 cat), vars
#      10010 and 2209. R/download.R previously hardcoded c12443/110056
#      ("Bovinos") for table 6907; the manifest row now spells that out as
#      `6907/c12443/110056`, and sidra_api_check_table() accepts optional
#      `classific`/`category` arguments so multi-classification tables query
#      coverage strictly on their declared slice (`/c12443/110056`) instead of
#      expanding all combinations. Coverage on both 10010 and 2209 is 2017.
#
# DIFFERENCES FROM resolve_pam.R / resolve_ppm.R:
#   - Supports three sidra_code shapes: bare `<table>` (table 265, no
#     classification), `<table>/c<id>/all` (8 single-classification historical
#     tables), and `<table>/c<id>/<category>` (multi-classification table 6907).
#   - Variable check compares BOTH directions against CENSOAGRO_EXPECTED_VARS:
#     catches both a disappeared variable and a newly added variable IBGE
#     starts returning in pivot_wider().
#   - No R/dictionary.R section exists for censoagro (columns are built from
#     IBGE variable names + `_v<id>`), so there is no dictionary comparison.
#
# WHAT THIS DOES NOT CHECK:
#   - State- or municipality-level coverage (queries Brazil N1 only).
#   - That sidrar continues to place the classification label in the last
#     column (tagged "# FRAGILE:" in R/censoagro.R) or that unit code 1620
#     in animal_production keeps meaning "Mil cabecas".
#
# Failure model: each table/row is checked independently; any single-row
# failure is reported via `partial_failures` so healthy rows still refresh.
# Only when every row fails does resolve_censoagro() stop().
#
# Naming: build_manifest.R registers every top-level resolve_*/watch_* binding,
# so all helpers and constants here are prefixed censoagro_* / CENSOAGRO_*.

# Ensures table 283 measures coverage via 1865 ("Producao vegetal", which
# includes 1940, unlike 216); all other tables fall back to their first
# non-percentage variable (verified identical across variables on 263/265/280/6907).
CENSOAGRO_PREFERRED_VARIABLES <- "1865"

# Exact non-percentage variable IDs declared by each table. Checked in both
# directions (missing AND newly added variables) every run.
CENSOAGRO_EXPECTED_VARS <- list(
  agricultural_area_use = c("184"),
  agricultural_employees_tractors = c("185", "1862"),
  agricultural_land_area = c("183", "184"),
  agricultural_producer_condition = c("183", "184"),
  animal_production = c("1863"),
  animal_products = c("1864"),
  livestock_production = c("10010", "2209"),
  vegetable_production_area = c("1865", "216"),
  vegetable_production_permanent = c("214"),
  vegetable_production_temporary = c("214")
)

# Parses "263/c220/all", "6907/c12443/110056", or bare "265".
# Matches R/download.R's sidra_code_parts() grammar (checked in test-censoagro-resolver.R).
censoagro_parse_code <- function(code) {
  if (is.null(code) || length(code) != 1L || is.na(code)) {
    return(NULL)
  }
  m <- regmatches(code, regexec("^([0-9]+)(?:/(c[0-9]+|all)/([0-9]+|all))?$", code))[[1]]
  if (length(m) != 4L) {
    return(NULL)
  }
  list(
    table = m[2L],
    classific = if (nzchar(m[3L])) m[3L] else NA_character_,
    category = if (nzchar(m[4L])) m[4L] else NA_character_
  )
}

# Thin wrapper over actions/scripts/sidra_api.R's sidra_api_check_table().
censoagro_check_table <- function(table, classific = NA_character_, category = NA_character_) {
  sidra_api_check_table(
    table,
    preferred_variables = CENSOAGRO_PREFERRED_VARIABLES,
    fall_back_to_first = TRUE,
    allow_no_classification = TRUE,
    classific = classific,
    category = category
  )
}

# Pure row validation against a checked table object. Returns list(problem, available_time, docs_url).
censoagro_verify_row <- function(row, code, tab) {
  problems <- character(0)
  n_cls <- length(tab$classifications)

  if (identical(code$classific, "all")) {
    problems <- c(problems, "sidra_code uses classific 'all' -- spell out the classification id to avoid Cloudflare-challenged desctabapi.aspx")
  } else if (n_cls == 0L && !is.na(code$classific)) {
    problems <- c(problems, sprintf("table %s has no classification, but sidra_code names %s", code$table, code$classific))
  } else if (n_cls >= 1L && is.na(code$classific)) {
    problems <- c(problems, sprintf(
      "table %s has classification(s) %s, but sidra_code is bare (would silently return only Total)",
      code$table, paste0("c", names(tab$classifications), collapse = ", ")
    ))
  } else if (!is.na(code$classific)) {
    cl_id <- sub("^c", "", code$classific)
    if (!(cl_id %in% names(tab$classifications))) {
      problems <- c(problems, sprintf(
        "table %s has no classification %s (declared: %s)",
        code$table, code$classific, paste0("c", names(tab$classifications), collapse = ", ")
      ))
    } else if (!identical(code$category, "all") && !(code$category %in% tab$classifications[[cl_id]])) {
      problems <- c(problems, sprintf(
        "table %s classification %s has no category %s",
        code$table, code$classific, code$category
      ))
    }
  }

  geo_prob <- sidra_api_geo_problem(row$available_geo, tab$levels, code$table)
  if (length(geo_prob) > 0L) {
    problems <- c(problems, geo_prob)
  }

  expected_vars <- CENSOAGRO_EXPECTED_VARS[[row$dataset]]
  if (!is.null(expected_vars)) {
    missing_vars <- setdiff(expected_vars, tab$variables)
    if (length(missing_vars) > 0L) {
      problems <- c(problems, sprintf(
        "table %s is missing expected variable(s): %s (declared: %s)",
        code$table, paste(missing_vars, collapse = ", "), paste(tab$variables, collapse = ", ")
      ))
    }
    extra_vars <- setdiff(tab$variables, expected_vars)
    if (length(extra_vars) > 0L) {
      problems <- c(problems, sprintf(
        "table %s declares unexpected new variable(s): %s (expected: %s)",
        code$table, paste(extra_vars, collapse = ", "), paste(expected_vars, collapse = ", ")
      ))
    }
  }

  yrs <- sidra_api_row_years(tab, code$category)
  if (length(yrs) == 0L) {
    problems <- c(problems, sprintf("table %s returned no published years", code$table))
  }

  if (length(problems) > 0L) {
    return(list(problem = paste(problems, collapse = "; ")))
  }

  list(
    problem = character(0),
    available_time = sidra_api_years_to_available_time(yrs),
    docs_url = sidra_api_docs_url(tab)
  )
}

resolve_censoagro <- function(rows, check_table_fn = censoagro_check_table) {
  if (missing(rows) || is.null(rows) || nrow(rows) == 0L) {
    stop(
      "resolve_censoagro(): no manifest rows tagged resolver == 'censoagro' -- ",
      "cannot tell which datasets to update. Check the resolver column."
    )
  }
  for (pkg in c("curl", "jsonlite")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("resolve_censoagro() needs the '", pkg, "' package.")
    }
  }
  if (any(!is.na(rows$geo_level) | !is.na(rows$year))) {
    stop("resolve_censoagro(): unexpected keyed row(s) with geo_level or year set.")
  }
  if (any(is.na(rows$sidra_code) | !nzchar(trimws(rows$sidra_code)))) {
    stop("resolve_censoagro(): one or more censoagro rows have an empty sidra_code.")
  }

  parsed_codes <- lapply(rows$sidra_code, censoagro_parse_code)
  table_cache <- list()
  out_list <- list()
  failures <- character(0)

  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    ds <- r$dataset
    label <- sprintf("%s/%s (%s)", r$survey, ds, r$sidra_code)

    code <- parsed_codes[[i]]
    if (is.null(code)) {
      failures <- c(failures, sprintf("%s: unparseable sidra_code", label))
      next
    }

    cache_key <- paste(
      code$table,
      if (is.na(code$classific)) "" else code$classific,
      if (is.na(code$category)) "" else code$category,
      sep = "|"
    )
    if (is.null(table_cache[[cache_key]])) {
      table_cache[[cache_key]] <- check_table_fn(code$table, code$classific, code$category)
    }
    tab <- table_cache[[cache_key]]
    if (length(tab$problem) > 0L) {
      failures <- c(failures, sprintf("%s: %s", label, paste(tab$problem, collapse = "; ")))
      next
    }

    ver <- censoagro_verify_row(r, code, tab)
    if (length(ver$problem) > 0L) {
      failures <- c(failures, sprintf("%s: %s", label, ver$problem))
      next
    }

    message(sprintf("resolve_censoagro(): table %s (%s) ok -- %s", code$table, ds, ver$available_time))

    out_list[[length(out_list) + 1L]] <- tibble::tibble(
      survey = r$survey,
      dataset = ds,
      geo_level = r$geo_level,
      year = r$year,
      docs_url = ver$docs_url,
      available_time = ver$available_time,
      resolver = "censoagro"
    )
  }

  if (length(out_list) == 0L) {
    stop("resolve_censoagro(): all datasets failed:\n- ", paste(failures, collapse = "\n- "))
  }

  out <- dplyr::bind_rows(out_list)
  if (length(failures) > 0L) {
    attr(out, "partial_failures") <- failures
  }
  out
}
