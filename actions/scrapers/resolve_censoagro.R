# actions/scrapers/resolve_censoagro.R
#
# Censo Agropecuario (IBGE) is read LIVE from IBGE's SIDRA API across 10 tables
# in inst/extdata/manifest/v1/datasets_link.csv:
#   - 9 historical-series tables (1920/1940/1970-2006, country & state, N1/N3):
#       263  agricultural_land_area           c220   (6 categories)
#       264  agricultural_area_use            c222   (7 categories)
#       265  agricultural_employees_tractors  none   (bare code)
#       280  agricultural_producer_condition  c12441 (5 categories)
#       281  animal_production                c12443 (9 categories)
#       282  animal_products                  c12444 (4 categories)
#       283  vegetable_production_area        c12445 (13 categories)
#       1730 vegetable_production_permanent   c227   (14 categories)
#       1731 vegetable_production_temporary   c226   (20 categories)
#   - 1 Censo 2017 municipal table (N6, 3 classifications: c829, c12443, c218):
#       6907 livestock_production             c12443/110056 ("Bovinos")
#
# Built on actions/scripts/sidra_api.R (same model as resolve_ppm.R and
# resolve_cempre.R): a VERIFICATION resolver that checks every row's
# sidra_code, territorial levels, expected variable IDs, and refreshes
# available_time from IBGE's data API and docs_url from each table's metadata
# URL (https://sidra.ibge.gov.br/tabela/<table>, which answers HTTP 200 without
# Cloudflare challenges unlike /pesquisa/censo-agropecuario/series-temporais).
#
# Failure model: each dataset is verified independently; any single-row failure
# is recorded in `partial_failures` so the other rows still refresh. Only when
# every row fails does resolve_censoagro() stop().
#
# Naming: build_manifest.R registers every top-level resolve_*/watch_* binding,
# so all helpers and constants here are prefixed censoagro_* / CENSOAGRO_*.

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

# Checks ONE Censo Agro table's metadata and year coverage. Never throws.
# Tables with 0 or 1 classification delegate straight to sidra_api_check_table().
# Multi-classification tables (table 6907: c829, c12443, c218) query coverage
# specifically for the row's declared classification and category (e.g. c12443/110056).
censoagro_check_table <- function(table, classific = NA_character_, category = NA_character_) {
  meta_got <- sidra_api_fetch(sprintf(SIDRA_API_METADATA_URL, table))
  if (length(meta_got$problem) > 0L) {
    return(list(problem = meta_got$problem))
  }
  meta <- sidra_api_parse_metadata(meta_got$text, table)
  if (length(meta$problem) > 0L) {
    return(list(problem = sprintf("metadata of table %s: %s", table, meta$problem)))
  }

  n_cls <- length(meta$classifications)
  if (length(meta$variables) == 0L) {
    return(list(problem = sprintf("table %s declares no non-percentage variables", table)))
  }
  variable <- meta$variables[1L]

  if (n_cls == 0L) {
    cov_url <- sprintf(SIDRA_API_COVERAGE_URL_PLAIN, table, variable)
    classified <- FALSE
  } else if (n_cls == 1L) {
    cov_url <- sprintf(SIDRA_API_COVERAGE_URL_CLASSIFIED, table, variable, names(meta$classifications)[1L])
    classified <- TRUE
  } else {
    if (is.na(classific) || is.na(category) || identical(classific, "all") || identical(category, "all")) {
      return(list(problem = sprintf(
        "table %s has %d classifications (%s); sidra_code must name an explicit classification and category",
        table, n_cls, paste0("c", names(meta$classifications), collapse = ", ")
      )))
    }
    cl_id <- sub("^c", "", classific)
    if (!(cl_id %in% names(meta$classifications))) {
      return(list(problem = sprintf(
        "table %s has no classification %s (declared: %s)",
        table, classific, paste0("c", names(meta$classifications), collapse = ", ")
      )))
    }
    if (!(category %in% meta$classifications[[cl_id]])) {
      return(list(problem = sprintf(
        "table %s classification %s has no category %s",
        table, classific, category
      )))
    }
    cov_url <- sprintf(
      "https://apisidra.ibge.gov.br/values/t/%s/n1/all/v/%s/p/all/c%s/%s",
      table, variable, cl_id, category
    )
    classified <- TRUE
  }

  cov_got <- sidra_api_fetch(cov_url)
  if (length(cov_got$problem) > 0L) {
    return(list(problem = cov_got$problem))
  }
  cov <- sidra_api_parse_coverage(cov_got$text, classified)
  if (length(cov$problem) > 0L) {
    return(list(problem = sprintf("coverage of table %s: %s", table, cov$problem)))
  }

  list(
    problem = character(0),
    classifications = meta$classifications,
    category_info = meta$category_info,
    levels = meta$levels,
    variables = meta$variables,
    variable_info = meta$variable_info,
    url = meta$url,
    name = meta$name,
    years = cov$years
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

  out_list <- list()
  failures <- character(0)

  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    ds <- r$dataset

    code <- censoagro_parse_code(r$sidra_code)
    if (is.null(code)) {
      failures <- c(failures, sprintf("%s: unparseable sidra_code '%s'", ds, r$sidra_code))
      next
    }

    tab <- check_table_fn(code$table, code$classific, code$category)
    if (length(tab$problem) > 0L) {
      failures <- c(failures, sprintf("%s (table %s): %s", ds, code$table, paste(tab$problem, collapse = "; ")))
      next
    }

    ver <- censoagro_verify_row(r, code, tab)
    if (length(ver$problem) > 0L) {
      failures <- c(failures, sprintf("%s (table %s): %s", ds, code$table, ver$problem))
      next
    }

    out_list[[length(out_list) + 1L]] <- tibble::tibble(
      survey = r$survey,
      dataset = ds,
      geo_level = r$geo_level,
      year = r$year,
      sidra_code = r$sidra_code,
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
