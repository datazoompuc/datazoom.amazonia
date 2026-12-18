# tests/testthat/test-imazon-resolver.R
#
# Offline test for actions/scrapers/resolve_imazon.R. imazon's SAD datasets are the CSV
# files behind Imazon's own SAD dashboard (monthly deforestation and degradation alerts
# by municipality); until 2026-10-30 the source was a personal Google Drive file
# (see that script's header). The resolver fetches the dashboard's /periodo endpoint and
# each CSV every run and checks the columns, the values and the years load_imazon()
# relies on. Since 2026-12-17 it also checks Ameaca e Pressao ("threat_pressure"), the
# dashboard's quarterly rankings of protected areas: its own /periodo, and EVERY period
# it lists (one CSV each); the tests for it are in their own section below. curl is
# mocked (no network); the CSVs are small stand-ins with the same columns.

pkg_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
actions_dir <- file.path(pkg_root, "actions")

skip_if(
  !dir.exists(actions_dir),
  "actions/ not present (stripped build, e.g. installed package or CRAN tarball)"
)
skip_if_not_installed("curl")
skip_if_not_installed("jsonlite")

resolver_env <- new.env()
source(file.path(actions_dir, "scrapers", "resolve_imazon.R"), local = resolver_env)
list2env(as.list(resolver_env), environment())

DEFORESTATION_URL <- paste0(IMAZON_API, "/desmatamento/municipios.csv")
DEGRADATION_URL <- paste0(IMAZON_API, "/degradacao/municipios.csv")

manifest_rows <- tibble::tibble(
  survey = "imazon", dataset = c("sad_deforestation", "sad_degradation"),
  geo_level = NA_character_, year = NA_character_,
  url = c(DEFORESTATION_URL, DEGRADATION_URL)
)
# the manifest's row for Ameaca e Pressao: its url is a template, not a file
ap_row <- tibble::tibble(
  survey = "imazon", dataset = "threat_pressure",
  geo_level = NA_character_, year = NA_character_, url = IMAZON_AP_URL
)
all_rows <- rbind(manifest_rows, ap_row)

# ---- stand-ins for what Imazon serves --------------------------------------------------

PERIOD <- '{"ano_min":2008,"ano_max":2026,"mes_max":8}'

# 5 municipalities x 12 months x each year (the last year only up to `last_month`): 1,000+
# rows, never repeated. `years` lets a dataset have gaps, as the degradation file does.
make_csv <- function(alert, years = 2008:2026, last_month = 8, area = 1, mutate = identity, drop = character(0)) {
  grid <- expand.grid(MUNICIPIO = paste("Municipio", 1:5), MES = 1:12, ANO = years, stringsAsFactors = FALSE)
  grid <- grid[!(grid$ANO == max(years) & grid$MES > last_month), ]
  x <- data.frame(
    ALERTA = alert, MES = grid$MES, ANO = grid$ANO, SENSOR = "Sentinel-2", ESTADO = "PA",
    MUNICIPIO = grid$MUNICIPIO, AREAKM2 = area * (1 + (grid$MES %% 3)), stringsAsFactors = FALSE
  )
  x <- mutate(x)
  x <- x[, setdiff(names(x), drop)]
  paste(utils::capture.output(utils::write.csv(x, row.names = FALSE, quote = FALSE)), collapse = "\n")
}

response <- function(body, status = 200L, type = "text/csv; charset=utf-8") {
  list(
    status_code = status,
    headers = charToRaw(paste0("HTTP/1.1 ", status, " X\r\ncontent-type: ", type, "\r\n\r\n")),
    content = if (is.raw(body)) body else charToRaw(body)
  )
}

# Ameaca e Pressao: the periods the dashboard lists (2020 is one period, 2021 has three, 2026 is
# partial), the /periodo that says so (latest year first, as the dashboard does), and a quarter's
# CSV -- 4 rankings x threat and pressure x the top 10 = 80 rows, with the byte-order mark the real
# files start with.
AP_PERIODS <- data.frame(
  year = c(2020L, rep(2021L, 3), rep(2022:2025, each = 4), rep(2026L, 3)),
  quarter = c(1L, 1:3, rep(1:4, 4), 1:3)
)
ap_period_json <- function(periods = AP_PERIODS, ano_min = min(periods$year), ano_max = max(periods$year)) {
  years <- sort(unique(periods$year), decreasing = TRUE)
  one <- vapply(years, function(y) {
    sprintf('{"ano":%d,"trimestres":[%s],"legendas":{"1":"x"}}', y, paste(periods$quarter[periods$year == y], collapse = ","))
  }, character(1))
  sprintf('{"ano_min":%d,"ano_max":%d,"trimestre_max":3,"anos":[%s]}', ano_min, ano_max, paste(one, collapse = ","))
}
make_ap_csv <- function(year, quarter, mutate = identity, drop = character(0), bom = TRUE) {
  grid <- expand.grid(posicao = 1:10, classe = c("ameaca", "pressao"), recorte = c("geral", "categ_ti", "categ_uce", "categ_ucf"), stringsAsFactors = FALSE)
  x <- data.frame(
    ano = year, trimestre = quarter, legenda = "janeiro a marco", recorte = grid$recorte, classe = grid$classe,
    posicao = grid$posicao, celulas = 12L - grid$posicao, nome = paste("TI", grid$recorte, grid$classe, grid$posicao),
    modalidade = c(geral = "ti", categ_ti = "ti", categ_uce = "uce", categ_ucf = "ucf")[grid$recorte],
    categoria = "", uso = "Terra Ind\u00edgena", jurisdicao = "Federal", estado = "AM/RR", stringsAsFactors = FALSE
  )
  x <- mutate(x)
  x <- x[, setdiff(names(x), drop)]
  paste0(if (bom) "\ufeff" else "", paste(utils::capture.output(utils::write.csv(x, row.names = FALSE)), collapse = "\n"))
}

# `files` maps each URL to a response (or a function that stops, as curl does). Anything
# else is an error: the resolver talks to the dashboard and nobody else.
fake_imazon <- function(deforestation = make_csv("desmatamento"),
                        degradation = make_csv("degradacao", years = c(2008:2024, 2026)),
                        period = response(PERIOD, type = "application/json; charset=utf-8"), seen = NULL,
                        ap_period = response(ap_period_json(), type = "application/json; charset=utf-8"),
                        ap_file = function(year, quarter) response(make_ap_csv(year, quarter))) {
  files <- list()
  files[[IMAZON_PERIOD_URL]] <- period
  files[[DEFORESTATION_URL]] <- if (is.character(deforestation)) response(deforestation) else deforestation
  files[[DEGRADATION_URL]] <- if (is.character(degradation)) response(degradation) else degradation
  files[[IMAZON_AP_PERIOD_URL]] <- ap_period
  function(url, handle = NULL, ...) {
    if (!is.null(seen)) {
      seen$urls <- c(seen$urls, url)
      seen$handles <- c(seen$handles, list(handle))
    }
    # Ameaca e Pressao has one file a period: .../download/<year>/<quarter>.csv
    period_of <- regmatches(url, regexec("/ap/api/ap/download/([0-9]+)/([0-9]+)\\.csv$", url))[[1]]
    answer <- if (length(period_of) == 3L) ap_file(as.integer(period_of[2]), as.integer(period_of[3])) else files[[url]]
    if (is.null(answer)) stop("the fake world has no such URL: ", url)
    if (is.function(answer)) answer(url) else answer
  }
}
# new_handle() is mocked too, to hand the options straight to the stand-in: a real curl
# handle does not let one read them back (tested in "no request follows a redirect").
with_world <- function(world, expr) {
  testthat::with_mocked_bindings(expr, curl_fetch_memory = world, new_handle = function(...) list(...), .package = "curl")
}
run <- function(world = fake_imazon(), rows = manifest_rows) suppressMessages(with_world(world, resolve_imazon(rows)))
error_message <- function(world, rows = manifest_rows) {
  tryCatch(
    {
      run(world, rows)
      "NO ERROR"
    },
    error = function(e) conditionMessage(e)
  )
}
failures_of <- function(world, rows = manifest_rows) attr(run(world, rows), "partial_failures")

# ---- the healthy dashboard -------------------------------------------------------------------

test_that("a healthy dashboard resolves both datasets, with the years each file really has", {
  seen <- new.env()
  out <- run(fake_imazon(seen = seen))

  expect_equal(out$dataset, c("sad_deforestation", "sad_degradation"))
  expect_equal(out$survey, c("imazon", "imazon"))
  expect_equal(out$url, c(DEFORESTATION_URL, DEGRADATION_URL)) # echoed: the ones just verified
  expect_equal(out$available_time, c("2008-2026", "2008-2024, 2026")) # the degradation file has no 2025
  expect_equal(names(out), c("survey", "dataset", "geo_level", "year", "url", "available_time"))
  expect_null(attr(out, "partial_failures"))
  # and what the manifest will say is a string the package's own parser reads back
  expect_equal(parse_years(out$available_time[2]), c(2008:2024, 2026))
  # three requests: the period and the two files, every run
  expect_setequal(seen$urls, c(IMAZON_PERIOD_URL, DEFORESTATION_URL, DEGRADATION_URL))
})

test_that("only the datasets the manifest has are fetched, each row echoing its own keys", {
  rows <- manifest_rows[c(1, 1), ]
  rows$geo_level <- c("municipality", "state")
  seen <- new.env()
  out <- run(fake_imazon(seen = seen), rows)

  expect_equal(out$geo_level, c("municipality", "state"))
  expect_equal(out$available_time, c("2008-2026", "2008-2026"))
  expect_false(DEGRADATION_URL %in% seen$urls)
  expect_equal(sum(seen$urls == DEFORESTATION_URL), 1) # once, however many rows
})

test_that("available_time is written in the grammar parse_years() reads, gaps included", {
  expect_equal(imazon_years_to_available_time(2008:2026), "2008-2026")
  expect_equal(imazon_years_to_available_time(c(2008:2024, 2026)), "2008-2024, 2026")
  expect_equal(imazon_years_to_available_time(c(2026L, 2008L, 2008L, 2010L)), "2008, 2010, 2026") # unsorted, repeated, isolated
  expect_equal(imazon_years_to_available_time(2020L), "2020")
  expect_true(is.na(imazon_years_to_available_time(integer(0))))
  for (years in list(2008:2026, c(2008:2024, 2026), c(2008L, 2010L, 2026L))) {
    expect_equal(parse_years(imazon_years_to_available_time(years)), years)
  }
})

# ---- /periodo ------------------------------------------------------------------------------------

test_that("the period endpoint is parsed, and anything else is refused", {
  ok <- imazon_parse_period(PERIOD)
  expect_equal(c(ok$ano_min, ok$ano_max, ok$mes_max), c(2008L, 2026L, 8L))
  expect_equal(ok$problem, character(0))

  expect_match(imazon_parse_period("<html>Cloudflare</html>")$problem, "not JSON with ano_min", fixed = TRUE)
  expect_match(imazon_parse_period('{"ano_min":2008,"ano_max":2026}')$problem, "not JSON with ano_min", fixed = TRUE)
  expect_match(imazon_parse_period('{"ano_min":2008,"ano_max":2026,"mes_max":13}')$problem, "not a period", fixed = TRUE)
  expect_match(imazon_parse_period('{"ano_min":2027,"ano_max":2026,"mes_max":3}')$problem, "not a period", fixed = TRUE)
})

test_that("a period endpoint that is down, moved or garbled stops the run: nothing can be checked without it", {
  expect_match(error_message(fake_imazon(period = response("oops", status = 500L))), "HTTP 500", fixed = TRUE)
  expect_match(error_message(fake_imazon(period = function(url) stop("Timeout was reached"))), "no HTTP response (Timeout was reached)", fixed = TRUE)
  expect_match(error_message(fake_imazon(period = response("<html></html>", type = "text/html"))), "answered something unexpected", fixed = TRUE)
})

# ---- each dataset's file -----------------------------------------------------------------------------

test_that("the columns load_imazon() reads must be there, and a missing one is named", {
  for (column in c("ANO", "MES", "ESTADO", "MUNICIPIO", "AREAKM2", "ALERTA", "SENSOR")) {
    msg <- failures_of(fake_imazon(deforestation = make_csv("desmatamento", drop = column)))
    expect_match(msg, paste0("columns that load_imazon\\(\\) reads are missing: ", column), info = column)
    expect_match(msg, "^imazon/sad_deforestation: ", info = column)
  }
  # extra columns are fine
  expect_null(attr(run(fake_imazon(deforestation = make_csv("desmatamento", mutate = function(x) transform(x, EXTRA = 1)))), "partial_failures"))
})

test_that("each value the loader assumes is checked, and the reason is in the message", {
  problem <- function(mutate, alert = "desmatamento") {
    failures_of(fake_imazon(deforestation = make_csv(alert, mutate = mutate)))
  }
  expect_match(problem(function(x) { x$MES[1] <- 13L; x }), "MES has values that are not months", fixed = TRUE)
  expect_match(problem(function(x) { x$AREAKM2[1] <- -1; x }), "AREAKM2 has NA, negative or non-numeric", fixed = TRUE)
  expect_match(problem(function(x) { x$AREAKM2[1] <- NA; x }), "AREAKM2 has NA, negative or non-numeric", fixed = TRUE)
  expect_match(problem(function(x) { x$MUNICIPIO[1] <- ""; x }), "MUNICIPIO has blank names", fixed = TRUE)
  expect_match(problem(function(x) { x$ESTADO[1] <- "SP"; x }), "not Legal Amazon states: SP", fixed = TRUE)
  expect_match(problem(function(x) x[c(1, 1:nrow(x)), ]), "repeated", fixed = TRUE)
  # the other dataset's file behind this dataset's URL
  expect_match(problem(identity, alert = "degradacao"), "ALERTA is not always 'desmatamento' (found: degradacao)", fixed = TRUE)
})

test_that("a change of unit would be caught: a year's total in hectares is 100 times the km2", {
  expect_match(failures_of(fake_imazon(deforestation = make_csv("desmatamento", area = 5000))), "a different unit?", fixed = TRUE)
})

test_that("too few rows, or not a CSV at all, is refused", {
  few <- make_csv("desmatamento", years = 2025:2026)
  expect_match(failures_of(fake_imazon(deforestation = few)), "fewer than 1000", fixed = TRUE)
  expect_match(failures_of(fake_imazon(deforestation = "<html><body>Just a moment...</body></html>")), "not a CSV|columns that load_imazon\\(\\) reads are missing")
})

test_that("a feed that has stopped, or runs past the dashboard's own last month, is refused", {
  stale <- make_csv("desmatamento", years = 2008:2023)
  expect_match(failures_of(fake_imazon(deforestation = stale)), "its latest year is 2023, the dashboard's period ends in 2026", fixed = TRUE)
  ahead <- make_csv("desmatamento", last_month = 9)
  expect_match(failures_of(fake_imazon(deforestation = ahead)), "after the dashboard's last month (2026/8)", fixed = TRUE)
  # a feed one year behind is a year with no alerts yet, not a failure
  expect_null(attr(run(fake_imazon(deforestation = make_csv("desmatamento", years = 2008:2025, last_month = 12))), "partial_failures"))
})

# ---- the transport ----------------------------------------------------------------------------------------

test_that("a dataset whose file fails is a PARTIAL failure: the other is still refreshed, and the failure is reported once", {
  out <- run(fake_imazon(degradation = response("gone", status = 404L)))
  expect_equal(out$dataset, "sad_deforestation")
  failures <- attr(out, "partial_failures")
  expect_length(failures, 1)
  expect_match(failures, "^imazon/sad_degradation: ")
  expect_match(failures, "HTTP 404", fixed = TRUE)
})

test_that("no request follows a redirect: the period endpoint and both files are asked for with followlocation off", {
  seen <- new.env()
  run(fake_imazon(seen = seen))
  expect_equal(seen$urls, c(IMAZON_PERIOD_URL, DEFORESTATION_URL, DEGRADATION_URL))
  for (handle in seen$handles) expect_identical(handle$followlocation, FALSE)
})

test_that("a redirect is not followed, a wrong content-type is refused, a dead connection is reported", {
  expect_match(failures_of(fake_imazon(deforestation = response("", status = 302L))), "HTTP 302", fixed = TRUE)
  expect_match(failures_of(fake_imazon(deforestation = response(make_csv("desmatamento"), type = "text/html"))), "content-type 'text/html', not text/csv", fixed = TRUE)
  expect_match(failures_of(fake_imazon(deforestation = function(url) stop("Could not resolve host"))), "no HTTP response (Could not resolve host)", fixed = TRUE)
})

test_that("when every dataset fails the resolver stops, naming each", {
  msg <- error_message(fake_imazon(deforestation = response("", status = 500L), degradation = response("", status = 500L)))
  expect_match(msg, "every dataset failed", fixed = TRUE)
  expect_match(msg, "imazon/sad_deforestation", fixed = TRUE)
  expect_match(msg, "imazon/sad_degradation", fixed = TRUE)
})

test_that("a row for a dataset the resolver does not know fails that row, not the others", {
  rows <- manifest_rows
  rows$dataset[2] <- "imazon_shp" # the dataset this replaced
  out <- run(fake_imazon(), rows)
  expect_equal(out$dataset, "sad_deforestation")
  expect_match(attr(out, "partial_failures"), "resolve_imazon() only knows sad_deforestation, sad_degradation, threat_pressure", fixed = TRUE)
})

test_that("no owned rows stops, and the script defines exactly one resolve_* binding (build_manifest.R registers every one it finds)", {
  expect_match(error_message(fake_imazon(), manifest_rows[0, ]), "no manifest rows tagged resolver == 'imazon'", fixed = TRUE)
  expect_equal(ls(resolver_env, pattern = "^(resolve_|watch_)"), "resolve_imazon")
})

# ---- R/imazon.R and the committed manifest --------------------------------------------------------------------

test_that("the columns the resolver demands include every raw column R/imazon.R reads", {
  imazon_src <- file.path(pkg_root, "R", "imazon.R")
  skip_if_not(file.exists(imazon_src), "R/imazon.R not present")
  code <- readLines(imazon_src, warn = FALSE)
  code <- code[!grepl("^\\s*#", code) & !grepl("^#'", code)]
  for (column in c("ANO", "MES", "ESTADO", "MUNICIPIO", "AREAKM2")) {
    expect_true(any(grepl(paste0("\\b", column, "\\b"), code)), info = paste("R/imazon.R no longer reads", column))
    expect_true(column %in% IMAZON_COLUMNS, info = column)
  }
})

test_that("the committed manifest rows are the resolver's datasets, on Imazon's own dashboard, with no Google Drive left", {
  manifest_path <- file.path(pkg_root, "inst", "extdata", "manifest", "v1", "datasets_link.csv")
  skip_if_not(file.exists(manifest_path), "manifest not present")
  m <- utils::read.csv(manifest_path, colClasses = "character", na.strings = "")
  rows <- m[m$survey == "imazon", ]

  sad <- rows[rows$dataset %in% names(IMAZON_DATASETS), ]
  ap <- rows[rows$dataset == IMAZON_AP_DATASET, ]
  expect_setequal(rows$dataset, c(names(IMAZON_DATASETS), IMAZON_AP_DATASET))
  expect_true(all(rows$resolver == "imazon"))
  expect_equal(rows$url[rows$dataset == "sad_deforestation"], DEFORESTATION_URL)
  expect_equal(rows$url[rows$dataset == "sad_degradation"], DEGRADATION_URL)
  expect_true(all(sad$docs_url == "https://dashboards.imazongeo.org.br/sad/"))
  expect_true(all(sad$available_geo == "municipality"))
  expect_false(anyNA(lapply(rows$available_time, parse_years)))
  expect_equal(min(parse_years(sad$available_time[1])), 2008L)
  # Ameaca e Pressao: one row, whose url is the template load_imazon() fills in, on the other dashboard
  expect_equal(nrow(ap), 1L)
  expect_equal(ap$url, IMAZON_AP_URL)
  expect_equal(ap$docs_url, "https://dashboards.imazongeo.org.br/ap/")
  expect_equal(ap$available_geo, "protected_area")
  expect_equal(min(parse_years(ap$available_time)), 2020L)
  expect_false(any(grepl("google", c(rows$url, rows$docs_url), ignore.case = TRUE)))
  expect_false("imazon_shp" %in% m$dataset)
})

# ---- Ameaca e Pressao ("threat_pressure") -----------------------------------------------------------------------

ap_url <- function(year, quarter) paste0(IMAZON_AP_API, "/download/", year, "/", quarter, ".csv")
ap_problems <- function(world, rows = all_rows) {
  out <- run(world, rows)
  grep("^imazon/threat_pressure: ", attr(out, "partial_failures"), value = TRUE)
}
ap_json <- function(...) response(ap_period_json(...), type = "application/json; charset=utf-8")

test_that("a healthy dashboard resolves Ameaca e Pressao too: the years /periodo lists, the template echoed, every period asked for once", {
  seen <- new.env()
  out <- run(fake_imazon(seen = seen), all_rows)

  expect_equal(out$dataset, c("sad_deforestation", "sad_degradation", "threat_pressure"))
  expect_equal(out$url[3], IMAZON_AP_URL) # the manifest's template, not one of the files
  expect_equal(out$available_time[3], "2020-2026")
  expect_null(attr(out, "partial_failures"))
  expect_equal(parse_years(out$available_time[3]), 2020:2026)

  # the /periodo and every period it lists, each once: 23 files for the stand-in's 23 periods
  ap_seen <- grep("/ap/api/ap/", seen$urls, value = TRUE)
  expect_equal(nrow(AP_PERIODS), 23L)
  expect_setequal(ap_seen, c(IMAZON_AP_PERIOD_URL, ap_url(AP_PERIODS$year, AP_PERIODS$quarter)))
  expect_equal(anyDuplicated(ap_seen), 0L)
  # no redirect is followed, here either
  for (handle in seen$handles) expect_identical(handle$followlocation, FALSE)
})

test_that("a manifest without the AP row never asks the AP dashboard (what the SAD-only tests above rely on)", {
  seen <- new.env()
  run(fake_imazon(seen = seen))
  expect_false(any(grepl("/ap/api/ap/", seen$urls)))
})

test_that("the AP template is the manifest's, and the loader's /periodo is derived from it", {
  expect_equal(sub("/download/.*$", "/periodo", IMAZON_AP_URL), IMAZON_AP_PERIOD_URL)
  # the loader (R/imazon.R) and this script agree on the columns, which the checks below hold the files to
  skip_if_not(exists("imazon_ap_columns", mode = "function"), "the package's internals are not loaded")
  expect_equal(imazon_ap_columns(), IMAZON_AP_COLUMNS)
})

test_that("available_time follows the years /periodo lists, gaps included", {
  gappy <- AP_PERIODS[!AP_PERIODS$year %in% c(2022, 2023), ]
  out <- run(fake_imazon(ap_period = ap_json(gappy)), all_rows)
  expect_equal(out$available_time[3], "2020-2021, 2024-2026")
  expect_equal(parse_years(out$available_time[3]), c(2020:2021, 2024:2026))
})

# /periodo ----

test_that("Ameaca e Pressao's /periodo is parsed into its periods, and anything else is refused with the reason", {
  ok <- imazon_ap_parse_period(ap_period_json())
  expect_equal(ok$problem, character(0))
  expect_equal(ok$periods$year, AP_PERIODS$year)
  expect_equal(ok$periods$quarter, AP_PERIODS$quarter)

  bad <- function(json) imazon_ap_parse_period(json)$problem
  expect_match(bad("<html>Cloudflare</html>"), "not JSON with ano_min, ano_max and a non-empty list", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026}'), "not JSON with ano_min", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026,"anos":[]}'), "not JSON with ano_min", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026,"anos":[{"ano":2026}]}'), "no list of numeric trimestres", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026,"anos":[{"ano":2026,"trimestres":["a"]}]}'), "no list of numeric trimestres", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026,"anos":[{"ano":2026,"trimestres":[5]}]}'), "not 1 to 4", fixed = TRUE)
  expect_match(bad('{"ano_min":2020,"ano_max":2026,"anos":[{"ano":2026,"trimestres":[1,1]}]}'), "listed twice", fixed = TRUE)
  expect_match(bad('{"ano_min":2027,"ano_max":2026,"anos":[{"ano":2026,"trimestres":[1]}]}'), "not a period", fixed = TRUE)
  # the years listed must be the dashboard's own bounds
  expect_match(bad(ap_period_json(ano_max = 2027)), "are not those of ano_min and ano_max (2020-2027)", fixed = TRUE)
  expect_match(bad(ap_period_json(ano_min = 2021)), "are not those of ano_min and ano_max (2021-2026)", fixed = TRUE)
})

test_that("an AP /periodo that is down, moved or garbled fails Ameaca e Pressao only: SAD is still refreshed", {
  for (answer in list(
    response("oops", status = 500L), response("<html></html>", type = "text/html"),
    function(url) stop("Timeout was reached")
  )) {
    out <- run(fake_imazon(ap_period = answer), all_rows)
    expect_equal(out$dataset, c("sad_deforestation", "sad_degradation"))
    failures <- attr(out, "partial_failures")
    expect_length(failures, 1)
    expect_match(failures, paste0("^imazon/threat_pressure: ", gsub("([.])", "\\\\\\1", IMAZON_AP_PERIOD_URL)))
  }
  expect_match(ap_problems(fake_imazon(ap_period = response("oops", status = 500L))), "HTTP 500", fixed = TRUE)
  expect_match(ap_problems(fake_imazon(ap_period = function(url) stop("Timeout was reached"))), "no HTTP response (Timeout was reached)", fixed = TRUE)
  expect_match(ap_problems(fake_imazon(ap_period = response("<html></html>"))), "answered something unexpected", fixed = TRUE)
})

test_that("and the other way round: SAD's /periodo failing leaves Ameaca e Pressao refreshed", {
  out <- run(fake_imazon(period = response("oops", status = 500L)), all_rows)
  expect_equal(out$dataset, "threat_pressure")
  failures <- attr(out, "partial_failures")
  expect_length(failures, 2)
  expect_match(failures, "^imazon/sad_de(forestation|gradation): ")
  expect_true(all(grepl("HTTP 500", failures, fixed = TRUE)))
})

# each period's file ----

test_that("a period /periodo lists but the dashboard does not serve fails the dataset, naming the file", {
  world <- fake_imazon(ap_file = function(year, quarter) if (year == 2022 && quarter == 3) response("Sem dados", status = 404L) else response(make_ap_csv(year, quarter)))
  msg <- ap_problems(world)
  expect_length(msg, 1)
  expect_match(msg, ap_url(2022, 3), fixed = TRUE)
  expect_match(msg, "HTTP 404 (listed by /periodo, but not served", fixed = TRUE)
  expect_false(grepl(ap_url(2022, 2), msg, fixed = TRUE)) # only the failing one
  # and it is a PARTIAL failure: SAD is still there
  expect_equal(run(world, all_rows)$dataset, c("sad_deforestation", "sad_degradation"))
})

test_that("a long list of failures is cut short, with how many more there are", {
  msg <- ap_problems(fake_imazon(ap_file = function(year, quarter) response("gone", status = 500L)))
  expect_match(msg, "and 18 more of the 23 periods listed", fixed = TRUE)
  expect_equal(lengths(regmatches(msg, gregexpr("HTTP 500", msg, fixed = TRUE))), 5L)
})

test_that("a redirect is not followed, a wrong content-type is refused, a dead connection is reported, for these files too", {
  one <- function(answer) function(year, quarter) if (year == 2025 && quarter == 4) answer else response(make_ap_csv(year, quarter))
  expect_match(ap_problems(fake_imazon(ap_file = one(response("", status = 302L)))), "HTTP 302", fixed = TRUE)
  expect_match(ap_problems(fake_imazon(ap_file = one(response(make_ap_csv(2025, 4), type = "text/html")))), "content-type 'text/html', not text/csv", fixed = TRUE)
  expect_match(ap_problems(fake_imazon(ap_file = one(function(url) stop("Could not resolve host")))), "no HTTP response (Could not resolve host)", fixed = TRUE)
})

test_that("the byte-order mark the real files start with is no problem, and without it neither", {
  expect_equal(imazon_ap_check_csv(make_ap_csv(2025, 1, bom = TRUE), 2025L, 1L)$problem, character(0))
  expect_equal(imazon_ap_check_csv(make_ap_csv(2025, 1, bom = FALSE), 2025L, 1L)$problem, character(0))
  expect_equal(imazon_ap_check_csv(make_ap_csv(2025, 1), 2025L, 1L)$rows, 80L)
})

test_that("the columns load_imazon() reads must be there, and a missing one is named", {
  for (column in IMAZON_AP_COLUMNS) {
    msg <- ap_problems(fake_imazon(ap_file = function(year, quarter) response(make_ap_csv(year, quarter, drop = column))))
    expect_match(msg, paste0("columns that load_imazon\\(\\) reads are missing: ", column), info = column)
    expect_match(msg, "^imazon/threat_pressure: ", info = column)
  }
  # extra columns are fine
  expect_null(attr(run(fake_imazon(ap_file = function(year, quarter) response(make_ap_csv(year, quarter, mutate = function(x) transform(x, EXTRA = 1)))), all_rows), "partial_failures"))
})

test_that("each value the loader assumes is checked, and the reason is in the message", {
  problem <- function(mutate) imazon_ap_check_csv(make_ap_csv(2025, 2, mutate = mutate), 2025L, 2L)$problem
  expect_match(problem(function(x) { x$recorte[1] <- "categ_novo"; x }), "recorte has values that are not geral/categ_ti/categ_uce/categ_ucf: categ_novo", fixed = TRUE)
  expect_match(problem(function(x) { x$classe[1] <- "risco"; x }), "classe has values that are not ameaca/pressao: risco", fixed = TRUE)
  expect_match(problem(function(x) { x$modalidade[1] <- "rppn"; x }), "modalidade has values that are not ti/uce/ucf: rppn", fixed = TRUE)
  expect_match(problem(function(x) { x$posicao[1] <- 11L; x }), "posicao has values that are not a position 1-10", fixed = TRUE)
  expect_match(problem(function(x) { x$posicao[1] <- 0L; x }), "posicao has values that are not a position 1-10", fixed = TRUE)
  expect_match(problem(function(x) { x$celulas[1] <- -1L; x }), "celulas has NA, negative or non-whole values", fixed = TRUE)
  expect_match(problem(function(x) { x$celulas[1] <- 2.5; x }), "celulas has NA, negative or non-whole values", fixed = TRUE)
  expect_match(problem(function(x) { x$celulas[1] <- NA; x }), "celulas has NA, negative or non-whole values", fixed = TRUE)
  expect_match(problem(function(x) { x$nome[1] <- ""; x }), "nome has blank names", fixed = TRUE)
  expect_match(problem(function(x) { x$legenda[1] <- ""; x }), "legenda has blank values", fixed = TRUE)
  expect_match(problem(function(x) x[c(1, 1:nrow(x)), ]), "repeated", fixed = TRUE)
  # blank categoria, uso, jurisdicao and estado are real (8 of the 76 rows of 2025's first quarter): not a problem
  expect_equal(problem(function(x) { x$categoria <- ""; x$uso <- ""; x$estado <- ""; x }), character(0))
})

test_that("a file for another period than the one asked for is refused, so periods are never mixed", {
  expect_match(imazon_ap_check_csv(make_ap_csv(2024, 2), 2025L, 2L)$problem, "ano is not always 2025 (found: 2024)", fixed = TRUE)
  expect_match(imazon_ap_check_csv(make_ap_csv(2025, 1), 2025L, 2L)$problem, "trimestre is not always 2 (found: 1)", fixed = TRUE)
  world <- fake_imazon(ap_file = function(year, quarter) response(make_ap_csv(year, 1L)))
  expect_match(ap_problems(world), "trimestre is not always 2", fixed = TRUE)
})

test_that("too few rows, or not a CSV at all, is refused", {
  few <- function(year, quarter) response(make_ap_csv(year, quarter, mutate = function(x) x[1:10, ]))
  expect_match(ap_problems(fake_imazon(ap_file = few)), "it has 10 rows (fewer than 40)", fixed = TRUE)
  # a quarter with a short ranking is still fine (the real 2025/1 has 76 rows)
  short <- function(year, quarter) response(make_ap_csv(year, quarter, mutate = function(x) x[-(1:4), ]))
  expect_null(attr(run(fake_imazon(ap_file = short), all_rows), "partial_failures"))
  html <- function(year, quarter) response("<html><body>Just a moment...</body></html>")
  expect_match(ap_problems(fake_imazon(ap_file = html)), "not a CSV|columns that load_imazon\\(\\) reads are missing")
})

test_that("a manifest url that is not a template is refused, and so are conflicting rows", {
  rows <- all_rows
  rows$url[3] <- "https://dashboards.imazongeo.org.br/ap/api/ap/download/2025/1.csv"
  expect_match(ap_problems(fake_imazon(), rows), "is not a url with $year$ and $file_name$ after /download/", fixed = TRUE)
  rows <- rbind(all_rows, all_rows[3, ])
  rows$url[4] <- IMAZON_AP_URL
  rows$geo_level[4] <- "state"
  expect_null(attr(run(fake_imazon(), rows), "partial_failures")) # two rows of one url: fine, each echoed
  rows$url[4] <- paste0(IMAZON_AP_URL, "?x=1")
  expect_match(ap_problems(fake_imazon(), rows), "do not agree on one url", fixed = TRUE)
})

test_that("when every dataset fails the resolver stops, naming Ameaca e Pressao among them", {
  world <- fake_imazon(
    deforestation = response("", status = 500L), degradation = response("", status = 500L),
    ap_period = response("", status = 500L)
  )
  msg <- error_message(world, all_rows)
  expect_match(msg, "every dataset failed", fixed = TRUE)
  expect_match(msg, "imazon/sad_deforestation", fixed = TRUE)
  expect_match(msg, "imazon/threat_pressure", fixed = TRUE)
  # AP alone in the manifest and failing: stop, as SAD alone would
  expect_match(error_message(fake_imazon(ap_period = response("", status = 500L)), ap_row), "every dataset failed", fixed = TRUE)
})

test_that("the AP checks stand alone: Ameaca e Pressao's rows only, SAD's dashboard is not asked at all", {
  seen <- new.env()
  out <- run(fake_imazon(seen = seen), ap_row)
  expect_equal(out$dataset, "threat_pressure")
  expect_false(any(grepl("/sad/api/sad/", seen$urls)))
})
