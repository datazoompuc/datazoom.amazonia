# tests/testthat/test-imazon-resolver.R
#
# Offline unit tests for actions/scrapers/resolve_imazon.R.
# Verifies Google Drive ID parsing, sf object validation, MD5/trashed guards,
# and column parity against R/imazon.R.

pkg_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
actions_dir <- file.path(pkg_root, "actions")

skip_if_not(
  dir.exists(actions_dir),
  "actions/ not present (stripped build, e.g. installed package or CRAN tarball)"
)
skip_if_not_installed("googledrive")
skip_if_not_installed("sf")

resolver_env <- new.env(parent = globalenv())
source(file.path(actions_dir, "scrapers", "resolve_imazon.R"), local = resolver_env)

make_imazon_sf <- function(front = "Front_2020",
                           values = 0:3,
                           codes = c("1100015", "1100023", "1200013", "1200054"),
                           drop = character(0)) {
  square <- function(i) sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0))))
  d <- tibble::tibble(
    NM_MUNICIP = paste("Municipio", seq_along(codes)),
    CD_GEOCMU = codes,
    Area = 100,
    UF = "RO"
  )
  for (f in front) d[[f]] <- values
  d <- d[, setdiff(names(d), drop), drop = FALSE]
  sf::st_sf(d, geometry = sf::st_sfc(lapply(seq_along(codes), square), crs = 4674))
}

save_rds_tmp <- function(x) {
  f <- tempfile(fileext = ".rds")
  saveRDS(x, f)
  f
}

imazon_rows <- function(url = "https://docs.google.com/uc?export=download&id=1JHc2J_U8VXHVuWVsi8wVBnNzZ37y1ehv") {
  tibble::tibble(
    survey = "imazon",
    dataset = "imazon_shp",
    geo_level = NA_character_,
    year = NA_character_,
    url = url
  )
}

test_that("imazon_extract_drive_id handles valid Drive links and stops on invalid ones", {
  expect_equal(
    resolver_env$imazon_extract_drive_id("https://docs.google.com/uc?export=download&id=1JHc2J_U8VXHVuWVsi8wVBnNzZ37y1ehv"),
    "1JHc2J_U8VXHVuWVsi8wVBnNzZ37y1ehv"
  )
  expect_equal(
    resolver_env$imazon_extract_drive_id("https://drive.google.com/file/d/ABC_123/view"),
    "ABC_123"
  )
  expect_error(resolver_env$imazon_extract_drive_id("https://example.org/imazon.rds"), "not a Google Drive URL")
})

test_that("imazon_check_object validates sf structure, columns, and Front_2020 values", {
  good <- resolver_env$imazon_check_object(make_imazon_sf())
  expect_length(good$problem, 0L)
  expect_equal(good$year, 2020L)

  expect_match(resolver_env$imazon_check_object(data.frame(a = 1))$problem, "does not hold an sf object")
  expect_match(resolver_env$imazon_check_object(make_imazon_sf(drop = "Area"))$problem, "missing column")
  expect_match(
    paste(resolver_env$imazon_check_object(make_imazon_sf(front = "Front_2024"))$problem, collapse = "; "),
    "loader must be updated"
  )
  expect_match(resolver_env$imazon_check_object(make_imazon_sf(values = c(0, 1, 2, 9)))$problem, "values outside 0 to 3")
  expect_match(resolver_env$imazon_check_object(make_imazon_sf(codes = c("1100015", "bad", "1200013", "1200054")))$problem, "non-numeric")
})

test_that("resolve_imazon verifies Drive metadata, MD5, and sf .rds offline", {
  expect_error(resolver_env$resolve_imazon(), "no manifest rows tagged")
  expect_error(resolver_env$resolve_imazon(tibble::tibble()), "no manifest rows tagged")

  rds_fixture <- save_rds_tmp(make_imazon_sf())
  on.exit(unlink(rds_fixture), add = TRUE)
  fixture_md5 <- unname(tools::md5sum(rds_fixture))

  res <- resolver_env$resolve_imazon(
    rows = imazon_rows(),
    meta_fn = function(id) list(name = "imazon.rds", size = "1024", md5 = fixture_md5, trashed = FALSE),
    download_fn = function(id, dest) file.copy(rds_fixture, dest, overwrite = TRUE)
  )

  expect_equal(nrow(res), 1L)
  expect_equal(res$survey, "imazon")
  expect_equal(res$dataset, "imazon_shp")
  expect_equal(res$available_time, "2020")
  expect_equal(res$version, fixture_md5)
  expect_equal(res$resolver, "imazon")

  expect_error(
    resolver_env$resolve_imazon(
      rows = imazon_rows(),
      meta_fn = function(id) list(md5 = fixture_md5, trashed = TRUE),
      download_fn = function(id, dest) file.copy(rds_fixture, dest, overwrite = TRUE)
    ),
    "trashed"
  )

  expect_error(
    resolver_env$resolve_imazon(
      rows = imazon_rows(),
      meta_fn = function(id) list(md5 = "00000000000000000000000000000000", trashed = FALSE),
      download_fn = function(id, dest) file.copy(rds_fixture, dest, overwrite = TRUE)
    ),
    "MD5 mismatch"
  )
})

test_that("IMAZON_COLUMNS and IMAZON_LOADER_FRONT stay aligned with R/imazon.R", {
  imazon_src <- paste(readLines(file.path(pkg_root, "R", "imazon.R"), warn = FALSE), collapse = "\n")
  for (col in c(resolver_env$IMAZON_COLUMNS, resolver_env$IMAZON_LOADER_FRONT)) {
    expect_match(imazon_src, col, fixed = TRUE)
  }
})
