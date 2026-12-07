# Offline, synthetic-data test (no network; runs on CRAN and CI).
#
# load_deter() treatment (R/deter.R): the municipality overlay returns one row
# per alert-municipality pair, with `area` (the piece inside the municipality)
# and `alert_area` (the full alert, repeated), and keeps alerts that reach no
# municipality with missing municipality fields.
#
# The real DETER archives are hundreds of MB, so these tests mock
# external_download() (same convention as test-sigmine.R) with three tiny
# alerts and two adjacent 2x2-degree municipalities, A (lon -61..-59) and
# B (lon -59..-57), both lat -6..-4:
#   alert 1: inside A
#   alert 2: crosses the A/B boundary
#   alert 3: outside both municipalities (lon -50)
#
# The municipal fixture carries the same columns as the package's
# geo_municipalities layer, i.e. more than the three load_deter() keeps: the
# unmatched alert used to make the rbind() fail on those extra columns.

deter_square <- function(x, y, d = 0.1) {
  sf::st_polygon(list(rbind(
    c(x, y), c(x + d, y), c(x + d, y + d), c(x, y + d), c(x, y)
  )))
}

deter_fixture <- function() {
  sf::st_sf(
    CLASSNAME = c("DESMATAMENTO_CR", "DEGRADACAO", "MINERACAO"),
    VIEW_DATE = as.Date(c("2026-01-10", "2026-02-10", "2026-03-10")),
    UUID = c("u1", "u2", "u3"),
    geometry = sf::st_sfc(
      deter_square(-60.5, -5.5),
      deter_square(-59.2, -5.5, d = 0.4),
      deter_square(-50.0, -5.0),
      crs = 4674
    )
  )
}

deter_municipality_fixture <- function() {
  box_a <- sf::st_polygon(list(rbind(c(-61, -6), c(-59, -6), c(-59, -4), c(-61, -4), c(-61, -6))))
  box_b <- sf::st_polygon(list(rbind(c(-59, -6), c(-57, -6), c(-57, -4), c(-59, -4), c(-59, -6))))
  sf::st_sf(
    code_muni = c(1100015, 1100023),
    name_muni = c("Muni A", "Muni B"),
    code_state = 11,
    abbrev_state = "RO",
    name_state = "Rondonia",
    code_region = 1,
    name_region = "Norte",
    geom = sf::st_sfc(box_a, box_b, crs = 4674)
  )
}

local_deter_mock <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    external_download = function(dataset, source, ...) {
      if (identical(dataset, "geo_municipalities")) {
        deter_municipality_fixture()
      } else {
        deter_fixture()
      }
    },
    .package = "datazoom.amazonia",
    .env = env
  )
}

test_that("an alert outside every municipality is kept with missing municipality fields", {
  local_deter_mock()
  out <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  expect_s3_class(out, "sf")
  outside <- out[out$source_uuid == "u3", ]
  expect_equal(nrow(outside), 1)
  expect_true(is.na(outside$municipality))
  expect_true(is.na(outside$municipality_code))
  expect_true(is.na(outside$state))
  expect_true(is.na(outside$area))
  expect_gt(as.numeric(outside$alert_area), 0)
})

test_that("one row per alert-municipality pair, full alert area repeated", {
  local_deter_mock()
  out <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  expect_equal(nrow(out), 4)
  expect_equal(anyDuplicated(paste(out$alert_id, out$municipality_code)), 0L)

  crossing <- out[out$source_uuid == "u2", ]
  expect_setequal(crossing$municipality, c("Muni A", "Muni B"))
  expect_equal(length(unique(crossing$alert_area)), 1)
  expect_equal(sum(as.numeric(crossing$area)), as.numeric(crossing$alert_area[1]), tolerance = 1e-6)

  inside <- out[out$source_uuid == "u1", ]
  expect_equal(inside$municipality, "Muni A")
  expect_equal(as.numeric(inside$area), as.numeric(inside$alert_area), tolerance = 1e-6)
})

test_that("pt: column names", {
  local_deter_mock()
  out <- load_deter("deter_amz", raw_data = FALSE, language = "pt")

  expect_true(all(c("data", "municipio", "cod_municipio", "uf", "tipo_de_alerta",
                    "area", "area_alerta") %in% names(out)))
})
