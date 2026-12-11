# Offline, synthetic-data test (no network; runs on CRAN and CI).
#
# load_deter() treatment (R/deter.R). Every dataset returns one row per
# alert-municipality pair, with `intersection_area_m2` (the part inside the
# municipality; `area` is the same value as a units object) and
# `source_area_m2` (the whole alert, repeated). How the municipality is found
# depends on the source:
#   - deter_pantanal / deter_non_forest carry no municipality: each alert is
#     cut with the package's municipal mesh (municipal_overlay());
#   - deter_amz / deter_cerrado are published already cut by municipality,
#     with its code in GEOCODIBGE: the source's cut is used
#     (municipal_fields_from_code()) and nothing is intersected.
#
# The real DETER archives are hundreds of MB, so these tests mock
# external_download() (same convention as test-sigmine.R) with tiny alerts and
# two adjacent 2x2-degree municipalities, A (lon -61..-59) and B (lon
# -59..-57), both lat -6..-4.
#
# The municipal fixture carries the same columns as the package's
# geo_municipalities layer.

deter_square <- function(x, y, d = 0.1) {
  sf::st_polygon(list(rbind(
    c(x, y), c(x + d, y), c(x + d, y + d), c(x, y + d), c(x, y)
  )))
}

# A source without municipalities (columns as in deter_pantanal):
#   alert 1: inside A
#   alert 2: crosses the A/B boundary
#   alert 3: outside both municipalities (lon -50)
deter_fixture <- function() {
  sf::st_sf(
    CLASS_NAME = c("desmatamento", "cicatriz de queimada", "mineracao"),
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

# A source already cut by municipality (columns as in deter_amz):
#   rows 1 and 2: the two parts of one alert, on each side of the A/B boundary
#   row 3: lies inside A, but the source declares B
#   row 4: declares a municipality the municipal layer does not have
deter_source_cut_fixture <- function() {
  sf::st_sf(
    CLASSNAME = c("DESMATAMENTO_CR", "DESMATAMENTO_CR", "DEGRADACAO", "MINERACAO"),
    VIEW_DATE = as.Date(c("2026-01-10", "2026-01-10", "2026-02-10", "2026-03-10")),
    AREAMUNKM = c(1, 1, 1, 1),
    MUNICIPALI = c("Muni A", "Muni B", "Muni B", "Muni C"),
    GEOCODIBGE = c("1100015", "1100023", "1100023", "1100999"),
    UF = "RO",
    geometry = sf::st_sfc(
      deter_square(-59.2, -5.5, d = 0.2),
      deter_square(-59.0, -5.5, d = 0.2),
      deter_square(-60.5, -5.5),
      deter_square(-58.0, -5.0),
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

local_deter_mock <- function(alerts = deter_fixture(), env = parent.frame()) {
  testthat::local_mocked_bindings(
    external_download = function(dataset, source, ...) {
      if (identical(dataset, "geo_municipalities")) {
        deter_municipality_fixture()
      } else {
        alerts
      }
    },
    .package = "datazoom.amazonia",
    .env = env
  )
}

test_that("an alert outside every municipality is kept with missing municipality fields", {
  local_deter_mock()
  out <- load_deter("deter_pantanal", raw_data = FALSE, language = "eng")

  expect_s3_class(out, "sf")
  outside <- out[out$source_uuid == "u3", ]
  expect_equal(nrow(outside), 1)
  expect_true(is.na(outside$municipality))
  expect_true(is.na(outside$municipality_code))
  expect_true(is.na(outside$state))
  expect_true(is.na(outside$area))
  expect_true(is.na(outside$intersection_area_m2))
  expect_gt(outside$source_area_m2, 0)
})

test_that("one row per alert-municipality pair, whole alert area repeated", {
  local_deter_mock()
  out <- load_deter("deter_pantanal", raw_data = FALSE, language = "eng")

  expect_equal(nrow(out), 4)
  expect_equal(anyDuplicated(paste(out$alert_id, out$municipality_code)), 0L)
  expect_equal(out$alert_type[out$source_uuid == "u1"], "desmatamento")

  crossing <- out[out$source_uuid == "u2", ]
  expect_setequal(crossing$municipality, c("Muni A", "Muni B"))
  expect_equal(length(unique(crossing$source_area_m2)), 1)
  expect_equal(sum(crossing$intersection_area_m2), crossing$source_area_m2[1], tolerance = 1e-6)
  expect_equal(as.numeric(crossing$area), crossing$intersection_area_m2)

  inside <- out[out$source_uuid == "u1", ]
  expect_equal(inside$municipality, "Muni A")
  expect_equal(inside$intersection_area_m2, inside$source_area_m2, tolerance = 1e-6)
})

test_that("a source already cut by municipality keeps the source's municipality", {
  local_deter_mock(deter_source_cut_fixture())
  out <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  # One output row per source row: nothing is cut or dropped.
  expect_equal(nrow(out), 4)
  expect_equal(out$alert_id, 1:4)
  expect_equal(out$municipality_code, c(1100015, 1100023, 1100023, 1100999))
  expect_equal(out$municipality, c("Muni A", "Muni B", "Muni B", NA))
  expect_equal(out$state, c("RO", "RO", "RO", NA))

  # The piece is measured; the whole alert is unknown at the source.
  expect_true(all(out$intersection_area_m2 > 0))
  expect_equal(as.numeric(out$area), out$intersection_area_m2)
  expect_true(all(is.na(out$source_area_m2)))
  expect_false("source_uuid" %in% names(out))
})

test_that("pt: column names", {
  local_deter_mock()
  out <- load_deter("deter_pantanal", raw_data = FALSE, language = "pt")

  expect_true(all(c("data", "municipio", "cod_municipio", "uf", "tipo_de_alerta",
                    "area", "area_fonte_m2", "area_intersecao_m2", "id_alerta") %in% names(out)))
})

test_that("eng: both treatments return the same columns, apart from the source id", {
  local_deter_mock()
  overlay <- load_deter("deter_pantanal", raw_data = FALSE, language = "eng")
  local_deter_mock(deter_source_cut_fixture())
  source_cut <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  expect_equal(setdiff(names(overlay), "source_uuid"), names(source_cut))
  expect_equal(sf::st_crs(overlay), sf::st_crs(source_cut))
})
