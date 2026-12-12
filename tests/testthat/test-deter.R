# Offline, synthetic-data test (no network; runs on CRAN and CI).
#
# load_deter() treatment (R/deter.R). Every product is cut with the package's
# municipal mesh (municipal_overlay()), giving one row per
# alert-municipality pair with `intersection_area_m2` (the part inside the
# municipality; `area` is the same value as a units object), `source_area_m2`
# (the whole source polygon, repeated) and `is_sliver`. deter_amz and
# deter_cerrado also declare INPE's municipality for each row (GEOCODIBGE),
# kept as `code_muni_source` and compared in `muni_divergent`.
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

# A source that declares INPE's municipality (columns as in deter_amz):
#   row f1: inside A, declared A
#   row f2: inside A, declared B (INPE's boundary differs from the mesh)
#   row f3: crosses into B by a sliver, declared A
#   row f4: outside both municipalities, declared B
deter_declared_fixture <- function() {
  sf::st_sf(
    FID = c("1_hist", "2_hist", "3_curr", "4_curr"),
    CLASSNAME = c("DESMATAMENTO_CR", "DESMATAMENTO_CR", "DEGRADACAO", "MINERACAO"),
    VIEW_DATE = as.Date(c("2026-01-10", "2026-01-10", "2026-02-10", "2026-03-10")),
    AREAMUNKM = c(1, 1, 1, 1),
    GEOCODIBGE = c("1100015", "1100023", "1100015", "1100023"),
    UF = "RO",
    geometry = sf::st_sfc(
      deter_square(-60.5, -5.5),
      deter_square(-60.0, -5.5),
      deter_square(-59.2, -5.5, d = 0.2 + 1e-5),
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
  outside <- out[out$alert_id == "u3", ]
  expect_equal(nrow(outside), 1)
  expect_true(is.na(outside$municipality))
  expect_true(is.na(outside$municipality_code))
  expect_true(is.na(outside$state))
  expect_true(is.na(outside$area))
  expect_true(is.na(outside$intersection_area_m2))
  expect_true(is.na(outside$is_sliver))
  expect_gt(outside$source_area_m2, 0)
})

test_that("one row per alert-municipality pair, whole alert area repeated", {
  local_deter_mock()
  out <- load_deter("deter_pantanal", raw_data = FALSE, language = "eng")

  expect_equal(nrow(out), 4)
  expect_equal(anyDuplicated(paste(out$alert_id, out$municipality_code)), 0L)
  expect_equal(out$alert_type[out$alert_id == "u1"], "desmatamento")

  crossing <- out[out$alert_id == "u2", ]
  expect_setequal(crossing$municipality, c("Muni A", "Muni B"))
  expect_equal(length(unique(crossing$source_area_m2)), 1)
  expect_equal(sum(crossing$intersection_area_m2), crossing$source_area_m2[1], tolerance = 1e-6)
  expect_equal(as.numeric(crossing$area), crossing$intersection_area_m2)
  expect_false(any(crossing$is_sliver))

  inside <- out[out$alert_id == "u1", ]
  expect_equal(inside$municipality, "Muni A")
  expect_equal(inside$intersection_area_m2, inside$source_area_m2, tolerance = 1e-6)

  # No municipality is declared by these products.
  expect_true(all(is.na(out$code_muni_source)))
  expect_true(all(is.na(out$muni_divergent)))
})

test_that("the declared municipality is kept apart and compared, never used in place of the mesh", {
  local_deter_mock(deter_declared_fixture())
  out <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  expect_equal(anyDuplicated(paste(out$alert_id, out$municipality_code)), 0L)
  expect_setequal(unique(out$alert_id), c("1_hist", "2_hist", "3_curr", "4_curr"))

  agree <- out[out$alert_id == "1_hist", ]
  expect_equal(agree$municipality_code, 1100015)
  expect_equal(agree$code_muni_source, 1100015)
  expect_false(agree$muni_divergent)

  # The mesh decides the municipality; the declared one stays in its column.
  differ <- out[out$alert_id == "2_hist", ]
  expect_equal(differ$municipality_code, 1100015)
  expect_equal(differ$code_muni_source, 1100023)
  expect_true(differ$muni_divergent)

  # A row that crosses into B by a sliver: two rows, the B one flagged.
  sliver <- out[out$alert_id == "3_curr", ]
  expect_equal(nrow(sliver), 2)
  expect_false(sliver$is_sliver[sliver$municipality_code == 1100015])
  expect_true(sliver$is_sliver[sliver$municipality_code == 1100023])
  expect_true(sliver$muni_divergent[sliver$municipality_code == 1100023])
  expect_equal(sum(sliver$intersection_area_m2), sliver$source_area_m2[1], tolerance = 1e-6)

  # Outside the mesh: kept, with the declared code and no comparison.
  outside <- out[out$alert_id == "4_curr", ]
  expect_equal(nrow(outside), 1)
  expect_true(is.na(outside$municipality_code))
  expect_equal(outside$code_muni_source, 1100023)
  expect_true(is.na(outside$muni_divergent))
})

test_that("a missing GEOCODIBGE column in deter_amz warns", {
  fixture <- deter_declared_fixture()
  fixture$GEOCODIBGE <- NULL
  local_deter_mock(fixture)
  expect_warning(
    out <- load_deter("deter_amz", raw_data = FALSE, language = "eng"),
    "GEOCODIBGE"
  )
  expect_true(all(is.na(out$code_muni_source)))
})

test_that("pt: column names", {
  local_deter_mock(deter_declared_fixture())
  out <- load_deter("deter_amz", raw_data = FALSE, language = "pt")

  expect_true(all(c("data", "municipio", "cod_municipio", "uf", "tipo_de_alerta",
                    "cod_municipio_fonte", "divergencia_municipio", "area",
                    "area_fonte_m2", "area_intersecao_m2", "e_lasca",
                    "id_alerta") %in% names(out)))
})

test_that("eng: every product returns the same columns", {
  local_deter_mock()
  whole_alerts <- load_deter("deter_pantanal", raw_data = FALSE, language = "eng")
  local_deter_mock(deter_declared_fixture())
  declared <- load_deter("deter_amz", raw_data = FALSE, language = "eng")

  expect_equal(names(whole_alerts), names(declared))
  expect_equal(sf::st_crs(whole_alerts), sf::st_crs(declared))
})
