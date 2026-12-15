# raster_municipal_extract() / raster_cell_shares() (R/raster_overlay.R) and
# the PRODES block aggregation that feeds them.

two_munis <- function() {
  # two municipalities splitting a 2 x 2 degree square at x = 0.5, so the
  # cells of the left column are cut in half
  sq <- function(x0, x1) sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 2), c(x0, 2), c(x0, 0))))
  sf::st_sf(
    code_muni = c(1, 2), name_muni = c("A", "B"),
    code_state = 15, abbrev_state = "PA", name_state = "Para",
    code_region = 1, name_region = "Norte",
    geometry = sf::st_sfc(sq(0, 0.5), sq(0.5, 2), crs = 4326)
  )
}

test_that("fun = 'sum' splits a cut cell by the exact fraction and conserves the total", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2, crs = "EPSG:4326", vals = c(1, 2, 3, 4))
  out <- raster_municipal_extract(r, two_munis(), fun = "sum")
  expect_equal(out$code_muni, c(1, 2))
  expect_equal(out$lyr.1, c(0.5 * 1 + 0.5 * 3, 0.5 * 1 + 2 + 0.5 * 3 + 4), tolerance = 1e-3)
  expect_equal(sum(out$lyr.1), sum(1:4), tolerance = 1e-3)
})

test_that("fun = 'mean' equals the mean rebuilt from raster_cell_shares()", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2, crs = "EPSG:4326", vals = c(1, 2, NA, 4))
  munis <- two_munis()
  treated <- raster_municipal_extract(r, munis, fun = "mean")
  shares <- raster_cell_shares(r, munis)
  rebuilt <- sapply(split(shares, shares$code_muni), function(s) {
    ok <- !is.na(s$lyr.1)
    sum(s$lyr.1[ok] * s$cell_share[ok]) / sum(s$cell_share[ok])
  })
  expect_equal(unname(rebuilt), treated$lyr.1, tolerance = 1e-6)
  # cell shares of an interior cell add up to 1 across municipalities
  expect_equal(sum(shares$cell_share[shares$cell_id == 1]), 1, tolerance = 1e-4)
})

test_that("PRODES block aggregation keeps marked pixels of blocks that touch NA", {
  skip_if_not_installed("terra")
  # 60 x 30 pixels: not a multiple of the (40, 20) block, and the right third
  # is NA, as outside the Legal Amazon
  m <- terra::rast(nrows = 60, ncols = 30, xmin = -60, xmax = -59.99193, ymin = -5, ymax = -4.98386, crs = "EPSG:4674", vals = 1)
  m[, 21:30] <- NA
  truth <- terra::global(m * terra::cellSize(m, unit = "km"), "sum", na.rm = TRUE)[[1]]
  block <- c(40, 20)
  a <- terra::aggregate(m, fact = block, fun = "sum", na.rm = TRUE)
  got <- terra::global(a * terra::cellSize(a, unit = "km") / prod(block), "sum", na.rm = TRUE)[[1]]
  expect_equal(got, truth, tolerance = 1e-4)
  # the old rule (mean, no na.rm) loses every block touching NA or padding
  old <- terra::aggregate(m, fact = block, fun = "mean")
  lost <- terra::global(old * terra::cellSize(old, unit = "km"), "sum", na.rm = TRUE)[[1]]
  expect_lt(lost, truth)
})
