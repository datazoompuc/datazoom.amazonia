# Shared municipal overlay for the polygon sources (DEGRAD, SIGMINE): cuts
# each source polygon at municipal boundaries and returns one row per
# polygon-municipality pair, with the area of the piece inside the
# municipality. Nothing here apportions a source attribute (an area declared
# by the source, a production figure) between municipalities: the caller keeps
# the full source value on every row, and those repeated values are not
# additive.

# The municipality fields every overlay returns.
municipal_overlay_columns <- function() {
  c(
    "code_muni", "name_muni", "code_state", "abbrev_state",
    "name_state", "code_region", "name_region"
  )
}

# IBGE's equal-area Albers projection, the one IBGE itself uses to compute
# official territorial areas (see the long note above operation_crs in
# R/deter.R for the source and the reason a proj4 string is used instead of
# an EPSG code).
municipal_overlay_crs <- function() {
  sf::st_crs(
    "+proj=aea +lat_0=-12 +lon_0=-54 +lat_1=-2 +lat_2=-22 +x_0=5000000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"
  )
}

# Drops Z/M, projects to the equal-area CRS and only then repairs invalid
# geometries. The order matters: GEOS works on the plane, so a geometry
# repaired in degrees can come out of the projection invalid again, and
# st_intersection()/st_union() then stop with a TopologyException.
municipal_overlay_prepare <- function(x) {
  x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  x <- sf::st_transform(x, municipal_overlay_crs())
  sf::st_make_valid(x)
}

# `polygons`: an sf object with one row per source feature; `id_column` names
# a column that identifies each row (no missing values, no repeats).
# `municipalities`: an sf object with one row per municipality.
#
# Returns an sf object in the equal-area CRS with the columns of `polygons`,
# the municipality fields and `intersection_area_m2` (numeric, square metres).
# Because each polygon row and each municipality row is unique, a
# polygon-municipality pair yields exactly one row; a piece made of several
# parts is a single multi-part geometry. Contacts along a boundary only, with
# no area, create no row. A polygon that reaches no municipality is kept once,
# with missing municipality fields and missing `intersection_area_m2`.
municipal_overlay <- function(polygons, municipalities, id_column) {
  municipality_columns <- municipal_overlay_columns()

  if (is.na(sf::st_crs(polygons))) {
    stop("The source polygons do not have a defined CRS.", call. = FALSE)
  }
  if (is.na(sf::st_crs(municipalities))) {
    stop("The municipal layer does not have a defined CRS.", call. = FALSE)
  }
  missing_municipality_columns <- setdiff(municipality_columns, names(municipalities))
  if (length(missing_municipality_columns)) {
    stop(
      "The municipal layer is missing required columns: ",
      paste(missing_municipality_columns, collapse = ", "),
      call. = FALSE
    )
  }
  ids <- polygons[[id_column]]
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids)) {
    stop("Internal error: `", id_column, "` must identify each source polygon.", call. = FALSE)
  }
  if (anyDuplicated(municipalities$code_muni)) {
    stop("The municipal layer has repeated municipality codes.", call. = FALSE)
  }

  polygons <- municipal_overlay_prepare(polygons)
  municipalities <- municipal_overlay_prepare(municipalities[, municipality_columns])

  # suppressWarnings(): st_intersection() always warns that attributes are
  # assumed to be constant over each geometry, which is the intent here.
  intersections <- suppressWarnings(sf::st_intersection(polygons, municipalities))
  intersections$intersection_area_m2 <- as.numeric(sf::st_area(intersections))
  intersections <- intersections[
    !is.na(intersections$intersection_area_m2) & intersections$intersection_area_m2 > 0,
  ]

  unmatched <- polygons[!polygons[[id_column]] %in% intersections[[id_column]], ]
  if (nrow(unmatched)) {
    for (column in municipality_columns) {
      unmatched[[column]] <- municipalities[[column]][NA_integer_]
    }
    unmatched$intersection_area_m2 <- NA_real_
    intersections <- rbind(intersections, unmatched)
  }

  intersections
}
