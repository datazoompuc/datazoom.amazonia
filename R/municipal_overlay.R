# The package's one framework for relating source polygons to municipalities.
# Every polygon source goes through it (DETER, DEGRAD, SIGMINE, IBAMA), and the rules
# are the same for all of them:
#
#   1. One row per polygon-municipality pair.
#   2. Two area columns, both plain numbers in square metres, both measured
#      on the geometry in IBGE's equal-area Albers projection:
#        `source_area_m2`       the whole source polygon, before any cut. It
#                               repeats on every row of the polygon, so it is
#                               not additive across municipalities.
#        `intersection_area_m2` the part of the polygon inside the
#                               municipality of that row.
#   3. No source attribute (an area declared by the source, a production
#      figure) is ever apportioned between municipalities: the full source
#      value stays on every row.
#   4. A polygon that reaches no municipality is kept once, with missing
#      municipality fields, instead of disappearing.
#   5. Every polygon is cut with the package's municipal mesh, so that all
#      sources share one geography. When the source also declares a
#      municipality, it is kept apart (`code_muni_fonte`) and compared with
#      the one found here (municipal_divergence()); it never replaces it.
#   6. Pieces too small to count as an occurrence in a municipality are
#      flagged (`is_sliver`), never dropped.
#
# The municipal mesh is data-raw/geo_municipalities.rds: IBGE's 2020 mesh,
# simplified so that neighbouring municipalities share one boundary line and
# do not overlap (see data-raw/build_geo_municipalities.R).

# The municipality fields every source gets.
municipal_overlay_columns <- function() {
  c(
    "code_muni", "name_muni", "code_state", "abbrev_state",
    "name_state", "code_region", "name_region"
  )
}

# IBGE's equal-area Albers projection, the one IBGE itself uses to compute
# official territorial areas: central meridian -54, latitude of origin -12,
# standard parallels -2/-22, false easting/northing 5,000,000/10,000,000,
# GRS80 ellipsoid. Source: IBGE, "Malha Municipal Digital e Areas Territoriais
# 2024" (Notas metodologicas 01/2025), Appendix B. Areas measured in it match
# an ellipsoidal geodesic area to within 0.001% (measured on DEGRAD, see
# R/degrad.R).
#
# FRAGILE: hand-transcribed proj4 string, not an EPSG code. EPSG:10857
# ("SIRGAS 2000 / Brazil Albers", registered 2025-05-16) encodes the same
# parameters but resolves to NA on PROJ 9.3.1 / sf 1.0.19; re-test before
# switching. `+towgs84=0,0,0` binds the SIRGAS 2000 / GRS80 datum so inputs
# in other datums (e.g. SAD69) are transformed automatically instead of
# shifting by 60-75 m.
municipal_overlay_crs <- function() {
  sf::st_crs(
    "+proj=aea +lat_0=-12 +lon_0=-54 +lat_1=-2 +lat_2=-22 +x_0=5000000 +y_0=10000000 +ellps=GRS80 +towgs84=0,0,0 +units=m +no_defs"
  )
}

# Drops Z/M, projects to the equal-area CRS and only then repairs invalid
# geometries. The order matters: GEOS works on the plane, so a geometry
# repaired in degrees can come out of the projection invalid again, and
# st_intersection()/st_union() then stop with a TopologyException.
municipal_overlay_prepare <- function(x) {
  if (is.na(sf::st_crs(x))) {
    stop("The polygons do not have a defined CRS.", call. = FALSE)
  }
  x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  x <- sf::st_transform(x, municipal_overlay_crs())
  sf::st_make_valid(x)
}

municipal_overlay_check_municipalities <- function(municipalities) {
  missing_columns <- setdiff(municipal_overlay_columns(), names(municipalities))
  if (length(missing_columns)) {
    stop(
      "The municipal layer is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  if (anyDuplicated(municipalities$code_muni)) {
    stop("The municipal layer has repeated municipality codes.", call. = FALSE)
  }
}

# For a source without municipalities: cuts each polygon at the municipal
# boundaries.
#
# `polygons`: an sf object with one row per source polygon; `id_column` names
# a column that identifies each row (no missing values, no repeats).
# `municipalities`: an sf object with one row per municipality.
#
# `prepared = TRUE` says `polygons` already went through municipal_overlay_prepare()
# (load_ibama() does, to tell the polygons it can use from the ones it cannot), so
# they are not repaired a second time.
#
# Everything is computed in the equal-area CRS (repair, cut, areas, slivers); only the
# result is converted back, to the municipal mesh's own CRS (SIRGAS 2000 geographic,
# EPSG:4674), so that the package returns coordinates, not a projection. The areas
# stay the ones measured in Albers.
#
# Returns an sf object in the mesh's CRS with the columns of `polygons`,
# the municipality fields, `source_area_m2` and `intersection_area_m2`.
# Because each polygon row and each municipality row is unique, a
# polygon-municipality pair yields exactly one row; a piece made of several
# parts is a single multi-part geometry. Contacts along a boundary only, with
# no area, create no row. A polygon that reaches no municipality is kept once,
# with missing municipality fields and missing `intersection_area_m2`.
municipal_overlay <- function(polygons, municipalities, id_column, prepared = FALSE) {
  municipality_columns <- municipal_overlay_columns()
  municipal_overlay_check_municipalities(municipalities)
  output_crs <- sf::st_crs(municipalities)

  ids <- polygons[[id_column]]
  if (is.null(ids) || anyNA(ids) || anyDuplicated(ids)) {
    stop("Internal error: `", id_column, "` must identify each source polygon.", call. = FALSE)
  }

  if (!prepared) polygons <- municipal_overlay_prepare(polygons)
  municipalities <- municipal_overlay_prepare(municipalities[, municipality_columns])

  polygons$source_area_m2 <- as.numeric(sf::st_area(polygons))

  # suppressWarnings(): st_intersection() always warns that attributes are
  # assumed to be constant over each geometry, which is the intent here.
  intersections <- suppressWarnings(sf::st_intersection(polygons, municipalities))
  # Extract polygon components when boundary touches produce GEOMETRYCOLLECTION
  # (mixing polygons with lines/points), keeping one row per polygon-municipality pair.
  is_gc <- sf::st_geometry_type(intersections) == "GEOMETRYCOLLECTION"
  if (any(is_gc)) {
    gc_rows <- suppressWarnings(sf::st_collection_extract(intersections[is_gc, ], "POLYGON"))
    if (nrow(gc_rows)) {
      gc_rows <- stats::aggregate(
        gc_rows[, setdiff(names(gc_rows), attr(gc_rows, "sf_column")), drop = FALSE],
        by = list(.id = gc_rows[[id_column]], .muni = gc_rows$code_muni),
        FUN = function(x) x[1]
      )
      gc_rows$.id <- NULL
      gc_rows$.muni <- NULL
    }
    intersections <- rbind(intersections[!is_gc, ], gc_rows)
  }
  intersections$intersection_area_m2 <- as.numeric(sf::st_area(intersections))
  intersections <- intersections[
    !is.na(intersections$intersection_area_m2) & intersections$intersection_area_m2 > 0,
  ]
  intersections$is_sliver <- intersections$intersection_area_m2 < 1000 |
    intersections$intersection_area_m2 < 0.001 * intersections$source_area_m2

  unmatched <- polygons[!polygons[[id_column]] %in% intersections[[id_column]], ]
  if (nrow(unmatched)) {
    for (column in municipality_columns) {
      unmatched[[column]] <- municipalities[[column]][NA_integer_]
    }
    unmatched$intersection_area_m2 <- NA_real_
    unmatched$is_sliver <- NA
    intersections <- rbind(intersections, unmatched)
  }

  sf::st_transform(intersections, output_crs)
}

# For a source that declares a municipality for each polygon: TRUE where the
# municipality found by the overlay differs from the declared one, FALSE where
# they agree, NA where either is missing (a polygon outside the mesh, or a
# source row without a declared code).
municipal_divergence <- function(code_muni, code_muni_fonte) {
  as.numeric(code_muni) != as.numeric(code_muni_fonte)
}
