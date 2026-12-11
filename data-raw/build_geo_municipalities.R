# Builds data-raw/geo_municipalities.rds, the municipal mesh every spatial
# function of the package downloads (source = "internal", dataset =
# "geo_municipalities" in the manifest).
#
# The mesh is IBGE's 2020 municipal mesh as distributed by geobr, simplified
# here in a way that keeps neighbouring municipalities sharing one and the
# same boundary line. geobr's own `simplified = TRUE` mesh simplifies each
# municipality on its own, so the two sides of a boundary become two different
# lines that cross each other: 13,642 of the 16,284 pairs of neighbouring
# municipalities overlapped, 1,115 km2 in total, and a polygon lying on such a
# strip was counted in both municipalities. The full mesh has no overlaps but
# weighs 205 MB, above GitHub's 100 MB limit for a file in a repository.
#
# Method: the boundaries of all municipalities are merged into one network of
# lines, so that a boundary shared by two municipalities exists once. Each
# line is simplified once (Douglas-Peucker, 100 m, the tolerance geobr uses),
# and the municipalities are rebuilt as the faces of the simplified network.
# Measured 2026-12-08 on the result: 5,570 of 5,570 municipalities, 14.7 MB,
# 0 overlapping pairs out of 16,472 neighbouring pairs; municipal area differs
# from the full mesh by 0.04% (median), 0.44% (99th percentile), 2.5% at most,
# and by more than 1% in 3 municipalities.
#
# Needs sf, dplyr and geobr. Takes about 2 minutes once the full mesh is read.

tolerance_m <- 100

# IBGE's equal-area Albers projection (see municipal_overlay_crs() in
# R/municipal_overlay.R). The tolerance is a distance, so the simplification
# has to happen in a projected CRS, in metres.
albers <- sf::st_crs(
  "+proj=aea +lat_0=-12 +lon_0=-54 +lat_1=-2 +lat_2=-22 +x_0=5000000 +y_0=10000000 +ellps=GRS80 +units=m +no_defs"
)

as_multipolygon <- function(x) {
  sf::st_cast(sf::st_collection_extract(sf::st_make_valid(x), "POLYGON"), "MULTIPOLYGON")
}

# `full`: the unsimplified municipal mesh, one row per municipality, with the
# column `abbrev_state`. Returns the same rows and columns with simplified
# geometries, in the CRS of `full`.
simplify_preserving_topology <- function(full, tolerance) {
  geometry <- as_multipolygon(sf::st_transform(sf::st_geometry(full), albers))
  neighbours <- sf::st_intersects(geometry)

  # One state at a time: the boundary network of the whole country does not
  # fit in memory. Each state is processed together with the municipalities of
  # other states that touch it, so that an interstate boundary is split at the
  # same nodes, and simplified into the same line, from both sides.
  rebuilt <- lapply(sort(unique(full$abbrev_state)), function(state) {
    own <- which(full$abbrev_state == state)
    used <- sort(unique(c(own, unlist(neighbours[own]))))
    local_geometry <- geometry[used]

    # st_union() of the boundary lines nodes them: a shared boundary becomes
    # one line. st_line_merge() then joins the segments between two nodes
    # into one arc, which is what gets simplified.
    network <- sf::st_union(sf::st_cast(local_geometry, "MULTILINESTRING"))
    arcs <- sf::st_cast(sf::st_line_merge(network), "LINESTRING")
    arcs <- sf::st_simplify(arcs, preserveTopology = TRUE, dTolerance = tolerance)

    # The faces of the simplified network are the simplified municipalities.
    # Each face belongs to the municipality of the full mesh that contains a
    # point inside the face.
    faces <- sf::st_polygonize(sf::st_union(arcs))
    faces <- sf::st_cast(sf::st_collection_extract(faces, "POLYGON"), "POLYGON")
    owner <- sf::st_intersects(sf::st_point_on_surface(faces), local_geometry)
    owner <- vapply(owner, function(i) if (length(i)) used[i[1]] else NA_integer_, integer(1))

    keep <- !is.na(owner) & owner %in% own
    faces <- sf::st_sf(row = owner[keep], geom = faces[keep])
    dplyr::summarise(dplyr::group_by(faces, row), .groups = "drop")
  })
  rebuilt <- do.call(rbind, rebuilt)

  if (nrow(rebuilt) != nrow(full) || anyDuplicated(rebuilt$row)) {
    stop("The simplified mesh does not have exactly one polygon per municipality.")
  }

  rebuilt <- rebuilt[order(rebuilt$row), ]
  simplified <- sf::st_transform(as_multipolygon(sf::st_geometry(rebuilt)), sf::st_crs(full))
  sf::st_sf(sf::st_drop_geometry(full), geom = simplified)
}

if (sys.nframe() == 0) {
  # If geobr cannot list the available years (it happened on 2026-12-08), the
  # same files are at
  # https://www.ipea.gov.br/geobr/data_gpkg/municipality/2020/<state code>municipality_2020.gpkg
  full <- geobr::read_municipality(year = 2020, simplified = FALSE)

  geo_municipalities <- simplify_preserving_topology(full, tolerance_m)

  saveRDS(geo_municipalities, "./data-raw/geo_municipalities.rds", compress = "bzip2")
}
