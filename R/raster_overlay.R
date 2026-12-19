# Shared municipal zonal extraction for raster sources (PRODES, TerraClimate).
# Joins extracted summaries back to municipalities by `ID` rather than
# positional binding, so filtering or reordering `municipalities` never
# misaligns rows.
#
# Each cell counts by the exact fraction of it inside the municipality
# (`exact = TRUE`), the same fraction raster_cell_shares() returns as
# `cell_share`: `fun = "sum"` gives sum(value * fraction), so a cell cut by a
# boundary is split between the municipalities in proportion to the part of
# it inside each one (the right rule for an area, PRODES); `fun = "mean"` gives
# sum(value * fraction) / sum(fraction) over non-missing cells (the right rule
# for a per-area quantity such as a temperature or a depth in mm,
# TerraClimate). terra's `weights = TRUE` only approximates the fraction, so a
# mean rebuilt from `cell_share` would not reproduce it, and summed fractions
# would not add up to the whole cell. In longitude/latitude the fraction is a
# fraction of the cell, not an area: cells are not weighted by their size,
# which changes by under 1% across the latitudes a municipality spans.

raster_municipal_extract <- function(raster,
                                     municipalities,
                                     fun = c("sum", "mean"),
                                     na.rm = TRUE) {
  fun <- match.arg(fun)
  municipal_overlay_check_municipalities(municipalities)

  if (is.na(sf::st_crs(municipalities))) {
    stop("The municipal layer does not have a defined CRS.", call. = FALSE)
  }

  r_crs <- terra::crs(raster)
  if (!is.na(r_crs) && nzchar(r_crs)) {
    municipalities <- sf::st_transform(municipalities, r_crs)
  }

  extracted <- terra::extract(
    raster,
    terra::vect(municipalities),
    fun = match.fun(fun),
    exact = TRUE,
    na.rm = na.rm
  )

  muni_df <- sf::st_drop_geometry(municipalities)
  idx <- match(extracted$ID, seq_len(nrow(muni_df)))
  value_cols <- setdiff(names(extracted), "ID")

  out <- dplyr::bind_cols(
    muni_df[idx, , drop = FALSE],
    extracted[, value_cols, drop = FALSE]
  )
  tibble::as_tibble(out)
}

# Cell-level municipal shares for raster sources (e.g., TerraClimate): returns
# one row per municipality-cell pair with `cell_id` and `cell_share` (fraction
# of the cell inside the municipality).
raster_cell_shares <- function(raster, municipalities) {
  municipal_overlay_check_municipalities(municipalities)

  if (is.na(sf::st_crs(municipalities))) {
    stop("The municipal layer does not have a defined CRS.", call. = FALSE)
  }

  r_crs <- terra::crs(raster)
  if (!is.na(r_crs) && nzchar(r_crs)) {
    municipalities <- sf::st_transform(municipalities, r_crs)
  }

  extracted <- terra::extract(
    raster,
    terra::vect(municipalities),
    cells = TRUE,
    exact = TRUE
  )

  muni_df <- sf::st_drop_geometry(municipalities)
  idx <- match(extracted$ID, seq_len(nrow(muni_df)))
  extracted$code_muni <- muni_df$code_muni[idx]
  extracted$ID <- NULL

  names(extracted)[names(extracted) == "cell"] <- "cell_id"
  names(extracted)[names(extracted) == "fraction"] <- "cell_share"

  keep_first <- c("code_muni", "cell_id", "cell_share")
  other_cols <- setdiff(names(extracted), keep_first)
  tibble::as_tibble(extracted[, c(keep_first, other_cols), drop = FALSE])
}
