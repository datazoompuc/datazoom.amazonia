# Shared municipal zonal extraction for raster sources (PRODES, TerraClimate).
# Joins extracted summaries back to municipalities by `ID` rather than
# positional binding, so filtering or reordering `municipalities` never
# misaligns rows.

raster_municipal_extract <- function(raster,
                                     municipalities,
                                     fun = c("sum", "mean"),
                                     weights = TRUE,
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
    weights = weights,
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
