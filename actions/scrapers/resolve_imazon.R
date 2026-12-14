# actions/scrapers/resolve_imazon.R
#
# imazon/imazon_shp has no upstream file to follow: `url` points to "imazon.rds"
# on Google Drive (`1JHc2J_U8VXHVuWVsi8wVBnNzZ37y1ehv`, 20,342,788 bytes,
# created 2022-06-20), a Datazoom conversion of Imazon's
# Fronteiras_Amazonia_2020 shapefile containing the 772 Legal Amazon
# municipalities with columns CD_GEOCMU, NM_MUNICIP, Area, UF and Front_2020
# plus SIRGAS 2000 geometry.
#
# Because there is no official publisher URL distributing this file, this
# resolver performs pure VERIFICATION every run:
#   1. Confirm Drive still serves the file (not trashed, valid md5Checksum).
#   2. Download the .rds via googledrive::drive_download() (no sign-in) and
#      verify local MD5 matches Drive's md5Checksum.
#   3. Read the .rds via readRDS() and verify via imazon_check_object() that it
#      is a non-empty `sf` object with an `sfc` geometry column, required
#      columns CD_GEOCMU (coercible to numeric), NM_MUNICIP, Area, UF, and
#      exactly the vintage column R/imazon.R renames (`Front_2020`, levels 0:3
#      with zero NAs).
#   4. Emit `available_time` (the year parsed from `Front_<year>`) and
#      `version` = md5Checksum so any replacement or corruption becomes visible
#      in the weekly diff.

IMAZON_COLUMNS <- c("CD_GEOCMU", "NM_MUNICIP", "Area", "UF")
IMAZON_LOADER_FRONT <- "Front_2020"
IMAZON_FRONT_PATTERN <- "^Front_[0-9]{4}$"
IMAZON_PRESSURE_LEVELS <- 0:3

imazon_extract_drive_id <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url) ||
      !grepl("^https://(docs|drive)\\.google\\.com/", url)) {
    stop("imazon_extract_drive_id(): not a Google Drive URL: ", url)
  }
  hit <- regmatches(url, regexec("[?&]id=([A-Za-z0-9_-]+)", url, perl = TRUE))[[1]]
  if (length(hit) == 2L && nzchar(hit[2L])) {
    return(hit[2L])
  }
  hit <- regmatches(url, regexec("/d/([A-Za-z0-9_-]+)", url, perl = TRUE))[[1]]
  if (length(hit) == 2L && nzchar(hit[2L])) {
    return(hit[2L])
  }
  stop("imazon_extract_drive_id(): could not extract Drive file id from URL: ", url)
}

# Pure validation of the deserialized .rds object (no network, no sf load needed).
imazon_check_object <- function(x, loader_front = IMAZON_LOADER_FRONT) {
  problems <- character(0)
  if (!inherits(x, "sf")) {
    return(list(
      problem = sprintf("the .rds does not hold an sf object (class %s)", paste(class(x), collapse = "/")),
      year = NA_integer_
    ))
  }
  geometry <- attr(x, "sf_column")
  if (is.null(geometry) || !(geometry %in% names(x)) || !inherits(x[[geometry]], "sfc")) {
    problems <- c(problems, "it has no valid sfc geometry column")
  }
  if (nrow(x) == 0L) {
    problems <- c(problems, "it has zero rows")
  }

  missing <- setdiff(c(IMAZON_COLUMNS, loader_front), names(x))
  if (length(missing) > 0L) {
    problems <- c(problems, sprintf("missing column(s) required by R/imazon.R: %s", paste(missing, collapse = ", ")))
  }

  fronts <- grep(IMAZON_FRONT_PATTERN, names(x), value = TRUE)
  year <- NA_integer_
  if (length(fronts) == 0L) {
    problems <- c(problems, "it has no Front_<year> column")
  } else if (!identical(fronts, loader_front)) {
    problems <- c(problems, sprintf(
      "it carries %s where R/imazon.R renames only %s -- loader must be updated before adopting a new vintage",
      paste(fronts, collapse = ", "), loader_front
    ))
  }
  if (loader_front %in% fronts) {
    year <- as.integer(sub("^Front_", "", loader_front))
    level <- suppressWarnings(as.numeric(as.character(x[[loader_front]])))
    if (anyNA(level) || !all(level %in% IMAZON_PRESSURE_LEVELS)) {
      bad_vals <- unique(as.character(x[[loader_front]][is.na(level) | !(level %in% IMAZON_PRESSURE_LEVELS)]))
      problems <- c(problems, sprintf(
        "%s has values outside %s (or NA): %s",
        loader_front,
        paste(range(IMAZON_PRESSURE_LEVELS), collapse = " to "),
        paste(utils::head(bad_vals, 5L), collapse = ", ")
      ))
    }
  }
  if ("CD_GEOCMU" %in% names(x) && anyNA(suppressWarnings(as.numeric(as.character(x[["CD_GEOCMU"]]))))) {
    problems <- c(problems, "CD_GEOCMU has non-numeric values (R/imazon.R coerces with as.numeric())")
  }

  list(problem = problems, year = year)
}

imazon_fetch_drive_meta <- function(drive_id) {
  googledrive::drive_deauth()
  meta <- tryCatch(
    googledrive::drive_get(googledrive::as_id(drive_id)),
    error = function(e) {
      stop(
        "resolve_imazon(): failed fetching Drive metadata for ", drive_id, ": ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  if (nrow(meta) != 1L || length(meta$drive_resource) < 1L) {
    stop("resolve_imazon(): Drive returned unexpected metadata row count for ", drive_id)
  }
  resource <- meta$drive_resource[[1L]]
  if (isTRUE(resource$trashed)) {
    stop("resolve_imazon(): Google Drive file ", drive_id, " is trashed.")
  }
  drive_md5 <- resource$md5Checksum
  if (is.null(drive_md5) || !is.character(drive_md5) || !nzchar(drive_md5)) {
    stop("resolve_imazon(): Google Drive reported no md5Checksum for ", drive_id)
  }
  list(
    name = if (is.null(resource$name)) "" else resource$name,
    size = if (is.null(resource$size)) "" else resource$size,
    md5 = tolower(drive_md5),
    trashed = isTRUE(resource$trashed)
  )
}

imazon_download_drive_rds <- function(drive_id, dest_path) {
  googledrive::drive_deauth()
  tryCatch(
    googledrive::drive_download(googledrive::as_id(drive_id), path = dest_path, overwrite = TRUE),
    error = function(e) {
      stop("resolve_imazon(): failed downloading ", drive_id, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  invisible(dest_path)
}

resolve_imazon <- function(rows,
                           meta_fn = imazon_fetch_drive_meta,
                           download_fn = imazon_download_drive_rds) {
  if (missing(rows) || is.null(rows) || nrow(rows) == 0L) {
    stop(
      "resolve_imazon(): no manifest rows tagged resolver == 'imazon' -- ",
      "cannot tell which datasets to update. Check the resolver column."
    )
  }
  if (!requireNamespace("googledrive", quietly = TRUE)) {
    stop("resolve_imazon() needs the 'googledrive' package.")
  }
  if (nrow(rows) != 1L || !identical(rows$dataset[1L], "imazon_shp")) {
    stop("resolve_imazon(): expected exactly one row for dataset 'imazon_shp'.")
  }

  r <- rows[1L, ]
  url <- r$url
  drive_id <- imazon_extract_drive_id(url)
  meta <- meta_fn(drive_id)

  if (isTRUE(meta$trashed)) {
    stop("resolve_imazon(): Google Drive file ", drive_id, " is trashed.")
  }
  drive_md5 <- tolower(if (is.null(meta$md5)) "" else meta$md5)
  if (!nzchar(drive_md5)) {
    stop("resolve_imazon(): Drive metadata missing md5Checksum for ", drive_id)
  }

  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  download_fn(drive_id, tmp)

  if (!file.exists(tmp) || file.info(tmp)$size == 0) {
    stop("resolve_imazon(): downloaded file missing or empty for ", url)
  }
  actual_md5 <- tolower(unname(tools::md5sum(tmp)))
  if (!identical(actual_md5, drive_md5)) {
    stop(
      "resolve_imazon(): MD5 mismatch for ", drive_id,
      " (expected ", drive_md5, ", got ", actual_md5, ")."
    )
  }

  obj <- tryCatch(
    readRDS(tmp),
    error = function(e) stop("resolve_imazon(): downloaded .rds is unreadable: ", conditionMessage(e), call. = FALSE)
  )
  check <- imazon_check_object(obj)
  if (length(check$problem) > 0L) {
    stop(
      "resolve_imazon(): ", url, " no longer matches R/imazon.R's expectations -- ",
      paste(check$problem, collapse = "; "), "."
    )
  }

  tibble::tibble(
    survey = r$survey,
    dataset = r$dataset,
    geo_level = r$geo_level,
    year = r$year,
    url = url,
    available_time = as.character(check$year),
    version = drive_md5,
    resolver = "imazon"
  )
}
