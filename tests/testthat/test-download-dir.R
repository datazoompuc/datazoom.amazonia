# tests/testthat/test-download-dir.R
#
# Where external_download() puts a download. With the cache off it used to be
# the session's tempdir() itself, and the zip readers find their file by
# pattern -- sigmine/ibama/aneel with recursive = TRUE, which also reaches the
# datazoom-cache/ dirs earlier cached calls left there. So a shapefile one
# source extracted could be read back as another's. Offline: perform_download()
# is mocked to hand over a small zipped shapefile per source.

withr::defer(clear_download_cache(), teardown_env())

skip_if(!nzchar(Sys.which("zip")) && !nzchar(Sys.getenv("R_ZIPCMD")), "no zip program")

# a zip holding one shapefile, `name`.shp, whose one row says where it came from
make_shp_zip <- function(dir, name) {
  src <- file.path(dir, name)
  dir.create(src)
  pt <- sf::st_sf(origin = name, geometry = sf::st_sfc(sf::st_point(c(-60, -5)), crs = 4326))
  sf::st_write(pt, file.path(src, paste0(name, ".shp")), quiet = TRUE)
  zipfile <- file.path(dir, paste0(name, ".zip"))
  withr::with_dir(src, utils::zip(zipfile, list.files(src), flags = "-q"))
  zipfile
}

test_that("with the cache off, a download never reads another source's extracted files", {
  clear_download_cache()
  work <- withr::local_tempdir()
  zips <- list(
    sigmine_active = make_shp_zip(work, "sigmine_active_layer"),
    sigmine_inactive = make_shp_zip(work, "sigmine_inactive_layer")
  )
  testthat::local_mocked_bindings(
    # perform_download() gets the URL, not the dataset: the two SIGMINE
    # datasets differ by file name (BRASIL.zip, PROCESSOS_INATIVOS.zip).
    perform_download = function(path, temp, ...) {
      dataset <- if (grepl("INATIVOS", path, fixed = TRUE)) "sigmine_inactive" else "sigmine_active"
      file.copy(zips[[dataset]], temp, overwrite = TRUE)
    }
  )

  # sigmine_active first, cached: its shapefile now sits under tempdir()/datazoom-cache/
  withr::with_options(list(datazoom.amazonia.cache = TRUE), {
    sig <- external_download(source = "sigmine", dataset = "sigmine_active")
  })
  expect_equal(sig$origin, "sigmine_active_layer")

  # then sigmine_inactive with the cache off -- a recursive search of tempdir()
  # used to find sigmine_active's .shp first ("datazoom-cache/..." sorts before "sigmine_inactive_layer.shp")
  withr::with_options(list(datazoom.amazonia.cache = FALSE), {
    sig_in <- external_download(source = "sigmine", dataset = "sigmine_inactive")
    sig_in_again <- external_download(source = "sigmine", dataset = "sigmine_inactive")
  })
  expect_equal(sig_in$origin, "sigmine_inactive_layer")
  expect_equal(sig_in_again$origin, "sigmine_inactive_layer")
})

test_that("a download that can't be read is not cached, so the next call downloads again", {
  clear_download_cache()
  withr::local_options(datazoom.amazonia.cache = TRUE)
  work <- withr::local_tempdir()
  good_zip <- make_shp_zip(work, "sigmine_layer")
  n <- 0
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, ...) {
      n <<- n + 1
      # 1st: HTTP 200 with an error page instead of the zip; then the real file
      if (n == 1) writeLines("<html>Service temporarily unavailable</html>", temp) else file.copy(good_zip, temp, overwrite = TRUE)
    }
  )

  # unzip() only warns about the HTML page; the read is what fails
  expect_error(suppressWarnings(external_download(source = "sigmine", dataset = "sigmine_active")), "No shapefile")
  expect_length(ls(download_cache_files_env(), all.names = TRUE), 0)

  again <- external_download(source = "sigmine", dataset = "sigmine_active")
  expect_equal(n, 2)
  expect_equal(again$origin, "sigmine_layer")
  # and the good one is cached
  expect_length(ls(download_cache_files_env(), all.names = TRUE), 1)
  external_download(source = "sigmine", dataset = "sigmine_active")
  expect_equal(n, 2)
})

test_that("a cache miss starts from an empty dir, not the files a dropped entry left", {
  clear_download_cache()
  work <- withr::local_tempdir()
  zipfile <- make_shp_zip(work, "sigmine_layer")
  testthat::local_mocked_bindings(
    perform_download = function(path, temp, ...) file.copy(zipfile, temp, overwrite = TRUE)
  )
  withr::local_options(datazoom.amazonia.cache = TRUE)

  external_download(source = "sigmine", dataset = "sigmine_active")
  # all.names: keys start with the extension (".zip||<url>"), hidden from ls()
  key <- ls(download_cache_files_env(), all.names = TRUE)
  expect_length(key, 1)
  dir <- get(key, envir = download_cache_files_env())$dir
  # an unrelated shapefile lands in that dir, and the entry is dropped
  # (its zip deleted -- file_cache_get() then treats it as a miss)
  stray <- make_shp_zip(work, "aaa_stray")
  utils::unzip(stray, exdir = dir)
  unlink(list.files(dir, "\\.zip$", full.names = TRUE))
  .dz_download_cache$parsed_key <- NULL

  again <- external_download(source = "sigmine", dataset = "sigmine_active")
  expect_equal(again$origin, "sigmine_layer")
  expect_false(file.exists(file.path(dir, "aaa_stray.shp")))
})
