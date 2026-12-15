# tests/testthat/test-sigmine-download-method.R
#
# ANM's firewall refuses the external curl and wget programs, so
# external_download() warns when the user has made one of them R's download
# method. Offline: the download itself is mocked to stop.

# Runs external_download() up to the download, with `method` as
# options(download.file.method), and returns what it warned about.
warnings_with_method <- function(method, source = "sigmine", dataset = "sigmine_active") {
  withr::local_options(download.file.method = method, datazoom.amazonia.cache = FALSE)
  testthat::local_mocked_bindings(
    dataset_url = function(...) "https://example.org/file.zip",
    perform_download = function(...) stop("reached the download")
  )

  warned <- character(0)
  expect_error(
    withCallingHandlers(
      external_download(source = source, dataset = dataset),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    "reached the download"
  )
  warned
}

test_that("load_sigmine()'s download warns when R is set to use external curl or wget", {
  for (method in c("curl", "wget")) {
    warned <- warnings_with_method(method)
    expect_length(warned, 1)
    expect_match(warned, paste0("download.file.method = \"", method, "\""), fixed = TRUE)
    expect_match(warned, "download.file.method = \"libcurl\"", fixed = TRUE)
  }
})

test_that("it says nothing with R's own download methods, or with none set", {
  expect_length(warnings_with_method(NULL), 0)
  expect_length(warnings_with_method("libcurl"), 0)
  expect_length(warnings_with_method("auto"), 0)
})

test_that("it is about ANM only: another source does not warn", {
  expect_length(warnings_with_method("curl", source = "seeg", dataset = "seeg"), 0)
})
