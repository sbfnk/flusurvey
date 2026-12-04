test_that("background data are cleaned without the package attached", {
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  pkg <- normalizePath(testthat::test_path("..", ".."))
  is_source <- file.exists(file.path(pkg, "DESCRIPTION")) &&
    dir.exists(file.path(pkg, "R"))
  res <- callr::r(function(pkg, is_source) {
    if (is_source) {
      pkgload::load_all(pkg, quiet = TRUE, attach = FALSE)
    } else {
      loadNamespace("flusurvey")
    }
    dt <- flusurvey::extract_data(
      flusurvey::simulated_data, years = 2013, surveys = "background"
    )
    nrow(dt)
  }, args = list(pkg, is_source))
  expect_gt(res, 0)
})
