test_that("background data are cleaned without the package attached", {
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  pkg <- normalizePath(testthat::test_path("..", ".."))
  res <- callr::r(function(pkg) {
    pkgload::load_all(pkg, quiet = TRUE, attach = FALSE)
    dt <- flusurvey::extract_data(
      flusurvey::simulated_data, years = 2013, surveys = "background"
    )
    nrow(dt)
  }, args = list(pkg))
  expect_gt(res, 0)
})
