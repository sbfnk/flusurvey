test_that("background data are cleaned without the package attached", {
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  pkg <- normalizePath(testthat::test_path("..", ".."))
  # An installed package also has DESCRIPTION and R/, but R/ holds compiled
  # code and there is a Meta/ directory. Only a source tree has R sources.
  is_source <- file.exists(file.path(pkg, "DESCRIPTION")) &&
    !dir.exists(file.path(pkg, "Meta")) &&
    length(list.files(file.path(pkg, "R"), pattern = "\\.[rR]$")) > 0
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
