test_that("get_incidence checks its arguments", {
  dt <- extract_data(simulated_data, years = 2013,
                     surveys = c("background", "symptom"))
  for (bad in list("a", "5", -1, c(1, 2), NA_real_, NULL)) {
    expect_error(get_incidence(dt, min.N = bad), "min.N")
  }
  expect_error(get_incidence(dt, by = "agegrp"), "by.*agegrp")
  expect_error(get_incidence(dt, incidence.columns = c("ili", "flu")),
               "incidence.columns.*flu")
  expect_no_error(get_incidence(dt, min.N = 0))
})
