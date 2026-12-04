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

test_that("get_incidence reuses bouts built by bouts_of_illness", {
  dt <- extract_data(simulated_data, years = 2013,
                     surveys = c("background", "symptom"))
  for (precedence in c("dates", "continuation")) {
    bouts <- bouts_of_illness(dt, precedence = precedence, start.date = "last")
    before <- data.table::copy(bouts)
    for (exclude in list(NULL, "ongoing.at.entry")) {
      expect_equal(
        get_incidence(dt, bouts = bouts, exclude = exclude,
                      aggregation = "month"),
        get_incidence(dt, precedence = precedence, start.date = "last",
                      exclude = exclude, aggregation = "month")
      )
    }
    expect_equal(bouts, before)
  }
  expect_error(get_incidence(dt, bouts = bouts, precedence = "dates"),
               "precedence")
  expect_error(get_incidence(dt, bouts = dt[, 1:3]), "bouts_of_illness")
})
