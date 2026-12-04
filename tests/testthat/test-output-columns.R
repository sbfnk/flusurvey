reports_for_output <- function() {
  data.table::data.table(
    participant_id = 1L, season = "2012/13",
    date = as.Date(c("2013-01-09", "2013-01-16")),
    no.symptoms = factor(c("f", "t")),
    symptoms.start.date = as.Date(c("2013-01-08", NA)),
    symptoms.end.date = as.Date(c("2013-01-09", NA)),
    ili = factor(c("t", "f")),
    min.date = as.Date("2013-01-09"), max.date = as.Date("2013-01-16")
  )
}

test_that("bouts_of_illness is silent and returns no helper columns", {
  x <- reports_for_output()
  expect_silent(b <- bouts_of_illness(x))
  expect_false(any(c("first.no.symptoms", "part.symptom.id") %in% colnames(b)))
  expect_false("as.data.frame" %in% names(formals(bouts_of_illness)))
})

test_that("get_incidence weeks start on Monday whatever the option says", {
  x <- reports_for_output()
  old <- options(lubridate.week.start = 7)
  on.exit(options(old))
  expect_equal(weekdays(get_incidence(x)$week), rep("Monday", 2))
})

test_that("a fever built from fever.temperature.range tolerates missing values", {
  symptoms <- data.table::data.table(
    fever.temperature.range = c(1L, NA, 0L), cough = "t",
    symptoms.suddenly = "yes"
  )
  res <- aggregate_symptoms(symptoms)
  expect_equal(res$fever.symptoms, c("t", "f", "f"))
  expect_equal(res$ili, c("t", "f", "f"))
  expect_equal(aggregate_symptoms(symptoms[-2])$fever.symptoms, c("t", "f"))
})
