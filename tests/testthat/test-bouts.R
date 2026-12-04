reports <- function(id, dates, symptomatic, same, start, end) {
  data.table::data.table(
    participant_id = id, global_id = paste0("p", id), season = "2012/13",
    symptom.id = seq_along(dates), date = as.Date(dates),
    no.symptoms = factor(ifelse(symptomatic, "f", "t"), levels = c("f", "t")),
    same = factor(same, levels = c("yes", "no", "dont_know")),
    symptoms.start.date = as.Date(start), symptoms.end.date = as.Date(end)
  )
}

a <- reports(
  1, c("2013-01-03", "2013-01-10"), c(FALSE, TRUE), c(NA, "no"),
  c(NA, "2013-01-05"), c(NA, "2013-01-08")
)
b <- reports(
  2, c("2013-01-17", "2013-01-24", "2013-01-31"), c(TRUE, TRUE, FALSE),
  c("yes", "yes", NA), c("2013-01-15", "2013-01-10", NA), c(NA, NA, NA)
)

test_that("the previous end date does not carry over between participants", {
  capture.output(
    alone <- bouts_of_illness(b),
    together <- bouts_of_illness(rbind(a, b))
  )
  expect_identical(nrow(alone), 1L)
  expect_identical(together[participant_id == 2, .N], 1L)
})

test_that("a missing answer of one participant leaves the others unchanged", {
  missing <- reports(
    0, c("2013-01-03", "2013-01-10"), c(FALSE, TRUE), c(NA, "no"),
    c(NA, "2013-01-05"), c(NA, "2013-01-08")
  )
  missing[1, no.symptoms := NA]
  capture.output(alone <- bouts_of_illness(b))
  expect_no_warning(capture.output(
    together <- bouts_of_illness(rbind(missing, b))
  ))
  expect_identical(together[participant_id == 2, .N], nrow(alone))
})

flag_reports <- function() {
  r <- reports(
    1, c("2013-01-03", "2013-01-06", "2013-01-12"), c(TRUE, TRUE, TRUE),
    c(NA, "yes", "yes"), c("2013-01-02", NA, NA),
    rep("2013-01-12", 3)
  )
  r[, ili := factor(c("f", "t", "f"), levels = c("f", "t"))]
  r
}
ili_by_day <- function(mode) {
  capture.output(res <- bouts_of_illness(flag_reports(), daily.flags = mode))
  as.character(res$ili)
}

test_that("daily.flags gives one row per day of a bout", {
  capture.output(res <- bouts_of_illness(flag_reports(), daily.flags = "bout"))
  expect_identical(nrow(res), 11L)
  expect_identical(range(res$day), as.Date(c("2013-01-02", "2013-01-12")))
})

test_that("daily.flags = 'none' keeps one row per bout", {
  capture.output(res <- bouts_of_illness(flag_reports()))
  expect_identical(nrow(res), 1L)
  expect_false("day" %in% colnames(res))
})

test_that("daily.flags = 'carry.forward' uses the last earlier report", {
  expect_identical(
    ili_by_day("carry.forward"),
    c(NA, "f", "f", "f", "t", "t", "t", "t", "t", "t", "f")
  )
})

test_that("daily.flags = 'bout' uses the merged flag on every day", {
  expect_identical(ili_by_day("bout"), rep("t", 11))
})

test_that("daily.flags = 'report' is missing on days without a report", {
  expect_identical(
    ili_by_day("report"),
    c(NA, "f", NA, NA, "t", NA, NA, NA, NA, NA, "f")
  )
})

test_that("daily.flags covers bouts whose reports have no start or end date", {
  ## the dates of such a bout come from the dates of its reports
  none <- reports(
    3, c("2013-01-17", "2013-01-24"), c(TRUE, TRUE), c("yes", "yes"),
    c(NA, NA), c(NA, NA)
  )
  for (mode in c("carry.forward", "bout", "report")) {
    capture.output(res <- bouts_of_illness(none, daily.flags = mode))
    expect_equal(
      res$day, seq(as.Date("2013-01-17"), as.Date("2013-01-24"), by = "day")
    )
  }
  capture.output(res <- bouts_of_illness(b, daily.flags = "bout"))
  expect_false(anyNA(res$day))
})

test_that("input is sorted by participant, season and date", {
  capture.output(
    ordered <- bouts_of_illness(rbind(a, b)),
    shuffled <- bouts_of_illness(rbind(b[3:1], a[2:1]))
  )
  expect_equal(shuffled, ordered)
})

dates_example <- function() {
  rbind(
    reports(1, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"),
            c("2013-01-05", "2013-01-06"),
            c("2013-01-08", "2013-01-12")),
    reports(2, "2013-01-10", TRUE, "no", NA, NA),
    reports(3, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"),
            c("2013-01-09", NA),
            c(NA, "2013-01-08"))
  )
}
bout_dates <- function(x, col, ...) {
  capture.output(out <- bouts_of_illness(x, ...))
  out[order(participant_id), get(col)]
}

test_that("the defaults use the earliest reported start date", {
  x <- dates_example()
  original <- data.table::copy(x)
  expect_equal(bout_dates(x, "symptoms.start.date"),
               as.Date(c("2013-01-05", "2013-01-10", "2013-01-09")))
  expect_equal(bout_dates(x, "symptoms.end.date"),
               as.Date(c("2013-01-12", "2013-01-10", "2013-01-08")))
  expect_equal(x, original)
})

test_that("start.date chooses the last reported start date", {
  expect_equal(
    bout_dates(dates_example(), "symptoms.start.date", start.date = "last"),
    as.Date(c("2013-01-06", "2013-01-10", "2013-01-09"))
  )
})

test_that("missing.start leaves unreported start dates missing", {
  res <- bout_dates(dates_example(), "symptoms.start.date",
                    missing.start = "missing")
  expect_equal(res, as.Date(c("2013-01-05", NA, "2013-01-09")))
})

test_that("inverted.dates keeps, clears or resets inverted bounds", {
  x <- dates_example()
  expect_equal(
    bout_dates(x, "symptoms.start.date", inverted.dates = "clear"),
    as.Date(c("2013-01-05", "2013-01-10", NA))
  )
  expect_equal(
    bout_dates(x, "symptoms.end.date", inverted.dates = "clear"),
    as.Date(c("2013-01-12", "2013-01-10", NA))
  )
  expect_equal(
    bout_dates(x, "symptoms.end.date", inverted.dates = "reset.end"),
    as.Date(c("2013-01-12", "2013-01-10", "2013-01-17"))
  )
  expect_equal(
    bout_dates(x, "symptoms.start.date", inverted.dates = "reset.end"),
    as.Date(c("2013-01-05", "2013-01-10", "2013-01-09"))
  )
})

end_example <- function() {
  rbind(
    ## three distinct reported end dates: the last one is used for every row
    reports(1, c("2013-01-10", "2013-01-17", "2013-01-24"), TRUE,
            c("no", "yes", "yes"), "2013-01-08",
            c("2013-01-09", "2013-01-15", "2013-01-20")),
    ## only the first report gives an end date
    reports(2, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"),
            "2013-01-08", c("2013-01-12", NA)),
    ## only the last report gives an end date
    reports(3, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"),
            "2013-01-08", c(NA, "2013-01-16")),
    ## no end date: the date of the last symptomatic report is used
    reports(4, c("2013-01-10", "2013-01-17", "2013-01-24"),
            c(TRUE, TRUE, FALSE), c("no", "yes", NA), "2013-01-08", NA)
  )
}

test_that("a bout ends on its last reported end date, whatever the arguments", {
  x <- end_example()
  expected <- as.Date(c("2013-01-20", "2013-01-12", "2013-01-16",
                        "2013-01-17"))
  expect_equal(bout_dates(x, "symptoms.end.date"), expected)
  expect_equal(
    bout_dates(x, "symptoms.end.date", start.date = "earliest",
               missing.start = "missing", inverted.dates = "reset.end"),
    expected
  )
})

test_that("every report of a bout keeps the same end date", {
  capture.output(
    res <- bouts_of_illness(end_example(), symptomatic.only = FALSE)
  )
  expect_equal(
    res[participant_id == 1, unique(symptoms.end.date)],
    as.Date("2013-01-20")
  )
})

test_that("participants with no reported onset each get one bout", {
  x <- rbind(
    reports(1, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"), NA, NA),
    reports(2, c("2013-01-10", "2013-01-17"), TRUE, c("no", "yes"), NA, NA)
  )
  expect_equal(
    bout_dates(x, "symptoms.start.date", missing.start = "missing"),
    as.Date(c(NA, NA))
  )
  expect_equal(
    bout_dates(x, "symptoms.start.date"),
    as.Date(c("2013-01-10", "2013-01-10"))
  )
  expect_equal(bout_dates(x, "symptoms.end.date"),
               as.Date(c("2013-01-17", "2013-01-17")))
})

test_that("invalid rule arguments are rejected", {
  expect_error(bouts_of_illness(dates_example(), start.date = "middle"))
  expect_error(bouts_of_illness(dates_example(), missing.start = "drop"))
  expect_error(bouts_of_illness(dates_example(), inverted.dates = "swap"))
})

incidence_example <- function() {
  x <- rbind(
    reports(1, "2013-01-10", TRUE, "no", NA, NA),
    reports(2, "2013-01-10", TRUE, "no", "2013-01-10", "2013-01-10"),
    reports(3, "2013-01-10", TRUE, "no", "2013-01-05", "2013-01-10"),
    reports(4, "2013-01-05", FALSE, NA, NA, NA)
  )
  x[, ili := ifelse(participant_id == 4, "f", "t")]
  x[, `:=`(min.date = date, max.date = date)]
  x
}
total_incidence <- function(x, period, ...) {
  capture.output(res <- get_incidence(x, aggregation = period,
                                      denominator = "reports", ...))
  sum(res$ili)
}
periods <- c("day", "week", "month", "year")

test_that("get_incidence counts every bout by default", {
  x <- incidence_example()
  for (period in periods) {
    expect_equal(total_incidence(x, period), 3, info = period)
  }
})

test_that("exclude leaves out bouts with unknown onset", {
  x <- incidence_example()
  for (period in periods) {
    expect_equal(
      total_incidence(x, period, exclude = "unknown.onset",
                      missing.start = "missing"),
      2, info = period
    )
    expect_equal(
      total_incidence(x[participant_id == 1], period,
                      exclude = "unknown.onset", missing.start = "missing"),
      0, info = period
    )
  }
})

test_that("exclude leaves out bouts ongoing at entry", {
  x <- incidence_example()
  for (period in periods) {
    expect_equal(total_incidence(x, period, exclude = "ongoing.at.entry"), 2,
                 info = period)
    expect_equal(
      total_incidence(x, period,
                      exclude = c("unknown.onset", "ongoing.at.entry"),
                      missing.start = "missing"),
      1, info = period
    )
  }
  expect_error(get_incidence(x, exclude = "other"))
})

test_that("unknown onset preserves a recovery before the first illness report", {
  x <- reports(1, "2013-01-10", TRUE, "no", NA, "2013-01-08")
  capture.output(b <- bouts_of_illness(x, missing.start = "missing"))
  expect_equal(nrow(b), 1L)
  expect_true(is.na(b$symptoms.start.date))
  expect_equal(b$symptoms.end.date, as.Date("2013-01-08"))
  expect_equal(bout_dates(x, "symptoms.start.date"), as.Date("2013-01-10"))
  expect_equal(bout_dates(x, "symptoms.end.date"), as.Date("2013-01-08"))
})

test_that("contradictory reported dates can produce an inverted bout", {
  x <- reports(1, "2013-01-10", TRUE, "no", "2013-01-09", "2013-01-08")
  expect_equal(bout_dates(x, "symptoms.start.date"), as.Date("2013-01-09"))
  expect_equal(bout_dates(x, "symptoms.end.date"), as.Date("2013-01-08"))
  expect_true(is.na(bout_dates(x, "symptoms.start.date", inverted.dates = "clear")))
  expect_equal(bout_dates(x, "symptoms.end.date", inverted.dates = "reset.end"),
               as.Date("2013-01-10"))
})

test_that("surveys without the same-illness question use the other start rules", {
  x <- dates_example()
  x[, same := NULL]
  original <- data.table::copy(x)
  unanswered <- data.table::copy(x)
  unanswered[, same := NA_character_]
  capture.output(
    absent <- bouts_of_illness(x, missing.start = "missing"),
    expected <- bouts_of_illness(unanswered, missing.start = "missing")
  )
  expect_equal(absent, expected)
  expect_equal(x, original)
  expect_equal(nrow(absent), 3L)
})

gap_example <- function(second.start = "2013-01-20") {
  ## the second report is answered "yes" but starts after the previous end
  reports(1, c("2013-01-10", "2013-01-24", "2013-01-31"),
          c(TRUE, TRUE, FALSE), c("no", "yes", NA),
          c("2013-01-05", second.start, NA),
          c("2013-01-08", "2013-01-23", NA))
}

test_that("precedence sets whether a continuation answer or the dates decide", {
  x <- gap_example()
  expect_equal(
    bout_dates(x, "symptoms.start.date", start.date = "earliest"),
    as.Date(c("2013-01-05", "2013-01-20"))
  )
  expect_equal(
    bout_dates(x, "symptoms.start.date", start.date = "earliest",
               precedence = "continuation"),
    as.Date("2013-01-05")
  )
  expect_equal(
    bout_dates(x, "symptoms.end.date", precedence = "continuation"),
    as.Date("2013-01-23")
  )
})

test_that("report.date starts a bout only after the previous report", {
  ## starts after the previous end date, but not after the previous report
  x <- gap_example("2013-01-09")
  capture.output(
    by.dates <- bouts_of_illness(x),
    by.report <- bouts_of_illness(x, precedence = "report.date"),
    after.report <- bouts_of_illness(gap_example(), precedence = "report.date")
  )
  expect_identical(nrow(by.dates), 2L)
  expect_identical(nrow(by.report), 1L)
  ## starts after the previous report
  expect_identical(nrow(after.report), 2L)
})

test_that("an answer of no starts a new bout whatever the precedence", {
  x <- gap_example()
  x[2, same := factor("no", levels = levels(same))]
  for (rule in c("dates", "continuation", "report.date")) {
    capture.output(res <- bouts_of_illness(x, precedence = rule))
    expect_identical(nrow(res), 2L, info = rule)
  }
})

test_that("unresolved leaves bouts without a reported end date missing", {
  x <- end_example()
  expect_equal(
    bout_dates(x, "symptoms.end.date", unresolved = "missing"),
    as.Date(c("2013-01-20", "2013-01-12", "2013-01-16", NA))
  )
})

test_that("unresolved bouts are counted unless exclude leaves them out", {
  x <- incidence_example()
  for (period in periods) {
    expect_equal(total_incidence(x, period, unresolved = "missing"), 3,
                 info = period)
    expect_equal(
      total_incidence(x, period, unresolved = "missing",
                      exclude = "unknown.end"),
      2, info = period
    )
    expect_equal(
      total_incidence(x[participant_id == 1], period, unresolved = "missing",
                      exclude = "unknown.end"),
      0, info = period
    )
  }
})

test_that("invalid rule arguments are rejected for the new rules", {
  expect_error(bouts_of_illness(dates_example(), precedence = "both"))
  expect_error(bouts_of_illness(dates_example(), unresolved = "drop"))
  expect_error(get_incidence(incidence_example(), exclude = "unknown.ends"))
})

test_that("data without participant_id and season give a clear error", {
  merged <- merge_data(simulated_data[["2013"]][c("background", "symptom")])
  expect_error(bouts_of_illness(merged), "participant_id.*season")
  expect_error(bout_evidence(merged), "participant_id.*season")
  expect_error(get_incidence(merged), "participant_id.*season")
  expect_error(bouts_of_illness(a[, !"season"]), "season")
})
