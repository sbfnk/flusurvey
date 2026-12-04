test_that("merge_data turns t/f columns from every survey into factors", {
  data <- lapply(simulated_data[["2013"]], data.table::copy)
  ## columns found only in the background survey, which is not the last
  ## survey processed
  background_only <- setdiff(
    colnames(data[["background"]]),
    colnames(data[[length(data)]])
  )
  tf_columns <- background_only[vapply(background_only, function(x) {
    all(c("t", "f") %in% data[["background"]][[x]])
  }, logical(1))]
  expect_gt(length(tf_columns), 0)
  for (column in tf_columns) {
    data[["background"]][, (column) := as.character(get(column))]
  }

  dt <- merge_data(data, clean = NULL)
  for (column in tf_columns) {
    expect_true(is.factor(dt[[column]]), info = column)
  }
})

test_that("only.symptoms keeps participants with a missing no.symptoms answer", {
  symptom <- data.table::data.table(
    global_id = c("a", "a", "b", "b", "c"),
    date = as.Date(c(
      "2013-01-03", "2013-01-10", "2013-01-03", "2013-01-10", "2013-01-03"
    )),
    no.symptoms = c("t", NA, "t", "f", NA)
  )
  dt <- merge_data(list(symptom = symptom), clean = "only.symptoms")
  expect_setequal(dt$global_id, c("a", "b"))
  expect_equal(nrow(dt), 4)
})

test_that("merge_data skips every cleaning step for clean = NULL", {
  raw <- merge_data(simulated_data[["2013"]], clean = NULL)
  first_only <- merge_data(simulated_data[["2013"]], clean = "remove.first")
  expect_gt(nrow(raw), nrow(first_only))
  expect_identical(
    nrow(merge_data(simulated_data[["2013"]], clean = character(0))),
    nrow(raw)
  )
})

test_that("merge_data preserves positional contact and age arguments", {
  for (survey in c("background", "contact")) {
    data <- simulated_data[["2013"]][survey]
    expect_equal(
      merge_data(data, character(), 3, "lower", c(10, 20)),
      merge_data(data, clean = character(), min.reports = 3,
                 bands = "lower", age.breaks = c(10, 20))
    )
  }
})

test_that("limit_to_season uses the earliest of several dates tied for most reports", {
  dt <- data.table::data.table(
    date = as.Date(c("2013-01-01", "2013-01-02", "2014-01-01", "2014-01-02")),
    x = 1:4
  )
  expect_identical(flusurvey:::limit_to_season(dt)$x, 1:2)
  expect_identical(flusurvey:::limit_to_season(dt[4:1])$x, 2:1)
})

test_that("the driving survey retains same-day reports through joins", {
  data <- lapply(simulated_data[["2013"]], data.table::copy)
  for (name in c("background", "contact", "symptom")) {
    data[[name]] <- data.table::rbindlist(list(data[[name]][1], data[[name]][1]))
  }
  for (surveys in list("background", c("background", "contact"),
                       c("background", "contact", "symptom"))) {
    if (length(surveys) == 3) {
      expect_warning(result <- merge_data(data[surveys], clean = NULL))
    } else {
      result <- merge_data(data[surveys], clean = NULL)
    }
    expect_equal(nrow(result), 2)
  }
})

test_that("season selection handles tied report dates", {
  report <- data.table::copy(simulated_data[["2013"]][["contact"]][1])
  reports <- data.table::rbindlist(rep(list(report), 6))
  reports[, global_id := c("a", "a", "b", "c", "d", "e")]
  reports[, date := as.Date(c(
    "2014-01-01", "2014-01-01", "2014-01-02", "2014-01-02",
    "2013-11-01", "2014-04-02"
  ))]
  result <- merge_data(list(contact = reports), clean = "limit.season")
  expect_equal(result$date, as.Date(c(
    "2013-11-01", "2014-01-01", "2014-01-01", "2014-01-02", "2014-01-02"
  )))

  across_seasons <- data.table::data.table(date = as.Date(c(
    "2015-01-01", "2015-01-01", "2014-01-01", "2014-01-01"
  )))
  expect_equal(
    flusurvey:::limit_to_season(across_seasons)$date,
    as.Date(c("2014-01-01", "2014-01-01"))
  )

  for (month in 1:12) {
    peak <- as.Date(sprintf("2014-%02d-15", month))
    start_year <- if (month >= 11) 2014 else 2013
    end_year <- if (month <= 4) 2014 else 2015
    start <- as.Date(sprintf("%d-11-01", start_year))
    end <- as.Date(sprintf("%d-04-01", end_year))
    dates <- c(peak + 1, peak, start - 1, start, end, end + 1)
    tied <- data.table::data.table(date = c(dates, peak + 1, peak))
    expect_equal(
      flusurvey:::limit_to_season(tied),
      tied[date >= start & date <= end]
    )
  }
})

test_that("merge_data keeps ili.sudden.unknown as the sixth argument", {
  data <- simulated_data[["2013"]]["symptom"]
  expect_equal(
    merge_data(data, NULL, 3, "sample", c(18, 44, 64), 1),
    merge_data(data, clean = NULL, ili.sudden.unknown = 1)
  )
})

test_that("minimum symptom reports counts reporting days", {
  report <- data.table::copy(simulated_data[["2013"]][["symptom"]][1])
  reports <- data.table::rbindlist(rep(list(report), 6))
  reports[, global_id := rep(c("a", "b"), each = 3)]
  reports[global_id == "b", date := date + 0:2]

  result <- merge_data(list(symptom = reports), clean = "n.reports")
  expect_equal(as.character(result$global_id), rep("b", 3))
  expect_equal(result$nReports, rep(3L, 3))

  unfiltered <- merge_data(list(symptom = reports), clean = NULL)
  expect_equal(unfiltered[global_id == "a", nReports], rep(1L, 3))
})

test_that("remove.first removes all reports on each first reporting day", {
  report <- data.table::copy(simulated_data[["2013"]][["symptom"]][1])
  reports <- data.table::rbindlist(rep(list(report), 5))
  reports[, global_id := c("a", "a", "a", "b", "b")]
  reports[, date := date + c(7, 0, 0, 0, 0)]

  result <- merge_data(list(symptom = reports), clean = "remove.first")
  expect_equal(as.character(result$global_id), "a")
  expect_equal(result$date, reports$date[1])
})

test_that("merge_data flags contact reports with more physical than conversational contacts", {
  contact <- data.table::copy(simulated_data[["2013"]][["contact"]][1:3])
  counts <- grep("^(conversational|physical)\\.", colnames(contact))
  contact[, `:=`(global_id = "a", date = as.Date("2013-11-01") + 0:2)]
  contact[, (counts) := 2L]
  contact[2, "physical.work.19-44" := 3L]
  contact[3, "physical.other.65+" := NA_integer_]
  result <- merge_data(list(contact = contact), clean = character(0))
  expect_equal(result$physical.exceeds.conversational, c(FALSE, TRUE, FALSE))
  expect_equal(result[["physical.work.19-44"]][2], 3L)
})

test_that("physical.exceeds.conversational ignores sampled range answers", {
  contact <- data.table::copy(simulated_data[["2013"]][["contact"]][1:3])
  counts <- grep("^(conversational|physical)\\.", colnames(contact))
  contact[, `:=`(global_id = "a", date = as.Date("2013-11-01") + 0:2)]
  contact[, (counts) := lapply(.SD, as.character), .SDcols = counts]
  contact[, (counts) := "2"]
  contact[1, c("physical.work.19-44", "conversational.work.19-44") := "5-10"]
  contact[2, c("physical.work.19-44", "conversational.work.19-44") := list("11-12", "5-10")]
  contact[3, c("physical.work.19-44", "conversational.work.19-44") := list("10", "5-10")]
  for (seed in 1:20) {
    set.seed(seed)
    result <- merge_data(list(contact = contact), clean = character(0))
    expect_equal(result$physical.exceeds.conversational, c(FALSE, TRUE, FALSE))
  }
})

test_that("physical.exceeds.conversational does not flag open conversational answers", {
  contact <- data.table::copy(simulated_data[["2013"]][["contact"]][1:2])
  counts <- grep("^(conversational|physical)\\.", colnames(contact))
  contact[, `:=`(global_id = "a", date = as.Date("2013-11-01") + 0:1)]
  contact[, (counts) := lapply(.SD, as.character), .SDcols = counts]
  contact[, (counts) := "2"]
  contact[1, c("physical.work.19-44", "conversational.work.19-44") := list("150", "100+")]
  contact[2, c("physical.work.19-44", "conversational.work.19-44") := list("150", "50")]
  result <- merge_data(list(contact = contact), clean = character(0))
  expect_equal(result$physical.exceeds.conversational, c(FALSE, TRUE))
})

test_that("merge_data warns when joining contact and symptom surveys", {
  expect_warning(
    merge_data(simulated_data[["2013"]]), "contact_illness"
  )
  expect_no_warning(
    merge_data(simulated_data[["2013"]][c("background", "symptom")])
  )
  expect_no_warning(
    merge_data(simulated_data[["2013"]][c("background", "contact")])
  )
})

## One report per answer of the "home, 19-44" question, in the season ending in
## `season`; every other contact answer is 0.
band_contacts <- function(answers, season) {
  contact <- data.table::copy(simulated_data[["2013"]][["contact"]][
    rep(1, length(answers))
  ])
  counts <- grep("^(conversational|physical)\\.", colnames(contact))
  contact[, (counts) := lapply(.SD, as.character), .SDcols = counts]
  contact[, (counts) := "0"]
  contact[, `:=`(
    global_id = "a",
    date = as.Date(paste0(season - 1, "-12-01")) + seq_along(answers) - 1
  )]
  contact[, "conversational.home.19-44" := as.character(answers)]
  contact
}

## the answers 0 to 15 and one in each band, as stored in each season
band_codings <- list(
  "2010" = list(
    answers = c("7", "16-24", "25-49", "50-99", "100 or more"), season = 2010
  ),
  "2011" = list(answers = c("7", "16", "17", "18", "19"), season = 2011),
  "2012" = list(answers = c("7", "16", "25", "50", "100"), season = 2012),
  "2014" = list(answers = c("7", "16", "25", "50", "100"), season = 2014)
)

test_that("bands are resolved by their midpoint, lower edge or a sample in every coding", {
  for (coding in names(band_codings)) {
    reports <- band_contacts(
      band_codings[[coding]]$answers, band_codings[[coding]]$season
    )
    total <- function(...) {
      merge_data(list(contact = reports), clean = character(0), ...)[[
        "conversational.home.19-44"
      ]]
    }
    expect_equal(total(), c(7L, 20L, 37L, 74L, 150L), info = coding)
    expect_equal(total(bands = "lower"), c(7L, 16L, 25L, 50L, 100L),
                 info = coding)
    expect_equal(total(top.band = 200), c(7L, 20L, 37L, 74L, 200L),
                 info = coding)
    for (seed in 1:30) {
      set.seed(seed)
      sampled <- total(bands = "sample")
      expect_equal(sampled[1], 7L, info = coding)
      expect_true(all(sampled[2:5] >= c(16, 25, 50, 100) &
                        sampled[2:5] <= c(24, 49, 99, 150)), info = coding)
    }
  }
})

test_that("sampling a band reaches both of its edges", {
  reports <- band_contacts(rep("16", 400), 2014)
  set.seed(1)
  sampled <- merge_data(
    list(contact = reports), clean = character(0), bands = "sample"
  )[["conversational.home.19-44"]]
  expect_equal(range(sampled), c(16L, 24L))
  reports <- band_contacts(rep("100", 400), 2014)
  sampled <- merge_data(
    list(contact = reports), clean = character(0), bands = "sample",
    top.band = 110
  )[["conversational.home.19-44"]]
  expect_equal(range(sampled), c(100L, 110L))
})

test_that("a stored 16 to 19 is a band in 2010-11 only", {
  reports <- band_contacts(c("16", "19"), 2012)
  result <- merge_data(list(contact = reports), clean = character(0))
  expect_equal(result[["conversational.home.19-44"]], c(20L, 19L))
})

test_that("merge_data rejects a top.band below the open band", {
  expect_error(
    merge_data(simulated_data[["2013"]]["contact"], top.band = 99),
    "top.band"
  )
  expect_error(
    merge_data(simulated_data[["2013"]]["contact"], bands = "mean"),
    "should be one of"
  )
})

test_that("the flag compares bands by their limits in every coding", {
  for (coding in names(band_codings)) {
    reports <- band_contacts(
      band_codings[[coding]]$answers, band_codings[[coding]]$season
    )
    ## physical 20-ish contacts: the lowest band against smaller and larger
    ## conversational bands
    reports[, "physical.home.19-44" := reports[["conversational.home.19-44"]]]
    result <- merge_data(list(contact = reports), clean = character(0))
    expect_false(any(result$physical.exceeds.conversational), info = coding)
    reports[, "physical.home.19-44" := reports[["conversational.home.19-44"]][5]]
    result <- merge_data(list(contact = reports), clean = character(0))
    expect_equal(result$physical.exceeds.conversational,
                 rep(c(TRUE, FALSE), c(4, 1)), info = coding)
  }
})

test_that("contact totals are missing when any of their cells is", {
  contact <- data.table::copy(simulated_data[["2013"]][["contact"]][1:2])
  counts <- grep("^(conversational|physical)\\.", colnames(contact))
  contact[, `:=`(global_id = "a", date = as.Date("2013-11-01") + 0:1)]
  contact[, (counts) := 1L]
  contact[1, "conversational.work.19-44" := NA_integer_]
  result <- merge_data(list(contact = contact), clean = character(0))
  expect_equal(result$contact.cells.missing, c(1L, 0L))
  expect_true(is.na(result$conversational[1]))
  expect_true(is.na(result$conversational.work[1]))
  expect_true(is.na(result[["conversational.19-44"]][1]))
  expect_false(is.na(result$conversational.home[1]))
  expect_false(is.na(result$physical[1]))
  expect_equal(result$conversational[2], length(grep("^conversational\\.", colnames(contact))))
})

test_that("extract_data warns when a year holds the reports of another season", {
  data_2013 <- simulated_data[["2013"]]
  swapped <- list(`2013` = data_2013, `2014` = data_2013)
  expect_warning(
    extract_data(swapped, surveys = c("background", "symptom")),
    "2014.*2013/14"
  )
  expect_no_warning(
    extract_data(
      simulated_data, years = 2013:2014, surveys = c("background", "symptom")
    )
  )
})
