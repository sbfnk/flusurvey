##' Clean and merge flusurvey data tables
##'
##' @param data the data to merge and clean, usually the result of
##' \code{read_data}. The surveys are joined in a fixed order (background,
##' contact, symptom), regardless of their order in \code{data}. The last one
##' present drives a rolling join. The result has one row per report of that
##' survey (the symptom reports, if present), each taking the latest report of
##' the other surveys on or before its date. For several reports from an earlier
##' survey on the same day, the last report is used. Any other survey name
##' gives an error.
##'
##' Joining the contact and symptom surveys gives a warning. The join pairs
##' each symptom report with the latest earlier contact report, however long
##' before it was filed, and a contact report describes one day whereas a
##' symptom report describes the week before it. With
##' 'unsuccessful.join' the symptom reports without an earlier contact report
##' are dropped, shortening episodes of illness. To link the two, extract
##' the symptom and contact surveys separately and classify the contact reports
##' with \code{\link{contact_illness}}.
##' @param clean cleaning options, NULL for no cleaning, otherwise a vector of
##' cleans to perform (by default all):
##' - 'remove.first', whether to remove reports from the first reporting day,
##' - 'remove.bad.symptom.dates', whether to remove bad symptom dates: symptom
##' end of symptoms before start of symptoms, symptoms reported to have started
##' or ended after date of report. Such dates are set to missing. Other start
##' dates are kept as reported, and the logical column
##' \code{illness.ongoing.at.entry} flags those before the participant's first
##' report in the data, after any season limiting.
##' When the first reporting day is removed, its flag is copied to reports
##' in the same bout under the default bout boundary rules.
##' \code{\link{bouts_of_illness}} copies the flag to the bouts.
##' \code{\link{get_incidence}} excludes bouts with
##' \code{illness.ongoing.at.entry} from the incidence if called with
##' \code{exclude = "ongoing.at.entry"}.
##' - 'remove.bad.health.scores', whether to remove health scores <0 or >100
##' - 'limit.season', whether to limit a flu season to November -> April
##' (when surveys are merged, the limit applies to the last survey merged:
##' the symptom survey, if present)
##' - 'remove.postcodes', whether to remove postcodes
##' - 'n.reports', whether to exclude those with fewer than \code{min.reports}
##' symptom reporting days
##' - 'unsuccessful.join', whether to exclude those with unsuccesful joins (e.g.
##' if symptoms are reported without a background survey present; the web site
##' should have prevented this, but doesn't appear to have done so)
##' - 'only.symptoms', whether to exclude those that have no report without
##' symptoms in a season. Someone who is ill at every report may have joined
##' or reported only because they were ill, so keeping them may introduce
##' selection bias, most likely upwards in incidence and prevalence. Leave it
##' out of \code{clean} for analyses that need these participants.
##' @param min.reports minimum number of symptom reporting days per participant
##' (ignored if 'min.reports' is not given as a cleaning option)
##' @param bands how to turn a banded contact answer into a number: the
##' midpoint of the band, rounded down ("midpoint"), its lower edge ("lower"),
##' or a count drawn at random from the band ("sample"). Exact counts are kept
##' as they are. The open band "100+" counts as \code{top.band} at its
##' midpoint, as 100 at its lower edge, and is sampled from 100 to
##' \code{top.band}.
##' @param age.breaks a vector of the highest age (in whole years) in each age
##' group except the last (first age group starts at 0 years of age). The last
##' group is open-ended. The default gives the groups 0-18, 19-44, 45-64 and
##' 65+, matching the age bands of the contact questions.
##' @param max.band.count the largest number of people accepted in a single age
##' band of the household. There is no limit by default, as households in
##' institutions such as care homes can be large. Larger counts are set to
##' missing. \code{nb.household} is then missing too. The counts include the
##' participant. A band ticked as present without a number counts as one
##' person. A household with no band ticked gets a missing
##' \code{nb.household}.
##' @param top.band the number that stands for the open band "100+" (see
##' \code{bands}), at least 100. The default is the value used by Eames et al.
##' (2012, PLoS Comput Biol 8:e1002425).
##' @param ili.sudden.unknown how to interpret reports where sudden onset is
##' unknown, passed to \code{\link{aggregate_symptoms}}: \code{NA} (the
##' default) leaves \code{ili} and \code{ili.fever} missing where onset is
##' needed to decide, \code{1} counts unknown onset as sudden and \code{0} as
##' not sudden. The recorded onset is kept in \code{onset}.
##' @return a rolling-joined data table. \code{day.of.week} (1 for Monday to 7
##' for Sunday) is that of the report date. If the contact survey is included,
##' \code{contact.date} is the day the contacts describe (the day before the
##' report) and \code{contact.day.of.week} is its day of the week. Use these
##' rather than \code{day.of.week} when analysing contacts.
##'
##' Contact totals are built from banded answers. The contact questions accept
##' 0 to 15 contacts as exact counts, then the bands 16-24, 25-49, 50-99 and
##' 100+, the last of which has no upper limit. From the 2011-12 season each
##' band is stored as its lowest count (16, 25, 50, 100), in 2010-11 as 16 to
##' 19 and in 2009-10 as its label. The season is taken from the report date
##' and the bands are converted as set by \code{bands} and \code{top.band}.
##' The totals are therefore approximate wherever a band was chosen, and
##' \code{"lower"} gives lower bounds. The recorded codes are in
##' \code{options$contact.bands}, \code{options$contact.bands.2010} and
##' \code{options$contact.bands.2009}. Ranges written as "5-10" are treated as
##' bands too.
##' \code{physical.exceeds.conversational} is \code{TRUE} for reports with more
##' physical than conversational contacts in any setting and age group, judged
##' by the limits of the bands, so it does not depend on \code{bands} or the
##' seed. An open conversational band is never flagged. The counts themselves
##' are not changed.
##'
##' If the background survey is included, \code{self} records who filled in the
##' report: "self", "household_member" or "someone_else".
##' @author seb
##' @examples
##' dt <- merge_data(simulated_data[["2013"]])
##' table(dt$ili)
##'
##' ## only remove each participant's first reporting day
##' merge_data(simulated_data[["2013"]], clean = "remove.first")
##' @import data.table
##' @importFrom lubridate interval years
##' @importFrom plyr revalue
##' @importFrom stats runif
##' @export
merge_data <- function(
  data,
  clean = c(
    "remove.first",
    "remove.bad.symptom.dates",
    "remove.bad.health.scores",
    "limit.season",
    "remove.postcodes",
    "n.reports",
    "unsuccessful.join",
    "only.symptoms"
  ),
  min.reports = 3,
  bands = c("midpoint", "lower", "sample"),
  age.breaks = c(18, 44, 64),
  ili.sudden.unknown = NA,
  max.band.count = Inf,
  top.band = 150
) {
  bands <- match.arg(bands)
  if (!is.numeric(top.band) || length(top.band) != 1 || is.na(top.band) ||
        top.band < 100) {
    stop("'top.band' must be a single number of at least 100.", call. = FALSE)
  }
  survey_order <- c("background", "contact", "symptom")
  if (!all(names(data) %in% survey_order)) {
    stop(
      "Unknown survey(s) ",
      toString(paste0("'", setdiff(names(data), survey_order), "'")),
      "; expected some of ", toString(paste0("'", survey_order, "'")), ".",
      call. = FALSE
    )
  }
  if (anyDuplicated(names(data))) {
    stop("Each survey can be given only once.", call. = FALSE)
  }
  ## put the surveys in order first: the last table drives the rolling join
  data <- data[intersect(survey_order, names(data))]
  if (all(c("contact", "symptom") %in% names(data))) {
    warning(
      "The contact and symptom surveys are joined by report date, which ",
      "pairs each symptom report with the latest earlier contact report ",
      "however long before it was filed, and (with 'unsuccessful.join') ",
      "drops symptom reports that have none. To link contacts to illness, ",
      "extract them separately and use contact_illness().",
      call. = FALSE
    )
  }
  dt_list <- list()
  ## Check for an empty `clean` first, because match.arg() maps NULL to
  ## the first choice
  if (length(clean) == 0) {
    clean <- character(0)
  } else {
    clean <- match.arg(clean, several.ok = TRUE)
  }
  for (name in names(data)) {
    dt <- copy(data.table(data[[name]]))
    if (name != utils::tail(names(data), 1)) {
      ## keep the last report per day for the rolling join
      dt <- dt[!duplicated(dt[, list(global_id, date)], fromLast = TRUE)]
    }

    if ("limit.season" %in% clean && name == utils::tail(names(data), 1)) {
      dt <- limit_to_season(dt)
    }

    dt <- switch(name,
      symptom = clean_symptom(dt, clean, min.reports, ili.sudden.unknown),
      background = clean_background(dt, age.breaks, max.band.count),
      contact = clean_contact(dt, bands, top.band),
      dt
    )

    if ("id" %in% colnames(dt)) {
      setnames(dt, "id", paste(name, "id", sep = "."))
    }
    if ("timestamp" %in% colnames(dt)) dt[, timestamp := NULL]

    setkey(dt, global_id, date)
    dt_list[[name]] <- dt
  }

  res <- join_surveys(dt_list)

  if ("unsuccessful.join" %in% clean) {
    res <- remove_unsuccessful_joins(res)
  }

  setkey(res, date, global_id)

  if ("remove.postcodes" %in% clean) {
    res <- res[,
      setdiff(colnames(res), grep("postcode$", colnames(res), value = TRUE)),
      with = FALSE
    ]
  }

  ## take the columns to convert from the joined table, because a t/f column
  ## can appear in an earlier survey only
  convert_logical_columns(res, res)
}

## Keep the season containing the earliest date with the most reports.
limit_to_season <- function(dt) {
  ## figure out date with most reports, this defines the season
  reports <- dt[, .N, date]
  max_date <- min(reports[N == max(N), date])
  ## season begins on 1 November before the maximum date
  if (lubridate::month(max_date) >= 11) {
    season_start <- as.Date(paste(year(max_date), 11, 1, sep = "-"))
  } else {
    season_start <- as.Date(paste(year(max_date) - 1, 11, 1, sep = "-"))
  }
  ## season ends on 1 April after the maximum date
  if (lubridate::month(max_date) <= 4) {
    season_end <- as.Date(paste(year(max_date), 4, 1, sep = "-"))
  } else {
    season_end <- as.Date(paste(year(max_date) + 1, 4, 1, sep = "-"))
  }
  dt[date >= season_start & date <= season_end]
}

## Joins the surveys, each onto the one before it, by the closest earlier date.
join_surveys <- function(dt_list) {
  res <- dt_list[[length(dt_list)]]
  if (length(dt_list) > 1) {
    for (i in rev(seq_len(length(dt_list) - 1))) {
      res <- dt_list[[i]][res, roll = TRUE]
    }
  }

  res <- res[nzchar(as.character(global_id), keepNA = TRUE)]

  res[, day.of.week := (wday(date) - 2) %% 7 + 1]
  res[, month := month(date)]
  res
}

## Drops the rows in which any of the surveys is missing.
remove_unsuccessful_joins <- function(res) {
  id_cols <- grep("\\.id$", colnames(res), value = TRUE)
  for (col in id_cols) {
    res <- res[!is.na(get(col))]
  }
  res
}

## Turns the character columns of `reference` that only hold "t" and "f" into
## factors in `res`.
convert_logical_columns <- function(res, reference) {
  char_columns <-
    which(
      vapply(colnames(res), function(x) class(reference[[x]]), "") ==
        "character",
      TRUE
    )

  tf <-
    names(char_columns)[vapply(names(char_columns), function(x) {
      length(setdiff(
        c("t", "f"), setdiff(unique(reference[[x]]), NA_character_)
      )) == 0
    }, TRUE)]

  for (column in tf) res[, paste(column) := factor(get(column))]

  res
}

## ---- symptom survey ---------------------------------------------------------

clean_symptom <- function(dt, clean, min.reports, ili.sudden.unknown) {
  dt <- aggregate_symptoms(dt, ili.sudden.unknown = ili.sudden.unknown)
  dt[, nReports := uniqueN(date), by = global_id]
  if ("n.reports" %in% clean) {
    dt <- dt[nReports >= min.reports]
  }

  dt[, min.date := min(date), by = global_id]
  dt[, max.date := max(date), by = global_id]

  if ("remove.bad.symptom.dates" %in% clean) {
    remove_bad_symptom_dates(dt)
  }

  ## remove reports from each participant's first reporting day
  if ("remove.first" %in% clean) {
    if ("illness.ongoing.at.entry" %in% colnames(dt) &&
          "no.symptoms" %in% colnames(dt)) {
      evidence <- copy(dt)
      if (!"symptoms.end.date" %in% colnames(evidence)) {
        evidence[, symptoms.end.date := as.Date(NA)]
      }
      evidence[, `:=`(participant_id = global_id, season = 1L,
                      evidence.row = seq_len(.N))]
      evidence <- reconstruct_bouts(evidence)
      evidence[!is.na(bout), illness.ongoing.at.entry :=
                 illness.ongoing.at.entry |
                 any(illness.ongoing.at.entry & date == min.date),
               by = list(global_id, bout)]
      dt[evidence$evidence.row, illness.ongoing.at.entry :=
           evidence$illness.ongoing.at.entry]
    }
    dt <- dt[date > min.date]
  }

  if ("remove.bad.health.scores" %in% clean) {
    dt <- remove_bad_health_scores(dt)
  }

  if ("only.symptoms" %in% clean) {
    dt <- keep_symptom_free_reporters(dt)
  }
  dt
}

## Sets symptom dates that cannot be right to missing, by reference.
remove_bad_symptom_dates <- function(dt) {
  ## remove end date before start date
  if (length(
    intersect(c("symptoms.start.date", "symptoms.end.date"), colnames(dt))
  ) == 2) {
    dt[
      !is.na(symptoms.end.date) & !is.na(symptoms.start.date) &
        symptoms.end.date < symptoms.start.date,
      c("symptoms.start.date", "symptoms.end.date") := list(
        as.Date(NA_character_),
        as.Date(NA_character_)
      )
    ]
  }
  ## remove start date after reporting date
  if ("symptoms.start.date" %in% colnames(dt)) {
    dt[
      !is.na(symptoms.start.date) & symptoms.start.date > date,
      symptoms.start.date := as.Date(NA_character_)
    ]
  }
  ## keep the reported start date and flag illness that began before the
  ## first report (ongoing at entry), for later steps to handle
  if ("symptoms.start.date" %in% colnames(dt)) {
    dt[,
      illness.ongoing.at.entry :=
        !is.na(symptoms.start.date) & symptoms.start.date < min.date
    ]
  }
  ## remove end date after reporting date
  if ("symptoms.end.date" %in% colnames(dt)) {
    dt[
      !is.na(symptoms.end.date) & symptoms.end.date > date,
      symptoms.end.date := as.Date(NA_character_)
    ]
  }
  invisible(dt)
}

remove_bad_health_scores <- function(dt) {
  if (!"health.score" %in% colnames(dt)) {
    return(dt)
  }
  dt[
    health.score < 0 | health.score > 100,
    health.score := NA_real_
  ]
}

## Keeps the participants with at least one report without symptoms.
keep_symptom_free_reporters <- function(dt) {
  no.symptoms <-
    dt[, list(no.symptoms.reports = sum(no.symptoms == "t", na.rm = TRUE)),
      by = global_id
    ]
  dt <- merge(dt, no.symptoms, by = "global_id", all.x = TRUE)
  dt <- dt[no.symptoms.reports > 0]
  dt[, no.symptoms.reports := NULL]
  dt
}

## ---- background survey ------------------------------------------------------

clean_background <- function(dt, age.breaks, max.band.count) {
  dt <- add_age(dt, age.breaks)
  convert_household_counts(dt)
  add_living_with_children(dt)
  dt <- add_postcode_regions(dt)
  add_highest_education(dt)
  add_household_members(dt, max.band.count)
  dt
}

## calculate birthdates, age and agegroup
add_age <- function(dt, age.breaks) {
  if ("birthmonth" %in% colnames(dt)) {
    dt[, birthdate := as.Date(paste0(birthmonth, "-01"))]
  } else {
    dt[, birthyear := gsub("-.*$", "", birthyear)]
    dt[, birthdate := as.Date(paste0(birthyear, "-01-01"))]
  }
  dt[, age := interval(birthdate, date) %/% years(1)]
  ## remove negative ages
  dt[age < 0, birthdate := NA]
  dt[age < 0, age := NA]

  ## ages are whole years. Each group includes its upper limit and the next
  ## group starts one year later, as in the contact age bands
  age.breaks <- sort(age.breaks, na.last = TRUE)
  agegroup_labels <- paste0(
    c(0, age.breaks + 1), "-", c(age.breaks, "")
  )
  agegroup_labels[length(agegroup_labels)] <-
    paste0(if (length(age.breaks)) max(age.breaks) + 1 else 0, "+")
  dt[, agegroup := cut(
    age,
    breaks = c(-Inf, age.breaks, Inf),
    labels = agegroup_labels
  )]
  dt
}

convert_household_counts <- function(dt) {
  for (
    household.column in grep("^nb\\.household", colnames(dt), value = TRUE)
  ) {
    if (is.factor(dt[, get(household.column)])) {
      dt[
        ,
        paste(household.column) :=
          as.integer(as.character(get(household.column)))
      ]
    }
  }
  invisible(dt)
}

## Set missing household counts to zero. In the 2009/10 and 2010/11 seasons the
## background questionnaire only asks for the number of household members in
## each age band, and a blank answer means nobody in the household is in that
## band. Modifies the counts by reference.
fill_household_counts <- function(dt) {
  for (nb.name in grep("^nb\\.", colnames(dt), value = TRUE)) {
    dt[is.na(get(nb.name)), paste(nb.name) := 0]
  }
  invisible(dt)
}

## calculate auxiliary variable: living with children
add_living_with_children <- function(dt) {
  if ("household.0.4" %in% colnames(dt)) {
    dt[
      ,
      living.with.children :=
        as.integer((household.0.4 == "t" | household.5.18 == "t"))
    ]
  } else {
    fill_household_counts(dt)
    dt[
      ,
      living.with.children :=
        as.integer((nb.household.0.4 > 0 | nb.household.5.18 > 0))
    ]
  }
  invisible(dt)
}

## clean postcodes and add regional and urban/rural information
add_postcode_regions <- function(dt) {
  urban_rural_data <- copy(urban_rural)
  urban_rural_names <- colnames(urban_rural_data)
  regions_data <- copy(regions)
  regions_data[region == "M99999999", region := "Isle of Man"]
  regions_names <- colnames(regions_data)
  for (col in grep("postcode$", colnames(dt), value = TRUE)) {
    ## clean postcode
    dt[, paste(col) := toupper(sub("[[:blank:]]+$", "", get(col)))]
    dt[!nzchar(as.character(get(col))), paste(col) := NA]
    ## set settlement type and country information
    col_prefix <- sub("postcode$", "", col)
    setnames(
      urban_rural_data, seq_along(urban_rural_names),
      paste0(col_prefix, urban_rural_names)
    )
    dt <- merge(dt, urban_rural_data, by = col, all.x = TRUE)
    dt[, paste0(col_prefix, "country") := factor(revalue(
      x = get(paste0(col_prefix, "country")),
      replace = c(
        "W" = "wales",
        "N" = "northern_ireland",
        "S" = "scotland",
        "E" = "england"
      ),
      warn_missing = FALSE
    ))]
    ## set regional information
    setnames(
      regions_data, seq_along(regions_names),
      paste0(col_prefix, regions_names)
    )
    dt <- merge(dt, regions_data, by = col, all.x = TRUE)
    dt[, paste0(col_prefix, "region") := factor(tolower(gsub(
      " ", "_",
      get(paste0(col_prefix, "region")),
      fixed = TRUE
    )))]

    add_urban_rural(dt, col_prefix)
  }
  dt
}

## Classifies settlements as urban or rural; the codes depend on the country.
add_urban_rural <- function(dt, col_prefix) {
  settlement_type <- paste0(col_prefix, "settlement.type")
  urban_rural_col <- paste0(col_prefix, "urban.rural")
  ## the urban and rural settlement types of each country
  settlement_types <- list(
    list(c("england", "wales"), c(1, 5), c(2, 3, 4, 6, 7, 8)),
    list("scotland", c(1, 2), c(3, 4, 5, 6, 7)),
    list("northern_ireland", c(1, 2, 3, 4), c(5, 6, 7))
  )
  for (types in settlement_types) {
    dt[
      country %in% types[[1]] & get(settlement_type) %in% types[[2]],
      paste(urban_rural_col) := 1
    ]
    dt[
      country %in% types[[1]] & get(settlement_type) %in% types[[3]],
      paste(urban_rural_col) := 0
    ]
  }

  dt[, paste(urban_rural_col) := factor(
    get(urban_rural_col),
    levels = c(0, 1),
    labels = c("rural", "urban")
  )]
  invisible(dt)
}

## highest education level
add_highest_education <- function(dt) {
  dt[, highest.education := NA_character_]
  edu_columns <-
    grep("^(no\\.)?education(\\.|$)", colnames(dt), value = TRUE)
  for (col in edu_columns) {
    dt[get(col) == "t", highest.education := col]
  }
  dt[, highest.education := factor(highest.education,
    levels = c(
      "no.education", "education.gcse",
      "education.alevels", "education.bsc",
      "education.msc", "education.stillin"
    )
  )]
  if ("education" %in% colnames(dt)) {
    dt[
      is.na(highest.education) & !is.na(education),
      highest.education := education + 1L
    ]
  }
  invisible(dt)
}

## household members
add_household_members <- function(dt, max.band.count) {
  hh_columns <- grep("^nb.household\\.", value = TRUE, colnames(dt))
  for (col in hh_columns) {
    indicator_col <- sub("nb.", "", col, fixed = TRUE)
    if (indicator_col %in% colnames(dt)) {
      dt[get(indicator_col) == "f", paste(col) := 0]
      ## ticked as present without a number: at least one person
      dt[get(indicator_col) == "t" & is.na(get(col)), paste(col) := 1]
    }
    dt[get(col) > max.band.count, paste(col) := NA]
  }
  dt[, nb.household := rowSums(.SD),
    .SDcols = hh_columns
  ]
  ## a zero total means no band was filled in. Every household has at least
  ## one member, so zero is recorded as missing
  dt[nb.household == 0, nb.household := NA_real_]
  dt[, nb.household.children := rowSums(.SD),
    .SDcols = c("nb.household.0.4", "nb.household.5.18")
  ]
  invisible(dt)
}

## ---- contact survey ---------------------------------------------------------

clean_contact <- function(dt, bands, top.band) {
  types <- c("conversational", "physical")
  contact_columns <-
    grep(paste0("^", "(", paste(types, collapse = "|"), ")\\."),
      value = TRUE, colnames(dt)
    )

  ## the coding of the bands depends on the season, which ends in the year of
  ## the later of its two calendar years
  season <- year(dt$date) + (month(dt$date) >= 7)
  limits <- lapply(
    setNames(contact_columns, contact_columns),
    function(column) contact_limits(dt[[column]], season)
  )

  ## Compare the limits before any band is resolved. Flag a report only if the
  ## smallest possible physical count exceeds the largest possible
  ## conversational count; an open band has no largest count.
  dt[, physical.exceeds.conversational := FALSE]
  for (pcol in grep("^physical\\.", contact_columns, value = TRUE)) {
    ccol <- sub("^physical", "conversational", pcol)
    if (ccol %in% contact_columns) {
      dt[
        which(limits[[pcol]]$lower > limits[[ccol]]$upper),
        physical.exceeds.conversational := TRUE
      ]
    }
  }

  for (column in contact_columns) {
    dt[, paste(column) := resolve_contact_bands(
      limits[[column]], bands, top.band
    )]
  }
  add_contact_totals(dt, types, contact_columns)

  ## the survey asks about the previous day, so contacts date from the day
  ## before the report
  dt[, contact.date := date - 1]
  dt[, contact.day.of.week := (wday(contact.date) - 2) %% 7 + 1]
  dt
}

## The smallest and largest count an answer allows, as integers. Coded bands
## are first turned back into their labels; the largest count of an open band
## is NA. Answers without digits give NA for both.
contact_limits <- function(x, season) {
  x <- as.character(x)
  x[x == "NULL"] <- NA_character_
  for (coding in list(
    list(rows = season == 2011, bands = "contact.bands.2010"),
    list(rows = season >= 2012, bands = "contact.bands")
  )) {
    codes <- flusurvey::options[[coding$bands]]
    coded <- which(coding$rows & x %in% names(codes))
    x[coded] <- codes[x[coded]]
  }
  digits <- function(text) as.integer(gsub("[^0-9]", "", text))
  lower <- digits(sub("-.*$", "", x))
  upper <- ifelse(grepl("-", x, fixed = TRUE), digits(sub("^.*-", "", x)), lower)
  upper[grepl("\\+\\s*$|or more", x)] <- NA_integer_
  list(lower = lower, upper = upper)
}

## Turns the limits of the answers into counts: the lower limit, the midpoint
## (rounded down) or a random count between the limits. An open band counts as
## `top.band` at its midpoint and runs up to it for sampling.
resolve_contact_bands <- function(limits, bands, top.band) {
  lower <- limits$lower
  upper <- limits$upper
  open <- is.na(upper) & !is.na(lower)
  upper[open] <- top.band
  banded <- which(!is.na(lower) & upper > lower)
  counts <- lower
  if (bands == "midpoint") {
    counts[banded] <- (lower[banded] + upper[banded]) %/% 2L
    counts[open] <- top.band
  } else if (bands == "sample") {
    counts[banded] <- as.integer(runif(
      length(banded), lower[banded], upper[banded] + 1
    ))
  }
  as.integer(counts)
}

## Adds the number of contacts by type, by type and setting, and by type and
## age group.
add_contact_totals <- function(dt, types, contact_columns) {
  settings <-
    unique(sub("^.*\\.([^.]*)\\..*$", "\\1", contact_columns))
  agegroups <-
    unique(sub("^.*\\.[^.]*\\.([^.]*)$", "\\1", contact_columns))

  columns <- list()
  for (type in types) {
    type_columns <-
      grep(paste0("^", type), contact_columns, value = TRUE)
    columns[[type]] <- type_columns
    for (setting in settings) {
      setting_columns <-
        grep(paste0("^", type, "\\.", setting), contact_columns,
          value = TRUE
        )
      columns[[paste(type, setting, sep = ".")]] <- setting_columns
    }
    for (agegroup in agegroups) {
      agegroup_columns <-
        grep(paste0("^", type, "\\.[^.]*\\.", agegroup),
          contact_columns,
          value = TRUE
        )
      columns[[paste(type, agegroup, sep = ".")]] <- agegroup_columns
    }
  }

  for (column_name in names(columns)) {
    dt[,
      paste(column_name) := as.integer(rowSums(.SD, na.rm = TRUE)) *
        ifelse(rowSums(is.na(.SD)) == ncol(.SD), NA, 1L),
      .SDcols = columns[[column_name]]
    ]
  }
  invisible(dt)
}
