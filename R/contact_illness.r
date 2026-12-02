##' Illness status of contact reports
##'
##' Classifies the day described by each contact report (\code{contact.date},
##' the day before the report) as ill, healthy or unknown, following a
##' longitudinal model of each participant in each season. A symptom report is
##' not needed on the contact day itself.
##'
##' \emph{Eligibility and follow-up.} A participant is eligible in a season if
##' they filed symptom reports on at least \code{min.reports} different days
##' and at least one of them reported no symptoms. Follow-up runs from the
##' first report without symptoms to the end given by \code{follow_up_end}.
##' Bouts are reconstructed from all symptom reports, including those of
##' ineligible participants and those
##' outside follow-up; eligibility and follow-up only decide which contact days
##' are classified. The column \code{follow_up} records the result:
##' "in follow-up", "before follow-up", "after follow-up" or "not eligible".
##' Contact days outside follow-up have an unknown status and are never
##' called healthy.
##'
##' \emph{Bouts.} Bouts and the days of illness come from
##' \code{\link{bout_evidence}}, the same reconstruction as in
##' \code{\link{bouts_of_illness}}: the answer to whether the symptoms are the
##' same as at the previous report, the dates of onset and recovery, and
##' intervening reports without symptoms decide which reports form a bout. A
##' report with a start and an end date (the end counted no later than the
##' report) supports the days between them. A report of continuing illness
##' supports the days from its start date to the report date, or only the report
##' date when it gives no start date: the onset is then unknown and the days
##' before it are unknown, but the report date is a day of illness, and a
##' contact describing it is classified as ill. Recovery on that date, or
##' illness on the following one, is not established. Days between known
##' illness days of the same bout are included as continuing illness. The
##' first symptomatic report is retained by the shared reconstruction even
##' when onset is unknown. Missing onset may be recovered from other reports
##' assigned to that same bout.
##'
##' \emph{Case definitions of bouts.} The symptoms of all reports of a bout are
##' combined first and the definitions applied to the result, so symptoms
##' reported in different questionnaires of one bout can jointly meet a
##' definition (see \code{\link{bout_evidence}}). Where the data lack the
##' symptom columns a definition is built from, it is positive if any report of
##' the bout is. Two adjacent illnesses that the answers separate keep their
##' own definitions.
##'
##' \emph{Daily status.} Within follow-up, \code{current_symptoms} is
##' "symptoms" on days in a bout. With \code{healthy = "follow-up"} every
##' other day is "no symptoms", with or without a report that day. With
##' \code{healthy = "report"} a day is "no symptoms" only if a report
##' without symptoms filed after it covers it, from the date of the previous
##' report to the day before the later report, up to a maximum of
##' \code{max.gap} days. Days before a participant's first
##' report, and days with no such report, are unknown. The exception is a
##' report with symptoms (or
##' without a known symptom status) whose dates give no usable interval:
##' missing, inconsistent, or an unknown end that is not "still ill". Its
##' illness cannot be placed, so every day since the participant's previous
##' report, up to and including its own date, is unknown (missing) unless
##' it lies in a bout. The same holds for the days before the report date of a
##' continuing illness without a start date. A continuing-illness report also
##' leaves the days after its date until the next report unknown unless bout
##' evidence covers them. A report without symptoms is taken as no acute
##' illness. By default (\code{chronic = "none"}) the function applies no rule
##' for chronic symptoms. With \code{chronic = "duration"}, the function treats
##' reports flagged by that assumption as no acute illness. Such reports
##' support no bout and leave no day unknown.
##'
##' The case-definition flags are known per report, not per day. A bout meeting
##' a definition at some point need not have had every symptom present on
##' every day of it. The \code{bout_} columns therefore describe the whole
##' bout and are the ones for bout-based exposure: positive on every day of a
##' bout that meets the definition on the combined symptoms of its reports,
##' negative if the combined evidence rules it out, and missing otherwise.
##' Uncertain report dates do not change a bout flag on only some days. The
##' daily \code{current_} columns are positive or negative within a bout only
##' on dates with a symptom report whose interval covers that date, assuming
##' that such a
##' report describes its own day, and are missing on other days of a bout:
##' the symptoms of those days are not known, but the participant is known to
##' be ill. Several reports on a day are combined: positive if any is
##' positive, otherwise missing if any is unknown. Outside bouts, within
##' follow-up and where status is not unknown, both are negative. The four
##' definitions (symptom-based ILI, with fever, self-assessed ILI and ARI) stay
##' separate.
##'
##' Read the symptom data with a \code{clean} argument in
##' \code{\link{extract_data}} that cannot drop symptom reports, as the default
##' cleaning (e.g., \code{"remove.first"}) can remove reports that support a
##' bout. Use \code{clean = c("unsuccessful.join",
##' "remove.bad.symptom.dates")} to clear invalid symptom dates without
##' dropping reports when reading a single survey. Cleared dates leave the
##' report without a usable interval, which is handled as above. If both
##' tables have a \code{season} column, eligibility, follow-up and bouts are
##' determined per participant and season.
##' @param contacts a data table of contact reports with columns
##' \code{global_id} and \code{contact.date}, and \code{season} if the
##' symptom reports have one
##' @param symptoms a data table of symptom reports, as returned by
##' \code{\link{extract_data}}, with columns \code{global_id}, \code{date},
##' \code{no.symptoms}, \code{symptoms.start.date}, \code{symptoms.end.date}
##' and \code{symptoms.end.option}. The columns \code{ili} (symptom-based
##' ILI), \code{ili.fever} (symptom-based ILI with fever), \code{ili.self}
##' (self-assessed ILI) and \code{resp.symptoms} (sore throat, cough or
##' shortness of breath) are used where present;
##' a missing column gives missing flags. The column \code{same} (the answer to
##' whether the symptoms are the same as in the previous report) is used where
##' present, and the symptom columns that \code{\link{aggregate_symptoms}}
##' derives the definitions from, so that bouts can be reconstructed and
##' classified as in \code{\link{bouts_of_illness}}.
##' @param healthy the rule for a day outside a bout within follow-up:
##' "follow-up" counts it as healthy, "report" only if a later report
##' without symptoms covers it
##' @param min.reports the minimum number of days with symptom reports for a
##' participant to be eligible in a season
##' @param follow_up_end where follow-up ends: \code{"last_healthy"} (the
##' default) at the last report without symptoms, or \code{"end_of_illness"}
##' at the later of that report and the last established illness day. A
##' reported recovery is capped at the report date; a continuing illness
##' without a recovery establishes illness only through the days supported by
##' reports. Contact days after follow-up have unknown status. Reports excluded
##' as chronic do not extend follow-up.
##' @param chronic an optional heuristic for chronic symptom reports:
##' \code{"none"} (the default) applies no rule; \code{"duration"} treats
##' reports with a valid interval of more than \code{chronic.days} days as
##' chronic. This is an assumption: a long duration alone does not show that
##' symptoms are chronic, and no rule for identifying chronic-only reports has
##' been agreed. A chronic condition is deliberately unused, because people
##' with one can also have an acute illness.
##' @param chronic.days the number of days beyond which a report counts as
##' chronic, for \code{chronic = "duration"}
##' @param max.gap maximum number of days covered before a symptom-free report
##' under \code{healthy = "report"}, as a non-negative whole number or
##' \code{Inf} (the default). Other choices include 14 or 21 days. Reports
##' treated as chronic follow the same rule.
##' @return the contact reports with added columns \code{follow_up} (see
##' above), \code{current_symptoms}
##' ("symptoms" or "no symptoms"), and a daily column \code{current_*} and a
##' bout column \code{bout_*} for each of \code{ili} (symptom-based),
##' \code{ili_fever} (symptom-based with fever), \code{ili_self}
##' (self-assessed), all "ILI" or "no ILI", and \code{resp}
##' ("resp" or "no resp": any of sore throat, cough or shortness of breath,
##' without runny nose, so narrower than the usual definition of acute
##' respiratory infection). Each is missing where the information is lacking
##' @examples
##' contacts <- extract_data(
##'   simulated_data, years = 2013:2014, surveys = c("background", "contact")
##' )
##' symptoms <- extract_data(
##'   simulated_data, years = 2013:2014, surveys = "symptom",
##'   clean = c("unsuccessful.join", "remove.bad.symptom.dates")
##' )
##' table(contact_illness(contacts, symptoms)$current_symptoms, useNA = "ifany")
##' @import data.table
##' @export
contact_illness <- function(contacts, symptoms, min.reports = 3,
                            healthy = c("follow-up", "report"),
                            chronic = c("none", "duration"),
                            chronic.days = NULL,
                            follow_up_end = c("last_healthy",
                                              "end_of_illness"),
                            max.gap = Inf) {
  check_max_gap(max.gap)
  chronic <- match.arg(chronic)
  healthy_rule <- match.arg(healthy)
  follow_up_end <- match.arg(follow_up_end)
  flag_cols <- c(
    ili = "ili", ili_fever = "ili.fever", ili_self = "ili.self",
    resp = "resp.symptoms"
  )
  contacts <- copy(data.table(contacts))
  symptoms <- copy(data.table(symptoms))
  ## participants are followed up per season where both tables have one
  group_by <- "global_id"
  if ("season" %in% colnames(contacts) && "season" %in% colnames(symptoms)) {
    group_by <- c(group_by, "season")
  }
  has_key <- function(x) {
    !Reduce(`|`, lapply(x[, group_by, with = FALSE], is.na))
  }
  symptoms <- symptoms[has_key(symptoms) & !is.na(date)]
  for (col in flag_cols) {
    if (!col %in% colnames(symptoms)) symptoms[, (col) := NA_character_]
  }
  symptoms[, row_id := seq_len(.N)]
  symptoms[, healthy := as.character(no.symptoms) == "t"]
  symptoms[is.na(healthy), healthy := FALSE]
  symptoms[, is_chronic := chronic_reports(
    symptoms, chronic, chronic.days
  )]

  work <- copy(symptoms)
  work[, participant_id := .GRP, by = group_by]
  ids <- unique(work[, c("participant_id", group_by), with = FALSE])
  work[, season := if ("season" %in% group_by) season else "all"]
  work[, no.symptoms := factor(as.character(no.symptoms), levels = c("f", "t"))]
  work[, same := if ("same" %in% colnames(work)) {
    factor(as.character(same), levels = c("yes", "no", "dont_know"))
  } else {
    factor(NA_character_, levels = c("yes", "no", "dont_know"))
  }]
  evidence <- bout_evidence(work, expand.days = FALSE, chronic = chronic,
                            chronic.days = chronic.days)
  usable <- evidence$reports[basis != "unresolved"]
  symptoms[, basis := usable$basis[match(row_id, usable$row_id)]]
  symptoms[, valid := !is.na(basis)]

  follow_up <- follow_up_table(symptoms, evidence, ids, group_by,
                               follow_up_end, min.reports)
  bout_days <- illness_days(evidence, ids, flag_cols)

  setorderv(symptoms, c(group_by, "date"))
  unresolved <- unknown_spans(symptoms, group_by)
  covered <- covered_spans(symptoms, group_by, max.gap)

  key_cols <- c(group_by, "contact.date")
  keys <- unique(contacts[has_key(contacts) & !is.na(contact.date),
                          key_cols, with = FALSE])
  keys <- merge(keys, follow_up[, c(group_by, "eligible", "fu_start", "fu_end"),
                                with = FALSE], by = group_by, all.x = TRUE)
  keys[, follow_up := fcase(
    is.na(eligible) | !eligible, "not eligible",
    contact.date < fu_start, "before follow-up",
    contact.date > fu_end, "after follow-up",
    default = "in follow-up"
  )]

  status <- merge_day_evidence(
    keys, key_cols, group_by, flag_cols,
    list(bout_days = bout_days, unresolved = unresolved, covered = covered,
         symptoms = symptoms, usable = usable)
  )
  status <- classify_contacts(status, healthy_rule, flag_cols)
  keep <- c(key_cols, "follow_up", "current_symptoms",
            paste0("current_", names(flag_cols)),
            paste0("bout_", names(flag_cols)))
  merge(contacts, status[, keep, with = FALSE], by = key_cols, all.x = TRUE)
}

## Checks that `max.gap` is a non-negative whole number or Inf.
check_max_gap <- function(max.gap) {
  valid <- is.numeric(max.gap) && length(max.gap) == 1 && !is.na(max.gap) &&
    max.gap >= 0 && (is.infinite(max.gap) || max.gap == floor(max.gap))
  if (!valid) {
    stop("'max.gap' must be a non-negative whole number or Inf", call. = FALSE)
  }
  invisible(max.gap)
}

## Eligibility and follow-up per participant: from the first report without
## symptoms to the end set by `follow_up_end`.
follow_up_table <- function(symptoms, evidence, ids, group_by,
                            follow_up_end, min.reports) {
  illness_ends <- copy(evidence$intervals)
  illness_ends[, season := NULL]
  illness_ends <- merge(illness_ends, ids, by = "participant_id")
  illness_ends <- illness_ends[, list(last_illness_end = if (.N) max(last.day)
                                      else as.Date(character())),
                               by = group_by]
  follow_up <- symptoms[, list(
    n_reports = uniqueN(date),
    fu_start = if (any(healthy)) min(date[healthy]) else as.Date(NA),
    fu_end = if (any(healthy)) max(date[healthy]) else as.Date(NA)
  ), by = group_by]
  follow_up <- merge(follow_up, illness_ends, by = group_by, all.x = TRUE)
  follow_up[follow_up_end == "end_of_illness" & !is.na(last_illness_end) &
              last_illness_end > fu_end, fu_end := last_illness_end]
  follow_up[, eligible := n_reports >= min.reports & !is.na(fu_start)]
  follow_up
}

## Days of illness with the case definitions of their bout.
illness_days <- function(evidence, ids, flag_cols) {
  bout_cols <- paste0("bout_", names(flag_cols))
  bout_flag_values <- copy(evidence$bouts[
    , c("participant_id", "season", "bout", unname(flag_cols)), with = FALSE
  ])
  setnames(bout_flag_values, unname(flag_cols), bout_cols)
  bout_days <- merge(evidence$intervals, bout_flag_values,
                     by = c("participant_id", "season", "bout"))
  bout_days[, season := NULL]
  bout_days <- merge(bout_days, ids, by = "participant_id")
  bout_days[, c("participant_id", "bout") := NULL]
  bout_days
}

## Spans of days with unknown status. A report that cannot be placed in time
## leaves every day since the previous report unknown. A continuing illness
## without a start date places only the report day: the days before it are
## unknown, as the onset is. A continuing illness gives no recovery date, so
## days after that report are uncertain until the next observation unless
## shared bout evidence covers them. Adds `previous_date` and `next_date` to
## `symptoms`.
unknown_spans <- function(symptoms, group_by) {
  symptoms[, previous_date := c(as.Date(NA), unique(date))[
    match(date, unique(date))
  ], by = group_by]
  unresolved <- symptoms[
    !healthy & !is_chronic & (!valid | basis == "still.ill.unknown.onset"),
    list(unknown_start = fifelse(is.na(previous_date), date, previous_date + 1),
         unknown_end = fifelse(valid, date - 1, date)),
    by = group_by
  ]
  symptoms[, next_date := c(unique(date)[-1], as.Date(NA))[
    match(date, unique(date))
  ], by = group_by]
  continuing <- symptoms[
    !healthy & !is_chronic & !is.na(symptoms.end.option) &
      symptoms.end.option == "still_ill" & is.na(symptoms.end.date) &
      !is.na(next_date) & next_date > date + 1,
    list(unknown_start = date + 1, unknown_end = next_date - 1), by = group_by
  ]
  rbind(unresolved, continuing)
}

## Spans of days before a later report without symptoms (or a chronic one),
## limited to `max.gap` days before that report.
covered_spans <- function(symptoms, group_by, max.gap) {
  symptoms[
    (healthy | is_chronic) & !is.na(previous_date),
    list(cover_start = if (is.infinite(max.gap)) previous_date else
           pmax(previous_date, date - max.gap), cover_end = date - 1),
    by = group_by
  ]
}

## Joins the evidence for each contact day onto the contact keys.
merge_day_evidence <- function(keys, key_cols, group_by, flag_cols, ev) {
  bout_cols <- grep("^bout_", colnames(ev$bout_days), value = TRUE)
  ## a contact day in two bouts takes the combined flags of both
  in_bout <- merge(keys[, key_cols, with = FALSE], ev$bout_days,
                   by = group_by, allow.cartesian = TRUE)
  in_bout <- in_bout[contact.date >= first.day & contact.date <= last.day]
  in_bout <- in_bout[, c(list(bouted = TRUE), lapply(.SD, any_t)),
                     by = key_cols, .SDcols = bout_cols]

  unknown <- days_within(keys, key_cols, group_by, ev$unresolved,
                         "unknown_start", "unknown_end")
  unknown[, unresolved := TRUE]
  covered <- days_within(keys, key_cols, group_by, ev$covered,
                         "cover_start", "cover_end")
  covered[, reported_healthy := TRUE]

  ## reports of the contact day whose interval includes that day
  same_day <- merge(
    ev$symptoms[, c("row_id", group_by, "date", unname(flag_cols)),
                with = FALSE],
    ev$usable[first.day <= date & last.day >= date, "row_id", with = FALSE],
    by = "row_id"
  )[, lapply(.SD, any_t), by = c(group_by, "date"),
    .SDcols = unname(flag_cols)]
  setnames(same_day, c("date", unname(flag_cols)),
           c("contact.date", paste0("day_", names(flag_cols))))

  status <- merge(keys, in_bout, by = key_cols, all.x = TRUE)
  status <- merge(status, unknown, by = key_cols, all.x = TRUE)
  status <- merge(status, same_day, by = key_cols, all.x = TRUE)
  merge(status, covered, by = key_cols, all.x = TRUE)
}

## The contact keys whose date lies in one of the participant's spans.
days_within <- function(keys, key_cols, group_by, spans, start, end) {
  days <- merge(keys[, key_cols, with = FALSE], spans,
                by = group_by, allow.cartesian = TRUE)
  unique(days[contact.date >= get(start) & contact.date <= get(end),
              key_cols, with = FALSE])
}

## Classifies each contact day as with symptoms, healthy or unknown.
classify_contacts <- function(status, healthy_rule, flag_cols) {
  flag_labels <- list(
    ili = c("ILI", "no ILI"), ili_fever = c("ILI", "no ILI"),
    ili_self = c("ILI", "no ILI"), resp = c("resp", "no resp")
  )
  ## days outside follow-up are unknown, never healthy
  status[, in_follow_up := follow_up == "in follow-up"]
  status[is.na(bouted) | !in_follow_up, bouted := FALSE]
  status[is.na(unresolved), unresolved := FALSE]
  status[is.na(reported_healthy), reported_healthy := FALSE]
  status[, healthy_day := in_follow_up & !bouted & !unresolved &
           (healthy_rule == "follow-up" | reported_healthy)]
  status[, current_symptoms := fcase(
    bouted, "symptoms",
    healthy_day, "no symptoms",
    default = NA_character_
  )]
  for (nm in names(flag_cols)) {
    lab <- flag_labels[[nm]]
    day_flag <- status[[paste0("day_", nm)]]
    bout_flag <- status[[paste0("bout_", nm)]]
    ## a bout overlapping an unplaced report may have met the definition
    status[, (paste0("current_", nm)) := fcase(
      bouted & day_flag == "t", lab[1],
      bouted & day_flag != "t", lab[2],
      healthy_day, lab[2],
      default = NA_character_
    )]
    status[, (paste0("bout_", nm)) := fcase(
      bouted & bout_flag == "t", lab[1],
      bouted & bout_flag != "t", lab[2],
      healthy_day, lab[2],
      default = NA_character_
    )]
  }
  status
}

## Flags chronic (as opposed to acute) reports, using the `chronic` rule.
chronic_reports <- function(symptoms, chronic, chronic.days) {
  if (chronic == "duration") {
    if (!(is.numeric(chronic.days) && length(chronic.days) == 1 &&
            !is.na(chronic.days))) {
      stop("'chronic.days' must be a single number when chronic = \"duration\"",
           call. = FALSE)
    }
    interval_end <- fcase(
      !is.na(symptoms$symptoms.end.date),
      pmin(symptoms$symptoms.end.date, symptoms$date),
      !is.na(symptoms$symptoms.end.option) &
        symptoms$symptoms.end.option == "still_ill", symptoms$date,
      default = as.Date(NA)
    )
    interval_start <- symptoms$symptoms.start.date
    valid <- !is.na(symptoms$no.symptoms) &
      as.character(symptoms$no.symptoms) == "f" &
      !is.na(interval_start) & !is.na(interval_end) &
      interval_start <= interval_end
    interval_days <- as.numeric(interval_end - interval_start) + 1
    return(valid & interval_days > chronic.days)
  }
  rep(FALSE, nrow(symptoms))
}
