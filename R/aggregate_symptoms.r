## Whether any of the columns is positive ("t" or 1) in each row; missing
## values are not positive.
any_positive <- function(dt, columns) {
  positive <- vapply(columns, function(column) {
    as.character(dt[[column]]) %in% c("1", "t")
  }, logical(nrow(dt)))
  rowSums(matrix(positive, nrow = nrow(dt))) > 0
}

## Record the onset as answered: "sudden", "not.sudden", "dont_know" (explicit
## answer), "not.answered" (question asked, no answer) or "no.question" (no
## onset column at all). The fever questions settle onset only where they
## answer it.
onset_status <- function(dt) {
  n <- nrow(dt)
  onset.columns <- grep("\\.(suddenly|quickly)$", colnames(dt), value = TRUE)
  if (length(onset.columns) == 0) {
    return(rep("no.question", n))
  }
  status <- rep("not.answered", n)
  if ("symptoms.suddenly" %in% colnames(dt)) {
    status[which(dt$symptoms.suddenly == "dont_know")] <- "dont_know"
    status[which(dt$symptoms.suddenly == "yes")] <- "sudden"
    status[which(dt$symptoms.suddenly == "no")] <- "not.sudden"
  }
  for (fever.onset in intersect(c("fever.quickly", "fever.suddenly"),
                                colnames(dt))) {
    answer <- dt[[fever.onset]]
    not.yet <- status != "sudden"
    status[which(not.yet & answer == "yes")] <- "sudden"
    settled <- status %in% c("dont_know", "not.answered")
    status[which(settled & answer == "no")] <- "not.sudden"
  }
  status
}

##' Aggregate symptoms in symptom table to work out ILI etc.
##'
##' The recorded onset is kept in the column \code{onset}: "sudden",
##' "not.sudden", "dont_know" (an explicit answer), "not.answered" (the question
##' was asked but not answered) or "no.question" (the data have no onset
##' question). None of the last three establishes sudden onset.
##' \code{ili.sudden.unknown} sets how the last three are interpreted in the
##' derived columns \code{suddenly}, \code{ili} and \code{ili.fever}. It leaves
##' \code{onset} and the answers in the data unchanged. A report that already
##' fails another ILI criterion is not ILI, whatever its onset.
##'
##' The derived definitions follow the ECDC influenza-like illness case
##' definition (European Commission, 2018, Commission Implementing Decision
##' (EU) 2018/945) with these differences. \code{systemic.symptoms} is any of
##' tiredness, weakness or headache: muscle pain is not counted, and tiredness
##' and weakness stand in for malaise.
##' \code{fever.symptoms} is any fever column. \code{general.symptoms} is
##' \code{fever.symptoms} or \code{systemic.symptoms}. \code{resp.symptoms} is
##' any of sore throat, cough or shortness of breath, the respiratory criterion
##' of the ILI definition. \code{ari.symptoms} is any of those or runny nose.
##' It follows the respiratory criterion of the acute respiratory infection
##' definition of the same decision but omits sudden onset and a clinician's
##' judgement that an infection is the cause (the survey does not record it).
##' \code{ili.symptoms} needs \code{general.symptoms} and \code{resp.symptoms}.
##' \code{suddenly} comes from the symptom onset question and from the fever
##' onset questions: a sudden fever onset counts as sudden even where the
##' symptom onset question was answered "no". \code{ili} needs
##' \code{ili.symptoms} and \code{suddenly}. \code{ili.fever} also needs
##' \code{fever.symptoms}.
##'
##' @references European Commission (2018). Commission Implementing Decision
##'   (EU) 2018/945, section 3.20 (influenza).
##'   \url{https://eur-lex.europa.eu/eli/dec_impl/2018/945/oj}
##'
##' @param symptoms a data table of symptom reports
##' @param ili.sudden.unknown how to interpret reports where onset is unknown
##'   (see above): \code{NA} (the default) leaves \code{suddenly}, \code{ili}
##'   and \code{ili.fever} missing where onset is needed to decide, \code{1}
##'   counts unknown onset as sudden and \code{0} counts it as not sudden. Any
##'   other value is an error.
##' @return a data table with added columns, including \code{onset}
##' @author seb
##' @import data.table
##' @export
aggregate_symptoms <- function(symptoms, ili.sudden.unknown = NA) {
  check_ili_sudden_unknown(ili.sudden.unknown)
  dt <- copy(data.table(symptoms))
  ## calculate ili
  onset <- onset_status(dt)
  set(dt, j = "onset", value = onset)
  dt[, suddenly := fcase(
    onset == "sudden", "t",
    onset == "not.sudden", "f",
    default = NA_character_
  )]
  if (!is.na(ili.sudden.unknown)) {
    dt[is.na(suddenly), suddenly := ifelse(ili.sudden.unknown == 1, "t", "f")]
  }
  needs_fever <- !("fever" %in% colnames(dt)) &&
    "fever.temperature.range" %in% colnames(dt)
  if (needs_fever) {
    dt[, fever := as.integer(fever.temperature.range > 0)]
  }

  fever.symptoms <- intersect(c("fever", "fever.symptom"), colnames(dt))
  systemic.symptoms <- intersect(
    c("tired", "weakness", "headache"),
    colnames(dt)
  )
  resp.symptoms <- intersect(
    c("sore.throat", "cough", "shortness.breath"),
    colnames(dt)
  )
  ari.symptoms <- intersect(
    c("sore.throat", "cough", "shortness.breath", "blocked.runny.nose"),
    colnames(dt)
  )
  gi.symptoms <- intersect(c("vomiting", "diarrhoea"), colnames(dt))

  has_ili_columns <- length(c(fever.symptoms, systemic.symptoms)) > 0 &&
    length(resp.symptoms) > 0
  if (has_ili_columns) {
    dt[, fever.symptoms := any_positive(dt, fever.symptoms)]
    dt[, systemic.symptoms := any_positive(dt, systemic.symptoms)]
    dt[, resp.symptoms := any_positive(dt, resp.symptoms)]
    dt[, ari.symptoms := any_positive(dt, ari.symptoms)]
    dt[, fever.symptoms := ifelse(fever.symptoms, "t", "f")]
    dt[, systemic.symptoms := ifelse(systemic.symptoms, "t", "f")]
    dt[, resp.symptoms := ifelse(resp.symptoms, "t", "f")]
    dt[, ari.symptoms := ifelse(ari.symptoms, "t", "f")]
    dt[, general.symptoms := fever.symptoms == "t" | systemic.symptoms == "t"]
    dt[, general.symptoms := ifelse(general.symptoms, "t", "f")]
    dt[, ili.symptoms := general.symptoms == "t" & resp.symptoms == "t"]
    dt[, ili.symptoms := ifelse(ili.symptoms, "t", "f")]
    dt[, ili := ili.symptoms == "t" & suddenly == "t"]
    dt[, ili := ifelse(ili, "t", "f")]
  }

  has_ili_fever_columns <- length(fever.symptoms) > 0 &&
    length(systemic.symptoms) > 0 &&
    length(resp.symptoms) > 0
  if (has_ili_fever_columns) {
    dt[, ili.fever := fever.symptoms == "t" & ili == "t"]
    dt[, ili.fever := ifelse(ili.fever, "t", "f")]
  }

  if ("what.do.you.think" %in% colnames(dt)) {
    dt[, ili.self := (what.do.you.think == "ili")]
    dt[is.na(ili.self), ili.self := FALSE]
    dt[, ili.self := ifelse(ili.self, "t", "f")]
  }

  if (length(gi.symptoms) > 0) {
    dt[, gi := any_positive(dt, gi.symptoms)]
    dt[, gi := ifelse(gi, "t", "f")]
  }

  dt
}

check_ili_sudden_unknown <- function(ili.sudden.unknown) {
  valid_unknown <- length(ili.sudden.unknown) == 1 &&
    (is.na(ili.sudden.unknown) ||
       (is.numeric(ili.sudden.unknown) && ili.sudden.unknown %in% 0:1))
  if (!valid_unknown) {
    stop("`ili.sudden.unknown` must be one of NA, 0 or 1.", call. = FALSE)
  }
}
