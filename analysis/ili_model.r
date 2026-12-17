library("flusurvey")
library("dplyr")
library("brms")
library("here")

source(here("analysis", "setup.R"))

options(mc.cores = 4)

dt_back_contacts <- extract_data(
  survey_data_file(),
  years = 2012:2013,
  surveys = c("background", "contact"),
  clean = "unsuccessful.join"
)
dt_symptoms <- extract_data(
  survey_data_file(),
  years = 2012:2013,
  surveys = c("background", "symptom"),
  clean = "remove.bad.symptom.dates"
)
contacts <- contact_illness(dt_back_contacts, dt_symptoms)

# Contacts on a day of illness are mostly a consequence of the illness, as
# people who are ill stay at home. The outcome is therefore the onset of a bout
# of ILI with fever 2 to 7 days after a contact day on which the participant was
# well, allowing for the incubation period. Contact days just before the onset
# of any bout are left out, as symptoms may already have begun. Fever is
# required as without it a sudden cold with a headache counts as ILI.
# A bout without a reported start date is dated by its first symptom report, so
# its onset may lie up to one reporting interval earlier than the date used.
bouts <- as.data.frame(bouts_of_illness(dt_symptoms))
onsets <- bouts |>
  filter(ili.fever == "t") |>
  distinct(global_id, season, onset = symptoms.start.date)
any_onsets <- bouts |>
  distinct(global_id, season, onset = symptoms.start.date)
# Bouts whose reports leave fever or sudden onset unanswered may or may not be
# ILI with fever, so contact days before their onset have no known outcome.
unknown_onsets <- bouts |>
  filter(is.na(ili.fever)) |>
  distinct(global_id, season, onset = symptoms.start.date)

# A contact day is kept only if a later symptom report shows whether an onset
# followed it.
last_report <- dt_symptoms |>
  as.data.frame() |>
  group_by(global_id, season) |>
  summarise(last_report = max(date), .groups = "drop")

ili <- contacts |>
  as.data.frame() |>
  filter(
    follow_up == "in follow-up", current_symptoms == "no symptoms",
    !is.na(age)
  ) |>
  inner_join(last_report, by = c("global_id", "season")) |>
  filter(last_report >= contact.date + 7) |>
  mutate(
    next_day = contact.date + 1, from = contact.date + 2, to = contact.date + 7
  ) |>
  anti_join(any_onsets, by = join_by(global_id, season, next_day == onset)) |>
  anti_join(
    unknown_onsets, by = join_by(global_id, season, from <= onset, to >= onset)
  ) |>
  mutate(row = row_number())
followed_by_onset <- ili |>
  semi_join(
    onsets, by = join_by(global_id, season, from <= onset, to >= onset)
  ) |>
  pull(row)

# Contact numbers are heavily skewed, so they enter on the log scale.
ili <- ili |>
  mutate(
    ili = as.integer(row %in% followed_by_onset),
    age = as.numeric(scale(age)),
    conversational = as.numeric(scale(log1p(conversational))),
    physical = as.numeric(scale(log1p(physical))),
    month = factor(format(contact.date, "%m")),
    day.of.week = factor(contact.day.of.week)
  ) |>
  select(
    participant_id, ili, age, gender, month, day.of.week, nb.household,
    nb.household.children, main.activity, occupation, highest.education,
    urban.rural, work.urban.rural, enclosed.indoor.space, public.transport,
    conversational, physical
  )
colnames(ili) <- gsub("\\.", "_", colnames(ili))

# Only some participants are asked about occupation and work location. Set the
# others to the reference level.
working <- c(
  "paid_employment_full_time", "paid_employment_part_time", "self_employed"
)
ili <- ili |>
  mutate(
    occupation = replace(
      occupation, !(main_activity %in% working), levels(occupation)[1]
    ),
    work_urban_rural = replace(
      work_urban_rural, !(main_activity %in% c(working, "school")),
      levels(work_urban_rural)[1]
    )
  )

# Household sizes are grouped, as the largest answers are implausible. A
# question that was asked but not answered gets a level of its own, so that the
# contact days are kept: dropping them changes the estimates more than the
# covariates do.
with_missing <- function(x) {
  x <- droplevels(x)
  if (!anyNA(x)) return(x)
  factor(replace(as.character(x), is.na(x), "missing"),
         levels = c(levels(x), "missing"))
}
ili <- ili |>
  mutate(
    nb_household = cut(
      nb_household, c(-Inf, 1, 2, 3, 4, Inf), labels = c("1", "2", "3", "4", "5+")
    ),
    nb_household_children = cut(
      nb_household_children, c(-Inf, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+")
    ),
    across(where(is.factor), with_missing)
  )

# brm drops incomplete rows separately for each model. Keep only complete rows
# so that all models are fitted to the same data and can be compared.
n_before <- nrow(ili)
ili <- ili[complete.cases(ili), ]
message(n_before - nrow(ili), " of ", n_before, " contact days dropped for missing covariates")

variates <- c(
  "age", "gender", "month", "day_of_week", "nb_household",
  "nb_household_children", "main_activity", "occupation",
  "highest_education", "urban_rural", "work_urban_rural",
  "enclosed_indoor_space", "public_transport", "conversational", "physical"
)

fit_ili <- function(terms) {
  # normal(0, 1) prior on the intercept, and on the coefficients if the model has any
  prior <- set_prior("normal(0, 1)", class = "Intercept")
  if (any(!grepl("|", terms, fixed = TRUE) & terms != "1")) {
    prior <- prior + set_prior("normal(0, 1)", class = "b")
  }
  brm(
    reformulate(terms, response = "ili"),
    data = ili,
    family = bernoulli,
    prior = prior,
    chains = 4,
    cores = 4,
    control = list(adapt_delta = 0.95)
  )
}

ili_models <- list(
  random = fit_ili("1"),
  random_contact = fit_ili(c("conversational", "physical")),
  individual = fit_ili("(1 | participant_id)"),
  variate = fit_ili(variates),
  variate_individual = fit_ili(c(variates, "(1 | participant_id)"))
)

saveRDS(ili_models, output_path("ili_models.rds"))

png(output_path("ili_model.png"))
print(mcmc_plot(ili_models$variate, variable = "^b_", regex = TRUE))
dev.off()
