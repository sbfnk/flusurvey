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

ili <- contacts |>
  as.data.frame() |>
  filter(!is.na(current_ili), !is.na(age)) |>
  mutate(
    ili = as.integer(current_ili == "ILI"),
    age = as.numeric(scale(age)),
    conversational = as.numeric(scale(conversational)),
    physical = as.numeric(scale(physical)),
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

# Occupation is only asked of people in work, and work location of people in
# work or education. Those not asked are put at the reference level, so that
# their contact days are kept and main activity carries the difference; a
# separate "not asked" level would be determined by main activity, and the
# model could not tell the two apart.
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
    cores = 4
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
