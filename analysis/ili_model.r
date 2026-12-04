library("flusurvey")
library("dplyr")
library("brms")
library("here")

source(here("analysis", "setup.R"))

options(mc.cores = 4)

## Contacts and illness are linked by contact_illness(), which classifies each
## contact day against the bouts of illness reconstructed from all symptom
## reports, as in contacts.R.
dt_back_contacts <- extract_data(
  survey_data_file(),
  years = 2012:2013,
  surveys = c("background", "contact"),
  clean = c(
    "remove.first", "remove.bad.symptom.dates", "remove.bad.health.scores",
    "remove.postcodes", "n.reports", "unsuccessful.join", "only.symptoms"
  )
)
dt_symptoms <- extract_data(
  survey_data_file(),
  years = 2012:2013,
  surveys = c("background", "symptom"),
  clean = "remove.bad.symptom.dates"
)
contacts <- contact_illness(dt_back_contacts, dt_symptoms)

## One row per contact day with known illness status
ili <- contacts |>
  as.data.frame() |>
  filter(!is.na(current_ili), !is.na(age)) |>
  mutate(
    ili = as.integer(current_ili == "ILI"),
    age = as.numeric(scale(age)),
    conversational = as.numeric(scale(conversational)),
    physical = as.numeric(scale(physical)),
    month = factor(month),
    day.of.week = factor(day.of.week)
  ) |>
  select(
    participant_id, ili, age, gender, month, day.of.week, nb.household,
    nb.household.children, main.activity, occupation, highest.education,
    urban.rural, work.urban.rural, enclosed.indoor.space, public.transport,
    conversational, physical
  )
colnames(ili) <- gsub("\\.", "_", colnames(ili))

variates <- c(
  "age", "gender", "month", "day_of_week", "nb_household",
  "nb_household_children", "main_activity", "occupation",
  "highest_education", "urban_rural", "work_urban_rural",
  "enclosed_indoor_space", "public_transport", "conversational", "physical"
)

fit_ili <- function(terms) {
  brm(
    reformulate(terms, response = "ili"),
    data = ili,
    family = bernoulli,
    prior = set_prior("normal(0, 1)", class = "b"),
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
