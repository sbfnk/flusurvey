library('flusurvey')
library('tidyverse')
library('here')

source(here("analysis", "setup.R"))

## the bouts take a while to build, so they are kept between runs
create <- !file.exists(output_path("bouts_risk_factors.rds"))

if (create) {
  ## extract_data() drops a questionnaire missing from any requested season,
  ## so only the seasons with both questionnaires are requested
  seasons <- readRDS(survey_data_file())
  complete <- vapply(
    seasons, function(x) all(c("background", "symptom") %in% names(x)), logical(1)
  )
  years <- intersect(2012:2020, as.integer(names(seasons)[complete]))
  dt <- extract_data(seasons, years=years, surveys=c("background", "symptom"), clean = c("remove.first", "limit.season", "n.reports", "unsuccessful.join", "only.symptoms"))

  bouts <- bouts_of_illness(dt, symptomatic.only=FALSE)
  saveRDS(bouts, output_path("bouts_risk_factors.rds"))
}

bouts <- readRDS(output_path("bouts_risk_factors.rds"))

df_reduced <- bouts %>%
  as_tibble() %>%
  select(date,
         participant_id,
         season,
         starts_with("ili"),
         symptoms.start.date,
         symptoms.end.date,
         postcode,
         urban.rural,
         age,
         gender,
         vaccine.this.year,
         main.activity,
         occupation,
         highest.education,
         region,
         frequent.contact.children,
         nb.household,
         nb.household.children,
         pets.none,
         pets.dogs,
         pets.cats,
         pets.birds,
         pets.other,
         starts_with("risk."),
         smoke,
         transport,
         min.date,
         max.date,
         health.score) %>%
  mutate(any.ili = (!is.na(ili.symptoms) & ili.symptoms == "t") |
           (!is.na(ili) & ili == "t") |
           (!is.na(ili.fever) & ili.fever == "t") |
           (!is.na(ili.self) & ili.self == "t")) %>%
  mutate(symptoms.start.date =
           if_else(any.ili, symptoms.start.date, as.Date(NA_character_)),
         symptoms.end.date =
           if_else(any.ili, symptoms.end.date, as.Date(NA_character_))) %>%
  select(-any.ili) %>%
  distinct()

 saveRDS(df_reduced, output_path("bouts_reduced.rds"))

library('dplyr')
library('readr')

df_reduced <- readRDS(output_path("bouts_reduced.rds"))

write_csv(df_reduced, output_path("flusurvey_episodes.csv"))

df_reduced_jenny <- bouts %>%
  as_tibble() %>%
  filter(season == "2019/20",
         ili.symptoms == "t" | ili == "t" |
         ili.fever == "t" | ili.self == "t") %>%
  mutate(duration = symptoms.end.date - symptoms.start.date,
         duration = if_else(between(as.integer(duration), 0, 14),
                            as.integer(duration), NA_integer_)) %>%
  select(participant_id,
         age,
         gender,
         starts_with("risk."),
         starts_with("ili"),
         duration,
         starts_with("contact."),
         starts_with("visit."))

write_csv(df_reduced_jenny, output_path("flusurvey_hsb.csv"))

