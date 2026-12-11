library("dplyr")
library("magrittr")
library("lubridate")
library("brms")
library("docopt")
library("here")

source(here("analysis", "setup.R"))

options(mc.cores = parallel::detectCores())
rstan::rstan_options(auto_write = TRUE)

"Script for modelling flusurvey contact data.

Usage: contact_model.r [options]

Options:
  -t --type=<contact.type>                 contact type
  -m --model=<model>                       model to use (base, variate, individual)
  -h --help                                print this help message
" -> doc

if (!interactive()) {
  opts <- docopt(doc)
  if (opts[["help"]])
  {
    print(opts)
    quit(save = "no")
  }
}

type <- opts[["type"]]
model <- opts[["model"]]

contacts <- readRDS(output_path("contacts_health.rds"))

dt_back_contacts <- contacts %>%
    mutate(month_name = as.character(month(date, label=TRUE, abbr=FALSE))) %>%
    mutate(weekday=(contact.day.of.week %in% 1:5)) %>%
    ## in per cent, so that the prior on the coefficients is wide on its scale
    mutate(incidence = 100 * incidence)

colnames(dt_back_contacts) <- gsub("\\.", "_", colnames(dt_back_contacts))

## Occupation is only asked of people in work, and work location of people in
## work or education. Those not asked are put at the reference level, so that
## their contact days are kept and main activity carries the difference; a
## separate "not asked" level would be determined by main activity, and the
## model could not tell the two apart.
working <- c(
  "paid_employment_full_time", "paid_employment_part_time", "self_employed"
)
dt_back_contacts <- dt_back_contacts %>%
  mutate(
    occupation = replace(
      occupation, !(main_activity %in% working), levels(occupation)[1]
    ),
    work_urban_rural = replace(
      work_urban_rural, !(main_activity %in% c(working, "school")),
      levels(work_urban_rural)[1]
    )
  )

participants <-
  data.frame(global_id=unique(dt_back_contacts$global_id)) %>%
  mutate(new_participant_id=1:n())

contacts <- dt_back_contacts %>%
  left_join(participants, by="global_id") %>%
  select(-global_id, contacts=!!sym(type)) %>%
  rename(global_id=new_participant_id) %>%
  filter(!is.na(contacts))

options <- list(
  family=negbinomial,
  data=contacts,
  chains=2,
  cores=2,
  iter=4000
)

variables <- c("agegroup", "weekday", "month_name", "gender", "nb_household", "nb_household_children", "main_activity", "occupation", "highest_education", "incidence", "current_symptoms", "incidence:current_symptoms", "urban_rural", "work_urban_rural", "enclosed_indoor_space", "public_transport")

if (model=="random") {
  formula <- 1
} else if (model=="variate") {
  formula <- paste(c(1, variables), collapse = "+")
} else if (model=="individual") {
  formula <- paste(c("(1 | global_id)", variables), collapse = "+")
} else {
  stop("Unknown model")
}

options[["formula"]] <- as.formula(paste("contacts", formula, sep = "~"))

## Under a flat prior, a covariate level whose few rows all report no contacts
## has no finite estimate, and the sampler diverges
if (model != "random") {
  options[["prior"]] <- prior(normal(0, 5), class = "b")
}

fit <- do.call(brm, options)

saveRDS(fit, output_path(paste0(type, "_", model, ".rds")))
