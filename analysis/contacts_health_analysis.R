library("flusurvey")
library("tidyr")
library("dplyr")
library("cowplot")
library("lubridate")
library("ggplot2")
library("data.table")
library("here")

source(here("analysis", "setup.R"))

dt_back_symptoms <- extract_data(
  survey_data_file(),
  years = 2012:2013,
  surveys = c("background", "symptom")
)
## Contacts and symptom reports for the illness status are read as in
## contacts.R.
dt_contacts <- extract_data(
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

## Contact days outside follow-up have an unknown status and are dropped.
joined <- contact_illness(dt_contacts, dt_symptoms, healthy = "follow-up")
joined <- joined[!is.na(current_symptoms)]
joined[, health.status := factor(
  ifelse(current_symptoms == "symptoms", "ill", "healthy"),
  levels = c("ill", "healthy")
)]

dt_inc <- get_incidence(dt_back_symptoms, incidence.columns = "ili.symptoms")
setnames(dt_inc, "week", "date")

inc <- dt_inc[, list(date, season, incidence = ili.symptoms / N)]
setkey(inc, season, date)
setkey(joined, season, date)

dc <- inc[joined, roll = TRUE]
dc[, week := floor_date(date, "week")]
dc[, month := floor_date(date, "month")]

contacts <- dc |>
  mutate(
    week = floor_date(date, "week"),
    month = floor_date(date, "month")
  )

saveRDS(contacts, output_path("contacts_health.rds"))

contacts <- readRDS(output_path("contacts_health.rds"))

hvsw <- contacts |>
  group_by(season, week, health.status) |>
  summarise(
    mc = median(conversational, na.rm = TRUE),
    incidence = unique(incidence),
    n = n(),
    .groups = "drop"
  ) |>
  filter(n >= 15) |>
  select(-n) |>
  pivot_wider(names_from = health.status, values_from = mc) |>
  filter(!is.na(ill), !is.na(healthy))

hvsm <- dc |>
  group_by(season, month, health.status) |>
  summarise(
    mc = median(conversational, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) |>
  filter(n >= 15) |>
  select(-n) |>
  pivot_wider(names_from = health.status, values_from = mc) |>
  filter(!is.na(ill), !is.na(healthy))

p <- ggplot(hvsw, aes(x = healthy, y = ill)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_cowplot()
save_plot(output_path("dc_vs_dc_mean.pdf"), p)

s <- stats::lm(formula = ill ~ healthy, data = hvsw)
print(confint(s))
print(summary(s))

hdcw <- hvsw |>
  pivot_longer(
    cols = c(ill, healthy),
    names_to = "health.status",
    values_to = "contacts"
  ) |>
  unite(status_season, health.status, season, remove = FALSE)

hdcm <- hvsm |>
  pivot_longer(
    cols = c(ill, healthy),
    names_to = "health.status",
    values_to = "contacts"
  ) |>
  unite(status_season, health.status, season, remove = FALSE)

p <- ggplot(
  hdcm,
  aes(x = month, group = status_season, y = contacts, colour = health.status)
) +
  geom_line()
save_plot(output_path("contacts_by_month_health.pdf"), p)

hvsl <- hvsw |>
  pivot_longer(
    cols = c(ill, healthy),
    names_to = "health.status",
    values_to = "mc"
  )

p <- ggplot(hvsl, aes(x = incidence, y = mc, color = health.status)) +
  geom_point() +
  geom_smooth(method = "lm") +
  scale_colour_brewer("Health status", palette = "Set1") +
  xlab("Incidence of ILI symptoms") +
  ylab("Median number of contacts") +
  theme_cowplot() +
  theme(legend.position = "top")
save_plot(output_path("contacts_vs_incidence.pdf"), p)

s <- stats::lm(
  formula = mc ~ incidence,
  data = hvsl |> filter(health.status == "healthy")
)
print("Model for healthy:")
print(confint(s))
print(summary(s))

s <- stats::lm(
  formula = mc ~ incidence,
  data = hvsl |> filter(health.status == "ill")
)
print("Model for ill:")
print(confint(s))
print(summary(s))
