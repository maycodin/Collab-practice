# Dummy COVID-19 analysis: collaboration practice
# Data: dataA.csv and dataB.csv (ECDC-style daily cases/deaths by country)
# Each section can be owned by a different collaborator.

library(here)
library(dplyr)
library(ggplot2)

# ---- 1. Load & combine (Owner: ______) ----
dataA <- read.csv(here("dataA.csv"))
dataB <- read.csv(here("dataB.csv"))

covid <- bind_rows(A = dataA, B = dataB, .id = "source") |>
  select(-X) |>
  mutate(date_reported = as.Date(date_reported)) |>
  distinct(date_reported, country_territory_code, .keep_all = TRUE)

# ---- 2. Quick checks (Owner: ______) ----
str(covid)
summary(covid)
colSums(is.na(covid))
table(covid$continent)

# ---- 3. Country summary (Owner: ______) ----
country_summary <- covid |>
  group_by(continent, countries_and_territories, population_2019) |>
  summarise(total_cases  = sum(cases,  na.rm = TRUE),
            total_deaths = sum(deaths, na.rm = TRUE),
            .groups = "drop") |>
  mutate(cases_per_100k = total_cases / population_2019 * 1e5,
         cfr_percent    = 100 * total_deaths / total_cases) |>
  arrange(desc(cases_per_100k))

head(country_summary, 10)

# ---- 4. Plots (Owner: ______) ----
dir.create(here("output"), showWarnings = FALSE)

p1 <- covid |>
  group_by(continent, date_reported) |>
  summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(date_reported, cases, colour = continent)) +
  geom_line() +
  labs(title = "Reported cases over time by continent", x = NULL, y = "Cases") +
  theme_minimal()
ggsave(here("output", "cases_by_continent.png"), p1, width = 8, height = 5)

p2 <- country_summary |>
  slice_max(cases_per_100k, n = 15) |>
  ggplot(aes(reorder(countries_and_territories, cases_per_100k), cases_per_100k)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 15 countries: cases per 100k", x = NULL, y = "Cases per 100k") +
  theme_minimal()
ggsave(here("output", "top15_cases_per_100k.png"), p2, width = 7, height = 5)

# ---- 5. Simple model (Owner: ______) ----
# Do countries with more cases per 100k have higher case-fatality?
model <- lm(cfr_percent ~ log10(cases_per_100k) + continent,
            data = filter(country_summary, total_cases > 100))
summary(model)

# ---- 6. Save outputs ----
write.csv(country_summary, here("output", "country_summary.csv"), row.names = FALSE)
