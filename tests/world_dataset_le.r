suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(tibble)
})
source("lib/life_expectancy.r")
source("mortality/world_dataset_functions.r")

fluseason <- function(date) {
  ifelse(month(date) <= 9,
         paste0(year(date) - 1, "-", year(date)),
         paste0(year(date), "-", year(date) + 1))
}

expect_close <- function(actual, expected) {
  stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-8)))
}

age_groups <- c("0-14", "15-64", "65-74", "75-84", "85+")
annual_deaths <- c(2113.120779, 56270.450649, 60784.612057, 91626.102229, 119482.142857)
mean_population <- c(6127233.255082, 26751604.322117, 4543119.533299, 2636928.093382, 945074.384893)
dates <- seq(as.Date("2024-10-01"), as.Date("2025-09-30"), by = "day")

hmd <- expand.grid(date = dates, age_group = age_groups) |>
  as_tibble() |>
  mutate(
    age_group = as.character(.data$age_group),
    iso3c = "CAN",
    source = "mortality_org",
    type = 3,
    n_age_groups = 5,
    le_source_type = 3,
    deaths = annual_deaths[match(.data$age_group, age_groups)] / 365,
    population = mean_population[match(.data$age_group, age_groups)]
  )

# Simulate a higher-priority source publishing only the 85+ group for part of
# the season. Global age-by-age priority selection removes HMD's 85+ values
# for those dates; LE recomputation must retain the complete HMD schedule.
statcan <- expand.grid(date = dates[1:92], age_group = "85+") |>
  as_tibble() |>
  mutate(
    age_group = as.character(.data$age_group),
    iso3c = "CAN",
    source = "statcan",
    type = 3,
    n_age_groups = 4,
    le_source_type = 3,
    deaths = 119482.142857 / 365,
    population = 945074.384893
  )

raw <- bind_rows(hmd, statcan)
by_source <- filter_by_source_priority(raw, c(2, 3, 1), min_type = 2)
recomputed <- recompute_period_le(by_source, "fluseason")
stopifnot(nrow(recomputed) == 1)
expect_close(recomputed$le_recomputed, 81.62)

# A source with a complete set of labels but only partial 85+ date coverage is
# not a complete life table either.
partial_terminal <- hmd |>
  filter(.data$age_group != "85+" | .data$date %in% dates[1:92])
partial_recomputation <- recompute_period_le(
  filter_by_source_priority(partial_terminal, c(2, 3, 1), min_type = 2),
  "fluseason"
)
stopifnot(nrow(partial_recomputation) == 0)

# The old global source-priority selection loses HMD's terminal age group.
globally_prioritized <- raw |>
  group_by(.data$iso3c, .data$date, .data$age_group) |>
  arrange(match(.data$source, c("statcan", "mortality_org"))) |>
  slice(1) |>
  ungroup()
old_recomputation <- recompute_period_le(globally_prioritized, "fluseason")
stopifnot(nrow(old_recomputation) == 0)

cat("Source-coherent period life expectancy checks passed.\n")
