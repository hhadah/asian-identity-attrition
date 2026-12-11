# Calculate anti-Asian hate crimes per 100,000 state residents.
# ucr_population_path is an all-person IPUMS USA CSV with YEAR, STATEFIP, PERWT.
# Use 1990 population before 2000, 2000 population in 2000-2009,
# and 2010 population from 2010 onward.
suppressPackageStartupMessages({
  library(data.table)
  library(readr)
  library(dplyr)
})

# This script is used to calculate
# the per 100,000 population
# for hate crimes

# Open ACS data

ACS <- data.table::fread(ucr_population_path, select = c("YEAR", "STATEFIP", "PERWT"))
ACS <- as.data.frame(ACS)
# Sum person weights within each Census state-year.
Population <- ACS %>%
  group_by(YEAR, STATEFIP) %>%
  summarise(Population = sum(PERWT)) |>
  mutate(merge_year = YEAR) |>
  rename(fstate = STATEFIP)

# Open Hate Crime Data
hate_crime_data <- read_csv(file.path(datasets,"hate_crime_data.csv")) |>
    mutate(merge_year = case_when(year < 2000 ~ 1990,
                                  year >= 2000 & year < 2010 ~ 2000,
                                  year >= 2010 ~ 2010),
                                )
# Attach the corresponding Census population denominator.

state_year <- left_join(
  hate_crime_data,
  Population,
  na_matches = "never",
  by = c("merge_year", "fstate")
)

state_year <- state_year |>
    mutate(hate_crimes_per_100000 = hate_crimes / Population * 100000)

write_csv(state_year, file.path(datasets, "hate_crime_data_per_thousands.csv"))

