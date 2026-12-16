#Writer: Shang Hsuan Huang

library(tidyverse)
library(knitr)

# Data
trips <- read_csv("data/tripv2pub.csv.gz")

# Data Wrangling
travel_data <- trips |>
  select(R_RACE, TRIPMODE, WTTRDFIN) |>
  mutate(
    R_RACE = as.integer(R_RACE),
    TRIPMODE = as.integer(TRIPMODE),
    Race = factor(
      R_RACE,
      levels = c(1, 2, 3, 4, 5, 6, 97),
      labels = c(
        "White",
        "Black or African American",
        "Asian",
        "American Indian / Alaska Native",
        "Native Hawaiian / Pacific Islander",
        "Multiple races",
        "Other race"
      )
    ),
    Mode = factor(
      TRIPMODE,
      levels = 1:7,
      labels = c(
        "Driver",
        "Passenger",
        "Public Transit",
        "School Bus",
        "Walking",
        "Biking",
        "Other"
      )
    )
  ) |>
  filter(
    !is.na(Race),
    !is.na(Mode),
    !is.na(WTTRDFIN),
    WTTRDFIN > 0
  )

# Weighted Statistics
travel_summary <- travel_data |>
  group_by(Race, Mode) |>
  summarise(
    Trips = n(),
    Weighted_Trips = sum(WTTRDFIN),
    .groups = "drop"
  ) |>
  group_by(Race) |>
  mutate(
    Percentage = Weighted_Trips / sum(Weighted_Trips) * 100
  ) |>
  ungroup()

# Summary Table
travel_summary |>
  select(Race, Mode, Percentage) |>
  pivot_wider(
    names_from = Mode,
    values_from = Percentage,
    values_fill = 0
  ) |>
  kable(
    digits = 2,
    caption = "Weighted Transportation Mode by Race (%)"
  )
