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

# Data Visualization
ggplot(
  travel_summary,
  aes(x = Race, y = Percentage, fill = Race)
) +
  geom_col() +
  facet_wrap(~ Mode, scales = "free_y") +
  labs(
    title = "Transportation Mode by Race",
    subtitle = "2022 National Household Travel Survey",
    x = NULL,
    y = "Weighted Percentage (%)",
    caption = "Source: 2022 NHTS Trip Data"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "bottom"
  )
