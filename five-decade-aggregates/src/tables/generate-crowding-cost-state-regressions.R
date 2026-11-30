# generate-crowding-cost-state-regressions.R
#
# State-level regressions of mean persons-per-bedroom on mean annual housing
# cost (2020$), by tenure (owner/renter) and year (1980/2020), under four
# specifications:
#   1. household-weighted crowding, states weighted equally (Figure 4)
#   2. person-weighted crowding, states weighted equally
#   3. household-weighted crowding, states weighted by households
#   4. person-weighted crowding, states weighted by persons
#
# Reads the aggregates produced by:
#   src/tables/generate-crowding-cost-state-tenure-decade.R
# 50 states + DC.
#
# Outputs:
# - five-decade-aggregates/output/raw/crowding_cost_state_regressions.csv

library(dplyr)
library(readr)
library(purrr)

out_dir <- "five-decade-aggregates/output/raw"

# ----- Step 1: Load aggregates ----- #
# weighted_count is households in the HHWT file and persons in the PERWT file
ppbr_household <- read_csv(
  file.path(out_dir, "ppbr_state_tenure_decade.csv"),
  show_col_types = FALSE
)

ppbr_person <- read_csv(
  file.path(out_dir, "ppbr_person_state_tenure_decade.csv"),
  show_col_types = FALSE
)

cost <- read_csv(
  file.path(out_dir, "housing_cost_state_tenure_decade.csv"),
  show_col_types = FALSE
)

# ----- Step 2: Join and filter to 50 states + DC, 1980 + 2020 ----- #
states <- c(datasets::state.name, "District of Columbia")

reg_data <- bind_rows(
  ppbr_household |> mutate(crowding = "household"),
  ppbr_person |> mutate(crowding = "person")
) |>
  select(STATEFIP, YEAR, tenure, state_name, crowding, mean_ppbr, weighted_count) |>
  inner_join(
    cost |> select(STATEFIP, YEAR, tenure, mean_annual_cost_2020),
    by = c("STATEFIP", "YEAR", "tenure")
  ) |>
  filter(state_name %in% states, YEAR %in% c(1980L, 2020L))

# ----- Step 3: Specifications ----- #
specs <- tribble(
  ~spec, ~crowding,    ~state_weights,
  1L,    "household",  "equal",
  2L,    "person",     "equal",
  3L,    "household",  "households",
  4L,    "person",     "persons"
)

# ----- Step 4: Fit each specification x tenure x year ----- #
# Slope and SE are rescaled to "ppbr per $10,000" (cost is in 5-digit $)
run_regression <- function(crowding_type, state_weights, tenure_type, year) {
  df <- reg_data |>
    filter(crowding == crowding_type, tenure == tenure_type, YEAR == year)

  if (state_weights == "equal") {
    df$wt <- 1
  } else {
    df$wt <- df$weighted_count
  }

  fit <- lm(mean_ppbr ~ mean_annual_cost_2020, data = df, weights = wt)

  tibble(
    crowding = crowding_type,
    state_weights = state_weights,
    tenure = tenure_type,
    YEAR = year,
    n_states = nrow(df),
    slope_per_10k = coef(fit)[["mean_annual_cost_2020"]] * 1e4,
    se_per_10k = summary(fit)$coefficients["mean_annual_cost_2020", "Std. Error"] * 1e4,
    r2 = summary(fit)$r.squared
  )
}

regressions <- bind_rows(
  # 1. household crowding, states weighted equally
  run_regression("household", "equal", "owner", 1980),
  run_regression("household", "equal", "owner", 2020),
  run_regression("household", "equal", "renter", 1980),
  run_regression("household", "equal", "renter", 2020),
  # 2. person crowding, states weighted equally
  run_regression("person", "equal", "owner", 1980),
  run_regression("person", "equal", "owner", 2020),
  run_regression("person", "equal", "renter", 1980),
  run_regression("person", "equal", "renter", 2020),
  # 3. household crowding, states weighted by households
  run_regression("household", "households", "owner", 1980),
  run_regression("household", "households", "owner", 2020),
  run_regression("household", "households", "renter", 1980),
  run_regression("household", "households", "renter", 2020),
  # 4. person crowding, states weighted by persons
  run_regression("person", "persons", "owner", 1980),
  run_regression("person", "persons", "owner", 2020),
  run_regression("person", "persons", "renter", 1980),
  run_regression("person", "persons", "renter", 2020)
) |>
  left_join(specs, by = c("crowding", "state_weights")) |>
  relocate(spec)

# ----- Step 5: Save ----- #
write_csv(
  regressions,
  file.path(out_dir, "crowding_cost_state_regressions.csv")
)

