################################################################################
# GENERATE SAVED FORECASTS (2025, 2027) FOR THE SHINY DASHBOARD
# Output: predictions_<YEAR>.csv (same columns as predictions_2024.csv)
#
# Uses the fitted model in nb_temporal.rds:
#   Model_Calls ~ Day_of_Week + Month + Year_centered + log_lag7 +
#                 lag7_missing + (1 | FDID)
#   family = nbinom2, dispformula = ~ log(avg_daily_calls + 1)
#
# Feature construction (checked by reproducing predictions_2024.csv exactly):
#   - Day_of_Week: 1 = Monday ... 7 = Sunday
#   - Year_centered: Year - 2023
#   - avg_daily_calls: mean Model_Calls over valid 2020-2023 training days
#   - log_lag7: log(calls 7 days earlier + 1); when that day is unavailable,
#     log(avg_daily_calls + 1) with lag7_missing = 1
#   - 95% bounds: NB quantiles (0.025, 0.975) using the predicted dispersion
#
# Forecasts are issued in 7-day blocks starting Jan 1. Each block's origin is
# the day before it starts, and lag7 only uses data observed by that origin.
# Lags come from valid 2025 days in full_test_final_2025.csv. No 2024 data is
# available, so the first block (and any day whose lag day is not Valid) uses
# lag7_missing = 1.
################################################################################

suppressMessages({
  library(glmmTMB)
  library(dplyr)
  library(readr)
})

# Forecast year: Rscript make_predictions.R 2027  (defaults to 2025).
# Years without observed data (e.g. 2027) get lag7_missing = 1 throughout.
args <- commandArgs(trailingOnly = TRUE)
YEAR <- if (length(args) > 0) as.integer(args[1]) else 2025
model <- readRDS("nb_temporal.rds")

# Training averages used for the offset-style term and lag imputation
model_daily <- read_csv("model_daily.csv", show_col_types = FALSE)
fd_avg <- model_daily %>%
  filter(reporting_status == "Valid") %>%
  group_by(FDID) %>%
  summarise(avg_daily_calls = mean(Model_Calls), .groups = "drop")

# 2025 observed calls (for lags and the `actual` column)
obs_2025 <- read_csv("full_test_final_2025.csv", show_col_types = FALSE) %>%
  transmute(
    FDID = as.integer(FDID),
    date = as.Date(Date),
    reporting_status,
    actual = Observed_calls
  ) %>%
  filter(format(date, "%Y") == as.character(YEAR))

lag_lookup <- obs_2025 %>%
  filter(reporting_status == "Valid") %>%
  transmute(FDID, date = date + 7, lag_value = actual)

# Forecast grid: every modeled department x every day of the year
dates <- seq(as.Date(sprintf("%d-01-01", YEAR)),
             as.Date(sprintf("%d-12-31", YEAR)), by = "day")
block_start <- dates[1] + 7 * ((as.integer(dates - dates[1])) %/% 7)

grid <- tidyr::expand_grid(FDID = fd_avg$FDID, i = seq_along(dates)) %>%
  mutate(
    date = dates[i],
    forecast_start = block_start[i],
    forecast_origin = forecast_start - 1
  ) %>%
  select(-i) %>%
  left_join(fd_avg, by = "FDID") %>%
  left_join(lag_lookup, by = c("FDID", "date")) %>%
  left_join(obs_2025, by = c("FDID", "date")) %>%
  mutate(
    lag7_missing = as.integer(is.na(lag_value)),
    log_lag7 = if_else(lag7_missing == 1,
                       log(avg_daily_calls + 1),
                       log(lag_value + 1)),
    Day_of_Week = factor(as.integer(format(date, "%u")), levels = 1:7),
    Month = factor(as.integer(format(date, "%m")), levels = 1:12),
    Year_centered = YEAR - 2023,
    FDID = factor(FDID, levels = levels(model$frame$FDID))
  )

stopifnot(!anyNA(grid$FDID))

grid$predicted <- predict(model, newdata = grid, type = "response")
disp <- predict(model, newdata = grid, type = "disp")
grid$lower <- qnbinom(0.025, mu = grid$predicted, size = disp)
grid$upper <- qnbinom(0.975, mu = grid$predicted, size = disp)

out <- grid %>%
  transmute(
    fdid = sprintf("%05d", as.integer(as.character(FDID))),
    date, forecast_origin, forecast_start,
    actual, predicted, lower, upper,
    lag7_missing, reporting_status
  ) %>%
  arrange(fdid, date)

write_csv(out, sprintf("predictions_%d.csv", YEAR), na = "NA")
cat("Wrote", nrow(out), "rows for", n_distinct(out$fdid), "departments\n")
