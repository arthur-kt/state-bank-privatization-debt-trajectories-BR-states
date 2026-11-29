# Check that institutional event dates reach the model's input panel.
# Run scripts/01_prepare_data.R first if the cached panel is old.
source("R/setup.R", local = TRUE)

events <- read_csv("data/metadata/state_bank_events.csv", show_col_types = FALSE)
panel <- read_csv("data/processed/state_panel.csv", show_col_types = FALSE)

# Later sales and mergers must not replace these selected event years.
expected_year <- c(AM = 1999L, GO = 1999L, CE = 1999L, PI = 2000L, AP = 1997L)
expected_type <- c(AM = "federalization", GO = "federalization",
                   CE = "federalization", PI = "federalization", AP = "liquidation")

for (state in names(expected_year)) {
  selected <- events |> filter(state_code == state)
  observations <- panel |> filter(state_code == state)
  first_full_year <- expected_year[[state]] + cfg$treatment_lag

  stopifnot(nrow(selected) == 1, nrow(observations) > 0)
  stopifnot(selected$event_year == expected_year[[state]])
  stopifnot(selected$event_type == expected_type[[state]])
  stopifnot(all(observations$event_year == expected_year[[state]]))
  stopifnot(all(observations$event_type == expected_type[[state]]))
  stopifnot(all(observations$first_full_treatment_year == first_full_year))
  stopifnot(all(observations$post_loss_control == as.integer(observations$year >= first_full_year)))
  stopifnot(all(observations$transition_year == as.integer(observations$year == expected_year[[state]])))
}

# Check the exact first-exit date for BANAP.
stopifnot(events$event_date[events$state_code == "AP"] == "1997-09-03")
stopifnot(all(panel$event_date[panel$state_code == "AP"] == "1997-09-03"))

message("Event date check passed: AM, GO, CE, PI and AP match the actual model panel.")
