# Check scenario boundaries, group assignments and event-time anchoring.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

# Ensure no short-horizon scenarios were added back to the analysis.
stopifnot(identical(names(scenarios), c("original_1996_2012", "adjusted_1996_2016")))
result <- list()
for (scenario_name in names(scenarios)) {
  sample <- scenarios[[scenario_name]]
  event_types <- sample |>
    dplyr::distinct(state_code, event_group) |>
    dplyr::count(event_group, name = "states")
  stopifnot(sum(event_types$states) == 25)
  stopifnot(event_types$states[event_types$event_group == "Federalization"] == 7)
  stopifnot(event_types$states[event_types$event_group == "Direct sale"] == 6)
  stopifnot(event_types$states[event_types$event_group == "Liquidation"] == 7)
  stopifnot(event_types$states[event_types$event_group == "Retained bank"] == 5)
  stopifnot(all(sample$event_year[sample$state_code == "AM"] == 1999))
  stopifnot(all(sample$event_year[sample$state_code == "GO"] == 1999))
  stopifnot(all(sample$event_year[sample$state_code == "CE"] == 1999))
  stopifnot(all(sample$event_year[sample$state_code == "PI"] == 2000))
  result[[scenario_name]] <- event_types |>
    dplyr::mutate(scenario = scenario_name)
}
output_dir <- "outputs/robustness/adjusted_gdp_2016/tables"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(dplyr::bind_rows(result),
                 file.path(output_dir, "scenario_group_composition.csv"))
message("Both GDP scenarios, four event groups and event dates verified.")
