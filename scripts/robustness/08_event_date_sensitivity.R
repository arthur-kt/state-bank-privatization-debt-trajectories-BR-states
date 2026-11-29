# Compare the old AP liquidation year (1999) with the first-exit year (1997).
# All other states, outcomes, observations and model settings stay unchanged.
source("R/setup.R", local = TRUE)
source("R/model_data.R", local = TRUE)

output_dir <- "outputs/robustness/event_date_sensitivity"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
aggregate_rows <- list()
event_study_rows <- list()

for (ap_year in c(1999L, 1997L)) {
  # Change only AP's event year in memory, never in the original source data.
  sample_panel <- model_panel |>
    mutate(event_year = if_else(state_code == "AP", ap_year, as.integer(event_year)),
           first_full_treatment_year = if_else(loss_of_control == 1,
                                               event_year + cfg$treatment_lag, NA_integer_),
           post_loss_control = as.integer(loss_of_control == 1 & year >= first_full_treatment_year),
           treatment_cohort = if_else(loss_of_control == 1, first_full_treatment_year, 10000L),
           relative_time = if_else(loss_of_control == 1, year - first_full_treatment_year, 0L))
  scenario <- paste0("AP_", ap_year)

  for (outcome in cfg$outcomes) {
    # Use the same non-missing state-years for both estimators.
    sample <- sample_panel |>
      mutate(.outcome = .data[[outcome]]) |>
      filter(!is.na(.outcome))
    multiplier <- outcome_info$multiplier[match(outcome, outcome_info$name)]

    # Estimate the static TWFE effect and its event study.
    twfe <- feols(.outcome ~ post_loss_control | state_code + year,
                  data = sample, cluster = ~state_code)
    twfe_event <- feols(
      as.formula(sprintf(".outcome ~ i(relative_time, loss_of_control, ref = %d) | state_code + year",
                         cfg$reference_period)),
      data = sample, cluster = ~state_code
    )

    # Estimate Sun-Abraham using the same cohort and reference period.
    sun_event <- feols(
      as.formula(sprintf(".outcome ~ sunab(treatment_cohort, year, ref.p = %d) | state_code + year",
                         cfg$reference_period)),
      data = sample, cluster = ~state_code
    )
    sun_att <- summary(sun_event, agg = "ATT")

    # Keep aggregate results separate from the event-time coefficients.
    aggregate <- bind_rows(
      tidy(twfe, conf.int = TRUE) |>
        filter(term == "post_loss_control") |>
        mutate(method = "TWFE"),
      tidy(sun_att, conf.int = TRUE) |>
        mutate(method = "Sun-Abraham")
    ) |>
      mutate(scenario = scenario, ap_event_year = ap_year, outcome = outcome,
             observations = nrow(sample), states = n_distinct(sample$state_code),
             estimate_display = multiplier * estimate,
             conf_low_display = multiplier * conf.low,
             conf_high_display = multiplier * conf.high)
    aggregate_rows[[length(aggregate_rows) + 1]] <- aggregate

    # Save both dynamic specifications, not only their aggregate effects.
    dynamic <- bind_rows(
      tidy(twfe_event, conf.int = TRUE) |> mutate(method = "TWFE"),
      tidy(sun_event, conf.int = TRUE) |> mutate(method = "Sun-Abraham")
    ) |>
      mutate(k = as.integer(str_extract(term, "(?<=::)-?[0-9]+")),
             h = k + cfg$treatment_lag, scenario = scenario,
             ap_event_year = ap_year, outcome = outcome,
             estimate_display = multiplier * estimate,
             conf_low_display = multiplier * conf.low,
             conf_high_display = multiplier * conf.high)
    event_study_rows[[length(event_study_rows) + 1]] <- dynamic
  }
}

# Export both scenarios and the difference in percentage-point display units.
aggregate_results <- bind_rows(aggregate_rows)
write_csv(aggregate_results, file.path(output_dir, "estimates.csv"))
write_csv(bind_rows(event_study_rows), file.path(output_dir, "event_study.csv"))

comparison <- aggregate_results |>
  select(method, outcome, ap_event_year, estimate_display, p.value) |>
  pivot_wider(names_from = ap_event_year,
              values_from = c(estimate_display, p.value),
              names_glue = "{.value}_AP{ap_event_year}") |>
  mutate(change_display = estimate_display_AP1997 - estimate_display_AP1999)
write_csv(comparison, file.path(output_dir, "comparison_summary.csv"))
print(comparison)
