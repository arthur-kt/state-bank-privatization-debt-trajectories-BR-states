# Estimate TWFE and Sun-Abraham for the original and the 2016 adjusted versions.
# Keep this script separate from preparation and exploration.
# The event year is a transition year; k=-1 is the project's inherited reference.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

out_dir <- "outputs/models/adjusted_gdp_2016"
fig_dir <- file.path(out_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

outcomes <- c("debt_to_gdp", "union_debt_to_gdp", "log_debt_to_gdp",
              "log_financial_debt", "annual_log_debt_change_percent",
              "annual_change_debt_to_gdp_pp")
multipliers <- c(debt_to_gdp = 100, union_debt_to_gdp = 100,
                 log_debt_to_gdp = 100, log_financial_debt = 100,
                 annual_log_debt_change_percent = 1,
                 annual_change_debt_to_gdp_pp = 1)

estimates <- list()
dynamics <- list()

for (scenario_name in names(scenarios)) {
  for (outcome in outcomes) {
    sample <- scenarios[[scenario_name]]
    sample$.outcome <- sample[[outcome]]
    sample <- sample |> dplyr::filter(is.finite(.outcome))
    multiplier <- multipliers[[outcome]]

    # Two-way fixed effects, clustered by state.
    twfe <- fixest::feols(
      .outcome ~ post_loss_control | state_code + year,
      data = sample, cluster = ~state_code)
    twfe_table <- broom::tidy(twfe, conf.int = TRUE) |>
      dplyr::filter(term == "post_loss_control") |>
      dplyr::mutate(scenario = scenario_name, method = "TWFE", outcome = outcome,
                    observations = nobs(twfe), states = dplyr::n_distinct(sample$state_code),
                    estimate_display = estimate * multiplier,
                    conf_low_display = conf.low * multiplier,
                    conf_high_display = conf.high * multiplier)
    estimates[[paste(scenario_name, outcome, "twfe")]] <- twfe_table

    # True fixest Sun-Abraham: cohort-specific interactions and ATT aggregation.
    sa <- fixest::feols(
      .outcome ~ sunab(treatment_cohort, year, ref.p = -1) | state_code + year,
      data = sample, cluster = ~state_code)
    sa_att <- summary(sa, agg = "ATT")
    sa_table <- broom::tidy(sa_att, conf.int = TRUE) |>
      dplyr::mutate(scenario = scenario_name, method = "Sun-Abraham",
                    outcome = outcome, observations = nobs(sa),
                    states = dplyr::n_distinct(sample$state_code),
                    estimate_display = estimate * multiplier,
                    conf_low_display = conf.low * multiplier,
                    conf_high_display = conf.high * multiplier)
    estimates[[paste(scenario_name, outcome, "sa")]] <- sa_table

    # The year column in sunab() is calendar time; its coefficient label is k.
    sa_dynamic <- broom::tidy(sa, conf.int = TRUE) |>
      dplyr::mutate(k = as.integer(stringr::str_extract(term, "(?<=::)-?[0-9]+")),
                    scenario = scenario_name, method = "Sun-Abraham",
                    outcome = outcome, observations = nobs(sa),
                    estimate_display = estimate * multiplier,
                    conf_low_display = conf.low * multiplier,
                    conf_high_display = conf.high * multiplier)
    dynamics[[paste(scenario_name, outcome)]] <- sa_dynamic

    # Save native R model objects for independent verification.
    saveRDS(list(twfe = twfe, sun_abraham = sa, sun_abraham_att = sa_att),
            file.path(out_dir, paste0(scenario_name, "_", outcome, ".rds")))
  }
}

estimate_table <- dplyr::bind_rows(estimates)
dynamic_table <- dplyr::bind_rows(dynamics)
readr::write_csv(estimate_table, file.path(out_dir, "all_scenarios_twfe_sunab_estimates.csv"))
readr::write_csv(dynamic_table, file.path(out_dir, "all_scenarios_sunab_event_studies.csv"))

# The comparison combines GDP-vintage changes and four additional years.
plot_data <- estimate_table |>
  dplyr::filter(outcome == "debt_to_gdp") |>
  dplyr::mutate(scenario = factor(scenario, levels = scenario_info$scenario))
p <- ggplot2::ggplot(plot_data,
                     ggplot2::aes(scenario, estimate_display, color = method)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#777777") +
  ggplot2::geom_errorbar(ggplot2::aes(ymin = conf_low_display,
                                      ymax = conf_high_display),
                         width = .18, position = ggplot2::position_dodge(width = .5)) +
  ggplot2::geom_point(size = 2.5, position = ggplot2::position_dodge(width = .5)) +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Estimated effect on debt / GDP in two GDP versions",
                subtitle = "1996-2001 revised-scale observations are reconstructed, not official",
                x = "GDP version and panel end year", y = "Estimated effect (percentage points)",
                color = "Model") + ggplot2::theme_minimal(base_size = 12)
ggplot2::ggsave(file.path(fig_dir, "01_model_comparison_debt_to_gdp.png"), p,
                width = 11, height = 6, dpi = 250)

# Draw a separately estimated Sun-Abraham event study for every version.
for (scenario_name in names(scenarios)) {
  p_data <- dynamic_table |>
    dplyr::filter(scenario == scenario_name, outcome == "debt_to_gdp",
                  !is.na(k), k >= -5, k <= 12) |>
    dplyr::select(k, estimate_display, conf_low_display, conf_high_display) |>
    dplyr::bind_rows(tibble::tibble(k = -1L, estimate_display = 0,
                                   conf_low_display = 0, conf_high_display = 0)) |>
    dplyr::arrange(k)
  p <- ggplot2::ggplot(p_data, ggplot2::aes(k, estimate_display)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "gray65") +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted", color = "#6D599A") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = conf_low_display,
                                      ymax = conf_high_display),
                          fill = "#2B70A0", alpha = .18) +
    ggplot2::geom_line(color = "#2B70A0") +
    ggplot2::geom_point(color = "#2B70A0") +
    ggplot2::labs(
      title = paste("Sun-Abraham: financial debt / GDP (", scenario_name, ")"),
      subtitle = "k=0 is first full treatment year; reference k=-1 is transition year",
      x = "Years relative to first full treatment year", y = "Effect (percentage points)",
      caption = if (scenario_name == "original_1996_2012")
        "Original official IBGE GDP through 2012" else
        "GDP 1996-2001 reconstructed (not official); subsequent revised IBGE GDP") +
    ggplot2::theme_minimal(base_size = 12)
  ggplot2::ggsave(file.path(fig_dir, paste0("02_sa_", scenario_name, ".png")),
                  p, width = 11, height = 6, dpi = 250)
}
message("Adjusted-GDP TWFE and Sun-Abraham model results saved in: ", out_dir)
