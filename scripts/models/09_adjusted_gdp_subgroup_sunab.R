# Re-estimate heterogeneity using fixest::sunab(), not Python approximations.
# Subgroup models use the extended GDP panel through 2016, without DF.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

out_dir <- "outputs/models/adjusted_gdp_2016/subgroups"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

panel <- scenarios[["adjusted_1996_2016"]] |>
  dplyr::filter(state_code != "DF")
subgroups <- c("all", "federalization", "direct_sale", "liquidation",
               "north_northeast", "south_southeast")
outcomes <- c("debt_to_gdp", "union_debt_to_gdp",
              "annual_change_debt_to_gdp_pp", "annual_log_debt_change_percent")
multipliers <- c(debt_to_gdp = 100, union_debt_to_gdp = 100,
                 annual_change_debt_to_gdp_pp = 1,
                 annual_log_debt_change_percent = 1)

results <- list()
event_studies <- list()
for (group_name in subgroups) {
  sample_group <- panel
  if (group_name %in% c("federalization", "direct_sale", "liquidation")) {
    sample_group <- sample_group |>
      dplyr::filter(retained_bank == 1 | event_type == group_name)
  }
  if (group_name == "north_northeast") {
    sample_group <- sample_group |>
      dplyr::filter(region %in% c("North", "Northeast"))
  }
  if (group_name == "south_southeast") {
    sample_group <- sample_group |>
      dplyr::filter(region %in% c("South", "Southeast"))
  }

  for (outcome in outcomes) {
    sample <- sample_group
    sample$.outcome <- sample[[outcome]]
    sample <- sample |> dplyr::filter(is.finite(.outcome))
    sa <- fixest::feols(
      .outcome ~ sunab(treatment_cohort, year, ref.p = -1) | state_code + year,
      data = sample, cluster = ~state_code)
    sa_att <- summary(sa, agg = "ATT")
    multiplier <- multipliers[[outcome]]
    results[[paste(group_name, outcome)]] <- broom::tidy(sa_att, conf.int = TRUE) |>
      dplyr::mutate(group = group_name, outcome = outcome,
                    observations = nobs(sa), states = dplyr::n_distinct(sample$state_code),
                    treated_states = dplyr::n_distinct(sample$state_code[sample$loss_of_control == 1]),
                    control_states = dplyr::n_distinct(sample$state_code[sample$retained_bank == 1]),
                    estimate_display = estimate * multiplier,
                    conf_low_display = conf.low * multiplier,
                    conf_high_display = conf.high * multiplier)
    dyn <- broom::tidy(sa, conf.int = TRUE) |>
      dplyr::mutate(k = as.integer(stringr::str_extract(term, "(?<=::)-?[0-9]+")),
                    group = group_name, outcome = outcome,
                    estimate_display = estimate * multiplier,
                    conf_low_display = conf.low * multiplier,
                    conf_high_display = conf.high * multiplier)
    event_studies[[paste(group_name, outcome)]] <- dyn
    saveRDS(sa, file.path(out_dir, paste0(group_name, "_", outcome, ".rds")))
  }
}

readr::write_csv(dplyr::bind_rows(results),
                 file.path(out_dir, "sunab_subgroup_att.csv"))
dynamic_table <- dplyr::bind_rows(event_studies)
readr::write_csv(dynamic_table,
                 file.path(out_dir, "sunab_subgroup_event_studies.csv"))

for (group_name in subgroups) {
  p_data <- dynamic_table |>
    dplyr::filter(group == group_name, outcome == "debt_to_gdp",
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
    ggplot2::geom_line(color = "#2B70A0") + ggplot2::geom_point(color = "#2B70A0") +
    ggplot2::labs(
      title = paste("Sun-Abraham by group:", group_name),
      subtitle = "GDP 1996-2001 reconstructed (not official); DF excluded",
      x = "Years relative to first full treatment year",
      y = "Financial debt / GDP effect (percentage points)",
      caption = "k=-1 (institutional event year) is the inherited reference; small subsamples warrant caution.") +
    ggplot2::theme_minimal(base_size = 12)
  ggplot2::ggsave(file.path(out_dir, paste0("sunab_", group_name, ".png")),
                  p, width = 11, height = 6, dpi = 250)
}
message("Subgroup Sun-Abraham models and graphs saved in: ", out_dir)
