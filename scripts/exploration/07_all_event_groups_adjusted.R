# Plot the four bank-event categories for two GDP versions only.
# Calendar-time charts use real years; event-time charts align each treated state.
# The retained-bank group has no event of its own and is aligned to treated anchors.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

out_dir <- "outputs/robustness/adjusted_gdp_2016"
fig_dir <- file.path(out_dir, "figures", "two_versions")
table_dir <- file.path(out_dir, "tables", "two_versions")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

all_calendar <- list()
all_event_time <- list()

for (scenario_name in names(scenarios)) {
  sample <- scenarios[[scenario_name]]
  reconstructed <- scenario_name != "original_1996_2012"
  series_note <- if (reconstructed) {
    "GDP 1996-2001 reconstructed (not official); 2002 onward revised official GDP"
  } else {
    "Original official IBGE GDP reference 2002, 1996-2012"
  }

  # Four group averages in ordinary calendar time.
  calendar <- sample |>
    dplyr::group_by(year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(debt_to_gdp),
                     states = dplyr::n_distinct(state_code), .groups = "drop") |>
    dplyr::mutate(scenario = scenario_name,
                  event_group = factor(event_group, levels = group_order))
  readr::write_csv(calendar, file.path(table_dir,
                                       paste0(scenario_name, "_calendar.csv")))
  all_calendar[[scenario_name]] <- calendar

  p <- ggplot2::ggplot(calendar,
                      ggplot2::aes(year, mean_debt_to_gdp, color = event_group))
  if (reconstructed) {
    p <- p + ggplot2::annotate("rect", xmin = 1995.5, xmax = 2001.5,
                               ymin = -Inf, ymax = Inf,
                               fill = "#B8C1C7", alpha = 0.22)
  }
  p <- p +
    ggplot2::geom_line(linewidth = 1.15) + ggplot2::geom_point(size = 2) +
    ggplot2::scale_color_manual(values = group_colors, drop = FALSE) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::scale_x_continuous(breaks = seq(1996, max(calendar$year), by = 2)) +
    ggplot2::labs(
      title = paste("Financial debt / GDP by institutional event type (", scenario_name, ")"),
      subtitle = if (reconstructed) "Gray region: reconstructed GDP used in 1996-2001" else "Original IBGE GDP series",
      x = "Calendar year", y = "Mean state financial debt / GDP",
      color = if (reconstructed) "Event type | 1996-2001 GDP reconstructed" else "Event type",
      caption = paste("State means (unweighted).", series_note)) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", plot.caption = ggplot2::element_text(hjust = 0))
  ggplot2::ggsave(file.path(fig_dir, paste0(scenario_name, "_calendar.png")),
                  p, width = 11, height = 6.5, dpi = 250)

  # Each treated state contributes its own event-year anchor.
  anchors <- sample |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::distinct(anchor_state = state_code, anchor_year = event_year)
  treated <- sample |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::transmute(anchor_state = state_code,
                      relative_year = as.integer(year - event_year),
                      event_group, debt_to_gdp)
  controls <- sample |>
    dplyr::filter(retained_bank == 1) |>
    dplyr::select(state_code, year, debt_to_gdp)
  # Equal weight is assigned to each treated state's comparison with controls.
  aligned_controls <- tidyr::crossing(controls, anchors) |>
    dplyr::transmute(anchor_state,
                      relative_year = as.integer(year - anchor_year),
                      event_group = "Retained bank", debt_to_gdp)
  aligned <- dplyr::bind_rows(treated, aligned_controls) |>
    dplyr::group_by(anchor_state, relative_year, event_group) |>
    dplyr::summarise(anchor_mean = mean(debt_to_gdp), .groups = "drop")

  event_means <- aligned |>
    dplyr::group_by(relative_year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(anchor_mean),
                     contributing_anchors = dplyr::n_distinct(anchor_state),
                     .groups = "drop") |>
    dplyr::mutate(scenario = scenario_name,
                  event_group = factor(event_group, levels = group_order))
  readr::write_csv(event_means, file.path(table_dir,
                                         paste0(scenario_name, "_event_time.csv")))
  all_event_time[[scenario_name]] <- event_means

  p <- ggplot2::ggplot(event_means,
                      ggplot2::aes(relative_year, mean_debt_to_gdp,
                                   color = event_group)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#5D6671") +
    ggplot2::geom_line(linewidth = 1.15) + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = group_colors, drop = FALSE) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::scale_x_continuous(breaks = seq(-5, max(event_means$relative_year), by = 2)) +
    ggplot2::labs(
      title = paste("Debt / GDP aligned to institutional event (", scenario_name, ")"),
      subtitle = "Event year = 0; first full year after event = +1",
      x = "Years relative to institutional event", y = "Mean financial debt / GDP",
      color = if (reconstructed) "Event type | early GDP reconstructed" else "Event type",
      caption = paste(
        "Retained-bank controls are re-aligned to every treated state's event year.",
        "At distant relative years, the contributing states change.", series_note)) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", plot.caption = ggplot2::element_text(hjust = 0))
  ggplot2::ggsave(file.path(fig_dir, paste0(scenario_name, "_event_time.png")),
                  p, width = 11, height = 6.5, dpi = 250)
}

readr::write_csv(dplyr::bind_rows(all_calendar),
                 file.path(table_dir, "all_scenarios_calendar.csv"))
readr::write_csv(dplyr::bind_rows(all_event_time),
                 file.path(table_dir, "all_scenarios_event_time.csv"))
message("Four all-group charts generated: two versions times two timelines.")
