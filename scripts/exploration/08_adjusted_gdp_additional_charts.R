# Recreate the main descriptive extensions using the adjusted GDP through 2016.
# This script produces regional, event-type, alternative-outcome and index charts.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

sample <- scenarios[["adjusted_1996_2016"]]
out_dir <- "outputs/robustness/adjusted_gdp_2016"
fig_dir <- file.path(out_dir, "figures", "additional")
table_dir <- file.path(out_dir, "tables", "additional")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

# Keep the extended regional comparisons from the original robustness scripts.
regions <- list(north_northeast = c("North", "Northeast"),
                south_southeast = c("South", "Southeast"))
for (region_name in names(regions)) {
  regional <- sample |>
    dplyr::filter(region %in% regions[[region_name]])
  calendar <- regional |>
    dplyr::group_by(year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(debt_to_gdp), .groups = "drop")
  readr::write_csv(calendar, file.path(table_dir,
                 paste0(region_name, "_calendar.csv")))
  p <- ggplot2::ggplot(calendar,
                       ggplot2::aes(year, mean_debt_to_gdp, color = event_group)) +
    ggplot2::annotate("rect", xmin = 1995.5, xmax = 2001.5,
                      ymin = -Inf, ymax = Inf, fill = "#B8C1C7", alpha = .20) +
    ggplot2::geom_line(linewidth = 1.05) + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = group_colors) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(title = paste("Debt / GDP by event type:", region_name),
      subtitle = "Gray: reconstructed GDP segment, 1996-2001 (not official)",
      x = "Year", y = "Mean debt / GDP", color = "Bank event type") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(fig_dir, paste0(region_name, "_calendar.png")),
                  p, width = 10.5, height = 6, dpi = 220)

  # Retained banks are aligned to each treated state's event date within the region.
  anchors <- regional |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::distinct(anchor_state = state_code, anchor_year = event_year)
  treated <- regional |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::transmute(anchor_state = state_code,
      relative_year = as.integer(year - event_year), event_group, debt_to_gdp)
  controls <- regional |>
    dplyr::filter(retained_bank == 1) |>
    dplyr::select(state_code, year, debt_to_gdp)
  controls_aligned <- tidyr::crossing(controls, anchors) |>
    dplyr::transmute(anchor_state, relative_year = as.integer(year - anchor_year),
                     event_group = "Retained bank", debt_to_gdp)
  event <- dplyr::bind_rows(treated, controls_aligned) |>
    dplyr::group_by(anchor_state, relative_year, event_group) |>
    dplyr::summarise(anchor_mean = mean(debt_to_gdp), .groups = "drop") |>
    dplyr::group_by(relative_year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(anchor_mean),
                     anchors = dplyr::n_distinct(anchor_state), .groups = "drop")
  readr::write_csv(event, file.path(table_dir,
                 paste0(region_name, "_event_time.csv")))
  p <- ggplot2::ggplot(event,
                        ggplot2::aes(relative_year, mean_debt_to_gdp,
                                     color = event_group)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
    ggplot2::geom_line(linewidth = 1.05) + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = group_colors) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(title = paste("Event-time debt / GDP:", region_name),
      x = "Years relative to institutional event (event = 0)",
      y = "Mean debt / GDP", color = "Event type | reconstructed GDP in 1996-2001",
      caption = "Control states aligned to the events of treated states in the same region.") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(fig_dir, paste0(region_name, "_event_time.png")),
                  p, width = 10.5, height = 6, dpi = 220)
}

# Each event type versus retained-bank controls: calendar and event-time comparisons.
for (event_type in c("federalization", "direct_sale", "liquidation")) {
  treated_type <- sample |>
    dplyr::filter(event_type == !!event_type)
  control_type <- sample |>
    dplyr::filter(retained_bank == 1)
  combined <- dplyr::bind_rows(treated_type, control_type)
  calendar <- combined |>
    dplyr::group_by(year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(debt_to_gdp), .groups = "drop")
  readr::write_csv(calendar, file.path(table_dir,
                 paste0(event_type, "_calendar.csv")))
  p <- ggplot2::ggplot(calendar,
                       ggplot2::aes(year, mean_debt_to_gdp, color = event_group)) +
    ggplot2::annotate("rect", xmin = 1995.5, xmax = 2001.5,
                      ymin = -Inf, ymax = Inf, fill = "#B8C1C7", alpha = .20) +
    ggplot2::geom_line(linewidth = 1.08) + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = group_colors) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(title = paste(event_type, "versus retained-bank controls"),
      subtitle = "Gray: reconstructed GDP 1996-2001, not an official vintage",
      x = "Calendar year", y = "Mean financial debt / GDP", color = "Group") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(fig_dir, paste0(event_type, "_calendar.png")),
                  p, width = 10.5, height = 6, dpi = 220)

  anchors <- treated_type |>
    dplyr::distinct(anchor_state = state_code, anchor_year = event_year)
  treated <- treated_type |>
    dplyr::transmute(anchor_state = state_code,
      relative_year = as.integer(year - event_year), event_group, debt_to_gdp)
  controls_aligned <- tidyr::crossing(
    control_type |>
      dplyr::select(state_code, year, debt_to_gdp), anchors) |>
    dplyr::transmute(anchor_state,
      relative_year = as.integer(year - anchor_year),
      event_group = "Retained bank", debt_to_gdp)
  event <- dplyr::bind_rows(treated, controls_aligned) |>
    dplyr::group_by(anchor_state, relative_year, event_group) |>
    dplyr::summarise(anchor_mean = mean(debt_to_gdp), .groups = "drop") |>
    dplyr::group_by(relative_year, event_group) |>
    dplyr::summarise(mean_debt_to_gdp = mean(anchor_mean),
      anchors = dplyr::n_distinct(anchor_state), .groups = "drop")
  readr::write_csv(event, file.path(table_dir,
                 paste0(event_type, "_event_time.csv")))
  p <- ggplot2::ggplot(event,
                       ggplot2::aes(relative_year, mean_debt_to_gdp,
                                    color = event_group)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
    ggplot2::geom_line(linewidth = 1.08) + ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_color_manual(values = group_colors) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(title = paste(event_type, "versus controls: event-aligned"),
      x = "Years relative to institutional event (event = 0)",
      y = "Mean financial debt / GDP",
      color = "Group | early GDP reconstructed",
      caption = "Controls are aligned to each selected treated event; source GDP 1996-2001 reconstructed.") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(fig_dir, paste0(event_type, "_event_time.png")),
                  p, width = 10.5, height = 6, dpi = 220)
}

# Alternative outcomes from the project's robustness analysis and one new index.
alt_outcomes <- c("union_debt_to_gdp", "gdp_share_percent",
                  "annual_change_debt_to_gdp_pp", "annual_log_debt_change_percent",
                  "log_debt_to_gdp", "debt_ratio_index_1996")
labels <- c(
  union_debt_to_gdp = "Debt owed to the federal government / GDP",
  gdp_share_percent = "Share of Brazilian GDP (%)",
  annual_change_debt_to_gdp_pp = "Annual change in debt / GDP (p.p.)",
  annual_log_debt_change_percent = "Annual log growth of nominal debt (%)",
  log_debt_to_gdp = "Log financial debt / GDP",
  debt_ratio_index_1996 = "Debt / GDP index (1996 = 100)"
)
for (outcome in alt_outcomes) {
  adjusted <- sample
  adjusted$.value <- adjusted[[outcome]]
  adjusted <- adjusted |>
    dplyr::filter(is.finite(.value)) |>
    dplyr::mutate(comparison_group = if_else(loss_of_control == 1,
                                             "Lost bank control", "Retained bank"))
  calendar <- adjusted |>
    dplyr::group_by(year, comparison_group) |>
    dplyr::summarise(mean_value = mean(.value), .groups = "drop")
  readr::write_csv(calendar, file.path(table_dir, paste0(outcome, "_calendar.csv")))
  p <- ggplot2::ggplot(calendar, ggplot2::aes(year, mean_value,
                                               color = comparison_group)) +
    ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 1.8) +
    ggplot2::labs(title = labels[[outcome]], x = "Year", y = labels[[outcome]],
      color = "Group", caption = if (outcome == "annual_log_debt_change_percent")
        "Nominal debt growth does not use GDP." else
        "Adjusted series: GDP 1996-2001 reconstructed, not official.") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  if (outcome %in% c("union_debt_to_gdp", "gdp_share_percent",
                      "log_debt_to_gdp", "debt_ratio_index_1996",
                      "annual_change_debt_to_gdp_pp")) {
    p <- p + ggplot2::annotate("rect", xmin = 1995.5, xmax = 2001.5,
                               ymin = -Inf, ymax = Inf,
                               fill = "#B8C1C7", alpha = .20)
  }
  ggplot2::ggsave(file.path(fig_dir, paste0(outcome, "_calendar.png")),
                  p, width = 10.5, height = 6, dpi = 220)

  anchors <- adjusted |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::distinct(anchor_state = state_code, anchor_year = event_year)
  treated <- adjusted |>
    dplyr::filter(loss_of_control == 1) |>
    dplyr::transmute(anchor_state = state_code,
      relative_year = as.integer(year - event_year),
      comparison_group, .value)
  controls_aligned <- tidyr::crossing(
    adjusted |>
      dplyr::filter(retained_bank == 1) |>
      dplyr::select(state_code, year, .value), anchors) |>
    dplyr::transmute(anchor_state,
      relative_year = as.integer(year - anchor_year),
      comparison_group = "Retained bank", .value)
  event <- dplyr::bind_rows(treated, controls_aligned) |>
    dplyr::group_by(anchor_state, relative_year, comparison_group) |>
    dplyr::summarise(anchor_mean = mean(.value), .groups = "drop") |>
    dplyr::group_by(relative_year, comparison_group) |>
    dplyr::summarise(mean_value = mean(anchor_mean), .groups = "drop")
  readr::write_csv(event, file.path(table_dir, paste0(outcome, "_event_time.csv")))
  p <- ggplot2::ggplot(event, ggplot2::aes(relative_year, mean_value,
                                             color = comparison_group)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
    ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 1.8) +
    ggplot2::labs(title = paste(labels[[outcome]], "relative to event"),
      x = "Years from institutional event", y = labels[[outcome]],
      color = "Group", caption = if (outcome == "annual_log_debt_change_percent")
        "No GDP series used." else
        "GDP 1996-2001 reconstructed (not official); controls aligned to treated events.") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave(file.path(fig_dir, paste0(outcome, "_event_time.png")),
                  p, width = 10.5, height = 6, dpi = 220)
}
message("All adjusted GDP descriptive charts created in ", fig_dir)
