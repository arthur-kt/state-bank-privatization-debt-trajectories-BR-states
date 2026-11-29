# Explore only the official GDP vintages and the reconstructed 1996-2001 segment.
# This script does not estimate econometric models or overwrite input data.
source("R/setup.R", local = TRUE)
source("R/adjusted_gdp_scenarios.R", local = TRUE)

out_dir <- "outputs/robustness/adjusted_gdp_2016"
fig_dir <- file.path(out_dir, "figures", "gdp_validation")
table_dir <- file.path(out_dir, "tables", "gdp_validation")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

old_gdp <- old_panel |>
  dplyr::select(state_code, year, original_gdp = state_gdp_nominal_brl,
                original_debt_ratio = debt_to_gdp)
new_gdp <- new_panel |>
  dplyr::select(state_code, year, adjusted_gdp = state_gdp_nominal_brl,
                adjusted_debt_ratio = debt_to_gdp)
comparison <- dplyr::full_join(old_gdp, new_gdp, by = c("state_code", "year")) |>
  dplyr::arrange(state_code, year) |>
  dplyr::mutate(
    original_official = dplyr::if_else(year <= 2012, original_gdp, NA_real_),
    revised_official = dplyr::if_else(year >= 2002, adjusted_gdp, NA_real_),
    revised_reconstructed = dplyr::if_else(year <= 2001, adjusted_gdp, NA_real_),
    revision_percent = dplyr::if_else(
      year >= 2002 & year <= 2012,
      100 * (adjusted_gdp - original_gdp) / original_gdp, NA_real_),
    debt_ratio_difference_pp = 100 * (adjusted_debt_ratio - original_debt_ratio)
  )
stopifnot(nrow(comparison) == 27 * 21)
readr::write_csv(comparison, file.path(table_dir, "gdp_state_year_comparison.csv"))

# Display each vintage only in the years where it is genuinely available.
gdp_year <- comparison |>
  dplyr::group_by(year) |>
  dplyr::summarise(
    original = if (all(is.na(original_official))) NA_real_ else sum(original_official, na.rm = TRUE),
    revised = if (all(is.na(revised_official))) NA_real_ else sum(revised_official, na.rm = TRUE),
    reconstructed = if (all(is.na(revised_reconstructed))) NA_real_ else sum(revised_reconstructed, na.rm = TRUE),
    .groups = "drop") |>
  tidyr::pivot_longer(-year, names_to = "series", values_to = "gdp_brl") |>
  dplyr::mutate(gdp_trillion = gdp_brl / 1e12)
# Add the 2002 official anchor to show where the reconstruction joins the new vintage.
anchor_2002 <- gdp_year |>
  dplyr::filter(year == 2002, series == "revised") |>
  dplyr::mutate(series = "reconstructed")
gdp_year <- dplyr::bind_rows(gdp_year, anchor_2002)
readr::write_csv(gdp_year, file.path(table_dir, "gdp_vintages_by_year.csv"))

p <- ggplot2::ggplot(gdp_year, ggplot2::aes(year, gdp_trillion,
                                             color = series, linetype = series)) +
  ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 1.7) +
  ggplot2::scale_color_manual(values = c(original = "#2D6CA2",
                                         revised = "#E58F39", reconstructed = "#78858D"),
     labels = c(original = "Original IBGE (1996-2012)",
                revised = "Revised IBGE (2002-2016)",
                reconstructed = "Reconstructed (1996-2001; NOT official)")) +
  ggplot2::scale_linetype_manual(values = c(original = "solid", revised = "solid",
                                            reconstructed = "dashed"),
     labels = c(original = "Original IBGE (1996-2012)",
                revised = "Revised IBGE (2002-2016)",
                reconstructed = "Reconstructed (1996-2001; NOT official)")) +
  ggplot2::labs(title = "State GDP: two official vintages and reconstructed early years",
                x = "Calendar year", y = "Sum of state GDP (trillion BRL)",
                color = "GDP source", linetype = "GDP source",
                caption = "1996-2001 are old GDP values rescaled with each state's 2002 anchor.") +
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(fig_dir, "01_gdp_three_sources.png"), p,
                width = 11, height = 6.5, dpi = 220)

# Compare the two truly official series only on their 2002-2012 overlap.
overlap <- comparison |>
  dplyr::filter(year >= 2002, year <= 2012)
revision_year <- overlap |>
  dplyr::group_by(year) |>
  dplyr::summarise(original_gdp = sum(original_gdp),
                   revised_gdp = sum(adjusted_gdp), .groups = "drop") |>
  dplyr::mutate(difference_percent = 100 * (revised_gdp - original_gdp) / original_gdp)
readr::write_csv(revision_year, file.path(table_dir, "gdp_official_overlap_by_year.csv"))
p <- ggplot2::ggplot(revision_year, ggplot2::aes(year, difference_percent)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
  ggplot2::geom_line(color = "#2D6CA2", linewidth = 1) +
  ggplot2::geom_point(color = "#2D6CA2", size = 2) +
  ggplot2::labs(title = "Official GDP vintage revision (2002-2012)",
                x = "Year", y = "Revised vs original (%)") +
  ggplot2::theme_minimal(base_size = 12)
ggplot2::ggsave(file.path(fig_dir, "02_official_overlap_revision.png"), p,
                width = 10, height = 5.5, dpi = 220)

p <- ggplot2::ggplot(overlap, ggplot2::aes(year, state_code, fill = revision_percent)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.15) +
  ggplot2::scale_fill_gradient2(low = "#B04A59", mid = "white", high = "#2C779A", midpoint = 0) +
  ggplot2::labs(title = "GDP revisions by state (2002-2012)",
                x = "Year", y = "State", fill = "Revision (%)") +
  ggplot2::theme_minimal(base_size = 12)
ggplot2::ggsave(file.path(fig_dir, "03_state_revision_heatmap.png"), p,
                width = 11, height = 7, dpi = 220)

# Compare average debt/GDP for all 27 states using each denominator.
ratio_year <- comparison |>
  dplyr::group_by(year) |>
  dplyr::summarise(
    original = if (year[1] <= 2012) mean(original_debt_ratio) else NA_real_,
    revised = if (year[1] >= 2002) mean(adjusted_debt_ratio) else NA_real_,
    reconstructed = if (year[1] <= 2001) mean(adjusted_debt_ratio) else NA_real_,
    .groups = "drop") |>
  tidyr::pivot_longer(-year, names_to = "series", values_to = "ratio")
anchor_ratio <- ratio_year |>
  dplyr::filter(year == 2002, series == "revised") |>
  dplyr::mutate(series = "reconstructed")
ratio_year <- dplyr::bind_rows(ratio_year, anchor_ratio)
readr::write_csv(ratio_year, file.path(table_dir, "debt_gdp_three_series.csv"))
p <- ggplot2::ggplot(ratio_year, ggplot2::aes(year, ratio,
                                               color = series, linetype = series)) +
  ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 1.7) +
  ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  ggplot2::scale_color_manual(values = c(original = "#2D6CA2",
                                         revised = "#E58F39", reconstructed = "#78858D"),
     labels = c(original = "Original IBGE (1996-2012)",
                revised = "Revised IBGE (2002-2016)",
                reconstructed = "Reconstructed GDP (1996-2001; NOT official)")) +
  ggplot2::scale_linetype_manual(values = c(original = "solid", revised = "solid",
                                            reconstructed = "dashed"),
     labels = c(original = "Original IBGE (1996-2012)",
                revised = "Revised IBGE (2002-2016)",
                reconstructed = "Reconstructed GDP (1996-2001; NOT official)")) +
  ggplot2::labs(title = "Average financial debt / GDP: GDP denominator matters",
                x = "Year", y = "Unweighted state mean", color = "GDP source",
                linetype = "GDP source") +
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(fig_dir, "04_debt_gdp_by_gdp_source.png"), p,
                width = 11, height = 6.5, dpi = 220)

# Quantify whether growth rates remain comparable on official overlapping years.
growth <- comparison |>
  dplyr::filter(year >= 2002, year <= 2012) |>
  dplyr::group_by(state_code) |>
  dplyr::arrange(year, .by_group = TRUE) |>
  dplyr::mutate(old_growth = 100 * (original_gdp / dplyr::lag(original_gdp) - 1),
                new_growth = 100 * (adjusted_gdp / dplyr::lag(adjusted_gdp) - 1),
                growth_difference_pp = new_growth - old_growth) |>
  dplyr::ungroup() |>
  dplyr::filter(!is.na(growth_difference_pp))
readr::write_csv(growth, file.path(table_dir, "official_growth_differences_2003_2012.csv"))
summary_table <- tibble::tibble(
  observation_count = nrow(overlap),
  median_abs_gdp_revision_percent = median(abs(overlap$revision_percent)),
  max_abs_gdp_revision_percent = max(abs(overlap$revision_percent)),
  median_abs_growth_revision_pp = median(abs(growth$growth_difference_pp)),
  max_abs_growth_revision_pp = max(abs(growth$growth_difference_pp))
)
readr::write_csv(summary_table, file.path(table_dir, "gdp_diagnostics_summary.csv"))
message("GDP-only diagnostic figures created in: ", fig_dir)
