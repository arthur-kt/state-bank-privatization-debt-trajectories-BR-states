# Compare two GDP versions without changing the baseline project panel.
# The included reference CSVs preserve the AP-1997 treatment coding.
# Run from the repository root, after R/setup.R has been sourced.

old_file <- "data/reference/original_1996_2012_after_AP1997.csv"
new_file <- "data/reference/adjusted_1996_2016_snapshot.csv"

if (!file.exists(old_file) || !file.exists(new_file)) {
  stop("Missing the two reference panel CSVs included in this upgrade ZIP.")
}

old_panel <- readr::read_csv(old_file, show_col_types = FALSE)
new_panel <- readr::read_csv(new_file, show_col_types = FALSE)

# Keep the institutional event dates from the approved project coding.
stopifnot(old_panel$event_year[old_panel$state_code == "AP" & old_panel$year == 1996] == 1997)
stopifnot(new_panel$event_year[new_panel$state_code == "AP" & new_panel$year == 1996] == 1997)
stopifnot(nrow(old_panel) == 27 * 17, nrow(new_panel) == 27 * 21)
stopifnot(!anyDuplicated(old_panel[c("state_code", "year")]))
stopifnot(!anyDuplicated(new_panel[c("state_code", "year")]))

# Confirm that debt stocks are unchanged when switching the GDP denominator.
overlap_debt <- old_panel |>
  dplyr::select(state_code, year, old_debt = financial_debt_brl, old_union = union_debt_brl) |>
  dplyr::inner_join(new_panel |>
    dplyr::select(state_code, year, new_debt = financial_debt_brl, new_union = union_debt_brl),
    by = c("state_code", "year"))
stopifnot(nrow(overlap_debt) == 27 * 17)
stopifnot(max(abs(overlap_debt$old_debt - overlap_debt$new_debt)) < 1)
stopifnot(max(abs(overlap_debt$old_union - overlap_debt$new_union)) < 1)

# Keep only two versions: historical original and 2016 adjusted GDP panel.
scenario_info <- tibble::tibble(
  scenario = c("original_1996_2012", "adjusted_1996_2016"),
  start_year = c(1996L, 1996L),
  end_year = c(2012L, 2016L),
  gdp_definition = c(
    "IBGE reference 2002 (official, 1996-2012)",
    "IBGE reference 2010 (2002-2016) + reconstructed 1996-2001"
  )
)

# The GDP share uses all 27 states in its denominator, even when MS/TO are excluded.
scenarios <- list()
for (i in seq_len(nrow(scenario_info))) {
  scenario_name <- scenario_info$scenario[i]
  last_year <- scenario_info$end_year[i]
  base <- if (scenario_name == "original_1996_2012") old_panel else new_panel

  sample <- base |>
    dplyr::filter(year >= 1996, year <= last_year) |>
    dplyr::arrange(state_code, year) |>
    dplyr::group_by(year) |>
    dplyr::mutate(gdp_share_percent = 100 * state_gdp_nominal_brl /
                    sum(state_gdp_nominal_brl)) |>
    dplyr::ungroup() |>
    dplyr::group_by(state_code) |>
    dplyr::mutate(
      log_debt_to_gdp = dplyr::if_else(debt_to_gdp > 0, log(debt_to_gdp), NA_real_),
      log_financial_debt = dplyr::if_else(financial_debt_brl > 0,
                                           log(financial_debt_brl), NA_real_),
      annual_log_debt_change_percent = 100 *
        (log_financial_debt - dplyr::lag(log_financial_debt)),
      annual_change_debt_to_gdp_pp = 100 *
        (debt_to_gdp - dplyr::lag(debt_to_gdp)),
      debt_ratio_index_1996 = dplyr::if_else(
        dplyr::first(debt_to_gdp) > 0 & is.finite(debt_to_gdp),
        100 * debt_to_gdp / dplyr::first(debt_to_gdp), NA_real_)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(retained_bank == 1 |
      (loss_of_control == 1 & event_type %in%
         c("federalization", "direct_sale", "liquidation"))) |>
    dplyr::mutate(
      first_full_treatment_year = dplyr::if_else(
        loss_of_control == 1, as.integer(event_year + 1), NA_integer_),
      treatment_cohort = dplyr::if_else(
        loss_of_control == 1, first_full_treatment_year, 10000L),
      post_loss_control = as.integer(
        loss_of_control == 1 & year >= first_full_treatment_year),
      relative_time = dplyr::if_else(
        loss_of_control == 1, as.integer(year - first_full_treatment_year), 0L),
      event_group = dplyr::case_when(
        retained_bank == 1 ~ "Retained bank",
        event_type == "federalization" ~ "Federalization",
        event_type == "direct_sale" ~ "Direct sale",
        event_type == "liquidation" ~ "Liquidation"),
      gdp_segment = dplyr::if_else(
        scenario_name != "original_1996_2012" & year <= 2001,
        "Reconstructed GDP (not official)", "Official GDP vintage")
    )

  stopifnot(dplyr::n_distinct(sample$state_code) == 25)
  stopifnot(nrow(sample) == 25 * (last_year - 1995))
  stopifnot(all(sample$debt_to_gdp >= 0), !anyNA(sample$debt_to_gdp))
  scenarios[[scenario_name]] <- sample
}

# The order also defines the legend order in all descriptive charts.
group_order <- c("Federalization", "Direct sale", "Liquidation", "Retained bank")
group_colors <- c("Federalization" = "#2265A8", "Direct sale" = "#ED9835",
                  "Liquidation" = "#8A5DB8", "Retained bank" = "#3F8472")
