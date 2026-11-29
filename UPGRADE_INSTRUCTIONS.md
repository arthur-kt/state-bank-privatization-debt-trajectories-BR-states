# Upgrade: TWO GDP scenarios only (Brazilian state-bank study)

This ZIP is designed to be **extracted into the root of `idea-RS`**. Merge directories when prompted.
It adds separate R code and reference data, and does not overwrite the existing models or `data/processed/state_panel.csv`.

## Exactly two datasets

| Scenario | Years | GDP source |
| --- | --- | --- |
| `original_1996_2012` | 1996–2012 | Original official IBGE reference-2002 GDP |
| `adjusted_1996_2016` | 1996–2016 | Reconstructed 1996–2001 (not official); revised official GDP 2002–2016 |

There are **no separate 2013, 2014 or 2015 scenario runs**.
The 1996–2001 adjusted values use the original state GDP growth path, scaled by the state-specific official revised/original GDP ratio in 2002. The revised 2013–2016 amounts come from an IBGE-based published state-GDP table and are rounded to R$1 million. The original debt stocks remain unchanged.

## Run in RStudio from the `idea-RS` root

```r
# Run all new checks, descriptive plots, and TWFE/Sun-Abraham models.
source("scripts/run_adjusted_gdp_2016.R")
```

Or run each script independently:

```r
source("scripts/tests/03_check_adjusted_gdp_groups.R")
source("scripts/exploration/06_adjusted_gdp_only.R")
source("scripts/exploration/07_all_event_groups_adjusted.R")
source("scripts/exploration/08_adjusted_gdp_additional_charts.R")
source("scripts/models/08_adjusted_gdp_twfe_sunab.R")
source("scripts/models/09_adjusted_gdp_subgroup_sunab.R")
```

If a package is missing, use the repository's existing `scripts/00_install_packages.R`.
All new R comments are written in English, using ordinary `dplyr`, `ggplot2` and `fixest` operations without unnecessary helper functions.

## Four new group-level figures (PNG already included)

In `outputs/robustness/adjusted_gdp_2016/figures/two_versions/`:

- `original_1996_2012_calendar.png` — four bank-event categories by real calendar year.
- `original_1996_2012_event_time.png` — the same groups relative to institutional event years.
- `adjusted_1996_2016_calendar.png` — extended four-group comparison, with 1996–2001 GDP reconstruction marked.
- `adjusted_1996_2016_event_time.png` — extended event-aligned four-group comparison, with reconstructed GDP disclosed in the legend/caption.

The groups are federalization (7 states), direct sale (6), liquidation (7), retained bank (5). MS and TO are excluded from event-group descriptive comparisons. DF remains in the full set of five retained-bank controls; subgroup Sun–Abraham robustness analyses omit DF.

Controls have no bank-loss event: in event-relative plots they are aligned to each treated state's event year and then averaged across anchors. Therefore, the controls' event-time line is a descriptive alignment, **not** a distinct control event or an estimate of causal effect. State coverage may change at distant relative horizons.

## Other figures and estimates

- `scripts/exploration/06_adjusted_gdp_only.R`: original versus revised official GDP, overlap differences, reconstructed 1996–2001 values, debt/GDP by denominator.
- `scripts/exploration/08_adjusted_gdp_additional_charts.R`: extended regional (North+Northeast and South+Southeast), event-type and alternative outcome/index figures. These use the adjusted 1996–2016 scenario only.
- `scripts/models/08_adjusted_gdp_twfe_sunab.R`: TWFE and native R `fixest::sunab` models for both scenarios and the main alternative outcomes.
- `scripts/models/09_adjusted_gdp_subgroup_sunab.R`: Sun–Abraham by event type and region for 1996–2016.

Model files are saved under `outputs/models/adjusted_gdp_2016/` when R is run. The ZIP also includes 30 previously generated Python figures in a separate **reference-only** folder, plus the verified two-version Python coefficient benchmarks. These older figures are not newly executed R outputs.

## Important econometric limitations

The inherited event-study convention takes `cohort=event_year+1`, with `k=-1` as its reference. Thus the institutional intervention/transition year is the reference and could already be affected. Consider a separate robustness check with a fully pre-event reference before using estimates as causal evidence. GDP 1996–2001 is reconstructed, not a new official IBGE series. Controls and parallel trends need independent evaluation.

The two R model scripts are authored for replication but **were not executed in this environment**, which does not have R installed. The four included descriptive charts and their CSVs were calculated and checked in Python.
