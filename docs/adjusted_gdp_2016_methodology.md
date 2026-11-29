# Methodology: two GDP scenarios

## Source series

1. `original_1996_2012`: official IBGE regional accounts, reference 2002, for 1996–2012.
2. `adjusted_1996_2016`: official revised IBGE reference-2010 GDP for 2002–2016 and a **researcher-reconstructed** state-specific 1996–2001 segment.

For state i and year t from 1996 through 2001:

`GDP_adjusted(i,t) = GDP_original(i,t) * GDP_revised(i,2002) / GDP_original(i,2002)`.

The reconstructed segment is neither observed nor published by the IBGE under the revised methodology. In 2002–2012 the two official vintages overlap, allowing direct comparison. The 2013–2016 values came from a publication reporting IBGE state GDP in BRL millions and are rounded.

The new code reads the two **versioned snapshots** at `data/reference/`, leaving the main `data/processed` files untouched. Their event definitions include AP 1997, AM/CE/GO 1999 and PI 2000. Institutional federalization events are not replaced by later private auction dates.

## Samples and trajectories

The descriptive bank-event groups cover 20 treated states and five retained-bank states. Groups: federalization 7, direct sale 6, liquidation 7, retained bank 5. MS and TO are excluded due to the absence of comparable events. DF is part of the 5 descriptive controls but is omitted for regional/event-type model robustness.

Each calendar-time mean is the arithmetic mean of state debt/GDP. Each event-time group line is aligned to the treated state's institutional event `h = year - event_year`. Retained-bank controls have no own event; to make them comparable descriptively, the retained controls are re-aligned to every treated state's event and averaged by anchor before aggregation.

At long horizons, the set of contributing treated states changes as different events occur in different calendar years. This is a descriptive graph, not a causal estimate. The accompanying CSV includes contributing-anchor counts.

## Regression models

TWFE: `debt_to_gdp ~ post_loss_control | state_code + year` with cluster-robust errors by state. Sun–Abraham: `debt_to_gdp ~ sunab(treatment_cohort, year, ref.p = -1) | state_code + year`, also clustered by state, with `summary(..., agg = "ATT")`. The same models are estimated for other outcomes in their dedicated script.

The inherited convention has `treatment_cohort=event_year+1`, so `k=-1` is the intervention year, a potentially contaminated reference. Users should run a fully pre-event-reference robustness check before causal interpretation.

## Reproducibility

All R scripts use plain code and English comments. They have not been executed here because an R interpreter was unavailable; model results will be created when run in RStudio. The four group trajectory PNGs and CSVs are precomputed independently using Python, with the same two snapshots. The archival corrected Python figures are labeled as historical reference, separate from R model estimates.
