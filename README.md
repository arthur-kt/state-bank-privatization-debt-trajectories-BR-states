# GDP 1996–2016: two-version upgrade

Extract this ZIP directly over the **root of the `idea-RS` repository**, preserving folders. Only two GDP scenarios are used: original official GDP 1996–2012 and adjusted GDP 1996–2016 (with 1996–2001 reconstructed, explicitly marked non-official).

**Run:** `source("scripts/run_adjusted_gdp_2016.R")` from the RStudio project root.

New R scripts are separated into `scripts/tests/`, `scripts/exploration/` and `scripts/models/` and do not replace existing model code. The included `data/reference/` snapshots avoid changing the main `data/processed/` files. See `UPGRADE_INSTRUCTIONS.md` for exact paths, outputs and limitations.
