# Run the new adjusted-GDP work without replacing any existing model scripts.
# Start R from the root of the project before sourcing this file.

scripts <- c(
  "scripts/tests/03_check_adjusted_gdp_groups.R",
  "scripts/exploration/06_adjusted_gdp_only.R",
  "scripts/exploration/07_all_event_groups_adjusted.R",
  "scripts/exploration/08_adjusted_gdp_additional_charts.R",
  "scripts/models/08_adjusted_gdp_twfe_sunab.R",
  "scripts/models/09_adjusted_gdp_subgroup_sunab.R"
)

for (script in scripts) {
  message("Running: ", script)
  # Each script loads its own data, so it can also be executed alone.
  source(script, local = new.env(parent = globalenv()))
}
message("Adjusted GDP upgrade scripts completed.")
