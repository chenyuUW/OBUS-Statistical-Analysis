# OBUS inferential analysis: original model and plot sequence.
# Run from the project root, using the same R session for dependent stages.
# Internal review only.

if (!file.exists("analysis_data_clean.csv")) {
  stop("Run preprocessing or provide the authorized analysis_data_clean.csv.")
}

inferential_scripts <- c(
  "scripts/03_inferential_analysis/00_setup_and_recoding.R",
  "scripts/03_inferential_analysis/01_ordinal_logistic_regression.R",
  "scripts/03_inferential_analysis/02_binary_logistic_regression.R",
  "scripts/03_inferential_analysis/03_bootstrap_stability_analysis.R",
  "scripts/03_inferential_analysis/04_regression_forest_plots.R",
  "scripts/03_inferential_analysis/05_rural_sensitivity_analysis.R",
  "scripts/03_inferential_analysis/06_additional_association_tests.R",
  "scripts/03_inferential_analysis/07_indication_priority_analysis.R",
  "scripts/03_inferential_analysis/08_indication_priority_visualization.R"
)

stopifnot(all(file.exists(inferential_scripts)))
for (script in inferential_scripts) {
  message("Running: ", script)
  source(script, local = globalenv(), encoding = "UTF-8", print.eval = TRUE)
}
