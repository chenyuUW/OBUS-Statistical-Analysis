# OBUS survey preprocessing — internal structural refactor.
# Run from the project root: Rscript run_preprocessing.R
# The original code is sourced in order in a shared environment.
# Do not publish this internal version without a disclosure review.

if (!file.exists("raw_data.csv")) {
  stop("Place the authorized raw_data.csv in the project root before running.")
}

preprocessing_scripts <- c(
  "scripts/01_preprocessing/00_setup.R",
  "scripts/01_preprocessing/01_define_analysis_population.R",
  "scripts/01_preprocessing/02_demographic_recoding.R",
  "scripts/01_preprocessing/03_facility_recoding.R",
  "scripts/01_preprocessing/04_ultrasound_training_and_use.R",
  "scripts/01_preprocessing/05_barriers_and_facilitators.R",
  "scripts/01_preprocessing/06_clinical_priorities.R",
  "scripts/01_preprocessing/07_ultrasound_perceptions.R",
  "scripts/01_preprocessing/08_ai_perceptions.R",
  "scripts/01_preprocessing/09_quality_control_and_export.R"
)

stopifnot(all(file.exists(preprocessing_scripts)))
for (script in preprocessing_scripts) {
  message("Running: ", script)
  source(script, local = globalenv(), encoding = "UTF-8", print.eval = TRUE)
}
