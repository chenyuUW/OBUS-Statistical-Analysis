# OBUS model diagnostics: run after inferential analysis in the same session.
# Run from the project root, using the same R session for dependent stages.
# Internal review only.

# The diagnostic modules check for the fitted models created by the preceding stage.

diagnostic_scripts <- c(
  "scripts/04_model_diagnostics/01_ordinal_model_diagnostics.R",
  "scripts/04_model_diagnostics/02_bootstrap_diagnostics.R"
)

stopifnot(all(file.exists(diagnostic_scripts)))
for (script in diagnostic_scripts) {
  message("Running: ", script)
  source(script, local = globalenv(), encoding = "UTF-8", print.eval = TRUE)
}
