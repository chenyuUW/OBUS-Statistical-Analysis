# ================================================================
# Survey manuscript: two outstanding model diagnostics
# Run AFTER the original script created the objects:
#   ai_model_data, model_ai_age, fear_model_data, model_fear_final
# Does NOT overwrite the original regression models or their tables.
# ================================================================

stopifnot(exists("ai_model_data"), exists("model_ai_age"),
          exists("fear_model_data"), exists("model_fear_final"))

# ------------------------------------------------------------
# A. Proportional odds assumption (ordinal regression)
# ------------------------------------------------------------
# Original test gave results for four terms, but Age was blank.
print(ordinal::nominal_test(model_ai_age))

# Center and rescale age: this changes numerical parameterization,
# not the set of subjects or the scientific model.
ai_model_data$age_centered_10 <-
  (ai_model_data$age_clean - mean(ai_model_data$age_clean)) / 10

model_ai_centered <- ordinal::clm(
  ai_usefulness_ord ~ ai_fears_bin + expertise_3 +
    use_frequency_2 + rural + age_centered_10,
  data = ai_model_data,
  link = "logit"
)

cat("\n--- Check age reparameterization ---\n")
print(c(original = as.numeric(logLik(model_ai_age)),
        centered = as.numeric(logLik(model_ai_centered))))

cat("\n--- Proportional odds tests after centering age ---\n")
po_check <- ordinal::nominal_test(model_ai_centered, trace = TRUE)
print(po_check)

# If Age is still blank, the more flexible age-specific model could
# not be tested successfully. Do NOT interpret a blank as p > 0.05.
# Inspect sparse outcome categories and model fit before considering
# a partial-proportional-odds sensitivity analysis.

