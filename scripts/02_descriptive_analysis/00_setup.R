# ============================================================
# Helper: denominator for multi-select questions
# Rule:
# respondent is included in denominator if at least one
# final cleaned option is TRUE
# ============================================================

answered_n <- function(data, vars) {
  
  data %>%
    transmute(
      answered = if_any(
        all_of(vars),
        ~ coalesce(.x == TRUE, FALSE)
      )
    ) %>%
    summarise(
      N = sum(answered)
    ) %>%
    pull(N)
}

# ============================================================
# Final cleaned variable groups for multi-select questions
# ============================================================

q6_vars <- c(
  "facility_hospital",
  "facility_health_center",
  "facility_imaging_center"
)

q6_hospital_vars <- c(
  "hospital_teaching",
  "hospital_community",
  "hospital_acute_care",
  "hospital_critical_access",
  "hospital_indian_health_service"
)

q8_vars <- c(
  "facility_location_urban",
  "facility_location_periurban",
  "facility_location_rural",
  "facility_location_mcd"
)

q9_vars <- c(
  "funding_public",
  "funding_private_insurance",
  "funding_out_of_pocket",
  "funding_vha",
  "funding_tricare",
  "funding_ihs",
  "funding_charitable_nonprofit",
  "funding_research_innovation",
  "funding_state_funded",
  "funding_dont_know"
)

q13a_vars <- c(
  "machine_handheld",
  "machine_portable",
  "machine_stationary"
)

q13b_vars <- c(
  "obstetric_machine_handheld",
  "obstetric_machine_portable",
  "obstetric_machine_stationary"
)

q13c_vars <- c(
  "probe_linear",
  "probe_curved",
  "probe_phased_array",
  "probe_endocavitary",
  "probe_multi_use",
  "probe_3d_4d",
  "probe_unknown"
)

q15_vars_answered <- c(
  "indication_gestational_age",
  "indication_ectopic_pregnancy",
  "indication_fetal_viability",
  "indication_fetal_heart_rate",
  "indication_fetal_presentation",
  "indication_multiple_gestation",
  "indication_biophysical_profile",
  "indication_vaginal_bleeding",
  "indication_pelvic_pain",
  "indication_cervical_length",
  "indication_pelvic_uterine_mass",
  "indication_molar_pregnancy",
  "indication_placenta_previa",
  "indication_amniotic_fluid",
  "indication_fetal_growth",
  "indication_fetal_anomalies",
  "indication_umbilical_doppler",
  "indication_mca_doppler",
  "indication_sex_determination",
  "indication_prom",
  "indication_placental_abruption",
  "indication_retained_products",
  "indication_procedures",
  "indication_not_applicable"
)

q16_vars <- c(
  "barrier_geographic_access",
  "barrier_insurance_financial",
  "barrier_workforce_training",
  "barrier_health_system",
  "barrier_sociodemographic_equity",
  "barrier_regulatory_policy",
  "barrier_malpractice",
  "barrier_no_barriers"
)

q17_vars <- c(
  "facilitator_clinical_guidelines",
  "facilitator_insurance_reimbursement",
  "facilitator_technology_infrastructure",
  "facilitator_workforce_training",
  "facilitator_health_system",
  "facilitator_patient_demand",
  "facilitator_regulatory_safety",
  "facilitator_no_facilitators"
)

q18_vars_answered <- c(
  "priority_gestational_age",
  "priority_ectopic_pregnancy",
  "priority_fetal_viability",
  "priority_fetal_presentation",
  "priority_multiple_gestation",
  "priority_biophysical_profile",
  "priority_vaginal_bleeding",
  "priority_pelvic_pain",
  "priority_cervical_length",
  "priority_pelvic_uterine_mass",
  "priority_molar_pregnancy",
  "priority_placenta_previa",
  "priority_amniotic_fluid",
  "priority_fetal_growth",
  "priority_fetal_anomalies",
  "priority_umbilical_doppler",
  "priority_mca_doppler",
  "priority_sex_determination",
  "priority_prom",
  "priority_placental_abruption",
  "priority_retained_products",
  "priority_procedures"
)

q23b_vars <- c(
  "fear_diagnostic_accuracy",
  "fear_bias_equity",
  "fear_transparency",
  "fear_workflow_autonomy",
  "fear_legal_liability",
  "fear_data_privacy",
  "fear_regulatory_validation",
  "fear_ethics_patient_trust",
  "fear_cost_roi",
  "fear_misuse",
  "fear_provider_understanding",
  "fear_leadership_support",
  "fear_job_security",
  "fear_insurance_reimbursement"
)

# ------------------------------------------------------------
# 0. Packages
# ------------------------------------------------------------

library(readr)
library(dplyr)
library(ggplot2)
library(stringr)
library(patchwork)
library(tidyr)

# ------------------------------------------------------------
# 1. Import latest cleaned dataset
# ------------------------------------------------------------

analysis_data <- read_csv(
  "analysis_data_clean.csv"
)

# Total analysis population
n_total <- nrow(analysis_data)

n_total
# Expected: 124
n_q6            <- answered_n(analysis_data, q6_vars)
n_q6_hospital   <- answered_n(analysis_data, q6_hospital_vars)

n_q8            <- answered_n(analysis_data, q8_vars)
n_q9            <- answered_n(analysis_data, q9_vars)

n_q13a          <- answered_n(analysis_data, q13a_vars)
n_q13b          <- answered_n(analysis_data, q13b_vars)
n_q13c          <- answered_n(analysis_data, q13c_vars)

n_q15           <- answered_n(analysis_data, q15_vars_answered)
n_q16           <- answered_n(analysis_data, q16_vars)
n_q17           <- answered_n(analysis_data, q17_vars)
n_q18           <- answered_n(analysis_data, q18_vars_answered)

n_q23b          <- answered_n(analysis_data, q23b_vars)

