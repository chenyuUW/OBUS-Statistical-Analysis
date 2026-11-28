# ============================================================
# TABLE 2. HEALTHCARE FACILITY AND ULTRASOUND ENVIRONMENT
#
# Includes:
# Q6  = Facility type + hospital subtype
# Q7  = Facility services
# Q8  = Facility location
# Q9  = Facility funding
# Q13 = Ultrasound access, machine types, probe types
#
# IMPORTANT:
# All analyses use CLEANED variables only.
# Raw REDCap variables are NOT used here.
# ============================================================
# 2. Helper function for cleaned TRUE/FALSE variables
# ============================================================
#
# For checkbox variables:
# TRUE  = selected
# FALSE = not selected
#
# denominator can be changed for nested questions.
# ============================================================

summarize_checkbox <- function(
    data,
    variable,
    label,
    denominator = nrow(data)
) {
  
  n_selected <- sum(
    data[[variable]] == TRUE,
    na.rm = TRUE
  )
  
  tibble(
    Characteristic = label,
    
    `N (%) / Summary` = sprintf(
      "%d (%.1f)",
      n_selected,
      100 * n_selected / denominator
    )
  )
}


# ============================================================
# 3. Q6 — HEALTHCARE FACILITY TYPE
# ============================================================
#
# Q6 is check-all-that-apply.
#
# Hospital subtype is nested directly under Hospital.
#
# Main facility type percentages:
# denominator = total analysis population
#
# Hospital subtype percentages:
# denominator = respondents classified as Hospital
# ============================================================


# Number of respondents working in hospitals
n_hospital <- sum(
  analysis_data$facility_hospital == TRUE,
  na.rm = TRUE
)


facility_type_table <- bind_rows(
  
  # ----------------------------------------------------------
  # Section heading
  # ----------------------------------------------------------
  
  tibble(
    Characteristic = paste0(
      "Healthcare facility type (N = ",
      n_total,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  # ----------------------------------------------------------
  # Hospital
  # denominator = total N
  # ----------------------------------------------------------
  
  summarize_checkbox(
    analysis_data,
    "facility_hospital",
    "Hospital"
  ),
  
  
  # ----------------------------------------------------------
  # Hospital subtypes
  # denominator = hospital respondents only
  # ----------------------------------------------------------
  
  summarize_checkbox(
    analysis_data,
    "hospital_teaching",
    "    Teaching / University / Specialist",
    denominator = n_hospital
  ),
  
  summarize_checkbox(
    analysis_data,
    "hospital_community",
    "    Community",
    denominator = n_hospital
  ),
  
  summarize_checkbox(
    analysis_data,
    "hospital_acute_care",
    "    Acute care",
    denominator = n_hospital
  ),
  
  summarize_checkbox(
    analysis_data,
    "hospital_critical_access",
    "    Critical access",
    denominator = n_hospital
  ),
  
  summarize_checkbox(
    analysis_data,
    "hospital_indian_health_service",
    "    Indian Health Service",
    denominator = n_hospital
  ),
  
  
  # ----------------------------------------------------------
  # Other facility types
  # denominator = total N
  # ----------------------------------------------------------
  
  summarize_checkbox(
    analysis_data,
    "facility_health_center",
    "Health center / clinic / office"
  ),
  
  summarize_checkbox(
    analysis_data,
    "facility_imaging_center",
    "Imaging center"
  )
)


# ============================================================
# 4. Q7 — FACILITY SERVICES
# ============================================================
#
# Single-choice cleaned variable.
#
# Missing respondents are excluded from the denominator.
# ============================================================

facility_services_answered <- analysis_data %>%
  filter(
    !is.na(facility_services)
  )

n_services <- nrow(
  facility_services_answered
)


facility_services_table <- facility_services_answered %>%
  
  count(
    facility_services,
    name = "n"
  ) %>%
  
  mutate(
    percent = 100 * n / n_services,
    
    `N (%) / Summary` = sprintf(
      "%d (%.1f)",
      n,
      percent
    )
  ) %>%
  
  transmute(
    Characteristic = facility_services,
    `N (%) / Summary`
  )


facility_services_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Facility services (N = ",
      n_services,
      ")"
    ),
    `N (%) / Summary` = ""
  ),
  
  facility_services_table
)


# ============================================================
# 5. Q8 — HEALTHCARE FACILITY LOCATION
# ============================================================
#
# Q8 is check-all-that-apply.
# Percentages may exceed 100%.
# ============================================================

location_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Healthcare facility location (N = ",
      n_q8,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  summarize_checkbox(
    analysis_data,
    "facility_location_urban",
    "Urban",
    denominator = n_q8
  ),
  
  summarize_checkbox(
    analysis_data,
    "facility_location_periurban",
    "Peri-urban",
    denominator = n_q8
  ),
  
  summarize_checkbox(
    analysis_data,
    "facility_location_rural",
    "Rural",
    denominator = n_q8
  ),
  
  summarize_checkbox(
    analysis_data,
    "facility_location_mcd",
    "Maternal care desert",
    denominator = n_q8
  )
)


# ============================================================
# 6. Q9 — HEALTHCARE FACILITY FUNDING
# ============================================================
#
# Q9 is check-all-that-apply.
# Percentages may exceed 100%.
# ============================================================

funding_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Healthcare facility funding (N = ",
      n_q9,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  summarize_checkbox(
    analysis_data,
    "funding_public",
    "Public",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_private_insurance",
    "Private health insurance",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_out_of_pocket",
    "Out-of-pocket",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_vha",
    "Veterans Health Administration",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_tricare",
    "TRICARE",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_ihs",
    "Indian Health Service",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_charitable_nonprofit",
    "Charitable / Non-profit",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_research_innovation",
    "Research / Innovation",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_state_funded",
    "State funded",
    denominator = n_q9
  ),
  
  summarize_checkbox(
    analysis_data,
    "funding_dont_know",
    "Don't know",
    denominator = n_q9
  )
)


# ============================================================
# 7. Q13 — ACCESS TO ULTRASOUND
# ============================================================
#
# Cleaned categorical variable.
# Missing values are excluded from denominator.
# ============================================================

ultrasound_access_answered <- analysis_data %>%
  filter(
    !is.na(ultrasound_access)
  )

n_ultrasound_access <- nrow(
  ultrasound_access_answered
)


ultrasound_access_table <- ultrasound_access_answered %>%
  
  count(
    ultrasound_access,
    name = "n"
  ) %>%
  
  mutate(
    percent = 100 * n / n_ultrasound_access,
    
    `N (%) / Summary` = sprintf(
      "%d (%.1f)",
      n,
      percent
    )
  ) %>%
  
  transmute(
    Characteristic = ultrasound_access,
    `N (%) / Summary`
  )


ultrasound_access_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Access to ultrasound (N = ",
      n_ultrasound_access,
      ")"
    ),
    `N (%) / Summary` = ""
  ),
  
  ultrasound_access_table
)


# ============================================================
# 8. Q13A — ULTRASOUND MACHINE TYPES AVAILABLE
# ============================================================
#
# IMPORTANT:
# This is a follow-up question to ultrasound access.
#
# For now, denominator = total analysis population.
#
# We should later verify whether the formal denominator should
# instead be respondents with ultrasound access.
# ============================================================

machine_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Ultrasound machine types available (N = ",
      n_q13a,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  summarize_checkbox(
    analysis_data,
    "machine_handheld",
    "Handheld",
    denominator = n_q13a
  ),
  
  summarize_checkbox(
    analysis_data,
    "machine_portable",
    "Portable",
    denominator = n_q13a
  ),
  
  summarize_checkbox(
    analysis_data,
    "machine_stationary",
    "Stationary",
    denominator = n_q13a
  )
)
# ============================================================
# 9. Q13B — OBSTETRIC ULTRASOUND MACHINE TYPES
# ============================================================
#
# Multi-select question.
#
# Denominator rule:
# A respondent is included if at least one FINAL CLEANED
# Q13B category is TRUE.
# ============================================================

q13b_vars <- c(
  "obstetric_machine_handheld",
  "obstetric_machine_portable",
  "obstetric_machine_stationary"
)


# ------------------------------------------------------------
# Determine respondents who answered Q13B
# ------------------------------------------------------------

q13b_answered <- analysis_data %>%
  filter(
    if_any(
      all_of(q13b_vars),
      ~ coalesce(.x == TRUE, FALSE)
    )
  )

n_q13b <- nrow(q13b_answered)

n_q13b


# ------------------------------------------------------------
# Build Q13B table
# ------------------------------------------------------------

obstetric_machine_table <- bind_rows(
  
  # Section heading
  tibble(
    Characteristic = paste0(
      "Obstetric ultrasound machine types (N = ",
      n_q13b,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  # Handheld
  summarize_checkbox(
    analysis_data,
    "obstetric_machine_handheld",
    "Handheld",
    denominator = n_q13b
  ),
  
  
  # Portable
  summarize_checkbox(
    analysis_data,
    "obstetric_machine_portable",
    "Portable",
    denominator = n_q13b
  ),
  
  
  # Stationary
  summarize_checkbox(
    analysis_data,
    "obstetric_machine_stationary",
    "Stationary",
    denominator = n_q13b
  )
)


obstetric_machine_table

# ============================================================
# 9. Q13C — ULTRASOUND PROBE TYPES AVAILABLE
# ============================================================
#
# Also a check-all-that-apply follow-up question.
#
# For now:
# denominator = total analysis population.
#
# Formal denominator should be checked later.
# ============================================================

probe_table <- bind_rows(
  
  tibble(
    Characteristic = paste0(
      "Ultrasound probe types available (N = ",
      n_q13c,
      ")*"
    ),
    `N (%) / Summary` = ""
  ),
  
  
  summarize_checkbox(
    analysis_data,
    "probe_linear",
    "Linear",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_curved",
    "Curved",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_phased_array",
    "Phased array",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_endocavitary",
    "Endocavitary",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_multi_use",
    "Multi-use",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_3d_4d",
    "3D / 4D",
    denominator = n_q13c
  ),
  
  summarize_checkbox(
    analysis_data,
    "probe_unknown",
    "Unknown",
    denominator = n_q13c
  )
)


# ============================================================
# 10. FINAL TABLE 2
# ============================================================
#
# Hospital subtype is already embedded inside facility_type_table.
#
# DO NOT add hospital_type_table separately.
# ============================================================

table2 <- bind_rows(
  facility_type_table,
  facility_services_table,
  location_table,
  funding_table,
  ultrasound_access_table,
  machine_table,
  obstetric_machine_table,
  probe_table
)


# View final Table 2
table2

