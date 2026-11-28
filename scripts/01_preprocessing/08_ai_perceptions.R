# 3.22. Q22 Usefulness of AI-assisted obstetric ultrasound
analysis_data <- analysis_data %>%
  mutate(
    ai_usefulness = case_when(
      ai == 1 ~ "Never",
      ai == 2 ~ "Infrequently",
      ai == 3 ~ "Sometimes",
      ai == 4 ~ "Frequently",
      ai == 5 ~ "Always",
      TRUE ~ NA_character_
    ),
    
    ai_usefulness = factor(
      ai_usefulness,
      levels = c(
        "Never",
        "Infrequently",
        "Sometimes",
        "Frequently",
        "Always"
      ),
      ordered = TRUE
    )
  )

# Q22 QC
analysis_data %>%
  count(ai_usefulness, name = "n")

# 3.23. Q23 Fears/reservations about AI-assisted ultrasound
analysis_data <- analysis_data %>%
  mutate(
    ai_fears = case_when(
      fears == 1 ~ "Yes",
      fears == 2 ~ "No",
      TRUE ~ NA_character_
    )
  )
# Q23 QC
analysis_data %>%
  count(ai_fears, name = "n") %>%
  arrange(desc(n))

# 3.23.1 Q23 If yes: specific fears/reservations
analysis_data <- analysis_data %>%
  mutate(
    fear_diagnostic_accuracy =
      fears == 1 &
      coalesce(fears_elaborate___1 == 1, FALSE),
    
    fear_bias_equity =
      fears == 1 &
      coalesce(fears_elaborate___2 == 1, FALSE),
    
    fear_transparency =
      fears == 1 &
      coalesce(fears_elaborate___3 == 1, FALSE),
    
    fear_workflow_autonomy =
      fears == 1 &
      coalesce(fears_elaborate___4 == 1, FALSE),
    
    fear_legal_liability =
      fears == 1 &
      coalesce(fears_elaborate___5 == 1, FALSE),
    
    fear_data_privacy =
      fears == 1 &
      coalesce(fears_elaborate___6 == 1, FALSE),
    
    fear_regulatory_validation =
      fears == 1 &
      coalesce(fears_elaborate___7 == 1, FALSE),
    
    fear_ethics_patient_trust =
      fears == 1 &
      coalesce(fears_elaborate___8 == 1, FALSE),
    
    fear_cost_roi =
      fears == 1 &
      coalesce(fears_elaborate___9 == 1, FALSE),
    
    fear_misuse =
      fears == 1 &
      coalesce(fears_elaborate___10 == 1, FALSE),
    
    fear_provider_understanding =
      fears == 1 &
      coalesce(fears_elaborate___11 == 1, FALSE),
    
    fear_leadership_support =
      fears == 1 &
      coalesce(fears_elaborate___12 == 1, FALSE),
    
    fear_job_security =
      fears == 1 &
      coalesce(fears_elaborate___13 == 1, FALSE),
    
    fear_insurance_reimbursement =
      fears == 1 &
      coalesce(fears_elaborate___14 == 1, FALSE)
  )

# Q23 detailed fears QC
analysis_data %>%
  summarise(
    Diagnostic_accuracy =
      sum(fear_diagnostic_accuracy, na.rm = TRUE),
    
    Bias_equity =
      sum(fear_bias_equity, na.rm = TRUE),
    
    Transparency =
      sum(fear_transparency, na.rm = TRUE),
    
    Workflow_autonomy =
      sum(fear_workflow_autonomy, na.rm = TRUE),
    
    Legal_liability =
      sum(fear_legal_liability, na.rm = TRUE),
    
    Data_privacy =
      sum(fear_data_privacy, na.rm = TRUE),
    
    Regulatory_validation =
      sum(fear_regulatory_validation, na.rm = TRUE),
    
    Ethics_patient_trust =
      sum(fear_ethics_patient_trust, na.rm = TRUE),
    
    Cost_ROI =
      sum(fear_cost_roi, na.rm = TRUE),
    
    Misuse =
      sum(fear_misuse, na.rm = TRUE),
    
    Provider_understanding =
      sum(fear_provider_understanding, na.rm = TRUE),
    
    Leadership_support =
      sum(fear_leadership_support, na.rm = TRUE),
    
    Job_security =
      sum(fear_job_security, na.rm = TRUE),
    
    Insurance_reimbursement =
      sum(fear_insurance_reimbursement, na.rm = TRUE)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "fear",
    values_to = "n"
  ) %>%
  arrange(desc(n))

