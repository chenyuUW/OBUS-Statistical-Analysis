# 3.16. Q16 Barriers to obstetric ultrasound use
analysis_data <- analysis_data %>%
  mutate(
    barrier_geographic_access =
      coalesce(barrier___1 == 1, FALSE),
    
    barrier_insurance_financial =
      coalesce(barrier___2 == 1, FALSE),
    
    # Original workforce/training
    # + respondent 132 from Other
    barrier_workforce_training =
      coalesce(barrier___3 == 1, FALSE) |
      record_id %in% c(
        132
      ),
    
    # Original health system/operational
    # + rarely connects properly
    # + inadequate training / busy clinic schedule
    # + documentation
    barrier_health_system =
      coalesce(barrier___4 == 1, FALSE) |
      record_id %in% c(
        51,  # rarely connects properly
        70,  # inadequate training / busy clinic schedule
        89   # documentation
      ),
    
    barrier_sociodemographic_equity =
      coalesce(barrier___5 == 1, FALSE),
    
    barrier_regulatory_policy =
      coalesce(barrier___6 == 1, FALSE),
    
    barrier_malpractice =
      coalesce(barrier___7 == 1, FALSE),
    
    barrier_no_barriers =
      coalesce(barrier___9 == 1, FALSE)
  )

# Q16 QC
analysis_data %>%
  summarise(
    Geographic_access =
      sum(barrier_geographic_access, na.rm = TRUE),
    
    Insurance_financial =
      sum(barrier_insurance_financial, na.rm = TRUE),
    
    Workforce_training =
      sum(barrier_workforce_training, na.rm = TRUE),
    
    Health_system =
      sum(barrier_health_system, na.rm = TRUE),
    
    Sociodemographic_equity =
      sum(barrier_sociodemographic_equity, na.rm = TRUE),
    
    Regulatory_policy =
      sum(barrier_regulatory_policy, na.rm = TRUE),
    
    Malpractice =
      sum(barrier_malpractice, na.rm = TRUE),
    
    No_barriers =
      sum(barrier_no_barriers, na.rm = TRUE)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "barrier",
    values_to = "n"
  ) %>%
  arrange(desc(n))

# 3.17. Q17 Facilitators to obstetric ultrasound use
analysis_data <- analysis_data %>%
  mutate(
    facilitator_clinical_guidelines =
      coalesce(facilitator___1 == 1, FALSE),
    
    facilitator_insurance_reimbursement =
      coalesce(facilitator___2 == 1, FALSE) |
      record_id %in% c(
        49  # self pay
      ),
    
    facilitator_technology_infrastructure =
      coalesce(facilitator___3 == 1, FALSE),
    
    facilitator_workforce_training =
      coalesce(facilitator___4 == 1, FALSE),
    
    facilitator_health_system =
      coalesce(facilitator___5 == 1, FALSE),
    
    facilitator_patient_demand =
      coalesce(facilitator___6 == 1, FALSE),
    
    facilitator_regulatory_safety =
      coalesce(facilitator___7 == 1, FALSE),
    
    facilitator_no_facilitators =
      coalesce(facilitator___9 == 1, FALSE)
  )

# Q17 QC
analysis_data %>%
  summarise(
    Clinical_guidelines =
      sum(facilitator_clinical_guidelines, na.rm = TRUE),
    
    Insurance_reimbursement =
      sum(facilitator_insurance_reimbursement, na.rm = TRUE),
    
    Technology_infrastructure =
      sum(facilitator_technology_infrastructure, na.rm = TRUE),
    
    Workforce_training =
      sum(facilitator_workforce_training, na.rm = TRUE),
    
    Health_system =
      sum(facilitator_health_system, na.rm = TRUE),
    
    Patient_demand =
      sum(facilitator_patient_demand, na.rm = TRUE),
    
    Regulatory_safety =
      sum(facilitator_regulatory_safety, na.rm = TRUE),
    
    No_facilitators =
      sum(facilitator_no_facilitators, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "facilitator",
    values_to = "n"
  ) %>%
  arrange(desc(n))


