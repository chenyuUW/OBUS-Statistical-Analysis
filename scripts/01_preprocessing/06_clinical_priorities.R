# 3.18. Q18 Highest priority obstetric ultrasound use cases
analysis_data <- analysis_data %>%
  mutate(
    priority_gestational_age =
      coalesce(biggestpriority___1 == 1, FALSE),
    
    priority_ectopic_pregnancy =
      coalesce(biggestpriority___2 == 1, FALSE),
    
    priority_fetal_viability =
      coalesce(biggestpriority___3 == 1, FALSE),
    
    priority_fetal_presentation =
      coalesce(biggestpriority___4 == 1, FALSE),
    
    priority_multiple_gestation =
      coalesce(biggestpriority___5 == 1, FALSE),
    
    priority_biophysical_profile =
      coalesce(biggestpriority___6 == 1, FALSE),
    
    priority_vaginal_bleeding =
      coalesce(biggestpriority___7 == 1, FALSE),
    
    priority_pelvic_pain =
      coalesce(biggestpriority___8 == 1, FALSE),
    
    priority_cervical_length =
      coalesce(biggestpriority___9 == 1, FALSE),
    
    priority_pelvic_uterine_mass =
      coalesce(biggestpriority___10 == 1, FALSE),
    
    priority_molar_pregnancy =
      coalesce(biggestpriority___11 == 1, FALSE),
    
    priority_placenta_previa =
      coalesce(biggestpriority___12 == 1, FALSE),
    
    priority_amniotic_fluid =
      coalesce(biggestpriority___13 == 1, FALSE),
    
    priority_fetal_growth =
      coalesce(biggestpriority___14 == 1, FALSE),
    
    # Fetal anomalies:
    # original Fetal anomalies
    # + respondent who wrote "Fetal anatomic survey" under Other
    priority_fetal_anomalies =
      coalesce(biggestpriority___15 == 1, FALSE) |
      record_id %in% c(
        56# fill in respondent ID for "Fetal anatomic survey"
      ),
    
    priority_umbilical_doppler =
      coalesce(biggestpriority___16 == 1, FALSE),
    
    priority_mca_doppler =
      coalesce(biggestpriority___17 == 1, FALSE),
    
    priority_sex_determination =
      coalesce(biggestpriority___18 == 1, FALSE),
    
    priority_prom =
      coalesce(biggestpriority___19 == 1, FALSE),
    
    priority_placental_abruption =
      coalesce(biggestpriority___20 == 1, FALSE),
    
    priority_retained_products =
      coalesce(biggestpriority___21 == 1, FALSE),
    
    priority_procedures =
      coalesce(biggestpriority___22 == 1, FALSE),
    
    # Remaining Other responses:
    # - Genetic screening
    # - IVF / tertiary referral response
    # Keep these as a grouped "Other" category
    priority_other =
      record_id %in% c(
        136,# fill in ID for "Genetic screening",
        111# fill in ID for "saline sonogram"
      )
  )
# Q18 QC
analysis_data %>%
  summarise(
    Gestational_age =
      sum(priority_gestational_age, na.rm = TRUE),
    
    Ectopic_pregnancy =
      sum(priority_ectopic_pregnancy, na.rm = TRUE),
    
    Fetal_viability =
      sum(priority_fetal_viability, na.rm = TRUE),
    
    Fetal_presentation =
      sum(priority_fetal_presentation, na.rm = TRUE),
    
    Multiple_gestation =
      sum(priority_multiple_gestation, na.rm = TRUE),
    
    Biophysical_profile =
      sum(priority_biophysical_profile, na.rm = TRUE),
    
    Vaginal_bleeding =
      sum(priority_vaginal_bleeding, na.rm = TRUE),
    
    Pelvic_pain =
      sum(priority_pelvic_pain, na.rm = TRUE),
    
    Cervical_length =
      sum(priority_cervical_length, na.rm = TRUE),
    
    Pelvic_uterine_mass =
      sum(priority_pelvic_uterine_mass, na.rm = TRUE),
    
    Molar_pregnancy =
      sum(priority_molar_pregnancy, na.rm = TRUE),
    
    Placenta_previa =
      sum(priority_placenta_previa, na.rm = TRUE),
    
    Amniotic_fluid =
      sum(priority_amniotic_fluid, na.rm = TRUE),
    
    Fetal_growth =
      sum(priority_fetal_growth, na.rm = TRUE),
    
    Fetal_anomalies =
      sum(priority_fetal_anomalies, na.rm = TRUE),
    
    Umbilical_doppler =
      sum(priority_umbilical_doppler, na.rm = TRUE),
    
    MCA_doppler =
      sum(priority_mca_doppler, na.rm = TRUE),
    
    Sex_determination =
      sum(priority_sex_determination, na.rm = TRUE),
    
    PROM =
      sum(priority_prom, na.rm = TRUE),
    
    Placental_abruption =
      sum(priority_placental_abruption, na.rm = TRUE),
    
    Retained_products =
      sum(priority_retained_products, na.rm = TRUE),
    
    Procedures =
      sum(priority_procedures, na.rm = TRUE),
    
    Other =
      sum(priority_other, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "priority",
    values_to = "n"
  ) %>%
  arrange(desc(n))

