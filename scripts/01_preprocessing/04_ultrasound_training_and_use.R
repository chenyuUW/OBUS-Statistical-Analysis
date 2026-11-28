# 3.10. Q10 Obstetric ultrasound education/training
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_training = case_when(
      ultrasoundtraining == 1 ~ "Yes",
      ultrasoundtraining == 2 ~ "No",
      TRUE ~ NA_character_
    )
  )

# Q10 QC
analysis_data %>%
  count(ultrasound_training, name = "n") %>%
  arrange(desc(n))

# 3.11. Q11 Involved in training others
analysis_data <- analysis_data %>%
  mutate(
    trained_others = case_when(
      trainothers == 1 ~ "Yes",
      trainothers == 2 ~ "No",
      TRUE ~ NA_character_
    )
  )

# Q11 QC
analysis_data %>%
  count(trained_others, name = "n") %>%
  arrange(desc(n))

# 3.12. Q12 Obstetric ultrasound expertise
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_expertise = case_when(
      ultrasoundexpertise == 1 ~ "No experience",
      ultrasoundexpertise == 2 ~ "Inexperienced/Novice",
      ultrasoundexpertise == 3 ~ "Somewhat inexperienced",
      ultrasoundexpertise == 4 ~ "Somewhat experienced",
      ultrasoundexpertise == 5 ~ "Very experienced/Expert",
      TRUE ~ NA_character_
    ),
    
    # Preserve the intended order
    ultrasound_expertise = factor(
      ultrasound_expertise,
      levels = c(
        "No experience",
        "Inexperienced/Novice",
        "Somewhat inexperienced",
        "Somewhat experienced",
        "Very experienced/Expert"
      ),
      ordered = TRUE
    )
  )

# Q12 QC
analysis_data %>%
  count(ultrasound_expertise, name = "n")

# 3.13. Q13 Access to ultrasound in current clinical setting
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_access = case_when(
      currentsettingaccess == 1 ~ "Yes",
      currentsettingaccess == 2 ~ "No",
      currentsettingaccess == 3 ~ "Not applicable",
      TRUE ~ NA_character_
    )
  )

# Q13 QC
analysis_data %>%
  count(ultrasound_access, name = "n") %>%
  arrange(desc(n))
# 选择non-applicable的人
analysis_data %>%
  filter(currentsettingaccess == 3) %>%   # Not applicable
  select(record_id, age) 

# 3.13. Q13 ultrasound access and equipment
# 3.13.1 Q13a Types of ultrasound machines available
analysis_data <- analysis_data %>%
  mutate(
    machine_handheld =
      coalesce(machinetypes___1 == 1, FALSE),
    
    machine_portable =
      coalesce(machinetypes___2 == 1, FALSE),
    
    machine_stationary =
      coalesce(machinetypes___3 == 1, FALSE)
  )

# Q13a QC
analysis_data %>%
  summarise(
    Portable = sum(machine_portable, na.rm = TRUE),
    Stationary = sum(machine_stationary, na.rm = TRUE),
    Handheld = sum(machine_handheld, na.rm = TRUE)
  )

# 3.13.2 Q13b Ultrasound machines used for obstetric ultrasound
analysis_data <- analysis_data %>%
  mutate(
    obstetric_machine_handheld =
      coalesce(type_obstetric___1 == 1, FALSE),
    
    obstetric_machine_portable =
      coalesce(type_obstetric___2 == 1, FALSE),
    
    obstetric_machine_stationary =
      coalesce(type_obstetric___3 == 1, FALSE)
  )

# Q13b QC
analysis_data %>%
  summarise(
    Portable = sum(obstetric_machine_portable, na.rm = TRUE),
    Stationary = sum(obstetric_machine_stationary, na.rm = TRUE),
    Handheld = sum(obstetric_machine_handheld, na.rm = TRUE)
  )

# 3.13.3 Q13c Types of ultrasound probes available
analysis_data <- analysis_data %>%
  mutate(
    probe_linear =
      coalesce(probes___1 == 1, FALSE),
    
    probe_curved =
      coalesce(probes___2 == 1, FALSE),
    
    probe_phased_array =
      coalesce(probes___3 == 1, FALSE),
    
    probe_endocavitary =
      coalesce(probes___4 == 1, FALSE),
    
    # Rename "Multi-use probe" -> "Multi-use"
    probe_multi_use =
      coalesce(probes___5 == 1, FALSE),
    
    # Recode selected Other responses
    probe_3d_4d =
      record_id %in% c(
        103,# fill in 4 respondent IDs
        107,
        125,
        140   
        ),
    
    probe_unknown =
      record_id %in% c(
        1,# fill in 3 respondent IDs
        51,
        99)
  )

# Q13c QC
analysis_data %>%
  summarise(
    Curved = sum(probe_curved, na.rm = TRUE),
    Endocavitary = sum(probe_endocavitary, na.rm = TRUE),
    Linear = sum(probe_linear, na.rm = TRUE),
    Phased_Array = sum(probe_phased_array, na.rm = TRUE),
    Multi_use = sum(probe_multi_use, na.rm = TRUE),
    `3D/4D` = sum(probe_3d_4d, na.rm = TRUE),
    Unknown = sum(probe_unknown, na.rm = TRUE)
  )

# 3.14. Q14 Frequency of obstetric ultrasound use
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_use_frequency = case_when(
      ultrasounduse == 1 ~ "Daily",
      ultrasounduse == 2 ~ "Weekly",
      ultrasounduse == 3 ~ "Monthly",
      ultrasounduse == 4 ~ "Every few months",
      ultrasounduse == 5 ~ "Rarely",
      ultrasounduse == 6 ~ "Never",
      ultrasounduse == 7 ~ "Not applicable",
      TRUE ~ NA_character_
    ),
    
    ultrasound_use_frequency = factor(
      ultrasound_use_frequency,
      levels = c(
        "Daily",
        "Weekly",
        "Monthly",
        "Every few months",
        "Rarely",
        "Never",
        "Not applicable"
      ),
      ordered = TRUE
    )
  )

# Q14 QC
analysis_data %>%
  count(ultrasound_use_frequency, name = "n")


# 3.15. Q15 Obstetric ultrasound indications
analysis_data <- analysis_data %>%
  mutate(
    indication_gestational_age =
      coalesce(ultrasoundindication___1 == 1, FALSE),
    
    indication_ectopic_pregnancy =
      coalesce(ultrasoundindication___2 == 1, FALSE),
    
    indication_fetal_viability =
      coalesce(ultrasoundindication___3 == 1, FALSE),
    
    indication_fetal_heart_rate =
      coalesce(ultrasoundindication___4 == 1, FALSE),
    
    indication_fetal_presentation =
      coalesce(ultrasoundindication___5 == 1, FALSE),
    
    indication_multiple_gestation =
      coalesce(ultrasoundindication___6 == 1, FALSE),
    
    indication_biophysical_profile =
      coalesce(ultrasoundindication___7 == 1, FALSE),
    
    indication_vaginal_bleeding =
      coalesce(ultrasoundindication___8 == 1, FALSE),
    
    indication_pelvic_pain =
      coalesce(ultrasoundindication___9 == 1, FALSE),
    
    indication_cervical_length =
      coalesce(ultrasoundindication___10 == 1, FALSE),
    
    indication_pelvic_uterine_mass =
      coalesce(ultrasoundindication___11 == 1, FALSE),
    
    indication_molar_pregnancy =
      coalesce(ultrasoundindication___12 == 1, FALSE),
    
    indication_placenta_previa =
      coalesce(ultrasoundindication___13 == 1, FALSE),
    
    indication_amniotic_fluid =
      coalesce(ultrasoundindication___14 == 1, FALSE),
    
    indication_fetal_growth =
      coalesce(ultrasoundindication___15 == 1, FALSE),
    
    indication_fetal_anomalies =
      coalesce(ultrasoundindication___16 == 1, FALSE),
    
    indication_umbilical_doppler =
      coalesce(ultrasoundindication___17 == 1, FALSE),
    
    indication_mca_doppler =
      coalesce(ultrasoundindication___18 == 1, FALSE),
    
    indication_sex_determination =
      coalesce(ultrasoundindication___19 == 1, FALSE),
    
    indication_prom =
      coalesce(ultrasoundindication___20 == 1, FALSE),
    
    indication_placental_abruption =
      coalesce(ultrasoundindication___21 == 1, FALSE),
    
    indication_retained_products =
      coalesce(ultrasoundindication___22 == 1, FALSE),
    
    # Procedures:
    # original Procedures
    # + Saline sonogram
    indication_procedures =
      coalesce(ultrasoundindication___23 == 1, FALSE) |
      record_id %in% c(
      111 # fill in respondent ID for "saline sonogram"
      ),
    
    indication_not_applicable =
      coalesce(ultrasoundindication___25 == 1, FALSE)
  )

all_above_id <- 120

analysis_data <- analysis_data %>%
  mutate(
    indication_gestational_age =
      indication_gestational_age | record_id == all_above_id,
    indication_ectopic_pregnancy =
      indication_ectopic_pregnancy | record_id == all_above_id,
    indication_fetal_viability =
      indication_fetal_viability | record_id == all_above_id,
    indication_fetal_heart_rate =
      indication_fetal_heart_rate | record_id == all_above_id,
    indication_fetal_presentation =
      indication_fetal_presentation | record_id == all_above_id,
    indication_multiple_gestation =
      indication_multiple_gestation | record_id == all_above_id,
    indication_biophysical_profile =
      indication_biophysical_profile | record_id == all_above_id,
    indication_vaginal_bleeding =
      indication_vaginal_bleeding | record_id == all_above_id,
    indication_pelvic_pain =
      indication_pelvic_pain | record_id == all_above_id,
    indication_cervical_length =
      indication_cervical_length | record_id == all_above_id,
    indication_pelvic_uterine_mass =
      indication_pelvic_uterine_mass | record_id == all_above_id,
    indication_molar_pregnancy =
      indication_molar_pregnancy | record_id == all_above_id,
    indication_placenta_previa =
      indication_placenta_previa | record_id == all_above_id,
    indication_amniotic_fluid =
      indication_amniotic_fluid | record_id == all_above_id,
    indication_fetal_growth =
      indication_fetal_growth | record_id == all_above_id,
    indication_fetal_anomalies =
      indication_fetal_anomalies | record_id == all_above_id,
    indication_umbilical_doppler =
      indication_umbilical_doppler | record_id == all_above_id,
    indication_mca_doppler =
      indication_mca_doppler | record_id == all_above_id,
    indication_sex_determination =
      indication_sex_determination | record_id == all_above_id,
    indication_prom =
      indication_prom | record_id == all_above_id,
    indication_placental_abruption =
      indication_placental_abruption | record_id == all_above_id,
    indication_retained_products =
      indication_retained_products | record_id == all_above_id,
    indication_procedures =
      indication_procedures | record_id == all_above_id
  )

# Q15 QC
# Q15 QC
analysis_data %>%
  summarise(
    Gestational_age = sum(indication_gestational_age, na.rm = TRUE),
    Ectopic_pregnancy = sum(indication_ectopic_pregnancy, na.rm = TRUE),
    Fetal_viability = sum(indication_fetal_viability, na.rm = TRUE),
    Fetal_heart_rate = sum(indication_fetal_heart_rate, na.rm = TRUE),
    Fetal_presentation = sum(indication_fetal_presentation, na.rm = TRUE),
    Multiple_gestation = sum(indication_multiple_gestation, na.rm = TRUE),
    Biophysical_profile = sum(indication_biophysical_profile, na.rm = TRUE),
    Vaginal_bleeding = sum(indication_vaginal_bleeding, na.rm = TRUE),
    Pelvic_pain = sum(indication_pelvic_pain, na.rm = TRUE),
    Cervical_length = sum(indication_cervical_length, na.rm = TRUE),
    Pelvic_uterine_mass = sum(indication_pelvic_uterine_mass, na.rm = TRUE),
    Molar_pregnancy = sum(indication_molar_pregnancy, na.rm = TRUE),
    Placenta_previa = sum(indication_placenta_previa, na.rm = TRUE),
    Amniotic_fluid = sum(indication_amniotic_fluid, na.rm = TRUE),
    Fetal_growth = sum(indication_fetal_growth, na.rm = TRUE),
    Fetal_anomalies = sum(indication_fetal_anomalies, na.rm = TRUE),
    Umbilical_doppler = sum(indication_umbilical_doppler, na.rm = TRUE),
    MCA_doppler = sum(indication_mca_doppler, na.rm = TRUE),
    Sex_determination = sum(indication_sex_determination, na.rm = TRUE),
    PROM = sum(indication_prom, na.rm = TRUE),
    Placental_abruption = sum(indication_placental_abruption, na.rm = TRUE),
    Retained_products = sum(indication_retained_products, na.rm = TRUE),
    Procedures = sum(indication_procedures, na.rm = TRUE)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "indication",
    values_to = "n"
  ) %>%
  arrange(desc(n))

