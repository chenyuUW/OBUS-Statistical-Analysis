# 3.19. Q19 Importance of access to ultrasound
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_access_importance = case_when(
      accessimportance == 1 ~ "Very unimportant",
      accessimportance == 2 ~ "Unimportant",
      accessimportance == 3 ~ "Neither important nor unimportant",
      accessimportance == 4 ~ "Important",
      accessimportance == 5 ~ "Very important",
      TRUE ~ NA_character_
    ),
    
    ultrasound_access_importance = factor(
      ultrasound_access_importance,
      levels = c(
        "Very unimportant",
        "Unimportant",
        "Neither important nor unimportant",
        "Important",
        "Very important"
      ),
      ordered = TRUE
    )
  )
# Q19 QC
# 4 missing responses are expected due to retained partial respondents
analysis_data %>%
  count(ultrasound_access_importance, name = "n")

# 3.20. Q20 Obstetric ultrasound improves quality of care
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_quality_of_care = case_when(
      qualityofcare == 1 ~ "Strongly disagree",
      qualityofcare == 2 ~ "Disagree",
      qualityofcare == 3 ~ "Neither agree nor disagree",
      qualityofcare == 4 ~ "Agree",
      qualityofcare == 5 ~ "Strongly agree",
      TRUE ~ NA_character_
    ),
    
    ultrasound_quality_of_care = factor(
      ultrasound_quality_of_care,
      levels = c(
        "Strongly disagree",
        "Disagree",
        "Neither agree nor disagree",
        "Agree",
        "Strongly agree"
      ),
      ordered = TRUE
    )
  )
# Q20 QC
analysis_data %>%
  count(ultrasound_quality_of_care, name = "n")

# 3.21. Q21 Obstetric ultrasound improves patient outcomes
analysis_data <- analysis_data %>%
  mutate(
    ultrasound_patient_outcomes = case_when(
      morbidity == 1 ~ "Strongly disagree",
      morbidity == 2 ~ "Disagree",
      morbidity == 3 ~ "Neither agree nor disagree",
      morbidity == 4 ~ "Agree",
      morbidity == 5 ~ "Strongly agree",
      TRUE ~ NA_character_
    ),
    
    ultrasound_patient_outcomes = factor(
      ultrasound_patient_outcomes,
      levels = c(
        "Strongly disagree",
        "Disagree",
        "Neither agree nor disagree",
        "Agree",
        "Strongly agree"
      ),
      ordered = TRUE
    )
  )

# Q21 QC
analysis_data %>%
  count(ultrasound_patient_outcomes, name = "n")

