# ============================================================
# 3. Clean and recode survey variables
# ============================================================
# 3.1. Q1 Age
analysis_data <- analysis_data %>%
  mutate(
    age_clean = age
  )


# 3.2. Q2 Sex
analysis_data <- analysis_data %>%
  mutate(
    sex_clean = case_when(
      sex == 1 ~ "Male",
      sex == 2 ~ "Female",
      sex == 3 ~ "Non-binary",
      TRUE ~ NA_character_
    )
  )


# 3.3. Q3 State
analysis_data <- analysis_data %>%
  mutate(
    state_clean = factor(
      state,
      levels = 1:56,
      labels = c(
        "Alabama (AL)",
        "Alaska (AK)",
        "Arizona (AZ)",
        "Arkansas (AR)",
        "California (CA)",
        "Colorado (CO)",
        "Connecticut (CT)",
        "Delaware (DE)",
        "District of Columbia (DC)",
        "Florida (FL)",
        "Georgia (GA)",
        "Hawaii (HI)",
        "Idaho (ID)",
        "Illinois (IL)",
        "Indiana (IN)",
        "Iowa (IA)",
        "Kansas (KS)",
        "Kentucky (KY)",
        "Louisiana (LA)",
        "Maine (ME)",
        "Maryland (MD)",
        "Massachusetts (MA)",
        "Michigan (MI)",
        "Minnesota (MN)",
        "Mississippi (MS)",
        "Missouri (MO)",
        "Montana (MT)",
        "Nebraska (NE)",
        "Nevada (NV)",
        "New Hampshire (NH)",
        "New Jersey (NJ)",
        "New Mexico (NM)",
        "New York (NY)",
        "North Carolina (NC)",
        "North Dakota (ND)",
        "Ohio (OH)",
        "Oklahoma (OK)",
        "Oregon (OR)",
        "Pennsylvania (PA)",
        "Rhode Island (RI)",
        "South Carolina (SC)",
        "South Dakota (SD)",
        "Tennessee (TN)",
        "Texas (TX)",
        "Utah (UT)",
        "Vermont (VT)",
        "Virginia (VA)",
        "Washington (WA)",
        "West Virginia (WV)",
        "Wisconsin (WI)",
        "Wyoming (WY)",
        "American Samoa (AS)",
        "Guam (GU)",
        "Northern Mariana Islands (MP)",
        "Puerto Rico (PR)",
        "Virgin Islands (VI)"
      )
    )
  )

# 3.4. Q4 Education/training
# 3.4.1 原始 Q4 数值 → 文字标签
education_A <- analysis_data %>%
  transmute(
    record_id,
    
    response = case_when(
      
      education == 1 ~
        "Physician - Maternal-Fetal Medicine Specialist",
      
      education == 2 ~
        "Physician - Obstetrician/Gynecologist",
      
      education == 3 ~
        "Physician - Hospitalist",
      
      education == 4 ~
        "Physician - Family",
      
      education == 5 ~
        "Physician - Radiologist",
      
      education == 6 ~
        "Physician - Other",
      
      education == 7 ~
        "Physician Assistant",
      
      education == 8 ~
        "Nurse",
      
      education == 9 ~
        "Nurse Midwife",
      
      education == 10 ~
        "Obstetric Sonographer",
      
      education == 11 ~
        "Sonographer - Other",
      
      education == 12 &
        !is.na(education_other) &
        str_trim(education_other) != "" ~
        paste0(
          "Other: ",
          str_squish(education_other)
        ),
      
      education == 12 ~
        "Other: Not specified",
      
      TRUE ~ NA_character_
    )
  )

# 3.4.2 Collapse small professional groups
education_grouped <- education_A %>%
  mutate(
    
    response_grouped = case_when(
      
      response ==
        "Physician - Obstetrician/Gynecologist" ~
        "Obstetrician/Gynecologist",
      
      response ==
        "Physician - Maternal-Fetal Medicine Specialist" ~
        "Maternal-Fetal Medicine Specialist",
      
      response %in% c(
        "Physician - Other",
        "Physician - Radiologist",
        "Physician - Hospitalist",
        "Physician - Family"
      ) ~
        "Other Physician",
      
      response %in% c(
        "Obstetric Sonographer",
        "Sonographer - Other"
      ) ~
        "Sonographer",
      
      response %in% c(
        "Nurse",
        "Nurse Midwife"
      ) |
        str_detect(
          str_to_lower(response),
          "nurse practitioner"
        ) ~
        "Nurse/Midwife",
      
      TRUE ~ response
    )
  )


# 3.4.3 Keep respondents who actually answered Q4
education_reported <- education_grouped %>%
  filter(!is.na(response_grouped)) %>%
  mutate(
    education_source = "Reported in Q4"
  )


# QC
nrow(education_reported)
# Expected: 119

# 3.4.4 Fill five missing Q4 responses using Q5 role
education_inferred <- tibble(
  
  record_id = c(
    36,
    68,
    84,
    103,
    133
  ),
  
  response = NA_character_,
  
  response_grouped = c(
    "Nurse/Midwife",
    "Obstetrician/Gynecologist",
    "Obstetrician/Gynecologist",
    "Maternal-Fetal Medicine Specialist",
    "Nurse/Midwife"
  ),
  
  education_source =
    "Inferred from Q5 role"
)


# 3.4.5 Create final cleaned education dataset
education_final <- bind_rows(
  education_reported,
  education_inferred
)

# QC
nrow(education_final)
# Expected: 124

education_final %>%
  count(
    education_source
  )

education_final %>%
  count(
    response_grouped,
    name = "n"
  ) %>%
  arrange(desc(n))

# 3.4.6 IMPORTANT:
# Join cleaned Q4 variables back into analysis_data
analysis_data <- analysis_data %>%
  left_join(
    education_final %>%
      transmute(
        record_id,
        
        education_clean =
          response_grouped,
        
        education_source
      ),
    
    by = "record_id"
  )

# Final QC
analysis_data %>%
  count(
    education_clean,
    name = "n"
  ) %>%
  arrange(desc(n))


analysis_data %>%
  count(
    education_source
  )


sum(
  is.na(
    analysis_data$education_clean
  )
)

# Expected: 0

# 3.5. Q5 current role
# Pending clarification: instructor noted "Will not include this data".
# Skip for now.

