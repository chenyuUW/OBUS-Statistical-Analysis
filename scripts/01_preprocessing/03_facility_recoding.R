# 3.6. Q6 type of facility
# 3.6.1 Main facility categories
analysis_data <- analysis_data %>%
  mutate(
    facility_hospital =
      coalesce(facility___1 == 1, FALSE) |
      record_id %in% c(
        33,# Locum tenens
        123,# Clinical applications
        120# Retired
      ),
    
    facility_urgent_care =
      coalesce(facility___2 == 1, FALSE),
    
    facility_health_center =
      coalesce(facility___3 == 1, FALSE) |
      record_id %in% c(
        33,# Locum tenens
        123,# Clinical applications
        117,# Research
        40,# Pregnancy resource center
        86,# Multispecialty privately owned group
        70# Academic Medical Practice
      ),
    
    facility_imaging_center =
      coalesce(facility___4 == 1, FALSE)
  )

# One original urgent-care respondent was excluded from the analysis sample
## 3.6.2  Q6 QC
analysis_data %>%
  summarise(
    Hospital = sum(facility_hospital, na.rm = TRUE),
    Health_center = sum(facility_health_center, na.rm = TRUE),
    Imaging_center = sum(facility_imaging_center, na.rm = TRUE),
    facility_urgent_care = sum(facility_urgent_care, na.rm = TRUE)
  )

# 3.6.3 Q6 hospital type subquestion
analysis_data <- analysis_data %>%
  mutate(
    hospital_teaching =
      coalesce(facility_hospital___1 == 1, FALSE),
    
    hospital_community =
      coalesce(facility_hospital___2 == 1, FALSE),
    
    hospital_acute_care =
      coalesce(facility_hospital___3 == 1, FALSE),
    
    hospital_critical_access =
      coalesce(facility_hospital___4 == 1, FALSE),
    
    # Add 5th category from "Other"
    hospital_indian_health_service =
      record_id %in% c(
        58,105,38# fill in the 3 respondent IDs
      )
  )

# Q6 Hospital type QC
analysis_data %>%
  summarise(
    Teaching_University_Specialist =
      sum(hospital_teaching, na.rm = TRUE),
    Community =
      sum(hospital_community, na.rm = TRUE),
    Critical_Access =
      sum(hospital_critical_access, na.rm = TRUE),
    Acute_Care =
      sum(hospital_acute_care, na.rm = TRUE),
    Indian_Health_Service =
      sum(hospital_indian_health_service, na.rm = TRUE)
  )

# 3.7. Q7 facility services
analysis_data <- analysis_data %>%
  mutate(
    facility_services = case_when(
      facilityservices == 1 ~ "Inpatient only",
      facilityservices == 2 ~ "Outpatient only",
      facilityservices == 3 ~ "Both inpatient and outpatient",
      TRUE ~ NA_character_
    )
  )

# Q7 QC
analysis_data %>%
  count(facility_services, name = "n") %>%
  arrange(desc(n))

# id 120 skip this question total = 123
analysis_data %>%
  filter(is.na(facilityservices)) %>%
  select(record_id, exit_stage)

# 3.8. Q8 facility location
analysis_data <- analysis_data %>%
  mutate(
    facility_location_urban =
      coalesce(facilitylocation___1 == 1, FALSE) |
      record_id %in% c(
        # Small city
        86# fill in respondent ID
      ),
    
    facility_location_periurban =
      coalesce(facilitylocation___2 == 1, FALSE) |
      record_id %in% c(
        # Suburban
        70# fill in respondent ID
      ),
    
    facility_location_rural =
      coalesce(facilitylocation___3 == 1, FALSE),
    
    facility_location_mcd =
      coalesce(facilitylocation___4 == 1, FALSE)
  )

# Q8 QC
analysis_data %>%
  summarise(
    Urban = sum(facility_location_urban, na.rm = TRUE),
    Periurban = sum(facility_location_periurban, na.rm = TRUE),
    Rural = sum(facility_location_rural, na.rm = TRUE),
    MCD = sum(facility_location_mcd, na.rm = TRUE)
  )

analysis_data %>%
  summarise(
    Q8_denominator = sum(
      facility_location_urban |
        facility_location_periurban |
        facility_location_rural |
        facility_location_mcd
    )
  )

# id 40/120/123 skip this question total = 121
analysis_data %>%
  filter(
    !facility_location_urban &
      !facility_location_periurban &
      !facility_location_rural &
      !facility_location_mcd
  ) %>%
  select(
    record_id,
    exit_stage,
    starts_with("facilitylocation")
  )

# 3.9. Q9 facility funding
analysis_data <- analysis_data %>%
  mutate(
    funding_public =
      coalesce(facilityfunded___1 == 1, FALSE),
    
    funding_private_insurance =
      coalesce(facilityfunded___2 == 1, FALSE),
    
    funding_out_of_pocket =
      coalesce(facilityfunded___3 == 1, FALSE),
    
    funding_vha =
      coalesce(facilityfunded___4 == 1, FALSE),
    
    funding_tricare =
      coalesce(facilityfunded___5 == 1, FALSE),
    
    funding_ihs =
      coalesce(facilityfunded___6 == 1, FALSE),
    
    funding_charitable_nonprofit =
      coalesce(facilityfunded___7 == 1, FALSE),
    
    funding_research_innovation =
      coalesce(facilityfunded___8 == 1, FALSE),
    
    funding_dont_know =
      coalesce(facilityfunded___10 == 1, FALSE),
    
    # New category from 4 selected Other responses
    funding_state_funded =
      record_id %in% c(
        68,# Texas Medicaid
        70,# State of CT
        22, # FQHC - Medicaid from the state
        53# City taxes / Medicaid / CHIP
      )
      )

## Q9 facility funding qc
analysis_data %>%
  summarise(
    Private_Health_Insurance =
      sum(funding_private_insurance, na.rm = TRUE),
    
    Public_US_Government =
      sum(funding_public, na.rm = TRUE),
    
    Out_of_pocket =
      sum(funding_out_of_pocket, na.rm = TRUE),
    
    Charitable_Nonprofit =
      sum(funding_charitable_nonprofit, na.rm = TRUE),
    
    TRICARE =
      sum(funding_tricare, na.rm = TRUE),
    
    Research_Innovation =
      sum(funding_research_innovation, na.rm = TRUE),
    
    Dont_know =
      sum(funding_dont_know, na.rm = TRUE),
    
    VHA =
      sum(funding_vha, na.rm = TRUE),
    
    IHS =
      sum(funding_ihs, na.rm = TRUE),
    
    State_funded =
      sum(funding_state_funded, na.rm = TRUE)
  )

# Q9分母 122
analysis_data %>%
  summarise(
    Q9_denominator = sum(
      funding_public |
        funding_private_insurance |
        funding_out_of_pocket |
        funding_vha |
        funding_tricare |
        funding_ihs |
        funding_charitable_nonprofit |
        funding_research_innovation |
        funding_dont_know,
      na.rm = TRUE
    )
  )

