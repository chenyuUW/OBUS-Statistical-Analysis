# ============================================================
# TABLE 3. OBSTETRIC ULTRASOUND TRAINING AND EXPERIENCE
#
# Includes:
# Q10 = Education/training in obstetric ultrasound
# Q11 = Involved in training others
# Q12 = Self-reported ultrasound expertise
# Q14 = Frequency of obstetric ultrasound use
#
# IMPORTANT:
# All analyses use CLEANED variables only.
# ============================================================

# ============================================================
# 2. Helper function for categorical variables
# ============================================================

summarize_category <- function(
    data,
    variable,
    section_title,
    category_order = NULL
) {
  
  temp <- data %>%
    filter(
      !is.na(.data[[variable]])
    )
  
  n_answered <- nrow(temp)
  
  
  temp <- temp %>%
    count(
      .data[[variable]],
      name = "n"
    ) %>%
    
    mutate(
      percent = 100 * n / n_answered,
      
      `N (%) / Summary` =
        sprintf(
          "%d (%.1f)",
          n,
          percent
        )
    )
  
  
  # Apply desired category order if supplied
  if (!is.null(category_order)) {
    
    temp <- temp %>%
      mutate(
        category = factor(
          .data[[variable]],
          levels = category_order
        )
      ) %>%
      arrange(category)
    
  } else {
    
    temp <- temp %>%
      mutate(
        category = .data[[variable]]
      )
  }
  
  
  temp <- temp %>%
    transmute(
      Characteristic = as.character(category),
      `N (%) / Summary`
    )
  
  
  bind_rows(
    
    tibble(
      Characteristic =
        paste0(
          section_title,
          " (N = ",
          n_answered,
          ")"
        ),
      
      `N (%) / Summary` = ""
    ),
    
    temp
  )
}


# ============================================================
# 3. Q10 — ULTRASOUND TRAINING
# ============================================================

training_table <- summarize_category(
  
  data = analysis_data,
  
  variable =
    "ultrasound_training",
  
  section_title =
    "Received obstetric ultrasound education/training",
  
  category_order = c(
    "Yes",
    "No"
  )
)


# ============================================================
# 4. Q11 — TRAINED OTHERS
# ============================================================

trained_others_table <- summarize_category(
  
  data = analysis_data,
  
  variable =
    "trained_others",
  
  section_title =
    "Involved in training others in obstetric ultrasound",
  
  category_order = c(
    "Yes",
    "No"
  )
)


# ============================================================
# 5. Q12 — ULTRASOUND EXPERTISE
# ============================================================

expertise_table <- summarize_category(
  
  data = analysis_data,
  
  variable =
    "ultrasound_expertise",
  
  section_title =
    "Obstetric ultrasound expertise",
  
  category_order = c(
    "No experience",
    "Inexperienced/Novice",
    "Somewhat inexperienced",
    "Somewhat experienced",
    "Very experienced/Expert"
  )
)


# ============================================================
# 6. Q14 — ULTRASOUND USE FREQUENCY
# ============================================================

frequency_table <- summarize_category(
  
  data = analysis_data,
  
  variable =
    "ultrasound_use_frequency",
  
  section_title =
    "Frequency of obstetric ultrasound use",
  
  category_order = c(
    "Daily",
    "Weekly",
    "Monthly",
    "Every few months",
    "Rarely",
    "Never",
    "Not applicable"
  )
)


# ============================================================
# 7. FINAL TABLE 3
# ============================================================

table3 <- bind_rows(
  training_table,
  trained_others_table,
  expertise_table,
  frequency_table
)


# View final table
table3

