#Q19-Q22  
# ============================================================
# Q19-Q22: 100% stacked Likert-style plot
# CLEANED variables only
#
# Display order:
# Most positive -> Positive -> Neutral -> Negative -> Most negative
#
# Color order:
# Dark red -> Light red -> Yellow -> Light blue -> Dark blue
#
# X-axis is displayed at the top
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(scales)


# ============================================================
# 1. Convert Q19-Q22 into long format
# ============================================================

q19_22_long <- bind_rows(
  
  analysis_data %>%
    transmute(
      record_id,
      question = "Q19. Importance of ultrasound access",
      response = ultrasound_access_importance
    ),
  
  analysis_data %>%
    transmute(
      record_id,
      question = "Q20. Improves quality of care",
      response = ultrasound_quality_of_care
    ),
  
  analysis_data %>%
    transmute(
      record_id,
      question = "Q21. Improves patient outcomes",
      response = ultrasound_patient_outcomes
    ),
  
  analysis_data %>%
    transmute(
      record_id,
      question = "Q22. AI-assisted ultrasound usefulness",
      response = ai_usefulness
    )
)


# ============================================================
# 2. Convert original response categories into a common
#    1-5 response scale
#
# 1 = Most negative
# 2 = Negative
# 3 = Neutral
# 4 = Positive
# 5 = Most positive
# ============================================================

q19_22_long <- q19_22_long %>%
  mutate(
    response_level = case_when(
      
      # Q19
      response == "Very unimportant" ~ "1",
      response == "Unimportant" ~ "2",
      response == "Neither important nor unimportant" ~ "3",
      response == "Important" ~ "4",
      response == "Very important" ~ "5",
      
      # Q20/Q21
      response == "Strongly disagree" ~ "1",
      response == "Disagree" ~ "2",
      response == "Neither agree nor disagree" ~ "3",
      response == "Agree" ~ "4",
      response == "Strongly agree" ~ "5",
      
      # Q22
      response == "Never" ~ "1",
      response == "Infrequently" ~ "2",
      response == "Sometimes" ~ "3",
      response == "Frequently" ~ "4",
      response == "Always" ~ "5",
      
      TRUE ~ NA_character_
    )
  )


# ============================================================
# 3. Calculate n and percentage for each response level
# ============================================================

q19_22_plot_data <- q19_22_long %>%
  
  filter(
    !is.na(response_level)
  ) %>%
  
  mutate(
    response_level = factor(
      response_level,
      levels = c("1", "2", "3", "4", "5")
    )
  ) %>%
  
  count(
    question,
    response_level,
    name = "n"
  ) %>%
  
  group_by(question) %>%
  
  complete(
    response_level = factor(
      c("1", "2", "3", "4", "5"),
      levels = c("1", "2", "3", "4", "5")
    ),
    fill = list(
      n = 0
    )
  ) %>%
  
  mutate(
    
    # Number of respondents answering each question
    N = sum(n),
    
    # Percentage within each question
    percent = 100 * n / N,
    
    # Show labels only when the segment is >= 4%
    label = ifelse(
      percent >= 4,
      sprintf("%.1f%%", percent),
      ""
    )
  ) %>%
  
  ungroup()


# ============================================================
# 4. Set question order and response display order
# ============================================================

q19_22_plot_data <- q19_22_plot_data %>%
  mutate(
    
    # Question order
    question = factor(
      question,
      levels = c(
        "Q19. Importance of ultrasound access",
        "Q20. Improves quality of care",
        "Q21. Improves patient outcomes",
        "Q22. AI-assisted ultrasound usefulness"
      )
    ),
    # Remove "Q19.", "Q20.", etc. for y-axis labels
    question_label = str_remove(
      as.character(question),
      "^Q\\d+\\.\\s*"
    ),
    # Legend/display order
    # Most positive -> Most negative
    response_level = factor(
      response_level,
      levels = c(
        "5",
        "4",
        "3",
        "2",
        "1"
      )
    )
  )


