# ============================================================
# TABLE 1. RESPONDENT CHARACTERISTICS
# Latest cleaned dataset
#
# Includes:
# Q1 = Age
# Q2 = Sex
# Q4 = Highest education/training
#
# ============================================================




# ============================================================
# 2. Helper function for missing record IDs
# ============================================================

collapse_ids <- function(x) {
  
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return("None")
  }
  
  paste(x, collapse = ", ")
}


# ============================================================
# 3. Q1 AGE
# ============================================================

# Use age_clean only

q1_answered <- analysis_data %>%
  filter(!is.na(age_clean))

q1_missing <- analysis_data %>%
  filter(is.na(age_clean))

n_q1_answered <- nrow(q1_answered)
n_q1_missing  <- nrow(q1_missing)

q1_missing_ids <- collapse_ids(
  q1_missing$record_id
)


# ------------------------------------------------------------
# Table section
# ------------------------------------------------------------

age_table <- tibble(
  
  Characteristic = c(
    paste0("Age (N = ", n_q1_answered, ")"),
    "Mean (standard deviation), minimum, maximum"
  ),
  
  `N (%) / Summary` = c(
    "",
    
    sprintf(
      "%.1f (%.1f), %.0f, %.0f",
      mean(q1_answered$age_clean),
      sd(q1_answered$age_clean),
      min(q1_answered$age_clean),
      max(q1_answered$age_clean)
    )
  )
)


# ============================================================
# 4. Q2 SEX
# ============================================================

# Use sex_clean only

q2_answered <- analysis_data %>%
  filter(!is.na(sex_clean))

q2_missing <- analysis_data %>%
  filter(is.na(sex_clean))

n_q2_answered <- nrow(q2_answered)
n_q2_missing  <- nrow(q2_missing)

q2_missing_ids <- collapse_ids(
  q2_missing$record_id
)


# ------------------------------------------------------------
# Table section
# ------------------------------------------------------------

sex_table <- q2_answered %>%
  count(
    sex_clean,
    name = "n"
  ) %>%
  
  mutate(
    percent = 100 * n / n_q2_answered,
    
    `N (%) / Summary` =
      sprintf("%d (%.1f)", n, percent)
  ) %>%
  
  transmute(
    Characteristic = sex_clean,
    `N (%) / Summary`
  )


sex_table <- bind_rows(
  
  tibble(
    Characteristic =
      paste0(
        "Sex (N = ",
        n_q2_answered,
        ")"
      ),
    
    `N (%) / Summary` = ""
  ),
  
  sex_table
)


# ============================================================
# 5. Q4 HIGHEST EDUCATION / TRAINING
# ============================================================

# Use education_clean only
# education_clean already includes Q5 backfilling

q4_answered <- analysis_data %>%
  filter(!is.na(education_clean))

q4_missing <- analysis_data %>%
  filter(is.na(education_clean))

n_q4_answered <- nrow(q4_answered)
n_q4_missing  <- nrow(q4_missing)

q4_missing_ids <- collapse_ids(
  q4_missing$record_id
)


# ------------------------------------------------------------
# Count how many education values were inferred from Q5
# ------------------------------------------------------------

n_q4_inferred <- analysis_data %>%
  filter(
    education_source ==
      "Inferred from Q5 role"
  ) %>%
  nrow()


q4_inferred_ids <- analysis_data %>%
  filter(
    education_source ==
      "Inferred from Q5 role"
  ) %>%
  pull(record_id) %>%
  collapse_ids()


# ------------------------------------------------------------
# Table section
# ------------------------------------------------------------

education_table <- q4_answered %>%
  count(
    education_clean,
    name = "n"
  ) %>%
  
  mutate(
    percent =
      100 * n / n_q4_answered,
    
    `N (%) / Summary` =
      sprintf("%d (%.1f)", n, percent)

  ) %>%
  
  arrange(desc(n)) %>%
  
  transmute(
    Characteristic =
      education_clean,
    
    `N (%) / Summary`
  )


education_table <- bind_rows(
  
  tibble(
    Characteristic =
      paste0(
        "Highest education/training (N = ",
        n_q4_answered,
        ")"
      ),
    
    `N (%) / Summary` = ""
  ),
  
  education_table
)


# ============================================================
# 6. FINAL TABLE 1
# ============================================================

table1 <- bind_rows(
  age_table,
  sex_table,
  education_table
)

table1


# ============================================================
# TABLE 1 COMPLETION / QC
# ============================================================

table1_completion <- tibble(
  
  Question = c(
    "Q1 Age",
    "Q2 Sex",
    "Q4 Highest education/training"
  ),
  
  Total_N = c(
    n_total,
    n_total,
    n_total
  ),
  
  Available_N = c(
    n_q1_answered,
    n_q2_answered,
    n_q4_answered
  ),
  
  Missing_N = c(
    n_q1_missing,
    n_q2_missing,
    n_q4_missing
  ),
  
  Missing_record_id = c(
    q1_missing_ids,
    q2_missing_ids,
    q4_missing_ids
  )
)

table1_completion

