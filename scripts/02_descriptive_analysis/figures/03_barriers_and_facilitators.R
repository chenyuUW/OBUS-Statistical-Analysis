# ============================================================
# FIGURE 3A / 3B
# Q16 Barriers and Q17 Facilitators
# Horizontal bar charts
# ============================================================

# ============================================================
# 1. Q16 — Barriers
# ============================================================

n_barrier <- answered_n(
  analysis_data,
  q16_vars
)

barrier_data <- tibble(
  label = c(
    "Geographic and facility access barriers",
    "Insurance, cost, and financial barriers",
    "Workforce and training constraints",
    "Health system and operational barriers",
    "Sociodemographic and equity issues",
    "Regulatory and policy constraints",
    "Malpractice coverage",
    "There are no barriers"
  ),
  
  n = c(
    sum(analysis_data$barrier_geographic_access, na.rm = TRUE),
    sum(analysis_data$barrier_insurance_financial, na.rm = TRUE),
    sum(analysis_data$barrier_workforce_training, na.rm = TRUE),
    sum(analysis_data$barrier_health_system, na.rm = TRUE),
    sum(analysis_data$barrier_sociodemographic_equity, na.rm = TRUE),
    sum(analysis_data$barrier_regulatory_policy, na.rm = TRUE),
    sum(analysis_data$barrier_malpractice, na.rm = TRUE),
    sum(analysis_data$barrier_no_barriers, na.rm = TRUE)
  )
) %>%
  mutate(
    percent = 100 * n / n_barrier
  )

# ------------------------------------------------------------
# Sort main categories by prevalence;
# keep "There are no barriers" at the bottom
# ------------------------------------------------------------

barrier_plot_data <- bind_rows(
  barrier_data %>%
    filter(label != "There are no barriers") %>%
    arrange(desc(percent)),
  
  barrier_data %>%
    filter(label == "There are no barriers")
) %>%
  mutate(
    label_wrap = str_wrap(label, width = 42),
    label_wrap = factor(
      label_wrap,
      levels = rev(label_wrap)
    )
  )


# ------------------------------------------------------------
# Plot Q16
# ------------------------------------------------------------

p_barrier <- ggplot(
  barrier_plot_data,
  aes(
    x = percent,
    y = label_wrap
  )
) +
  
  geom_col(
    width = 0.5,
    fill = "#3182bd"
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "%d (%.1f%%)",
        n,
        percent
      )
    ),
    hjust = -0.08,
    size = 3.8
  ) +
  
  scale_x_continuous(
    limits = c(
      0,
      max(barrier_plot_data$percent) + 10
    ),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0)),
    position = "top"
  ) +
  
  labs(
    title = paste0(
      "Barriers to obstetric ultrasound use (N = ",
      n_barrier,
      ")"
    ),
    x = "Respondents (%)",
    y = NULL
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    plot.title = element_text(
      face = "bold"
    ),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(
      size = 11
    )
  )


p_barrier


# ============================================================
# 2. Q17 — Facilitators
# ============================================================

n_facilitator <- answered_n(
  analysis_data,
  q17_vars
)

facilitator_data <- tibble(
  label = c(
    "Clinical standards and professional guidelines",
    "Insurance coverage and reimbursement structures",
    "Technology availability and infrastructure",
    "Workforce capacity and training",
    "Health system organization and referral networks",
    "Patient demand and cultural expectations",
    "Regulatory and safety environment",
    "There are no facilitators"
  ),
  
  n = c(
    sum(analysis_data$facilitator_clinical_guidelines, na.rm = TRUE),
    sum(analysis_data$facilitator_insurance_reimbursement, na.rm = TRUE),
    sum(analysis_data$facilitator_technology_infrastructure, na.rm = TRUE),
    sum(analysis_data$facilitator_workforce_training, na.rm = TRUE),
    sum(analysis_data$facilitator_health_system, na.rm = TRUE),
    sum(analysis_data$facilitator_patient_demand, na.rm = TRUE),
    sum(analysis_data$facilitator_regulatory_safety, na.rm = TRUE),
    sum(analysis_data$facilitator_no_facilitators, na.rm = TRUE)
  )
) %>%
  mutate(
    percent = 100 * n / n_facilitator
  )


# ------------------------------------------------------------
# Sort main categories by prevalence;
# keep "There are no facilitators" at the bottom
# ------------------------------------------------------------

facilitator_plot_data <- bind_rows(
  facilitator_data %>%
    filter(label != "There are no facilitators") %>%
    arrange(desc(percent)),
  
  facilitator_data %>%
    filter(label == "There are no facilitators")
) %>%
  mutate(
    label_wrap = str_wrap(label, width = 42),
    label_wrap = factor(
      label_wrap,
      levels = rev(label_wrap)
    )
  )


# ------------------------------------------------------------
# Plot Q17
# ------------------------------------------------------------

p_facilitator <- ggplot(
  facilitator_plot_data,
  aes(
    x = percent,
    y = label_wrap
  )
) +
  
  geom_col(
    width = 0.5,
    fill = "#3182bd"
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "%d (%.1f%%)",
        n,
        percent
      )
    ),
    hjust = -0.08,
    size = 3.8
  ) +
  
  scale_x_continuous(
    limits = c(
      0,
      max(facilitator_plot_data$percent) + 10
    ),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0)),
    position = "top"
  ) +
  
  labs(
    title = paste0(
      "Facilitators of obstetric ultrasound use (N = ",
      n_facilitator,
      ")"
    ),
    x = "Respondents (%)",
    y = NULL
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    plot.title = element_text(
      face = "bold"
    ),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(
      size = 11
    )
  )


p_facilitator



