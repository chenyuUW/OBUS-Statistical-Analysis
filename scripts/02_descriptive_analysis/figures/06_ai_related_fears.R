#Q23
library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(scales)
library(patchwork)

# ============================================================
# Figure 5A
# Overall AI fears / reservations
# ============================================================

q23_overall <- analysis_data %>%
  filter(!is.na(ai_fears)) %>%
  count(ai_fears, name = "n") %>%
  mutate(
    percent = 100 * n / sum(n),
    label = sprintf("%d (%.1f%%)", n, percent),
    
    # Put Yes first
    ai_fears = factor(
      ai_fears,
      levels = c("Yes", "No")
    )
  )

p_q23a <- ggplot(
  q23_overall,
  aes(
    x = percent,
    y = "AI-related fears or reservations",
    fill = ai_fears
  )
) +
  
  # Reverse stacking so Yes appears on the LEFT
  geom_col(
    width = 0.55,
    position = position_stack(reverse = TRUE)
  ) +
  
  geom_text(
    aes(label = label),
    position = position_stack(
      vjust = 0.5,
      reverse = TRUE
    ),
    size = 4
  ) +
  
  # Explicit colors
  scale_fill_manual(
    values = c(
      "Yes" = "#F8766D",
      "No" = "#00BFC4"
    )
  ) +
  
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0)),
    
    # Move x-axis to the top
    position = "top"
  ) +
  
  labs(
    x = "Respondents (%)",
    y = NULL,
    fill = NULL,
    title = "A. Overall AI-related fears or reservations (N=120)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 12),
    plot.title = element_text(face = "bold")
  )


# ============================================================
# Figure 5B
# Specific AI fears among respondents answering Yes
# ============================================================

fear_data <- analysis_data %>%
  filter(
    if_any(
      all_of(q23b_vars),
      ~ coalesce(.x == TRUE, FALSE)
    )
  )

n_fear_yes <- nrow(fear_data)

fear_summary <- tibble(
  label = c(
    "Diagnostic accuracy and reliability",
    "Bias and equity",
    "Transparency and explainability",
    "Workflow and clinical autonomy",
    "Legal and liability concerns",
    "Data privacy and cybersecurity",
    "Regulatory approval and validation",
    "Ethical concerns and patient trust",
    "Cost and return on investment",
    "Misuse of AI",
    "Providers not understanding the technology",
    "Leadership or administrative support",
    "Job security",
    "Insurance reimbursement"
  ),
  
  n = c(
    sum(fear_data$fear_diagnostic_accuracy, na.rm = TRUE),
    sum(fear_data$fear_bias_equity, na.rm = TRUE),
    sum(fear_data$fear_transparency, na.rm = TRUE),
    sum(fear_data$fear_workflow_autonomy, na.rm = TRUE),
    sum(fear_data$fear_legal_liability, na.rm = TRUE),
    sum(fear_data$fear_data_privacy, na.rm = TRUE),
    sum(fear_data$fear_regulatory_validation, na.rm = TRUE),
    sum(fear_data$fear_ethics_patient_trust, na.rm = TRUE),
    sum(fear_data$fear_cost_roi, na.rm = TRUE),
    sum(fear_data$fear_misuse, na.rm = TRUE),
    sum(fear_data$fear_provider_understanding, na.rm = TRUE),
    sum(fear_data$fear_leadership_support, na.rm = TRUE),
    sum(fear_data$fear_job_security, na.rm = TRUE),
    sum(fear_data$fear_insurance_reimbursement, na.rm = TRUE)
  )
) %>%
  
  mutate(
    percent = 100 * n / n_fear_yes,
    label_text = sprintf("%d (%.1f%%)", n, percent)
  ) %>%
  
  arrange(percent) %>%
  
  mutate(
    label = factor(
      label,
      levels = label
    )
  )


p_q23b <- ggplot(
  fear_summary,
  aes(
    x = percent,
    y = label
  )
) +
  
  # Same color as "Yes" in Figure 5A
  geom_segment(
    aes(
      x = 0,
      xend = percent,
      y = label,
      yend = label
    ),
    linewidth = 0.7,
    color = "#F8766D"
  ) +
  
  geom_point(
    size = 3
  ) +
  
  geom_text(
    aes(label = label_text),
    hjust = -0.15,
    size = 4
  ) +
  
  scale_x_continuous(
    limits = c(
      0,
      max(fear_summary$percent) * 1.18
    ),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0)),
    
    # Move x-axis to the top
    position = "top"
  ) +
  
  labs(
    x = "Respondents with AI-related fears (%)",
    y = NULL,
    title = "B. Specific AI-related fears and reservations (N=120)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 12)
  )

fear_summary <- fear_summary %>%
  arrange(percent) %>%
  mutate(
    y_pos = seq(1, by = 1.25, length.out = n())
  )

p_q23b <- ggplot(
  fear_summary,
  aes(
    x = percent,
    y = y_pos
  )
) +
  geom_segment(
    aes(
      x = 0,
      xend = percent,
      y = y_pos,
      yend = y_pos
    ),
    linewidth = 0.7,
    color = "#F8766D"
  ) +
  geom_point(
    size = 3
  ) +
  geom_text(
    aes(label = label_text),
    hjust = -0.15,
    size = 4
  ) +
  scale_y_continuous(
    breaks = fear_summary$y_pos,
    labels = fear_summary$label
  ) +
  scale_x_continuous(
    limits = c(
      0,
      max(fear_summary$percent) * 1.18
    ),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0)),
    position = "top"
  ) +
  labs(
    x = "Respondents with AI-related fears (%)",
    y = NULL,
    title = "B. Specific AI-related fears and reservations (N=86)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 12)
  )
# ============================================================
# Combine Figure 5A and Figure 5B
# ============================================================

figure5 <- p_q23a / p_q23b +
  
  plot_layout(
    heights = c(1, 5.5)
  ) +
  
  plot_annotation(
    title =
      "Fears and reservations regarding AI-assisted obstetric ultrasound"
  )


figure5

