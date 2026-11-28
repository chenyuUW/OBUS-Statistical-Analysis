# ============================================================
# FIGURE 2
# Q15 current use and Q18 highest-priority use cases
#
# Design:
# - Two separate vertical bar charts
# - Each chart independently sorted high -> low
# - Same use case = same color in both charts
# - ONE shared legend
# - ONE shared caption
# ============================================================

# ============================================================
# 1. Denominators
# ============================================================

n_q15 <- answered_n(
  analysis_data,
  q15_vars_answered
)

n_q18 <- answered_n(
  analysis_data,
  q18_vars_answered
)

cat("Q15 N =", n_q15, "\n")
cat("Q18 N =", n_q18, "\n")


# ============================================================
# 2. Common use-case labels
# ============================================================

use_case_labels <- c(
  gestational_age      = "Gestational age",
  ectopic_pregnancy    = "Ectopic pregnancy",
  fetal_viability      = "Fetal viability",
  fetal_heart_rate     = "Fetal heart rate",
  fetal_presentation   = "Fetal presentation",
  multiple_gestation   = "Multiple gestation",
  biophysical_profile  = "Biophysical profile",
  vaginal_bleeding     = "Vaginal bleeding",
  pelvic_pain          = "Pelvic pain",
  cervical_length      = "Cervical length",
  pelvic_uterine_mass  = "Pelvic or uterine mass",
  molar_pregnancy      = "Molar pregnancy",
  placenta_previa      = "Placental anomaly",
  amniotic_fluid       = "Amniotic fluid",
  fetal_growth         = "Fetal growth",
  fetal_anomalies      = "Fetal anomalies",
  umbilical_doppler    = "Umbilical Doppler",
  mca_doppler          = "MCA Doppler",
  sex_determination    = "Sex determination",
  prom                 = "Premature rupture of membranes",
  placental_abruption  = "Placental abruption",
  retained_products    = "Retained placenta/products",
  procedures           = "Procedures"
)


# ============================================================
# 3. ONE common color map
# ============================================================

case_colors <- c(
  gestational_age      = "#B9B6D9",
  ectopic_pregnancy    = "#4C88B9",
  fetal_viability      = "#F3E58C",
  fetal_heart_rate     = "#7FCFC5",
  fetal_presentation   = "#75C9BD",
  multiple_gestation   = "#F2A45D",
  biophysical_profile  = "#F5C3D5",
  vaginal_bleeding     = "#A96F20",
  pelvic_pain          = "#8C8C8C",
  cervical_length      = "#9FC5D8",
  pelvic_uterine_mass  = "#C6B1D2",
  molar_pregnancy      = "#A9D777",
  placenta_previa      = "#B36B9E",
  amniotic_fluid       = "#E74C3C",
  fetal_growth         = "#F39C12",
  fetal_anomalies      = "#C44E9B",
  umbilical_doppler    = "#D9A600",
  mca_doppler          = "#A8CF5A",
  sex_determination    = "#E83E8C",
  prom                 = "#2A9D70",
  placental_abruption  = "#F07F78",
  retained_products    = "#E5B34B",
  procedures           = "#E67E22"
)


# ============================================================
# 4. Q15 — Current obstetric ultrasound uses
# ============================================================

q15_vars <- setdiff(
  q15_vars_answered,
  "indication_not_applicable"
)


q15_data <- tibble(
  variable = q15_vars
) %>%
  
  rowwise() %>%
  
  mutate(
    
    n = sum(
      analysis_data[[variable]] == TRUE,
      na.rm = TRUE
    ),
    
    percent = 100 * n / n_q15
  ) %>%
  
  ungroup() %>%
  
  mutate(
    
    use_case = str_remove(
      variable,
      "^indication_"
    ),
    
    label = unname(
      use_case_labels[use_case]
    )
  ) %>%
  
  arrange(
    desc(percent)
  )


# Lock LEFT -> RIGHT order
q15_plot_data <- q15_data %>%
  
  mutate(
    label = factor(
      label,
      levels = label
    )
  )


# ============================================================
# 5. Q18 — Highest-priority use cases
# ============================================================

q18_vars <- q18_vars_answered


q18_data <- tibble(
  variable = q18_vars
) %>%
  
  rowwise() %>%
  
  mutate(
    
    n = sum(
      analysis_data$priority_started == TRUE &
        analysis_data[[variable]] == TRUE,
      na.rm = TRUE
    ),
    
    percent = 100 * n / n_q18
  ) %>%
  
  ungroup() %>%
  
  mutate(
    
    use_case = str_remove(
      variable,
      "^priority_"
    ),
    
    label = unname(
      use_case_labels[use_case]
    )
  ) %>%
  
  arrange(
    desc(percent)
  )


# Lock LEFT -> RIGHT order
q18_plot_data <- q18_data %>%
  
  mutate(
    label = factor(
      label,
      levels = label
    )
  )

q15_plot_data <- q15_data %>%
  mutate(
    label = factor(label, levels = label),
    bar_label = sprintf("%d\n(%.1f%%)", n, percent)
  )

q18_plot_data <- q18_data %>%
  mutate(
    label = factor(label, levels = label),
    bar_label = sprintf("%d\n(%.1f%%)", n, percent)
  )
# ============================================================
# 6. Common legend order
#
# Use Q15 ranking for legend because Q15 contains
# fetal heart rate, which does not exist in Q18.
# ============================================================

common_legend_order <- q15_plot_data$use_case

common_legend_labels <- unname(
  use_case_labels[common_legend_order]
)


# ============================================================
# 7. Q15 plot
# ============================================================
p_q15 <- ggplot(
  q15_plot_data,
  aes(
    x = label,
    y = percent,
    fill = use_case
  )
) +
  
  geom_col(
    width = 0.60
  ) +
  
  #geom_text(
  # aes(
  # label = bar_label
  # ),
  #  angle = 0,
# vjust = -0.15,
  #  size = 3.8,
  #   lineheight = 0.9
  # ) +
  
  scale_fill_manual(
    values = case_colors,
    guide = "none"
  ) +
  
  scale_y_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 25),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))
  ) +
  
  labs(
    x = "Obstetric ultrasound uses",
    y = "Percentage"
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 13),
    axis.title.x = element_text(size = 13, margin = margin(t = 8)),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    legend.position = "none",
    
    plot.margin = margin(
      8, 5, 8, 5
    )
  )

# ============================================================
# 8. Q18 plot
# ============================================================

p_q18 <- ggplot(
  q18_plot_data,
  aes(
    x = label,
    y = percent,
    fill = use_case
  )
) +
  
  geom_col(
    width = 0.60
  ) +
  
  # geom_text(
  #aes(
      #   label = bar_label
  # ),
  # angle = 0,
  # vjust = -0.15,
  #  size = 3.8,
  #  lineheight = 0.9
  # ) +
  
  scale_fill_manual(
    values = case_colors,
    guide = "none"
  ) +
  
  scale_y_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 25),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))
  ) +
  
  labs(
    x = "Highest priorities for obstetric ultrasound use",
    y = "Percentage"
  ) +
  
  coord_cartesian(
    clip = "off"
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 13),
    axis.title.x = element_text(size = 13, margin = margin(t = 8)),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    
    legend.position = "none",
    
    plot.margin = margin(
      8, 5, 8, 5
    )
  )


# ============================================================
# 1. BOTH plots: turn OFF their own legends
# ============================================================

p_q15 <- p_q15 +
  theme(
    legend.position = "none"
  )

p_q18 <- p_q18 +
  theme(
    legend.position = "none"
  )


# ============================================================
# 2. Build ONE manual legend
# ============================================================

legend_data <- tibble(
  use_case = common_legend_order,
  label = common_legend_labels
) %>%
  mutate(
    y = rev(seq_len(n()))
  )


p_legend <- ggplot(
  legend_data,
  aes(y = y)
) +
  
  # Color squares
  geom_point(
    aes(
      x = 0,
      color = use_case
    ),
    shape = 15,
    size = 5.5
  ) +
  
  # Legend labels
  geom_text(
    aes(
      x = 0.32,
      label = label
    ),
    hjust = 0,
    size = 4.3
  ) +
  
  scale_color_manual(
    values = case_colors,
    guide = "none"
  ) +
  
  scale_x_continuous(
    limits = c(-0.15, 4.5),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    limits = c(
      0.3,
      nrow(legend_data) + 0.7
    ),
    expand = c(0, 0)
  ) +
  
  theme_void() +
  
  theme(
    plot.margin = margin(
      10,
      5,
      10,
      5
    )
  )


# ============================================================
# 3. Combine
#
# A = Q15
# B = Q18
# C = ONE manual legend
#
# A | C
# B | C
# ============================================================

figure2 <- (
  p_q15 +
    p_q18 +
    p_legend
) +
  
  plot_layout(
    
    design = "
    AC
    BC
    ",
    
    # Make plot area large,
    # legend area reasonably wide
    widths = c(
      5.4,
      1.55
    ),
    
    heights = c(
      1,
      1
    )
  ) +
  
  plot_annotation(
    
    caption = paste0(
      "Percentages are calculated separately within each question. ",
      "Respondents were asked to select a maximum of five ",
      "highest-priority use cases."
    )
  ) &
  
  theme(
    
    plot.caption = element_text(
      size = 10.5,
      hjust = 0.5,
      margin = margin(t = 8)
    )
  )


figure2


# ============================================================
# 7. Optional check:
# number of Q15 selections for record 120
# ============================================================

analysis_data %>%
  
  filter(
    record_id == 120
  ) %>%
  
  mutate(
    
    q15_n_selected = rowSums(
      
      across(
        starts_with("indication_"),
        ~ .x == TRUE
      ),
      
      na.rm = TRUE
    )
  ) %>%
  
  select(
    record_id,
    ultrasound_access,
    ultrasound_use_frequency,
    q15_n_selected
  )

