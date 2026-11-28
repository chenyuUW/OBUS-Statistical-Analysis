# ============================================================
# Q19-Q22
# Likert matrix / heatmap-style figure
# ============================================================

matrix_data <- q19_22_plot_data %>%
  
  mutate(
    
    response_level = factor(
      as.character(response_level),
      levels = c("5", "4", "3", "2", "1"),
      labels = c(
        "Most positive",
        "Positive",
        "Neutral",
        "Negative",
        "Most negative"
      )
    ),
    
    question_label = factor(
      question_label,
      levels = rev(c(
        "Importance of ultrasound access",
        "Improves quality of care",
        "Improves patient outcomes",
        "AI-assisted ultrasound usefulness"
      ))
    ),
    
    percent_label = sprintf("%.1f%%", percent)
  )


p_q19_22_matrix <- ggplot(
  matrix_data,
  aes(
    x = response_level,
    y = question_label
  )
) +
  
  # ----------------------------------------------------------
# Light colored cells
# Same colors as before, just much less visually aggressive
# ----------------------------------------------------------

geom_tile(
  aes(fill = response_level),
  alpha = 0.18,
  color = "white",
  linewidth = 1.5,
  width = 0.96,
  height = 0.82
) +
  
  
  # ----------------------------------------------------------
# Percentage in every cell
# ----------------------------------------------------------

geom_text(
  aes(label = percent_label),
  size = 5,
  fontface = "bold",
  color = "black"
) +
  
  
  # ----------------------------------------------------------
# SAME palette
# ----------------------------------------------------------

scale_fill_manual(
  
  values = c(
    "Most positive" = "#B2182B",
    "Positive"      = "#EF8A62",
    "Neutral"       = "#FEE08B",
    "Negative"      = "#91BFDB",
    "Most negative" = "#2166AC"
  ),
  
  guide = "none"
) +
  
  
  # ----------------------------------------------------------
# Put response categories on TOP
# ----------------------------------------------------------

scale_x_discrete(
  position = "top"
) +
  
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  
  title =
    "Perceptions of obstetric ultrasound and AI-assisted obstetric ultrasound",
  
  x = NULL,
  y = NULL,
  
  caption =
    "Q19 N=120; Q20 N=119; Q21 N=119; Q22 N=117."
) +
  
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_minimal(
  base_size = 13
) +
  
  theme(
    
    plot.title = element_text(
      face = "bold",
      size = 15,
      margin = margin(b = 18)
    ),
    
    axis.text.x.top = element_text(
      size = 12,
      face = "bold",
      margin = margin(b = 8)
    ),
    
    axis.text.y = element_text(
      size = 12
    ),
    
    axis.ticks = element_blank(),
    
    panel.grid = element_blank(),
    
    plot.caption = element_text(
      size = 10,
      hjust = 0,
      margin = margin(t = 12)
    ),
    
    plot.margin = margin(
      t = 15,
      r = 25,
      b = 15,
      l = 20
    )
  )


p_q19_22_matrix

