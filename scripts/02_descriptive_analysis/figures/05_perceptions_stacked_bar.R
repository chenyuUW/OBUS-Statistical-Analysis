# ============================================================
# 5. Plot
# ============================================================

p_q19_22 <- ggplot(
  q19_22_plot_data,
  aes(
    x = percent,
    y = question_label,
    fill = response_level
  )
) +
  
  # ----------------------------------------------------------
# 100% stacked bars
#
# reverse = TRUE is necessary because ggplot stacks
# factor levels in reverse order by default.
#
# This makes the bars run:
# Most positive -> Most negative
# ----------------------------------------------------------

geom_col(
  width = 0.7,
  position = position_stack(
    reverse = TRUE
  )
) +
  
  
  # ----------------------------------------------------------
# Percentage labels inside bars
#
# reverse = TRUE must also be used here so labels remain
# aligned with the correct colored segments.
# ----------------------------------------------------------

geom_text(
  aes(
    label = label
  ),
  position = position_stack(
    vjust = 0.5,
    reverse = TRUE
  ),
  size = 3
) +
  
  
  # ----------------------------------------------------------
# X-axis
# Move axis to the top
# ----------------------------------------------------------

scale_x_continuous(
  limits = c(
    0,
    100
  ),
  breaks = seq(
    0,
    100,
    20
  ),
  labels = function(x) {
    paste0(
      x,
      "%"
    )
  },
  expand = expansion(
    mult = c(
      0,
      0
    )
  ),
  position = "top"
) +
  
  
  # ----------------------------------------------------------
# Manual color scale
#
# Most positive = dark red
# Positive      = light red
# Neutral       = yellow
# Negative      = light blue
# Most negative = dark blue
# ----------------------------------------------------------

scale_fill_manual(
  
  name = "Response level",
  
  values = c(
    "5" = "#C73A52",  # Most positive - slightly lighter red
    "4" = "#EF8A62",  # Positive
    "3" = "#FEE08B",  # Neutral
    "2" = "#91BFDB",  # Negative
    "1" = "#4A86C5"   # Most negative - slightly lighter blue
  ),
  
  breaks = c(
    "5",
    "4",
    "3",
    "2",
    "1"
  ),
  
  labels = c(
    "Most positive",
    "Positive",
    "Neutral",
    "Negative",
    "Most negative"
  )
) +
  
  
  # ==========================================================
# Titles and labels
# ==========================================================

labs(
  
  title =
    "Perceptions of obstetric ultrasound and AI-assisted obstetric ultrasound",
  
  x = "Respondents (%)",
  
  y = NULL,
  
  caption = paste0(
    "Q19: Very unimportant to Very important; ",
    "Q20–Q21: Strongly disagree to Strongly agree; ",
    "Q22: Never to Always. ",
    "Denominators: Q19 N=120; Q20 N=119; ",
    "Q21 N=119; Q22 N=117."
  )
) +
  
  
# ==========================================================
# Theme
# ==========================================================

theme_minimal(
  base_size = 11
) +
  
  theme(
    
    # Title
    plot.title = element_text(
      face = "bold"
    ),
    
    # Remove unnecessary grid lines
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Question labels
    axis.text.y = element_text(
      size = 9
    ),
    
    # X-axis title at top
    axis.title.x = element_text(
      margin = margin(
        b = 8
      )
    ),
    
    # Legend at top
    legend.position = "top",
    
    legend.title = element_text(
      face = "bold"
    ),
    # Add left/right margins around the whole figure
    plot.margin = margin(
      t = 10,
      r = 20,
      b = 10,
      l = 20
    )
  )


# ============================================================
# 6. Display figure
# ============================================================

p_q19_22




