# ============================================================
# Q19-Q22: Four panels, each with its OWN response labels
# Replace the old "Faceted horizontal bar charts" section.
# Prerequisite: q19_22_plot_data has already been created.
# ============================================================

# Response names are passed in ascending score order (1 -> 5).
make_question_plot <- function(question_title, response_names) {
  
  # Remove sample size from title
  question_name <- sub(" \\(N=[0-9]+\\)$", "", question_title)
  
  # Select corresponding question
  plot_data <- q19_22_plot_data[
    q19_22_plot_data$question_label == question_name,
  ]
  
  response_code <- as.character(plot_data$response_level)
  
  plot_data$response_text <- factor(
    response_code,
    levels = c("1", "2", "3", "4", "5"),
    labels = response_names
  )
  
  plot_data$percent_label <- sprintf("%.1f%%", plot_data$percent)
  
  ggplot(
    plot_data,
    aes(x = percent, y = response_text, fill = response_level)
  ) +
    geom_col(width = 0.62) +
    geom_text(
      aes(label = percent_label),
      hjust = -0.15,
      size = 3.8,
      color = "black"
    ) +
    scale_fill_manual(
      values = c(
        "5" = "#B2182B",
        "4" = "#EF8A62",
        "3" = "#FEE08B",
        "2" = "#91BFDB",
        "1" = "#2166AC"
      ),
      guide = "none"
    ) +
    scale_x_continuous(
      limits = c(0, 110),
      breaks = seq(0, 100, 20),
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0, 0)),
      position = "top"
    ) +
    labs(
      title = question_title,
      x = "Respondents (%)",
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      axis.text.y = element_text(size = 14),
      axis.text.x.top = element_text(size = 10),
      axis.title.x.top = element_text(size = 11),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(10, 25, 10, 10)
    )
}

# Q19: Importance
p_q19 <- make_question_plot(
  "Importance of ultrasound access (N=120)",
  c(
    "Very unimportant",
    "Unimportant",
    "Neither important\nnor unimportant",
    "Important",
    "Very important"
  )
)

# Q20: Agreement
p_q20 <- make_question_plot(
  "Improves quality of care (N=119)",
  c(
    "Strongly disagree",
    "Disagree",
    "Neither agree\nnor disagree",
    "Agree",
    "Strongly agree"
  )
)

# Q21: Agreement
p_q21 <- make_question_plot(
  "Improves patient outcomes (N=119)",
  c(
    "Strongly disagree",
    "Disagree",
    "Neither agree\nnor disagree",
    "Agree",
    "Strongly agree"
  )
)

# Q22: Frequency
p_q22 <- make_question_plot(
  "AI-assisted ultrasound usefulness (N=117)",
  c(
    "Never",
    "Infrequently",
    "Sometimes",
    "Frequently",
    "Always"
  )
)

# Keep original 2 x 2 layout, with independently labeled Y axes.
p_q19_22_facet <- (
  (p_q19 | p_q20) / (p_q21 | p_q22)
) +
  plot_annotation(
    title = "Perceptions of obstetric ultrasound and AI-assisted obstetric ultrasound",
    caption = "Q19 N=120; Q20 N=119; Q21 N=119; Q22 N=117.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 15),
      plot.caption = element_text(size = 10, hjust = 0)
    )
  )

p_q19_22_facet

