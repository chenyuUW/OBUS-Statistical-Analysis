# ------------------------------------------------------------
# Publication-style forest plots
# Final usefulness model + final fear model
# ------------------------------------------------------------

library(dplyr)
library(ggplot2)
library(forcats)
library(patchwork)

# ============================================================
# 1. Usefulness model
# ============================================================

coef_use <- coef(summary(model_ai_age))

forest_use <- data.frame(
  Variable = rownames(coef_use),
  Estimate = coef_use[, "Estimate"],
  SE = coef_use[, "Std. Error"],
  p_value = coef_use[, "Pr(>|z|)"]
) %>%
  filter(!grepl("\\|", Variable)) %>%
  mutate(
    # Age 按每10年计算，其他变量保持不变
    plot_scale = ifelse(Variable == "age_clean", 10, 1),
    
    OR = exp(Estimate * plot_scale),
    CI_low = exp((Estimate - 1.96 * SE) * plot_scale),
    CI_high = exp((Estimate + 1.96 * SE) * plot_scale),
    
    Label = case_when(
      Variable == "ai_fears_binYes" ~ "AI fears: Yes vs No",
      Variable == "expertise_3Somewhat experienced" ~
        "Expertise: Somewhat vs Low",
      Variable == "expertise_3Very experienced/Expert" ~
        "Expertise: Very/Expert vs Low",
      Variable == "use_frequency_2Daily" ~
        "Ultrasound use: Daily vs <Daily",
      Variable == "ruralYes" ~
        "Rural vs non-rural",
      Variable == "age_clean" ~
        "Age (per 10 years)",
      TRUE ~ Variable
    ),
    
    OR_text = sprintf(
      "%.2f (%.2f–%.2f)",
      OR, CI_low, CI_high
    ),
    
    p_text = case_when(
      p_value < 0.001 ~ "<0.001",
      TRUE ~ sprintf("%.3f", p_value)
    ),
    
    Sig = p_value < 0.05
  )


# ============================================================
# 2. Fear model
# ============================================================

coef_fear <- coef(summary(model_fear_final))

forest_fear <- data.frame(
  Variable = rownames(coef_fear),
  Estimate = coef_fear[, "Estimate"],
  SE = coef_fear[, "Std. Error"],
  p_value = coef_fear[, "Pr(>|z|)"]
) %>%
  filter(Variable != "(Intercept)") %>%
  mutate(
    OR = exp(Estimate),
    CI_low = exp(Estimate - 1.96 * SE),
    CI_high = exp(Estimate + 1.96 * SE),
    
    Label = case_when(
      Variable == "expertise_3Somewhat experienced" ~
        "Expertise: Somewhat vs Low",
      Variable == "expertise_3Very experienced/Expert" ~
        "Expertise: Very/Expert vs Low",
      Variable == "use_frequency_2Daily" ~
        "Ultrasound use: Daily vs <Daily",
      Variable == "ruralYes" ~
        "Rural vs non-rural",
      Variable == "trained_othersYes" ~
        "Trained others: Yes vs No",
      Variable == "sex_cleanMale" ~
        "Male vs Female",
      TRUE ~ Variable
    ),
    
    OR_text = sprintf(
      "%.2f (%.2f–%.2f)",
      OR, CI_low, CI_high
    ),
    
    p_text = case_when(
      p_value < 0.001 ~ "<0.001",
      TRUE ~ sprintf("%.3f", p_value)
    ),
    
    Sig = p_value < 0.05
  )


# ============================================================
# 3. Function for publication-style forest plot
# ============================================================

make_forest <- function(data, title_text) {
  
  # 留出右侧空间显示 OR 和 p
  x_max <- max(data$CI_high, na.rm = TRUE) * 4
  
  ggplot(
    data,
    aes(
      x = OR,
      y = fct_rev(Label)
    )
  ) +
    
    # OR = 1 reference line
    geom_vline(
      xintercept = 1,
      linetype = "dashed",
      linewidth = 0.6
    ) +
    
    # 95% CI
    geom_errorbar(
      aes(
        xmin = CI_low,
        xmax = CI_high
      ),
      orientation = "y",
      width = 0.18,
      linewidth = 0.7
    )  +
    
    # Point estimate
    geom_point(size = 3) +
    
    # aOR text
    geom_text(
      aes(
        x = x_max / 3.5,
        label = OR_text,
        fontface = ifelse(Sig, "bold", "plain")
      ),
      hjust = 0,
      size = 4.5
    ) +
    
    # p-value text
    geom_text(
      aes(
        x = x_max / 1.5,
        label = p_text,
        fontface = ifelse(Sig, "bold", "plain")
      ),
      hjust = 0,
      size = 4.5
    ) +
    
    scale_x_log10(
      limits = c(
        min(data$CI_low, na.rm = TRUE) / 1.5,
        x_max
      )
    ) +
    
    labs(
      title = title_text,
      x = "Adjusted Odds Ratio (log scale)",
      y = NULL
    ) +
    
    annotate(
      "text",
      x = x_max / 3.5,
      y = length(data$Label) + 0.7,
      label = "aOR (95% CI)",
      fontface = "bold",
      hjust = 0,
      size = 5
    ) +
    
    annotate(
      "text",
      x = x_max / 1.5,
      y = length(data$Label) + 0.7,
      label = "p value",
      fontface = "bold",
      hjust = 0,
      size = 5
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 16
      ),
      
      axis.text.y = element_text(
        size = 16
      ),
      
      axis.title.x = element_text(
        size = 16
      ),
      
      plot.margin = margin(
        10, 80, 10, 10
      )
    ) +
    
    coord_cartesian(
      clip = "off"
    )
}


# ============================================================
# 4. Generate plots
# ============================================================

plot_use <- make_forest(
  forest_use,
  "A. Perceived AI Usefulness"
)

plot_fear <- make_forest(
  forest_fear,
  "B. AI-Related Fears"
)

plot_use
plot_fear


