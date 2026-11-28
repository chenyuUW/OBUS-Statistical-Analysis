# ------------------------------------------------------------
# Bootstrap stability analysis for final fear model
# Final model:
# AI fears ~ expertise + use frequency + rural + trained_others + sex
# ------------------------------------------------------------

library(boot)
library(dplyr)

# Final fear model
model_fear_final <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_final)


# ------------------------------------------------------------
# Bootstrap function
# ------------------------------------------------------------

boot_fear_final_function <- function(data, indices) {
  
  d <- data[indices, ]
  
  fit <- glm(
    ai_fears_bin ~
      expertise_3 +
      use_frequency_2 +
      rural +
      trained_others +
      sex_clean,
    data = d,
    family = binomial(link = "logit")
  )
  
  coef(fit)
}


# ------------------------------------------------------------
# Run stratified bootstrap
# ------------------------------------------------------------

set.seed(2026)

boot_fear_final <- boot(
  data = fear_model_data,
  statistic = boot_fear_final_function,
  R = 2000,
  strata = fear_model_data$ai_fears_bin
)

boot_fear_final

# ------------------------------------------------------------
# Bootstrap OR + 95% CI
# ------------------------------------------------------------

colnames(boot_fear_final$t) <- names(coef(model_fear_final))

boot_coef_final <- as.data.frame(
  boot_fear_final$t[, -1, drop = FALSE]
)

bootstrap_final_results <- data.frame(
  Variable = colnames(boot_coef_final),
  
  Original_beta = coef(model_fear_final)[-1],
  
  Bootstrap_median_beta = apply(
    boot_coef_final,
    2,
    median,
    na.rm = TRUE
  ),
  
  Bootstrap_CI_low_beta = apply(
    boot_coef_final,
    2,
    quantile,
    probs = 0.025,
    na.rm = TRUE
  ),
  
  Bootstrap_CI_high_beta = apply(
    boot_coef_final,
    2,
    quantile,
    probs = 0.975,
    na.rm = TRUE
  )
) %>%
  mutate(
    Original_OR = exp(Original_beta),
    Bootstrap_median_OR = exp(Bootstrap_median_beta),
    Bootstrap_CI_low_OR = exp(Bootstrap_CI_low_beta),
    Bootstrap_CI_high_OR = exp(Bootstrap_CI_high_beta)
  )

bootstrap_final_results


