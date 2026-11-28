# ------------------------------------------------------------
# 1. AI usefulness model
# ------------------------------------------------------------

# Research question:
# Is perceived usefulness of AI-assisted obstetric ultrasound associated with
# AI-related fears, ultrasound expertise, frequency of ultrasound use,
# rural practice, and selected respondent characteristics?
library(ordinal)
# ------------------------------------------------------------
# 1.1 建立统一的 complete-case 建模数据集
# ------------------------------------------------------------

# 为了保证后续 AIC / likelihood-ratio test 可以直接比较，
# 所有候选模型都使用同一批 complete cases。
ai_model_data <- clean_data %>%
  select(
    ai_usefulness_ord,
    ai_fears_bin,
    expertise_3,
    use_frequency_2,
    rural,
    trained_others,
    sex_clean,
    age_clean
  ) %>%
  filter(complete.cases(.))

# 检查最终样本量和变量分布
nrow(ai_model_data)
summary(ai_model_data)


# ------------------------------------------------------------
# 1.2 初步查看 AI fears × AI usefulness 分布
# ------------------------------------------------------------

# 用于观察两组在 usefulness 各等级上的分布，
# 并检查是否存在特别稀疏的 cell。
table(
  ai_model_data$ai_fears_bin,
  ai_model_data$ai_usefulness_ord
)


# ------------------------------------------------------------
# 1.3 Primary adjusted model
# ------------------------------------------------------------

# 理论驱动的主模型：
# AI usefulness ~ AI fears + expertise + use frequency + rural
model_ai <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    rural,
  data = ai_model_data,
  link = "logit"
)

summary(model_ai)


# ------------------------------------------------------------
# 1.4 检查 proportional odds assumption
# ------------------------------------------------------------

# p > 0.05 表示没有明显证据违反 proportional odds assumption。
nominal_test(model_ai)


# ------------------------------------------------------------
# 1.5 提取主模型 OR + 95% CI + p-value
# ------------------------------------------------------------

coef_table <- coef(summary(model_ai))

results_ai <- data.frame(
  Variable = rownames(coef_table),
  Estimate = coef_table[, "Estimate"],
  SE = coef_table[, "Std. Error"],
  p_value = coef_table[, "Pr(>|z|)"]
) %>%
  filter(!grepl("\\|", Variable)) %>%
  mutate(
    OR = exp(Estimate),
    CI_low = exp(Estimate - 1.96 * SE),
    CI_high = exp(Estimate + 1.96 * SE)
  )

results_ai


# ------------------------------------------------------------
# 1.6 Exploratory extension: trained_others
# ------------------------------------------------------------

# 检查 trained_others 是否在主模型基础上提供额外解释信息。
model_ai_train <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others,
  data = ai_model_data,
  link = "logit"
)

summary(model_ai_train)

AIC(
  model_ai,
  model_ai_train
)

anova(
  model_ai,
  model_ai_train
)


# ------------------------------------------------------------
# 1.7 Reduced-model analyses
# 分别检查 expertise、use frequency 和 rural 的增量贡献
# ------------------------------------------------------------

# 去掉 expertise
model_ai_noexp <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    use_frequency_2 +
    rural,
  data = ai_model_data,
  link = "logit"
)

# 去掉 use frequency
model_ai_nofreq <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    rural,
  data = ai_model_data,
  link = "logit"
)

# 去掉 rural
model_ai_norural <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2,
  data = ai_model_data,
  link = "logit"
)

# 一次性比较 AIC
AIC(
  model_ai,
  model_ai_noexp,
  model_ai_nofreq,
  model_ai_norural,
  model_ai_train
)

# expertise 的整体贡献
anova(
  model_ai_noexp,
  model_ai
)

# use frequency 的整体贡献
anova(
  model_ai_nofreq,
  model_ai
)

# rural 的整体贡献
anova(
  model_ai_norural,
  model_ai
)


# ------------------------------------------------------------
# 1.8 Core reduced model
# AI usefulness ~ AI fears + expertise
# ------------------------------------------------------------

# 前面的结果用于判断：
# use frequency 和 rural 是否可以同时从模型中移除。
model_ai_core <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3,
  data = ai_model_data,
  link = "logit"
)

AIC(
  model_ai,
  model_ai_core
)

anova(
  model_ai_core,
  model_ai
)


# ------------------------------------------------------------
# 1.9 Fear-only model
# AI usefulness ~ AI fears
# ------------------------------------------------------------

# 检查 expertise 在 AI fears 已经进入模型后，
# 是否还能提供显著的额外解释信息。
model_ai_fearonly <- clm(
  ai_usefulness_ord ~
    ai_fears_bin,
  data = ai_model_data,
  link = "logit"
)

AIC(
  model_ai_fearonly,
  model_ai_core
)

anova(
  model_ai_fearonly,
  model_ai_core
)


# ------------------------------------------------------------
# 1.10 Demographic sensitivity analysis:
# add sex + age
# ------------------------------------------------------------

# 检查 sex 和 age 是否在原 adjusted model 基础上
# 提供额外解释信息。
model_ai_demo <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    rural +
    sex_clean +
    age_clean,
  data = ai_model_data,
  link = "logit"
)

summary(model_ai_demo)

# sex + age 联合加入后是否改善模型
AIC(
  model_ai,
  model_ai_demo
)

anova(
  model_ai,
  model_ai_demo
)


# ------------------------------------------------------------
# 1.11 单独检查 age 的贡献
# ------------------------------------------------------------

model_ai_age <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    rural +
    age_clean,
  data = ai_model_data,
  link = "logit"
)

summary(model_ai_age)

# 比较：
# 原模型
# 原模型 + age
# 原模型 + age + sex
AIC(
  model_ai,
  model_ai_age,
  model_ai_demo
)

# age 是否改善原模型
anova(
  model_ai,
  model_ai_age
)

# 在 age 已经进入模型后，sex 是否还有贡献
anova(
  model_ai_age,
  model_ai_demo
)

### There was no evidence of problematic multicollinearity among the predictors.
vif_model_ai <- lm(
  as.numeric(ai_usefulness_ord) ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    rural +
    age_clean,
  data = ai_model_data
)

car::vif(vif_model_ai)

# ------------------------------------------------------------
# Final-model contribution checks
# Base = fear + expertise + frequency + rural + age
# ------------------------------------------------------------

# 去掉 expertise
model_ai_age_noexp <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    use_frequency_2 +
    rural +
    age_clean,
  data = ai_model_data,
  link = "logit"
)

# 去掉 use frequency
model_ai_age_nofreq <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    rural +
    age_clean,
  data = ai_model_data,
  link = "logit"
)

# 去掉 rural
model_ai_age_norural <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    use_frequency_2 +
    age_clean,
  data = ai_model_data,
  link = "logit"
)


# AIC comparison
AIC(
  model_ai_age,
  model_ai_age_noexp,
  model_ai_age_nofreq,
  model_ai_age_norural
)


# Likelihood-ratio tests

# expertise contribution after adjusting for age
anova(
  model_ai_age_noexp,
  model_ai_age
)

# use frequency contribution after adjusting for age
anova(
  model_ai_age_nofreq,
  model_ai_age
)

# rural contribution after adjusting for age
anova(
  model_ai_age_norural,
  model_ai_age
)

# ------------------------------------------------------------
# Final parsimonious model
# AI usefulness ~ AI fears + age
# ------------------------------------------------------------

model_ai_fear_age <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    age_clean,
  data = ai_model_data,
  link = "logit"
)


# ------------------------------------------------------------
# Compare fear + age with fear + expertise + age
# ------------------------------------------------------------

model_ai_fear_exp_age <- clm(
  ai_usefulness_ord ~
    ai_fears_bin +
    expertise_3 +
    age_clean,
  data = ai_model_data,
  link = "logit"
)

AIC(
  model_ai_fear_age,
  model_ai_fear_exp_age,
  model_ai_age
)

anova(
  model_ai_fear_age,
  model_ai_fear_exp_age
)

anova(
  model_ai_fear_exp_age,
  model_ai_age
)


# ------------------------------------------------------------
# Check association between age and self-rated expertise
# ------------------------------------------------------------

# 每个 expertise 组的年龄描述
ai_model_data %>%
  group_by(expertise_3) %>%
  summarise(
    n = n(),
    mean_age = mean(age_clean, na.rm = TRUE),
    sd_age = sd(age_clean, na.rm = TRUE),
    median_age = median(age_clean, na.rm = TRUE),
    IQR_age = IQR(age_clean, na.rm = TRUE)
  )
kruskal.test(
  age_clean ~ expertise_3,
  data = ai_model_data
)

library(FSA)

dunnTest(
  age_clean ~ expertise_3,
  data = ai_model_data,
  method = "holm"
)

nominal_test(model_ai_age)

