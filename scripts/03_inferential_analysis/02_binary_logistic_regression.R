# ------------------------------------------------------------
# 2. AI-related fears model
# ------------------------------------------------------------

# Research question:
# Are AI-related fears associated with ultrasound expertise,
# frequency of ultrasound use, rural practice,
# and selected respondent characteristics?

library(dplyr)
library(car)

# ------------------------------------------------------------
# 2.1 Create complete-case dataset for the main fear models
# ------------------------------------------------------------

# 为了保证后续 AIC / likelihood-ratio test 可以直接比较，
# 主模型及其扩展模型使用同一批 complete cases。
#
# education_clean 暂时不纳入这里，因为 education 只用于 exploratory analysis；
# 如果它存在额外 missing values，会不必要地降低所有主模型的样本量。

fear_model_data <- clean_data %>%
  dplyr::select(
    ai_fears_bin,
    expertise_3,
    use_frequency_2,
    rural,
    trained_others,
    age_clean,
    sex_clean
  ) %>%
  dplyr::filter(complete.cases(.))


# 检查最终样本量
nrow(fear_model_data)

# Check distribution of the binary outcome
table(fear_model_data$ai_fears_bin)


# ------------------------------------------------------------
# 2.2 Recode categorical variables
# ------------------------------------------------------------

fear_model_data <- fear_model_data %>%
  mutate(
    ai_fears_bin = factor(
      ai_fears_bin,
      levels = c("No", "Yes")
    ),
    
    trained_others = factor(
      trained_others,
      levels = c("No", "Yes")
    ),
    
    sex_clean = factor(
      sex_clean
    )
  )


# ------------------------------------------------------------
# 2.3 Primary fear model
# ------------------------------------------------------------

# Outcome: AI fears (Yes vs No)
# Reference category for outcome: No
#
# Primary scientific model:
# AI fears ~ expertise + use frequency + rural

model_fear <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear)


# ------------------------------------------------------------
# 2.4 Extract OR + 95% CI + p-value for primary model
# ------------------------------------------------------------

coef_fear <- coef(summary(model_fear))

results_fear <- data.frame(
  Variable = rownames(coef_fear),
  Estimate = coef_fear[, "Estimate"],
  SE = coef_fear[, "Std. Error"],
  p_value = coef_fear[, "Pr(>|z|)"]
) %>%
  filter(Variable != "(Intercept)") %>%
  mutate(
    OR = exp(Estimate),
    CI_low = exp(Estimate - 1.96 * SE),
    CI_high = exp(Estimate + 1.96 * SE)
  )

results_fear


# ------------------------------------------------------------
# 2.5 Extended fear model including training experience
# ------------------------------------------------------------

# Scientific question:
# Does experience training others provide additional explanatory
# information beyond expertise, use frequency, and rural practice?
#
# Base:
# expertise + frequency + rural
#
# Extended:
# expertise + frequency + rural + trained_others

model_fear_train <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_train)


# Compare model fit:
# Does adding trained_others significantly improve the primary model?

AIC(
  model_fear,
  model_fear_train
)

anova(
  model_fear,
  model_fear_train,
  test = "LRT"
)


# ------------------------------------------------------------
# 2.6 Exploratory extension: education
# ------------------------------------------------------------

# Education is explored separately so that missing education data
# do not unnecessarily reduce the sample size of all primary models.

fear_model_data_edu <- clean_data %>%
  dplyr::select(
    ai_fears_bin,
    expertise_3,
    use_frequency_2,
    rural,
    trained_others,
    education_clean
  ) %>%
  dplyr::filter(complete.cases(.)) %>%
  mutate(
    ai_fears_bin = factor(
      ai_fears_bin,
      levels = c("No", "Yes")
    ),
    
    trained_others = factor(
      trained_others,
      levels = c("No", "Yes")
    ),
    
    education_clean = factor(
      education_clean
    )
  )


# Check distribution of education categories
table(fear_model_data_edu$education_clean)


# Set Obstetrician/Gynecologist as the reference education category

fear_model_data_edu$education_clean <- relevel(
  fear_model_data_edu$education_clean,
  ref = "Obstetrician/Gynecologist"
)


# IMPORTANT:
# For an AIC/LRT comparison involving education,
# both models must use the SAME education-complete dataset.

model_fear_train_edu_base <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others,
  data = fear_model_data_edu,
  family = binomial(link = "logit")
)


# AI fears ~ expertise + frequency + rural + trained + education

model_fear2 <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others +
    education_clean,
  data = fear_model_data_edu,
  family = binomial(link = "logit")
)

summary(model_fear2)


# Does education improve the model after trained_others
# and the main predictors are already included?

AIC(
  model_fear_train_edu_base,
  model_fear2
)

anova(
  model_fear_train_edu_base,
  model_fear2,
  test = "LRT"
)


# ------------------------------------------------------------
# 2.7 Reduced-model analysis: contribution of expertise
# ------------------------------------------------------------

# 尝试删除专业性自评
#
# Reduced:
# frequency + rural + trained
#
# Full:
# expertise + frequency + rural + trained
#
# 这个 LRT 检验的是：
# 在 frequency、rural、trained_others 已经存在时，
# 整个 expertise 变量是否提供额外解释信息。

model_fear_noexp <- glm(
  ai_fears_bin ~
    use_frequency_2 +
    rural +
    trained_others,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_noexp)


AIC(
  model_fear_noexp,
  model_fear_train
)

anova(
  model_fear_noexp,
  model_fear_train,
  test = "LRT"
)


# 注意：
# 不再仅根据“删除 expertise 后 trained_others 是否变显著”
# 来决定 expertise 是否保留。
#
# 主要依据：
# 1. likelihood-ratio test
# 2. AIC
# 3. OR / coefficient 是否发生明显变化
# 4. expertise 本身的科学意义


# ------------------------------------------------------------
# 2.8 Demographic sensitivity analysis: age
# ------------------------------------------------------------

# 检查 age 是否在
# expertise + frequency + rural + trained
# 的基础上提供额外解释信息。

model_fear_age <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others +
    age_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_age)


# Base model vs Base + age

AIC(
  model_fear_train,
  model_fear_age
)

anova(
  model_fear_train,
  model_fear_age,
  test = "LRT"
)


# ------------------------------------------------------------
# 2.9 Demographic sensitivity analysis: sex
# ------------------------------------------------------------

# 检查 sex 是否在
# expertise + frequency + rural + trained
# 的基础上提供额外解释信息。

model_fear_sex <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_sex)


# Base model vs Base + sex

AIC(
  model_fear_train,
  model_fear_sex
)

anova(
  model_fear_train,
  model_fear_sex,
  test = "LRT"
)


# ------------------------------------------------------------
# 2.10 Demographic sensitivity analysis: age + sex
# ------------------------------------------------------------

# 同时纳入 age 和 sex，
# 用于观察二者共同调整后各 predictor 的结果是否稳定。

model_fear_age_sex <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    rural +
    trained_others +
    age_clean +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

summary(model_fear_age_sex)


# 一次性查看模型 AIC
AIC(
  model_fear_train,
  model_fear_age,
  model_fear_sex,
  model_fear_age_sex
)


# 如果 age 有贡献：
# 检查在 age 已经存在以后，再加入 sex 是否还有贡献。

anova(
  model_fear_age,
  model_fear_age_sex,
  test = "LRT"
)


# 如果 sex 有贡献：
# 检查在 sex 已经存在以后，再加入 age 是否还有贡献。

anova(
  model_fear_sex,
  model_fear_age_sex,
  test = "LRT"
)


# ------------------------------------------------------------
# 2.11 Check whether expertise contribution changes after age adjustment
# ------------------------------------------------------------

# 这一部分和 usefulness model 的逻辑一致：
# 如果 age 有明显模型贡献，而且 age 与 expertise 在概念上可能相关，
# 则进一步检查：
#
# 控制 age 后，expertise 是否仍提供额外解释信息。


# Reduced model: no expertise, but includes age
model_fear_age_noexp <- glm(
  ai_fears_bin ~
    use_frequency_2 +
    rural +
    trained_others +
    age_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)


# Full model:
# expertise + frequency + rural + trained + age

# model_fear_age 已在上面建立


AIC(
  model_fear_age_noexp,
  model_fear_age
)

anova(
  model_fear_age_noexp,
  model_fear_age,
  test = "LRT"
)


# 这个比较回答：
# 在已经控制 age 后，
# expertise 是否仍然显著改善 fear model？


# ------------------------------------------------------------
# 2.12 Check multicollinearity
# ------------------------------------------------------------

# 检查目前主要 predictors 是否存在明显重复解释 / multicollinearity

vif(model_fear_train)


# 如果 age 最终保留，则同时检查包含 age 的模型

vif(model_fear_age)


# 对于多分类变量（如 expertise），car::vif() 会给出 GVIF。
# 解释时主要看 GVIF^(1/(2*Df))。
# 接近 1 表示没有明显 multicollinearity。


# ------------------------------------------------------------
# 2.13 EPV / model complexity check
# ------------------------------------------------------------

# EPV = events per predictor parameter
#
# binary outcome 中，为保守起见使用人数较少的 outcome group
# 除以 predictor parameters 的数量。
#
# 注意：
# expertise 有 3 levels，因此贡献 2 个 parameters。

# model_fear_train predictor parameters
n_parameters_train <- length(coef(model_fear_train)) - 1

n_parameters_train

min(table(fear_model_data$ai_fears_bin)) /
  n_parameters_train


# 如果最终考虑包含 age：

n_parameters_age <- length(coef(model_fear_age)) - 1

n_parameters_age

min(table(fear_model_data$ai_fears_bin)) /
  n_parameters_age


# 如果考虑 age + sex：

n_parameters_age_sex <- length(coef(model_fear_age_sex)) - 1

n_parameters_age_sex

min(table(fear_model_data$ai_fears_bin)) /
  n_parameters_age_sex


# EPV 不作为机械的“能不能建模型”的硬性阈值，
# 但用于提醒我们避免在较小样本中加入过多、贡献有限的 predictors。


# ------------------------------------------------------------
# 2.14 Descriptive checks among experience-related predictors
# ------------------------------------------------------------

# expertise_3、use_frequency_2、trained_others 是否存在明显关联

table(
  fear_model_data$trained_others,
  fear_model_data$expertise_3
)

table(
  fear_model_data$use_frequency_2,
  fear_model_data$expertise_3
)


# ------------------------------------------------------------
# 2.15 Final-model decision
# ------------------------------------------------------------

# 最终 fear model AI fears ~expertise +use frequency +rural practice +trained_others + sex

# ------------------------------------------------------------
# Reduced-model checks from current final candidate
# Full model:
# expertise + frequency + rural + trained_others + sex
# ------------------------------------------------------------

# Remove expertise
model_fear_sex_noexp <- glm(
  ai_fears_bin ~
    use_frequency_2 +
    rural +
    trained_others +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

# Remove use frequency
model_fear_sex_nofreq <- glm(
  ai_fears_bin ~
    expertise_3 +
    rural +
    trained_others +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

# Remove rural
model_fear_sex_norural <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    trained_others +
    sex_clean,
  data = fear_model_data,
  family = binomial(link = "logit")
)

# AIC comparison
AIC(
  model_fear_sex,
  model_fear_sex_noexp,
  model_fear_sex_nofreq,
  model_fear_sex_norural
)

# Does expertise improve the model?
anova(
  model_fear_sex_noexp,
  model_fear_sex,
  test = "LRT"
)

# Does use frequency improve the model?
anova(
  model_fear_sex_nofreq,
  model_fear_sex,
  test = "LRT"
)

# Does rural practice improve the model?
anova(
  model_fear_sex_norural,
  model_fear_sex,
  test = "LRT"
)


