## 哪些 OBUS indications 既常被实际使用，又被实际使用者认为是高优先级？
# ------------------------------------------------------------
# 3. OBUS indication + priority analysis
# ------------------------------------------------------------

# 研究问题：
# 3. 在实际使用某 indication 的人中，有多少人认为它是 priority？
# 4. 在不使用某 indication 的人中，有多少人仍然认为它是 priority？
# 5. 当前使用率较高的 indication，是否也更容易被认为是高优先级？

# ------------------------------------------------------------
# 3.2 建立 indication + priority 分析数据集
# ------------------------------------------------------------
# 删除 4 名没有完成 indication / priority 部分的受访者
# 避免将他们未作答产生的 FALSE/0 误认为“没有选择”
use_priority_data <- clean_data %>%
  filter(!record_id %in% c(13, 85, 101, 112))

# 检查最终进入该部分分析的受访者人数
nrow(use_priority_data)

# ------------------------------------------------------------
# 3.3 定义 priority 变量
# ------------------------------------------------------------

# 手动列出 Q18 中所有 priority 选项对应的变量
priority_vars <- c(
  "priority_gestational_age",
  "priority_ectopic_pregnancy",
  "priority_fetal_viability",
  "priority_fetal_presentation",
  "priority_multiple_gestation",
  "priority_biophysical_profile",
  "priority_vaginal_bleeding",
  "priority_pelvic_pain",
  "priority_cervical_length",
  "priority_pelvic_uterine_mass",
  "priority_molar_pregnancy",
  "priority_placenta_previa",
  "priority_amniotic_fluid",
  "priority_fetal_growth",
  "priority_fetal_anomalies",
  "priority_umbilical_doppler",
  "priority_mca_doppler",
  "priority_sex_determination",
  "priority_prom",
  "priority_placental_abruption",
  "priority_retained_products",
  "priority_procedures"
)

# ------------------------------------------------------------
# 3.4 检查每位受访者实际选择了多少个 priority
# ------------------------------------------------------------

# 对每一位受访者，将所有 priority TRUE/FALSE 相加，
# 计算其总共选择了多少个 priority
use_priority_data <- use_priority_data %>%
  mutate(
    n_priorities_selected = rowSums(
      across(all_of(priority_vars)),
      na.rm = TRUE
    )
  )
# 检查受访者实际选择的 priority 数量分布
# 理论上问卷要求最多选择 5 个，因此可用于检查数据质量
table(use_priority_data$n_priorities_selected)

# ------------------------------------------------------------
# 3.5 定义可一一匹配的 indication 名称
# ------------------------------------------------------------

# indication_names 用于记录 Q15 与 Q18 中共同存在的 indication
# fetal heart rate 只存在于 Q15，因此不纳入 Q15-Q18 配对分析
indication_names <- c(
  "gestational_age",
  "ectopic_pregnancy",
  "fetal_viability",
  "fetal_presentation",
  "multiple_gestation",
  "biophysical_profile",
  "vaginal_bleeding",
  "pelvic_pain",
  "cervical_length",
  "pelvic_uterine_mass",
  "molar_pregnancy",
  "placenta_previa",
  "amniotic_fluid",
  "fetal_growth",
  "fetal_anomalies",
  "umbilical_doppler",
  "mca_doppler",
  "sex_determination",
  "prom",
  "placental_abruption",
  "retained_products",
  "procedures"
)

# ------------------------------------------------------------
# 3.6 将 indication 数据转换成长格式
# ------------------------------------------------------------
# 从 Q15 indication 变量中，只保留 record_id 和 indication 相关列
use_long <- use_priority_data %>%
  select(
    record_id,
    starts_with("indication_")
  ) %>%
  # fetal heart rate 没有对应的 priority 项目，因此排除
  # not applicable 不是具体 indication，也排除
  select(
    -indication_fetal_heart_rate,
    -indication_not_applicable
  ) %>%
  # 将宽格式转成长格式：
  # 每一行代表“某个受访者 × 某个 indication”
  pivot_longer(
    cols = starts_with("indication_"),
    names_to = "indication",
    values_to = "use"
  ) %>%
  # 删除变量名前缀 indication_
  # 例如 indication_gestational_age -> gestational_age
  mutate(
    indication = str_remove(indication, "^indication_")
  )

# 将宽格式转成长格式：
# 每一行代表“某个受访者 × 某个 indication”
priority_long <- use_priority_data %>%
  select(
    record_id,
    all_of(priority_vars)
  ) %>%
  pivot_longer(
    # 将宽格式 priority 数据转换成长格式
    cols = all_of(priority_vars),
    names_to = "indication",
    values_to = "priority"
  ) %>%
  # 删除 priority_ 前缀，
  # 使 indication 名称与 Q15 完全一致
  mutate(
    indication = str_remove(indication, "^priority_")
  )

# ------------------------------------------------------------
# 3.8 将 use 与 priority 按 respondent + indication 配对
# ------------------------------------------------------------

# 对每一位受访者的每一个 indication，
# 同时保留：
# use = 是否实际使用
# priority = 是否列为 priority
use_priority_long <- use_long %>%
  inner_join(
    priority_long,
    by = c("record_id", "indication")
  )
dim(use_priority_long)


# ------------------------------------------------------------
# 3.9 为每个 indication 建立 2×2 use-priority 分类
# ------------------------------------------------------------

# 对每个 indication 统计以下四种情况：
#
#                       Priority
#                  No              Yes
# Use = No       neither       priority_not_use
# Use = Yes   use_not_priority      both
#
# 即：
# A = 不使用，也不认为是 priority
# B = 不使用，但认为是 priority
# C = 使用，但不认为是 priority
# D = 使用，同时认为是 priority
indication_summary <- use_priority_long %>%
  group_by(indication) %>%
  summarise(
    
    # 该 indication 的总有效人数
    N = n(),
    
    # 实际使用人数
    n_use = sum(use == TRUE),
    
    # 不使用人数
    n_no_use = sum(use == FALSE),
    
    # 将其列为 priority 的总人数
    n_priority = sum(priority == TRUE),
    
    # D：使用，同时认为是 priority
    n_both = sum(use == TRUE & priority == TRUE),
    
    # C：使用，但没有列为 priority
    n_use_not_priority =
      sum(use == TRUE & priority == FALSE),
    
    # B：不使用，但仍列为 priority
    n_priority_not_use =
      sum(use == FALSE & priority == TRUE),
    
    # A：不使用，也没有列为 priority
    n_neither =
      sum(use == FALSE & priority == FALSE),
    
    # 在实际使用该 indication 的人中，
    # 有多少比例将其列为 priority
    priority_given_use =
      n_both / n_use,
    
    # 在不使用该 indication 的人中，
    # 有多少比例仍然将其列为 priority
    priority_given_no_use =
      n_priority_not_use / n_no_use
  ) %>%
  
  # 按“使用者中的 priority 比例”从高到低排列
  arrange(desc(priority_given_use))

indication_summary

# ------------------------------------------------------------
# 3.10 生成更容易阅读的汇总表
# ------------------------------------------------------------

indication_summary_readable <- indication_summary %>%
  mutate(
    
    # 当前使用率
    use_pct = 100 * n_use / N,
    
    # 当前不使用率
    no_use_pct = 100 * n_no_use / N,
    
    # 总体 priority 选择率
    priority_pct = 100 * n_priority / N,
    
    # 在使用者中的 priority 比例
    priority_given_use_pct =
      100 * priority_given_use,
    
    # 在不使用者中的 priority 比例
    priority_given_no_use_pct =
      100 * priority_given_no_use
  ) %>%
  
  select(
    indication,
    
    # 使用情况
    n_use,
    use_pct,
    
    # 不使用情况
    n_no_use,
    no_use_pct,
    
    # 总体 priority
    n_priority,
    priority_pct,
    
    # 使用 + priority
    n_both,
    priority_given_use_pct,
    
    # 不使用 + priority
    n_priority_not_use,
    priority_given_no_use_pct
  )

indication_summary_readable

library(ggrepel)

