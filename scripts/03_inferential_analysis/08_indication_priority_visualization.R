# ------------------------------------------------------------
# 3.11 准备 current use vs priority among users 的绘图数据
# ------------------------------------------------------------

library(ggrepel)

plot_data <- indication_summary %>%
  mutate(
    
    # 横轴：所有受访者中实际使用该 indication 的比例
    use_pct = 100 * n_use / N,
    
    # 纵轴：实际使用者中将其列为 priority 的比例
    priority_given_use_pct =
      100 * priority_given_use,
    
    # 将机器变量名转换成可读标签
    label = case_when(
      indication == "gestational_age" ~ "Gestational age",
      indication == "ectopic_pregnancy" ~ "Ectopic pregnancy",
      indication == "fetal_viability" ~ "Fetal viability",
      indication == "fetal_presentation" ~ "Fetal presentation",
      indication == "multiple_gestation" ~ "Multiple gestation",
      indication == "biophysical_profile" ~ "Biophysical profile",
      indication == "vaginal_bleeding" ~ "Vaginal bleeding",
      indication == "pelvic_pain" ~ "Pelvic pain",
      indication == "cervical_length" ~ "Cervical length",
      indication == "pelvic_uterine_mass" ~ "Pelvic/uterine mass",
      indication == "molar_pregnancy" ~ "Molar pregnancy",
      indication == "placenta_previa" ~ "Placenta previa/anomaly",
      indication == "amniotic_fluid" ~ "Amniotic fluid",
      indication == "fetal_growth" ~ "Fetal growth",
      indication == "fetal_anomalies" ~ "Fetal anomalies",
      indication == "umbilical_doppler" ~ "Umbilical Doppler",
      indication == "mca_doppler" ~ "MCA Doppler",
      indication == "sex_determination" ~ "Sex determination",
      indication == "prom" ~ "PROM",
      indication == "placental_abruption" ~ "Placental abruption",
      indication == "retained_products" ~ "Retained products",
      indication == "procedures" ~ "Procedures",
      TRUE ~ indication
    )
  )

# ------------------------------------------------------------
# 3.12 绘制 current use vs priority among users
# ------------------------------------------------------------

# 横轴：
# 某 indication 当前有多少受访者实际使用
#
# 纵轴：
# 在实际使用该 indication 的受访者中，
# 有多少人认为它是 priority

ggplot(
  plot_data,
  aes(
    x = use_pct,
    y = priority_given_use_pct
  )
) +
  geom_point(size = 3) +
  geom_text_repel(
    aes(label = label),
    size = 3.2,
    max.overlaps = Inf
  ) +
  labs(
    x = "Current OBUS use (%)",
    y = "Priority among current users (%)",
    title = "Current use versus perceived priority of obstetric ultrasound indications"
  ) +
  coord_cartesian(
    xlim = c(0, 100),
    ylim = c(0, 100)
  ) +
  theme_classic(base_size = 12)

# ------------------------------------------------------------
# 3.13 使用中位数将 indication 分成四个象限
# ------------------------------------------------------------

# 横轴中位数：
# indication 当前使用率的中位数
x_cut <- median(
  plot_data$use_pct,
  na.rm = TRUE
)

# 纵轴中位数：
# 使用者中 priority 比例的中位数
y_cut <- median(
  plot_data$priority_given_use_pct,
  na.rm = TRUE
)

# ------------------------------------------------------------
# 3.14 加入中位数参考线
# ------------------------------------------------------------

# 两条虚线不是统计学 cutoff，
# 只是用于帮助识别：
#
# 右上：高使用 + 使用者高 priority
# 左上：低使用 + 使用者高 priority
# 右下：高使用 + 使用者较低 priority
# 左下：低使用 + 使用者较低 priority

ggplot(
  plot_data,
  aes(
    x = use_pct,
    y = priority_given_use_pct
  )
) +
  geom_vline(
    xintercept = x_cut,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_hline(
    yintercept = y_cut,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_point(size = 3) +
  geom_text_repel(
    aes(label = label),
    size =5,
    max.overlaps = Inf
  ) +
  labs(
    x = "Current OBUS use (%)",
    y = "Priority among current users (%)",
    title = "Current use versus perceived priority of obstetric ultrasound indications"
  ) +
  coord_cartesian(
    xlim = c(0, 100),
    ylim = c(0, 100)
  ) +
  theme_classic(base_size = 12)

sum(is.na(clean_data$age_clean))
sessionInfo()
