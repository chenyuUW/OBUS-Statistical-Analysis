# 先不管 expertise、use frequency、rural、trained_others 这些其他变量，只单独看 AI fears 和 AI usefulness 这两个变量本身有没有关系。
tab_fear_use <- table(
  ai_model_data$ai_fears_bin,
  ai_model_data$ai_usefulness_ord
)

fisher.test(tab_fear_use)
## AI fears 和 AI usefulness 之间存在非常显著的未经调整关联。
## 保留调整后的公式ai_fears_bin + expertise_3 + use_frequency_2 + rural


#rural 与 任一类 barrier 有无关系
barrier_vars <- c(
  "barrier_geographic_access",
  "barrier_insurance_financial",
  "barrier_workforce_training",
  "barrier_health_system",
  "barrier_sociodemographic_equity",
  "barrier_regulatory_policy",
  "barrier_malpractice",
  "barrier_no_barriers"
)

for (v in barrier_vars) {
  
  cat("\n====================\n")
  cat(v, "\n")
  cat("====================\n")
  
  tab <- table(
    clean_data$facility_location_rural,
    clean_data[[v]]
  )
  
  print(tab)
  
  cat("\nRow percentages:\n")
  print(round(prop.table(tab, margin = 1) * 100, 1))
  
  cat("\nFisher exact test:\n")
  print(fisher.test(tab))
}

## 在你这 124 个样本里，没有证据表明“是否在 rural setting 工作”与任一类 barrier 的选择存在统计学显著关联。



