# fear model 的敏感性分析 —— 严格限定仅在农村工作
clean_data <- clean_data %>%
  mutate(
    rural_only = case_when(
      facility_location_rural == TRUE &
        facility_location_urban == FALSE &
        facility_location_periurban == FALSE &
        facility_location_mcd == FALSE ~ TRUE,
      
      TRUE ~ FALSE
    ),
    
    rural_only = factor(
      rural_only,
      levels = c(FALSE, TRUE),
      labels = c("No", "Yes")
    )
  )
#如果不用“任何 rural exposure”，而改成“只在 rural 工作”，fear model 的结果会不会变？
fear_model_rural_only_data <- clean_data %>%
  select(
    ai_fears_bin,
    expertise_3,
    use_frequency_2,
    trained_others,
    rural_only
  ) %>%
  filter(complete.cases(.))

model_fear_rural_only <- glm(
  ai_fears_bin ~
    expertise_3 +
    use_frequency_2 +
    trained_others +
    rural_only,
  data = fear_model_rural_only_data,
  family = binomial(link = "logit")
)

summary(model_fear_rural_only)


model_fear_rural_only <- glm(
  ai_fears_bin ~
    rural_only,
  data = fear_model_rural_only_data,
  family = binomial(link = "logit")
)
summary(model_fear_rural_only)
### 这说明把 rural 换成更严格的 rural_only 后，trained_others 的 signal 基本没变。
## 主要结论并不依赖 rural 的具体定义。


