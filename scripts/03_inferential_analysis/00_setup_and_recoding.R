# ------------------------------------------------------------
# 0. Packages
# ------------------------------------------------------------
az_lib <- "D:/R_libs/Azimuth5"
.libPaths(unique(c(az_lib, .libPaths())))


library(readr)
library(dplyr)
library(ggplot2)
library(stringr)
library(patchwork)
library(tidyverse)
library(broom)

# 导入数据
clean_data <- read.csv("analysis_data_clean.csv")
dim(clean_data)
# 检查建模数据前六行
clean_data %>%
  select(
    ai_usefulness,
    ai_fears,
    ultrasound_expertise,
    ultrasound_use_frequency,
    facility_location_rural,
    trained_others
  ) %>%
  head()

#展示建模数据变量类型 变量类型 + 前面一些值
clean_data %>%
  select(
    ai_usefulness,
    ai_fears,
    ultrasound_expertise,
    ultrasound_use_frequency,
    facility_location_rural,
    trained_others
  ) %>%
  glimpse()

#5 个变量各自的频数分布，也就是每个取值有多少人，同时把缺失值 NA 也显示出
## 问题：5级 + 两端样本少   
table(clean_data$ai_usefulness, useNA = "ifany")
table(clean_data$ai_fears, useNA = "ifany")
## 有一类 n=2 建议合并
table(clean_data$ultrasound_expertise, useNA = "ifany")
## 有 n=1、2、5 合并
table(clean_data$ultrasound_use_frequency, useNA = "ifany")
table(clean_data$facility_location_rural, useNA = "ifany")
table(clean_data$trained_others, useNA = "ifany")

#根据上文进行重新编码
# Recode AI usefulness as an ordered factor
# Order: Never < Infrequently < Sometimes < Frequently < Always
clean_data <- clean_data %>%
  mutate(
    ai_usefulness_ord = factor(
      ai_usefulness,
      levels = c(
        "Never",
        "Infrequently",
        "Sometimes",
        "Frequently",
        "Always"
      ),
      ordered = TRUE
    )
  )
table(clean_data$ai_usefulness_ord, useNA = "ifany")

# Recode AI fears as a binary categorical variable
# Reference level: No
clean_data <- clean_data %>%
  mutate(
    ai_fears_bin = factor(
      ai_fears,
      levels = c("No", "Yes")
    )
  )
table(clean_data$ai_fears_bin, useNA = "ifany")

# Collapse ultrasound expertise into three categories
# Combine "Inexperienced/Novice" and "Somewhat inexperienced"
# into a single "Low experience" group because of small cell counts
clean_data <- clean_data %>%
  mutate(
    expertise_3 = case_when(
      ultrasound_expertise %in% c(
        "Inexperienced/Novice",
        "Somewhat inexperienced"
      ) ~ "Low experience",
      
      ultrasound_expertise == "Somewhat experienced" ~
        "Somewhat experienced",
      
      ultrasound_expertise == "Very experienced/Expert" ~
        "Very experienced/Expert",
      
      TRUE ~ NA_character_
    ),
    # Set category order; "Low experience" is the reference level
    expertise_3 = factor(
      expertise_3,
      levels = c(
        "Low experience",
        "Somewhat experienced",
        "Very experienced/Expert"
      )
    )
  )
table(clean_data$expertise_3, useNA = "ifany")

# Collapse ultrasound use frequency into a binary variable
# Daily vs. less than daily
# "Not applicable" and missing values are coded as NA
clean_data <- clean_data %>%
  mutate(
    use_frequency_2 = case_when(
      ultrasound_use_frequency == "Daily" ~ "Daily",
      
      ultrasound_use_frequency %in% c(
        "Weekly",
        "Monthly",
        "Rarely"
      ) ~ "Less than daily",
      
      TRUE ~ NA_character_
    ),
    # Set "Less than daily" as the reference level
    use_frequency_2 = factor(
      use_frequency_2,
      levels = c("Less than daily", "Daily")
    )
  )

table(clean_data$use_frequency_2, useNA = "ifany")

# Recode rural facility location from logical TRUE/FALSE
# into a labeled binary factor
# Reference level: No
clean_data <- clean_data %>%
  mutate(
    rural = factor(
      facility_location_rural,
      levels = c(FALSE, TRUE),
      labels = c("No", "Yes")
    )
  )

# Recode trained_others  TRUE/FALSE
clean_data <- clean_data %>%
  mutate(
    trained_others = factor(
      trained_others,
      levels = c("No", "Yes")
    )
  )

# Summarize the recoded variables to verify levels,
# distributions, and missing values before modeling
clean_data %>%
  select(
    ai_usefulness_ord,
    ai_fears_bin,
    expertise_3,
    use_frequency_2,
    rural,
    trained_others
  ) %>%
  summary()

