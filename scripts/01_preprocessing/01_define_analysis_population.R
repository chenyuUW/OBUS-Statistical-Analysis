# ============================================================
# 1. Define analysis population
# ============================================================
# 1.1. 识别并排除白卷
# 目标：
# - 区分真正填写过内容的问卷和完全没有作答的问卷
# - REDCap 中即使问卷状态显示 completed，也可能实际上没有填写任何有效内容
#
# 处理思路：
# - 普通题：只要不是 NA，就认为该题有回答
# - checkbox 多选题：只有选项值 == 1 才认为有回答
# - 根据实际填写内容和 REDCap completion status，
#   将问卷分为 completed / partial / empty / completed_but_empty
question_cols <- setdiff(
  names(raw_data),
  c(
    "record_id",
    "redcap_survey_identifier",
    "obstetric_ultrasound_timestamp",
    "obstetric_ultrasound_complete"
  )
)
# 找出所有 checkbox 类型变量【复选框 / 多选题】
# REDCap 导出的 checkbox 变量名包含 "___"
checkbox_cols <- question_cols[
  grepl("___", question_cols)
]
# 除 checkbox 外，其余均作为普通题处理
regular_cols <- setdiff(
  question_cols,
  checkbox_cols
)


dat_v1 <- raw_data %>%
  mutate(
    # 每位受访者回答了多少个普通题
    n_answered_regular = rowSums(
      !is.na(across(all_of(regular_cols)))
    ),
    # 每位受访者实际勾选了多少个 checkbox 选项
    n_checked_boxes = rowSums(
      across(
        all_of(checkbox_cols),
        ~ coalesce(. == 1, FALSE)
      )
    ),
    # 总有效作答数量
    n_answered_cells =
      n_answered_regular + n_checked_boxes,
    # 根据 REDCap completion status + 实际作答情况————判断整份问卷是否真正有内容
    response_status = case_when(
      # REDCap 标记 completed，但实际一题都没回答
      obstetric_ultrasound_complete == 2 &
        n_answered_cells == 0 ~ "completed_but_empty",
      # REDCap 标记 completed，且确实有回答
      obstetric_ultrasound_complete == 2 &
        n_answered_cells > 0 ~ "completed",
      # 未完成问卷，且完全没有回答
      obstetric_ultrasound_complete != 2 &
        n_answered_cells == 0 ~ "empty",
      # 未完成问卷，但至少回答过部分内容
      obstetric_ultrasound_complete != 2 &
        n_answered_cells > 0 ~ "partial",
      
      TRUE ~ "unknown"
    )
  )

# 1.2. 判断未完成问卷停止在哪个 survey section
# 目标：
# - 对 partial response 进一步判断受访者至少填写到了哪一部分
# - 后续只保留已经进入 obstetric ultrasound 相关内容的受访者
#
# Survey section 顺序：
# Background
#   ↓
# Workplace
#   ↓
# Ultrasound training/use
#   ↓
# Ultrasound priorities
#   ↓
# AI section
dat_v2 <- dat_v1 %>%
  mutate(
    # 是否开始回答 Background 部分（只要点了这个题内一个选项就算开始回答）
    background_started =
      !is.na(age) |
      !is.na(sex) |
      !is.na(state) |
      !is.na(education) |
      if_any( 
        starts_with("currentrole___"),
        ~ coalesce(. == 1, FALSE) # 如果 x 不是 NA，就保留 x；如果 x 是 NA，就用 0 替代。
      ),
    
    # 是否开始回答 Workplace / Healthcare facility 部分
    workplace_started =
      if_any( #if_any() 按行汇总检查同一个受访者，在选中的这些列中，是否至少有一个 TRUE
        starts_with("facility___"),
        ~ coalesce(. == 1, FALSE) #对选出来的三列，逐个判断每个单元格是否等于 1,这一步仍然是在对每一列中的所有值进行判断
      ) |
      !is.na(facilityservices) |
      if_any(
        starts_with("facilitylocation___"),
        ~ coalesce(. == 1, FALSE)
      ) |
      if_any(
        starts_with("facilityfunded___"),
        ~ coalesce(. == 1, FALSE)
      ),
    # 是否开始回答 Obstetric ultrasound training/use 部分
    training_use_started =
      !is.na(ultrasoundtraining) |
      !is.na(trainothers) |
      !is.na(ultrasoundexpertise) |
      !is.na(currentsettingaccess) |
      !is.na(ultrasounduse) |
      if_any(
        starts_with("ultrasoundindication___"),
        ~ coalesce(. == 1, FALSE)
      ) |
      if_any(
        starts_with("barrier___"),
        ~ coalesce(. == 1, FALSE)
      ) |
      if_any(
        starts_with("facilitator___"),
        ~ coalesce(. == 1, FALSE)
      ),
    # 是否开始回答 Ultrasound use priorities 部分
    priority_started =
      if_any(
        starts_with("biggestpriority___"),
        ~ coalesce(. == 1, FALSE)
      ) |
      !is.na(accessimportance) |
      !is.na(qualityofcare) |
      !is.na(morbidity),
    # 是否进入 AI-assisted obstetric ultrasound 部分
    ai_started =
      !is.na(ai) |
      !is.na(fears) |
      if_any(
        starts_with("fears_elaborate___"),
        ~ coalesce(. == 1, FALSE)
      ),
    
    # 根据受访者回答到的最靠后 section，
    # 确定 partial response 的退出位置
    #
    # 注意：
    # 判断顺序从 survey 后段往前，
    # 避免已经回答 AI section 的人被误分类为前面的 section
    exit_stage = case_when(
      response_status == "completed_but_empty" ~ "completed_but_empty",
      response_status == "completed" ~ "completed",
      response_status == "empty" ~ "empty",
      ai_started ~ "last_reached_ai",
      priority_started ~ "last_reached_priority",
      training_use_started ~ "last_reached_training_use",
      workplace_started ~ "last_reached_workplace",
      background_started ~ "background_only",
      TRUE ~ "unknown"
    )
  )

# 1.3. 建立最终 analysis population
#
# 排除：
# - empty：完全没有作答
# - completed_but_empty：REDCap 显示完成，但实际没有作答
# - background_only：只填写了背景信息
# - last_reached_workplace：只填写到 workplace 部分
#
# 保留：
# - completed
# - 已经进入 ultrasound training/use、priority 或 AI section 的 partial responses
#
# 原因：
# 本研究后续分析重点为 obstetric ultrasound use 及 AI-assisted ultrasound，
# 因此至少需要进入 ultrasound-related section 才纳入分析。

#### 最终排除：
#### - 19 个白卷
#### - 2 个仅填写 Background 的样本
#### - 5 个填写了 Background/Workplace，但未进入 ultrasound-related section 的样本
####
#### 保留：
#### - 完整问卷
#### - 已进入 ultrasound training/use、priority 或 AI section 的 partial responses
#### - 其中 4 个填写了 training/use 但未回答 AI section 的样本仍保留
analysis_data <- dat_v2 %>%
  filter(
    !exit_stage %in% c(
      "empty",
      "completed_but_empty",
      "background_only",
      "last_reached_workplace"
    )
  )

#### QC总结
analysis_data %>%
  count(exit_stage, name = "n") %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  )
# 记录在清洗过程中被删除的受试者
# Respondents excluded from analysis
excluded_records <- dat_v2 %>%
  filter(
    exit_stage %in% c(
      "empty",
      "completed_but_empty",
      "background_only",
      "last_reached_workplace"
    )
  ) %>%
  select(
    record_id,
    response_status,
    exit_stage
  )

excluded_records
