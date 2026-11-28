## final QC
nrow(analysis_data)
n_distinct(analysis_data$record_id)

analysis_data %>%
  count(record_id) %>%
  filter(n > 1)

## export
write_csv(
  analysis_data,
  "analysis_data_clean.csv"
)
