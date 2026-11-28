# Run all four analysis stages from the project root in one fresh R session.
source("run_preprocessing.R", local = globalenv(), encoding = "UTF-8")
source("run_descriptive_analysis.R", local = globalenv(), encoding = "UTF-8")
source("run_inferential_analysis.R", local = globalenv(), encoding = "UTF-8")
source("run_model_diagnostics.R", local = globalenv(), encoding = "UTF-8")
