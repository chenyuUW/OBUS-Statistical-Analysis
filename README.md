# Obstetric Ultrasound Use and Perceptions of Artificial Intelligence: Statistical Analysis

R analysis code accompanying the study **Obstetric ultrasound use, clinical priorities, and perceptions of artificial intelligence among U.S. healthcare providers**.

## Overview

This project analyzes cross-sectional survey responses from U.S. healthcare providers to characterize obstetric ultrasound (OBUS) use, clinical priorities, barriers and facilitators, and perceptions of AI-assisted OBUS.

The workflow covers REDCap data preprocessing, descriptive statistics, visualization, multivariable ordinal and binary logistic regression, model selection, model diagnostics, stratified bootstrap resampling, and additional analyses of clinical use and priorities.

## Analysis workflow

```mermaid
flowchart TD
    A[Authorized REDCap export] --> B[Data preprocessing and manual adjudication]
    B --> C[Analysis-ready dataset]
    C --> D[Descriptive statistics and figures]
    C --> E[Inferential statistical analysis]
    E --> F[Model diagnostics and bootstrap checks]
```

| Stage | Description |
| --- | --- |
| 01 — Data preprocessing | Define the eligible analysis population, screen survey responses, reconcile inconsistent responses, recode variables, apply documented record-specific decisions, and perform quality control. |
| 02 — Descriptive analysis | Calculate item-specific denominators, frequencies, percentages and continuous-variable summaries; construct descriptive tables and visualizations. |
| 03 — Inferential analysis | Fit ordinal and binary logistic regression models, compare candidate models using AIC and likelihood-ratio tests, estimate adjusted odds ratios and confidence intervals, assess bootstrap stability, and perform sensitivity and additional association analyses. |
| 04 — Model diagnostics | Assess the proportional odds assumption, examine age reparameterization, and check bootstrap refits for convergence and potential fitting problems. |

## Repository structure

```text
.
├── README.md
├── run_analysis.R
├── run_preprocessing.R
├── run_descriptive_analysis.R
├── run_inferential_analysis.R
├── run_model_diagnostics.R
├── run_regression_and_diagnostics.R
└── scripts/
    ├── 01_preprocessing/
    ├── 02_descriptive_analysis/
    │   ├── 00_setup.R
    │   ├── tables/
    │   └── figures/
    ├── 03_inferential_analysis/
    └── 04_model_diagnostics/
```

The root-level `run_*.R` files are the entry points. Scripts within each stage are executed in the order defined by the corresponding runner and share an R session. Individual module files are not necessarily standalone programs.

## System requirements

- **R:** version 4.5.2 was used in the study, as reported in the manuscript.
- **RStudio:** optional, useful for interactive inspection of tables, plots and models.
- The following R packages are imported by the analysis scripts. Exact package versions have not yet been recorded in a lockfile.

Install the required packages in R:

```r
install.packages(c(
  "readr", "dplyr", "ggplot2", "stringr", "patchwork",
  "tidyr", "purrr", "tibble", "forcats", "scales", "tidyverse",
  "maps", "usmap", "sf", "rnaturalearth", "broom", "ordinal",
  "car", "FSA", "boot", "ggrepel"
))
```

Depending on the operating system, spatial packages such as `sf` may also require system libraries (GDAL, GEOS and PROJ). The optional formal separation check in the diagnostics module requires `detectseparation` only if that commented-out check is enabled.

**Portability note:** `scripts/03_inferential_analysis/00_setup_and_recoding.R` contains a machine-specific library path (`D:/R_libs/Azimuth5`). If this is not your intended R library, remove or adapt the `az_lib` and `.libPaths()` statements before running the inferential stage. No package versions should be assumed from that path.

## Data availability and input requirements

The original participant-level survey dataset is not publicly available. Neither the raw dataset nor the cleaned analysis dataset is included in this repository. Access to study data must be authorized by the research team and applicable institutional or data-use requirements.

To execute the full workflow, authorized users must provide the original REDCap CSV export, with the variable names, response codes and record identifiers expected by the preprocessing scripts. The preprocessing code includes study-specific manual adjudications; it is not intended to be applied unchanged to an unrelated survey or to data with reassigned identifiers.

Place the authorized input in the project root, in the approved working environment:

```text
project-root/
├── raw_data.csv                 # authorized input; not included
├── run_analysis.R
└── scripts/
```

For analysis beginning after preprocessing, provide the corresponding `analysis_data_clean.csv` instead. A data dictionary and synthetic demonstration dataset are not currently supplied. Without authorized data, readers can inspect the analytical methods but cannot execute or reproduce the numerical study results.

## Usage

Open a terminal in the project root (the directory containing `run_analysis.R`). Install the required packages, prepare the authorized input file, and use a fresh R session.

### Run the complete analysis

```bash
Rscript run_analysis.R
```

This executes preprocessing, descriptive analysis, inferential analysis and model diagnostics in order, in one R process.

Alternatively, open the project root as the working directory in RStudio and run:

```r
source("run_analysis.R", encoding = "UTF-8")
```

The interactive option allows the generated R objects to remain available for inspection.

### Run individual analysis stages

| Command (from the project root) | Required input | Purpose |
| --- | --- | --- |
| `Rscript run_preprocessing.R` | `raw_data.csv` | Clean and recode survey responses; export the analysis dataset. |
| `Rscript run_descriptive_analysis.R` | `analysis_data_clean.csv` | Generate descriptive tables and figures. |
| `Rscript run_inferential_analysis.R` | `analysis_data_clean.csv` | Fit regression models, perform bootstrap and supplementary analyses, and generate regression plots. |
| `Rscript run_regression_and_diagnostics.R` | `analysis_data_clean.csv` | Fit regression models and perform diagnostics in a single R process. |

To run model diagnostics interactively, first fit the models and then execute the diagnostic runner in the **same R session**:

```r
source("run_inferential_analysis.R", encoding = "UTF-8")
source("run_model_diagnostics.R", encoding = "UTF-8")
```

Do not run these two entry points in separate `Rscript` processes: diagnostics require fitted models and complete-case datasets held in memory.

## Analysis modules

### 01. Data preprocessing

The preprocessing scripts define the analysis population and recode the questionnaire domains (Q1–Q23), including demographics, healthcare facilities, ultrasound training and use, barriers and facilitators, clinical priorities, ultrasound perceptions, and AI perceptions. Documented manual adjudications and quality-control checks form part of the data transformation workflow. The final module exports `analysis_data_clean.csv`.

### 02. Descriptive analysis

- `tables/`: respondent characteristics, healthcare facilities, and ultrasound training and experience.
- `figures/`: geographic distribution, current clinical use versus priorities, barriers and facilitators, perceptions of ultrasound and AI assistance, and AI-related concerns.

Multiple-response denominators are calculated using question-specific rules. Alternative visualizations of perception responses are included; they are not separate statistical analyses.

### 03. Inferential analysis

| Script | Analysis |
| --- | --- |
| `00_setup_and_recoding.R` | Prepare categorical and ordinal variables for modeling. |
| `01_ordinal_logistic_regression.R` | Model perceived usefulness of AI-assisted OBUS. |
| `02_binary_logistic_regression.R` | Model AI-related fears or reservations. |
| `03_bootstrap_stability_analysis.R` | Fit the final binary model and evaluate coefficient stability using stratified bootstrap resampling. |
| `04_regression_forest_plots.R` | Visualize adjusted odds ratios and confidence intervals. |
| `05_rural_sensitivity_analysis.R` | Evaluate an alternative rural-practice definition. |
| `06_additional_association_tests.R` | Perform additional categorical association tests. |
| `07_indication_priority_analysis.R` | Analyze current use and perceived clinical priorities. |
| `08_indication_priority_visualization.R` | Visualize relationships between clinical use and priorities. |

Candidate regression models use common complete-case datasets for comparable AIC and likelihood-ratio tests; the exploratory education analysis uses a separate complete-case dataset.

### 04. Model diagnostics

- `01_ordinal_model_diagnostics.R`: proportional odds tests and age centering/rescaling.
- `02_bootstrap_diagnostics.R`: inspection of existing bootstrap estimates and additional stratified refits, including convergence, coefficient completeness, and warning checks.

## Outputs

### Files written by the current scripts

| File | Description |
| --- | --- |
| `analysis_data_clean.csv` | Cleaned study dataset, generated by preprocessing. |
| `Bootstrap_diagnostic_2000.csv` | Bootstrap refit diagnostic results, generated when `RUN_BOOT_DIAGNOSTICS` is enabled (default). |
| `Rplots.pdf` (may be generated) | Default noninteractive R graphics output. |

These files are written in the working directory; existing outputs may be overwritten. The CSV files and default R graphics output are excluded by the supplied `.gitignore`.

### Results available as R objects

Most tables, figures and model objects are not automatically exported to individual files. Run the corresponding stage interactively in RStudio to inspect the objects, for example:

```r
# Descriptive tables
View(table1)
View(table2)
View(table3)

# Descriptive figures
print(p_state_map)
print(figure2)
print(p_barrier)
print(p_facilitator)
print(p_q19_22_facet)
print(figure5)

# Fitted regression models and forest plots
summary(model_ai_age)
summary(model_fear_final)
print(plot_use)
print(plot_fear)
```

Each object must first be generated by its corresponding analysis stage. Object numbering follows the code and may differ from manuscript table or figure numbering.

If authorized to export results, use standard R commands such as `write.csv()` for tables and `ggplot2::ggsave()` for plots. For example:

```r
# Optional: export selected results in an approved environment.
dir.create("results", showWarnings = FALSE)
write.csv(table1, "results/respondent_characteristics.csv", row.names = FALSE)
ggplot2::ggsave("results/geographic_distribution.pdf", plot = p_state_map,
                width = 8, height = 5, units = "in")
```

## Reproducibility and limitations

- Use the authorized study dataset and the original data coding, record identifiers, and manual adjudication decisions.
- Keep the R version and package versions consistent with the original analysis. Record the environment using `sessionInfo()`; an exact dependency lockfile is not yet included.
- Bootstrap analyses use fixed random seeds and 2,000 stratified resamples per bootstrap run as specified in the scripts.
- Some plot labels and study-specific checks contain fixed values for the original study population. The pipeline is not a general-purpose survey analysis package.
- The organized workflow has not yet been verified by executing it against the authorized data in the original R environment. Numerical reproducibility is therefore not independently confirmed.

## Associated study and citation

This code accompanies the manuscript *Obstetric ultrasound use, clinical priorities, and perceptions of artificial intelligence among U.S. healthcare providers*. Formal bibliographic and repository citation details should be added when available. No publication DOI or release DOI is specified here.

## Access and reuse

This version is an internal review draft pending approval for public release. The source code contains study-specific adjudication records and comments. Do not publicly distribute the repository, participant-level data, generated results or QC logs without the required authorization. A public code license has not yet been assigned.
