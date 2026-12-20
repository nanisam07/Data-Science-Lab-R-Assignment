# Data Science Lab – R Programming Assignment

This folder contains five independent R programs matching the supplied assignment.

## How to run
1. Install **R** (and optionally RStudio).
2. Open this folder in RStudio.
3. Run `install_packages.R` once.
4. Run each experiment separately:
   - `Q1_data_preprocessing_descriptive_statistics.R`
   - `Q2_eda_visualization.R`
   - `Q3_linear_regression.R`
   - `Q4_logistic_regression.R`
   - `Q5_classification.R`
5. Plots appear in the RStudio Plots pane. CSV outputs and model summaries are saved in the `outputs/` folder.

## Notes
- The programs import datasets from public web URLs where the assignment asks for web storage.
- An internet connection is required for the first run.
- Q1 uses the Titanic dataset; Q2 and Q5 use Iris; Q3 uses a housing dataset; Q4 uses the UCLA binary admission dataset.
- Q3 automatically checks the downloaded housing data for suitable predictors. If the selected URL changes or is unavailable, replace `DATA_URL` with a CSV containing a numeric house-price target and numeric predictors.
- These are educational lab implementations. Review the printed results and write your own interpretations before submission.

## GitHub
Create a repository, place this folder's contents in it, then commit and push. Do not upload the generated `outputs/` unless your instructor requests result files.
