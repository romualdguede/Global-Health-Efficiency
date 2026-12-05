# Global Health Efficiency Trajectories

Replication repository for *Quantile Regression of Global Health Efficiency Trajectories: A Statistical Machine-Learning Approach* (submitted to *Applied Economics*).

## Repository Structure

- `scripts/02_Clean_and_Merge.R`: Data harmonization, missing-data diagnostics (`zoo::na.approx` followed by `missForest`), non-imputed sensitivity checks, and output-oriented / input-oriented DEA (`VRS` / `CRS`) with Simar–Wilson double-bootstrap bias correction and SFA estimation.
- `scripts/03_Econometric_Analysis.R`: Machine-learning and econometric modeling (`ranger`, `xgboost`, `quantreg`), rolling-origin validation, SHAP values (`fastshap`), and QRF vs. Linear Quantile Regression benchmarking (`RMSE`, `MAE`, `R²`).
- `scripts/04_Robust_Analysis.R`: Robustness checks across temporal subsamples (`full_sample`, `pre_2025`, `post_2000`, `pre_2015`), outlier trimming, out-of-sample quantile evaluation, and Spearman/Kendall rank consistency tests between DEA and SFA.
- `scripts/05_Evidence_and_Visualization_of_Results.R`: Generation of figures, tables, and diagnostic summaries.
- `scripts/run_reproducible_analysis.R`: Reproducible execution entry point running the analysis workflow in sequence.

## Reproducibility & Random Seed

All stochastic procedures (including `missForest` imputation, bootstrap resampling, train/test splits, and ensemble training) use a fixed random seed (`set.seed(2026)`).

## Data Availability & Replication

Raw micro/repository extracts and large local output artifacts are excluded via `.gitignore` to respect source terms and repository size limits. Harmonized replication inputs, diagnostic tables, and full replication archives are documented for release alongside the manuscript (archived on Zenodo: https://doi.org/10.5281/zenodo.24878098).
