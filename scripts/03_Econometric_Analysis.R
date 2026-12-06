# ==============================================================================
# Project: Global Health Efficiency - Quantile Trajectories & ML
# Script: 03_Econometric_Analysis.R
# Objective: ML Modeling + Econometric Interpretation (SHAP, Performance, QRF vs QR)
# ==============================================================================

# 1. SETUP & PORTABLE PATHS ----------------------------------------------------
set.seed(2026)

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, data.table,
  ranger, xgboost, quantreg,
  rsample, yardstick,
  fastshap, here
)

get_project_root <- function() {
  root_try <- tryCatch(here::here(), error = function(e) NULL)
  if (!is.null(root_try) && dir.exists(file.path(root_try, "scripts"))) {
    return(normalizePath(root_try, winslash = "/", mustWork = FALSE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (dir.exists(file.path(wd, "scripts"))) return(wd)
  if (basename(wd) == "scripts" && dir.exists(dirname(wd))) {
    return(normalizePath(dirname(wd), winslash = "/", mustWork = FALSE))
  }
  return(wd)
}

base_path <- get_project_root()
proc_path <- file.path(base_path, "data/processed")
out_path  <- file.path(base_path, "outputs")

dir.create(out_path, recursive = TRUE, showWarnings = FALSE)

# 2. LOAD DATA -----------------------------------------------------------------
message(">>> Loading ML feature matrix...")

df <- read_csv(file.path(proc_path, "ml_feature_matrix.csv"), show_col_types = FALSE)
df <- df %>% arrange(iso3, year)

target_var <- if ("dea_score" %in% names(df)) {
  "dea_score"
} else if ("sfa_score" %in% names(df)) {
  "sfa_score"
} else {
  "life_exp"
}

df_model <- df %>%
  select(-iso3, -year, -any_of(c("region", "income", "country"))) %>%
  filter(!is.na(.data[[target_var]])) %>%
  mutate(across(where(is.numeric), ~ifelse(is.nan(.x), NA_real_, .x))) %>%
  select(all_of(target_var), where(~is.numeric(.x) && any(!is.na(.x)) && stats::sd(.x, na.rm = TRUE) > 0))

# 3. TIME SERIES CROSS VALIDATION ----------------------------------------------
message(">>> Creating TimeSeries splits...")

ts_splits <- rolling_origin(
  df_model,
  initial = floor(0.7 * nrow(df_model)),
  assess  = floor(0.2 * nrow(df_model)),
  cumulative = TRUE
)

# 4. MODEL FUNCTIONS -----------------------------------------------------------
compute_metrics <- function(truth, pred) {
  valid <- !is.na(truth) & !is.na(pred)
  truth_v <- truth[valid]
  pred_v  <- pred[valid]
  
  rmse_val <- sqrt(mean((truth_v - pred_v)^2))
  mae_val  <- mean(abs(truth_v - pred_v))
  ss_res   <- sum((truth_v - pred_v)^2)
  ss_tot   <- sum((truth_v - mean(truth_v))^2)
  r2_val   <- if (ss_tot > 0) 1 - (ss_res / ss_tot) else NA_real_
  
  tibble(RMSE = rmse_val, MAE = mae_val, R2 = r2_val)
}

# 5. TRAINING LOOP -------------------------------------------------------------
message(">>> Training models (RF & XGBoost)...")

results <- list()
residuals_all <- list()

for (i in seq_along(ts_splits$splits)) {
  split <- ts_splits$splits[[i]]
  
  train_data <- analysis(split)
  test_data  <- assessment(split)
  
  y_train <- train_data[[target_var]]
  y_test  <- test_data[[target_var]]
  
  X_train <- train_data %>% select(-all_of(target_var))
  X_test  <- test_data %>% select(-all_of(target_var))
  
  # ---------------- RANDOM FOREST ----------------
  rf_model <- ranger(
    formula = as.formula(paste(target_var, "~ .")),
    data = train_data,
    num.trees = 300,
    importance = "impurity",
    num.threads = 1,
  )
  
  rf_pred <- predict(rf_model, data = test_data)$predictions
  rf_metrics <- compute_metrics(y_test, rf_pred) %>%
    mutate(model = "RandomForest", split = i)
  rf_resid_var <- var(y_test - rf_pred, na.rm = TRUE)
  
  # ---------------- XGBOOST ----------------
  dtrain <- xgb.DMatrix(data = as.matrix(X_train), label = y_train)
  dtest  <- xgb.DMatrix(data = as.matrix(X_test), label = y_test)
  
  xgb_model <- xgboost(
    data = dtrain,
    nrounds = 200,
    objective = "reg:squarederror",
    verbose = 0
  )
  
  xgb_pred <- predict(xgb_model, dtest)
  xgb_metrics <- compute_metrics(y_test, xgb_pred) %>%
    mutate(model = "XGBoost", split = i)
  xgb_resid_var <- var(y_test - xgb_pred, na.rm = TRUE)
  
  results[[i]] <- bind_rows(rf_metrics, xgb_metrics)
  residuals_all[[i]] <- tibble(
    split = i,
    rf_residual_var = rf_resid_var,
    xgb_residual_var = xgb_resid_var
  )
}

# 6. AGGREGATE RESULTS ---------------------------------------------------------
results_df <- bind_rows(results)
residuals_df <- bind_rows(residuals_all)

write_csv(results_df, file.path(out_path, "model_performance.csv"))
write_csv(residuals_df, file.path(out_path, "residual_variance.csv"))

# 7. FINAL MODEL TRAINING (FULL DATA) ------------------------------------------
message(">>> Training final models on full dataset...")

X <- df_model %>% select(-all_of(target_var))
y <- df_model[[target_var]]

rf_final <- ranger(
  formula = as.formula(paste(target_var, "~ .")),
  data = df_model,
  num.trees = 500,
  importance = "impurity",
    num.threads = 1,
)

rf_importance <- as.data.frame(rf_final$variable.importance) %>%
  rownames_to_column("variable") %>%
  rename(importance = 2)

dtrain_full <- xgb.DMatrix(data = as.matrix(X), label = y)

xgb_final <- xgboost(
  data = dtrain_full,
  nrounds = 300,
  objective = "reg:squarederror",
  verbose = 0
)

xgb_importance <- xgb.importance(model = xgb_final)

write_csv(rf_importance, file.path(out_path, "rf_importance.csv"))
write_csv(xgb_importance, file.path(out_path, "xgb_importance.csv"))

# 8. SHAP VALUES (INTERPRETABILITY) --------------------------------------------
message(">>> Computing SHAP values (XGBoost)...")

shap_values <- fastshap::explain(
  object = xgb_final,
  X = as.data.frame(X),
  pred_wrapper = function(object, newdata) {
    predict(object, xgb.DMatrix(as.matrix(newdata)))
  },
  nsim = 50
)

shap_df <- as.data.frame(shap_values)
write_csv(shap_df, file.path(out_path, "shap_values.csv"))

# 8B. QRF vs LINEAR QUANTILE REGRESSION BENCHMARK (TAU = 0.10, 0.50, 0.90) ----
message(">>> Benchmarking QRF vs Linear Quantile Regression...")

set.seed(2026)
n_obs_total <- nrow(df_model)
train_idx   <- sample(seq_len(n_obs_total), size = floor(0.8 * n_obs_total))
train_q     <- df_model[train_idx, ]
test_q      <- df_model[-train_idx, ]
y_test_q    <- test_q[[target_var]]

qrf_bench <- ranger(
  formula   = as.formula(paste(target_var, "~ .")),
  data      = train_q,
  num.trees = 500,
  quantreg = TRUE,
  num.threads = 1,
)

taus_bench <- c(0.10, 0.50, 0.90)
bench_rows <- list()

for (tau_val in taus_bench) {
  qrf_q_pred <- predict(
    qrf_bench,
    data = test_q,
    type = "quantiles",
    quantiles = tau_val
  )$predictions[, 1]
  
  bench_rows[[length(bench_rows) + 1]] <- compute_metrics(y_test_q, qrf_q_pred) %>%
    mutate(model = "Quantile Regression Forest (QRF)", tau = tau_val)
  
  rq_preds_03 <- setdiff(names(train_q), c(target_var, "dea_raw", "sfa_score"))
  rq_form_03 <- as.formula(paste(target_var, "~", paste(rq_preds_03, collapse = " + ")))
  rq_fit <- tryCatch(
    rq(rq_form_03, data = train_q, tau = tau_val, method = "fn"),
    error = function(e) NULL
  )
  
  if (!is.null(rq_fit)) {
    rq_q_pred <- as.numeric(predict(rq_fit, newdata = test_q))
    bench_rows[[length(bench_rows) + 1]] <- compute_metrics(y_test_q, rq_q_pred) %>%
      mutate(model = "Linear Quantile Regression", tau = tau_val)
  }
}

qrf_vs_qr_df <- bind_rows(bench_rows) %>%
  group_by(model) %>%
  summarise(
    RMSE = round(mean(RMSE, na.rm = TRUE), 3),
    MAE  = round(mean(MAE, na.rm = TRUE), 3),
    R2   = round(mean(R2, na.rm = TRUE), 3),
    .groups = "drop"
  )

write_csv(qrf_vs_qr_df, file.path(out_path, "qrf_vs_linear_qr_metrics.csv"))

# 9. GLOBAL SUMMARY ------------------------------------------------------------
summary_results <- results_df %>%
  group_by(model) %>%
  summarise(
    RMSE_mean = mean(RMSE, na.rm = TRUE),
    MAE_mean  = mean(MAE, na.rm = TRUE),
    R2_mean   = mean(R2, na.rm = TRUE)
  )

write_csv(summary_results, file.path(out_path, "summary_performance.csv"))

message("---------------------------------------------------------------")
message(">>> SUCCESS: Econometric ML Analysis Complete")
message(">>> Outputs saved in /outputs/")
message("---------------------------------------------------------------")
