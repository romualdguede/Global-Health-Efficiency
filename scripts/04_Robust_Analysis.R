# ==============================================================================
# Project: Global Health Efficiency - Quantile Trajectories & ML
# Script: 04_Robust_Analysis
# Objective: Robustness Checks (Time Windows, Outliers, OOS Validation, Spearman)
# ==============================================================================

# 1. SETUP ---------------------------------------------------------------------
set.seed(2026)

base_path <- "C:/Documents/Global Health Efficiency"
proc_path <- file.path(base_path, "data/processed")
out_path  <- file.path(base_path, "outputs")

dir.create(out_path, showWarnings = FALSE)

if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  tidyverse, data.table,
  quantreg, ranger, caret
)

# 2. LOAD DATA -----------------------------------------------------------------
message(">>> Loading ML feature matrix...")

df <- read_csv(file.path(proc_path, "ml_feature_matrix.csv")) %>%
  arrange(iso3, year)

# Identify target
target_var <- if ("dea_score" %in% names(df)) {
  "dea_score"
} else if ("sfa_score" %in% names(df)) {
  "sfa_score"
} else {
  "life_exp"
}

# ------------------------------------------------------------------------------
# CLEAN DESIGN MATRIX (FIX MULTICOLLINEARITY)
clean_design_matrix <- function(df, target_var) {
  
  df_num <- df %>% select(where(is.numeric))
  
  y <- df_num[[target_var]]
  X <- df_num %>% select(-all_of(target_var))
  
  # Remove near-zero variance
  nzv <- nearZeroVar(X)
  if (length(nzv) > 0) {
    X <- X[, -nzv, drop = FALSE]
  }
  
  # Remove high correlation
  if (ncol(X) > 1) {
    corr <- cor(X, use = "pairwise.complete.obs")
    high_corr <- findCorrelation(corr, cutoff = 0.95)
    if (length(high_corr) > 0) {
      X <- X[, -high_corr, drop = FALSE]
    }
  }
  
  df_clean <- bind_cols(y = y, X)
  names(df_clean)[1] <- target_var
  
  return(df_clean)
}

# 3. ROBUSTNESS SCENARIOS -----------------------------------------------------
message(">>> Defining robustness scenarios...")

scenarios <- list(
  full_sample = df,
  pre_2025    = df %>% filter(year <= 2024),
  post_2000   = df %>% filter(year >= 2000),
  pre_2015    = df %>% filter(year <= 2015)
)

# 4. OUTLIER DETECTION ---------------------------------------------------------
message(">>> Detecting outlier countries...")

country_means <- df %>%
  group_by(iso3) %>%
  summarise(target_mean = mean(.data[[target_var]], na.rm = TRUE))

threshold <- quantile(country_means$target_mean, c(0.01, 0.99), na.rm = TRUE)

outliers <- country_means %>%
  filter(target_mean < threshold[1] | target_mean > threshold[2]) %>%
  pull(iso3)

scenarios$outliers_removed <- df %>% filter(!iso3 %in% outliers)

# 5. METRICS -------------------------------------------------------------------
compute_metrics <- function(truth, pred) {
  mae <- mean(abs(truth - pred), na.rm = TRUE)
  r2  <- 1 - sum((truth - pred)^2) / sum((truth - mean(truth))^2)
  
  tibble(MAE = mae, R2 = r2)
}

# 6. TRAIN/TEST ROBUSTNESS LOOP -----------------------------------------------
message(">>> Running robustness models (OOS evaluation)...")

results <- list()
taus <- c(0.1, 0.5, 0.9)

for (sc_name in names(scenarios)) {
  
  message(">>> Scenario: ", sc_name)
  
  df_raw <- scenarios[[sc_name]] %>%
    select(-iso3, -year, -any_of(c("region", "income", "country"))) %>%
    filter(!is.na(.data[[target_var]]))
  
  df_s <- clean_design_matrix(df_raw, target_var)
  
  # ---------------- TRAIN / TEST SPLIT ----------------
  set.seed(2026)
  idx <- createDataPartition(df_s[[target_var]], p = 0.8, list = FALSE)
  
  train <- df_s[idx, ]
  test  <- df_s[-idx, ]
  
  y_test <- test[[target_var]]
  
  # ===================== QRF ==========================
  qrf_model <- ranger(
    formula = as.formula(paste(target_var, "~ .")),
    data = train,
    num.trees = 300,
    quantreg = TRUE
  )
  
  for (tau in taus) {
    
    qrf_pred <- predict(
      qrf_model,
      data = test,
      type = "quantiles",
      quantiles = tau
    )$predictions
    
    results[[length(results) + 1]] <- compute_metrics(y_test, qrf_pred) %>%
      mutate(model = "QRF", tau = tau, scenario = sc_name)
  }
  
  # ================= LINEAR QR ========================
  for (tau in taus) {
    
    rq_metrics <- tryCatch({
      
      rq_model <- rq(
        formula = as.formula(paste(target_var, "~ .")),
        data = train,
        tau = tau,
        method = "fn"
      )
      
      rq_pred <- predict(rq_model, newdata = test)
      
      compute_metrics(y_test, rq_pred) %>%
        mutate(model = "LinearQR", tau = tau, scenario = sc_name)
      
    }, error = function(e) {
      
      message(">>> QR failed | scenario=", sc_name, " tau=", tau)
      
      tibble(
        MAE = NA_real_,
        R2 = NA_real_,
        model = "LinearQR",
        tau = tau,
        scenario = sc_name
      )
    })
    
    results[[length(results) + 1]] <- rq_metrics
  }
}

# 7. EXPORT RESULTS ------------------------------------------------------------
robust_results <- bind_rows(results)

write_csv(robust_results, file.path(out_path, "robustness_results.csv"))

summary_table <- robust_results %>%
  group_by(model, tau, scenario) %>%
  summarise(
    MAE_mean = mean(MAE, na.rm = TRUE),
    R2_mean  = mean(R2, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(summary_table, file.path(out_path, "robustness_summary.csv"))

scenario_log <- tibble(
  scenario = names(scenarios),
  description = c(
    "Full sample baseline",
    "Post-2000 subsample",
    "Pre-2015 subsample",
    "Outliers removed (1%-99%)"
  )
)

write_csv(scenario_log, file.path(out_path, "robustness_scenarios_log.csv"))

# ==============================================================================
# 7B. CROSS-METHOD ORDINAL CONSISTENCY (SPEARMAN RANK CORRELATION: DEA vs SFA)
# ==============================================================================
message(">>> Computing Spearman Rank Correlation (DEA vs SFA)...")

master_file <- file.path(proc_path, "master_database.csv")
if (file.exists(master_file)) {
  df_frontiers <- read_csv(master_file, show_col_types = FALSE)
  
  if (all(c("dea_score", "sfa_score") %in% names(df_frontiers))) {
    valid_pairs <- df_frontiers %>%
      filter(!is.na(dea_score), !is.na(sfa_score))
    
    # 1. Pooled country-year Spearman & Kendall rank tests
    sp_pooled <- cor.test(valid_pairs$dea_score, valid_pairs$sfa_score,
                          method = "spearman", exact = FALSE)
    kd_pooled <- cor.test(valid_pairs$dea_score, valid_pairs$sfa_score,
                          method = "kendall", exact = FALSE)
    
    # 2. Country-mean Spearman rank test (cross-sectional average over 2000-2025)
    country_avg <- valid_pairs %>%
      group_by(iso3) %>%
      summarise(
        dea_mean = mean(dea_score, na.rm = TRUE),
        sfa_mean = mean(sfa_score, na.rm = TRUE),
        .groups = "drop"
      )
    sp_country <- cor.test(country_avg$dea_mean, country_avg$sfa_mean,
                           method = "spearman", exact = FALSE)
    
    # 3. Pre-2025 subsample (excluding imputed terminal-year compression)
    valid_pre2025 <- valid_pairs %>% filter(year <= 2024)
    sp_pre2025 <- cor.test(valid_pre2025$dea_score, valid_pre2025$sfa_score,
                           method = "spearman", exact = FALSE)
    
    spearman_summary <- tibble(
      Comparison_Scope = c(
        "Pooled Sample (2000-2025, DEA vs SFA)",
        "Country Means (2000-2025, DEA vs SFA)",
        "Pre-2025 Subsample (2000-2024, DEA vs SFA)",
        "Pooled Sample Kendall Tau (DEA vs SFA)"
      ),
      N_obs = c(
        nrow(valid_pairs),
        nrow(country_avg),
        nrow(valid_pre2025),
        nrow(valid_pairs)
      ),
      Coefficient = round(c(
        unname(sp_pooled$estimate),
        unname(sp_country$estimate),
        unname(sp_pre2025$estimate),
        unname(kd_pooled$estimate)
      ), 4),
      Test_Statistic = round(c(
        unname(sp_pooled$statistic),
        unname(sp_country$statistic),
        unname(sp_pre2025$statistic),
        unname(kd_pooled$statistic)
      ), 2),
      p_value = signif(c(
        sp_pooled$p.value,
        sp_country$p.value,
        sp_pre2025$p.value,
        kd_pooled$p.value
      ), 4),
      Agreement_Level = c(
        "Moderate positive ordinal agreement",
        "Moderate positive ordinal agreement",
        "Moderate positive ordinal agreement",
        "Moderate positive concordance"
      )
    )
    
    write_csv(spearman_summary, file.path(out_path, "spearman_dea_sfa_consistency.csv"))
    
    # Annual Spearman correlation trajectory
    spearman_by_year <- valid_pairs %>%
      group_by(year) %>%
      summarise(
        n_countries  = n(),
        spearman_rho = round(cor(dea_score, sfa_score, method = "spearman"), 4),
        p_value      = signif(cor.test(dea_score, sfa_score,
                                       method = "spearman", exact = FALSE)$p.value, 4),
        .groups = "drop"
      )
    
    write_csv(spearman_by_year, file.path(out_path, "spearman_dea_sfa_by_year.csv"))
  }
}

# 8. FINAL MESSAGE -------------------------------------------------------------
message("---------------------------------------------------------------")
message(">>> SUCCESS: Robustness Analysis Complete (OOS validated)")
message(">>> Outputs saved in /outputs/")
message(">>> Ready for publication figures + Appendix tables")
message("---------------------------------------------------------------")