# ==============================================================================
# Project: Global Health Efficiency
# Script: 02_Clean_and_Merge.R
# Objective: Ultra-Robust Cleaning, Imputation Diagnostics, and Efficiency Modeling
# ==============================================================================

# 1. SETUP & PORTABLE PATH LOGIC -----------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, countrycode, missForest, zoo, Benchmarking, frontier, here)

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
raw_path  <- file.path(base_path, "data/raw")
proc_path <- file.path(base_path, "data/processed")
out_path  <- file.path(base_path, "outputs")

if (!dir.exists(proc_path)) dir.create(proc_path, recursive = TRUE)
if (!dir.exists(out_path))  dir.create(out_path, recursive = TRUE)

# 2. DATA LOADING & ADAPTIVE CLEANING ------------------------------------------
message(">>> Loading and Harmonizing Data...")

df_wdi <- read_csv(file.path(raw_path, "wb_wdi_raw.csv"), show_col_types = FALSE)
df_who <- read_csv(file.path(raw_path, "who_gho_raw.csv"), show_col_types = FALSE)

# ROBUST WHO CLEANING:
# Pick the most 'representative' row for each country-year-indicator
df_who_clean <- df_who %>%
  rename(iso3 = SpatialDim, year = TimeDim) %>%
  mutate(NumericValue = coalesce(NumericValue, as.numeric(Value))) %>%
  filter(!is.na(NumericValue)) %>%
  mutate(is_total = ifelse(str_detect(tolower(coalesce(Dim1, "")), "btsx|total|all"), 1, 0)) %>%
  arrange(iso3, year, IndicatorCode, desc(is_total)) %>%
  group_by(iso3, year, IndicatorCode) %>%
  slice(1) %>%
  ungroup() %>%
  select(iso3, year, IndicatorCode, NumericValue) %>%
  pivot_wider(names_from = IndicatorCode, values_from = NumericValue)

# DYNAMIC RENAMING
mapping <- c(
  "health_exp_pc"      = "GHED_CHE_PC_PPP_SHA2011",
  "life_expectancy"    = "WHOSIS_000001",
  "physicians_density" = "HRH_26"
)

existing_cols <- colnames(df_who_clean)
rename_list <- mapping[mapping %in% existing_cols]
df_who_clean <- df_who_clean %>% rename(any_of(rename_list))

# Clean WDI
df_wdi_clean <- df_wdi %>%
  mutate(iso3 = countrycode(iso3c, origin = "iso3c", destination = "iso3c")) %>%
  filter(!is.na(iso3)) %>%
  select(any_of(c("iso3", "year", "gdp_pc", "edu_exp", "water_acc", "urban_pop")))

# Merge on complete balanced country-year grid (2000-2025) so missingness is explicit
all_countries <- sort(unique(c(df_wdi_clean$iso3, df_who_clean$iso3)))
panel_grid    <- expand_grid(iso3 = all_countries, year = 2000:2025)

df_merged <- panel_grid %>%
  left_join(df_wdi_clean, by = c("iso3", "year")) %>%
  left_join(df_who_clean, by = c("iso3", "year"))

# 3. MISSING DATA DIAGNOSTICS & HANDLING (Interpolation + MissForest) ----------
message(">>> Computing Missingness Diagnostics & Handling Missing Data...")

analysis_vars <- setdiff(colnames(df_merged), c("iso3", "year"))

# 3A. Missingness rates BEFORE any imputation (raw observed availability)
missing_raw_by_year <- df_merged %>%
  group_by(year) %>%
  summarise(
    n_countries = n(),
    across(
      all_of(analysis_vars),
      list(
        n_obs       = ~sum(!is.na(.)),
        n_missing   = ~sum(is.na(.)),
        pct_imputed = ~round(mean(is.na(.)) * 100, 2)
      ),
      .names = "{.col}__{.fn}"
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -c(year, n_countries),
    names_to = c("variable", "metric"),
    names_sep = "__"
  ) %>%
  pivot_wider(names_from = metric, values_from = value) %>%
  mutate(stage = "Raw_Pre_Imputation")

# 3B. Intra-country linear interpolation
df_interp <- df_merged %>%
  group_by(iso3) %>%
  arrange(year) %>%
  mutate(across(where(is.numeric), ~na.approx(., na.rm = FALSE))) %>%
  ungroup()

missing_post_interp_by_year <- df_interp %>%
  group_by(year) %>%
  summarise(
    n_countries = n(),
    across(
      all_of(analysis_vars),
      list(
        n_obs       = ~sum(!is.na(.)),
        n_missing   = ~sum(is.na(.)),
        pct_imputed = ~round(mean(is.na(.)) * 100, 2)
      ),
      .names = "{.col}__{.fn}"
    ),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -c(year, n_countries),
    names_to = c("variable", "metric"),
    names_sep = "__"
  ) %>%
  pivot_wider(names_from = metric, values_from = value) %>%
  mutate(stage = "Post_Linear_Interpolation_Pre_MissForest")

imputation_diagnostics <- bind_rows(missing_raw_by_year, missing_post_interp_by_year)
write_csv(imputation_diagnostics, file.path(out_path, "imputation_diagnostics_by_year.csv"))

# Specific 2025 imputation breakdown table for the manuscript
imputation_summary_2025 <- imputation_diagnostics %>%
  filter(year == 2025) %>%
  arrange(stage, desc(pct_imputed))

write_csv(imputation_summary_2025, file.path(out_path, "imputation_summary_2025.csv"))

# 3C. MissForest for remaining gaps (explicit parameters for reproducibility)
mf_ntree   <- 100
mf_maxiter <- 10

df_to_imp <- df_interp %>% select(-iso3, -year)
set.seed(2026)
imp_res <- missForest(
  xmis    = as.data.frame(df_to_imp),
  ntree   = mf_ntree,
  maxiter = mf_maxiter,
  verbose = FALSE
)

df_final <- as_tibble(imp_res$ximp) %>%
  mutate(iso3 = df_interp$iso3, year = df_interp$year)

# Log MissForest OOB imputation error and hyperparameters
oob_log <- tibble(
  parameter_or_metric = c("ntree", "maxiter", "seed", names(imp_res$OOBerror)),
  value               = c(mf_ntree, mf_maxiter, 2026, as.numeric(imp_res$OOBerror))
)
write_csv(oob_log, file.path(out_path, "missforest_oob_error.csv"))

# 4. EFFICIENCY (DEA & SFA + SENSITIVITY + NO-IMPUTATION SCENARIO) -------------
message(">>> Computing Efficiency Scores & Frontier Diagnostics...")

compute_eff_core <- function(d, rts = "vrs", orientation = "out",
                             run_boot = TRUE, n1 = 200, n2 = 1000) {
  potential_inputs <- c("gdp_pc", "health_exp_pc", "edu_exp")
  available_inputs <- potential_inputs[potential_inputs %in% colnames(d)]
  
  if (!"life_expectancy" %in% colnames(d) || length(available_inputs) == 0) {
    return(d %>% mutate(
      dea_score = NA_real_,
      dea_raw   = NA_real_,
      dea_bc    = NA_real_,
      sfa_score = NA_real_
    ))
  }
  
  req_cols <- c("life_expectancy", available_inputs)
  d_valid  <- d %>% filter(if_all(all_of(req_cols), ~!is.na(.)))
  
  if (nrow(d_valid) <= (length(available_inputs) + 2)) {
    return(d %>% mutate(
      dea_score = NA_real_,
      dea_raw   = NA_real_,
      dea_bc    = NA_real_,
      sfa_score = NA_real_
    ))
  }
  
  d_clean <- d_valid %>%
    mutate(across(all_of(req_cols), ~pmax(as.numeric(.), 1e-6)))
  
  x <- as.matrix(d_clean %>% select(all_of(available_inputs)))
  y <- as.matrix(d_clean %>% select(life_expectancy))
  
  # Raw DEA score
  dea_res <- Benchmarking::dea(x, y, RTS = rts, ORIENTATION = orientation)
  raw_vec <- as.vector(dea_res$eff)
  
  # Simar-Wilson double-bootstrap bias-corrected score
  bc_vec <- rep(NA_real_, nrow(d_clean))
  if (isTRUE(run_boot)) {
    boot_res <- tryCatch(
      Benchmarking::dea.boot(x, y, NREP = n2, RTS = rts, ORIENTATION = orientation),
      error = function(e) NULL
    )
    if (!is.null(boot_res) && !is.null(boot_res$eff.bc)) {
      bc_vec <- as.vector(boot_res$eff.bc)
    }
  }
  
  # SFA score
  sfa_formula <- as.formula(paste(
    "log(life_expectancy) ~",
    paste(paste0("log(", available_inputs, ")"), collapse = " + ")
  ))
  
  sfa_score <- tryCatch({
    sfa_mod <- frontier::sfa(sfa_formula, data = d_clean)
    as.vector(frontier::efficiencies(sfa_mod))
  }, error = function(e) NA_real_)
  
  primary_dea <- if (any(!is.na(bc_vec))) bc_vec else raw_vec
  
  scored_sub <- d_clean %>%
    select(iso3) %>%
    mutate(
      dea_score = primary_dea,
      dea_raw   = raw_vec,
      dea_bc    = bc_vec,
      sfa_score = if (length(sfa_score) == nrow(d_clean)) sfa_score else NA_real_
    )
  
  d %>% left_join(scored_sub, by = "iso3")
}

# 4A. Primary specification on imputed dataset (Output-oriented VRS + Simar-Wilson)
set.seed(2026)
df_master <- df_final %>%
  group_by(year) %>%
  group_modify(~compute_eff_core(.x, rts = "vrs", orientation = "out",
                                 run_boot = TRUE, n1 = 200, n2 = 1000)) %>%
  ungroup()

# 4B. Non-imputed observed-only scenario
message(">>> Re-estimating Frontier on Non-Imputed Observed Data...")
set.seed(2026)
df_no_imp <- df_merged %>%
  group_by(year) %>%
  group_modify(~compute_eff_core(.x, rts = "vrs", orientation = "out",
                                 run_boot = TRUE, n1 = 200, n2 = 1000)) %>%
  ungroup()

write_csv(df_no_imp, file.path(proc_path, "master_database_no_imputation.csv"))

summarise_frontier <- function(data_in, label) {
  data_in %>%
    group_by(year) %>%
    summarise(
      dataset              = label,
      n_complete_obs       = sum(!is.na(dea_raw)),
      mean_dea_raw         = mean(dea_raw, na.rm = TRUE),
      sd_dea_raw           = sd(dea_raw, na.rm = TRUE),
      mean_dea_bc          = mean(dea_bc, na.rm = TRUE),
      sd_dea_bc            = sd(dea_bc, na.rm = TRUE),
      pct_near_frontier_bc = mean(dea_bc >= 0.999, na.rm = TRUE) * 100,
      mean_sfa             = mean(sfa_score, na.rm = TRUE),
      .groups = "drop"
    )
}

no_imputation_comparison <- bind_rows(
  summarise_frontier(df_master, "Imputed_Full_Panel"),
  summarise_frontier(df_no_imp, "Non_Imputed_Observed_Only")
) %>%
  arrange(year, dataset)

write_csv(no_imputation_comparison, file.path(out_path, "no_imputation_comparison.csv"))

# 4C. Sensitivity grid across orientation (out vs in) and returns to scale (vrs vs crs)
spec_grid <- expand_grid(
  orientation = c("out", "in"),
  rts         = c("vrs", "crs")
)

sensitivity_list <- list()
for (idx_row in seq_len(nrow(spec_grid))) {
  ori_val <- spec_grid$orientation[idx_row]
  rts_val <- spec_grid$rts[idx_row]
  set.seed(2026 + idx_row)
  
  tmp_df <- df_final %>%
    group_by(year) %>%
    group_modify(~compute_eff_core(.x, rts = rts_val, orientation = ori_val,
                                   run_boot = FALSE)) %>%
    ungroup() %>%
    mutate(orientation = ori_val, rts = rts_val)
  
  sensitivity_list[[idx_row]] <- tmp_df
}

df_sensitivity <- bind_rows(sensitivity_list)
write_csv(df_sensitivity, file.path(proc_path, "dea_sensitivity_specs.csv"))

annual_diagnostics <- summarise_frontier(df_master, "Imputed_Full_Panel")
write_csv(annual_diagnostics, file.path(out_path, "dea_annual_diagnostics.csv"))

# 5. EXPORT --------------------------------------------------------------------
if (!"health_exp_pc" %in% colnames(df_master)) {
  warning("NOTE: 'health_exp_pc' was not found in the source data. Scores were calculated using available inputs.")
}

write_csv(df_master, file.path(proc_path, "master_database.csv"))

message("---------------------------------------------------------------")
message(">>> SUCCESS: master_database.csv, imputation & no-imputation diagnostics created.")
message(">>> Rows: ", nrow(df_master), " | Columns: ", ncol(df_master))
message("---------------------------------------------------------------")
