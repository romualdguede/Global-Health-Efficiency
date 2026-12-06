# ==============================================================================
# Project: Global Health Efficiency - Quantile Trajectories & ML
# Script: scripts/run_reproducible_analysis.R
# Objective: Public Reproducible Execution of Analytical & Diagnostic Scripts
# Repository: https://github.com/romualdguede/Global-Health-Efficiency
# DOI Archive: https://doi.org/10.5281/zenodo.24878098
# ==============================================================================

t0 <- Sys.time()
github_url <- "https://github.com/romualdguede/Global-Health-Efficiency"
zenodo_doi <- "https://doi.org/10.5281/zenodo.24878098"

message(">>> STARTING PUBLIC REPRODUCIBLE ANALYSIS: ", t0)
message(">>> GitHub Repository: ", github_url)
message(">>> Zenodo DOI Archive: ", zenodo_doi)

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, tictoc)

repo_root <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
if (!dir.exists(file.path(repo_root, "scripts")) && basename(repo_root) == "scripts") {
  repo_root <- normalizePath(dirname(repo_root), winslash = "/", mustWork = FALSE)
}

out_dir <- file.path(repo_root, "outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

public_pipeline <- c(
  "02_Clean_and_Merge.R",
  "02_Bis_Feature_Engineering.R",
  "03_Econometric_Analysis.R",
  "04_Robust_Analysis.R",
  "05_Evidence_and_Visualization_of_Results.R"
)

run_log <- list()

for (scr in public_pipeline) {
  scr_path <- file.path(repo_root, "scripts", scr)
  step_t0  <- Sys.time()
  
  if (file.exists(scr_path)) {
    message("\n>>> RUNNING: ", scr)
    tic(scr)
    tryCatch({
      source(scr_path, local = FALSE, echo = FALSE)
      dt <- round(as.numeric(difftime(Sys.time(), step_t0, units = "secs")), 2)
      run_log[[length(run_log) + 1]] <- tibble(script = scr, status = "OK", seconds = dt)
    }, error = function(e) {
      dt <- round(as.numeric(difftime(Sys.time(), step_t0, units = "secs")), 2)
      run_log[[length(run_log) + 1]] <- tibble(script = scr, status = paste("ERROR:", e$message), seconds = dt)
      stop("Halted on ", scr, ": ", e$message)
    })
    toc()
  } else {
    warning(">>> MISSING SCRIPT: ", scr_path)
    run_log[[length(run_log) + 1]] <- tibble(script = scr, status = "MISSING", seconds = 0)
  }
}

write_csv(bind_rows(run_log), file.path(out_dir, "public_pipeline_log.csv"))

capture.output(
  {
    cat("=================================================================\n")
    cat("PUBLIC REPRODUCIBILITY SESSION REPORT\n")
    cat("Timestamp:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
    cat("Seed: 2026\n")
    cat("GitHub Repository:", github_url, "\n")
    cat("Zenodo DOI:", zenodo_doi, "\n")
    cat("=================================================================\n\n")
    print(sessionInfo())
  },
  file = file.path(out_dir, "session_info.txt")
)

message("\n>>> DONE in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2), " min.")
message(">>> Repository: ", github_url, " | DOI: ", zenodo_doi)