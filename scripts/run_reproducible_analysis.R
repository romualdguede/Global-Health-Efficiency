# ==============================================================================
# Script public : scripts/run_reproducible_analysis.R
# Objectif : Exécuter la chaîne analytique publique et tracer sessionInfo()
# ==============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, here)

repo_root <- tryCatch(here::here(), error = function(e) getwd())
if (!dir.exists(file.path(repo_root, "scripts")) && dir.exists("../scripts")) {
  repo_root <- normalizePath("..")
}

out_dir <- file.path(repo_root, "outputs")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

public_scripts <- c(
  "02_Clean_and_Merge.R",
  "02_Bis_Feature_Engineering.R",
  "03_Econometric_Analysis.R",
  "04_Robust_Analysis.R",
  "05_Evidence_and_Visualization_of_Results.R"
)

for (s in public_scripts) {
  p <- file.path(repo_root, "scripts", s)
  if (file.exists(p)) {
    message(">>> Running public script: ", s)
    source(p, local = FALSE, echo = FALSE)
  }
}

capture.output(
  {
    cat("Reproducibility Session Report\n")
    cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
    cat("Seed: 2026\n\n")
    print(sessionInfo())
  },
  file = file.path(out_dir, "session_info.txt")
)