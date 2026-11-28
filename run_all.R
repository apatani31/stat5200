# run_all.R
# Reproduces every output from raw data. Run from the repository root:
#   Rscript run_all.R
# First run only: install.packages("renv"); renv::restore()

source("R/00_config.R")
source("R/01_download.R")
# Refinitiv pull runs separately (needs the Workspace app open):
#   .venv\Scripts\python R/01b_pull_refinitiv.py
# 02_clean.R uses its output if present, otherwise falls back to Yahoo.
source("R/02_clean.R")
source("R/03_descriptives.R")
# Models for the final report (paper/final_report.tex reads their output):
source("R/04_persistence.R")    # Model 1: size and persistence
source("R/06_events.R")         # Model 3: devaluations and FX-control events
# Models 2, 4 and 5 use the licensed Refinitiv forwards and CCL rate; they
# are skipped (and the final report will not compile) without that file.
if (file.exists(file.path(PATH_RAW, "refinitiv_fx.csv"))) {
  source("R/05_decomposition.R")  # Model 2: expected depreciation vs access
  source("R/07_predictive.R")     # Model 4: predicting official depreciation
  source("R/08_comparison.R")     # Model 5: vs IMF BTC premium and CCL gap
} else {
  message("data/raw/refinitiv_fx.csv not found: Models 2, 4 and 5 skipped")
}
# The replication of Graf von Luckner, Koepke and Sgherri (2024) is in its
# own repository: https://github.com/apatani31/stat5200_replication
