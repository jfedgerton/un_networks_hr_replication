################################################################################
## MASTER REPLICATION SCRIPT
## Human Rights Consolidation or Fragmentation? A Network Analysis of
## Resolution Sponsorship in the UN Human Rights Council
##
## Edgerton, Pauselli, and Cavero-Sanchez (2025)
##
## This script runs the full pipeline twice:
##   - DATA_YEAR_CUTOFF = 2020 (original published analysis) → archived to output/run_2020/
##   - DATA_YEAR_CUTOFF = 2024 (updated analysis)           → lives at output/ (main)
##
## Final structure:
##   output/            ← 2024 results (main)
##   output/run_2020/   ← 2020 results (archive)
################################################################################

# Set working directory to script location
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  tryCatch({
    setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
  }, error = function(e) {
    args <- commandArgs(trailingOnly = FALSE)
    script_path <- sub("--file=", "", args[grep("--file=", args)])
    if (length(script_path) > 0) setwd(dirname(script_path))
  })
} else {
  args <- commandArgs(trailingOnly = FALSE)
  script_path <- sub("--file=", "", args[grep("--file=", args)])
  if (length(script_path) > 0) setwd(dirname(script_path))
}

cat("========================================\n")
cat("UNHRC Network Analysis Replication\n")
cat("========================================\n\n")

# ==============================================================================
# PACKAGES
# ==============================================================================
required_packages <- c(
  "dplyr", "readxl", "stringr", "tidyr", "purrr",
  "igraph", "ggplot2", "mgcv", "stm", "tm",
  "philentropy", "reshape2", "countrycode"
)

cat("Checking required packages...\n")
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(paste0("Installing ", pkg, "...\n"))
    install.packages(pkg, repos = "https://cran.rstudio.com/")
    library(pkg, character.only = TRUE)
  }
}
cat("All packages loaded.\n\n")

total_start <- Sys.time()

# ==============================================================================
# OUTPUT DIRECTORIES
# All analysis steps write to output/ (flat). After the 2020 pass, everything
# is copied to output/run_2020/ before the 2024 pass overwrites it.
# ==============================================================================
output_subdirs <- c("tables", "figures", "networks", "matrices", "gam_models")

for (d in c("data/processed", paste0("output/", output_subdirs))) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ==============================================================================
# STEP 2: Topic Modeling (BERT — runs ONCE, year-agnostic)
# ==============================================================================
cat("Step 2: Topic Modeling (BERT)\n")
cat(rep("-", 42), "\n", sep = "")

if (file.exists("data/processed/bert_topics_assigned.csv")) {
  cat("  -> Using existing BERT topic assignments\n")
  cat("  -> To re-run BERT: python code/02_bert_topic_model.py\n\n")
} else {
  cat("  -> Running BERT topic model (Python)...\n")
  cat("  -> This may take 20-30 minutes...\n")
  
  python_result <- tryCatch({
    python_cmd <- NULL
    for (cmd in c("python", "python3", "py")) {
      check <- system(paste(cmd, "--version"), ignore.stdout = TRUE, ignore.stderr = TRUE)
      if (check == 0) { python_cmd <- cmd; break }
    }
    if (is.null(python_cmd)) stop("Python not found in PATH")
    system(paste(python_cmd, "code/02_bert_topic_model.py"), intern = FALSE)
  }, error = function(e) {
    cat("\n  ERROR: Could not run Python automatically.\n")
    cat("  Please run manually:  python code/02_bert_topic_model.py\n")
    cat("  Then re-run this R script.\n\n")
    stop("BERT topic modeling failed. See instructions above.")
  })
  
  if (!file.exists("data/processed/bert_topics_assigned.csv")) {
    stop("BERT topic modeling did not produce expected output. Run manually and retry.")
  }
  cat("  -> BERT topic modeling complete\n\n")
}

# ==============================================================================
# HELPER: archive output/ → output/run_YYYY/
# ==============================================================================
archive_output <- function(year) {
  archive_dir <- paste0("output/run_", year)
  dir.create(archive_dir, recursive = TRUE, showWarnings = FALSE)
  
  for (subdir in output_subdirs) {
    src  <- paste0("output/", subdir)
    dest <- paste0(archive_dir, "/", subdir)
    if (dir.exists(src)) {
      if (dir.exists(dest)) unlink(dest, recursive = TRUE)
      file.copy(src, archive_dir, recursive = TRUE)
    }
  }
  cat(paste0("  -> Archived to: output/run_", year, "/\n"))
}

# ==============================================================================
# HELPER: run one full analysis pass for a given year cutoff
# ==============================================================================
run_analysis <- function(year_cutoff) {
  cat("\n")
  cat("========================================\n")
  cat(paste0("Running analysis for 2006-", year_cutoff, "\n"))
  cat("========================================\n\n")
  
  DATA_YEAR_CUTOFF <<- year_cutoff   # make visible to sourced scripts
  run_start <- Sys.time()
  
  cat("Step 0: Data Standardization\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/00_standardize_data.R")
  cat("  -> Complete\n\n")
  
  cat("Step 3: Network Construction\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/03_create_networks.R")
  cat("  -> Expert-coded and BERT-coded networks created\n\n")
  
  cat("Step 4: Network Analysis\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/04_network_analysis.R")
  cat("  -> Louvain modularity and community structure computed\n\n")
  
  cat("Step 5: Statistical Tests\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/05_statistical_tests.R")
  cat("  -> F-tests and Tukey comparisons completed\n\n")
  
  cat("Step 6: Generate Figures\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/06_create_figures.R")
  cat("  -> All figures saved to output/figures/\n\n")
  
  cat("Step 7: Alternative Specifications\n"); cat(rep("-", 42), "\n", sep = "")
  source("code/07_alternative_specs.R")
  cat("  -> Alt-specs figures saved\n\n")
  
  run_time <- difftime(Sys.time(), run_start, units = "mins")
  cat(paste0("  Run time: ", round(run_time, 2), " minutes\n"))
}

# ==============================================================================
# PASS 1: 2020 (original analysis)
# Run → archive to output/run_2020/ → outputs will be overwritten by 2024 pass
# ==============================================================================
run_analysis(2020)
archive_output(2020)

# ==============================================================================
# PASS 2: 2024 (updated analysis — becomes the main output/*)
# ==============================================================================
run_analysis(2024)
# No archiving needed: output/ itself IS the 2024 results

# ==============================================================================
# SUPPLEMENTARY MATERIALS
# Copy supplementary outputs (robustness figures, GAM summaries) to supplementary/
# after both passes complete so supplementary/ reflects the 2024 (main) analysis.
# ==============================================================================
cat("\nCurating supplementary materials...\n")
cat(rep("-", 42), "\n", sep = "")

dir.create("supplementary", showWarnings = FALSE)

# --- Alternative specifications figures (3 community detection algorithms) ---
alt_spec_files <- list.files("output/figures",
                             pattern = "^figure6_alt_specs_.*\\.png$",
                             full.names = TRUE)
if (length(alt_spec_files) > 0) {
  file.copy(alt_spec_files, "supplementary", overwrite = TRUE)
  cat(paste0("  -> Copied ", length(alt_spec_files),
             " alt-specs figure(s) to supplementary/\n"))
} else {
  cat("  WARNING: No figure6_alt_specs_*.png found in output/figures/\n")
}

# --- GAM model summaries ---
if (dir.exists("output/gam_models")) {
  gam_files <- list.files("output/gam_models", full.names = TRUE, recursive = TRUE)
  if (length(gam_files) > 0) {
    dir.create("supplementary/gam_models", showWarnings = FALSE)
    file.copy(gam_files, "supplementary/gam_models", overwrite = TRUE)
    cat(paste0("  -> Copied ", length(gam_files),
               " GAM model file(s) to supplementary/gam_models/\n"))
  }
}

cat("  -> Supplementary materials complete\n\n")

# ==============================================================================
# SUMMARY
# ==============================================================================
total_time <- difftime(Sys.time(), total_start, units = "mins")

cat("\n")
cat("========================================\n")
cat("REPLICATION COMPLETE\n")
cat("========================================\n")
cat(paste0("Total runtime: ", round(total_time, 2), " minutes\n\n"))

cat("Output structure:\n")
cat("  output/            <- 2024 results (main)\n")
cat("  output/run_2020/   <- 2020 results (archive)\n")
cat("  supplementary/     <- Robustness figures + GAM summaries\n\n")

# Report file counts
for (subdir in output_subdirs) {
  n_main    <- length(list.files(paste0("output/", subdir), recursive = TRUE))
  n_archive <- length(list.files(paste0("output/run_2020/", subdir), recursive = TRUE))
  cat(sprintf("  %-15s  main: %d files   run_2020: %d files\n", subdir, n_main, n_archive))
}