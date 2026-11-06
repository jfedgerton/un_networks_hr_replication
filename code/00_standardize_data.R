################################################################################
## 00_standardize_data.R
## Standardizes and combines UNHRC resolution data from 2006-2024
## Creates a unified dataset for network analysis
##
## PURPOSE:
## This script merges two different datasets with different structures into
## a consistent format for downstream analysis. The 2006-2020 data uses numeric
## topic codes that must be mapped to text labels, while 2021-2024 data already
## has text labels.
##
## Input files:
##   - data/raw/unhrc_resolutions_2006_2020.rds (3226 rows)
##   - data/raw/unhrc_resolutions_2021_2024.rds (377 rows)
##   - data/raw/topics.xlsx (82 topic codes with aggregated labels)
##
## Output:
##   - data/processed/combined_resolution_data.rds
##   - data/processed/bert_topic_model_data.csv
##   - data/processed/country_lookup.rds
##   - output/tables/table1_resolution_counts.csv
################################################################################

# Load required libraries
library(dplyr)
library(readxl)
library(stringr)
library(tidyr)

cat("=" , rep("=", 70), "\n", sep = "")
cat("UNHRC Resolution Data Standardization\n")
cat("=" , rep("=", 70), "\n\n", sep = "")

# Load utility functions for country name standardization
source("utils/country_standardization.R")

# ==============================================================================
# STEP 1: Load Raw Data
# ==============================================================================

cat("STEP 1: Loading raw data files...\n")

# -----------------------------------------------------------------------------
# 2006-2020 Dataset Structure:
# - 3226 UNHRC resolutions
# - topic1: PRIMARY numeric topic code (e.g., 153, 156, 164...)
#   - Has 2689/3226 values (83% coverage)
#   - Must be mapped to text labels via topics.xlsx lookup
# - topic2, topic3, topic4: additional topic codes (sparser)
# - sponsor_all, cosponsor_all: comma-separated country names
# -----------------------------------------------------------------------------
data_2006_2020 <- readRDS("data/raw/unhrc_resolutions_2006_2020.rds")
cat("  2006-2020 data: ", nrow(data_2006_2020), " rows\n", sep = "")
cat("  Columns: ", paste(names(data_2006_2020), collapse = ", "), "\n", sep = "")

# -----------------------------------------------------------------------------
# 2021-2024 Dataset Structure:
# - 377 UNHRC resolutions from sessions 46-57
# - topic2: Already contains TEXT labels (not numeric codes)
#   - e.g., "Country", "Physical Integrity", "Israel/Palestine"
# - sponsors1, sponsors2: sponsor countries
# - cosponsors1: cosponsor countries
# -----------------------------------------------------------------------------
data_2021_2024 <- readRDS("data/raw/unhrc_resolutions_2021_2024.rds")
cat("  2021-2024 data: ", nrow(data_2021_2024), " rows\n", sep = "")
cat("  Columns: ", paste(names(data_2021_2024), collapse = ", "), "\n", sep = "")

# -----------------------------------------------------------------------------
# Topics Lookup Table:
# Maps numeric codes to human-readable topic labels
# - code: numeric topic code (e.g., 153 = Afghanistan)
# - topic: specific topic name
# - agg_topic: aggregated category (7 categories used in analysis)
#   Categories: Country, Physical Integrity, Minorities, Civil/Political,
#               Social/Economic, Israel-Palestine, Cross-Cutting
# -----------------------------------------------------------------------------
topics_lookup <- readxl::read_xlsx("data/raw/topics.xlsx")
cat("  Topics lookup: ", nrow(topics_lookup), " entries\n", sep = "")

# Verify the lookup loaded correctly
if (!is.data.frame(topics_lookup)) {
  stop("ERROR: topics.xlsx did not load as a data frame")
}

# ==============================================================================
# STEP 2: Create Topic Code to Label Mapping
# ==============================================================================

cat("\nSTEP 2: Creating topic mappings...\n")

# The 7 aggregated topic categories used in the analysis
agg_topics <- unique(topics_lookup$agg_topic)
cat("  Aggregated topic categories (", length(agg_topics), "):\n", sep = "")
for (topic in agg_topics) {
  cat("    - ", topic, "\n", sep = "")
}

# Create lookup table: numeric code -> aggregated topic label
# Use distinct to handle any duplicate codes (keep first mapping)
topic_code_lookup <- topics_lookup %>%
  dplyr::select(code, agg_topic) %>%
  dplyr::distinct(code, .keep_all = TRUE)

cat("  Created lookup with ", nrow(topic_code_lookup), " unique codes\n", sep = "")

# ==============================================================================
# STEP 3: Process 2006-2020 Data
# ==============================================================================

cat("\nSTEP 3: Processing 2006-2020 data...\n")

# Report topic1 coverage (this determines how many resolutions get labels)
topic1_coverage <- sum(!is.na(data_2006_2020$topic1))
cat("  topic1 coverage: ", topic1_coverage, "/", nrow(data_2006_2020),
    " (", round(100*topic1_coverage/nrow(data_2006_2020), 1), "%)\n", sep = "")
cat("  Note: Resolutions without topic1 will be labeled 'Uncoded'\n")

# Standardize 2006-2020 data
processed_2006_2020 <- data_2006_2020 %>%
  dplyr::mutate(
    # Use 'resolution' column as unique ID (format: a-hrc-res-1-1, etc.)
    id = as.character(resolution),
    year = as.integer(year),
    title = as.character(title),
    text = as.character(text),
    # Convert topic1 to numeric for joining with lookup table
    topic_code = as.numeric(topic1)
  ) %>%
  # Join with topic lookup to convert code -> aggregated label
  dplyr::left_join(topic_code_lookup, by = c("topic_code" = "code")) %>%
  dplyr::mutate(
    # Use aggregated topic label; resolutions without a code become "Uncoded"
    topic_text = ifelse(is.na(agg_topic), "Uncoded", agg_topic),
    # Standardize sponsor country names using utility function
    sponsors_all = fix_sponsor_string(sponsor_all),
    cosponsors_all = fix_sponsor_string(cosponsor_all)
  ) %>%
  # Remove any duplicates (keep first occurrence of each resolution ID)
  dplyr::distinct(id, .keep_all = TRUE) %>%
  # Select only the columns needed for analysis
  dplyr::select(id, title, year, text, topic_text, sponsors_all, cosponsors_all)

cat("  After processing: ", nrow(processed_2006_2020), " unique resolutions\n", sep = "")
cat("  Topic distribution:\n")
print(table(processed_2006_2020$topic_text))

# ==============================================================================
# STEP 4: Process 2021-2024 Data
# ==============================================================================

cat("\nSTEP 4: Processing 2021-2024 data...\n")

# Note: 2021-2024 data already has TEXT topic labels in topic2 column
# No code-to-label mapping needed
cat("  topic2 values in 2021-2024 (already text labels):\n")
print(table(data_2021_2024$topic2))

# Standardize 2021-2024 data to match 2006-2020 structure
processed_2021_2024 <- data_2021_2024 %>%
  dplyr::mutate(
    # Create unique ID: "session_resolution" (e.g., "46_1", "57_15")
    id = paste0(session2, "_", resol),
    year = as.integer(year),
    title = as.character(title),
    text = as.character(text),
    # Standardize topic text:
    # - "Israel/Palestine" -> "Israel-Palestine" for consistency
    # - NA -> "Uncoded"
    topic_text = gsub("Israel/Palestine", "Israel-Palestine", topic2),
    topic_text = ifelse(is.na(topic_text), "Uncoded", topic_text),
    # Combine sponsor columns (sponsors1 and sponsors2)
    sponsor_all_raw = paste(
      coalesce(sponsors1, ""),
      coalesce(sponsors2, ""),
      sep = ", "
    ),
    # Clean up leading/trailing commas
    sponsor_all_raw = stringr::str_trim(gsub("^,\\s*|\\s*,$", "", sponsor_all_raw)),
    sponsors_all = fix_sponsor_string(sponsor_all_raw),
    cosponsors_all = fix_sponsor_string(coalesce(cosponsors1, ""))
  ) %>%
  dplyr::select(id, title, year, text, topic_text, sponsors_all, cosponsors_all)

cat("  After processing: ", nrow(processed_2021_2024), " resolutions\n", sep = "")

# ==============================================================================
# STEP 5: Combine Datasets
# ==============================================================================

cat("\nSTEP 5: Combining datasets...\n")

# Stack both datasets vertically
combined_data <- dplyr::bind_rows(processed_2006_2020, processed_2021_2024)

# Final cleanup: ensure consistent topic naming across all data
combined_data <- combined_data %>%
  dplyr::mutate(
    # Ensure Israel/Palestine -> Israel-Palestine everywhere
    topic_text = gsub("Israel/Palestine", "Israel-Palestine", topic_text)
  )

# Apply year cutoff if set by run_all.R (DATA_YEAR_CUTOFF variable)
# This allows running the analysis on 2006-2020 (original) or 2006-2024 (updated)
if (exists("DATA_YEAR_CUTOFF")) {
  n_before_cutoff <- nrow(combined_data)
  combined_data <- combined_data %>% dplyr::filter(year <= DATA_YEAR_CUTOFF)
  n_removed <- n_before_cutoff - nrow(combined_data)
  if (n_removed > 0) {
    cat("  Applied year cutoff: keeping years <=", DATA_YEAR_CUTOFF,
        "(removed", n_removed, "resolutions from later years)\n")
  }
}

cat("  Combined dataset: ", nrow(combined_data), " resolutions\n", sep = "")
cat("  Year range: ", min(combined_data$year, na.rm = TRUE), "-",
    max(combined_data$year, na.rm = TRUE), "\n", sep = "")

# Report final topic distribution
cat("\n  FINAL TOPIC DISTRIBUTION:\n")
topic_dist <- as.data.frame(table(combined_data$topic_text))
names(topic_dist) <- c("Topic", "Count")
topic_dist <- topic_dist %>% dplyr::arrange(dplyr::desc(Count))
print(topic_dist)

# Calculate coded vs uncoded statistics
total_coded <- sum(topic_dist$Count[topic_dist$Topic != "Uncoded"])
total_uncoded <- sum(topic_dist$Count[topic_dist$Topic == "Uncoded"])
cat("\n  Coded resolutions: ", total_coded, " (",
    round(100*total_coded/nrow(combined_data), 1), "%)\n", sep = "")
cat("  Uncoded resolutions: ", total_uncoded, " (",
    round(100*total_uncoded/nrow(combined_data), 1), "%)\n", sep = "")

# ==============================================================================
# STEP 6: Build Country Lookup
# ==============================================================================

cat("\nSTEP 6: Building country name standardization lookup...\n")

# Extract all unique country names from sponsor and cosponsor columns
# This handles variations like "USA", "United States", "U.S.A." etc.
all_sponsors <- c(
  unlist(stringr::str_split(combined_data$sponsors_all, ",\\s*")),
  unlist(stringr::str_split(combined_data$cosponsors_all, ",\\s*"))
)
all_sponsors <- unique(tolower(stringr::str_trim(all_sponsors)))
all_sponsors <- all_sponsors[all_sponsors != "" & !is.na(all_sponsors)]

# Build lookup table using countrycode package
country_lookup <- build_country_lookup(all_sponsors)
cat("  Found ", nrow(country_lookup), " unique country name variants\n", sep = "")

# ==============================================================================
# STEP 7: Save Outputs
# ==============================================================================

cat("\nSTEP 7: Saving processed data...\n")

# Create output directories
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# Save main combined dataset (RDS preserves all R metadata)
saveRDS(combined_data, "data/processed/combined_resolution_data.rds")
cat("  Saved: data/processed/combined_resolution_data.rds\n")

# Save country lookup for use in network creation
saveRDS(country_lookup, "data/processed/country_lookup.rds")
cat("  Saved: data/processed/country_lookup.rds\n")

# Export data for BERT topic modeling (Python script)
# Only include resolutions with non-empty text
bert_input <- combined_data %>%
  dplyr::select(id, title, year, text) %>%
  dplyr::filter(!is.na(text) & text != "")

write.csv(bert_input, "data/processed/bert_topic_model_data.csv", row.names = FALSE)
cat("  Saved: data/processed/bert_topic_model_data.csv (", nrow(bert_input), " rows)\n", sep = "")

# Create summary table (Table 1 in paper)
# Shows resolution counts by topic and year
table1 <- combined_data %>%
  dplyr::filter(topic_text != "Uncoded") %>%
  dplyr::group_by(topic_text, year) %>%
  dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  dplyr::mutate(
    Total = rowSums(dplyr::select(., where(is.numeric)))
  ) %>%
  dplyr::arrange(dplyr::desc(Total)) %>%
  dplyr::rename(Topic = topic_text)

write.csv(table1, "output/tables/table1_resolution_counts.csv", row.names = FALSE)
cat("  Saved: output/tables/table1_resolution_counts.csv\n")

# ==============================================================================
# Summary
# ==============================================================================

cat("\n", "=" , rep("=", 70), "\n", sep = "")
cat("DATA STANDARDIZATION COMPLETE\n")
cat("=" , rep("=", 70), "\n", sep = "")
cat("\nSummary:\n")
cat("  Total resolutions: ", nrow(combined_data), "\n", sep = "")
cat("  With expert topic coding: ", total_coded, " (",
    round(100*total_coded/nrow(combined_data), 1), "%)\n", sep = "")
cat("  Without topic coding: ", total_uncoded, " (",
    round(100*total_uncoded/nrow(combined_data), 1), "%)\n", sep = "")
cat("\n  Note: Resolutions without topic coding ('Uncoded') are excluded from\n")
cat("  expert-coded network analysis but included in BERT topic modeling.\n")
