################################################################################
## 01_data_preparation.R
## Combines 2006-2020 and 2021-2024 resolution data
## Standardizes country names and prepares text for topic modeling
################################################################################

library(dplyr)
library(readxl)
library(stringr)

cat("  Loading raw data...\n")

# Load utility functions
source("utils/country_standardization.R")

# ------------------------------------------------------------------------------
# Load Resolution Data
# ------------------------------------------------------------------------------

# 2006-2020 data (from RightsDocs + manual collection)
hrc_res1 <- readRDS("data/raw/unhrc_resolutions_2006_2020.rds")

# 2021-2024 data (manually collected)
hrc_res2 <- readRDS("data/raw/unhrc_resolutions_2021_2024.rds")

# Expert topic coding
topics <- read_xlsx("data/raw/topics.xlsx")

cat("  Loaded", nrow(hrc_res1), "resolutions (2006-2020)\n")
cat("  Loaded", nrow(hrc_res2), "resolutions (2021-2024)\n")

# ------------------------------------------------------------------------------
# Create Topic Lookup (code -> aggregated topic label)
# ------------------------------------------------------------------------------

# The topics.xlsx file has: code (numeric), topic (specific), agg_topic (aggregated)
# We join on code to get the agg_topic label (e.g., "Minorities", "Country", etc.)
topic_lookup <- topics %>%
  select(code, agg_topic) %>%
  distinct(code, .keep_all = TRUE)

cat("  Topic lookup table has", nrow(topic_lookup), "entries\n")
cat("  Aggregated topics:", paste(unique(topic_lookup$agg_topic), collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# Standardize Column Names
# ------------------------------------------------------------------------------

# Standardize 2006-2020 data
# - Has columns: topic1, topic2, topic3, topic4 (multiple topic assignments)
# - topic1 has the most coverage (2689 values vs 491 for topic2)
# - Use 'resolution' column as ID (matches format in BERT topics file)
# - Remove duplicate rows (some resolutions appear multiple times in raw data)
# - Join with topic_lookup to convert numeric codes to text labels
hrc_res1 <- hrc_res1 %>%
  mutate(
    id = as.character(resolution),  # Use resolution (a-hrc-res-*) format as ID
    topic_code = as.numeric(topic1)  # Use topic1 (primary topic) which has best coverage
  ) %>%
  left_join(topic_lookup, by = c("topic_code" = "code")) %>%
  mutate(
    topic_text = ifelse(is.na(agg_topic), "Unknown", agg_topic)  # Use agg_topic label
  ) %>%
  distinct(id, .keep_all = TRUE)  # Remove duplicates based on ID

cat("  After deduplication:", nrow(hrc_res1), "unique resolutions (2006-2020)\n")

# Standardize 2021-2024 data
# - Has: session2, resol, title, year, text, topic2, sponsors1, sponsors2, cosponsors1
# - topic2 already contains text labels (not numeric codes) for this dataset
# - Create ID in format "session_resol" to match BERT topics file
hrc_res2 <- hrc_res2 %>%
  mutate(
    id = paste0(session2, "_", resol),  # Format: "57_1" to match BERT file
    topic_text = topic2,  # topic2 already has text labels for 2021-2024 data
    # Combine sponsor columns
    sponsor_all = paste(
      coalesce(sponsors1, ""),
      coalesce(sponsors2, ""),
      sep = ", "
    ),
    sponsor_all = str_trim(gsub("^,\\s*|\\s*,$", "", sponsor_all)),
    cosponsor_all = coalesce(cosponsors1, "")
  )

# ------------------------------------------------------------------------------
# Clean Sponsor Strings
# ------------------------------------------------------------------------------

# Apply fix_sponsor_string to clean up sponsor lists
hrc_res1 <- hrc_res1 %>%
  mutate(
    sponsors_all = fix_sponsor_string(sponsor_all),
    cosponsors_all = fix_sponsor_string(cosponsor_all)
  )

hrc_res2 <- hrc_res2 %>%
  mutate(
    sponsors_all = fix_sponsor_string(sponsor_all),
    cosponsors_all = fix_sponsor_string(cosponsor_all)
  )

# ------------------------------------------------------------------------------
# Merge Datasets
# ------------------------------------------------------------------------------

# Select common columns
common_cols <- c("id", "title", "year", "text", "topic_text",
                 "sponsors_all", "cosponsors_all")

# Ensure both datasets have required columns
hrc_res1 <- hrc_res1 %>%
  mutate(topic_text = ifelse(is.na(topic_text), "Unknown", topic_text)) %>%
  select(any_of(common_cols))

hrc_res2 <- hrc_res2 %>%
  mutate(topic_text = ifelse(is.na(topic_text), "Unknown", topic_text)) %>%
  select(any_of(common_cols))

# Combine
combined_data <- bind_rows(hrc_res1, hrc_res2)

# Standardize Israel/Palestine naming (topics.xlsx uses "/" but 2021-2024 uses "-")
combined_data <- combined_data %>%
  mutate(
    topic_text = gsub("Israel/Palestine", "Israel-Palestine", topic_text)
  )

cat("  Combined dataset:", nrow(combined_data), "resolutions\n")
cat("  Years:", paste(range(combined_data$year), collapse = "-"), "\n")
cat("  Topic distribution:\n")
print(table(combined_data$topic_text))

# VALIDATION: Check for duplicate IDs
if (any(duplicated(combined_data$id))) {
  dup_ids <- combined_data$id[duplicated(combined_data$id)]
  warning("WARNING: Found ", length(dup_ids), " duplicate IDs!")
  cat("  WARNING: Duplicate IDs found - this may cause merge issues\n")
}

# VALIDATION: Check ID format consistency
sample_ids <- head(combined_data$id, 10)
cat("  Sample IDs (first 10):", paste(sample_ids, collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# Standardize Country Names
# ------------------------------------------------------------------------------

cat("  Standardizing country names...\n")

# Get all unique country names
all_sponsors <- c(
  unlist(str_split(combined_data$sponsors_all, ",\\s*")),
  unlist(str_split(combined_data$cosponsors_all, ",\\s*"))
)
all_sponsors <- unique(tolower(str_trim(all_sponsors)))
all_sponsors <- all_sponsors[all_sponsors != "" & !is.na(all_sponsors)]

# Build lookup table
country_lookup <- build_country_lookup(all_sponsors)

cat("  Found", nrow(country_lookup), "unique country name variants\n")

# ------------------------------------------------------------------------------
# Create Table 1: Resolution Counts by Topic and Year
# ------------------------------------------------------------------------------

table1_expert <- combined_data %>%
  filter(!is.na(topic_text)) %>%
  group_by(topic_text, year) %>%
  summarise(n = n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = year, values_from = n, values_fill = 0) %>%
  mutate(
    Total = rowSums(select(., where(is.numeric))),
    Coding = "Expert"
  ) %>%
  rename(Topic = topic_text) %>%
  select(Topic, Coding, everything())

write.csv(table1_expert, "output/tables/table1_resolution_counts.csv", row.names = FALSE)
cat("  Saved Table 1: Resolution counts by topic and year\n")

# ------------------------------------------------------------------------------
# Export for BERT Topic Modeling
# ------------------------------------------------------------------------------

bert_input <- combined_data %>%
  select(id, title, year, text) %>%
  filter(!is.na(text) & text != "")

write.csv(bert_input, "data/processed/bert_topic_model_data.csv", row.names = FALSE)
cat("  Exported", nrow(bert_input), "resolutions for BERT topic modeling\n")

# ------------------------------------------------------------------------------
# Save Combined Data
# ------------------------------------------------------------------------------

saveRDS(combined_data, "data/processed/combined_resolution_data.rds")
cat("  Saved combined resolution data\n")

# Save country lookup for downstream use
saveRDS(country_lookup, "data/processed/country_lookup.rds")
