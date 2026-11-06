################################################################################
## 03_create_networks.R
## Creates co-sponsorship networks by topic and year
##
## PURPOSE:
## This script creates distance-based networks from UNHRC resolution sponsorship
## patterns. For each topic (Expert or BERT coded) and year, it:
## 1. Builds a binary participation matrix (countries x resolutions)
## 2. Computes 4 distance matrices between countries
## 3. Converts distances to similarity (max - dist)
## 4. Creates igraph network objects
##
## METHODOLOGY (following original 3_create_weighted_networks_v2.R):
##
## Distance Types:
##   1. Manhattan distance: sum of absolute differences in participation
##      - Higher similarity = countries co-sponsor more of the same resolutions
##   2. Euclidean distance: sqrt of sum of squared differences
##      - Similar interpretation but penalizes large differences more
##   3. Weighted Manhattan: Mean-centered, then Manhattan
##      - Downweights countries that sponsor everything (common sponsors)
##      - Emphasizes selective co-sponsorship patterns
##   4. Weighted Euclidean: Mean-centered, then Euclidean
##      - Combines selective weighting with squared penalty
##
## Similarity Inversion:
##   - Raw distances: larger = less similar
##   - We invert: similarity = max(distance) - distance
##   - Now larger values = more similar sponsorship patterns
##
## Network Construction:
##   - Nodes: countries
##   - Edge weights: similarity scores (0 = never co-sponsor, high = frequent)
##
## Required input files:
##   - data/processed/combined_resolution_data.rds
##   - data/processed/country_lookup.rds
##   - data/processed/bert_topics_assigned.csv
##
## Output files:
##   - output/networks/expert/*.rds (individual networks)
##   - output/networks/bert/*.rds (individual networks)
##   - output/matrices/*_matrices.rds (distance matrices for all 4 types)
################################################################################

library(dplyr)
library(igraph)
library(philentropy)
library(stringr)

# Load utility functions
source("utils/country_standardization.R")
source("utils/network_functions.R")

# Create output directories
dir.create("output/networks/expert", recursive = TRUE, showWarnings = FALSE)
dir.create("output/networks/bert", recursive = TRUE, showWarnings = FALSE)
dir.create("output/matrices", recursive = TRUE, showWarnings = FALSE)

cat("  Loading processed data...\n")

# Load data
combined_data <- readRDS("data/processed/combined_resolution_data.rds")
country_lookup <- readRDS("data/processed/country_lookup.rds")
bert_topics <- read.csv("data/processed/bert_topics_assigned.csv")

# ==============================================================================
# Merge BERT Topics with Resolution Data
# ==============================================================================

# BERT topics file columns: title, year, id, text, topic, top_words
# topic: numeric topic ID assigned by BERTopic (-1 = outlier)
# top_words: comma-separated list of top words for the topic
bert_topics <- bert_topics %>%
  dplyr::rename(
    bert_topic = topic,
    bert_topic_label = top_words
  ) %>%
  dplyr::distinct(id, .keep_all = TRUE)  # Keep one row per resolution

# Merge BERT topics with main dataset
n_combined_before <- nrow(combined_data)
combined_data <- combined_data %>%
  dplyr::left_join(
    bert_topics %>% dplyr::select(id, bert_topic, bert_topic_label),
    by = "id"
  )

cat("    Combined data:", nrow(combined_data), "resolutions\n")
cat("    With BERT topics:", sum(!is.na(combined_data$bert_topic)), "\n")

# ==============================================================================
# Helper Function: Create Voting Matrix
#
# Creates a binary matrix of country participation in resolutions
# Rows = countries, Columns = resolutions
# Value = 1 if country sponsored/cosponsored that resolution, 0 otherwise
# ==============================================================================

create_vote_matrix <- function(data, sponsor_col, country_lookup) {
  # Parse comma-separated sponsor strings into lists
  sponsors_list <- stringr::str_split(data[[sponsor_col]], ",\\s*")

  # Standardize country names to consistent format
  sponsors_std <- lapply(sponsors_list, function(sponsors) {
    sponsors <- tolower(stringr::str_trim(sponsors))
    sponsors <- sponsors[sponsors != "" & !is.na(sponsors)]
    standardize_countries(sponsors, country_lookup)
  })

  # Get all unique standardized country names
  all_countries <- unique(unlist(sponsors_std))
  all_countries <- all_countries[!is.na(all_countries) & all_countries != ""]
  all_countries <- sort(all_countries)

  # Create binary participation matrix
  n_countries <- length(all_countries)
  n_resolutions <- length(sponsors_list)

  vote_mat <- matrix(0, nrow = n_countries, ncol = n_resolutions)
  rownames(vote_mat) <- all_countries

  # Fill in participation: 1 = country participated in resolution
  for (i in seq_along(sponsors_std)) {
    for (country in sponsors_std[[i]]) {
      if (country %in% all_countries) {
        vote_mat[country, i] <- 1
      }
    }
  }

  return(vote_mat)
}

# ==============================================================================
# Helper Function: Create All 4 Distance Matrices
#
# Follows original methodology from 3_create_weighted_networks_v2.R:
# 1. Create sponsor and cosponsor vote matrices
# 2. Combine them (if sponsor=1, then cosponsor=1)
# 3. Compute unweighted distances
# 4. Compute weighted distances (mean-centered)
# 5. Invert all: similarity = max(dist) - dist
# ==============================================================================

create_all_distance_matrices <- function(data, country_lookup) {
  # Create separate vote matrices for sponsors and cosponsors
  sponsor_mat <- create_vote_matrix(data, "sponsors_all", country_lookup)
  cosponsor_mat <- create_vote_matrix(data, "cosponsors_all", country_lookup)

  # Align matrices to have same set of countries
  all_countries <- union(rownames(sponsor_mat), rownames(cosponsor_mat))

  # Expand matrices to include all countries (fill missing with 0)
  expand_matrix <- function(mat, all_countries) {
    new_mat <- matrix(0, nrow = length(all_countries), ncol = ncol(mat))
    rownames(new_mat) <- all_countries
    for (country in rownames(mat)) {
      new_mat[country, ] <- mat[country, ]
    }
    return(new_mat)
  }

  sponsor_mat <- expand_matrix(sponsor_mat, all_countries)
  cosponsor_mat <- expand_matrix(cosponsor_mat, all_countries)

  # IMPORTANT: Following original logic from lines 235-246
  # If a country is a sponsor, they are also counted as a cosponsor
  # This ensures sponsors are always included in the combined vote
  for (i in seq_len(ncol(cosponsor_mat))) {
    cosponsor_mat[, i] <- ifelse(sponsor_mat[, i] == 1, 1, cosponsor_mat[, i])
  }

  # Combine sponsor and cosponsor columns into single matrix
  # Each resolution has 2 columns: sponsor participation + cosponsor participation
  combined_votes <- cbind(sponsor_mat, cosponsor_mat)

  # Need at least 2 countries and 1 resolution to compute distances
  if (nrow(combined_votes) < 2 || ncol(combined_votes) < 1) {
    return(NULL)
  }

  result <- list()

  # Compute distances with error handling
  suppressMessages({
    suppressWarnings({

      # ---------------------------------------------------------
      # 1. MANHATTAN DISTANCE (L1 norm)
      # Sum of absolute differences in participation
      # Following original: as.matrix(philentropy::distance(..., method = "manhattan"))
      # ---------------------------------------------------------
      manhattan_mat <- tryCatch({
        as.matrix(philentropy::distance(combined_votes, method = "manhattan", test.na = FALSE))
      }, error = function(e) {
        # Fallback to base R distance
        as.matrix(dist(combined_votes, method = "manhattan"))
      })
      # CRITICAL: Invert distances to similarities
      # Following original: max(manhattan_mat) - manhattan_mat
      manhattan_mat <- max(manhattan_mat) - manhattan_mat
      rownames(manhattan_mat) <- colnames(manhattan_mat) <- all_countries
      result$manhattan <- manhattan_mat

      # ---------------------------------------------------------
      # 2. EUCLIDEAN DISTANCE (L2 norm)
      # Square root of sum of squared differences
      # ---------------------------------------------------------
      euclidean_mat <- tryCatch({
        as.matrix(philentropy::distance(combined_votes, method = "euclidean", test.na = FALSE))
      }, error = function(e) {
        as.matrix(dist(combined_votes, method = "euclidean"))
      })
      # Invert to similarities
      euclidean_mat <- max(euclidean_mat) - euclidean_mat
      rownames(euclidean_mat) <- colnames(euclidean_mat) <- all_countries
      result$euclidean <- euclidean_mat

      # ---------------------------------------------------------
      # WEIGHTED VERSION: Mean-centering transformation
      #
      # Following original (lines 265-272):
      # For each resolution column:
      #   1. Subtract mean participation rate: x - mean(x)
      #   2. Floor at 0: max(x, 0)
      #
      # Effect: Countries that sponsor more than average get positive
      # values; countries below average get 0. This downweights
      # "common sponsors" (countries that sponsor everything) and
      # emphasizes selective co-sponsorship patterns.
      # ---------------------------------------------------------
      weighted_votes <- combined_votes
      for (w in 1:ncol(weighted_votes)) {
        if (sum(weighted_votes[, w], na.rm = TRUE) > 0) {
          # Subtract column mean
          weighted_votes[, w] <- weighted_votes[, w] - sum(weighted_votes[, w]) / nrow(weighted_votes)
          # Floor at 0 (no negative values)
          weighted_votes[, w] <- ifelse(weighted_votes[, w] < 0, 0, weighted_votes[, w])
        }
      }

      # ---------------------------------------------------------
      # 3. WEIGHTED MANHATTAN DISTANCE
      # Manhattan on mean-centered data
      # ---------------------------------------------------------
      weighted_manhattan_mat <- tryCatch({
        as.matrix(philentropy::distance(weighted_votes, method = "manhattan", test.na = FALSE))
      }, error = function(e) {
        as.matrix(dist(weighted_votes, method = "manhattan"))
      })
      weighted_manhattan_mat <- max(weighted_manhattan_mat) - weighted_manhattan_mat
      rownames(weighted_manhattan_mat) <- colnames(weighted_manhattan_mat) <- all_countries
      result$weighted_manhattan <- weighted_manhattan_mat

      # ---------------------------------------------------------
      # 4. WEIGHTED EUCLIDEAN DISTANCE
      # Euclidean on mean-centered data
      # ---------------------------------------------------------
      weighted_euclidean_mat <- tryCatch({
        as.matrix(philentropy::distance(weighted_votes, method = "euclidean", test.na = FALSE))
      }, error = function(e) {
        as.matrix(dist(weighted_votes, method = "euclidean"))
      })
      weighted_euclidean_mat <- max(weighted_euclidean_mat) - weighted_euclidean_mat
      rownames(weighted_euclidean_mat) <- colnames(weighted_euclidean_mat) <- all_countries
      result$weighted_euclidean <- weighted_euclidean_mat
    })
  })

  return(result)
}

# ==============================================================================
# Helper Function: Create Network from Distance Matrix
#
# Converts a similarity matrix to an igraph network object
# Following original (lines 435-458):
# - Set 0 values to -999 temporarily (to preserve true zeros in graph)
# - Create weighted undirected graph
# - Reset -999 back to 0
# ==============================================================================

create_network_from_matrix <- function(dist_mat) {
  if (is.null(dist_mat) || nrow(dist_mat) < 2) {
    return(NULL)
  }

  # Handle zeros: set to small negative value temporarily
  # This is needed because graph_from_adjacency_matrix treats 0 as "no edge"
  # but we want to preserve 0-weight edges
  dist_mat[dist_mat == 0] <- -999

  g <- igraph::graph_from_adjacency_matrix(
    dist_mat,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE  # No self-loops
  )

  # Reset zeros back
  igraph::E(g)$weight <- ifelse(igraph::E(g)$weight == -999, 0, igraph::E(g)$weight)

  return(g)
}

# ==============================================================================
# Create Networks by Topic and Year (Expert Coding)
# ==============================================================================

cat("  Creating expert-coded networks...\n")

# IMPORTANT: Filter out Uncoded resolutions for expert-coded analysis
# These resolutions don't have expert topic assignments
expert_data <- combined_data %>%
  dplyr::filter(topic_text != "Uncoded" & !is.na(topic_text))

cat("    Using", nrow(expert_data), "coded resolutions (excluded",
    nrow(combined_data) - nrow(expert_data), "Uncoded)\n")

expert_topics <- unique(expert_data$topic_text)
years <- sort(unique(combined_data$year))

# Initialize storage for all 4 distance types
expert_networks <- list()
expert_matrices_manhattan <- list()
expert_matrices_euclidean <- list()
expert_matrices_weighted_manhattan <- list()
expert_matrices_weighted_euclidean <- list()

# Loop through each topic and year combination
for (topic in expert_topics) {
  # Topic-level storage
  topic_manhattan <- list()
  topic_euclidean <- list()
  topic_weighted_manhattan <- list()
  topic_weighted_euclidean <- list()

  for (yr in years) {
    # Get resolutions for this topic and year
    subset_data <- expert_data %>%
      dplyr::filter(topic_text == topic, year == yr)

    # Need at least 2 resolutions to compute meaningful distances
    if (nrow(subset_data) >= 2) {
      # Create all 4 distance matrices
      all_mats <- create_all_distance_matrices(subset_data, country_lookup)

      if (!is.null(all_mats) && nrow(all_mats$weighted_manhattan) >= 2) {
        # Create network from WEIGHTED Manhattan distance (primary metric)
        # IMPORTANT: Original analysis (3_create_weighted_networks_v2.R) uses
        # weighted_manhattan as primary for all main figures and F-test.
        # Weighted = mean-centered votes, emphasizing selective co-sponsorship.
        net <- create_network_from_matrix(all_mats$weighted_manhattan)

        # Generate safe filename
        net_name <- paste0(gsub("[^a-zA-Z0-9]", "_", tolower(topic)), "_", yr)
        expert_networks[[net_name]] <- net

        # Store all matrices for later analysis
        topic_manhattan[[as.character(yr)]] <- all_mats$manhattan
        topic_euclidean[[as.character(yr)]] <- all_mats$euclidean
        topic_weighted_manhattan[[as.character(yr)]] <- all_mats$weighted_manhattan
        topic_weighted_euclidean[[as.character(yr)]] <- all_mats$weighted_euclidean

        # Save individual network file
        saveRDS(net, paste0("output/networks/expert/", net_name, ".rds"))
      }
    }
  }

  # Store by topic (using standardized key)
  topic_key <- gsub("[^a-zA-Z0-9]", "_", tolower(topic))
  if (length(topic_manhattan) > 0) {
    expert_matrices_manhattan[[topic_key]] <- topic_manhattan
    expert_matrices_euclidean[[topic_key]] <- topic_euclidean
    expert_matrices_weighted_manhattan[[topic_key]] <- topic_weighted_manhattan
    expert_matrices_weighted_euclidean[[topic_key]] <- topic_weighted_euclidean
  }
}

cat("    Created", length(expert_networks), "expert-coded networks\n")

# Save expert matrices (all 4 types for robustness checks)
saveRDS(expert_matrices_manhattan, "output/matrices/expert_manhattan_matrices.rds")
saveRDS(expert_matrices_euclidean, "output/matrices/expert_euclidean_matrices.rds")
saveRDS(expert_matrices_weighted_manhattan, "output/matrices/expert_weighted_manhattan_matrices.rds")
saveRDS(expert_matrices_weighted_euclidean, "output/matrices/expert_weighted_euclidean_matrices.rds")

# ==============================================================================
# Create Networks by Topic and Year (BERT Coding)
# ==============================================================================

cat("  Creating BERT-coded networks...\n")

# Get unique BERT topics (exclude -1 which is the outlier category)
bert_topics_list <- unique(combined_data$bert_topic)
bert_topics_list <- bert_topics_list[!is.na(bert_topics_list) & bert_topics_list != -1]

# Initialize storage for all 4 distance types
bert_networks <- list()
bert_matrices_manhattan <- list()
bert_matrices_euclidean <- list()
bert_matrices_weighted_manhattan <- list()
bert_matrices_weighted_euclidean <- list()

for (topic in bert_topics_list) {
  topic_manhattan <- list()
  topic_euclidean <- list()
  topic_weighted_manhattan <- list()
  topic_weighted_euclidean <- list()

  for (yr in years) {
    subset_data <- combined_data %>%
      dplyr::filter(bert_topic == topic, year == yr)

    if (nrow(subset_data) >= 2) {
      # Create all 4 distance matrices
      all_mats <- create_all_distance_matrices(subset_data, country_lookup)

      if (!is.null(all_mats) && nrow(all_mats$weighted_manhattan) >= 2) {
        # Create network from WEIGHTED Manhattan distance (primary metric)
        # Matches original: weighted_manhattan is the primary for BERT networks too
        net <- create_network_from_matrix(all_mats$weighted_manhattan)

        # Get topic label for naming
        topic_label <- unique(subset_data$bert_topic_label)[1]
        if (is.na(topic_label)) topic_label <- paste0("topic_", topic)

        # Truncate long labels for filename
        net_name <- paste0(gsub("[^a-zA-Z0-9]", "_", tolower(substr(topic_label, 1, 30))), "_", yr)
        bert_networks[[net_name]] <- net

        # Store matrices
        topic_manhattan[[as.character(yr)]] <- all_mats$manhattan
        topic_euclidean[[as.character(yr)]] <- all_mats$euclidean
        topic_weighted_manhattan[[as.character(yr)]] <- all_mats$weighted_manhattan
        topic_weighted_euclidean[[as.character(yr)]] <- all_mats$weighted_euclidean

        # Save individual network
        saveRDS(net, paste0("output/networks/bert/", net_name, ".rds"))
      }
    }
  }

  topic_key <- paste0("topic_", topic)
  if (length(topic_manhattan) > 0) {
    bert_matrices_manhattan[[topic_key]] <- topic_manhattan
    bert_matrices_euclidean[[topic_key]] <- topic_euclidean
    bert_matrices_weighted_manhattan[[topic_key]] <- topic_weighted_manhattan
    bert_matrices_weighted_euclidean[[topic_key]] <- topic_weighted_euclidean
  }
}

cat("    Created", length(bert_networks), "BERT-coded networks\n")

# Save BERT matrices (all 4 types)
saveRDS(bert_matrices_manhattan, "output/matrices/bert_manhattan_matrices.rds")
saveRDS(bert_matrices_euclidean, "output/matrices/bert_euclidean_matrices.rds")
saveRDS(bert_matrices_weighted_manhattan, "output/matrices/bert_weighted_manhattan_matrices.rds")
saveRDS(bert_matrices_weighted_euclidean, "output/matrices/bert_weighted_euclidean_matrices.rds")

# ==============================================================================
# Save Network Lists
# ==============================================================================

saveRDS(expert_networks, "output/networks/expert_networks_all.rds")
saveRDS(bert_networks, "output/networks/bert_networks_all.rds")

cat("  All networks saved to output/networks/\n")
cat("  Distance matrices saved to output/matrices/ (4 types: manhattan, euclidean, weighted_manhattan, weighted_euclidean)\n")
