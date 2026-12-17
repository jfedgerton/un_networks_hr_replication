################################################################################
## 04_network_analysis.R
## Computes network metrics and community detection for sponsorship networks
##
## PURPOSE:
## Analyzes the co-sponsorship networks created in Step 3 to measure:
## 1. Community structure using Louvain algorithm
## 2. Modularity (fragmentation) scores
## 3. Time trends using GAM models
## 4. Alternative community detection for robustness
##
## METHODOLOGY (following original 3_create_weighted_networks_v2.R & 4_alt_specs.r):
##
## Louvain Community Detection:
##   - Partitions network into communities that maximize modularity
##   - Weight normalization: weights / max(weights) as in original
##   - This maps edge weights to [0,1] range
##
## Modularity:
##   - Measures how well network is divided into communities
##   - Range: -0.5 to 1.0 (higher = more distinct communities)
##   - High modularity = fragmented sponsorship patterns (countries cluster)
##   - Low modularity = cohesive sponsorship (countries co-sponsor across groups)
##
## GAM Trend Analysis:
##   - Tests for non-linear time trends in modularity
##   - Uses smoothing splines: gam(modularity ~ s(year))
##   - k=3 fallback for limited data points
##
## Robustness Checks:
##   - Fast-Greedy algorithm (alternative to Louvain)
##   - Infomap algorithm (information-theoretic approach)
##   - Both use same normalized weights
##
## Required input files:
##   - output/networks/expert_networks_all.rds
##   - output/networks/bert_networks_all.rds
##
## Output files:
##   - output/tables/modularity_scores.csv
##   - output/tables/modularity_alternative_algorithms.csv
##   - output/tables/gam_trend_results.csv
##   - output/gam_models/*.rds (individual GAM models)
################################################################################

library(dplyr)
library(igraph)

cat("  Loading networks...\n")

expert_networks <- readRDS("output/networks/expert_networks_all.rds")
bert_networks <- readRDS("output/networks/bert_networks_all.rds")

# ==============================================================================
# Function: Compute Network Metrics
#
# For each network in the list:
# 1. Run Louvain community detection with normalized weights
# 2. Calculate modularity score
# 3. Extract network statistics (nodes, edges, density)
#
# The weight normalization (w/max(w)) is CRITICAL for matching original results.
# This is done in the original code at lines 488-489, 519-520, etc.
# ==============================================================================

compute_network_metrics <- function(network_list, coding_type) {
  results <- data.frame()

  for (net_name in names(network_list)) {
    g <- network_list[[net_name]]

    # Skip empty or too small networks (need at least 3 nodes for communities)
    if (igraph::vcount(g) < 3) next

    # Parse topic and year from network name (format: "topic_name_YYYY")
    parts <- strsplit(net_name, "_")[[1]]
    year <- as.numeric(parts[length(parts)])
    topic <- paste(parts[-length(parts)], collapse = "_")

    # -----------------------------------------------------------
    # Louvain Community Detection
    #
    # CRITICAL: Normalize weights to [0,1] range
    # Following original: weights = E(x)$weight / max(E(x)$weight)
    # This ensures comparability across networks with different scales
    # -----------------------------------------------------------
    communities <- tryCatch({
      norm_weights <- igraph::E(g)$weight / max(igraph::E(g)$weight)
      set.seed(123)  # reproducible community detection (Louvain/Infomap are randomized)
      igraph::cluster_louvain(g, weights = norm_weights)
    }, error = function(e) {
      NULL
    })

    if (is.null(communities)) next

    # -----------------------------------------------------------
    # Calculate Modularity
    #
    # Modularity Q measures the fraction of edges within communities
    # minus the expected fraction if edges were placed randomly.
    # Q ranges from -0.5 to 1.0
    # Higher Q = more modular = more fragmented network
    # -----------------------------------------------------------
    modularity_score <- igraph::modularity(communities)

    # Additional network statistics
    n_nodes <- igraph::vcount(g)
    n_edges <- igraph::ecount(g)
    n_communities <- length(unique(igraph::membership(communities)))
    density <- igraph::edge_density(g)

    # Add to results
    results <- rbind(results, data.frame(
      topic = topic,
      year = year,
      coding = coding_type,
      modularity = modularity_score,
      n_communities = n_communities,
      n_nodes = n_nodes,
      n_edges = n_edges,
      density = density,
      algorithm = "louvain"
    ))
  }

  return(results)
}

# ==============================================================================
# Compute Metrics for Expert-Coded Networks
# ==============================================================================

cat("  Computing modularity for expert-coded networks...\n")
expert_results <- compute_network_metrics(expert_networks, "Expert")
cat("    Processed", nrow(expert_results), "networks\n")

# ==============================================================================
# Compute Metrics for BERT-Coded Networks
# ==============================================================================

cat("  Computing modularity for BERT-coded networks...\n")
bert_results <- compute_network_metrics(bert_networks, "BERT")
cat("    Processed", nrow(bert_results), "networks\n")

# ==============================================================================
# Combine Results and Create Display Names
# ==============================================================================

all_results <- rbind(expert_results, bert_results)

# Topic display name mapping
# Expert topics: from topics.xlsx agg_topic column
# BERT topics: top_words keys (internal cluster names) mapped to tfidf display labels
#   from bert_topics_assigned.csv (tfidf_label column)
topic_display <- c(
  # Expert topic patterns (from topics.xlsx agg_topic)
  "civil"         = "Civil & Political",
  "country"       = "Country",
  "economic"      = "Economic, Social & Cultural",
  "international" = "International Cooperation",
  "israel"        = "Israel-Palestine",
  "minorities"    = "Minorities",
  "physical"      = "Physical Integrity",
  # BERT topic patterns (top_words key -> tfidf_label display name)
  "replies"       = "Govt., Universal Periodic Review",
  "terrorism"     = "Cooperation, Enhancement, Solidarity",
  "girls"         = "Girls, Women, Gender, Trafficking",
  "sudan"         = "Belarus, Sudan, Central African",
  "intolerance"   = "Religion, Belief, Intolerance, Racism",
  "enforced"      = "Enforced, Truth, Disappearances",
  "palestinian"   = "Palestinian Territory, Jerusalem, Occupied"
)

# Map topics to display names
all_results$topic_display <- sapply(all_results$topic, function(t) {
  t_lower <- tolower(t)
  for (pattern in names(topic_display)) {
    if (grepl(pattern, t_lower, ignore.case = TRUE)) {
      return(topic_display[pattern])
    }
  }
  # If no pattern matches, clean up underscores and title case
  cleaned <- gsub("_", " ", t)
  cleaned <- tools::toTitleCase(cleaned)
  return(cleaned)
})

# ==============================================================================
# Save Main Results
# ==============================================================================

write.csv(all_results, "output/tables/modularity_scores.csv", row.names = FALSE)
cat("  Saved modularity scores to output/tables/modularity_scores.csv\n")

# ==============================================================================
# Summary Statistics
# ==============================================================================

cat("\n  Modularity Summary by Coding Type:\n")
summary_stats <- all_results %>%
  dplyr::group_by(coding, topic_display) %>%
  dplyr::summarise(
    mean_modularity = mean(modularity, na.rm = TRUE),
    sd_modularity = sd(modularity, na.rm = TRUE),
    n_years = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::arrange(coding, dplyr::desc(mean_modularity))

print(summary_stats)

# ==============================================================================
# Alternative Community Detection (Robustness Checks)
#
# Following original 4_alt_specs.r methodology:
# - Fast-Greedy: greedy optimization of modularity
# - Infomap: minimizes information needed to describe random walks
# Both use same normalized weights for consistency
# ==============================================================================

cat("\n  Computing alternative community detection (robustness)...\n")

compute_alternative_metrics <- function(network_list, coding_type) {
  results <- data.frame()

  for (net_name in names(network_list)) {
    g <- network_list[[net_name]]
    if (igraph::vcount(g) < 3) next

    parts <- strsplit(net_name, "_")[[1]]
    year <- as.numeric(parts[length(parts)])
    topic <- paste(parts[-length(parts)], collapse = "_")

    # Normalize weights as in original
    norm_weights <- igraph::E(g)$weight / max(igraph::E(g)$weight)

    # Fast-Greedy algorithm
    # Hierarchical agglomeration optimizing modularity
    fg_comm <- tryCatch({
      igraph::cluster_fast_greedy(g, weights = norm_weights)
    }, error = function(e) NULL)

    if (!is.null(fg_comm)) {
      results <- rbind(results, data.frame(
        topic = topic, year = year, coding = coding_type,
        modularity = igraph::modularity(fg_comm),
        algorithm = "fast_greedy"
      ))
    }

    # Infomap algorithm
    # Information-theoretic approach using random walks
    im_comm <- tryCatch({
      set.seed(123)  # reproducible community detection (Louvain/Infomap are randomized)
      igraph::cluster_infomap(g, e.weights = norm_weights)
    }, error = function(e) NULL)

    if (!is.null(im_comm)) {
      results <- rbind(results, data.frame(
        topic = topic, year = year, coding = coding_type,
        modularity = igraph::modularity(im_comm),
        algorithm = "infomap"
      ))
    }
  }

  return(results)
}

expert_alt <- compute_alternative_metrics(expert_networks, "Expert")
bert_alt <- compute_alternative_metrics(bert_networks, "BERT")
alt_results <- rbind(expert_alt, bert_alt)

write.csv(alt_results, "output/tables/modularity_alternative_algorithms.csv", row.names = FALSE)
cat("  Saved alternative algorithm results\n")

# ==============================================================================
# GAM Trend Analysis
#
# Following original 3_create_weighted_networks_v2.R methodology:
# - Fits Generalized Additive Model: modularity ~ s(year)
# - s(year) is a smoothing spline to capture non-linear trends
# - Year is centered around median for numerical stability
# - k=3 fallback when insufficient unique year values
# ==============================================================================

library(mgcv)

cat("\n  Fitting GAM trend models...\n")

# Function to fit GAM with error handling
fit_gam_model <- function(data, offset_var = NULL) {
  # Need at least 4 data points for meaningful smoothing
  if (nrow(data) < 4) {
    message("Skipping GAM: fewer than 4 data points")
    return(NULL)
  }

  tryCatch({
    if (is.null(offset_var)) {
      gam_mod <- mgcv::gam(modularity ~ s(year), data = data)
    } else {
      gam_mod <- mgcv::gam(modularity ~ s(year) + offset(offset_var), data = data)
    }
    return(gam_mod)
  }, error = function(e) {
    # Handle "fewer unique covariate combinations" error
    if (grepl("fewer unique covariate combinations", e$message)) {
      message("Setting k to 3 due to limited data points.")
      tryCatch({
        if (is.null(offset_var)) {
          gam_mod <- mgcv::gam(modularity ~ s(year, k = 3), data = data)
        } else {
          gam_mod <- mgcv::gam(modularity ~ s(year, k = 3) + offset(offset_var), data = data)
        }
        return(gam_mod)
      }, error = function(e2) {
        message("Skipping GAM due to insufficient data: ", e2$message)
        return(NULL)
      })
    } else if (grepl("Not enough", e$message)) {
      message("Skipping GAM: not enough data")
      return(NULL)
    } else {
      message("GAM error: ", e$message)
      return(NULL)
    }
  })
}

# Create output directory for GAM models
dir.create("output/gam_models", recursive = TRUE, showWarnings = FALSE)

gam_results <- data.frame()

for (coding in c("Expert", "BERT")) {
  topics <- unique(all_results$topic[all_results$coding == coding])

  for (topic_name in topics) {
    # Prepare data for GAM
    temp_data <- all_results %>%
      dplyr::filter(coding == !!coding, topic == topic_name) %>%
      dplyr::arrange(year) %>%
      dplyr::mutate(year_centered = year - median(year)) %>%
      dplyr::select(-year) %>%  # Remove original year column
      dplyr::rename(year = year_centered)  # Rename centered year for GAM

    gam_mod <- fit_gam_model(temp_data)

    if (!is.null(gam_mod)) {
      # Extract summary statistics
      gam_summary <- summary(gam_mod)

      gam_results <- rbind(gam_results, data.frame(
        coding = coding,
        topic = topic_name,
        edf = gam_summary$s.table[1, "edf"],         # Effective degrees of freedom
        ref_df = gam_summary$s.table[1, "Ref.df"],   # Reference degrees of freedom
        f_value = gam_summary$s.table[1, "F"],       # F statistic
        p_value = gam_summary$s.table[1, "p-value"], # P-value for trend
        r_squared = gam_summary$r.sq,                # R-squared
        deviance_explained = gam_summary$dev.expl   # Deviance explained
      ))

      # Save individual model
      saveRDS(gam_mod, file.path("output/gam_models",
        paste0(coding, "_", gsub("[^a-zA-Z0-9]", "_", topic_name), "_gam.rds")))
    }
  }
}

if (nrow(gam_results) > 0) {
  write.csv(gam_results, "output/tables/gam_trend_results.csv", row.names = FALSE)
  cat("  Saved GAM trend results to output/tables/gam_trend_results.csv\n")

  # Print significant trends
  sig_trends <- gam_results %>% dplyr::filter(p_value < 0.05)
  if (nrow(sig_trends) > 0) {
    cat("\n  Significant time trends (p < 0.05):\n")
    for (i in 1:nrow(sig_trends)) {
      cat("    ", sig_trends$coding[i], " - ", sig_trends$topic[i],
          ": F=", round(sig_trends$f_value[i], 2),
          ", p=", format.pval(sig_trends$p_value[i], digits = 3), "\n", sep = "")
    }
  }
}
