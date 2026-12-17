################################################################################
## 07_alternative_specs.R
## Alternative specifications robustness figure
##
## PURPOSE:
## Replicates the alternative_specifications figures from the original
## 4_alt_specs.r. Shows that main findings are robust to:
##   - Choice of distance metric (Weighted Manhattan, Weighted Euclidean,
##     Manhattan, Euclidean)
##   - Choice of community detection algorithm (Louvain, Infomap, Fast Greedy)
##
## For each combination of (coding x distance metric x algorithm):
##   1. Builds igraph networks from pre-computed distance matrices
##   2. Runs community detection and records modularity per (topic, year)
##   3. Runs ANOVA: aov(modularity ~ topic) — NO year blocking (matches
##      original 4_alt_specs.r; year blocking is only for the main F-test)
##   4. Runs Tukey HSD pairwise comparisons between topics
##
## Produces 3 PNG figures (one per community detection algorithm):
##   - figure6_alt_specs_louvain.png
##   - figure6_alt_specs_infomap.png
##   - figure6_alt_specs_fast_greedy.png
##
## Each figure is a forest plot faceted by: coding (rows) x distance (columns)
##
## NOTE: The original has 6 specifications (Expert, All topics, No children,
## No overlaps-no children, STM, BERT). This replication uses 2 specifications
## (Expert and BERT) as STM was intentionally dropped and the sub-specification
## variants are not separately coded in this replication pipeline.
##
## Required input files:
##   - output/matrices/expert_*_matrices.rds (4 distance types)
##   - output/matrices/bert_*_matrices.rds   (4 distance types)
##   - data/processed/bert_topics_assigned.csv  (for BERT display labels)
##   - output/tables/modularity_scores.csv      (for Expert display labels)
##
## Output files:
##   - output/figures/figure6_alt_specs_louvain.png
##   - output/figures/figure6_alt_specs_infomap.png
##   - output/figures/figure6_alt_specs_fast_greedy.png
################################################################################

library(dplyr)
library(igraph)
library(ggplot2)

# ==============================================================================
# Helper: Build igraph network from similarity matrix
#
# Follows original methodology (3_create_weighted_networks_v2.R lines 435-458):
# - Temporarily replace 0s with -999 so graph_from_adjacency_matrix preserves
#   zero-weight edges (which would otherwise be treated as "no edge")
# - Restore 0s after graph creation
# ==============================================================================

build_network <- function(sim_mat) {
  if (is.null(sim_mat) || nrow(sim_mat) < 2) return(NULL)
  sim_mat[sim_mat == 0] <- -999
  g <- igraph::graph_from_adjacency_matrix(
    sim_mat, mode = "undirected", weighted = TRUE, diag = FALSE
  )
  igraph::E(g)$weight <- ifelse(igraph::E(g)$weight == -999, 0, igraph::E(g)$weight)
  return(g)
}

# ==============================================================================
# Helper: Run community detection and return modularity
#
# Weight normalization (w / max(w)) maps edge weights to [0,1] range.
# This is CRITICAL for matching original results — done at lines 488-489
# and 519-520 in original 3_create_weighted_networks_v2.R.
# ==============================================================================

detect_modularity <- function(g, algorithm) {
  if (is.null(g) || igraph::vcount(g) < 3) return(NA_real_)
  max_w <- max(igraph::E(g)$weight, na.rm = TRUE)
  if (max_w == 0) return(NA_real_)
  norm_w <- igraph::E(g)$weight / max_w

  tryCatch({
    set.seed(123)  # reproducible community detection (Louvain/Infomap are randomized)
    comm <- switch(algorithm,
      louvain     = igraph::cluster_louvain(g, weights = norm_w),
      infomap     = igraph::cluster_infomap(g, e.weights = norm_w),
      fast_greedy = igraph::cluster_fast_greedy(g, weights = norm_w),
      stop("Unknown algorithm: ", algorithm)
    )
    igraph::modularity(comm)
  }, error = function(e) NA_real_)
}

# ==============================================================================
# STEP 1: Load pre-computed distance matrices
# (saved by 03_create_networks.R for all 4 distance types)
# ==============================================================================

cat("  Loading distance matrices...\n")

dist_types <- c("manhattan", "euclidean", "weighted_manhattan", "weighted_euclidean")

expert_mats <- setNames(lapply(dist_types, function(d) {
  f <- paste0("output/matrices/expert_", d, "_matrices.rds")
  if (file.exists(f)) readRDS(f) else NULL
}), dist_types)

bert_mats <- setNames(lapply(dist_types, function(d) {
  f <- paste0("output/matrices/bert_", d, "_matrices.rds")
  if (file.exists(f)) readRDS(f) else NULL
}), dist_types)

# Check all files loaded
for (d in dist_types) {
  if (is.null(expert_mats[[d]])) cat("  WARNING: Missing expert", d, "matrices\n")
  if (is.null(bert_mats[[d]]))   cat("  WARNING: Missing bert",   d, "matrices\n")
}

# ==============================================================================
# STEP 2: Build topic display name mapping
#
# For Expert topics: load from modularity_scores.csv (output of 04_network_analysis.R)
# For BERT topics:   load from bert_topics_assigned.csv and abbreviate top words
# ==============================================================================

topic_display_map <- list()

# Expert display names from modularity_scores.csv
if (file.exists("output/tables/modularity_scores.csv")) {
  mod_scores <- read.csv("output/tables/modularity_scores.csv",
                         stringsAsFactors = FALSE)
  expert_names <- mod_scores %>%
    dplyr::filter(coding == "Expert") %>%
    dplyr::select(topic, topic_display) %>%
    dplyr::distinct()
  for (i in seq_len(nrow(expert_names))) {
    topic_display_map[[ expert_names$topic[i] ]] <- expert_names$topic_display[i]
  }
}

# BERT display names from bert_topics_assigned.csv
if (file.exists("data/processed/bert_topics_assigned.csv")) {
  bert_raw <- read.csv("data/processed/bert_topics_assigned.csv",
                       stringsAsFactors = FALSE)
  label_col <- if ("tfidf_label" %in% names(bert_raw)) "tfidf_label" else "top_words"
  bert_labels <- bert_raw %>%
    dplyr::select(topic, label = dplyr::all_of(label_col)) %>%
    dplyr::distinct() %>%
    dplyr::filter(topic >= 0)
  for (i in seq_len(nrow(bert_labels))) {
    key <- paste0("topic_", bert_labels$topic[i])
    if (!(key %in% names(topic_display_map)))
      topic_display_map[[key]] <- bert_labels$label[i]
  }
}

# Abbreviate topic display names for use as factor levels in ANOVA.
# Uses Table 1 abbreviations (with \n for multi-line rendering on Y axis).
# Expert: C&P, Cntry., ESC, Int'l Coop., ISR-PSE, Min., Phy. Int.
# BERT:   UPR, Coop., Girls, Sudan, Intol., Pal., Enforced
abbreviate_topic <- function(topic_key) {
  is_bert <- grepl("^topic_", topic_key)
  if (topic_key %in% names(topic_display_map)) {
    lbl <- topic_display_map[[topic_key]]
    if (!is_bert) {
      # Expert topic abbreviations (mirrors abbrev_expert in 06_create_figures.R)
      if (grepl("civil|c&p|civ.*pol",         lbl, ignore.case = TRUE)) return("C&P")
      if (grepl("country|cntry",              lbl, ignore.case = TRUE)) return("Cntry.")
      if (grepl("economic|esc|social.*cult",  lbl, ignore.case = TRUE)) return("ESC")
      if (grepl("international|int.*coop",    lbl, ignore.case = TRUE)) return("Int'l Coop.")
      if (grepl("israel|palest|isr.pse",      lbl, ignore.case = TRUE)) return("ISR-PSE")
      if (grepl("minorit",                    lbl, ignore.case = TRUE)) return("Min.")
      if (grepl("physical|phy.*int",          lbl, ignore.case = TRUE)) return("Phy. Int.")
    } else {
      # BERT topic abbreviations (mirrors abbrev_bert in 06_create_figures.R)
      if (grepl("enforced|disappear|transitional",            lbl, ignore.case = TRUE)) return("Enforced")
      if (grepl("repl(y|ies)|upr|periodic|universal|govt",   lbl, ignore.case = TRUE)) return("UPR")
      if (grepl("girl|women|gender|trafficking",              lbl, ignore.case = TRUE)) return("Girls")
      if (grepl("sudan|belarus|central.afric",                lbl, ignore.case = TRUE)) return("Sudan")
      if (grepl("intoleran|religion|belief|racism",          lbl, ignore.case = TRUE)) return("Intol.")
      if (grepl("terrori|cooperation|enhancement|solidarity", lbl, ignore.case = TRUE)) return("Coop.")
      if (grepl("palestin|jerusalem|territory|syrian",        lbl, ignore.case = TRUE)) return("Pal.")
    }
    return(lbl)
  }
  # Fallback matching on topic_key directly
  k <- tolower(topic_key)
  if (!is_bert) {
    if (grepl("civil",         k)) return("C&P")
    if (grepl("country",       k)) return("Cntry.")
    if (grepl("economic",      k)) return("ESC")
    if (grepl("international", k)) return("Int'l Coop.")
    if (grepl("israel|palest", k)) return("ISR-PSE")
    if (grepl("minorit",       k)) return("Min.")
    if (grepl("physical",      k)) return("Phy. Int.")
  }
  # BERT fallback: T0, T1, ...
  gsub("topic_", "T", topic_key)
}

# ==============================================================================
# STEP 3: Compute modularity for all combinations
# (coding x distance x topic x year x algorithm)
# ==============================================================================

cat("  Computing modularity across all distance metrics and algorithms...\n")

algorithms  <- c("louvain", "infomap", "fast_greedy")
codings     <- list(Expert = expert_mats, BERT = bert_mats)

all_rows <- list()

for (coding_name in names(codings)) {
  mats_by_dist <- codings[[coding_name]]

  for (dist_type in dist_types) {
    mats <- mats_by_dist[[dist_type]]   # list[topic_key][year_str] = matrix
    if (is.null(mats)) next

    for (topic_key in names(mats)) {
      topic_years <- mats[[topic_key]]  # list[year_str] = similarity_matrix

      for (yr_str in names(topic_years)) {
        mat <- topic_years[[yr_str]]
        if (is.null(mat) || nrow(mat) < 2) next

        g <- build_network(mat)
        if (is.null(g) || igraph::vcount(g) < 3) next

        for (algo in algorithms) {
          mod_val <- detect_modularity(g, algo)
          if (!is.na(mod_val)) {
            all_rows <- c(all_rows, list(data.frame(
              topic_key  = topic_key,
              topic_abbr = abbreviate_topic(topic_key),
              year       = as.integer(yr_str),
              coding     = coding_name,
              distance   = dist_type,
              algorithm  = algo,
              modularity = mod_val,
              stringsAsFactors = FALSE
            )))
          }
        }
      }
    }
  }
}

all_mod <- dplyr::bind_rows(all_rows)
cat("  Computed", nrow(all_mod), "modularity observations across",
    length(unique(all_mod$topic_key)), "topics\n")

if (nrow(all_mod) == 0) {
  stop("No modularity data computed. Ensure 03_create_networks.R has been run.")
}

# ==============================================================================
# STEP 4: Run ANOVA and Tukey HSD for each (coding x distance x algorithm)
#
# Following original 4_alt_specs.r lines 29-40:
#   aov(modularity ~ topic)  — NO year blocking
# Year blocking is only in 05_statistical_tests.R for the primary F-test.
# For robustness/alt-specs, the original uses simple one-way ANOVA.
# ==============================================================================

cat("  Running ANOVA and Tukey HSD pairwise comparisons...\n")

tukey_results <- data.frame()

for (coding_name in unique(all_mod$coding)) {
  for (dist_type in dist_types) {
    for (algo in algorithms) {

      sub <- all_mod %>%
        dplyr::filter(
          coding    == coding_name,
          distance  == dist_type,
          algorithm == algo
        )

      if (nrow(sub) < 4) next

      # Keep only topics with at least 2 observations (needed for ANOVA)
      topic_counts <- table(sub$topic_abbr)
      valid_topics <- names(topic_counts[topic_counts >= 2])
      if (length(valid_topics) < 2) next

      sub <- sub %>% dplyr::filter(topic_abbr %in% valid_topics)
      sub$topic_abbr <- factor(sub$topic_abbr)

      aov_mod <- tryCatch(
        aov(modularity ~ topic_abbr, data = sub),
        error = function(e) NULL
      )
      if (is.null(aov_mod)) next

      tuk <- tryCatch(
        TukeyHSD(aov_mod, conf.level = 0.95),
        error = function(e) NULL
      )
      if (is.null(tuk) || is.null(tuk$topic_abbr)) next

      tuk_df <- as.data.frame(tuk$topic_abbr)
      tuk_df$comparison <- rownames(tuk_df)
      rownames(tuk_df) <- NULL

      tuk_df$coding    <- coding_name
      tuk_df$distance  <- dist_type
      tuk_df$algorithm <- algo

      tukey_results <- dplyr::bind_rows(tukey_results, tuk_df)
    }
  }
}

cat("  Generated", nrow(tukey_results), "Tukey pairwise comparisons\n")

if (nrow(tukey_results) == 0) {
  stop("No Tukey comparisons generated. Check that topics have sufficient data.")
}

# ==============================================================================
# STEP 5: Prepare labels and significance flag
# ==============================================================================

# Significance: CI does not cross zero (following original line 142)
tukey_results <- tukey_results %>%
  dplyr::mutate(sig = ifelse(lwr > 0 | upr < 0,
                              "Statistically significant", "Null"))

# Distance metric display labels (ordered as in original 4_alt_specs.r)
dist_label_map <- c(
  weighted_manhattan = "Weighted Manhattan",
  weighted_euclidean = "Weighted Euclidean",
  manhattan          = "Manhattan",
  euclidean          = "Euclidean"
)
tukey_results$distance_label <- dist_label_map[tukey_results$distance]
tukey_results$distance_label <- factor(
  tukey_results$distance_label,
  levels = c("Weighted Manhattan", "Weighted Euclidean", "Manhattan", "Euclidean")
)

# Coding as ordered factor (Expert first)
tukey_results$coding <- factor(tukey_results$coding, levels = c("Expert", "BERT"))

# ==============================================================================
# STEP 6: Create and save forest plot figures (one per algorithm)
# ==============================================================================

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

algo_labels <- c(
  louvain     = "Louvain",
  infomap     = "Infomap",
  fast_greedy = "Fast and Greedy"
)

for (algo in algorithms) {

  cat("  Creating figure for", algo_labels[algo], "...\n")

  sub <- tukey_results %>% dplyr::filter(algorithm == algo)
  if (nrow(sub) == 0) {
    cat("    No data — skipping\n")
    next
  }

  p <- ggplot(sub,
              aes(x = diff, xmin = lwr, xmax = upr,
                  y = reorder(comparison, upr),
                  col = sig)) +
    geom_errorbar(width = 0.2, linewidth = 1) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    facet_grid(coding ~ distance_label, scales = "free_y", space = "free") +
    labs(
      x = paste0("Difference in UN sponsorship fragmentation (",
                  algo_labels[algo], " community detection)"),
      y = ""
    ) +
    theme_bw() +
    theme(
      legend.position  = "bottom",
      legend.title     = element_blank(),
      axis.text.y      = element_text(size = 10, lineheight = 0.85),
      axis.text.x      = element_text(size = 9),
      axis.title       = element_text(size = 10),
      strip.text       = element_text(size = 10),
      legend.text      = element_text(size = 10)
    ) +
    scale_colour_brewer(palette = "Set1")

  # Save at 10" wide; displayed at ~6", scale ≈ 0.6 → 10pt renders at ~6pt.
  out_file <- paste0("output/figures/figure6_alt_specs_", algo, ".png")
  ggsave(out_file, plot = p, width = 10, height = 8, units = "in", dpi = 300)
  cat("    Saved:", out_file, "\n")
}

cat("  Alternative specifications figures complete.\n")
cat("  Output: output/figures/figure6_alt_specs_{louvain,infomap,fast_greedy}.png\n")

# Copy to Overleaf (Dropbox sync) -- mirrors 06_create_figures.R behaviour
overleaf_figures <- "C:/Users/cecil/Dropbox/Apps/Overleaf/un_human_rights_gen_science/figures"
if (dir.exists(overleaf_figures)) {
  alt_spec_files <- list.files("output/figures", pattern = "figure6_alt_specs_.*\\.png",
                               full.names = TRUE)
  invisible(file.copy(alt_spec_files, overleaf_figures, overwrite = TRUE))
  cat("  Copied", length(alt_spec_files), "alt-specs PNG(s) -> Overleaf figures/\n")
} else {
  cat("  WARNING: Overleaf figures folder not found:", overleaf_figures, "\n")
}
