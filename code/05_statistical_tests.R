################################################################################
## 05_statistical_tests.R
## F-tests, Tukey pairwise comparisons, and ISR-PSE community membership
##
## PURPOSE:
## Tests whether there are statistically significant differences in network
## modularity (fragmentation) across topics. This answers the research question:
## "Do sponsorship patterns differ systematically by topic area?"
## Also extracts Louvain community membership for ISR-PSE networks across years
## to support substantive interpretation of cluster structure.
##
## Output files (added):
##   - output/tables/isr_pse_community_membership.csv
##
## METHODOLOGY (following original 4_alt_specs.r):
##
## F-Test (ANOVA):
##   - Model: modularity ~ topic + year
##   - Tests whether mean modularity differs across topic categories
##   - Year is included as a blocking variable to control for time effects
##   - Following original: aov(modularity ~ topic + factor(year))
##
## Tukey's Honest Significant Difference (HSD):
##   - Pairwise comparisons between all topic pairs
##   - Controls for multiple testing (family-wise error rate)
##   - Reports difference, 95% CI, and adjusted p-value
##   - Following original: TukeyHSD(model, conf.level = 0.95)
##
## Interpretation:
##   - Significant F-test: at least one topic differs from others
##   - Tukey comparison: which specific pairs differ
##   - Positive difference: first topic has higher modularity (more fragmented)
##   - Negative difference: second topic has higher modularity
##
## Required input files:
##   - output/tables/modularity_scores.csv
##
## Output files:
##   - output/tables/table2_ftest_results.csv
##   - output/tables/tukey_comparisons.csv
################################################################################

library(dplyr)

cat("  Loading modularity scores...\n")

modularity_data <- read.csv("output/tables/modularity_scores.csv")

# ==============================================================================
# F-Test: Expert Coding
#
# Tests: H0: All topic means are equal
#        H1: At least one topic mean differs
#
# Model structure:
#   modularity ~ topic + factor(year)
#   - topic: categorical predictor (7 expert topic categories)
#   - factor(year): blocking variable to control for yearly variation
#   - This controls for the fact that all topics might have higher/lower
#     modularity in certain years (e.g., due to geopolitical events)
# ==============================================================================

cat("  Running F-test for expert-coded topics...\n")

expert_data <- modularity_data %>%
  dplyr::filter(coding == "Expert", !is.na(modularity))

# ANOVA with year as blocking variable
# Following original: aov(modularity ~ topic + factor(year))
expert_model <- aov(modularity ~ topic_display + factor(year), data = expert_data)
expert_summary <- summary(expert_model)

cat("\n  Expert Coding F-Test Results:\n")
print(expert_summary)

# Extract F-test results into dataframe
expert_ftest <- data.frame(
  Coding = "Expert",
  Source = c("Topic", "Year", "Residuals"),
  Df = c(expert_summary[[1]]$Df),
  SumSq = round(c(expert_summary[[1]]$`Sum Sq`), 4),
  MeanSq = round(c(expert_summary[[1]]$`Mean Sq`), 4),
  FValue = round(c(expert_summary[[1]]$`F value`), 2),
  pValue = c(expert_summary[[1]]$`Pr(>F)`)
)

# ==============================================================================
# F-Test: BERT Coding
#
# Same model structure for BERT-assigned topics
# Note: BERT topics are derived from text clustering, so they may have
# different characteristics than expert-coded topics
# ==============================================================================

cat("\n  Running F-test for BERT-coded topics...\n")

bert_data <- modularity_data %>%
  dplyr::filter(coding == "BERT", !is.na(modularity))

bert_model <- aov(modularity ~ topic_display + factor(year), data = bert_data)
bert_summary <- summary(bert_model)

cat("\n  BERT Coding F-Test Results:\n")
print(bert_summary)

bert_ftest <- data.frame(
  Coding = "BERT",
  Source = c("Topic", "Year", "Residuals"),
  Df = c(bert_summary[[1]]$Df),
  SumSq = round(c(bert_summary[[1]]$`Sum Sq`), 4),
  MeanSq = round(c(bert_summary[[1]]$`Mean Sq`), 4),
  FValue = round(c(bert_summary[[1]]$`F value`), 2),
  pValue = c(bert_summary[[1]]$`Pr(>F)`)
)

# Combine F-test results
ftest_results <- rbind(expert_ftest, bert_ftest)
ftest_results$pValue <- ifelse(ftest_results$pValue < 0.001, "<0.001",
                                round(ftest_results$pValue, 3))

write.csv(ftest_results, "output/tables/table2_ftest_results.csv", row.names = FALSE)
cat("  Saved F-test results to output/tables/table2_ftest_results.csv\n")

# ==============================================================================
# Tukey's Honest Significant Difference: Expert Coding
#
# For each pair of topics, tests whether their mean modularities differ.
# Uses Tukey's HSD which controls the family-wise error rate.
#
# Following original: TukeyHSD(model, conf.level = 0.95)
#
# Output interpretation:
#   - diff: difference in means (group1 - group2)
#   - lwr, upr: 95% confidence interval for difference
#   - p adj: adjusted p-value (controls multiple testing)
#   - Significant if p adj < 0.05 AND CI doesn't include 0
# ==============================================================================

cat("\n  Running Tukey comparisons for expert-coded topics...\n")

expert_tukey <- TukeyHSD(expert_model, "topic_display")
expert_tukey_df <- as.data.frame(expert_tukey$topic_display)
expert_tukey_df$Comparison <- rownames(expert_tukey_df)
expert_tukey_df$Coding <- "Expert"
expert_tukey_df$Significant <- ifelse(expert_tukey_df$`p adj` < 0.05, "*", "")

# ==============================================================================
# Tukey's Honest Significant Difference: BERT Coding
# ==============================================================================

cat("  Running Tukey comparisons for BERT-coded topics...\n")

bert_tukey <- TukeyHSD(bert_model, "topic_display")
bert_tukey_df <- as.data.frame(bert_tukey$topic_display)
bert_tukey_df$Comparison <- rownames(bert_tukey_df)
bert_tukey_df$Coding <- "BERT"
bert_tukey_df$Significant <- ifelse(bert_tukey_df$`p adj` < 0.05, "*", "")

# Combine Tukey results
tukey_results <- rbind(expert_tukey_df, bert_tukey_df)
tukey_results <- tukey_results %>%
  dplyr::select(Coding, Comparison, diff, lwr, upr, `p adj`, Significant) %>%
  dplyr::rename(
    Difference = diff,
    CI_Lower = lwr,
    CI_Upper = upr,
    p_adjusted = `p adj`
  ) %>%
  dplyr::arrange(Coding, p_adjusted)

write.csv(tukey_results, "output/tables/tukey_comparisons.csv", row.names = FALSE)
cat("  Saved Tukey comparisons to output/tables/tukey_comparisons.csv\n")

# ==============================================================================
# Summary of Significant Differences
# ==============================================================================

cat("\n  Significant pairwise differences (p < 0.05):\n\n")

sig_expert <- tukey_results %>%
  dplyr::filter(Coding == "Expert", Significant == "*") %>%
  dplyr::arrange(p_adjusted)

cat("  Expert Coding:\n")
if (nrow(sig_expert) > 0) {
  for (i in 1:min(10, nrow(sig_expert))) {
    cat(sprintf("    %s: diff=%.3f, p=%.4f\n",
                sig_expert$Comparison[i],
                sig_expert$Difference[i],
                sig_expert$p_adjusted[i]))
  }
  if (nrow(sig_expert) > 10) {
    cat("    ... and", nrow(sig_expert) - 10, "more significant pairs\n")
  }
} else {
  cat("    No significant differences\n")
}

sig_bert <- tukey_results %>%
  dplyr::filter(Coding == "BERT", Significant == "*") %>%
  dplyr::arrange(p_adjusted)

cat("\n  BERT Coding:\n")
if (nrow(sig_bert) > 0) {
  for (i in 1:min(10, nrow(sig_bert))) {
    cat(sprintf("    %s: diff=%.3f, p=%.4f\n",
                sig_bert$Comparison[i],
                sig_bert$Difference[i],
                sig_bert$p_adjusted[i]))
  }
  if (nrow(sig_bert) > 10) {
    cat("    ... and", nrow(sig_bert) - 10, "more significant pairs\n")
  }
} else {
  cat("    No significant differences\n")
}

# ==============================================================================
# ISR-PSE Community Membership
#
# Extracts Louvain community assignments for Israel-Palestine networks across
# all available years. Used to characterize the substantive composition of
# co-sponsorship blocs identified in the network analysis.
# ==============================================================================

cat("\n  Extracting ISR-PSE community membership across years...\n")

library(igraph)

isr_files <- list.files(
  "output/networks/expert",
  pattern = "^israel_palestine_\\d{4}\\.rds$",
  full.names = TRUE
)

isr_membership_list <- lapply(isr_files, function(path) {
  yr    <- as.integer(gsub(".*_(\\d{4})\\.rds$", "\\1", path))
  g     <- readRDS(path)
  set.seed(42)
  comm  <- cluster_louvain(g)
  data.frame(
    year      = yr,
    state     = V(g)$name,
    community = membership(comm),
    modularity = round(modularity(comm), 4),
    stringsAsFactors = FALSE
  )
})

isr_membership <- do.call(rbind, isr_membership_list)
isr_membership <- isr_membership[order(isr_membership$year, isr_membership$community), ]

write.csv(isr_membership, "output/tables/isr_pse_community_membership.csv", row.names = FALSE)
cat("  Saved ISR-PSE community membership to output/tables/isr_pse_community_membership.csv\n")

# Print summary: community sizes per year
cat("\n  ISR-PSE community sizes by year:\n")
summary_comm <- aggregate(state ~ year + community, data = isr_membership, FUN = length)
names(summary_comm)[3] <- "n_states"
print(summary_comm[order(summary_comm$year, summary_comm$community), ])
