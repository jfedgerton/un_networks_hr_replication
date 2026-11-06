###############################################################################
## 06_create_figures.R
## Generates all figures for the manuscript
##
## PURPOSE:
## Creates publication-ready figures comparing Expert and BERT topic codings
## and visualizing network modularity patterns over time.
##
## Figures produced:
##   1. Heatmap: Expert vs BERT topic overlap (Szymkiewicz-Simpson coefficient)
##   2. Alluvial: Flow of resolutions from Expert to BERT topics
##   3. Jaccard Similarity: Pairwise similarity between all topic pairs
##   4. Time series: Modularity over time by topic
##   5. Pairwise comparisons: Tukey HSD results
##
## Required input files:
##   - data/processed/combined_resolution_data.rds
##   - data/processed/bert_topics_assigned.csv
##   - output/tables/modularity_scores.csv
##   - output/tables/tukey_comparisons.csv
##
## Output files:
##   - output/figures/figure1_heatmap.pdf/png
##   - output/figures/figure2_alluvial.pdf/png
##   - output/figures/figure3_jaccard_similarity.pdf/png
##   - output/figures/figure4_modularity_time.pdf/png
##   - output/figures/figure5_pairwise_comparisons.pdf/png
##   - output/tables/expert_to_bert_flow.csv
##   - output/tables/jaccard_similarity_matrix.csv
################################################################################

# Load required libraries
library(dplyr)
library(ggplot2)
library(reshape2)
library(patchwork)  

# Check for ggalluvial package (required for alluvial/Sankey diagram)
if (!require(ggalluvial, quietly = TRUE)) {
  cat("  Installing ggalluvial package for alluvial plot...\n")
  install.packages("ggalluvial", repos = "https://cran.rstudio.com/")
  library(ggalluvial)
}

# Register serif for Windows PNG/PDF devices
if (.Platform$OS.type == "windows") {
  windowsFonts("serif" = windowsFont("serif"))
}

cat("  Loading data for figures...\n")

# Create output directories
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# Load data files
modularity_data <- read.csv("output/tables/modularity_scores.csv")
tukey_results   <- read.csv("output/tables/tukey_comparisons.csv")
combined_data   <- readRDS("data/processed/combined_resolution_data.rds")

# Set consistent ggplot theme for all figures
# serif throughout; centered titles
theme_set(theme_minimal(base_size = 14, base_family = "serif") +
            theme(
              panel.grid.minor = element_blank(),
              legend.position  = "bottom",
              text             = element_text(family = "serif"),
              plot.title       = element_text(hjust = 0.5, family = "serif"),
              plot.subtitle    = element_text(hjust = 0.5, family = "serif")
            ))

# ==============================================================================
# Table 1 Abbreviated Topic Name Helpers
#
# Mapping from full topic labels to abbreviated names used in Figures 1-6.
# Abbreviations follow the note in Table 1:
#   Expert: C&P, Cntry., ESC, Int'l Coop., ISR-PSE, Min., Phy. Int.
#   BERT:   UPR, Coop., Girls, Sudan, Intol., Pal., Enforced
#
# \n inserted in longer abbreviations so labels render on two lines cleanly.
# ==============================================================================

# Expert topic abbreviation (handles variations in full label strings)
abbrev_expert <- function(x) {
  dplyr::case_when(
    grepl("civil|c&p|civ.*pol",          x, ignore.case = TRUE) ~ "C&P",
    grepl("country|cntry",               x, ignore.case = TRUE) ~ "Cntry.",
    grepl("economic|esc|social.*cult",   x, ignore.case = TRUE) ~ "ESC",
    grepl("international|int.*coop",     x, ignore.case = TRUE) ~ "Int'l\nCoop.",
    grepl("israel|palest|isr.pse",       x, ignore.case = TRUE) ~ "ISR-PSE",
    grepl("minorit|min\\.",              x, ignore.case = TRUE) ~ "Min.",
    grepl("physical|phy.*int",           x, ignore.case = TRUE) ~ "Phy.\nInt.",
    TRUE ~ x
  )
}

# BERT topic abbreviation (matched against topic_display values set in 04_network_analysis.R)
abbrev_bert <- function(x) {
  dplyr::case_when(
    grepl("enforced|disappear|transitional",            x, ignore.case = TRUE) ~ "Enforced",
    grepl("repl(y|ies)|upr|periodic|universal|govt",   x, ignore.case = TRUE) ~ "UPR",
    grepl("girl|women|gender|trafficking",              x, ignore.case = TRUE) ~ "Girls",
    grepl("sudan|belarus|central.afric",                x, ignore.case = TRUE) ~ "Sudan",
    grepl("intoleran|religion|belief|racism",          x, ignore.case = TRUE) ~ "Intol.",
    grepl("terrori|cooperation|enhancement|solidarity", x, ignore.case = TRUE) ~ "Coop.",
    grepl("palestin|jerusalem|territory|syrian",        x, ignore.case = TRUE) ~ "Pal.",
    TRUE ~ x
  )
}

# ------------------------------------------------------------------------------
# Load BERT Topics with TF-IDF Labels
# ------------------------------------------------------------------------------

bert_topics <- read.csv("data/processed/bert_topics_assigned.csv")

if ("tfidf_label" %in% names(bert_topics)) {
  cat("  Using TF-IDF labels for BERT topics\n")
  bert_topics <- bert_topics %>%
    dplyr::rename(bert_topic_label = tfidf_label, bert_topic_id = topic) %>%
    dplyr::filter(bert_topic_id != -1) %>%
    dplyr::distinct(id, .keep_all = TRUE)
} else {
  cat("  Using top_words labels for BERT topics (TF-IDF labels not found)\n")
  bert_topics <- bert_topics %>%
    dplyr::rename(bert_topic_label = top_words, bert_topic_id = topic) %>%
    dplyr::filter(bert_topic_id != -1) %>%
    dplyr::distinct(id, .keep_all = TRUE)
}

# ==============================================================================
# Figure 1: Expert vs BERT Topic Overlap Heatmap
# Uses Szymkiewicz-Simpson overlap coefficient
#
# CHANGES:
#   - Axis labels replaced with Table 1 abbreviations (with \n for two-line render)
#   - Color scheme changed to viridis (classic purple -> green -> yellow)
# ==============================================================================

cat("  Creating Figure 1: Topic overlap heatmap (Szymkiewicz-Simpson coefficient)...\n")

overlap_data <- combined_data %>%
  dplyr::filter(topic_text != "Uncoded" & !is.na(topic_text)) %>%
  dplyr::left_join(bert_topics %>% dplyr::select(id, bert_topic_label), by = "id") %>%
  dplyr::filter(!is.na(bert_topic_label))

cat("    Resolutions with both Expert and BERT coding:", nrow(overlap_data), "\n")

overlap_matrix <- table(overlap_data$topic_text, overlap_data$bert_topic_label)

# Calculate Szymkiewicz-Simpson Overlap Coefficient
# Formula: |A ∩ B| / min(|A|, |B|)
overlap_coef           <- matrix(0, nrow = nrow(overlap_matrix), ncol = ncol(overlap_matrix))
rownames(overlap_coef) <- rownames(overlap_matrix)
colnames(overlap_coef) <- colnames(overlap_matrix)

for (i in 1:nrow(overlap_matrix)) {
  for (j in 1:ncol(overlap_matrix)) {
    min_size <- min(sum(overlap_matrix[i, ]), sum(overlap_matrix[, j]))
    if (min_size > 0) {
      overlap_coef[i, j] <- overlap_matrix[i, j] / min_size
    }
  }
}

overlap_long           <- reshape2::melt(overlap_coef)
names(overlap_long)    <- c("Expert", "BERT", "Coefficient")

# Apply Table 1 abbreviations to axis label columns
overlap_long <- overlap_long %>%
  dplyr::mutate(
    Expert_abbr = abbrev_expert(as.character(Expert)),
    BERT_abbr   = abbrev_bert(as.character(BERT))
  )

# Sort axes: Expert rows and BERT columns ordered by their maximum overlap coefficient
# (heaviest overlap at top-left, least at bottom-right)
expert_order <- overlap_long %>%
  dplyr::group_by(Expert_abbr) %>%
  dplyr::summarise(max_coef = max(Coefficient), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(max_coef)) %>%
  dplyr::pull(Expert_abbr)

bert_order <- overlap_long %>%
  dplyr::group_by(BERT_abbr) %>%
  dplyr::summarise(max_coef = max(Coefficient), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(max_coef)) %>%
  dplyr::pull(BERT_abbr)

overlap_long <- overlap_long %>%
  dplyr::mutate(
    Expert_abbr = factor(Expert_abbr, levels = rev(expert_order)),  # rev so top = highest
    BERT_abbr   = factor(BERT_abbr,   levels = bert_order)
  )

fig1 <- ggplot(overlap_long,
               aes(x = BERT_abbr, y = Expert_abbr, fill = Coefficient)) +
  geom_tile(color = "white") +
  # Cell numbers removed — colors convey the values clearly
  scale_fill_viridis_c(
    name   = "Overlapping\nCoefficient",
    limits = c(0, 1),
    option = "viridis"   # classic viridis palette (purple -> green -> yellow)
  ) +
  labs(
    x = "BERT topic label (unsupervised learning)",
    y = "Expert topic label (research team)"
  ) +
  guides(
    fill = guide_colorbar(
      direction      = "horizontal",
      title.position = "top",
      barwidth       = unit(5, "cm"),
      barheight      = unit(0.4, "cm")
    )
  ) +
  theme(
    plot.title      = element_text(size = 11, face = "bold", hjust = 0.5, family = "serif"),
    axis.text.x     = element_text(angle = 0, hjust = 0.5, size = 10, family = "serif",
                                   lineheight = 0.85),
    axis.text.y     = element_text(size = 10, family = "serif", lineheight = 0.85),
    axis.title.x    = element_text(size = 10, family = "serif"),
    axis.title.y    = element_text(size = 10, family = "serif"),
    legend.position = "bottom",
    legend.text     = element_text(size = 9, family = "serif"),
    legend.title    = element_text(size = 10, family = "serif", hjust = 0.5),
    plot.margin     = margin(t = 2, r = 5, b = 5, l = 8, unit = "mm")
  )

print(fig1)

# Save at ~display width so fonts don't shrink when LaTeX scales the image.
# At width=7, displayed at \linewidth (~6.3"), scale ≈ 0.9 → 10pt renders at 9pt.
ggsave("output/figures/figure1_heatmap.pdf", fig1, width = 7, height = 5.5)
ggsave("output/figures/figure1_heatmap.png", fig1, width = 7, height = 5.5, dpi = 300)
cat("    Saved: figure1_heatmap.pdf/png\n")

# ==============================================================================
# Figure 2: Alluvial Plot - Expert to BERT Topic Flow
#
# CHANGES:
#   - Abbreviated names (with \n) used in strata labels
#   - Text size increased throughout
#   - Image width expanded (16 inches)
# ==============================================================================

cat("  Creating Figure 2: Alluvial plot (Expert to BERT topic flow)...\n")

alluvial_data <- overlap_data %>%
  dplyr::mutate(
    Expert_abbr = abbrev_expert(topic_text),
    BERT_abbr   = abbrev_bert(bert_topic_label)
  ) %>%
  dplyr::group_by(Expert_abbr, BERT_abbr) %>%
  dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
  dplyr::rename(Expert = Expert_abbr, BERT = BERT_abbr, Freq = count)

fig2 <- ggplot(alluvial_data,
               aes(axis1 = Expert, axis2 = BERT, y = Freq)) +
  geom_alluvium(aes(fill = Expert), width = 1/12, alpha = 0.7) +
  geom_stratum(width = 1/6, fill = "gray90", color = "gray50") +
  geom_text(stat = "stratum",
            aes(label = after_stat(stratum)),
            size = 5, angle = 0, lineheight = 0.85, family = "serif") +
  scale_x_continuous(breaks = 1:2,
                     labels = c("Expert Topic", "BERT Topic"),
                     expand = c(0.15, 0.05)) +
  scale_fill_brewer(palette = "Set2", name = "Expert Topic") +
  labs(y = "", title = "Number of Resolutions") +
  theme_minimal(base_family = "serif") +
  theme(
    legend.position  = "none",
    legend.text      = element_text(size = 13, family = "serif"),
    legend.title     = element_text(size = 14, family = "serif", face = "bold"),
    legend.key.size  = unit(0.9, "lines"),
    axis.text.x      = element_text(size = 15, face = "bold", family = "serif"),
    axis.text.y      = element_blank(),
    axis.ticks       = element_blank(),
    panel.grid       = element_blank(),
    text             = element_text(size = 13, family = "serif"),
    plot.title       = element_text(size = 15, face = "bold", hjust = 0.5, family = "serif"),
    plot.subtitle    = element_text(size = 13, color = "gray40", hjust = 0.5, family = "serif")
  )
print(fig2)

# Save at 9x6.5"; Overleaf scales to ~6.3" wide (factor ~0.70).
# geom_text size=5mm * 0.70 = 3.5mm ~ 10pt on page.
ggsave("output/figures/figure2_alluvial.pdf", fig2, width = 9, height = 6.5)
ggsave("output/figures/figure2_alluvial.png", fig2, width = 9, height = 6.5, dpi = 300)

# Create summary table (using original topic labels for the CSV)
flow_summary <- overlap_data %>%
  dplyr::group_by(topic_text, bert_topic_label) %>%
  dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
  dplyr::rename(Expert = topic_text, BERT = bert_topic_label, Freq = count) %>%
  dplyr::arrange(Expert, dplyr::desc(Freq)) %>%
  dplyr::group_by(Expert) %>%
  dplyr::mutate(
    pct  = round(100 * Freq / sum(Freq), 1),
    rank = dplyr::row_number()
  ) %>%
  dplyr::ungroup()

write.csv(flow_summary, "output/tables/expert_to_bert_flow.csv", row.names = FALSE)
cat("    Saved: figure2_alluvial.pdf/png and expert_to_bert_flow.csv\n")

# ==============================================================================
# Figure 3: Jaccard Similarity Matrix
#
# CHANGES:
#   - Abbreviated labels (with \n) for all row/column topic names
#   - Figure dimensions increased (14 x 12) for readability
#   - Text sizes increased
# ==============================================================================

cat("  Creating Figure 3: Jaccard similarity matrix...\n")

resolution_topics <- overlap_data %>%
  dplyr::select(id, expert_topic = topic_text, bert_topic = bert_topic_label)

expert_topics_unique <- unique(resolution_topics$expert_topic)
bert_topics_unique   <- unique(resolution_topics$bert_topic)

# Build abbreviated display labels for matrix axes
expert_abbr_labels <- paste0("E: ", abbrev_expert(expert_topics_unique))
bert_abbr_labels   <- paste0("B: ", abbrev_bert(bert_topics_unique))

all_topics      <- c(paste0("Expert: ", expert_topics_unique),
                     paste0("BERT: ",   bert_topics_unique))
all_topics_abbr <- c(expert_abbr_labels, bert_abbr_labels)

n_res    <- nrow(resolution_topics)
n_topics <- length(all_topics)

membership_matrix           <- matrix(0, nrow = n_res, ncol = n_topics)
colnames(membership_matrix) <- all_topics
rownames(membership_matrix) <- resolution_topics$id

for (i in 1:n_res) {
  expert_col <- paste0("Expert: ", resolution_topics$expert_topic[i])
  bert_col   <- paste0("BERT: ",   resolution_topics$bert_topic[i])
  membership_matrix[i, expert_col] <- 1
  membership_matrix[i, bert_col]   <- 1
}

# Calculate Jaccard similarity: |A ∩ B| / |A ∪ B|
jaccard_matrix           <- matrix(0, nrow = n_topics, ncol = n_topics)
rownames(jaccard_matrix) <- all_topics
colnames(jaccard_matrix) <- all_topics

for (i in 1:n_topics) {
  for (j in 1:n_topics) {
    set_i        <- which(membership_matrix[, i] == 1)
    set_j        <- which(membership_matrix[, j] == 1)
    intersection <- length(intersect(set_i, set_j))
    union        <- length(union(set_i, set_j))
    if (union > 0) jaccard_matrix[i, j] <- intersection / union
  }
}

write.csv(jaccard_matrix, "output/tables/jaccard_similarity_matrix.csv")

jaccard_long        <- reshape2::melt(jaccard_matrix)
names(jaccard_long) <- c("Topic1", "Topic2", "Jaccard")

# Map full topic names -> abbreviated display labels
topic_abbr_lookup <- setNames(all_topics_abbr, all_topics)
jaccard_long <- jaccard_long %>%
  dplyr::mutate(
    Topic1_abbr = topic_abbr_lookup[as.character(Topic1)],
    Topic2_abbr = topic_abbr_lookup[as.character(Topic2)]
  )
jaccard_long_cross <- jaccard_long %>%
  dplyr::filter(
    (startsWith(as.character(Topic1), "Expert:") & startsWith(as.character(Topic2), "BERT:")) |
      (startsWith(as.character(Topic1), "BERT:")   & startsWith(as.character(Topic2), "Expert:"))
  )

fig3 <- ggplot(jaccard_long_cross,
               aes(x = Topic2_abbr, y = Topic1_abbr, fill = Jaccard)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = ifelse(Jaccard > 0.1 | Topic1 == Topic2,
                               sprintf("%.2f", Jaccard), "")),
            size = 2.2, color = "black") +
  scale_fill_gradient2(
    low      = "#FFFFFF",
    mid      = "#FEE08B",
    high     = "#D53E4F",
    midpoint = 0.3,
    name     = "Jaccard\nSimilarity",
    limits   = c(0, 1)
  ) +
  labs(x = "", y = "") +
  theme(
    plot.title      = element_text(size = 11, face = "bold", hjust = 0.5, family = "serif"),
    plot.subtitle   = element_text(size = 9, color = "gray40", hjust = 0.5, family = "serif"),
    axis.text.x     = element_text(angle = 45, hjust = 1, size = 9, family = "serif",
                                   lineheight = 0.85),
    axis.text.y     = element_text(size = 9, family = "serif", lineheight = 0.85),
    legend.position = "right",
    legend.text     = element_text(size = 8, family = "serif"),
    legend.title    = element_text(size = 9, family = "serif")
  ) +
  coord_fixed()
print(fig3)

# Save at 7" wide; displayed at \linewidth (~6.3"), scale ≈ 0.9 → 10pt renders at ~9pt.
ggsave("output/figures/figure3_jaccard_similarity.pdf", fig3, width = 7, height = 6.5)
ggsave("output/figures/figure3_jaccard_similarity.png", fig3, width = 7, height = 6.5, dpi = 300)
cat("    Saved: figure3_jaccard_similarity.pdf/png and jaccard_similarity_matrix.csv\n")

# ==============================================================================
# Figure 4: Modularity Over Time by Topic
#
# CHANGES:
#   - Split into two SEPARATE plots (Expert | BERT) joined with patchwork +
#   - [E] / [B] prefixes removed from legend (coding shown in panel title instead)
#   - Abbreviated topic names from Table 1
#   - Consistent decimal x-offset per topic so points at the same year are
#     spread apart and identifiable ("noise" = systematic, not random)
# ==============================================================================

cat("  Creating Figure 4: Modularity time series...\n")

plot_data <- modularity_data %>%
  dplyr::filter(!is.na(modularity)) %>%
  dplyr::mutate(
    # Abbreviated topic labels (no [E]/[B] prefix — shown in panel title)
    topic_abbr = dplyr::case_when(
      coding == "Expert" ~ dplyr::case_when(
        grepl("israel|palest",   topic_display, ignore.case = TRUE) ~ "ISR-PSE",
        grepl("country",         topic_display, ignore.case = TRUE) ~ "Cntry.",
        grepl("civil",           topic_display, ignore.case = TRUE) ~ "C&P",
        grepl("economic",        topic_display, ignore.case = TRUE) ~ "ESC",
        grepl("international",   topic_display, ignore.case = TRUE) ~ "Int'l Coop.",
        grepl("minorit",         topic_display, ignore.case = TRUE) ~ "Min.",
        grepl("physical",        topic_display, ignore.case = TRUE) ~ "Phy. Int.",
        TRUE ~ substr(topic_display, 1, 20)
      ),
      coding == "BERT" ~ dplyr::case_when(
        grepl("enforced|disappear|transitional",             topic_display, ignore.case = TRUE) ~ "Enforced",
        grepl("repl(y|ies)|upr|periodic|universal|govt",    topic_display, ignore.case = TRUE) ~ "UPR",
        grepl("girl|women|gender|trafficking",               topic_display, ignore.case = TRUE) ~ "Girls",
        grepl("sudan|belarus|central.afric",                 topic_display, ignore.case = TRUE) ~ "Sudan",
        grepl("intoleran|religion|belief|racism",           topic_display, ignore.case = TRUE) ~ "Intol.",
        grepl("terrori|cooperation|enhancement|solidarity",  topic_display, ignore.case = TRUE) ~ "Coop.",
        grepl("palestin|jerusalem|territory|syrian",         topic_display, ignore.case = TRUE) ~ "Pal.",
        TRUE ~ substr(topic_display, 1, 20)
      ),
      TRUE ~ substr(topic_display, 1, 20)
    )
  )

# Assign a consistent x-offset per topic within each coding panel.
# Formula: positions span [1/(n+2), n/(n+2)] — no topic lands at 0 or 1
# (i.e. at the year boundary), preventing overlap between adjacent years.
# Centered around the year by subtracting the midpoint of that range.
plot_data <- plot_data %>%
  dplyr::group_by(coding) %>%
  dplyr::mutate(
    topic_rank = as.integer(factor(topic_abbr, levels = sort(unique(topic_abbr)))),
    n_unique   = dplyr::n_distinct(topic_abbr)
    # slot i out of (n+2): positions i/(n+2), centered around year
    
  ) %>%
  dplyr::ungroup() 

temp_loc <- plot_data %>% 
  distinct(topic, coding) %>% 
  mutate(xpos = rep(seq(0.1, 0.9, length.out = 7), 2))

plot_data <- plot_data %>% 
  left_join(temp_loc) %>%
  mutate(year_jittered = year + xpos)

# Compute the yearly mean modularity (= the step line value) per coding panel.
# Lollipop segments will go from this mean UP or DOWN to each topic's actual value.
year_means <- plot_data %>%
  dplyr::group_by(coding, year) %>%
  dplyr::summarise(year_mean = mean(modularity, na.rm = TRUE), .groups = "drop")

plot_data <- plot_data %>%
  dplyr::left_join(year_means, by = c("coding", "year"))

# ---------- Color palettes (one per panel) ------------------------------------

expert_colors <- c(
  "C&P"         = "#D4A6C8",
  "Cntry."      = "#EDC948",
  "ESC"         = "#A0CBE8",
  "Int'l Coop." = "#8CD17D",
  "ISR-PSE"     = "#499894",
  "Min."        = "#FF9DA7",
  "Phy. Int."   = "#FFBE7D"
)

bert_colors <- c(
  "Enforced" = "#4E79A7",
  "UPR"      = "#F28E2B",
  "Girls"    = "#E15759",
  "Sudan"    = "#76B7B2",
  "Intol."   = "#59A14F",
  "Coop."    = "#B07AA1",
  "Pal."     = "#9C755F"
)

# ---------- Figure theme -------------------------------------------------------
fig4_theme <- theme(
  legend.position  = "bottom",
  legend.text      = element_text(size = 14, family = "serif"),
  legend.title     = element_text(size = 14, family = "serif", face = "bold"),
  legend.key.size  = unit(0.7, "lines"),
  legend.spacing.x = unit(0.05, "cm"),
  strip.text       = element_text(face = "bold", size = 16, family = "serif"),
  axis.text        = element_text(size = 15, family = "serif"),
  axis.title       = element_text(size = 16, family = "serif"),
  plot.title       = element_text(size = 16, face = "bold", hjust = 0.5, family = "serif")
)

# ---------- Step mean line — fully fills the panel width ----------------------
x_min <- min(plot_data$year) - 0.3
x_max <- max(plot_data$year) + 0.3

step_line <- plot_data %>%
  dplyr::group_by(coding, year) %>%
  dplyr::summarise(mean_mod = mean(modularity, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(coding, year) %>%
  dplyr::group_by(coding) %>%
  dplyr::mutate(
    year_start = dplyr::if_else(dplyr::row_number() == 1, x_min, as.numeric(year)),
    year_end   = dplyr::lead(as.numeric(year), default = x_max)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(line_label = "Mean modularity (all topics)")

step_connectors <- step_line %>%
  dplyr::group_by(coding) %>%
  dplyr::mutate(next_mean = dplyr::lead(mean_mod)) %>%
  dplyr::filter(!is.na(next_mean)) %>%
  dplyr::ungroup()

plot_data$coding       <- factor(plot_data$coding,       levels = c("Expert", "BERT"))
step_line$coding       <- factor(step_line$coding,       levels = c("Expert", "BERT"))
step_connectors$coding <- factor(step_connectors$coding, levels = c("Expert", "BERT"))

# ---------- Single facet_wrap figure ------------------------------------------
fig4 <- ggplot(plot_data,
               aes(x = year_jittered, y = modularity, color = topic_abbr)) +
  geom_segment(aes(xend = year_jittered, yend = year_mean),
               alpha = 0.7, linewidth = 0.8) +
  geom_point(size = 2.5) +
  geom_segment(data = step_line,
               aes(x = year_start, xend = year_end,
                   y = mean_mod,   yend = mean_mod,
                   linetype = line_label),
               color = "black", linewidth = 1.2, inherit.aes = FALSE) +
  geom_segment(data = step_connectors,
               aes(x = year_end, xend = year_end,
                   y = mean_mod, yend = next_mean),
               color = "black", linewidth = 1.2, inherit.aes = FALSE) +
  facet_wrap(~coding) +
  scale_x_continuous(
    breaks = seq(2006, max(plot_data$year), by = 4),
    limits = c(x_min, x_max),
    expand = c(0, 0)
  ) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_color_manual(name = "Topic", values = c(expert_colors, bert_colors)) +
  scale_linetype_manual(name = "", values = c("Mean modularity (all topics)" = "solid"),
                        guide = "none") +
  labs(x = "Year", y = "Modularity") +
  fig4_theme +
  guides(color = guide_legend(nrow = 2, order = 1))

ggsave("output/figures/figure4_modularity_time.pdf", fig4, width = 8, height = 5.5)
ggsave("output/figures/figure4_modularity_time.png", fig4, width = 8, height = 5.5, dpi = 300)
cat("    Saved: figure4_modularity_time.pdf/png\n")

# ==============================================================================
# Figure 5: Pairwise Comparisons (Tukey HSD)
# Shows which topic pairs have significantly different modularity
# ==============================================================================

cat("  Creating Figure 5: Pairwise comparisons (Tukey HSD)...\n")

# Abbreviate the Comparison labels for Figure 5 using Table 1 names.
# Comparisons are formatted "TopicA-TopicB"; topic names may themselves
# contain hyphens (Israel-Palestine -> ISR-PSE), so we protect that
# substitution with a temporary placeholder before swapping the separator.
abbrev_comparison_fig5 <- function(comp) {
  # Expert topic names -> abbreviations (Table 1)
  comp <- gsub("Israel-Palestine",             "ISR-PSE",       comp, fixed = TRUE)
  comp <- gsub("International Cooperation",    "Int'l Coop.",   comp, fixed = TRUE)
  comp <- gsub("Economic, Social & Cultural",  "ESC",           comp, fixed = TRUE)
  comp <- gsub("Economic, Social and Cultural","ESC",           comp, fixed = TRUE)
  comp <- gsub("Civil & Political",            "C&P",           comp, fixed = TRUE)
  comp <- gsub("Civil and Political",          "C&P",           comp, fixed = TRUE)
  comp <- gsub("Physical Integrity",           "Phy. Int.",     comp, fixed = TRUE)
  comp <- gsub("Minorities",                   "Min.",          comp, fixed = TRUE)
  comp <- gsub("Country",                      "Cntry.",        comp, fixed = TRUE)
  # BERT topic names -> abbreviations (updated to match tfidf display names from
  # 04_network_analysis.R topic_display map)
  comp <- gsub("Palestinian Territory, Jerusalem, Occupied", "Pal.",     comp, fixed = TRUE)
  comp <- gsub("Religion, Belief, Intolerance, Racism",      "Intol.",   comp, fixed = TRUE)
  comp <- gsub("Cooperation, Enhancement, Solidarity",        "Coop.",   comp, fixed = TRUE)
  comp <- gsub("Govt., Universal Periodic Review",           "UPR",      comp, fixed = TRUE)
  comp <- gsub("Girls, Women, Gender, Trafficking",          "Girls",    comp, fixed = TRUE)
  comp <- gsub("Belarus, Sudan, Central African",            "Sudan",    comp, fixed = TRUE)
  comp <- gsub("Enforced, Truth, Disappearances",            "Enforced", comp, fixed = TRUE)
  # Protect hyphens inside topic names, then replace the "-" pair separator with " vs. "
  comp <- gsub("ISR-PSE",     "ISR\u00b7PSE",  comp, fixed = TRUE)
  comp <- gsub("Phy. Int.",   "Phy\u00b7Int.", comp, fixed = TRUE)
  comp <- gsub("Int'l Coop.", "Intl\u00b7Coop", comp, fixed = TRUE)
  comp <- gsub("-",           " vs. ",          comp, fixed = TRUE)
  comp <- gsub("ISR\u00b7PSE",    "ISR-PSE",    comp, fixed = TRUE)
  comp <- gsub("Phy\u00b7Int.",   "Phy. Int.",  comp, fixed = TRUE)
  comp <- gsub("Intl\u00b7Coop", "Int'l Coop.", comp, fixed = TRUE)
  comp
}

tukey_plot_data <- tukey_results %>%
  dplyr::mutate(
    Significant     = ifelse(p_adjusted < 0.05, "Significant (95% CI)", "Not significant"),
    Coding_label    = ifelse(Coding == "Expert", "Expert coding", "BERT coding"),
    Comparison_abbr = sapply(Comparison, abbrev_comparison_fig5)
  ) %>%
  mutate(
    Coding_label = factor(Coding_label, levels = c('Expert coding', 'BERT coding'))
  )

fig5 <- ggplot(tukey_plot_data,
               aes(x = reorder(Comparison_abbr, Difference),
                   y = Difference,
                   color = Significant)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
  geom_point(size = 2.5) +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.3, linewidth = 0.7) +
  coord_flip() +
  facet_wrap(~Coding_label, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c("Significant (95% CI)" = "#2166AC",   # blue
                                "Not significant"         = "gray60")) +
  labs(
    x     = "",
    y     = "Difference in Mean Modularity",
    color = ""
  ) +
  theme(
    legend.position = "bottom",
    # Single-line labels: smaller y-axis text is fine, no overlap risk.
    # Sizes compensate for Overleaf scaling 11" -> ~6.3" (factor ~0.57):
    # size 16 -> ~9pt, size 18 -> ~10pt on the printed page.
    legend.text     = element_text(size = 16, family = "serif"),
    axis.text.y     = element_text(size = 14, family = "serif", color = "black"),
    axis.text.x     = element_text(size = 16, family = "serif", color = "black"),
    axis.title      = element_text(size = 16, family = "serif", color = "black"),
    strip.text      = element_text(face = "bold", size = 18, family = "serif"),
    plot.title      = element_text(size = 16, face = "bold", hjust = 0.5, family = "serif"),
    plot.subtitle   = element_text(size = 13, color = "gray40", hjust = 0.5, family = "serif")
  )

# Saved at 11x9"; single-line labels need less height. Overleaf scales to ~6.3" wide.
ggsave("output/figures/figure5_pairwise_comparisons.pdf", fig5, width = 11, height = 9)
ggsave("output/figures/figure5_pairwise_comparisons.png", fig5, width = 11, height = 9, dpi = 300)
cat("    Saved: figure5_pairwise_comparisons.pdf/png\n")

# ==============================================================================
# Summary
# ==============================================================================

cat("\n  All figures saved:\n")
cat("    - figure1_heatmap.pdf/png (Expert vs BERT topic overlap)\n")
cat("    - figure2_alluvial.pdf/png (Resolution flow from Expert to BERT)\n")
cat("    - figure3_jaccard_similarity.pdf/png (Jaccard similarity matrix)\n")
cat("    - figure4_modularity_time.pdf/png (Modularity time series)\n")
cat("    - figure5_pairwise_comparisons.pdf/png (Tukey HSD results)\n")
cat("\n  Supporting data saved:\n")
cat("    - output/tables/expert_to_bert_flow.csv\n")
cat("    - output/tables/jaccard_similarity_matrix.csv\n")

# ==============================================================================
# Copy outputs to Overleaf (Dropbox sync)
# ==============================================================================

overleaf_figures <- "C:/Users/cecil/Dropbox/Apps/Overleaf/un_human_rights_gen_science/figures"
overleaf_tables  <- "C:/Users/cecil/Dropbox/Apps/Overleaf/un_human_rights_gen_science/tables"

if (dir.exists(overleaf_figures)) {
  png_files <- list.files("output/figures", pattern = "\\.png$", full.names = TRUE)
  invisible(file.copy(png_files, overleaf_figures, overwrite = TRUE))
  cat("  Copied", length(png_files), "PNG files -> Overleaf figures/\n")
} else {
  cat("  WARNING: Overleaf figures folder not found:", overleaf_figures, "\n")
}

if (dir.exists(overleaf_tables)) {
  invisible(file.copy("output/tables/table1_resolutions.tex", overleaf_tables, overwrite = TRUE))
  cat("  Copied table1_resolutions.tex -> Overleaf tables/\n")
} else {
  cat("  WARNING: Overleaf tables folder not found:", overleaf_tables, "\n")
}
