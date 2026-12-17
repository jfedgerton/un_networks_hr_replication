# Replication Materials

**Human Rights Consolidation or Fragmentation? A Network Analysis of Resolution Sponsorship in the UN Human Rights Council**

Jared Edgerton, Gino Pauselli, and Cecilia Cavero

- **Paper:** *Network Science* 14, e24 (2026). https://doi.org/10.1017/nws.2026.10041
- **Data archive:** Harvard Dataverse, https://doi.org/10.7910/DVN/O6VVDS
- **Note:** Run in a UTF-8 locale (e.g., `LC_ALL=C.UTF-8 Rscript run_all.R` on Linux). Country-name cleaning uses non-ASCII patterns.

---

## Directory Structure

```
un_networks_hr/
│
├── README.md                    # This file
├── run_all.R                    # Master script to run complete analysis
│
├── data/
│   ├── raw/
│   │   ├── unhrc_resolutions_2006_2020.rds         # Resolution data 2006-2020
│   │   ├── unhrc_resolutions_2021_2024.rds         # Resolution data 2021-2024
│   │   ├── topics.xlsx                              # Expert topic coding
│   │   ├── bert_topic_model_data_original.csv      # Original BERT input corpus
│   │   └── bert_topic_assignments_original.csv     # Original BERT topic assignments
│   │
│   └── processed/
│       ├── combined_resolution_data.rds             # Merged + cleaned resolution data
│       ├── bert_topic_model_data.csv                # Preprocessed text corpus (BERT input)
│       ├── bert_topics_assigned.csv                 # Pre-computed BERT topics (reanalysis)
│       ├── bert_topic_tfidf_labels.csv              # TF-IDF topic label lookup table
│       ├── bert_topic_model_data_with_best_topics.csv  # Legacy output (original run)
│       └── country_lookup.rds                       # Country name standardization lookup
│
├── code/
│   ├── 00_standardize_data.R        # Country name standardization (called per pass)
│   ├── 01_data_preparation.R        # Combine and clean resolution data
│   ├── 02_bert_topic_model.py       # BERT topic classification (Python)
│   ├── 03_create_networks.R         # Build co-sponsorship networks
│   ├── 04_network_analysis.R        # Modularity and community detection
│   ├── 05_statistical_tests.R       # F-tests and Tukey comparisons
│   ├── 06_create_figures.R          # Generate all paper figures
│   └── 07_alternative_specs.R       # Robustness checks (Fast-Greedy, Infomap)
│
├── utils/
│   ├── country_standardization.R    # Country name cleaning functions
│   ├── network_functions.R          # Network construction utilities
│   ├── network_utils.R              # Additional network helper functions
│   └── data_loader.R                # Data loading helpers
│
├── supplementary/                   # Supplementary materials (populated by run_all.R)
│   ├── figure6_alt_specs_louvain.png
│   ├── figure6_alt_specs_infomap.png
│   ├── figure6_alt_specs_fast_greedy.png
│   └── gam_models/                  # Fitted GAM coefficients and p-values
│
└── output/                          # Created by run_all.R
    ├── figures/                     # All figures for paper (PDF + PNG)
    ├── tables/                      # All tables for paper (CSV)
    ├── networks/                    # Network objects by topic/year
    ├── matrices/                    # Adjacency matrices
    ├── gam_models/                  # Fitted GAM models
    └── run_2020/                    # Archived 2006-2020 results (original analysis)
        ├── figures/
        ├── tables/
        ├── networks/
        ├── matrices/
        └── gam_models/
```

---

## Instructions for Replication

### Quick Start (Recommended)

To replicate all results from raw data:

```r
# In R/RStudio
source("run_all.R")
```

Or from command line:

```bash
Rscript run_all.R
```

This will run the full analysis **twice**:

1. **Pass 1 (2006–2020):** Analysis only including 2006-2020. Results are archived to `output/run_2020/`.
2. **Pass 2 (2006–2024):** Extended analysis including all 2006–2024 resolutions. Results are saved to `output/` (main). **This 2006–2024 pass is the analysis reported in the published article (Network Science 2026).**

**Reproducibility:** Louvain and Infomap community detection are randomized in igraph. As of December 2026, `set.seed(123)` is set immediately before every community-detection call (`code/04_network_analysis.R`, `code/07_alternative_specs.R`, `utils/network_functions.R`), so repeated runs give identical modularity scores, Table 2 and Tukey results. Published values were produced without a seed. Across 30 unseeded runs, the Table 2 topic F ranged 14.9–15.0 (expert) and 22.7–22.9 (BERT), and all Tukey significance calls were unchanged. The ISR-PSE membership table keeps its original `set.seed(42)` so it matches the published table.

Within each pass, the pipeline:

1. Standardizes country names
2. Builds co-sponsorship networks
3. Computes modularity scores
4. Runs statistical tests
5. Generates all figures and tables
6. Produces alternative specification robustness checks

**Note on BERT Topics:** The BERT topics reported in the paper are the saved assignments in `data/processed/bert_topics_assigned.csv`, which `run_all.R` uses by default. Use this file to replicate the published results. Rerunning the BERT script will not reproduce these topics exactly, because BERTopic results vary across library versions and machines. In a November 2026 check, a rerun produced fewer topics but the same Table 2 conclusions (a significant topic effect and no year effect). The folder `data/processed/bert_topic_model/` comes from a different run and is not the model behind Table 1. To regenerate topics anyway, delete the saved file and run the Python script before calling `run_all.R`:

```bash
python code/02_bert_topic_model.py
```

### Step-by-Step Replication

#### Step 0: Data Standardization

```r
source("code/00_standardize_data.R")
```

Standardizes country names across all resolution data for consistent network construction.

#### Step 1: Data Preparation

```r
source("code/01_data_preparation.R")
```

Combines 2006-2020 and 2021-2024 resolution data, standardizes country names, and prepares text for topic modeling.

**Inputs:** `data/raw/unhrc_resolutions_*.rds`, `data/raw/topics.xlsx`
**Outputs:** `data/processed/combined_resolution_data.rds`, `data/processed/bert_topic_model_data.csv`

#### Step 2: BERT Topic Classification

```bash
python code/02_bert_topic_model.py
```

Runs BERTopic to classify resolutions into data-driven topics. UMAP is fitted once; the script then performs a grid search over `min_cluster_size` ∈ {30, 50} × k ∈ 3–29. For each `min_cluster_size`, HDBSCAN is refitted and BERTopic is evaluated across the k range. The `(min_cluster_size, k)` combination maximizing silhouette score (computed on the shared UMAP space) is selected as the final model.

**Inputs:** `data/raw/bert_topic_model_data_original.csv`
**Outputs:** `data/processed/bert_topics_assigned.csv`, `data/processed/bert_topic_tfidf_labels.csv`, `output/models/bert_topic_model/`

#### Step 3: Network Construction

```r
source("code/03_create_networks.R")
```

Builds co-sponsorship networks by topic and year using Manhattan distance.

**Inputs:** `data/processed/combined_resolution_data.rds`, `data/processed/bert_topics_assigned.csv`
**Outputs:** `output/networks/` (igraph objects)

#### Step 4: Network Analysis

```r
source("code/04_network_analysis.R")
```

Computes Louvain modularity and community detection for each network.

**Inputs:** `output/networks/`
**Outputs:** `output/tables/modularity_scores.csv`, `output/gam_models/`

#### Step 5: Statistical Tests

```r
source("code/05_statistical_tests.R")
```

Conducts F-tests with Tukey adjustments for topic comparisons.

**Inputs:** `output/tables/modularity_scores.csv`
**Outputs:** `output/tables/table2_ftest_results.csv`, `output/tables/tukey_comparisons.csv`

#### Step 6: Generate Figures

```r
source("code/06_create_figures.R")
```

Creates all figures for the manuscript.

**Inputs:** Various processed data files
**Outputs:** `output/figures/`

#### Step 7: Alternative Specifications

```r
source("code/07_alternative_specs.R")
```

Robustness checks using Fast-Greedy and Infomap community detection algorithms.

**Inputs:** `output/tables/modularity_scores.csv`
**Outputs:** `output/figures/figure6_alt_specs_*.png`

---

## Description of Data Files

### Raw Data

| File                                  | Description                                                                                                                                                             |
| ------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `unhrc_resolutions_2006_2020.rds`     | UNHRC resolutions from RightsDocs (2006-2018) plus manually collected (2019-2020). Contains title, text, sponsors, co-sponsors, voting records, and expert topic codes. |
| `unhrc_resolutions_2021_2024.rds`     | UNHRC resolutions manually collected for 2021-2024. Same structure as above.                                                                                            |
| `topics.xlsx`                         | Expert coding scheme mapping resolution IDs to seven topic categories.                                                                                                  |
| `bert_topic_model_data_original.csv`  | Original BERT text corpus from the 2006-2020 analysis (archived for reference).                                                                                         |
| `bert_topic_assignments_original.csv` | Original BERT topic assignments from the 2006-2020 analysis (archived for reference).                                                                                   |

### Processed Data

| File                                         | Description                                                                          |
| -------------------------------------------- | ------------------------------------------------------------------------------------ |
| `combined_resolution_data.rds`               | Merged dataset with standardized country names and combined sponsor lists.           |
| `bert_topic_model_data.csv`                  | Resolution text preprocessed for BERT (stopwords removed, formatting cleaned).       |
| `bert_topics_assigned.csv`                   | BERT topic assignments with probabilities and TF-IDF labels (reanalysis, 2006-2024). |
| `bert_topic_tfidf_labels.csv`                | Lookup table mapping topic IDs to their TF-IDF-derived descriptive labels.           |
| `bert_topic_model_data_with_best_topics.csv` | Legacy output from original BERT run (kept for reference).                           |
| `country_lookup.rds`                         | Country name standardization lookup table.                                           |

---

## Variable Definitions

### Resolution Data

| Variable       | Description                                           |
| -------------- | ----------------------------------------------------- |
| `id`           | Unique resolution identifier (e.g., "a-hrc-res-47-1") |
| `title`        | Resolution title                                      |
| `year`         | Year of adoption (2006-2024)                          |
| `text`         | Full resolution text                                  |
| `topic_expert` | Expert-coded topic (7 categories)                     |
| `topic_bert`   | BERT-assigned topic (6 categories)                    |
| `sponsors`     | Comma-separated list of sponsoring states             |
| `cosponsors`   | Comma-separated list of co-sponsoring states          |
| `vote_type`    | "consensus", "vote", or "no action"                   |

### Network Data

| Variable | Description                                                |
| -------- | ---------------------------------------------------------- |
| `from`   | Source country (standardized name)                         |
| `to`     | Target country (standardized name)                         |
| `weight` | Normalized Manhattan distance (0-1, higher = stronger tie) |
| `year`   | Network year                                               |
| `topic`  | Topic category                                             |

### Modularity Data

| Variable        | Description                                              |
| --------------- | -------------------------------------------------------- |
| `topic`         | Topic category                                           |
| `year`          | Year                                                     |
| `modularity`    | Louvain modularity score (0-1, higher = more fragmented) |
| `n_communities` | Number of detected communities                           |
| `n_nodes`       | Number of countries in network                           |
| `n_edges`       | Number of edges in network                               |

---

## Figures and Tables

### Main Text

| Output   | Script                   | Description                                       |
| -------- | ------------------------ | ------------------------------------------------- |
| Table 1  | `01_data_preparation.R`  | Resolution counts by topic and year               |
| Figure 1 | `06_create_figures.R`    | Expert vs BERT topic overlap heatmap              |
| Figure 2 | `06_create_figures.R`    | Topic flow alluvial diagram                       |
| Figure 3 | `06_create_figures.R`    | Jaccard similarity between expert and BERT topics |
| Figure 4 | `06_create_figures.R`    | Modularity over time by topic                     |
| Figure 5 | `06_create_figures.R`    | Pairwise topic comparisons (Tukey)                |
| Table 2  | `05_statistical_tests.R` | F-test results for topic differences              |
| Table 3  | `05_statistical_tests.R` | Tukey pairwise comparisons                        |

### Supplementary Materials

| Output                             | Script                   | Description                                     |
| ---------------------------------- | ------------------------ | ----------------------------------------------- |
| Figure 6 (alt specs — Louvain)     | `07_alternative_specs.R` | Pairwise comparisons with Louvain detection     |
| Figure 6 (alt specs — Fast-Greedy) | `07_alternative_specs.R` | Pairwise comparisons with Fast-Greedy detection |
| Figure 6 (alt specs — Infomap)     | `07_alternative_specs.R` | Pairwise comparisons with Infomap detection     |
| GAM trend results                  | `04_network_analysis.R`  | Fitted GAM coefficients and p-values per topic  |

All supplementary materials are copied to `supplementary/` by `run_all.R` after both passes complete. The source files are also available in `output/figures/` (2024 analysis) and `output/run_2020/figures/` (2020 archive).

---
