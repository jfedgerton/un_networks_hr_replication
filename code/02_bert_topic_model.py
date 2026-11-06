# -*- coding: utf-8 -*-
"""
02_bert_topic_model.py — BERTopic topic modeling for UNHRC resolutions.

Edgerton, Pauselli, and Cavero-Sanchez (2025)
"Human Rights Consolidation or Fragmentation? A Network Analysis of
 Resolution Sponsorship in the UN Human Rights Council"

Model selection: grid search over min_cluster_size ∈ {30, 40} and
k ∈ 3–20, with UMAP fitted once and shared. Optimal (min_cluster_size, k)
is selected by silhouette score on the shared UMAP embedding space.

calculate_probabilities=False throughout: HDBSCAN is pre-fitted externally
and passed to BERTopic as a deep copy, so BERTopic cannot invoke
approximate_predict() to produce valid soft membership scores. A probability
filter on such output is degenerate (Campello et al., 2013; Grootendorst, 2022).
Topic retention uses only the resolution count threshold (MIN_TOPIC_RESOLUTIONS).

References:
  Campello et al. (2013). Density-based clustering. PAKDD.
  Grootendorst (2022). BERTopic. arXiv:2203.05794.
  McInnes et al. (2018). UMAP. arXiv:1802.03426.
  Wang et al. (2020). SBERT. arXiv:1908.10084.

Requirements: pip install bertopic pandas numpy scikit-learn umap-learn hdbscan tqdm
Usage:        python code/02_bert_topic_model.py
"""
import os
import copy
import subprocess
import tempfile
from pathlib import Path

# Set HF offline flags before any imports that trigger DNS resolution.
os.environ['HF_HUB_OFFLINE'] = '1'
os.environ['TRANSFORMERS_OFFLINE'] = '1'

import pandas as pd
from bertopic import BERTopic
from bertopic.vectorizers import ClassTfidfTransformer
from sklearn.feature_extraction.text import CountVectorizer, TfidfVectorizer, ENGLISH_STOP_WORDS
from sklearn.metrics import silhouette_score
from sentence_transformers import SentenceTransformer
from tqdm import tqdm
import re
import numpy as np
import random
from umap import UMAP
from hdbscan import HDBSCAN

# Working directory: package root (parent of code/)
os.chdir(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

print("=" * 70)
print("BERTopic Topic Modeling for UNHRC Resolutions")
print("=" * 70)

# ==============================================================================
# Configuration
# ==============================================================================

RANDOM_SEED = 792000
np.random.seed(RANDOM_SEED)
random.seed(RANDOM_SEED)

# k range: lower bound of 3 is the minimum for meaningful comparison;
# upper bound of 20 gives room to find the silhouette peak without over-splitting.
N_TOPICS_RANGE = range(3, 30)

# min_cluster_size grid. Lower bound of 30 is the minimum for stable annual
# co-sponsorship network estimation (~0.8% of ~3,600 docs per cluster).
MIN_CLUSTER_SIZES = [30, 50]

# Topics with fewer than this many total resolutions are dropped to outlier (-1).
MIN_TOPIC_RESOLUTIONS = 20

# ==============================================================================
# Stop words
# ==============================================================================

custom_stop_words = [
    "human rights council", "session", "agenda item", "resolution adopted",
    "human", "rights", "council", "resolution", "resolutions", "states",
    "united", "nations", "general", "assembly", "international"
]
all_stop_words = list(ENGLISH_STOP_WORDS) + custom_stop_words

# ==============================================================================
# Data Loading
# ==============================================================================

print("\nLoading data...")

input_file = "data/raw/bert_topic_model_data_original.csv"
data = pd.read_csv(input_file, encoding='utf-8')
print(f"Input file: {input_file}")
print(f"Initial data shape: {data.shape}")
print(f"Year range: {data['year'].min()} - {data['year'].max()}")

# Restrict to IDs present in the combined processed dataset for consistency
# with downstream network construction scripts.
combined_data_file = "data/processed/bert_topic_model_data.csv"
if os.path.exists(combined_data_file):
    combined_ids = set(pd.read_csv(combined_data_file)['id'].unique())
    n_before = len(data)
    data = data[data['id'].isin(combined_ids)]
    if n_before != len(data):
        print(f"Filtered to combined data IDs: {n_before} -> {len(data)} rows")

# ==============================================================================
# Text Preprocessing
# ==============================================================================

print("\nCleaning data...")

data = data.dropna(subset=['text'])
data = data[data['text'].str.strip() != '']

def clean_text(text):
    """Remove PDF/CSS extraction artifacts from resolution text."""
    text = re.sub(r'\{[^}]*\}', '', text)          # CSS rule blocks
    text = re.sub(r'\b\d{7}\b', '', text)           # 7-digit doc ref numbers
    text = re.sub(r'\bahrc\d+\w*\b', '', text, flags=re.IGNORECASE)  # A/HRC codes
    text = re.sub(r'\bGE\.\d{2}-\d+\b', '', text)  # GE document numbers
    text = re.sub(r'\*\d+\*', '', text)             # asterisk-wrapped codes
    return text

data['text'] = data['text'].apply(clean_text)
data = data.dropna(subset=['text'])
data = data[data['text'].str.strip() != ''].reset_index(drop=True)
print(f"Final data shape: {data.shape}")

documents = data['text'].astype(str).fillna('').tolist()
print(f"Number of documents: {len(documents)}")

# ==============================================================================
# Sentence Embeddings
# ==============================================================================

print("\nComputing sentence embeddings...")
_st_model = SentenceTransformer("all-MiniLM-L6-v2")
pre_embeddings = np.array(_st_model.encode(documents, show_progress_bar=True))
del _st_model
try:
    import torch
    if torch.cuda.is_available():
        torch.cuda.empty_cache()
except ImportError:
    pass
print(f"Embeddings shape: {pre_embeddings.shape}")

# ==============================================================================
# UMAP 
# ==============================================================================

print("\nFitting UMAP...")
umap_model = UMAP(
    n_neighbors=15,
    n_components=5,
    min_dist=0.0,
    metric='cosine',
    random_state=RANDOM_SEED
)
umap_embeddings = umap_model.fit_transform(pre_embeddings)
print(f"UMAP embeddings shape: {umap_embeddings.shape}")

# ==============================================================================
# Model Selection: silhouette score over (min_cluster_size, k) grid
# ==============================================================================
# HDBSCAN is refitted for each min_cluster_size; within each, BERTopic is
# evaluated across N_TOPICS_RANGE using deep copies of that HDBSCAN model.

def evaluate_model(documents, n_topics_range, pre_embeddings, umap_embeddings,
                   umap_model, hdbscan_model):
    """
    Search k in n_topics_range; return best (model, score, k, topics) by silhouette.
    UMAP and HDBSCAN are fixed; only the BERTopic merge granularity (nr_topics) varies.
    Deep copies prevent mutation of the canonical model objects across iterations.
    """
    best_score  = -1.0
    best_k      = min(n_topics_range)
    best_model  = None
    best_topics = None

    tqdm.write(f"\nEvaluating k = {min(n_topics_range)} to {max(n_topics_range)}...")

    for n_topics in tqdm(n_topics_range, desc="Topic counts"):

        topic_model = BERTopic(
            embedding_model="all-MiniLM-L6-v2",
            vectorizer_model=CountVectorizer(stop_words=all_stop_words, min_df=2, max_df=0.95),
            ctfidf_model=ClassTfidfTransformer(reduce_frequent_words=True),
            umap_model=copy.deepcopy(umap_model),
            hdbscan_model=copy.deepcopy(hdbscan_model),
            nr_topics=n_topics,
            calculate_probabilities=False,  # invalid with pre-fitted HDBSCAN; see docstring
            verbose=False,
            low_memory=True
        )

        topics, _ = topic_model.fit_transform(documents, embeddings=pre_embeddings)

        n_valid = len(set(t for t in topics if t != -1))
        n_out   = sum(1 for t in topics if t == -1)
        non_out = np.array(topics) != -1

        if n_valid < 2:
            tqdm.write(f"  k={n_topics:2d}  SKIPPED (only {n_valid} valid cluster(s))")
            continue

        score = silhouette_score(umap_embeddings[non_out], np.array(topics)[non_out]) \
            if non_out.sum() > 1 else -1.0

        tqdm.write(
            f"  k={n_topics:2d}  silhouette={score:+.4f}  "
            f"topics={n_valid}  outliers={n_out} ({n_out / len(topics) * 100:.1f}%)"
        )

        if score > best_score:
            best_score, best_k, best_model, best_topics = score, n_topics, topic_model, list(topics)

    tqdm.write(f"\nSelected k={best_k}  silhouette={best_score:.4f}")
    return best_model, best_score, best_k, best_topics


global_best_score  = -1.0
global_best_model  = None
global_best_k      = None
global_best_mcs    = None
global_best_topics = None

for mcs in MIN_CLUSTER_SIZES:
    print(f"\n{'=' * 70}")
    print(f"Grid search: min_cluster_size = {mcs}")
    print(f"{'=' * 70}")

    hdbscan_iter = HDBSCAN(
        min_cluster_size=mcs,
        min_samples=5,
        metric='euclidean',
        cluster_selection_method='eom',
        prediction_data=True
    )
    hdbscan_iter.fit(umap_embeddings)

    n_natural = len(set(hdbscan_iter.labels_)) - (1 if -1 in hdbscan_iter.labels_ else 0)
    n_out     = (hdbscan_iter.labels_ == -1).sum()
    print(f"HDBSCAN natural clusters: {n_natural}  "
          f"outliers: {n_out} ({n_out / len(hdbscan_iter.labels_) * 100:.1f}%)")

    if n_natural < 2:
        print(f"  Skipping min_cluster_size={mcs}: fewer than 2 natural clusters.")
        continue

    try:
        model, score, k, topics = evaluate_model(
            documents=documents, n_topics_range=N_TOPICS_RANGE,
            pre_embeddings=pre_embeddings, umap_embeddings=umap_embeddings,
            umap_model=umap_model, hdbscan_model=hdbscan_iter,
        )
    except Exception as e:
        print(f"\nERROR: Model selection failed for min_cluster_size={mcs}: {e}")
        continue

    if model is not None and score > global_best_score:
        global_best_score, global_best_model  = score, model
        global_best_k,     global_best_mcs    = k, mcs
        global_best_topics = topics

best_model      = global_best_model
best_score      = global_best_score
best_num_topics = global_best_k
best_mcs        = global_best_mcs
best_topics     = global_best_topics

if best_model is None:
    print("\nERROR: No valid configuration found. Lower MIN_CLUSTER_SIZES or expand N_TOPICS_RANGE.")
    exit(1)

print("\n" + "=" * 70)
print("RESULTS")
print("=" * 70)
print(f"Optimal min_cluster_size:     {best_mcs}")
print(f"Optimal number of topics (k): {best_num_topics}")
print(f"Silhouette score:             {best_score:.4f}")

# ==============================================================================
# Topic Assignment and Retention
# ==============================================================================

data['topic'] = best_topics

# Drop topics below MIN_TOPIC_RESOLUTIONS — sole exclusion criterion.
topic_counts   = data['topic'].value_counts()
valid_topics   = set(topic_counts[topic_counts >= MIN_TOPIC_RESOLUTIONS].index) - {-1}
invalid_topics = set(topic_counts.index) - valid_topics - {-1}

if invalid_topics:
    print(f"\nRetention filter: {len(invalid_topics)} topic(s) dropped (<{MIN_TOPIC_RESOLUTIONS} resolutions): "
          f"{sorted(invalid_topics)}")
    data.loc[data['topic'].isin(invalid_topics), 'topic'] = -1
else:
    print(f"\nRetention filter: all topics meet the {MIN_TOPIC_RESOLUTIONS}-resolution threshold.")

top_words = []
for topic in data['topic']:
    try:
        words = best_model.get_topic(topic) if topic != -1 else None
        top_words.append(words[0][0] if words else ("Outlier" if topic == -1 else "No Words"))
    except Exception as e:
        top_words.append("Error")
        print(f"  WARNING: keyword retrieval failed for topic {topic}: {e}")
data['top_words'] = top_words

# ==============================================================================
# Post-hoc TF-IDF Labels
# ==============================================================================

print("\nGenerating TF-IDF topic labels...")

def create_tfidf_labels(data, topic_col='topic', text_col='text', n_words=4):
    """Top-n TF-IDF terms (unigrams + bigrams) per topic pseudo-document."""
    topics = sorted([t for t in data[topic_col].unique() if t != -1])
    topic_docs = {
        t: ' '.join(str(x) for x in data[data[topic_col] == t][text_col] if pd.notna(x))
        for t in topics
    }
    tfidf = TfidfVectorizer(stop_words=all_stop_words, max_features=1000,
                            min_df=1, max_df=0.95, ngram_range=(1, 2))
    matrix = tfidf.fit_transform([topic_docs[t] for t in topics])
    names  = tfidf.get_feature_names_out()
    labels = {}
    for i, t in enumerate(topics):
        scores = matrix[i].toarray().flatten()
        terms  = [names[j] for j in scores.argsort()[-n_words:][::-1] if scores[j] > 0]
        labels[t] = ', '.join(w.title() for w in terms[:n_words]) if terms else f"Topic {t}"
    labels[-1] = "Outlier"
    return labels

tfidf_labels = create_tfidf_labels(data)

print("\nTF-IDF Topic Labels:")
for tid in sorted(tfidf_labels):
    if tid != -1:
        print(f"  Topic {tid}: {tfidf_labels[tid]} ({len(data[data['topic'] == tid])} resolutions)")

data['tfidf_label'] = data['topic'].map(tfidf_labels)

# ==============================================================================
# Output
# ==============================================================================

print("\nSaving outputs...")

def safe_write_csv(df, path):
    tmp = Path(tempfile.gettempdir()) / f"bert_{os.getpid()}.csv"
    tmp.write_text(df.to_csv(index=False), encoding="utf-8")
    subprocess.run(
        ["powershell", "-NoProfile", "-Command",
         f'Move-Item -LiteralPath "{tmp}" -Destination "{Path(path).resolve()}" -Force'],
        check=True, capture_output=True
    )
Path("data/processed").mkdir(parents=True, exist_ok=True)
output_cols = ['title', 'year', 'id', 'text', 'topic', 'top_words', 'tfidf_label']
safe_write_csv(data[output_cols], "data/processed/bert_topics_assigned.csv")
print("  Saved: data/processed/bert_topics_assigned.csv")

safe_write_csv(
    pd.DataFrame([{'topic_id': k, 'tfidf_label': v} for k, v in tfidf_labels.items()]),
    "data/processed/bert_topic_tfidf_labels.csv"
)
print("  Saved: data/processed/bert_topic_tfidf_labels.csv")

try:
    Path("output/models").mkdir(parents=True, exist_ok=True)
    best_model.save("output/models/bert_topic_model", serialization="safetensors",
                    save_ctfidf=True, save_embedding_model=False)
    print("  Saved: output/models/bert_topic_model/")
except Exception as e:
    print(f"  WARNING: output/models/ unavailable ({e}). Falling back to data/processed/...")
    try:
        Path("data/processed/bert_topic_model").mkdir(parents=True, exist_ok=True)
        best_model.save("data/processed/bert_topic_model", serialization="pickle")
        print("  Saved: data/processed/bert_topic_model/ (pickle fallback)")
    except Exception as e2:
        print(f"  WARNING: Model not persisted ({e2}).")

# ==============================================================================
# Summary
# ==============================================================================

print("\n" + "=" * 70)
print("TOPIC DISTRIBUTION")
print("=" * 70)
topic_info = best_model.get_topic_info()
try:
    print(topic_info.head(20).to_string())
except UnicodeEncodeError:
    print(topic_info.head(20).to_string().encode('ascii', errors='replace').decode('ascii'))

print("\n" + "=" * 70)
print("QUALITY METRICS")
print("=" * 70)
final_topics = np.array(data['topic'])
n_valid      = len(set(final_topics)) - (1 if -1 in final_topics else 0)
print(f"Total resolutions:            {len(data)}")
print(f"Retained topics:              {n_valid}")
print(f"Outlier / excluded:           {(final_topics == -1).sum() / len(final_topics) * 100:.2f}%")
print(f"Year range:                   {data['year'].min()} - {data['year'].max()}")

try:
    best_model.visualize_topics().write_html('output/figures/bert_topic_visualization.html')
    print("\nSaved: output/figures/bert_topic_visualization.html")
except Exception as e:
    print(f"\nVisualization skipped: {e}")

print("\n" + "=" * 70)
print("Topic modeling complete.")
print("=" * 70)
