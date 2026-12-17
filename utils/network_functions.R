################################################################################
## network_functions.R
## Utility functions for network construction and analysis
################################################################################

library(igraph)

#' Create edge list from co-sponsorship matrix
#' @param mat Adjacency matrix
#' @return Data frame with from, to, weight columns
matrix_to_edgelist <- function(mat) {
  edges <- data.frame()
  countries <- rownames(mat)

  for (i in 1:(nrow(mat) - 1)) {
    for (j in (i + 1):ncol(mat)) {
      if (mat[i, j] > 0) {
        edges <- rbind(edges, data.frame(
          from = countries[i],
          to = countries[j],
          weight = mat[i, j]
        ))
      }
    }
  }

  return(edges)
}

#' Calculate network density
#' @param g igraph object
#' @return Density value (0-1)
network_density <- function(g) {
  n <- vcount(g)
  if (n < 2) return(0)
  m <- ecount(g)
  max_edges <- n * (n - 1) / 2
  return(m / max_edges)
}

#' Calculate average path length (handling disconnected graphs)
#' @param g igraph object
#' @return Average path length or Inf if disconnected
safe_mean_distance <- function(g) {
  if (!is_connected(g)) {
    # For disconnected graphs, calculate within largest component
    components <- decompose(g)
    largest <- components[[which.max(sapply(components, vcount))]]
    return(mean_distance(largest))
  }
  return(mean_distance(g))
}

#' Summarize network statistics
#' @param g igraph object
#' @return Named list of statistics
summarize_network <- function(g) {
  list(
    n_nodes = vcount(g),
    n_edges = ecount(g),
    density = edge_density(g),
    avg_degree = mean(degree(g)),
    transitivity = transitivity(g, type = "global"),
    avg_path_length = safe_mean_distance(g),
    diameter = diameter(g),
    n_components = components(g)$no
  )
}

#' Apply community detection and return modularity
#' @param g igraph object
#' @param method "louvain", "fast_greedy", or "infomap"
#' @return List with modularity and membership
detect_communities <- function(g, method = "louvain") {
  if (vcount(g) < 3) {
    return(list(modularity = NA, membership = NULL, n_communities = NA))
  }

  comm <- tryCatch({
    set.seed(123)  # reproducible community detection (Louvain/Infomap are randomized)
    switch(method,
           louvain = cluster_louvain(g, weights = E(g)$weight),
           fast_greedy = cluster_fast_greedy(g, weights = E(g)$weight),
           infomap = cluster_infomap(g, e.weights = E(g)$weight),
           cluster_louvain(g, weights = E(g)$weight)
    )
  }, error = function(e) {
    NULL
  })

  if (is.null(comm)) {
    return(list(modularity = NA, membership = NULL, n_communities = NA))
  }

  list(
    modularity = modularity(comm),
    membership = membership(comm),
    n_communities = length(unique(membership(comm)))
  )
}
