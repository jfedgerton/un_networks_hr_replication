################################################################################
## NETWORK UTILITIES MODULE
## Shared functions for network creation and analysis
################################################################################

# Create sponsor/cosponsor network summary from HRC data
create_network_summary <- function(hrc_data, topic_col = "label", type = "sponsor") {
  col_name <- if (type == "sponsor") "sponsor_all" else "cosponsor_all"
  result_col <- if (type == "sponsor") "sponsors" else "cosponsors"

  hrc_data %>%
    dplyr::filter(!is.na(!!rlang::sym(topic_col))) %>%
    dplyr::mutate(
      topics = as.character(!!rlang::sym(topic_col)),
      !!col_name := as.character(!!rlang::sym(col_name))
    ) %>%
    dplyr::group_by(resolution, year) %>%
    dplyr::summarize(
      !!result_col := paste0(!!rlang::sym(col_name), collapse = ","),
      topics = paste0(topics, collapse = ","),
      count = dplyr::n(),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      topics = trimws(topics),
      topics = gsub("NA", "", topics)
    ) %>%
    dplyr::filter(
      !is.na(!!rlang::sym(result_col)),
      !!rlang::sym(result_col) != "NA",
      !(topics %in% c(",", ""))
    ) %>%
    dplyr::arrange(year)
}

# Create adjacency matrix for a single resolution
create_resolution_matrix <- function(sponsor_string, all_nodes, country_lookup) {
  # Parse and standardize country names
  res_nodes <- unique(tolower(trimws(unlist(strsplit(trimws(sponsor_string), ",")))))
  res_nodes <- res_nodes[res_nodes != "na" & res_nodes != ""]
  res_nodes <- iconv(res_nodes, from = "UTF-8", to = "ASCII//TRANSLIT")
  res_nodes <- gsub("[^[:alnum:] [:space:]]", "", res_nodes)
  res_nodes <- unique(res_nodes)
  res_nodes <- gsub(" ", "_", res_nodes)

  # Map to standardized names
  res_nodes <- data.frame(nodes = res_nodes, stringsAsFactors = FALSE) %>%
    dplyr::left_join(country_lookup, by = "nodes") %>%
    dplyr::distinct()
  res_nodes <- as.vector(res_nodes$new_name)
  res_nodes <- res_nodes[!is.na(res_nodes)]

  # Create matrix
  res_mat <- matrix(0, nrow = length(all_nodes), ncol = length(all_nodes))
  rownames(res_mat) <- colnames(res_mat) <- all_nodes
  res_mat[rownames(res_mat) %in% res_nodes, colnames(res_mat) %in% res_nodes] <- 1
  diag(res_mat) <- 0

  return(res_mat)
}

# Save network matrices for a topic/year combination
save_network_matrices <- function(network_data, topics, all_nodes, country_lookup,
                                   base_output_path, type = "sponsors") {
  for (i in seq_along(topics)) {
    temp_data <- dplyr::filter(network_data, topics == topics[i])
    if (nrow(temp_data) == 0) next

    years_temp <- unique(temp_data$year)

    for (z in seq_along(years_temp)) {
      temp_data_by_year <- dplyr::filter(temp_data, year == years_temp[z])

      if (nrow(temp_data_by_year) > 0) {
        col_name <- if (type == "sponsors") "sponsors" else "cosponsors"

        for (v in 1:nrow(temp_data_by_year)) {
          res_mat <- create_resolution_matrix(
            temp_data_by_year[[col_name]][v],
            all_nodes,
            country_lookup
          )

          output_dir <- file.path(
            base_output_path,
            type,
            tolower(gsub(" |\\/|,", "_", topics[i])),
            years_temp[z]
          )
          dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

          filename <- paste0("X", gsub("\\.", "_", temp_data_by_year$resolution[v]), ".rds")
          saveRDS(res_mat, file = file.path(output_dir, filename))
        }
      }
    }
  }
}

# Euclidean distance function
euclidean_distance <- function(a, b) {
  sqrt(sum((a - b)^2))
}

# Manhattan distance function
manhattan_distance <- function(a, b) {
  sum(abs(a - b))
}

# Compute distance matrix using specified metric
compute_distance_matrix <- function(mat, metric_func, is_similarity = TRUE) {
  n <- nrow(mat)
  dist_matrix <- matrix(0, n, n)
  for (i in 1:n) {
    for (j in 1:n) {
      dist_matrix[i, j] <- metric_func(mat[i, ], mat[j, ])
    }
  }
  if (!is_similarity) {
    diag(dist_matrix) <- 0
  }
  return(dist_matrix)
}

# Create unique grid combinations
expand_grid_unique <- function(x, y, include.equals = FALSE) {
  x <- unique(x)
  y <- unique(y)

  g <- function(i) {
    z <- setdiff(y, x[seq_len(i - include.equals)])
    if (length(z)) cbind(x[i], z, deparse.level = 0)
  }

  do.call(rbind, lapply(seq_along(x), g))
}

# Format topic names for display
format_topic_name <- function(topic) {
  topic <- as.character(topic)
  topic <- gsub("_", " ", topic)
  topic <- gsub("  ", ", ", topic)
  topic <- gsub("and", "&", topic)
  topic <- gsub(", s", ", \ns", topic)
  topic <- gsub("al c", "al\n", topic)
  topic <- gsub("el p", "el-P", topic)
  topic <- paste0(toupper(substr(topic, 1, 1)), substr(topic, 2, nchar(topic)))
  return(topic)
}
