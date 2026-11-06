################################################################################
## DATA LOADER MODULE
## Shared functions for loading and preparing resolution data
################################################################################

# Load and prepare resolution data from both time periods
load_resolution_data <- function(base_path = ".") {
  # Load 2006-2020 data
  hrc_res1 <- readRDS(file.path(base_path, "1.data/hrc_res.rds"))

  # Load 2021-2024 data
  hrc_res2 <- readRDS(file.path(base_path, "1.data/session_reports/unhrc_resolutions_2021_2024.rds"))
  hrc_res2$unique_id <- paste(hrc_res2$session2, hrc_res2$resol, sep = "_")

  # Standardize column names
  colnames(hrc_res2) <- dplyr::recode(colnames(hrc_res2),
    'unique_id' = 'resolution',
    'sponsors1' = 'sponsor1',
    'sponsors2' = 'sponsor2',
    'cosponsors1' = 'cosponsor1'
  )

  return(list(hrc_res1 = hrc_res1, hrc_res2 = hrc_res2))
}

# Load topic labels from Excel file
load_topic_labels <- function(base_path = ".") {
  readxl::read_excel(file.path(base_path, "1.data/topics.xlsx"))
}

# Get topic code mapping
get_topic_codes <- function() {
  data.frame(
    topic2 = c("Civil and Political",
               "Country",
               "Economic, Social and Cultural",
               "International Cooperation",
               "Israel/Palestine",
               "Minorities",
               "Physical Integrity"),
    code = c(165, 153, 176, 204, 237, 164, 156),
    stringsAsFactors = FALSE
  )
}

# Combine sponsor columns into single sponsor_all column
combine_sponsors <- function(df, include_cosponsors = TRUE) {
  df %>% dplyr::mutate(
    sponsor_all = purrr::pmap_chr(
      list(sponsor1, sponsor2, cosponsor1),
      function(spon1, spon2, cospon) {
        s1 <- if (is.na(spon1) || spon1 == "") character(0) else trimws(unlist(strsplit(spon1, ",")))
        s2 <- if (is.na(spon2) || spon2 == "") character(0) else trimws(unlist(strsplit(spon2, ",")))
        c1 <- if (include_cosponsors && !is.na(cospon) && cospon != "") {
          trimws(unlist(strsplit(cospon, ",")))
        } else {
          character(0)
        }
        all_sponsors <- unique(c(s1, s2, c1))
        all_sponsors <- all_sponsors[all_sponsors != "" & all_sponsors != "NA"]
        if (length(all_sponsors) > 0) paste(all_sponsors, collapse = ", ") else NA_character_
      }
    ),
    cosponsor_all = purrr::map_chr(
      cosponsor1,
      function(cospon) {
        if (is.na(cospon) || cospon == "") return(NA_character_)
        cosponsors <- trimws(unlist(strsplit(cospon, ",")))
        cosponsors <- unique(cosponsors[cosponsors != "" & cosponsors != "NA"])
        if (length(cosponsors) > 0) paste(cosponsors, collapse = ", ") else NA_character_
      }
    )
  )
}

# Prepare merged resolution data with topic codes
prepare_merged_data <- function(hrc_res1, hrc_res2) {
  topics2 <- get_topic_codes()
  hrc_res3 <- dplyr::left_join(hrc_res2, topics2, by = "topic2")
  hrc_res3 <- dplyr::rename(hrc_res3, topic_text = topic2)
  hrc_res3 <- dplyr::rename(hrc_res3, topic1 = code)
  hrc_data <- dplyr::bind_rows(hrc_res1, hrc_res3)
  return(hrc_data)
}

# Extract all unique nodes from sponsor/cosponsor networks
extract_all_nodes <- function(sponsor_net, cosponsor_net = NULL) {
  nodes_spons <- tolower(trimws(unique(unlist(strsplit(trimws(sponsor_net$sponsors), ",")))))

  if (!is.null(cosponsor_net)) {
    nodes_cospons <- tolower(trimws(unique(unlist(strsplit(trimws(cosponsor_net$cosponsors), ",")))))
    return(c(nodes_spons, nodes_cospons))
  }

  return(nodes_spons)
}

# Load BERT topic model data with topic assignments
load_bert_topics <- function(base_path = ".") {
  read.csv(file.path(base_path, "1.data/bert_topic_model_data_with_best_topics.csv"),
           stringsAsFactors = FALSE)
}

# Create topic labels from TF-IDF of topic text
create_topic_labels <- function(bert_topics) {
  # Tokenize text into words
  words <- bert_topics %>%
    dplyr::select(topic, text) %>%
    tidytext::unnest_tokens(word, text)

  # Compute TF-IDF
  tf_idf <- words %>%
    dplyr::count(topic, word) %>%
    tidytext::bind_tf_idf(word, topic, n) %>%
    dplyr::arrange(topic, -tf_idf) %>%
    dplyr::group_by(topic) %>%
    dplyr::slice_max(tf_idf, n = 10) %>%
    dplyr::ungroup()

  # Create labels from top 4 keywords
  topic_labs <- data.frame()
  for (i in -1:max(bert_topics$topic, na.rm = TRUE)) {
    temp_data <- tf_idf %>%
      dplyr::filter(topic == i) %>%
      dplyr::arrange(-tf_idf)

    if (nrow(temp_data) >= 4) {
      topic_labs <- dplyr::bind_rows(
        topic_labs,
        data.frame(
          topic = i,
          label = paste0(temp_data$word[1:4], collapse = ", "),
          stringsAsFactors = FALSE
        )
      )
    }
  }

  return(topic_labs)
}
