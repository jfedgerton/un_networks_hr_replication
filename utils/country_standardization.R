################################################################################
## COUNTRY NAME STANDARDIZATION 
## Shared functions for cleaning and standardizing country names across scripts
################################################################################

# Fix common issues in sponsor strings (e.g., "Korea and South Africa" -> "Korea, South Africa")
fix_sponsor_string <- function(sponsor_vec) {
  if (is.null(sponsor_vec)) return(NA_character_)
  sponsor_vec <- ifelse(is.na(sponsor_vec), NA_character_, sponsor_vec)

  # replacement patterns as named vector for efficiency
  replacements <- c(
    "Republic of Korea and South Africa" = "Republic of Korea, South Africa",
    "Spain and Sweden" = "Spain, Sweden",
    "Sweden and Finland" = "Sweden, Finland",
    "Ecuador and Peru" = "Ecuador, Peru",
    "Republic of Korea and Romania" = "Republic of Korea, Romania",
    "New Zealand and Mexico" = "New Zealand, Mexico",
    "Norway and the United States of America" = "Norway, United States of America",
    "Mauritius and Sri Lanka" = "Mauritius, Sri Lanka",
    "Fiji and Monaco" = "Fiji, Monaco",
    "the United States of America\\. Uruguay" = "United States of America, Uruguay",
    "the United States of America and Uruguay" = "United States of America, Uruguay",
    "South Sudan and the Sudan and co-sponsored by Chile" = "South Sudan, Sudan, Chile",
    "South Sudan and the Sudan and cosponsored by Chile" = "South Sudan, Sudan, Chile",
    "Senegal and Thailand and co-sponsored by Albania" = "Senegal, Thailand, Albania",
    "Senegal and Thailand and cosponsored by Albania" = "Senegal, Thailand, Albania",
    "Colombia Hungary" = "Colombia, Hungary",
    "Morocco Samoa" = "Morocco, Samoa",
    "Colombia and Hungary" = "Colombia, Hungary",
    "Morocco and Samoa" = "Morocco, Samoa",
    "Australia withdrew its cosponsorship subsequently" = "",
    "France and Germany withdrew their cosponsorship subsequently" = "",
    "withdrew its cosponsorship" = "",
    "withdrew their cosponsorship" = "",
    "President of the Human Rights Council" = "",
    "President of Human Rights Council" = "",
    "and Switzerland" = "Switzerland",
    "Libya \\)on behalf of the Group of Arab States\\)" = "Libya",
    "Libya \\)on behalf of Group of Arab States\\)" = "Libya",
    "on behalf of the Group of Arab States" = "",
    "on behalf of Group of Arab States" = ""
  )

  # OIC expansion
  oic_countries <- "Afghanistan, Algeria, Azerbaijan, Bahrain, Bangladesh, Benin, Bosnia and Herzegovina, Brunei, Burkina Faso, Chad, Comoros, Djibouti, Egypt, Gabon, Gambia, Guinea, Guinea-Bissau, Guyana, Indonesia, Iran, Iraq, Ivory Coast, Jordan, Kazakhstan, Kuwait, Kyrgyzstan, Lebanon, Libya, Malaysia, Maldives, Mali, Mauritania, Morocco, Mozambique, Niger, Nigeria, Oman, Palestine, Qatar, Saudi Arabia, Senegal, Sierra Leone, Somalia, Sudan, Suriname, Syria, Tajikistan, Togo, Tunisia, Turkey, Turkmenistan, Uganda, United Arab Emirates, Uzbekistan, Yemen"

  sponsor_vec <- stringr::str_replace_all(sponsor_vec,
    "Pakistan, \\(Organization of Islamic Cooperation except Albania and Cameroon\\)",
    paste0("Pakistan, ", oic_countries))

  sponsor_vec <- stringr::str_replace_all(sponsor_vec,
    "\\(Organization of Islamic Cooperation except Albania and Cameroon\\)",
    oic_countries)

  # all replacements
  for (pattern in names(replacements)) {
    sponsor_vec <- stringr::str_replace_all(sponsor_vec, pattern, replacements[pattern])
  }

  # clean up commas and whitespace
  sponsor_vec <- stringr::str_replace_all(sponsor_vec, ",\\s*,", ",")
  sponsor_vec <- stringr::str_replace_all(sponsor_vec, "^,\\s*|\\s*,$", "")
  sponsor_vec <- trimws(sponsor_vec)

  return(sponsor_vec)
}

# country name lookup table from raw node names
# returned -- data frame with columns: nodes, new_name
build_country_lookup <- function(raw_nodes) {
  check_errors <- data.frame(nodes = as.character(raw_nodes), stringsAsFactors = FALSE) %>%
    dplyr::mutate(n = 1) %>%
    dplyr::group_by(nodes) %>%
    dplyr::summarise(count = sum(n), .groups = "drop") %>%
    dplyr::mutate(
      new_name = gsub("the ", "", nodes),
      new_name = gsub("&", "and", new_name),
      new_name = gsub("st\\.", "saint", new_name),
      # Specific fixes
      new_name = ifelse(grepl("guinea[_\\s-]*bissau", tolower(nodes)), "guinea bissau", new_name),
      new_name = ifelse(new_name == "132", NA, new_name),
      new_name = ifelse(new_name == "saintvincent and grenadines", "saint vincent and grenadines", new_name),
      new_name = ifelse(new_name == "sao tomé and príncipe", "sao tome and principe", new_name),
      new_name = ifelse(new_name == "state of", NA, new_name),
      new_name = ifelse(new_name == "united republic of", NA, new_name),
      new_name = ifelse(new_name == "zimbawe", "zimbabwe", new_name),
      new_name = ifelse(new_name == "mozambiqu", "mozambique", new_name),
      new_name = ifelse(new_name == "republic of", NA, new_name),
      new_name = ifelse(new_name == "cabo verde", "cape verde", new_name),
      new_name = ifelse(new_name == "marschall islands", "marshall islands", new_name),
      new_name = ifelse(new_name == "viet nam", "vietnam", new_name),
      new_name = ifelse(new_name == "czechia", "czech republic", new_name),
      # Pattern-based fixes
      new_name = ifelse(grepl("palesti", new_name), "palestine", new_name),
      new_name = ifelse(grepl("bolivarian", new_name), "venezuela", new_name),
      new_name = ifelse(grepl("plurinational", new_name), "bolivia", new_name),
      new_name = ifelse(grepl("syrian", new_name), "syria", new_name),
      new_name = ifelse(grepl("timor", new_name), "timor leste", new_name),
      new_name = ifelse(grepl("tanzania", new_name), "tanzania", new_name),
      new_name = ifelse(grepl("micrones", new_name), "micronesia", new_name),
      new_name = ifelse(grepl("democratic", new_name) & grepl("people", new_name) & grepl("lao", new_name), "laos", new_name),
      new_name = ifelse(grepl("democratic", new_name) & grepl("people", new_name) & !grepl("lao", new_name), "north korea", new_name),
      new_name = ifelse(grepl("federa", new_name) & grepl("states", new_name), "micronesia", new_name),
      new_name = ifelse(grepl("democratic", new_name) & grepl("republic", new_name), "dr congo", new_name),
      new_name = ifelse(grepl("korea", new_name) & grepl("republic", new_name), "korea", new_name),
      new_name = ifelse(grepl("iran|islamic", new_name), "iran", new_name),
      new_name = ifelse(grepl("papua", new_name) & grepl("guinea", new_name), "papua new guinea", new_name),
      new_name = ifelse(grepl("sao", new_name) & grepl("prin", new_name), "sao tome and principe", new_name),
      new_name = ifelse(grepl("divoire", new_name), "ivory coast", new_name),
      new_name = ifelse(grepl("cyprus", new_name), "cyprus", new_name),
      new_name = ifelse(grepl("gambia", new_name), "gambia", new_name),
      new_name = ifelse(grepl("moldova", new_name), "moldova", new_name),
      new_name = ifelse(grepl("russia", new_name), "russia", new_name),
      new_name = ifelse(grepl("swazila", new_name), "eswatini", new_name),
      new_name = ifelse(grepl("voire", new_name), "ivory coast", new_name),
      new_name = ifelse(grepl("ivory", new_name), "ivory coast", new_name),
      new_name = ifelse(grepl("turkiye|türkiye", new_name, ignore.case = TRUE), "turkey", new_name),
      new_name = ifelse(grepl("dominican", new_name), "dominican republic", new_name),
      new_name = ifelse(grepl("marshall", new_name), "marshall islands", new_name),
      new_name = ifelse(grepl("philippines", new_name), "philippines", new_name),
      new_name = ifelse(grepl("united states", new_name), "united states", new_name),
      new_name = ifelse(grepl("san marino", new_name), "san marino", new_name),
      new_name = ifelse(grepl("withdrew|president", tolower(nodes)), NA, new_name),
      new_name = ifelse(grepl("european union", new_name, ignore.case = TRUE), NA, new_name),
      new_name = ifelse(grepl("on behalf of", new_name, ignore.case = TRUE), NA, new_name),
      new_name = ifelse(grepl("co-sponsored by|cosponsored by", new_name, ignore.case = TRUE), NA, new_name),
      new_name = ifelse(grepl("^and ", new_name, ignore.case = TRUE), gsub("^and ", "", new_name), new_name),
      new_name = gsub("\\(.*?\\)", "", new_name),
      new_name = trimws(new_name)
    ) %>%
    dplyr::arrange(new_name)

  # merge shorter names into longer ones
  for (i in 2:nrow(check_errors)) {
    if (!is.na(check_errors$new_name[i]) &&
        !is.na(check_errors$new_name[i-1]) &&
        !check_errors$new_name[i] %in% c("guinea bissau", "papua new guinea", "san marino") &&
        !check_errors$new_name[i-1] %in% c("guinea bissau", "papua new guinea", "san marino") &&
        grepl(paste0("\\b", check_errors$new_name[i], "\\b"), check_errors$new_name[i - 1])) {
      check_errors$new_name[i] <- check_errors$new_name[i - 1]
    }
  }

  # backward pass
  for (i in 1:(nrow(check_errors) - 1)) {
    if (!is.na(check_errors$new_name[i]) &&
        !is.na(check_errors$new_name[i+1]) &&
        !check_errors$new_name[i] %in% c("guinea bissau", "papua new guinea", "san marino") &&
        !check_errors$new_name[i+1] %in% c("guinea bissau", "papua new guinea", "san marino") &&
        grepl(paste0("\\b", check_errors$new_name[i], "\\b"), check_errors$new_name[i + 1])) {
      check_errors$new_name[i + 1] <- check_errors$new_name[i]
    }
  }

  check_errors <- dplyr::select(check_errors, nodes, new_name)
  check_errors$new_name <- gsub("[\r\n]", " ", check_errors$new_name)
  check_errors$new_name <- trimws(check_errors$new_name)
  check_errors$new_name <- gsub(" ", "_", check_errors$new_name)

  check_errors <- dplyr::mutate(check_errors,
    nodes    = iconv(nodes, from = "UTF-8", to = "ASCII//TRANSLIT"),
    new_name = iconv(new_name, from = "UTF-8", to = "ASCII//TRANSLIT"),
    nodes    = gsub("[^[:alnum:] [:space:]]", "", nodes),
    new_name = gsub("[^[:alnum:] [:space:]]", "", new_name),
    nodes    = gsub(" ", "_", nodes),
    new_name = gsub(" ", "_", new_name)
  ) %>% dplyr::distinct()

  return(check_errors)
}

# std a vector of country names using a lookup table
standardize_countries <- function(country_vec, lookup_table) {
  country_vec <- tolower(trimws(country_vec))
  country_vec <- country_vec[country_vec != "na" & country_vec != ""]
  country_vec <- iconv(country_vec, from = "UTF-8", to = "ASCII//TRANSLIT")
  country_vec <- gsub("[^[:alnum:] [:space:]]", "", country_vec)
  country_vec <- unique(country_vec)
  country_vec <- gsub(" ", "_", country_vec)

  result <- data.frame(nodes = country_vec, stringsAsFactors = FALSE) %>%
    dplyr::left_join(lookup_table, by = "nodes") %>%
    dplyr::distinct()

  return(as.vector(result$new_name))
}

# unique valid country names from lookup table
get_valid_countries <- function(lookup_table) {
  countries <- unique(lookup_table$new_name)
  countries <- countries[countries != "na" & !is.na(countries)]
  return(countries)
}

# country display names mapping; data frame with columns: standardized_name, display_name
load_country_display_names <- function(base_path = ".") {
  display_file <- file.path(base_path, "utils", "country_display_names.csv")
  if (file.exists(display_file)) {
    return(read.csv(display_file, stringsAsFactors = FALSE))
  } else {
    warning("Country display names file not found: ", display_file)
    return(NULL)
  }
}

# convert standardized country names to display names
get_display_name <- function(standardized_names, display_mapping = NULL, base_path = ".") {
  if (is.null(display_mapping)) {
    display_mapping <- load_country_display_names(base_path)
  }
  if (is.null(display_mapping)) {
    # if not fallback to convert underscores to spaces and title case
    result <- gsub("_", " ", standardized_names)
    result <- tools::toTitleCase(result)
    return(result)
  }

  result <- data.frame(standardized_name = standardized_names, stringsAsFactors = FALSE) %>%
    dplyr::left_join(display_mapping, by = "standardized_name") %>%
    dplyr::mutate(display_name = ifelse(is.na(display_name),
                                         tools::toTitleCase(gsub("_", " ", standardized_name)),
                                         display_name))

  return(result$display_name)
}
