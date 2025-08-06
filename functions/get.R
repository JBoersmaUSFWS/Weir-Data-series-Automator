#' Create a age estimate list for Rmd
#'
#' @param group1 stratified ASL estimates
#'
#' @return age estimate list for Rmd
#'
#' @examples
#' and_list_ages(group1, "Chinook", "F")
#'
#' @export


library(english)
library(prettyunits)
library(dplyr)
library(lubridate)

## 1. Total passage text
get_total_passage_text <- function(Total_Pred_df, Species) {
  total <- Total_Pred_df[Total_Pred_df$Species == Species, ]
  paste0(
    prettyNum(round(total$Total_Pred), big.mark = ","),
    " (95% CI: ",
    prettyNum(round(total$Total_Pred_LCI), big.mark = ","),
    " - ",
    prettyNum(round(total$Total_Pred_UCI), big.mark = ","),
    ")"
  )
}

## 2. Last passage year
get_last_passage_year <- function(passage_data_all) {
  format(max(passage_data_all$Date, na.rm = TRUE), "%Y")
}

## 3. First and last passage range
get_passage_range <- function(Esc_data, Species) {
  dates <- Esc_data[Esc_data$Species == Species & Esc_data$Obs > 0, "Date"]
  start <- format(as.Date(min(dates, na.rm = TRUE)), "%B %d")
  end <- format(as.Date(max(dates, na.rm = TRUE)), "%B %d")
  paste(start, "to", end)
}

## 4. Highest daily count and date
get_peak_passage <- function(Esc_data, Species) {
  df <- Esc_data[Esc_data$Species == Species, ]
  peak_n <- max(df$Obs, na.rm = TRUE)
  peak_date <- df$Date[which.max(df$Obs)]
  list(n = peak_n, date = format(as.Date(peak_date), "%B %d"))
}


## 5. Median passage date
get_median_passage_date <- function(RunTime, Species) {
  format(as.Date(RunTime[RunTime$Species == Species, "q2"]), "%d %B")
}

## 6. Sample size n
get_sample_n <- function(group1, Species) {
  sum(group1[group1$Species == Species, "n"], na.rm = TRUE)+
  sum(group1[group1$Species == Species, "a"], na.rm = TRUE)
}

## 7. Sample date range
get_sample_date_range <- function(ASL_data, Species) {
  dates <- ASL_data[ASL_data$Species == Species, "Date"]
  start <- format(as.Date(min(dates, na.rm = TRUE)), "%B %d")
  end <- format(as.Date(max(dates, na.rm = TRUE)), "%B %d")
  paste(start, "to", end)
}

## 8. Exclusion percent text
get_exclusion_text <- function(group1, Species) {
  total_a <- sum(group1[group1$Species == Species, "a"], na.rm = TRUE)
  total_n <- sum(group1[group1$Species == Species, "n"], na.rm = TRUE)+total_a 
    
  percent <- (total_a / total_n) * 100
  list(
    percent_words = as.character(english(round(percent))),
    n = total_a
  )
}

## 9. Number of age groups (as words)
get_age_group_count <- function(group1, Species, Sex) {
  n_ages <- length(na.omit(group1[group1$Species == Species & group1$Sex == Sex, "Total_age"]))
  as.character(english(n_ages))
}

## 10. Age group list text
and_list_ages <- function(df, species, sex) {
  # Subset rows
  sub_df <- na.omit(df[df$Species == species & df$Sex == sex, ])
  
  # Create vector of formatted age strings
  v <- paste0(
    sub_df$Total_age, " (",
    round(sub_df$p_hat * 100, 1), "%; SE ",
    round(sub_df$se_p * 100, 1), "%)"
  )
  
  # Combine using "and" logic
  if (length(v) > 1) {
    result <- paste(
      paste(v[-length(v)], collapse = ", "),
      "and", v[length(v)]
    )
  } else if (length(v) == 1) {
    result <- v
  } else {
    result <- ""  # If no matching rows
  }
  
  return(result)
}

## 11. Female/male composition text
get_sex_composition_text <- function(group2, Species, Sex) {
  p_hat <- round(group2[group2$Species == Species & group2$Sex == Sex, "p_hat"] * 100, 1)
  se_p <- round(group2[group2$Species == Species & group2$Sex == Sex, "se_p"] * 100, 1)
  paste0(p_hat, "% (± SE ", se_p, "%)")
}

## 12. Mean length text
get_mean_length_text <- function(group2, Species, Sex) {
  mu <- round(group2[group2$Species == Species & group2$Sex == Sex, "mu_bar"])
  se_mu <- round(group2[group2$Species == Species & group2$Sex == Sex, "se_mu_bar"], 1)
  paste0(mu, " mm (± SE ", se_mu, ")")
}

## 13. Combined mean length text
get_combined_length_text <- function(group4, Species) {
  mu <- round(group4[group4$Species == Species, "mu_bar"])
  se_mu <- round(group4[group4$Species == Species, "se_mu_bar"], 1)
  paste0(mu, " mm (± SE ", se_mu, ")")
}

## 14. Length range text
get_length_range <- function(group4, Species) {
  group4[group4$Species == Species, "Range"]
}

get_dominant_age <- function(group3, Species) {
  group3[group3$Species == Species & group3$p_hat == max(group3$p_hat[group3$Species == Species]), "Total_age"]
}

format_consecutive_date_ranges <- function(data, species) {
  # Step 1: Filter and sort dates
  dates <- data %>%
    filter(is.na(.data[[species]])) %>%
    pull(Date) %>%
    as.Date() %>%
    sort()
  
  if (length(dates) == 0) return("No days")
  
  # Step 2: Identify groups of consecutive dates
  rle_diff <- c(0, diff(dates)) != 1
  group_id <- cumsum(rle_diff)
  
  # Step 3: Split into groups of consecutive dates
  date_ranges <- split(dates, group_id)
  
  # Step 4: Format date ranges
  format_range <- function(group) {
    if (length(group) == 1) {
      format(group, "%B %d")
    } else {
      start <- group[1]
      end <- group[length(group)]
      if (month(start) == month(end)) {
        paste0(format(start, "%B %d"), " to ", format(end, "%d"))
      } else {
        paste0(format(start, "%B %d"), " to ", format(end, "%B %d"))
      }
    }
  }
  
  # Step 5: Apply formatting and collapse
  formatted_ranges <- sapply(date_ranges, format_range)
  result <- paste(formatted_ranges, collapse = ", ")
  
  return(result)
}
library(httr)
get_bib_from_sources <- function(sources,
                                 file = "references.bib",
                                 append = TRUE,
                                 zotero_url = "http://localhost:1969/web") {
  for (source in sources) {
    doi <- NULL
    
    # Check if it's a DOI or doi.org URL
    if (grepl("^https?://doi\\.org/", source)) {
      doi <- sub("^https?://doi\\.org/", "", source)
    } else if (grepl("^10\\.\\d{4,9}/", source)) {
      doi <- source
    }
    
    if (!is.null(doi)) {
      # Fetch BibTeX from CrossRef using DOI
      bib_url <- paste0("https://doi.org/", doi)
      res <- GET(bib_url, add_headers(Accept = "application/x-bibtex"))
      
      if (status_code(res) == 200) {
        bibtex <- content(res, "text", encoding = "UTF-8")
        cat(bibtex, "\n\n", file = file, append = append)
        message("✅ Added DOI: ", doi)
      } else {
        warning("❌ Failed to retrieve DOI: ", doi)
      }
      
    } else {
      # Try with Zotero translation server
      res <- POST(
        url = zotero_url,
        body = list(url = source),
        encode = "json",
        accept("application/x-bibtex")
      )
      
      if (status_code(res) == 200) {
        bibtex <- content(res, "text", encoding = "UTF-8")
        cat(bibtex, "\n\n", file = file, append = append)
        message("✅ Added URL: ", source)
      } else {
        warning("❌ Failed to fetch metadata from URL: ", source, 
                " (Status: ", status_code(res), ")")
      }
    }
  }
}

