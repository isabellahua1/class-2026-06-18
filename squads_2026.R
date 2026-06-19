#!/usr/bin/env Rscript

# ==============================================================================
# 2026 FIFA World Cup Squad Scraper and Analyzer (Enriched Version)
# ==============================================================================
# This R script uses the 'tidyverse' and 'rvest' to scrape and parse the rosters
# of all 48 national teams participating in the 2026 Men's World Cup from Wikipedia.
# It extracts player names, countries, ages, positions, club teams, caps, and goals.
# In addition, it parses the birth date and the league system association of the club.
#
# The cleaned dataset is exported as a CSV file in the workspace directory.
# ==============================================================================

# Load required packages
suppressPackageStartupMessages({
  library(tidyverse)
  library(rvest)
})

cat("Starting 2026 FIFA World Cup Squad Scraper...\n")

# 1. Retrieve the Wikipedia page for 2026 squads
url <- "https://en.wikipedia.org/wiki/2026_FIFA_World_Cup_squads"
cat("Fetching content from Wikipedia:", url, "\n")

html <- read_html(url)
elements <- html %>% html_elements(".mw-parser-output > *")

# 2. Iterate through headings and parse the squad tables
cat("Parsing HTML structure and extracting rosters...\n")
current_country <- NULL
squads_list <- list()

# Headings to ignore that are not countries
ignore_headings <- c(
  "Statistics", "Notes", "References", "External links", 
  "Age", "Coaches", "Players", "Outfield players", "Goalkeepers", "Captains",
  "Player representation by club", "Player representation by league system",
  "Player representation by club confederation", "Average age of squads",
  "Coach representation by country"
)

# Helper function to clean and parse a single squad table row-by-row
parse_table_rows <- function(table_node, country) {
  rows <- table_node %>% html_elements("tbody tr.nat-fs-player")
  if (length(rows) == 0) {
    rows <- table_node %>% html_elements("tr.nat-fs-player")
  }
  
  parsed_rows <- list()
  for (j in seq_along(rows)) {
    row <- rows[j]
    cells <- row %>% html_elements("td, th")
    
    if (length(cells) >= 7) {
      num <- html_text(cells[1], trim = TRUE)
      pos <- html_text(cells[2], trim = TRUE)
      name <- html_text(cells[3], trim = TRUE)
      dob_age <- html_text(cells[4], trim = TRUE)
      caps <- html_text(cells[5], trim = TRUE)
      goals <- html_text(cells[6], trim = TRUE)
      
      club_cell <- cells[7]
      club_name <- html_text(club_cell, trim = TRUE)
      
      # Extract flag association title for league mapping
      flag_link <- club_cell %>% html_element("span.flagicon a")
      flag_title <- html_attr(flag_link, "title")
      if (is.na(flag_title)) {
        flag_img <- club_cell %>% html_element("span.flagicon img")
        flag_title <- html_attr(flag_img, "alt")
      }
      
      # Extract birthdate and age using regex
      bdate <- str_match(dob_age, "(\\d{4}-\\d{2}-\\d{2})")[, 2]
      age <- as.numeric(str_match(dob_age, "aged\\s+(\\d+)")[, 2])
      
      parsed_rows[[length(parsed_rows) + 1]] <- tibble(
        Country = country,
        Number = as.integer(num),
        Position = str_remove(pos, "^\\d+"),
        Name = str_remove(name, "\\s*\\(captain\\)\\s*") %>% 
               str_remove("\\s*\\(vice-captain\\)\\s*") %>% 
               str_trim(),
        BirthDate = bdate,
        Age = age,
        Club = str_trim(club_name),
        ClubAssociation = flag_title,
        Caps = as.integer(caps),
        Goals = as.integer(goals)
      )
    }
  }
  
  return(bind_rows(parsed_rows))
}

for (i in seq_along(elements)) {
  el <- elements[[i]]
  tag <- html_name(el)
  class_attr <- html_attr(el, "class")
  
  is_heading <- FALSE
  text_content <- ""
  
  # Handle headings
  if (tag %in% c("h2", "h3", "h4")) {
    is_heading <- TRUE
    text_content <- html_text(el, trim = TRUE)
  } else if (!is.na(class_attr) && str_detect(class_attr, "mw-heading")) {
    is_heading <- TRUE
    text_content <- el %>% html_element("h2, h3, h4") %>% html_text(trim = TRUE)
    if (is.na(text_content)) {
      text_content <- html_text(el, trim = TRUE)
    }
  }
  
  if (is_heading) {
    text_content <- str_trim(text_content)
    if (str_detect(text_content, "^Group [A-L]$") || text_content %in% ignore_headings) {
      if (text_content %in% c("Statistics", "Notes", "References", "External links")) {
        current_country <- NULL
      }
    } else {
      current_country <- text_content
    }
  } else if (tag == "table" && !is.null(current_country)) {
    if (!is.na(class_attr) && str_detect(class_attr, "wikitable")) {
      tryCatch({
        df_clean <- parse_table_rows(el, current_country)
        squads_list[[length(squads_list) + 1]] <- df_clean
      }, error = function(e) {
        warning(paste("Error processing squad for", current_country, ":", e$message))
      })
    }
  }
}

# 3. Combine all squads and save to a CSV
cat("Combining parsed squads...\n")
combined_squads <- bind_rows(squads_list)

csv_path <- "world_cup_2026_squads.csv"
write_csv(combined_squads, csv_path)
cat("Saved full dataset of", nrow(combined_squads), "players to:", csv_path, "\n\n")

# 4. Generate and display analysis report
cat("======================================================================\n")
cat("                  2026 FIFA WORLD CUP ANALYSIS REPORT                 \n")
cat("======================================================================\n")
cat("Total Teams Scraped:     ", length(unique(combined_squads$Country)), "\n")
cat("Total Players Scraped:   ", nrow(combined_squads), "\n")
cat("Tournament Average Age:  ", round(mean(combined_squads$Age, na.rm = TRUE), 1), "years\n\n")

# Top clubs representing the tournament
cat("--- TOP 5 CLUBS REPRESENTED IN THE TOURNAMENT ---\n")
top_clubs <- combined_squads %>%
  count(Club, sort = TRUE) %>%
  filter(!is.na(Club) & Club != "") %>%
  head(5)

for (i in 1:nrow(top_clubs)) {
  cat(sprintf("%d. %-30s (%d players)\n", i, top_clubs$Club[i], top_clubs$n[i]))
}
cat("\n")

# United States details
cat("--- UNITED STATES SQUAD ANALYSIS ---\n")
us_squad <- combined_squads %>% filter(Country == "United States")
cat("Average Age of US Squad: ", round(mean(us_squad$Age, na.rm = TRUE), 1), "years\n")
cat("Average Caps of US Squad:", round(mean(us_squad$Caps, na.rm = TRUE), 1), "\n")
cat("Average Goals of US Squad:", round(mean(us_squad$Goals, na.rm = TRUE), 1), "\n\n")

cat("--- UNITED STATES 26-MAN ROSTER ---\n")
print(us_squad %>% select(Number, Position, Name, Age, Club, Caps, Goals), n = 30)
