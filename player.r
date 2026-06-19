#!/usr/bin/env Rscript

# player.r
# Scrapes player data for the FIFA World Cup Men's 2026 from Wikipedia.
# Extracts player names, birthdays, ages, goals, club, and team.
# Cleans player names by removing all accents except the acute accent (´).
# Cleans position abbreviations by removing sorting prefixes.
# Saves the results to a CSV file with spaces after commas.

# Load required libraries from the tidyverse and stringi
library(tidyverse)
library(rvest)
library(stringr)
library(stringi)

# Define the source URL
wiki_url <- "https://en.wikipedia.org/wiki/2026_FIFA_World_Cup_squads"

message("Fetching page content from Wikipedia...")
webpage <- tryCatch({
  read_html(wiki_url)
}, error = function(e) {
  stop("Failed to retrieve the Wikipedia page: ", e$message)
})

# Helper function to remove all accents except the acute accent (´)
# Also maps special characters that do not decompose using Unicode Form D
clean_accents <- function(x) {
  # Replace characters that do not decompose using standard NFD
  x <- str_replace_all(x, c("Ø" = "O", "ø" = "o", "ß" = "ss", "ı" = "i"))
  
  # Decompose Unicode to Form D (e.g., separating "á" into "a" and the acute diacritic)
  decomposed <- stri_trans_nfd(x)
  
  # Remove all combining diacritical marks in the range \u0300-\u036f except \u0301 (acute accent)
  cleaned <- str_remove_all(decomposed, "[\u0300\u0302-\u036f]")
  
  # Re-compose to Form C (re-merging letters with their remaining acute diacritics)
  stri_trans_nfc(cleaned)
}

message("Parsing squad tables...")

# Find all heading and table nodes to keep track of which team each table belongs to
all_nodes <- webpage %>% html_nodes("h3, h4, table.wikitable")

current_team <- "Unknown"
all_players <- list()
squad_count <- 0

for (i in seq_along(all_nodes)) {
  node <- all_nodes[[i]]
  tag <- html_name(node)
  
  if (tag %in% c("h3", "h4")) {
    # Extract heading text and clean up edit links
    heading_text <- html_text(node) %>% str_trim()
    cleaned_heading <- str_remove(heading_text, "\\[edit\\]") %>% str_trim()
    current_team <- cleaned_heading
  } else if (tag == "table") {
    tbl <- html_table(node, fill = TRUE)
    
    # Verify if this table represents a player roster
    if ("Player" %in% colnames(tbl) && "Date of birth (age)" %in% colnames(tbl)) {
      squad_count <- squad_count + 1
      
      # Clean and structure squad data
      processed_squad <- tbl %>%
        mutate(
          Team = current_team,
          # Clean player name by removing annotations like (captain), (vice-captain)
          Player_Clean = str_replace(Player, "\\s*\\([^)]+\\)\\s*$", "") %>% str_trim(),
          # Remove all accents/diacritics except for the acute accent (´)
          Player_Clean = clean_accents(Player_Clean),
          # Clean position by removing leading numbers (e.g., 1GK -> GK)
          Pos_Clean = str_replace(Pos., "^\\d+", ""),
          # Parse birth date from format (YYYY-MM-DD)
          Birth_Date = str_extract(`Date of birth (age)`, "\\b\\d{4}-\\d{2}-\\d{2}\\b"),
          # Parse age as integer
          Age = as.integer(str_extract(`Date of birth (age)`, "(?<=aged\\s)\\d+")),
          # Convert other numeric fields safely
          No. = as.integer(No.),
          Goals = as.integer(Goals)
        ) %>%
        # Rearrange columns for readability (excluding Caps and Raw player name)
        select(
          Team,
          No.,
          Pos = Pos_Clean,
          Player = Player_Clean,
          Birth_Date,
          Age,
          Goals,
          Club
        )
      
      all_players[[squad_count]] <- processed_squad
    }
  }
}

if (length(all_players) == 0) {
  stop("No squad tables were found on the page.")
}

# Combine all squads into a single tibble
players_df <- bind_rows(all_players)

# Write output to CSV with a space after each comma
output_csv <- "players.csv"
csv_content <- format_csv(players_df) %>%
  str_replace_all(",", ", ")

write_file(csv_content, output_csv)

message(sprintf("Success! Scraped %d players across %d squads.", nrow(players_df), length(all_players)))
message(sprintf("Data saved to '%s'", output_csv))
