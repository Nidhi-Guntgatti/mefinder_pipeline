###############################################
# MEFinder Cleaning & Merging Pipeline
# Author: Nidhi
# Description:
#   This script cleans MEFinder output CSV files by:
#     (1) Removing the first 5 metadata rows
#     (2) Adding species_id based on filename
#     (3) Standardising column names
#     (4) Merging all processed files into one unified CSV
###############################################

library(tools)
library(dplyr)
library(readr)
library(tibble)

###############################################
# PART 1 — CLEAN EACH MEFINDER OUTPUT FILE
###############################################

input_dir  <- "/home/nidhi/acinetobacter_baumannii/mefinder_output"
clean_dir  <- "/home/nidhi/acinetobacter_baumannii/mefinder_output_corrected"

if (!dir.exists(clean_dir)) dir.create(clean_dir, recursive = TRUE)

files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

for (f in files) {
  
  # Read file while skipping first 5 lines (MEFinder header block)
  df <- tryCatch(
    read.csv(f, skip = 5, header = TRUE, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  
  # Skip if file is unreadable or empty
  if (is.null(df) || nrow(df) == 0) {
    message("Skipping file (empty or unreadable): ", basename(f))
    next
  }
  
  # Add species_id column
  species_id <- tools::file_path_sans_ext(basename(f))
  df$species_id <- species_id
  
  # Move species_id to first column
  df <- df[, c("species_id", setdiff(names(df), "species_id"))]
  
  # Save cleaned file
  out_file <- file.path(clean_dir, paste0(species_id, "_processed.csv"))
  write.csv(df, out_file, row.names = FALSE)
  
  message("Processed: ", basename(f))
}

###############################################
# PART 2 — MERGE ALL PROCESSED FILES
###############################################

clean_input_dir <- "/home/nidhi/acinetobacter_baumannii/mefinder_output/cleaned_csv"
output_file     <- "/home/nidhi/acinetobacter_baumannii/mefinder_output/merged_mefinder.csv"

files <- list.files(clean_input_dir, pattern = "_processed.csv$", full.names = TRUE)

all_columns <- c("species_id")

# Fix unnamed columns
repair_names <- function(x) {
  nm <- names(x)
  nm[nm == "" | is.na(nm)] <- paste0("X", seq_len(sum(nm == "" | is.na(nm))))
  names(x) <- nm
  x
}

# Build master column list
for (f in files) {
  df <- suppressMessages(read_csv(f, col_types = cols(.default = "c")))
  df <- repair_names(df)
  all_columns <- union(all_columns, names(df))
}

# Merge all cleaned files
merged <- tibble()

for (f in files) {
  
  df <- suppressMessages(read_csv(f, col_types = cols(.default = "c")))
  df <- repair_names(df)
  
  species_id <- tools::file_path_sans_ext(basename(f))
  
  if (nrow(df) > 0) {
    # Add missing columns
    missing_cols <- setdiff(all_columns, names(df))
    df[missing_cols] <- NA
    
    # Reorder columns
    df <- df[, all_columns]
    
    merged <- bind_rows(merged, df)
    
    # Add blank separator row
    blank <- as_tibble(setNames(as.list(rep(NA, length(all_columns))), all_columns))
    merged <- bind_rows(merged, blank)
    
  } else {
    # Handle empty files
    empty_row <- as.list(rep(NA, length(all_columns)))
    names(empty_row) <- all_columns
    empty_row$species_id <- species_id
    
    merged <- bind_rows(merged, as_tibble(empty_row))
    
    blank <- as_tibble(setNames(as.list(rep(NA, length(all_columns))), all_columns))
    merged <- bind_rows(merged, blank)
  }
}

# Remove last blank row
if (all(is.na(merged[nrow(merged), ]))) {
  merged <- merged[-nrow(merged), ]
}

# Save merged CSV
write_csv(merged, output_file)

message("Merge complete! File saved to: ", output_file)
