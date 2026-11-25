# PROVENANCE ONLY: do not use this script to update the translations.
#
# This script created inst/app/www/translations.json from the translation
# spreadsheets, one "<Language> Translations - Transparency Checklist.xlsx" per
# language. The spreadsheets are kept in a private Google Drive and are not part
# of this repository. The translations were last imported from them in commit
# 0e06024 (2023-05-24).
#
# Since 2026-11-25 inst/app/www/translations.json is the source of truth for the
# translations. Change that file directly and run data-raw/transform_json.R to
# regenerate inst/app/www/i18n_locales.json. The spreadsheets are not read any
# more and are not kept in sync with the JSON. The line that writes the file is
# commented out at the bottom, so running this script can not overwrite the
# current translations. The check for blank cells is kept for the case that the
# script is ever revived.
#
# Known difference from the spreadsheets:
#   * Korean "About": the cell is blank in the spreadsheet. The translation in
#     translations.json was set directly on 2026-11-25.

# Code to transform the translations from spreadsheets to JSON
# Load the translations from a google drive
# Loading pacakges
library(here)
library(readxl)
library(readr)
library(tibble)
library(jsonlite)
library(dplyr)

# The translations are stored in a private google drive
# We downloaded them and unzipped them into original_translations/ in the root folder manually
# Listing file names
file_names <- list.files(here("original_translations/"), full.names = FALSE)
files      <- list.files(here("original_translations/"), full.names = TRUE)
# Extracting language names
languages <- gsub(" Translations - Transparency Checklist.xlsx", "", file_names)

# Prepearing the English version
## Since English was the original language of the app we do not have a translation for it
## Thus we extract the text from a random translation document
translation_df <- 
  readxl::read_excel(files[1], sheet = 2) %>% 
  as_tibble() %>% 
  dplyr::rename(English = `in English`) %>% 
  dplyr::select(English)

translation_df[1, "English"] <- "English"

# Reading the files iteratively
for(i in seq_along(files)){
  # Read the translation document
  sheet <- readxl::read_excel(files[i], sheet = 2)
  
  # Check if the number of rows are equal to the English
  if(nrow(sheet) != nrow(translation_df)) {
    message("The number of rows in the translation ", languages[i], " is not equal.")
    sheet <- readxl::read_excel(files[i], sheet = "EN1 to Your language")
  }
  
  # Add the new language to the translation table
  translation_df[[languages[i]]] <- sheet[, 2, drop=TRUE]
  
  # Use language name from translation file name if language name not provided
  # in the translation text
  if(is.na(translation_df[[languages[i]]][1])){
    message("For ", languages[i], " language name is not provided.")
    translation_df[[languages[i]]][1] <- languages[i]
  }
  
  # Delete "[]" from the language name if provided in the document
  translation_df[[languages[i]]][1] <- gsub("\\[", "", translation_df[[languages[i]]][1])
  translation_df[[languages[i]]][1] <- gsub("\\]", "", translation_df[[languages[i]]][1])
}

# Stop if any cell is blank. A blank cell cannot be told apart from a translation
# that was forgotten, and it ends up as null in the JSON files. If a language
# prefers to keep the English text, type it into the cell.
blank <- vapply(
  translation_df,
  function(x) {
    x <- as.character(x)
    is.na(x) | trimws(x) == ""
  },
  logical(nrow(translation_df))
)

if (any(blank)) {
  blank_cells <- which(blank, arr.ind = TRUE)
  stop(
    "Blank translations in the spreadsheets, fill them in before generating the JSON:\n",
    paste0(
      "  - ", colnames(translation_df)[blank_cells[, "col"]], ": \"",
      substr(translation_df$English[blank_cells[, "row"]], 1, 60), "\"",
      collapse = "\n"
    ),
    call. = FALSE
  )
}

# Transform into a list
translations <- df2list(translation_df)

# Save translations (disabled, see the note at the top of the file)
# jsonlite::write_json(translations, here("./inst/app/www/translations.json"), pretty=TRUE)

