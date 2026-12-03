# Transform inst/app/www/translations.json (the source of truth) into the two
# files that the app reads:
#   * inst/app/www/i18n_locales.json: the translations, by language code and key
#   * inst/app/www/language_list.json: the language selector (native name -> code)
#
# Run it from the root of the project. Do not edit the two generated files by
# hand, they are overwritten every time the code is run.
#
# The key of a text is the English text without semicolons, because i18next in
# the browser splits the data-i18n attribute at every semicolon. The rule is
# defined by i18n_key() in R/fct_i18n.R, which the app uses as well, so the keys
# written here are the keys the app asks for.
#
# Languages are matched by their English name ("Hebrew"), never by position. The
# script stops if a language has no code, or if a row of translations.json does
# not have exactly the languages of the `languages` list.

# Load the code of the app (without installing it) to use its i18n_key()
pkgload::load_all(".", quiet = TRUE)

# Load translations and language ISO codes
translations <- rjson::fromJSON(file = "./inst/app/www/translations.json")
language_codes <- rjson::fromJSON(file = "./inst/app/www/language_codes.json")

languages <- unlist(translations[["languages"]])
rows <- translations[["translation"]]

# Check that the three places that list the languages agree --------------------

if (anyDuplicated(languages)) {
  stop("The `languages` list of translations.json has a language twice: ",
       paste(languages[duplicated(languages)], collapse = ", "), call. = FALSE)
}

check_languages <- function(found, where) {
  missing <- setdiff(languages, found)
  unknown <- setdiff(found, languages)

  if (length(missing) > 0 || length(unknown) > 0 || anyDuplicated(found) > 0) {
    stop(where, " does not list the same languages as the `languages` list of translations.json.\n",
         "  Missing: ", paste(missing, collapse = ", "), "\n",
         "  Not in the `languages` list: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
}

check_languages(names(language_codes), "language_codes.json")
for (i in seq_along(rows)) {
  check_languages(names(rows[[i]]), paste("Row", i, "of translations.json"))
}

# Language list: English first, then the other languages in alphabetical order.
# The names are in the first row of translations.json, written in each language.
# (radix: the order does not depend on the locale of the computer)
language_order_by <- c("English", sort(languages[languages != "English"], method = "radix"))
language_translation <- unlist(rows[[1]][language_order_by])

language_list <- language_codes[language_order_by]
names(language_list) <- language_translation

language_list_json <- jsonlite::toJSON(language_list, pretty = TRUE, auto_unbox = TRUE)

write(language_list_json, "inst/app/www/language_list.json")

# Process translations to be formatted as i18next wants it -----------------------

keys <- i18n_key(vapply(rows, function(row) row[["English"]], character(1)))

if (anyDuplicated(keys)) {
  stop("These texts have the same key (the English text without semicolons): ",
       paste(unique(keys[duplicated(keys)]), collapse = ", "), call. = FALSE)
}

message(sum(keys != vapply(rows, function(row) row[["English"]], character(1))),
        " keys had semicolons, they were removed from the keys.")

# list(language code = list(translation = list(key = text, ...)), ...)
i18n_locales <- lapply(languages, function(language) {
  texts <- lapply(rows, function(row) row[[language]])
  names(texts) <- keys
  list(translation = texts)
})
names(i18n_locales) <- unlist(language_codes[languages], use.names = FALSE)

i18n_translations <- jsonlite::toJSON(i18n_locales, pretty = TRUE, auto_unbox = TRUE)

write(i18n_translations, "inst/app/www/i18n_locales.json")
