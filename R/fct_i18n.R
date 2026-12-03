#' Key of a text in the translation file
#'
#' @description The key of a text is the English text without its semicolons.
#' i18next in the browser (jquery-i18next) splits the `data-i18n` attribute at
#' every `;` to allow several entries like `[title]key;[placeholder]key2`, and
#' this can not be changed, so a key must not contain a semicolon. Only the key
#' loses the semicolons: the texts that are shown, in every language, keep them.
#'
#' This is the only place that defines the rule. `with_i18n()` (browser),
#' `server_translate()` (report) and `data-raw/transform_json.R` (which writes
#' the keys of `i18n_locales.json`) all call it, so they always agree.
#'
#' @param i18n character. The English text, or a vector of them.
#'
#' @return The key, or the keys, as character.
#'
#' @noRd
i18n_key <- function(i18n) {
  gsub(";", "", i18n, fixed = TRUE)
}

#' with_i18n
#'
#' @description Add i18n to the tag. If character value is provided instead
#' of a tag, the function will use span tag by default.
#'
#' @return An HTML tag with data-i18n added.
#' @param tag An HTML tag.
#' @param i18n The i18n entry.
#'
#' @example with_i18('Hello World!', 'hello-world')
#'
#' @noRd
with_i18n <- function(
  tag,
  i18n,
  attribute = NULL,
  selector = NULL
) {
  # Use span tag if no tag provided
  if (class(tag)[1] == "character") {
    tag <- htmltools::tags$span(tag)
  }
  
  # Guess and use the character string in tag as i18n if no i18n is provided
  if (is.null(i18n)) {
    i18n <- purrr::detect(tag$children, is.character)
    # Check for failed guess
    if (is.null(i18n)) stop("Please provide a key as a string for the translation in the i18n parameter!")
  }
  
  # A semicolon in the key would split the data-i18n attribute, see i18n_key()
  i18n <- i18n_key(i18n)

  # Append translator data attribute
  htmltools::tagAppendAttributes(
    tag,
    `data-i18n` = ifelse(
      is.null(attribute),
      i18n,
      paste0("[", attribute, "]", i18n)),
    .cssSelector = selector
  )
}

#' localize
#'
#' @description Launch a localize on an element
#'
#' @return Used for side-effect
#'
#' @param element The element to localize()
#' @param session Shiny session object
#'
#' @example localize("#nav")
#'
#' @noRd
localize <- function(
  element = "html",
  session = shiny::getDefaultReactiveDomain()
) {
  golem::invoke_js(
    "localize",
    list(
      element = element
    )
  )
}

#' Change language
#'
#' @description Set the i18n language
#'
#' @return Used for side-effect
#'
#' @param lang The language to used in i18next.changeLanguage();
#' @param session Shiny session object
#'
#' @example change_language("fr")
#'
#' @noRd
change_language <- function(
  lang = "en",
  session = shiny::getDefaultReactiveDomain()
) {
  golem::invoke_js(
    "changeLanguage",
    list(
      lang = lang
    )
  )
}

#' Get language
#'
#' @description Get the i18n language
#'
#' @return Used for side-effect
#'
#' @param id The shiny id to get the language
#' @param session Shiny session object
#'
#' @example get_language()
#'
#' @noRd
get_language <- function(
  id = "language",
  session = shiny::getDefaultReactiveDomain()
) {
  golem::invoke_js(
    "Language",
    list(
      id = id
    )
  )
}

#' Read the translations
#'
#' @description The translations are part of the app (inst/app/www/i18n_locales.json),
#' so the code and the translations that are deployed together always match. The file
#' does not change while the app is running, so it is read only once per R process.
#'
#' @param path character. Path to the JSON file containing the translations
#'
#' @noRd
translations_cache <- new.env(parent = emptyenv())

read_translations <- function(path = app_sys("app/www/i18n_locales.json")) {
  if (is.null(translations_cache[[path]])) {
    translations_cache[[path]] <- rjson::fromJSON(file = path)
  }

  translations_cache[[path]]
}

#' Find a translation
#'
#' @param locales list. The translations, see read_translations()
#' @param language_code character. Language code of the language
#' @param key character. Key of the text, without semicolons
#'
#' @return The translation, or NULL if the language does not have a usable
#' (non-empty) translation of the key.
#'
#' @noRd
find_translation <- function(locales, language_code, key) {
  if (is.null(language_code)) {
    return(NULL)
  }

  translation <- purrr::pluck(locales, language_code, "translation", key)

  if (is.character(translation) && length(translation) == 1 && !is.na(translation) && nzchar(trimws(translation))) {
    translation
  } else {
    NULL
  }
}

#' Server side translator
#'
#' @description This is a simple function for doing server side translations.
#' Not an ideal solution but I do not want to use shiny.i18n on top of the gemstones' functions.
#'
#' A missing translation does not stop the report. If the language has no
#' translation (missing or empty) the English text is used, and if the text is
#' not in the translation file at all, the text itself is used because the key is
#' the English text. Both cases give a warning so the gap shows up in the logs.
#' The tests check that no translation is missing, so a warning means that the
#' translation file and the code do not match.
#'
#' @param i18n character. Key of text to be translated
#' @param language_code character. Language code of the output language
#'
#' @noRd
server_translate <- function(i18n, language_code = NULL) {
  stopifnot(is.character(i18n), length(i18n) == 1, !is.na(i18n))

  # Get the JSON containing localization
  locales <- read_translations()

  key <- i18n_key(i18n)

  translation <- find_translation(locales, language_code, key)
  if (!is.null(translation)) {
    return(translation)
  }

  # The language has no translation, use the English text
  translation <- find_translation(locales, "en", key)
  if (!is.null(translation)) {
    warning(
      sprintf(
        "No translation of \"%s\" in the language \"%s\", the English text is used.",
        key, if (is.null(language_code)) "(none)" else language_code
      ),
      call. = FALSE
    )
    return(translation)
  }

  # English does not have the text either, the key is the English text
  warning(
    sprintf("The text \"%s\" is not in the translation file, it is used as it is.", i18n),
    call. = FALSE
  )
  i18n
}

#' Transform dataframe to list
#' 
#' @param x a data frame with translations in rows and languages in columns
#' 
#' @returns a list of length 2 with x[[1]] has the vector of languages and x[[2]] has the translations
df2list <- function(x){
  out <- list()
  out[['languages']] <- as.list(colnames(x))
  out[['translation']] <- list()
  
  for(i in 1:nrow(x)){
    out[['translation']][[i]] <- as.list(x[i,])
  }
  
  return(out)
}
