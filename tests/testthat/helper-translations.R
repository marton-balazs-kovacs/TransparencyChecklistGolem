# Helpers for the translation tests (test-translations.R)
#
# The app translates text in two places and both read the same file,
# `inst/app/www/i18n_locales.json`:
#   * the browser, through the `data-i18n` attributes added by `with_i18n()`
#   * the server, through `server_translate()` when the report is composed
# A key that is not translated in a language leaves the text in English (browser)
# or falls back to the English text with a warning (server, see
# `server_translate()`). The app still works, but the language is incomplete, so
# the tests treat every gap as a failure.
#
# The file is bundled with the app, so the copy that is tested here is the copy
# that is deployed.
#
# The keys are the English texts without semicolons. The tests use the package's
# own i18n_key() for that, so the rule is defined in one place.

# The translation file: list(language code = list(translation = list(key = text)))
read_locales <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      cache <<- jsonlite::fromJSON(
        app_sys("app/www/i18n_locales.json"),
        simplifyVector = FALSE
      )
    }
    cache
  }
})

is_usable_translation <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))
}

# The keys that English defines, which is the reference for the other languages
english_keys <- function() {
  names(read_locales()$en$translation)
}

# Describe every key that a language does not translate (missing or empty)
translation_problems <- function() {
  locales <- read_locales()
  problems <- character()

  for (lang in names(locales)) {
    translation <- locales[[lang]]$translation

    for (key in english_keys()) {
      if (!key %in% names(translation)) {
        problems <- c(problems, sprintf("%s: \"%s\" is missing", lang, key))
      } else if (!is_usable_translation(translation[[key]])) {
        problems <- c(problems, sprintf("%s: \"%s\" has an empty translation", lang, key))
      }
    }
  }

  problems
}

# Answers like a person who answered the whole checklist. Every item is answered
# with "Yes", so that all the conditional items are shown, and the preregistration
# item with the answer that shows the explanation box.
report_answers <- function() {
  scenarios <- report_scenarios(long)
  answers <- Filter(function(x) identical(x$ind_3, "at another time, explain"), scenarios)[[1]]
  answers$ind_3_explain <- "An explanation"
  answers
}

# Expect that the app asks only for keys which exist in the translation file.
# English has every key (see "every language translates every key"), so a key
# that is in the English set is available in every language.
expect_keys_in_translation_file <- function(keys) {
  keys <- unique(i18n_key(keys))
  unknown <- setdiff(keys, english_keys())

  testthat::expect(
    length(unknown) == 0,
    paste0(
      "These keys are used by the app but are not in i18n_locales.json:\n",
      paste0("  - \"", unknown, "\"", collapse = "\n"),
      "\nAdd them to the translation spreadsheets and regenerate the file ",
      "(data-raw/transform_json.R), or fix the text in the code."
    )
  )

  invisible(keys)
}

# Keys the browser asks for: the `data-i18n` attributes of the rendered HTML.
# The attribute can hold an attribute selector in front of the key, e.g.
# `[title]Some key`, and several entries separated by `;`.
client_i18n_keys <- function(ui) {
  html <- as.character(htmltools::renderTags(ui)$html)
  attributes <- regmatches(html, gregexpr('data-i18n="[^"]*"', html))[[1]]
  values <- sub('^data-i18n="', "", sub('"$', "", attributes))
  values <- unlist(strsplit(html_unescape(values), ";", fixed = TRUE))

  sub("^\\[[A-Za-z-]+\\]", "", values)
}

html_unescape <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# Keys that are written as string literals in `with_i18n()` calls anywhere in
# the package code (UI functions, modules and the code inside server functions).
# Calls where the key is computed, e.g. `with_i18n(ind$Label, ind$Label)`, can
# not be read from the code; the UI that is built from the checklist definition
# covers these (see client_i18n_keys()).
literal_i18n_keys <- function() {
  keys <- character()

  walk <- function(expr) {
    if (!is.call(expr) && !is.pairlist(expr)) {
      return(invisible())
    }

    if (is.call(expr) && identical(expr[[1]], quote(with_i18n))) {
      keys <<- c(keys, with_i18n_literal_key(expr))
    }

    parts <- as.list(expr)
    for (i in seq_along(parts)) {
      # Arguments can be empty, e.g. `x[1, ]`
      if (!identical(parts[[i]], quote(expr = ))) {
        walk(parts[[i]])
      }
    }
  }

  namespace <- asNamespace("TransparencyChecklistGolem")
  for (name in ls(namespace, all.names = TRUE)) {
    object <- get(name, envir = namespace)
    if (is.function(object)) {
      walk(body(object))
    }
  }

  unique(keys)
}

# Key of a single with_i18n() call if it is a string in the code, otherwise
# character(0)
with_i18n_literal_key <- function(call) {
  args <- as.list(match.call(with_i18n, call))[-1]

  if (is.character(args$i18n)) {
    return(args$i18n)
  }

  # `with_i18n(tag, NULL)` uses the first text child of the tag as the key
  if ("i18n" %in% names(args) && is.null(args$i18n)) {
    tag <- args$tag

    if (is.character(tag)) {
      return(tag)
    }

    if (is.call(tag)) {
      children <- as.list(tag)[-1]
      child_names <- names(children)
      if (is.null(child_names)) {
        child_names <- rep("", length(children))
      }
      children <- children[child_names == ""]

      if (length(children) > 0 && is.character(children[[1]])) {
        return(children[[1]])
      }
    }
  }

  character(0)
}

# Answers that make the report show every conditional item, with one scenario
# for every option an item can have, e.g. all "Yes" or each answer to the
# "The study was preregistered..." item. The first element is the scenario with
# nothing answered or filled in.
report_scenarios <- function(checklist) {
  questions <- unlist(
    lapply(checklist$sectionsList, function(section) section$Questions),
    recursive = FALSE
  )
  is_choice <- function(q) q$Type %in% c("radio", "select")
  options <- function(q) unlist(checklist$answerList[[q$AnswerType]], use.names = FALSE)
  values <- unique(unlist(lapply(Filter(is_choice, questions), options)))

  head <- list(
    studyTitle = "A title",
    authorNames = "An author",
    correspondingEmail = "author@example.org",
    linkToRepository = "https://example.org"
  )

  scenarios <- lapply(values, function(value) {
    answers <- head
    for (q in questions) {
      if (is_choice(q)) {
        answers[[q$Name]] <- if (value %in% options(q)) value else options(q)[1]
      } else if (!is.null(q$Name)) {
        answers[[q$Name]] <- "Some text"
      }
    }
    answers
  })

  # Empty title, empty comments and unanswered items
  nothing <- list(
    studyTitle = "",
    authorNames = "",
    correspondingEmail = "",
    linkToRepository = ""
  )
  for (q in questions) {
    if (q$Type == "comment") {
      nothing[[q$Name]] <- ""
    }
  }

  c(list(nothing), scenarios)
}
