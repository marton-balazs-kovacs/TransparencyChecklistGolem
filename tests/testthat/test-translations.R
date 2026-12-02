# Every text that the app translates needs a key in i18n_locales.json.
# See helper-translations.R for how the keys are collected.
#
# The tests below ask where the keys come from:
#   * report:   the keys the server asks for when it composes the report
#   * UI:       the keys in the HTML of the interface that is built from the checklist
#   * literals: the keys written as strings in with_i18n() calls in the code
# and one test asks whether every language translates every key.

checklists <- list(long = long, short = short)

test_that("every language translates every key", {
  problems <- translation_problems()

  expect(
    length(problems) == 0,
    paste0(
      "Some keys are not translated:\n",
      paste0("  - ", problems, collapse = "\n"),
      "\nA key that is missing or empty in a language breaks the report generation ",
      "(server) or leaves the text untranslated (browser) for that language."
    )
  )
})

test_that("no translation contains a backslash", {
  # The report is written as markdown and compiled by LaTeX for the pdf output.
  # A backslash followed by a letter is read as a LaTeX command, and the
  # compilation fails (it happened with the Hebrew "החוקר\ת"). Use a forward slash.
  has_backslash <- character()
  for (code in names(read_locales())) {
    translation <- read_locales()[[code]]$translation
    bad <- names(translation)[grepl("\\", unlist(translation), fixed = TRUE)]
    if (length(bad) > 0) has_backslash <- c(has_backslash, paste0(code, ": ", bad))
  }

  expect(
    length(has_backslash) == 0,
    paste0(
      "These translations contain a backslash, use a forward slash instead:\n",
      paste0("  - ", has_backslash, collapse = "\n")
    )
  )
})

test_that("every translation the report asks for is in the translation file", {
  requested <- character()

  # Record the keys instead of reading them from the translation file, so the
  # test does not need the network and does not stop at the first missing key
  local_mocked_bindings(
    server_translate = function(i18n, language_code = NULL, ...) {
      requested <<- c(requested, i18n_key(i18n))
      i18n
    }
  )

  for (name in names(checklists)) {
    checklist <- checklists[[name]]

    for (answers in report_scenarios(checklist)) {
      for (save_as in c("pdf", "html", "word", "rtf")) {
        composeRmd(
          answers = answers,
          sectionsList = checklist$sectionsList,
          headList = checklist$headList,
          answerList = checklist$answerList,
          language_code = "en",
          save_as = save_as,
          short_checklist = name == "short"
        )
      }
    }
  }

  # Make sure that the test really went through the translation of the report
  expect_true(all(c("Untitled", "No comments.", "Not answered", "References") %in% requested))
  expect_keys_in_translation_file(requested)
})

test_that("every translation the interface asks for is in the translation file", {
  for (name in names(checklists)) {
    checklist <- checklists[[name]]

    keys <- c(
      client_i18n_keys(mod_header_ui("header", checklist = checklist)),
      client_i18n_keys(mod_sections_ui("sections", checklist = checklist))
    )

    # Make sure that the test really found the translatable elements
    expect_gt(length(keys), 20)
    expect_keys_in_translation_file(keys)
  }

  keys <- c(
    client_i18n_keys(mod_report_ui("report")),
    client_i18n_keys(mod_intro_ui("intro"))
  )
  expect_gt(length(keys), 5)
  expect_keys_in_translation_file(keys)
})

test_that("every text of the checklist is marked for translation in the interface", {
  # The test above checks the keys that are marked in the HTML. A text that is
  # written without with_i18n() is not marked, so it stays in English in every
  # language (it happened with the heading "The preregistration fully describes...").
  # Look for the texts of the checklist definition instead.
  for (name in names(checklists)) {
    checklist <- checklists[[name]]
    marked <- i18n_key(client_i18n_keys(mod_sections_ui("sections", checklist = checklist)))

    questions <- unlist(lapply(checklist$sectionsList, function(section) section$Questions), recursive = FALSE)
    texts <- c(
      unlist(lapply(checklist$sectionsList, function(section) c(section$Name, section$Label))),
      unlist(lapply(questions, function(question) question$Label))
    )
    texts <- unique(texts[nzchar(texts)])
    expect_gt(length(texts), 20)

    unmarked <- texts[!i18n_key(texts) %in% marked]
    expect(
      length(unmarked) == 0,
      paste0(
        "These texts are not marked for translation in the interface (", name, " checklist):\n",
        paste0("  - ", substr(unmarked, 1, 100), collapse = "\n"),
        "\nWrap them with with_i18n()."
      )
    )
  }
})

test_that("every placeholder in the interface is translated", {
  # A placeholder that is written as plain text is shown in English in every
  # language (it was "bla" in the explanation box). Mark it with
  # with_i18n(..., attribute = "placeholder") or do not add a placeholder.
  for (name in names(checklists)) {
    checklist <- checklists[[name]]

    uis <- list(
      mod_header_ui("header", checklist = checklist),
      mod_sections_ui("sections", checklist = checklist),
      mod_report_ui("report"),
      mod_intro_ui("intro")
    )

    for (ui in uis) {
      html <- as.character(htmltools::renderTags(ui)$html)
      elements <- regmatches(html, gregexpr("<(input|textarea)[^>]*placeholder=[^>]*>", html))[[1]]
      untranslated <- elements[!grepl("data-i18n=\"[^\"]*\\[placeholder\\]", elements)]

      expect(
        length(untranslated) == 0,
        paste0(
          "These elements have a placeholder that is not translated (", name, " checklist):\n",
          paste0("  - ", substr(untranslated, 1, 120), collapse = "\n")
        )
      )
    }
  }
})

test_that("every string passed to with_i18n() in the code is in the translation file", {
  keys <- literal_i18n_keys()

  # Make sure that the test really found the calls
  expect_gt(length(keys), 10)
  expect_keys_in_translation_file(keys)
})

test_that("the app reads its translations from the files that are bundled with it", {
  # The translations are deployed together with the code that uses them, so a
  # change in the translation file can not change an app that is already
  # deployed. Do not download them from GitHub when the app starts.
  namespace <- asNamespace("TransparencyChecklistGolem")
  remote <- character()

  for (name in ls(namespace, all.names = TRUE)) {
    object <- get(name, envir = namespace)
    if (is.function(object) && any(grepl("raw.githubusercontent", deparse(object), fixed = TRUE))) {
      remote <- c(remote, name)
    }
  }
  expect_equal(remote, character(0), info = "R functions that download from GitHub")

  scripts <- list.files(app_sys("app/www"), pattern = "\\.js$", full.names = TRUE)
  scripts <- scripts[!grepl("\\.min\\.js$", scripts)]
  expect_gt(length(scripts), 0)
  for (script in scripts) {
    expect_false(
      any(grepl("raw.githubusercontent", readLines(script, warn = FALSE), fixed = TRUE)),
      info = basename(script)
    )
  }

  expect_true(
    any(grepl("www/i18n_locales.json", readLines(app_sys("app/www/i18n_shiny.js"), warn = FALSE), fixed = TRUE))
  )
})

test_that("languages are in the same order in translations.json and language_codes.json", {
  # transform_json.R gives every language its code by its position, so a language
  # at the wrong position silently gets the code of another language
  translations <- jsonlite::fromJSON(app_sys("app/www/translations.json"), simplifyVector = FALSE)
  codes <- jsonlite::fromJSON(app_sys("app/www/language_codes.json"), simplifyVector = FALSE)

  expect_equal(unlist(translations$languages), names(codes))
  same_order <- vapply(
    translations$translation,
    function(row) identical(names(row), names(codes)),
    logical(1)
  )
  expect_true(all(same_order))
})

test_that("i18n_locales.json and language_list.json are generated from translations.json", {
  # Both files are the output of data-raw/transform_json.R, do not edit them by hand
  translations <- jsonlite::fromJSON(app_sys("app/www/translations.json"), simplifyVector = FALSE)
  codes <- unlist(jsonlite::fromJSON(app_sys("app/www/language_codes.json"), simplifyVector = FALSE))
  locales <- read_locales()
  regenerate <- "Run data-raw/transform_json.R to regenerate the file, and do not edit it by hand."

  expect_setequal(names(locales), unname(codes))

  differences <- character()
  for (language in names(codes)) {
    code <- codes[[language]]
    translation <- locales[[code]]$translation

    if (length(translation) != length(translations$translation)) {
      differences <- c(differences, sprintf("%s: the number of the keys is different", code))
    }

    for (row in translations$translation) {
      key <- i18n_key(row$English[[1]])
      if (!identical(translation[[key]], row[[language]][[1]])) {
        differences <- c(differences, sprintf("%s: \"%s\"", code, key))
      }
    }
  }
  expect(
    length(differences) == 0,
    paste0(
      "i18n_locales.json is different from translations.json:\n",
      paste0("  - ", utils::head(differences, 20), collapse = "\n"),
      "\n", regenerate
    )
  )

  # The language selector shows the name of every language in that language
  language_list <- unlist(jsonlite::fromJSON(app_sys("app/www/language_list.json"), simplifyVector = FALSE))
  native_names <- vapply(translations$translation[[1]], function(x) x[[1]], character(1))
  expected <- stats::setNames(unname(codes), native_names[names(codes)])
  expect(
    identical(language_list[sort(names(language_list), method = "radix")], expected[sort(names(expected), method = "radix")]),
    paste("language_list.json is different from translations.json.", regenerate)
  )
})
