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

test_that("every string passed to with_i18n() in the code is in the translation file", {
  keys <- literal_i18n_keys()

  # Make sure that the test really found the calls
  expect_gt(length(keys), 10)
  expect_keys_in_translation_file(keys)
})
