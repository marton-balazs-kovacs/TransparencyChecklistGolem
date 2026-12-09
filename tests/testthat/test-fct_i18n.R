test_that("with_i18n works", {
  res <- with_i18n("hello", "Helloworld")
  expect_true(
    inherits(res, "shiny.tag")
  )
  expect_equal(
    res$attribs$`data-i18n`,
    "Helloworld"
  )
  expect_equal(
    res$children[[1]],
    "hello"
  )
})

test_that("i18n_key() removes the semicolons and nothing else", {
  expect_equal(i18n_key("All Authors [Given name(s) Surname;]"), "All Authors [Given name(s) Surname]")
  expect_equal(i18n_key(c("a;b;", "plain", ";")), c("ab", "plain", ""))
  expect_equal(i18n_key("Don't, (really) -- \"quoted\": 100%."), "Don't, (really) -- \"quoted\": 100%.")
  expect_equal(i18n_key(character()), character())
})

test_that("the browser and the report look up a text under the same key", {
  # The English text of this item contains a semicolon
  text <- "All Authors [Given name(s) Surname;]"
  key <- i18n_key(text)

  tag <- with_i18n(text, text)
  expect_equal(tag$attribs$`data-i18n`, key)
  expect_false(grepl(";", tag$attribs$`data-i18n`, fixed = TRUE))

  # With an attribute selector the entry is "[attribute]key"
  tag <- with_i18n(htmltools::tags$input(), text, attribute = "placeholder")
  expect_equal(tag$attribs$`data-i18n`, paste0("[placeholder]", key))

  # The report finds the translation under that key in every language, and the
  # text that is shown keeps its semicolon
  for (code in names(read_locales())) {
    expect_no_warning(translated <- server_translate(text, code))
    expect_identical(translated, read_locales()[[code]]$translation[[key]])
  }
  expect_equal(server_translate(text, "en"), text)
})

test_that("server_translate() uses the translations that are bundled with the app", {
  expect_equal(server_translate("About", "en"), "About")
  expect_equal(server_translate("About", "ko"), "소개")

  # Semicolons are removed from the key
  expect_equal(
    server_translate("All Authors [Given name(s) Surname;]", "en"),
    server_translate("All Authors [Given name(s) Surname]", "en")
  )

  # A translation that exists is used without a warning
  expect_no_warning(server_translate("About", "ko"))
})

test_that("server_translate() falls back to English instead of stopping the report", {
  locales <- list(
    en = list(translation = list(a = "English a", b = "English b", c = "English c")),
    xx = list(translation = list(a = "Translated a", b = "", c = NULL))
  )
  local_mocked_bindings(read_translations = function(...) locales)

  expect_equal(server_translate("a", "xx"), "Translated a")

  # An empty translation, a missing key and an unknown language use the English
  # text, and each of them gives a warning so the gap is not silent
  expect_warning(result <- server_translate("b", "xx"), "No translation of \"b\" in the language \"xx\"")
  expect_equal(result, "English b")

  expect_warning(result <- server_translate("c", "xx"), "No translation of \"c\" in the language \"xx\"")
  expect_equal(result, "English c")

  expect_warning(result <- server_translate("a", "zz"), "No translation of \"a\" in the language \"zz\"")
  expect_equal(result, "English a")

  expect_warning(result <- server_translate("a", NULL), "No translation of \"a\"")
  expect_equal(result, "English a")

  # A text that is not in the translation file at all is shown as it is. The key
  # is the English text, so the text that was asked for is the best answer.
  expect_warning(
    result <- server_translate("Some new text; with a semicolon", "xx"),
    "not in the translation file"
  )
  expect_equal(result, "Some new text; with a semicolon")
  expect_warning(server_translate("Some new text", "en"), "not in the translation file")
})

test_that("the report is composed when a translation is missing", {
  locales <- read_locales()
  locales$he$translation[["References"]] <- NULL
  locales$he$translation[["Not answered"]] <- ""
  local_mocked_bindings(read_translations = function(...) locales)

  answers <- report_answers()
  warnings <- character()
  rmd <- withCallingHandlers(
    composeRmd(
      answers = answers,
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = "he",
      save_as = "html",
      short_checklist = FALSE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_type(rmd, "character")
  # The English text is used where the Hebrew one is missing
  expect_match(rmd, "References", fixed = TRUE)
  expect_true(any(grepl("\"References\" in the language \"he\"", warnings, fixed = TRUE)))
  expect_true(any(grepl("\"Not answered\" in the language \"he\"", warnings, fixed = TRUE)))
})

test_that("read_translations() reads the file only once", {
  path <- tempfile(fileext = ".json")

  writeLines('{"en": {"translation": {"a": "first"}}}', path)
  expect_equal(read_translations(path)$en$translation$a, "first")

  # The file does not change while the app is running, so a second call must
  # not read it again
  writeLines('{"en": {"translation": {"a": "second"}}}', path)
  expect_equal(read_translations(path)$en$translation$a, "first")

  rm(list = path, envir = translations_cache)
  unlink(path)
})
