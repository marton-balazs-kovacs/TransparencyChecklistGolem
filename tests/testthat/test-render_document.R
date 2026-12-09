test_that("answerTranslationKey() maps a stored value to the option label used as translation key", {
  answerList <- list(
    YesNo = list(Yes = "Yes", No = "No", `N/A` = "NA"),
    BeforeExplain = list(
      `before any data were collected.` = "before any data were collected",
      `at another time, explain:` = "at another time, explain"
    ),
    Explain = "Provide an explanation here..."
  )

  # The label (which ends with a period/colon) is the key in i18n_locales.json,
  # the stored value (which does not) is not
  expect_equal(
    answerTranslationKey("before any data were collected", "BeforeExplain", answerList),
    "before any data were collected."
  )
  expect_equal(
    answerTranslationKey("at another time, explain", "BeforeExplain", answerList),
    "at another time, explain:"
  )

  # Label and value are the same
  expect_equal(answerTranslationKey("Yes", "YesNo", answerList), "Yes")

  # Nothing to look up: unknown answer type, free text, or an answer that is not an option
  expect_equal(answerTranslationKey("some text", "", answerList), "some text")
  expect_equal(answerTranslationKey("some text", NULL, answerList), "some text")
  expect_equal(answerTranslationKey("Provide it", "Explain", answerList), "Provide it")
  expect_equal(answerTranslationKey("Maybe", "YesNo", answerList), "Maybe")
})


test_that("an item that is not answered is shown with the translated label in every language", {
  # The first scenario has no answers at all. composeRmd() fills the items in with
  # the translated "Not answered" label, which must not be translated a second time
  # (it is not a translation key, so it failed in every language except English).
  nothing <- report_scenarios(long)[[1]]
  compose <- function(language) {
    composeRmd(
      answers = nothing,
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = language,
      save_as = "html",
      short_checklist = FALSE
    )
  }
  count <- function(rmd, label) {
    lengths(regmatches(rmd, gregexpr(label, rmd, fixed = TRUE)))
  }

  in_english <- count(compose("en"), "Not answered")
  expect_gt(in_english, 10)

  for (language in c("he", "ko", "hu", "de", "zh")) {
    expect_no_warning(rmd <- compose(language))
    expect_equal(count(rmd, server_translate("Not answered", language)), in_english, info = language)
  }
})

test_that("the pdf report starts a new page after each section with the LaTeX command", {
  compose <- function(save_as) {
    composeRmd(
      answers = report_answers(),
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = "en",
      save_as = save_as,
      short_checklist = FALSE
    )
  }
  pdf_lines <- strsplit(compose("pdf"), "\n")[[1]]

  # A backslash and an n in the template are read as a newline, which leaves
  # the text "ewpage" in the report
  expect_false(any(grepl("ewpage", pdf_lines) & !grepl("\\newpage", pdf_lines, fixed = TRUE)))
  expect_equal(sum(pdf_lines == "\\newpage"), length(long$sectionsList))

  # The other formats separate the sections with a horizontal rule
  expect_false(grepl("newpage", compose("html"), fixed = TRUE))
})

test_that("the pdf of a right-to-left language is compiled for its own language and script", {
  # With Chinese as the main language of the document (what the other languages
  # use) the letters of Arabic and Persian are not joined, the words are in the
  # wrong order and a text in Latin script inside them is turned around
  for (language in c("ar", "fa", "he")) {
    rmd <- composeRmd(
      answers = report_answers(),
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = language,
      save_as = "pdf",
      short_checklist = FALSE
    )
    header <- sub("\n---\n.*$", "", rmd)

    expect_match(header, "latex_engine: lualatex", fixed = TRUE, info = language)
    expect_match(header, "\ndir: rtl", fixed = TRUE, info = language)
    expect_match(header, paste0("\nlang: ", language, "\n"), fixed = TRUE, info = language)
    expect_match(header, if (language == "he") "Script=Hebrew" else "Script=Arabic", fixed = TRUE, info = language)
    expect_no_match(header, "chinese-simplified", fixed = TRUE, info = language)
  }

  # The other languages are not changed
  for (language in c("en", "ru", "zh", "ko")) {
    rmd <- composeRmd(
      answers = report_answers(),
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = language,
      save_as = "pdf",
      short_checklist = FALSE
    )
    header <- sub("\n---\n.*$", "", rmd)

    expect_match(header, "latex_engine: xelatex", fixed = TRUE, info = language)
    expect_match(header, "babel-lang: chinese-simplified", fixed = TRUE, info = language)
    expect_no_match(header, "dir: rtl", fixed = TRUE, info = language)
  }
})
