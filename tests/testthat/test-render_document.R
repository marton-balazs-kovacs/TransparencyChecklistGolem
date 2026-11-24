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

test_that("every answer option used by a question has a translation key", {
  # The browser translates the option labels and the report translates the same labels
  # on the server, so every label has to be a key in the translation file
  locales <- jsonlite::fromJSON(
    app_sys("app/www/i18n_locales.json"),
    simplifyVector = FALSE
  )

  for (checklist in list(long, short)) {
    # Answer types that are defined but not used by any question (e.g. AlltoNone) are skipped
    used_types <- unique(unlist(lapply(
      checklist$sectionsList,
      function(section) lapply(section$Questions, function(q) if (q$Type %in% c("radio", "select")) q$AnswerType)
    )))
    labels <- unique(unlist(lapply(
      checklist$answerList[intersect(used_types, names(checklist$answerList))],
      function(x) if (is.list(x)) names(x) else NULL
    )))
    # "N/A" is never translated: the report prints the stored "NA" as is
    labels <- setdiff(labels, "N/A")

    for (lang in names(locales)) {
      missing <- setdiff(labels, names(locales[[lang]]$translation))
      expect_length(missing, 0)
    }
  }
})
