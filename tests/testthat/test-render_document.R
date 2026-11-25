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

