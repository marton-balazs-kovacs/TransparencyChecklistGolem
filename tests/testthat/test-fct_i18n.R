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

test_that("server_translate() uses the translations that are bundled with the app", {
  expect_equal(server_translate("About", "en"), "About")
  expect_equal(server_translate("About", "ko"), "소개")

  # Semicolons are removed from the key
  expect_equal(
    server_translate("All Authors [Given name(s) Surname;]", "en"),
    server_translate("All Authors [Given name(s) Surname]", "en")
  )

  # A key without a translation stops the report generation
  expect_error(
    server_translate("This text has no translation", "en"),
    "Can't find the key in the local JSON: This text has no translation"
  )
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
