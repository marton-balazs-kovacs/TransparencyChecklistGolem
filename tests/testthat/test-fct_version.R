test_that("app_version() is the version in DESCRIPTION", {
  description <- read.dcf(system.file("DESCRIPTION", package = "TransparencyChecklistGolem"))

  expect_equal(app_version(), unname(description[1, "Version"]))
  expect_match(app_version(), "^[0-9]+\\.[0-9]+\\.[0-9]+")
})
