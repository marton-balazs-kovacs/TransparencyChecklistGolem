test_that("link_is_reachable() gives up after the timeout", {
  # RCurl::url.exists() has no timeout by default: a host that does not answer
  # blocks the R process for minutes, and with it every visitor that it serves
  received <- NULL
  url_exists <- function(url, ...) {
    received <<- list(...)
    TRUE
  }

  expect_true(link_is_reachable("https://example.org", timeout = 2, url_exists = url_exists))
  expect_equal(received$timeout, 2)
  expect_equal(received$connecttimeout, 2)

  # A timeout is set also when the caller does not choose one
  link_is_reachable("https://example.org", url_exists = url_exists)
  expect_gt(received$timeout, 0)
  expect_lte(received$timeout, 10)
})

test_that("link_is_reachable() answers FALSE when the link does not work", {
  expect_true(link_is_reachable("https://example.org", url_exists = function(...) TRUE))
  expect_false(link_is_reachable("https://example.org", url_exists = function(...) FALSE))
  expect_false(link_is_reachable("https://example.org", url_exists = function(...) NA))

  # The check itself failing is not an error of the app
  expect_false(link_is_reachable("https://example.org", url_exists = function(...) stop("curl failed")))

  # Nothing to check: no request is made
  asked <- FALSE
  url_exists <- function(...) {
    asked <<- TRUE
    TRUE
  }
  for (url in list("", NULL, NA_character_, c("https://a.org", "https://b.org"))) {
    expect_false(link_is_reachable(url, url_exists = url_exists))
  }
  expect_false(asked)
})

test_that("the link is checked once, after the visitor has stopped typing", {
  # The check is a request to another server that blocks the R process, so it must
  # not run after every key press
  checked <- character()
  local_mocked_bindings(
    link_is_reachable = function(url, ...) {
      checked <<- c(checked, url)
      TRUE
    }
  )
  local_mocked_bindings(
    feedbackSuccess = function(...) NULL,
    feedbackWarning = function(...) NULL,
    .package = "shinyFeedback"
  )

  shiny::testServer(
    mod_header_server,
    args = list(checklist = long),
    {
      # The empty box that the page starts with is passed on at once (debounce does
      # that for the first value), the typing comes after it
      session$setInputs(linkToRepository = "")
      session$elapse(1500)
      checked <<- character()

      session$setInputs(linkToRepository = "https:")
      session$elapse(300)
      session$setInputs(linkToRepository = "https://exam")
      session$elapse(300)
      session$setInputs(linkToRepository = "https://example.org")
      expect_length(checked, 0)

      session$elapse(1500)
      expect_equal(checked, "https://example.org")
    }
  )
})
