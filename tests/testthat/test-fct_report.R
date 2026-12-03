test_that("the message about a report that could not be created tells what to do", {
  pdf <- report_error_text("pdf", version = "9.8.7")
  expect_match(pdf, "PDF format", fixed = TRUE)
  # PDF is the format that needs the most on the server, so offer the others
  expect_match(pdf, "Word or the HTML", fixed = TRUE)
  expect_match(pdf, "feedback form", fixed = TRUE)
  expect_match(pdf, "version 9.8.7", fixed = TRUE)

  expect_match(report_error_text("word"), "Word format", fixed = TRUE)
  expect_match(report_error_text("html"), "HTML format", fixed = TRUE)
  expect_match(report_error_text("rtf"), "RTF format", fixed = TRUE)
  expect_match(report_error_text("rtf"), "try another format", fixed = TRUE)
})

test_that("report_failed() tells the visitor and writes the reason to the log", {
  shown <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default", duration = 5) {
      shown[[length(shown) + 1]] <<- list(ui = ui, type = type, duration = duration)
    },
    .package = "shiny"
  )

  expect_message(
    report_failed(simpleError("LaTeX Error: font not found"), "pdf", "he"),
    "format: pdf, language: he, app version: .*LaTeX Error: font not found"
  )

  expect_length(shown, 1)
  expect_match(shown[[1]]$ui, "could not be created in PDF format", fixed = TRUE)
  expect_equal(shown[[1]]$type, "error")
  # An error stays on the screen until the visitor closes it
  expect_null(shown[[1]]$duration)

  # No language is known yet
  expect_message(report_failed(simpleError("x"), "html", NULL), "language: unknown")
})

test_that("a report that can not be created is explained and does not end the session", {
  # The report needs pandoc, and the pdf also LaTeX and fonts, which a server may
  # not have. The download stops and the preview must not end the session.
  notifications <- character()
  logged <- character()
  local_mocked_bindings(
    showNotification = function(ui, ...) notifications <<- c(notifications, ui),
    .package = "shiny"
  )
  # render_report() belongs to the app, not to shiny
  local_mocked_bindings(render_report = function(...) stop("simulated LaTeX failure"))
  # The module reads the type of the checklist from the golem options, which a test
  # session does not have
  local_mocked_bindings(
    get_golem_options = function(which = NULL) list(short_checklist = FALSE)[[which]],
    .package = "golem"
  )

  withCallingHandlers(
    shiny::testServer(
      mod_report_server,
      args = list(
        checklist = long,
        answers = shiny::reactive(report_answers()),
        language_code = shiny::reactive("en")
      ),
      {
        session$setInputs(save_as = "pdf", generatereport = 0)

        # The download stops with the error, so no file is sent
        expect_error(output$report, "simulated LaTeX failure")

        # The preview shows the message and the session goes on
        session$setInputs(preview = 1)
        session$setInputs(save_as = "html")
        session$setInputs(preview = 2)
      }
    ),
    message = function(m) {
      logged <<- c(logged, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  # One message for the download and one for each of the two previews
  expect_length(notifications, 3)
  expect_match(notifications[[1]], "PDF format", fixed = TRUE)
  expect_match(notifications[[3]], "HTML format", fixed = TRUE)
  expect_equal(sum(grepl("Report could not be created", logged, fixed = TRUE)), 3)
})
