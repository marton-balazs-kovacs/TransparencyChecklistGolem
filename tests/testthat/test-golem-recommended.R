# app_ui() reads the checklist and its type from the golem options, which
# run_app() sets when the app starts
with_golem_options <- function(options, code) {
  previous <- shiny::getShinyOption("golem_options")
  shiny::shinyOptions(golem_options = options)
  on.exit(shiny::shinyOptions(golem_options = previous))
  force(code)
}

test_that("app ui", {
  # mod_language_ui() downloads the list of the languages, the test should not
  # depend on the network
  downloads <- 0
  local_mocked_bindings(
    read_json = function(...) {
      downloads <<- downloads + 1
      list(English = "en")
    },
    .package = "jsonlite"
  )

  for (short_checklist in c(FALSE, TRUE)) {
    ui <- with_golem_options(
      list(
        short_checklist = short_checklist,
        checklist = if (short_checklist) short else long
      ),
      app_ui()
    )
    golem::expect_shinytaglist(ui)
  }

  # Make sure that the download was really replaced
  expect_equal(downloads, 2)

  # Check that formals have not been removed
  fmls <- formals(app_ui)
  for (i in c("request")){
    expect_true(i %in% names(fmls))
  }
})

test_that("app server", {
  server <- app_server
  expect_type(server, "closure")
  # Check that formals have not been removed
  fmls <- formals(app_server)
  for (i in c("input", "output", "session")){
    expect_true(i %in% names(fmls))
  }
})

# Configure this test to fit your need
test_that(
  "app launches",{
    golem::expect_running(sleep = 5)
  }
)
