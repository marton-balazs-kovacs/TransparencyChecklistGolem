# app_ui() reads the checklist and its type from the golem options, which
# run_app() sets when the app starts
with_golem_options <- function(options, code) {
  previous <- shiny::getShinyOption("golem_options")
  shiny::shinyOptions(golem_options = options)
  on.exit(shiny::shinyOptions(golem_options = previous))
  force(code)
}

test_that("app ui", {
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

  # Check that formals have not been removed
  fmls <- formals(app_ui)
  for (i in c("request")){
    expect_true(i %in% names(fmls))
  }
})

test_that("no element id is used twice in the app ui", {
  # With two elements with the same id getElementById() returns the first one and
  # a label that points to the id is linked to the wrong element (the label of the
  # explanation box had the id of its textarea)
  for (short_checklist in c(FALSE, TRUE)) {
    ui <- with_golem_options(
      list(
        short_checklist = short_checklist,
        checklist = if (short_checklist) short else long
      ),
      app_ui()
    )
    html <- as.character(htmltools::renderTags(ui)$html)
    ids <- regmatches(html, gregexpr('\\sid="[^"]*"', html))[[1]]
    ids <- sub('^\\sid="', "", sub('"$', "", ids))

    # Make sure that the test really found the ids of the questions
    expect_gt(length(ids), 50)
    duplicated_ids <- unique(ids[duplicated(ids)])
    expect(
      length(duplicated_ids) == 0,
      paste0(
        "These ids are used by more than one element (",
        if (short_checklist) "short" else "long", " checklist):\n",
        paste0("  - ", duplicated_ids, collapse = "\n")
      )
    )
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
