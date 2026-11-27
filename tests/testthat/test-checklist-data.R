test_that("the internal checklist data matches the question files", {
  # R/sysdata.rda is a copy of the question files, it has to be rebuilt after a
  # change (data-raw/questions.R)
  rebuild <- function(file) {
    questions <- jsonlite::read_json(app_sys(file))
    list(
      headList = questions$Head,
      sectionsList = assign_id(questions$Sections),
      answerList = questions$Answers
    )
  }

  for (checklist in list(
    list(name = "long", data = long, file = "app/www/questions.json"),
    list(name = "short", data = short, file = "app/www/questionsShort.json")
  )) {
    difference <- all.equal(checklist$data, rebuild(checklist$file))
    expect(
      isTRUE(difference),
      paste0(
        "R/sysdata.rda is out of date for the ", checklist$name, " checklist, run data-raw/questions.R:\n",
        paste0("  - ", utils::head(difference, 5), collapse = "\n")
      )
    )
  }
})
