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

# All the tags of a ui (the tag itself and everything inside it) as a flat list
html_tags <- function(x) {
  found <- list()
  visit <- function(node) {
    if (is.function(node)) node <- htmltools::as.tags(node)
    if (inherits(node, "shiny.tag")) {
      found[[length(found) + 1L]] <<- node
      visit(node$children)
    } else if (is.list(node)) {
      for (child in node) visit(child)
    }
  }
  visit(x)
  found
}

# The text inside a tag, including the text of the tags inside it
tag_text <- function(node) {
  if (inherits(node, "shiny.tag")) {
    node <- node$children
  }
  if (is.list(node)) {
    return(trimws(paste(vapply(node, tag_text, character(1)), collapse = " ")))
  }
  if (is.character(node)) trimws(paste(node, collapse = " ")) else ""
}

test_that("every input of the app ui has a name and every label belongs to an input", {
  # A radio button whose label points to an id that does not exist can not be
  # selected by clicking its text, and a screen reader can not read its name. The
  # inputs are named by the question that is written next to them: the widgets
  # point to it with aria-labelledby, see question_label_id().
  for (short_checklist in c(FALSE, TRUE)) {
    checklist <- if (short_checklist) "short" else "long"
    ui <- with_golem_options(
      list(
        short_checklist = short_checklist,
        checklist = if (short_checklist) short else long
      ),
      app_ui()
    )
    tags <- html_tags(ui)

    ids <- vapply(tags, function(tag) if (is.null(tag$attribs[["id"]])) NA_character_ else tag$attribs[["id"]], character(1))
    by_id <- stats::setNames(tags[!is.na(ids)], ids[!is.na(ids)])
    is_control <- vapply(tags, function(tag) tag$name %in% c("input", "select", "textarea"), logical(1))
    is_hidden <- vapply(tags, function(tag) identical(tag$attribs[["type"]], "hidden"), logical(1))
    controls <- tags[is_control & !is_hidden]
    labels <- Filter(function(tag) tag$name == "label", tags)

    # Make sure that the test really found the inputs of the checklist
    expect_gt(length(controls), 10)
    expect_gt(length(labels), 10)

    problems <- character()

    for (label in labels) {
      target <- label$attribs[["for"]]
      description <- paste0("<label for=\"", target, "\">", substr(tag_text(label), 1, 40), "</label>")

      if (tag_text(label) == "") {
        problems <- c(problems, paste("a label without text:", description))
      }
      if (!is.null(target) && !(target %in% names(by_id) && by_id[[target]]$name %in% c("input", "select", "textarea"))) {
        problems <- c(problems, paste("a label that does not point to an input:", description))
      }
    }

    # The name of an element is a label that points to it, or the elements it is
    # labelled by. The elements of the labelled-by ids have to exist and to have text.
    label_targets <- unlist(lapply(labels, function(label) if (tag_text(label) != "") label$attribs[["for"]]))
    named <- function(tag) {
      id <- tag$attribs[["id"]]
      if (!is.null(id) && id %in% label_targets) {
        return(TRUE)
      }
      labelled_by <- tag$attribs[["aria-labelledby"]]
      referenced <- strsplit(if (is.null(labelled_by)) "" else labelled_by, "\\s+")[[1]]
      length(referenced) > 0 && all(vapply(
        referenced,
        function(reference) reference %in% names(by_id) && tag_text(by_id[[reference]]) != "",
        logical(1)
      ))
    }
    radio_groups <- Filter(function(tag) identical(tag$attribs[["role"]], "radiogroup"), tags)
    expect_gt(length(radio_groups), 5)

    for (tag in c(controls, radio_groups)) {
      if (!named(tag)) {
        problems <- c(problems, paste0("has no name: <", tag$name, " id=\"", tag$attribs[["id"]], "\" ", tag$attribs[["type"]], ">"))
      }
    }

    expect(
      length(problems) == 0,
      paste0(
        "Problems with the labels of the inputs (", checklist, " checklist):\n",
        paste0("  - ", utils::head(unique(problems), 15), collapse = "\n"),
        if (length(unique(problems)) > 15) paste0("\n  ... and ", length(unique(problems)) - 15, " more") else ""
      )
    )
  }
})

test_that("the answer options of the ui come from the checklist that is built", {
  # The options used to be read from the long checklist whichever checklist was
  # started, so a change in the answers of the short checklist did not show up
  modified <- short
  names(modified$answerList$YesNo)[1] <- "Certainly yes"

  render <- function(checklist) {
    as.character(htmltools::renderTags(mod_sections_ui("sections", checklist = checklist))$html)
  }
  expect_match(render(modified), ">Certainly yes<", fixed = TRUE)
  expect_false(grepl("Certainly yes", render(short), fixed = TRUE))

  # A call without the answers fails instead of using the options of another checklist
  expect_error(
    switchButtons(list(Name = "x", Type = "radio", AnswerType = "YesNo")),
    "answerList"
  )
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

test_that("every empty text box tells what to write, in the language of the page", {
  # The explanation box used to have a placeholder that was not a text of the
  # checklist ("bla"), and later none at all
  for (checklist in list(long, short)) {
    html <- as.character(htmltools::renderTags(mod_sections_ui("sections", checklist = checklist))$html)
    boxes <- regmatches(html, gregexpr("<textarea[^>]*>", html))[[1]]

    expect_gt(length(boxes), 1)
    for (box in boxes) {
      # The placeholder is the text of the checklist, and the browser translates it
      placeholder <- sub('^.*\\splaceholder="([^"]*)".*$', "\\1", box)
      expect_true(grepl("placeholder=", box, fixed = TRUE), info = box)
      expect_match(box, paste0('data-i18n="[placeholder]', placeholder, '"'), fixed = TRUE)
    }
    expect_true(any(grepl(checklist$answerList$Explain, boxes, fixed = TRUE)))
  }
})
