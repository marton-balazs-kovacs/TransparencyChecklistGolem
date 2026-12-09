# Some items of the checklist are shown only after another item was answered in a
# certain way (the `Depends` field of the question files). In the browser this is a
# conditionalPanel() with a JavaScript condition that dep_ns() writes, in the report
# it is an R expression that composeQuestions() evaluates. These tests do not run a
# browser: they check that both are made from conditions that point to real items
# and real answers, so that a typo or a renamed item does not hide an item without
# a sign.

checklists <- function() list(long = long, short = short)

# Every item of a checklist, in a flat list
checklist_items <- function(checklist) {
  unlist(lapply(checklist$sectionsList, function(section) section$Questions), recursive = FALSE)
}

# The items that are shown only after another item was answered
dependent_items <- function(checklist) {
  Filter(function(item) !is.null(item$Depends), checklist_items(checklist))
}

# The ids and answers that a condition compares, e.g. ".ind_1 == 'Yes'" gives
# ind_1 and Yes
condition_parts <- function(condition) {
  ids <- regmatches(condition, gregexpr("ind_\\d+", condition))[[1]]
  values <- regmatches(condition, gregexpr("'[^']*'", condition))[[1]]
  list(ids = ids, values = gsub("^'|'$", "", values))
}

# The values that an answer type stores (the names of the answerList are the labels)
stored_values <- function(checklist, answer_type) {
  unlist(checklist$answerList[[answer_type]], use.names = FALSE)
}

test_that("the checklists have conditional items", {
  # Without this the tests below would pass without checking anything
  for (name in names(checklists())) {
    expect_gt(length(dependent_items(checklists()[[name]])), 0)
  }
})

test_that("every condition points to an earlier item and to an answer that it has", {
  for (name in names(checklists())) {
    checklist <- checklists()[[name]]
    items <- checklist_items(checklist)
    names_of_items <- vapply(items, function(item) if (is.null(item$Name)) NA_character_ else item$Name, character(1))
    problems <- character()

    for (position in seq_along(items)) {
      item <- items[[position]]
      if (is.null(item$Depends)) next

      condition <- condition_parts(item$Depends)
      pairs <- regmatches(item$Depends, gregexpr("ind_\\d+\\s*==\\s*'[^']*'", item$Depends))[[1]]
      label <- sprintf("%s: %s", name, item$Depends)

      # Every id comes with an answer: nothing is left over in a condition that is
      # not a comparison of an item with an answer
      if (length(pairs) != length(condition$ids) || length(pairs) != length(condition$values)) {
        problems <- c(problems, paste("not a list of comparisons of an item with an answer:", label))
        next
      }

      for (pair in pairs) {
        id <- sub("\\s*==.*$", "", pair)
        value <- gsub("^.*==\\s*'|'$", "", pair)
        target <- match(id, names_of_items)

        if (is.na(target)) {
          problems <- c(problems, sprintf("%s: there is no item %s", label, id))
        } else if (target >= position) {
          problems <- c(problems, sprintf("%s: %s does not come before the item that depends on it", label, id))
        } else if (!value %in% stored_values(checklist, items[[target]]$AnswerType)) {
          problems <- c(problems, sprintf("%s: '%s' is not an answer of %s", label, value, id))
        }
      }
    }

    expect(
      length(problems) == 0,
      paste0("Problems with the conditions of the ", name, " checklist:\n", paste0("  - ", unique(problems), collapse = "\n"))
    )
  }
})

test_that("dep_ns() translates every part of every condition", {
  for (name in names(checklists())) {
    for (item in dependent_items(checklists()[[name]])) {
      # Only these parts are known to dep_ns(); anything else (!=, parentheses,
      # %in%) would be dropped from the condition without an error
      leftover <- gsub("ind_\\d+|'[^']*'|&&|==|\\|\\|", "", item$Depends)
      expect_match(leftover, "^[\\s.]*$", perl = TRUE, info = paste(name, item$Depends))

      translated <- dep_ns(item$Depends, id = "sections")
      expect_equal(
        lengths(regmatches(translated, gregexpr("input\\['sections-ind_\\d+'\\]", translated))),
        length(condition_parts(item$Depends)$ids),
        info = paste(name, item$Depends)
      )
      # The answers and the operators are kept
      expect_equal(
        gsub("input\\['sections-ind_\\d+'\\]", "ind", translated),
        gsub("ind_\\d+", "ind", sub("^\\.", "", gsub(" \\.", " ", item$Depends))),
        info = paste(name, item$Depends)
      )
    }
  }
})

test_that("the page has one condition for every conditional item, and it points to an input of the page", {
  decode <- function(x) {
    x <- gsub("&#39;", "'", x, fixed = TRUE)
    x <- gsub("&amp;", "&", x, fixed = TRUE)
    gsub("&quot;", "\"", x, fixed = TRUE)
  }

  for (name in names(checklists())) {
    checklist <- checklists()[[name]]
    html <- as.character(htmltools::renderTags(mod_sections_ui("sections", checklist = checklist))$html)

    conditions <- decode(regmatches(html, gregexpr('data-display-if="[^"]*"', html))[[1]])
    conditions <- sub('^data-display-if="', "", sub('"$', "", conditions))
    conditions <- conditions[conditions != "true"]

    expected <- vapply(dependent_items(checklist), function(item) dep_ns(item$Depends, id = "sections"), character(1))
    expect_equal(sort(conditions), sort(unname(expected)), info = name)

    # The input that a condition reads has to be on the page, otherwise the item
    # is never shown. The ids of the page are the ones of the rendered html.
    ids <- sub('^\\sid="', "", sub('"$', "", regmatches(html, gregexpr('\\sid="[^"]*"', html))[[1]]))
    read <- unique(unlist(regmatches(conditions, gregexpr("(?<=input\\[')[^']+(?='\\])", conditions, perl = TRUE))))
    expect_gt(length(read), 0)
    expect_setequal(intersect(read, ids), read)
  }
})

test_that("the report shows a conditional item exactly when its condition is met", {
  suppressWarnings({
    for (name in names(checklists())) {
      checklist <- checklists()[[name]]
      items <- checklist_items(checklist)
      all_names <- unlist(lapply(items, function(item) item$Name))

      # Nothing answered the way the conditions want: no conditional item is shown
      none <- stats::setNames(as.list(rep("No", length(all_names))), all_names)
      # Every item answered the way the conditions want
      wanted <- none
      for (item in dependent_items(checklist)) {
        parts <- regmatches(item$Depends, gregexpr("ind_\\d+\\s*==\\s*'[^']*'", item$Depends))[[1]]
        for (pair in parts) {
          wanted[[sub("\\s*==.*$", "", pair)]] <- gsub("^.*==\\s*'|'$", "", pair)
        }
      }
      # The comments have no answer options
      for (item in items) {
        if (item$Type == "comment" || item$Label == "Explain") {
          none[[item$Name]] <- "text"
          wanted[[item$Name]] <- "text"
        }
      }

      for (item in dependent_items(checklist)) {
        if (item$Type == "text") next
        hidden <- composeQuestions(item, answers = none, language_code = "en", save_as = "html", answerList = checklist$answerList)
        shown <- composeQuestions(item, answers = wanted, language_code = "en", save_as = "html", answerList = checklist$answerList)
        expect_equal(hidden, "", info = paste(name, item$Name, "should be hidden"))
        expect_match(shown, "\\S", info = paste(name, item$Name, "should be shown"))
      }
    }
  })
})
