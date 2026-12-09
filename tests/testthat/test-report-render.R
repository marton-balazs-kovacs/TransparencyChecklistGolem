# Render the report for real, so that a text that breaks the document (for
# example a backslash in a translation, which LaTeX reads as a command) is found
# before the app is deployed.

# Render the report into a new temporary directory, and return the path of the
# output file and its size. The directory is always removed.
render_test_report <- function(language, save_as, extension) {
  directory <- tempfile("report")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))

  # A missing translation does not stop the report, it uses the English text and
  # gives a warning (see server_translate()). The report has to be complete in
  # every language, so a warning here is a failure.
  expect_no_warning(
    rmd <- composeRmd(
      answers = report_answers(),
      sectionsList = long$sectionsList,
      headList = long$headList,
      answerList = long$answerList,
      language_code = language,
      save_as = save_as,
      short_checklist = FALSE
    )
  )
  writeLines(rmd, file.path(directory, "report.Rmd"))

  output <- file.path(directory, paste0("report.", extension))
  # LaTeX reports warnings about the fixed header of the report (for example from
  # xeCJK and nameref) as R warnings. They are not problems, a LaTeX error still
  # stops the rendering with an error.
  tryCatch(
    suppressWarnings(
      rmarkdown::render(
        file.path(directory, "report.Rmd"),
        output_file = output,
        quiet = TRUE,
        envir = new.env(parent = globalenv())
      )
    ),
    error = function(e) {
      # The directory is removed, so show the first LaTeX error and the line
      # where it happened instead of the path of the log file
      log <- file.path(directory, "report.log")
      lines <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
      first_error <- grep("^!", lines)[1]
      details <- if (is.na(first_error)) character() else lines[first_error:min(first_error + 2, length(lines))]
      stop(paste(c(conditionMessage(e), details), collapse = "\n"), call. = FALSE)
    }
  )

  list(
    exists = file.exists(output),
    size = file.size(output),
    # A pdf file starts with "%PDF"
    start = if (file.exists(output)) rawToChar(readBin(output, "raw", 4)) else NA_character_
  )
}

test_that("the report is rendered in every output format", {
  skip_if_not(rmarkdown::pandoc_available(), "pandoc is not available")

  extensions <- c(word = "docx", rtf = "rtf", html = "html")

  # Languages with a different script (the pdf output is tested below, it needs
  # a LaTeX installation)
  for (language in c("en", "he", "zh")) {
    for (save_as in names(extensions)) {
      report <- render_test_report(language, save_as, extensions[[save_as]])

      expect_true(report$exists, info = paste(language, save_as))
      expect_gt(report$size, 1000)
    }
  }
})

# The pdf is compiled by xelatex with fonts that are installed on the computer
# (see the header in composeRmd()). The test is skipped where they are not
# available, for example on GitHub, so run it on your computer before a
# deployment. It takes a few minutes.
test_that("the report is rendered as pdf in languages with different scripts", {
  skip_if_not(rmarkdown::pandoc_available(), "pandoc is not available")
  skip_if(Sys.which("xelatex") == "", "xelatex is not available")
  skip_if(
    Sys.which("fc-list") == "" ||
      !any(grepl("FreeSerif", system2("fc-list", stdout = TRUE, stderr = FALSE), fixed = TRUE)),
    "the FreeSerif font is not installed"
  )

  languages <- c(
    en = "Latin",
    he = "Hebrew, right to left",
    ar = "Arabic, right to left",
    fa = "Persian, right to left",
    ru = "Cyrillic",
    zh = "Chinese",
    ko = "Korean"
  )

  for (language in names(languages)) {
    # The languages that are written from right to left are compiled with lualatex
    if (pdf_settings(language)$engine == "lualatex" && Sys.which("lualatex") == "") {
      next
    }
    report <- tryCatch(render_test_report(language, "pdf", "pdf"), error = function(e) e)

    if (inherits(report, "error")) {
      fail(sprintf("%s (%s): %s", language, languages[[language]], conditionMessage(report)))
      next
    }

    expect_true(report$exists, info = language)
    expect_gt(report$size, 1000)
    expect_equal(report$start, "%PDF", info = language)
  }
})
