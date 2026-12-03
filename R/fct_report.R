#' Render a report file
#'
#' @description The one place that calls rmarkdown to create the report, for the
#' download and for the preview. Creating a report needs pandoc, and for the pdf
#' format a LaTeX installation with fonts, so it can fail on a server that does not
#' have them. See `report_failed()` for what happens then.
#'
#' @param rmd_path Path of the Rmd file.
#' @param output_file Path of the file to create.
#'
#' @noRd
render_report <- function(rmd_path, output_file) {
  rmarkdown::render(
    rmd_path,
    output_file = output_file,
    envir = new.env(parent = globalenv())
  )
}

#' The message for the user when a report could not be created
#'
#' @param save_as The format of the report: "pdf", "html", "word" or "rtf".
#' @param version The version of the app.
#'
#' @return The text of the message, in English: it is not translated, like the
#' "Downloaded" notification.
#'
#' @noRd
report_error_text <- function(save_as, version = app_version()) {
  format <- switch(
    save_as,
    pdf = "PDF", html = "HTML", word = "Word", rtf = "RTF",
    save_as
  )
  advice <- if (identical(save_as, "pdf")) {
    "Please try the Word or the HTML format instead."
  } else {
    "Please try another format."
  }

  paste0(
    "The report could not be created in ", format, " format. ", advice,
    " If the problem remains, please tell us about it using the feedback form",
    " in the About window (app version ", version, ")."
  )
}

#' What to do when a report could not be created
#'
#' @description The app is often deployed where its logs can not be read, so the
#' visitor is told what happened and what to try, and the reason is written to the
#' server log for whoever can see it. Without this the visitor sees only a failed
#' download, and an error in the preview ends the whole session.
#'
#' @param error The error condition.
#' @param save_as The format of the report.
#' @param language_code The language of the report.
#'
#' @noRd
report_failed <- function(error, save_as, language_code = NULL) {
  message(
    "Report could not be created (format: ", save_as,
    ", language: ", if (is.null(language_code)) "unknown" else language_code,
    ", app version: ", app_version(), "): ", conditionMessage(error)
  )

  shiny::showNotification(
    report_error_text(save_as),
    type = "error",
    duration = NULL
  )

  invisible()
}
