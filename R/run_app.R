#' Run the Shiny Application
#'
#' @param short_checklist Whether to create the app for the long or the short checklist
#' @inheritParams shiny::shinyApp
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options 
run_app <- function(
  onStart = NULL,
  options = list(), 
  enableBookmarking = NULL,
  uiPattern = "/",
  short_checklist = FALSE
) {
  
  # The structure of the application, read from the .json files (R/sysdata.rda)
  if (short_checklist) {
    checklist <- short
  } else {
    checklist <- long
  }
  
  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options, 
      enableBookmarking = enableBookmarking, 
      uiPattern = uiPattern
    ), 
    golem_opts = list(
      short_checklist = short_checklist,
      checklist = checklist
    )
  )
}
