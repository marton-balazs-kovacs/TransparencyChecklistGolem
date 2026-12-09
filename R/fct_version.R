#' Version of the app
#'
#' @description The version in the DESCRIPTION file of the package that is running.
#' It is shown in the About window and in the message that the app gives when a
#' report can not be created, so a deployed copy can be told from an older one.
#' Raise it in DESCRIPTION (and tag the release in git) whenever a new version is
#' deployed.
#'
#' @return The version as a string, e.g. "0.1.0".
#'
#' @noRd
app_version <- function() {
  as.character(utils::packageVersion("TransparencyChecklistGolem"))
}
