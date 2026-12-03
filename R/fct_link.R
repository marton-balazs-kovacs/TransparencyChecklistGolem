#' Check whether a link can be reached
#'
#' @description Used to give feedback on the link to the project repository.
#' The check runs inside the R process that serves the visitors, and a host that
#' does not answer would block it (and every visitor that it serves) for minutes,
#' so the check gives up after `timeout` seconds. It does not matter whether the
#' link is wrong or only slow, the feedback is a hint and does not stop anyone.
#'
#' @param url The link.
#' @param timeout Seconds to wait for the connection, and for the whole check.
#' @param url_exists The function that does the check, to be replaced in tests.
#'
#' @return `TRUE` if the link answers, `FALSE` if not, if the check fails or gives
#' up, or if there is no link.
#'
#' @noRd
link_is_reachable <- function(url, timeout = 3, url_exists = RCurl::url.exists) {
  if (is.null(url) || length(url) != 1 || is.na(url) || !nzchar(url)) {
    return(FALSE)
  }

  isTRUE(tryCatch(
    url_exists(url, timeout = timeout, connecttimeout = timeout),
    error = function(e) FALSE
  ))
}
