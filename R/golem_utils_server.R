#' Inverted versions of in, is.null and is.na
#' 
#' @noRd
#' 
#' @examples
#' 1 %not_in% 1:10
#' not_null(NULL)
`%not_in%` <- Negate(`%in%`)

not_null <- Negate(is.null)

not_na <- Negate(is.na)

#' Removes the null from a vector
#' 
#' @noRd
#' 
#' @example 
#' drop_nulls(list(1, NULL, 2))
drop_nulls <- function(x){
  x[!sapply(x, is.null)]
}

#' If x is `NULL`, return y, otherwise return x
#' 
#' @param x,y Two elements to test, one potentially `NULL`
#' 
#' @noRd
#' 
#' @examples
#' NULL %||% 1
"%||%" <- function(x, y){
  if (is.null(x)) {
    y
  } else {
    x
  }
}

#' If x is `NA`, return y, otherwise return x
#' 
#' @param x,y Two elements to test, one potentially `NA`
#' 
#' @noRd
#' 
#' @examples
#' NA %||% 1
"%|NA|%" <- function(x, y){
  if (is.na(x)) {
    y
  } else {
    x
  }
}

#' Typing reactiveValues is too long
#' 
#' @inheritParams reactiveValues
#' @inheritParams reactiveValuesToList
#' 
#' @noRd
rv <- function(...) shiny::reactiveValues(...)
rvtl <- function(...) shiny::reactiveValuesToList(...)

#' Add namespace to dependencies in json
#'
#' @param dependency The condition under which a question is shown, as written in
#'   the `Depends` field of the json file, e.g. `".ind_1 == 'Yes'"`.
#' @param id The id of the module. It is added to the ids of the items in the
#'   condition, because the inputs of a module are namespaced.
#'
#' @return The condition as a string that can be used in a `conditionalPanel()`.
dep_ns <- function(dependency, id) {
  depends <- stringr::str_extract_all(
    string = dependency, 
    pattern = "(ind_\\d*)|\\'(.*?)\\'|&&|==|\\|\\|",
    simplify = TRUE
  )[1,]
  
  depends <- ifelse(
    stringr::str_detect(depends, "ind_"),
    paste0("['", shiny::NS(id, depends), "']"),
    depends
    )
  
  depends <- stringr::str_c(depends, collapse = " ")
  
  depends <- gsub(pattern = "\\[", replacement = "input[", depends)
  
  return(depends)
}
