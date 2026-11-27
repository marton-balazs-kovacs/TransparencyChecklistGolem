#' Translatable widgets
#' 
#' @description Some widgets are not translatable by the current implementation if i18n in Shiny.
#' These functions hard code html for these widgets with translatable options.
#'
#' @name translatable_widgets
#' @keywords internal
NULL

#' Translatable picker input
#'
#' @description This function hard codes html for shinyWidgets::pickerInput with translatable options
#'
#' @param inputId The input slot that will be used to access the value.
#' @param choices A named vector of the values and the labels. The names are the translation keys of the labels.
pickerInputTranslatable <- function(inputId, choices) {
  options <- list()
  for(i in seq_along(choices)) {
    options[[i]] <- tags$option(value = choices[i], names(choices[i])) |> with_i18n(names(choices[i]))
  }
  
  div(
    class = "form-group shiny-input-container",
    tags$label(
      class = "control-label",
      `for` = inputId
    ),
    tags$select(
      id = inputId,
      class = "form-control",
      HTML('<option value="" disabled selected data-i18n="Please select an option">Please select an option</option>'),
      options
    )
  )
}

#' Translatable radio buttons
#'
#' @description This function hard codes html for shiny::radioButtons with translatable options
#'
#' @inheritParams pickerInputTranslatable
radioButtonTranslatable <- function(inputId, choices) {
  div(id = inputId, class = "form-group shiny-input-radiogroup shiny-input-container", role = "radiogroup", `aria-labelledby` = sprintf("%s-label", inputId),
      tags$label(class = "control-label", id = sprintf("%s-label", inputId), `for` = inputId),
      radioButtonTranslatableOptions(choices, inputId))
}

radioButtonTranslatableOptions <- function(choices, inputId) {
  options <- list()
  for(i in seq_along(choices)) {
    options[[i]] <- radioButtonTranslatableOption(choices[i], inputId)
  }
  
  div(class = "shiny-options-group", options)
}

radioButtonTranslatableOption <- function(choice, inputId) {
  div(class = "radio-inline",
      tags$input(type = "radio", name = inputId, value = choice),  
      # |> with_i18n(
      #   names(choice),
      #   attribute = "value"
      #   ),
      tags$label(
        names(choice),
        `for` = names(choice)
      ) |> 
        with_i18n(names(choice))
      
  )
}

#' Translatable text area
#'
#' @description This function hard codes html for shiny::textAreaInput with translatable options
#'
#' @inheritParams pickerInputTranslatable
#' @param rows The number of rows of the text area.
textAreaInputTranslatable <- function(inputId, rows) {
  div(class = "form-group shiny-input-container",
      tags$label(class = "control-label", id = sprintf("%s-label", inputId), `for` = inputId),
      tags$textarea(class = "form-control", id = inputId, rows = rows)
  )
}