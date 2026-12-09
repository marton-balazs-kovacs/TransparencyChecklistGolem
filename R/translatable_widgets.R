#' Translatable widgets
#' 
#' @description Some widgets are not translatable by the current implementation if i18n in Shiny.
#' These functions hard code html for these widgets with translatable options.
#'
#' @name translatable_widgets
#' @keywords internal
NULL

#' Id of the element that holds the question text of an input
#'
#' @description The widgets below do not have a label of their own, the question
#' is written next to them (see `customButton()`). The question text gets this id
#' and the widget points to it with `aria-labelledby`, so a screen reader reads the
#' question as the name of the input. Both sides call this function, so they agree.
#'
#' @param inputId The (namespaced) id of the input.
#' @noRd
question_label_id <- function(inputId) {
  sprintf("%s-label", inputId)
}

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
    tags$select(
      id = inputId,
      class = "form-control",
      `aria-labelledby` = question_label_id(inputId),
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
  div(id = inputId, class = "form-group shiny-input-radiogroup shiny-input-container", role = "radiogroup", `aria-labelledby` = question_label_id(inputId),
      radioButtonTranslatableOptions(choices, inputId))
}

radioButtonTranslatableOptions <- function(choices, inputId) {
  options <- list()
  for(i in seq_along(choices)) {
    options[[i]] <- radioButtonTranslatableOption(choices[i], inputId, i)
  }
  
  div(class = "shiny-options-group", options)
}

radioButtonTranslatableOption <- function(choice, inputId, index) {
  # The label points to the id of its radio button, so a click on the text selects it
  optionId <- sprintf("%s-option-%d", inputId, index)

  div(class = "radio-inline",
      tags$input(type = "radio", name = inputId, id = optionId, value = choice),
      # |> with_i18n(
      #   names(choice),
      #   attribute = "value"
      #   ),
      tags$label(
        names(choice),
        `for` = optionId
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
#' @param placeholder The English text shown in the empty text area, which the
#'   browser translates. `NULL` for no placeholder.
textAreaInputTranslatable <- function(inputId, rows, placeholder = NULL) {
  textarea <- tags$textarea(class = "form-control", id = inputId, rows = rows, `aria-labelledby` = question_label_id(inputId))

  if (!is.null(placeholder)) {
    textarea <- textarea |>
      htmltools::tagAppendAttributes(placeholder = placeholder) |>
      with_i18n(placeholder, attribute = "placeholder")
  }

  div(class = "form-group shiny-input-container", textarea)
}