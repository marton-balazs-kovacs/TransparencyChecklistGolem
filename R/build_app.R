#' Functions to create the HTML structure of the shiny app dynamically
#'
#'These functions, first, read the header and the questions sections content and structure
#'from the appropriate internal datafile depending on whether a long or short checklist
#'is being built. Second, they create the HTML DOM tree dynamically when they called. To
#'save computing power we use them only once on app start.
#'
#' @section Warning: The dynamically created HTML element ids should be namespaced
#'   in order to reach their inputs from the server side of the modules.
#'
#' @param section One section of the checklist, as read from the json file.
#' @param id The id of the module that the inputs belong to.
#' @param answers Answers to start with, or `NULL`.
#' @param answerList The answer options of the checklist that is built: the
#'   `Answers` of the json file.
#' 
renderSection <- function(section, id = NULL, answers = NULL, answerList){
  # creates a tab ( can be changed to a fluidrow if we do not want tabs)
  
  tabPanel(
    title = with_i18n(section$Name, section$Name), 
    value = section$Value, 
    icon  = tags$i(class = paste0("icon", section$Value, " fa fa-eye")),
    br(),
    # create the header and an initial info about the section
    fluidRow(column(1),
             column(10,
                    if(!is.null(section$Label)) {
                      strong(with_i18n(section$Label, section$Label))
                      }
                    ),
             column(1)),

    # render all fields within this section
    lapply(section$Questions, customField, id = id, answers = answers, answerList = answerList),
    
    # a break line after each section
    fluidRow(hr())
  )
  
}

customField <- function(ind, id = NULL, answers = NULL, answerList){
  # if the input is not a question, it is assumed that it is some guidance text in between the items
  if(ind$Type == "text"){
    
    # the guidance text can itself be conditional
    if(is.null(ind$Depends)){
      fluidRow(column(1),
               column(10, br(), strong(with_i18n(ind$Label, ind$Label))),
               column(1))
    } else{
      # Add module id
      depends <- dep_ns(ind$Depends, id = id)
      
      conditionalPanel(condition = depends,
                       fluidRow(column(1), 
                                column(10, br(), strong(with_i18n(ind$Label, ind$Label))),
                                column(1))
                       )
    }
  } else { # render questions
    customButton(ind, id = id, answers = answers, answerList = answerList)
  }
}


customButton <- function(ind, id = NULL, answers = NULL, answerList){
    
  # Always display unconditional items  
  if(is.null(ind$Depends)){
    ind$Depends <- "true"
  } else { # or display depending on the state of the input
    # Add module id
    ind$Depends <- dep_ns(ind$Depends, id = id)

  }
  
  if(ind$Type != "comment"){ # when the item is not a comment, show the button in a 6:3:1 format (label:button:validation)
    
    fluidPage( # wrapping into another fluid page makes a slight indentation of the questions from the text fields
    conditionalPanel(condition = ind$Depends,
                     fluidRow(column(1),
                              # the id lets the input point to the question as its name, see question_label_id()
                              column(6, br(), with_i18n(tags$span(ind$Label, id = question_label_id(shiny::NS(id, ind$Name))), ind$Label)),#,
                                     #a(ind$href, href = ind$href, target = "_blank"),
                                     #ind$LabelEnd), # this makes the buttons appear horizontally aligned
                              # do not add ns here as it would duplicate ns tag in consequent calls
                              column(3, switchButtons(ind, id = id, answers = answers, answerList = answerList)), # create a standard shiny button
                              column(1, br(), # adds exclamation circle next to the item
                                     tags$div(
                                       id = shiny::NS(id, paste0("div", ind$Name, "Checker")),
                                       title = "This question needs to be answered.",
                                       tags$i(id = shiny::NS(id,  paste0(ind$Name, "Checker")),
                                              class = 'fa fa-exclamation-circle')
                                       ) |> with_i18n("This question needs to be answered.", attribute = "title")
                                     ),
                              column(1)
                     )
    )
    )
  } else { # when the item is a comment, show the commentary section as a standard textArea stretched over the width of the panel
      conditionalPanel(condition = ind$Depends,
                       fluidRow(column(1),
                                column(10, br(), strong(with_i18n(tags$span(ind$Label, id = question_label_id(shiny::NS(id, ind$Name))), ind$Label)), br(),
                                       tags$style(type = "text/css", "textarea {width:80%}"),
                                       tags$textarea(ifelse(is.null(answers[[ind$Name]]), "", answers[[ind$Name]]),
                                                     id = shiny::NS(id, ind$Name), placeholder = ind$AnswerType,
                                                     `aria-labelledby` = question_label_id(shiny::NS(id, ind$Name)),
                                                     rows = 5, class = "form-control") |> with_i18n(ind$AnswerType, attribute = "placeholder")
                                       ),
                                column(1)))
  }
}


switchButtons <- function(ind, id = NULL, answers = NULL, answerList){
  # Add module id
  ind$Name <- shiny::NS(id, ind$Name)
  
  # answerList is the one of the checklist that is being built (long or short), it
  # has no default on purpose so that a call without it fails instead of showing
  # the options of the other checklist
  # if the AnswerType is specified in the answerList object (from .json), the button options should be rendered from 
  # those options
  # otherwise, the AnswerType is passed directly to the options
  if(ind$AnswerType %in% names(answerList)){
    answerOptions <- answerList[[ind$AnswerType]]
  } else{ 
    answerOptions <- ind$AnswerType
  }
  
  # preserve selected values if translation was called
  answered <- ind$Name %in% names(answers)
  if(answered){
    selected <- answers[[ind$Name]]
  } else{
    selected <- NULL
  }
  
  # switch between different input types
  switch (ind$Type,
    "select"    = pickerInputTranslatable (inputId = ind$Name, choices = answerOptions),
    "radio"     = radioButtonTranslatable  (inputId = ind$Name, choices = answerOptions),
    "textInput" = textInput                (inputId = ind$Name, label = with_i18n(ind$Label, ind$Label)),
    "textArea"  = textAreaInputTranslatable(inputId = ind$Name, rows = 6, placeholder = answerList$Explain)
  )
}


getItemList <- function(sectionsList, all = TRUE, id = NULL){
  # Get list of question ids
  items <- unlist(
    sapply(sectionsList,
           function(section) {
             sapply(section$Questions, function(item) item$Name)
             }
           )
    )
  
  # Add module id
  items <- shiny::NS(id, items)
  
  if(all){
    return(items)
  } else {
    return(items[grep("ind", items)])
  }
}