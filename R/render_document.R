#' Helper functions to generate the RMD file
#' 
#' @description 
#' These functions help to generate the output rmarkdown file containing the filled out
#' Transparency Checklist as a string without a template on the fly.
#'
#' @param answers The answers of the visitor: a named list of the inputs of the page.
#' @param sectionsList The sections of the checklist.
#' @param headList The items of the header of the checklist.
#' @param answerList The answer options of the checklist: the `Answers` of the json
#'   file.
#' @param language_code The code of the language of the report, e.g. `"en"`.
#' @param save_as The format of the report: `"pdf"`, `"html"`, `"word"` or `"rtf"`.
#' @param short_checklist Whether the report is made for the short checklist.
#' @param section One section of the checklist.
#' @param question One question of the checklist.
#'
#' @name render_document
#' @aliases NULL
NULL

#' Language and fonts of the pdf report
#'
#' @description
#' The pdf is compiled with xelatex, with Chinese as the main language of the
#' document so that the Chinese and Korean texts get the right line breaking. This
#' is not good for the languages that are written from right to left. With Chinese
#' as the main language the letters of Arabic, Persian and Hebrew are not joined
#' and the words are in the wrong order, and a text in Latin script inside them is
#' turned around. These languages are compiled with lualatex instead, which
#' orders mixed text correctly, with the language of the report as the main
#' language and the script of the language for the font.
#'
#' @param language_code The code of the language of the report, e.g. `"fa"`.
#'
#' @return A list with the `engine`, the `header_includes` and the
#'   `language_lines` of the YAML header of the report.
#' @noRd
pdf_settings <- function(language_code) {
  rtl_scripts <- c(ar = "Arabic", fa = "Arabic", he = "Hebrew")

  if (language_code %in% names(rtl_scripts)) {
    return(list(
      engine = "lualatex",
      header_includes = paste0("  - \\babelfont{rm}[Script=", rtl_scripts[[language_code]], "]{FreeSerif}"),
      language_lines = "dir: rtl"
    ))
  }

  list(
    engine = "xelatex",
    header_includes = paste(
      "  - \\usepackage{ctex}",
      "  - \\setCJKmainfont{Noto Serif CJK SC}",
      "  - \\usepackage{fontspec}",
      "  - \\setmainfont{FreeSerif}",
      "  - \\newfontfamily\\arabicfont{FreeSerif}",
      "  - \\newfontfamily\\cyrillicfont{FreeSerif}",
      "  - \\newfontfamily\\hebrewfont{FreeSerif}",
      "  - \\newfontfamily\\greekfont{FreeSerif}",
      "  - \\newfontfamily\\hangulfont{Noto Serif CJK KR}",
      sep = "\n"
    ),
    language_lines = "babel-lang: chinese-simplified"
  )
}

#' @rdname render_document
composeRmd <- function(answers = NULL, sectionsList = NULL, headList = NULL, answerList = NULL, language_code = NULL, save_as = "pdf", short_checklist = NULL){
  # Get subtitle based on short or long checklist
  subtitle <- ifelse(short_checklist, "Transparency Report 1.0 (short, 12 items)", "Transparency Report 1.0 (full, 36 items)")
  # The language and the fonts of the pdf, see pdf_settings()
  pdf <- pdf_settings(language_code)
  # First, we create the YAML header of the rmd file (be carefully about indentation, can automatically generate another header which screws everything)
  headYaml <- stringr::str_glue(
"---
title: '{study_title}'
subtitle: '{sub_title}'
author: '{author_names}'
date: '{format(Sys.time(), '%d/%m/%Y')}'
header-includes:
{pdf$header_includes}
lang: {language_code}
output: 
  {paste0(save_as, '_document')}:
    {ifelse(save_as == 'pdf', paste0('latex_engine: ', pdf$engine), 'default')}
{pdf$language_lines}
---

{corr_author_label}: [{corresponding_email}]({corresponding_email})
  
{link_label}: [{link_to_rep}]({link_to_rep})
",
save_as = save_as,
study_title = ifelse(answers$studyTitle == "", server_translate("Untitled", language_code), answers$studyTitle),
sub_title = server_translate(subtitle, language_code),
author_names =  answers$authorNames,
corresponding_email = answers$correspondingEmail,
link_to_rep = answers$linkToRepository,
language_code = language_code,
corr_author_label = server_translate("Corresponding author's email address", language_code),
link_label = server_translate("Link to Project Repository", language_code)
)
  
  # fill in answers with "not answered" - important for generating the files
  bundleQuestions <- getItemList(sectionsList)
  not.answered <- !bundleQuestions %in% names(answers)
  notAnsweredLabel <- server_translate("Not answered", language_code)
  answers[bundleQuestions[not.answered]] <- notAnsweredLabel
  # The label is already translated. Remember which answers it stands for, so that
  # composeQuestions() does not translate it again as if it was a stored answer
  attr(answers, "not_answered") <- bundleQuestions[not.answered]

  # We create sections of the rmd file
  sections <- sapply(sectionsList, composeSections, answers = answers, language_code = language_code, save_as = save_as, answerList = answerList)
  
  references <- renderReferences(language_code = language_code)
  # combine everything together
  rmd <- paste(c(headYaml, sections, references), collapse = "\n")
  
  # print created document for testing purposes
  # print(rmd)
  
  rmd
}

#' @rdname render_document
composeSections <- function(section, answers = NULL, language_code = NULL, save_as, answerList = NULL){
  # Creating a section
  # \\section{&SectionName}
  # First, we sketch the outline of the section
  body <- stringr::str_glue(
"

## &SectionName

**&SectionLabel**


&Questions

{ifelse(save_as == 'pdf', '&escape&newpage', '***')}
",
save_as = save_as
)
  # Generate the individual questions and their answers
  questions <- sapply(section$Questions, composeQuestions, answers = answers, language_code = language_code, save_as = save_as, answerList = answerList)
  
  # Fill in the section Name, the text, and the generated questions
  body <- gsub("&SectionName", server_translate(section$Name, language_code), body)
  if(is.null(section$Label) || section$Label == ""){
    body <- gsub("\\*\\*&SectionLabel\\*\\*", "", body)
  } else{
    body <- gsub("&SectionLabel", server_translate(section$Label, language_code), body)
  }
  body <- gsub("&Questions", paste(questions, collapse = " \n"), body)
  
  # Escape latex backslashes from the question generation
  body <- gsub("&escape&", "\\", body, fixed = TRUE) # double escaping screws latex code

  body
}

#' @rdname render_document
composeQuestions <- function(question, answers = answers, language_code = NULL, save_as, answerList = NULL){
  # This function takes a question (from the .json file), checks whether it is supposed to be shown
  # (based on the answers and the conditional statements from .json)
  # If it is supposed to be shown, the question and its answer is printed


  show <- TRUE
  
  # check whether the section is supposed to be shown
  if(!is.null(question$Depends)){
    show <- gsub(".ind_", "answers$ind_", question$Depends)
    show <- eval(parse(text = show))
  }
  
  # if the question is not shown, return empty space (will screw up the appearance of the rmd file, but not the pdf)
  if(!show){
    return("")
  }
  
  body <- 
"
&Label &Answer
"
  
  
  # if the question is "Explain" -- additional comment following some question, render it as a comment
  if(question$Label == "Explain") {
    question$Type <- "comment"
  }
 
  # make answers bold, but if it is a comment, show it as a quote
  if( !(question$Type %in% c("comment", "text"))){
    if(question$Name %in% attr(answers, "not_answered")){
      # composeRmd() filled in the translated "Not answered" label, it is not a stored answer
      resp <- answers[[question$Name]]
    } else{
      # If the response is NA we do not translate it
      resp <- ifelse(
        answers[[question$Name]] == "NA",
        answers[[question$Name]],
        server_translate(
          answerTranslationKey(answers[[question$Name]], question$AnswerType, answerList),
          language_code
        )
      )
    }
    
    # Change syntax based on output format
    answer <- stringr::str_glue(" {ifelse(save_as == 'pdf', '&escape&textbf{', '**')}{resp}{ifelse(save_as == 'pdf', '}', '**')} ")
  } else if(question$Type == "comment"){
    answer <- ifelse(answers[[question$Name]] == "", server_translate("No comments.", language_code), answers[[question$Name]]) # If the comment box is empty
    answer <- paste0("\n\n> ", answer)
  } else{
    answer <- ""
  }
  

  # layout Labels
  if(!is.null(question$href)){
    question$Label <- paste0(question$Label, "[", question$href, "](", question$href, ")")
  }
  if(!is.null(question$LabelEnd)){
    question$Label <- paste0(question$Label, question$LabelEnd)
  }
  
  if( !(question$Type %in% c("comment", "text"))){
    label <- stringr::str_glue(" {server_translate(question$Label, language_code)} {ifelse(save_as == 'pdf', '&escape&hfill', '')}")
  } else if(question$Type == "text" || (question$Type == "comment" && question$Label != "Explain")){
    if(question$Label == ""){
      label <- paste0("\n")
    } else{
      label <- paste0("**", server_translate(question$Label, language_code), "**")
    }
  } else{
    label <- ""
  }
  
  body <- gsub("&Label", label, body)
  body <- gsub("&Answer", answer, body)

  return(body)
}

#' Translation key of a stored answer
#'
#' @description `answerTranslationKey()` returns the key under which the translation of a
#' stored answer is found in `i18n_locales.json`.
#'
#' The answer options of an item are defined in `questions.json` as `"label": "value"` pairs.
#' The browser translates the *label* (see `radioButtonTranslatable()`), so the labels are the
#' keys of the translation file, while `input$ind_n` holds the *value*. For most options the two
#' are identical, but not for e.g. `BeforeExplain` where the label ends with a period/colon
#' ("before any data were collected.") and the value does not. Translating the stored value
#' directly therefore fails with a missing key and breaks the report generation.
#'
#' @param value The stored answer (the value of the option).
#' @param answer_type The `AnswerType` of the question.
#' @param answerList The `answerList` of the checklist.
#' @noRd
answerTranslationKey <- function(value, answer_type = NULL, answerList = NULL){
  # Free text and options without a label/value pair: the answer is its own key
  # (check for NULL first: `answerList[[NULL]]` is an error)
  if(is.null(answer_type) || !answer_type %in% names(answerList) || !is.list(answerList[[answer_type]])){
    return(value)
  }

  options <- answerList[[answer_type]]
  label <- names(options)[match(value, unlist(options))]

  # An answer that is not one of the defined options is its own key
  if(is.na(label)){
    return(value)
  }

  label
}

#' @rdname render_document
renderReferences <- function(language_code = NULL){
out <- "
## &Refs
 
Aczel, B., Szaszi, B., Sarafoglou, A. Kekecs, Z., Kucharsk\u00fd, \u0160., Benjamin, D., ... & Wagenmakers, E.-J. (2019). A consensus-based transparency checklist. *Nature Human Behaviour*, 1--3. doi:10.1038/s41562-019-0772-6
"

  gsub("&Refs", server_translate("References", language_code), out)
}