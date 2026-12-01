#' Update a selectize input from a data column
#'
#' @param inputName string. Input to update.
#' @param choiceColumn string. Column to get the choices from.
#' @param selectedChoice string or NULL. Selected choice.
#' @param data tibble. Raw data.
#' @param session ShinySession. Current session.
#' @noRd
updateAllSelectizeInputs <- function(inputName, choiceColumn, selectedChoice,
                                     data, session) {
  updateSelectizeInput(session,
    inputName,
    choices  = levels(data[[choiceColumn]]),
    selected = selectedChoice
  )
}

#' Update a range input from a data column
#'
#' @param inputName string. Input to update.
#' @param choiceColumn string. Column to get the range from.
#' @param data tibble. Raw data.
#' @param session ShinySession. Current session.
#' @noRd
updateAllRangeInputs <- function(inputName, choiceColumn,
                                 data, session) {
  l <- range(data[[choiceColumn]], na.rm = TRUE) %>% as.integer()
  updateSliderInput(session,
    inputName,
    min  = l[1],
    max  = l[2],
    step = 1L,
    value = l
  )
}
