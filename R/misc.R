#' Create the colour scale
#'
#' @param colourCount integer. Number of colours.
#' @return list. scale_colour_ and scale_fill_ layers.
#' @importFrom grDevices colorRampPalette
#' @noRd
mainScale <- function(colourCount) {
  getPalette <- colorRampPalette(RColorBrewer::brewer.pal(n = 9, name = "Set1"))
  list(
    scale_fill_manual(values  = getPalette(colourCount)),
    scale_colour_manual(values = getPalette(colourCount))
  )
}

#' Test that all samples have more than one replicate
#'
#' @param data tibble. Data.
#' @param aesX string. Feature on the x-axis.
#' @param aesColour string. Feature mapped to the colour.
#' @return logical. TRUE if all groups have replicates.
#' @noRd
testAllMoreThanOneReplicate <- function(data, aesX, aesColour) {
  cols <- unique(c(aesX, aesColour))
  cols <- cols[cols != ""]
  data %>%
    group_by(!!!syms(cols)) %>%
    count() %>%
    pull(n) %>%
    all(. > 1)
}


#' Make a date
#'
#' @param col character vector. Dates formatted as yymmdd.
#' @return date vector. Parsed dates.
#' @export
parseDate <- function(col) {
  as.Date(col, format = "%y%m%d")
}
