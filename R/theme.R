#' Theme of the shiny app
#'
#' Add \code{+ mainTheme()} to ggplots to apply the theme used in the shiny app.
#'
#' @return list. A list to be added to a ggplot object.
#' @export
mainTheme <- function() {
  list(
    theme_minimal(),
    theme(
      axis.line        = element_line(colour = "grey70", linewidth = .75),
      text             = element_text(
        colour          = "black",
        face           = "bold",
        family         = "sans"
      ),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      plot.background  = element_blank(),
      legend.position  = "bottom",
      panel.background = element_rect(colour = "grey70", fill = NA, linewidth = 1),
      strip.background = element_rect(fill = "grey80", colour = "black"),
      strip.text       = element_text(colour = "black")
    )
  )
}
