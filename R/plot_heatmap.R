#' Create a heatmap from data
#'
#' @param plotData tibble. Typically meanPlotData().
#' @param input list. Input list from the shiny UI. Uses:
#'   - standardisationFeatures character vector or NULL.
#'   - standardiseWithinTechnicalReplicate logical.
#'   - stackMode string.
#'   - aesX string.
#'   - aesColour string.
#'   - aesFacetCol string.
#'   - aesFacetRow string.
#'   - heatLabSize numeric. Size of the axis labels.
#'   - heatColour string. One of "viridis", "magma", "plasma", "inferno",
#'     "cividis".
#'   - heatLogScale logical.
#'   - log2Transform logical.
#' @return ggplot. Heatmap.
#' @export
createHeatmap <- function(plotData, input) {
  validate(need(
    input$aesColour != "",
    paste0(
      "To draw a heatmap, please select a feature to display by color ",
      "(used as the y-axis of the heatmap)"
    )
  ))
  # The same feature in rows and columns can't be faceted twice: facet it once
  aesFacetCol <- input$aesFacetCol
  aesFacetRow <- input$aesFacetRow
  if (aesFacetRow != "" && aesFacetRow == aesFacetCol) {
    aesFacetRow <- ""
  }

  isLog2 <- isTRUE(input$log2Transform)

  # Name of the colour scale: proportion of total, standardised or plain amounts
  if (identical(input$stackMode, "stack_percent_all")) {
    fillName <- "proportion of total (all classes) [ % ]"
  } else if (any(input$standardisationFeatures != "") ||
    input$standardiseWithinTechnicalReplicate) {
    fillName <- "amount [ Mol % ]"
  } else {
    fillName <- "amount [ \u00b5M ]"
  }
  if (input$heatLogScale && !isLog2) {
    plotData$value <- log1p(plotData$value)
    fillName <- paste("log1p", fillName)
  }
  if (isLog2) {
    fillName <- paste("mean log2", fillName)
  }

  plt <- ggplot(plotData) +
    aes(
      x = factor(!!sym(input$aesX)),
      y = factor(!!sym(input$aesColour)),
      fill = value
    ) +
    geom_raster() +
    mainTheme() +
    theme(
      axis.text.y      = element_text(size = input$heatLabSize, colour = "black"),
      plot.background  = element_blank(),
      panel.grid       = element_blank(),
      panel.background = element_rect(colour = NA, fill = "grey80")
    ) +
    scale_x_discrete(expand = c(0, 0)) +
    scale_y_discrete(expand = c(0, 0)) +
    scale_fill_viridis_c(option = input$heatColour) +
    labs(
      y    = input$aesColour,
      x    = input$aesX,
      fill = fillName
    )

  if (input$heatLogScale && isLog2) {
    plt <- plt + labs(caption = "Logarithmic colorscale is not available together with log2")
  }

  if (aesFacetCol != "" && aesFacetRow != "") {
    plt <- plt +
      facet_grid(
        rows   = vars(!!sym(aesFacetRow)),
        cols   = vars(!!sym(aesFacetCol)),
        scales = "free"
      )
  } else {
    if (aesFacetCol != "") {
      plt <- plt +
        facet_wrap(facets = vars(!!sym(aesFacetCol)), scales = "free")
    }
    if (aesFacetRow != "") {
      plt <- plt +
        facet_wrap(facets = vars(!!sym(aesFacetRow)), scales = "free")
    }
  }
  plt
}
