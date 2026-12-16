#' Create wide data
#'
#' Create data in wide format for dimensionality reduction workflows with
#' tidymodels. Dimensions with missing values are removed, because a PCA needs
#' complete data.
#'
#' @param plotData tibble. Plot data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - aesX string.
#' @return tibble. Wide data.
#' @export
createWideData <- function(plotData,
                           input) {
  plotData %>%
    pivot_wider(names_from = input$aesX,
      values_from = value) %>%
    select(where(~ !anyNA(.x)))
}

#' Add a scaling step to a recipe if requested
#'
#' @param rec recipe. Recipe to extend.
#' @param doIt logical. Whether to add the step.
#' @return recipe. The recipe.
#' @noRd
pcaScaleIf <- function(rec, doIt = TRUE) {
  if (doIt) step_scale(rec, all_predictors())
  else rec
}

#' Add a centring step to a recipe if requested
#'
#' @param rec recipe. Recipe to extend.
#' @param doIt logical. Whether to add the step.
#' @return recipe. The recipe.
#' @noRd
pcaCentreIf <- function(rec, doIt = TRUE) {
  if (doIt) step_center(rec, all_predictors())
  else rec
}

#' Create a prepped PCA recipe
#'
#' @param wideData tibble. Wide data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - summariseTechnicalReplicates logical.
#'   - aesColour string.
#'   - pcaScale logical.
#'   - pcaCentre logical.
#'   - pcaNumberPrincipalComponents numeric.
#' @return recipe. Prepped recipe.
#' @export
createPcaPrep <- function(wideData, input) {
  selectReplicate <- ifelse(input$summariseTechnicalReplicates,
    "sample_replicate",
    "sample_replicate_technical")

  recipe(~., data = wideData) %>%
    update_role(!!sym(selectReplicate),
      !!sym(input$aesColour),
      new_role = "id") %>%
    pcaScaleIf(input$pcaScale) %>%
    pcaCentreIf(input$pcaCentre) %>%
    step_pca(all_predictors(), id = "pca") %>%
    prep()
}


#' Plot the PCA loadings
#'
#' @param pcaTidy tibble. Tidied PCA step.
#' @param input list. Input list from the shiny UI.
#' @return ggplot. Loadings plot.
#' @noRd
createPcaLoadingsPlot <- function(pcaTidy, input) {
  pcaTidy %>%
    filter(component %in% paste0("PC", 1:input$pcaNumberPrincipalComponents)) %>%
    group_by(component) %>%
    top_n(10, abs(value)) %>%
    ungroup() %>%
    mutate(terms = tidytext::reorder_within(terms, abs(value), component)) %>%
    ggplot(aes(abs(value), terms, fill = value > 0)) +
    geom_col() +
    facet_wrap(~component, scales = "free_y") +
    tidytext::scale_y_reordered() +
    labs(
      x = "Absolute value of contribution",
      y = NULL, fill = "Positive?"
    )
}




#' Plot the PCA scores
#'
#' @param pcaJuice tibble. Juiced recipe.
#' @param pcaTidy tibble. Tidied PCA step.
#' @param input list. Input list from the shiny UI.
#' @return ggplot. Scores plot.
#' @noRd
createPcaScoresPlot <- function(pcaJuice, pcaTidy, input) {
  plt <- pcaJuice %>%
    ggplot(aes(PC1, PC2, fill = !!sym(input$aesColour)))

  if (input$drawPcaConvexHull) {
    splitData <- split(pcaJuice, pcaJuice[[input$aesColour]])
    combinedData <- map_dfr(splitData, ~ .x[chull(.x$PC1, .x$PC2), ])
    plt <- plt +
      geom_polygon(data = combinedData,
        alpha = 1 / 2, show.legend = FALSE)
  }

  if (input$pcaVectors) {
    pcaTidyWide <- filter(pcaTidy, component %in% paste0("PC", 1:2)) %>%
      pivot_wider(names_from = component, values_from = value)

    # Scaling factor for original data dimension vectors in principal component space
    scaler <- min(max(abs(pcaJuice[, "PC1"])) / max(abs(pcaTidyWide[, "PC1"])),
      max(abs(pcaJuice[, "PC2"])) / max(abs(pcaTidyWide[, "PC2"])))
    pcaTidyWide[, c("PC1", "PC2")] <- pcaTidyWide[, c("PC1", "PC2")] * scaler * 0.8

    plt <- plt +
      geom_segment(
        data = pcaTidyWide,
        aes(x     = 0,
          y     = 0,
          xend  = PC1,
          yend  = PC2,
          group = terms
        ),
        inherit.aes = FALSE,
        alpha = .2
      ) +
      # ggrepel::geom_label_repel(
      geom_text(
        data = pcaTidyWide,
        aes(
          x = PC1,
          y = PC2,
          label = terms
        ),
        inherit.aes = FALSE,
        alpha = .3,
        show.legend = FALSE
      )
  }

  plt <- plt +
    geom_point(
      pch = 21,
      alpha = 1,
      size = input$pcaPointSize / 2
    ) +
    mainTheme() +
    mainScale(colourCount = n_distinct(pcaJuice[[input$aesColour]]))

  if (input$pcaLabels) {
    sampleSelect <- if_else(input$summariseTechnicalReplicates,
      "sample_replicate",
      "sample_replicate_technical")
    plt <- plt +
      geom_text(aes(label = !!sym(sampleSelect)))
  }

  plt
}


#' Plot the variation explained by each principal component
#'
#' @param pcaPrep recipe. Prepped recipe.
#' @param input list. Input list from the shiny UI.
#' @return ggplot. Bar plot.
#' @noRd
pcaPlotPercentVariation <- function(pcaPrep, input) {
  # The PCA step comes after the optional scaling and centring steps
  isPcaStep <- vapply(pcaPrep$steps, inherits, logical(1), what = "step_pca")
  sdev <- pcaPrep$steps[isPcaStep][[1]]$res$sdev
  # Share of all variation, calculated before only the selected components are kept
  percentVariation <- sdev^2 / sum(sdev^2)
  # There can be fewer components than selected on the slider
  percentVariation <- percentVariation[
    seq_len(min(length(percentVariation), input$pcaNumberPrincipalComponents))
  ]

  tibble(
    component = fct_inorder(paste0("PC", seq_along(percentVariation))),
    percentVar = percentVariation # Use cumsum() to find cumulative, if you prefer
  ) %>%
    ggplot(aes(component, percentVar)) +
    geom_col() +
    geom_text(aes(label = scales::percent(percentVar)),
      vjust = 1.3, colour = "white",
      size = 5,
      fontface = "bold") +
    labs(y = "% explained variation", x = NULL) +
    mainTheme() +
    scale_y_continuous(labels = scales::percent_format())
}
