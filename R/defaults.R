dtOptions <- list(
  orderClasses   = TRUE,
  pageLength     = 10,
  order          = list(0, "desc"),
  scrollX        = TRUE,
  deferRender    = TRUE,
  scrollCollapse = TRUE
)


#' Generate list of default options
#'
#' When running the shiny app, create the global variable
#' \code{defaultInput <- defaultInput()}. When running functions from ShinyLipids
#' outside of the shiny app, generate the input list normally created by the web
#' interface with \code{input <- defaultInput()}.
#'
#' @return list. Default options to be assigned to \code{input}.
#' @export
defaultInput <- function() {
  list(
    aesX = "class",
    aesColour = "sample",
    aesFacetCol = "",
    aesFacetRow = "",
    # Filtering
    categoryToSelect            = NULL,
    lipidClassToSelect          = NULL,
    lipidClassToRemove          = NULL,
    functionalCategoryToSelect  = NULL,
    filterLengthRange           = c(0L, 100L),
    filterDoubleBondsRange      = c(0L, 100L),
    filterOhRange               = c(0L, 100L),
    samplesToSelect             = NULL,
    samplesToRemove             = NULL,
    replicatesToSelect          = NULL,
    replicatesToRemove          = NULL,
    technicalReplicatesToRemove = NULL,
    imputeMissingAs0 = TRUE,
    log2Transform = FALSE,
    # Standardisation
    summariseTechnicalReplicates = TRUE,
    baselineSample          = "",
    standardisationFeatures = c(""),
    standardiseWithinTechnicalReplicate = FALSE,
    # Sample selection
    samplesToSelect = NULL,
    samplesToRemove = NULL,
    replicatesToSelect = NULL,
    replicatesToRemove = NULL,
    # Plotting, main plot
    errorbarType = "None",
    stackMode = "none",
    mainPlotAdditionalOptions = list("points", "bars"),
    mainWidth = 20,
    mainHeight = 10,
    pcaWidth = 10,
    pcaHeight = 10,
    # Heatmap
    heatWidth = 20,
    heatHeight = 10,
    heatColour = "viridis",
    heatLogScale = FALSE,
    heatLabSize = 9,
    # Dimensionality reduction
    pcaCrossValidationMethod = "none",
    pcaNumberPrincipalComponents = 4,
    pcaCentre = TRUE,
    pcaScale = TRUE,
    pcaLabels = FALSE,
    drawPcaConvexHull = TRUE,
    pcaPointSize = 5,
    pcaVectors = TRUE
  )
}
