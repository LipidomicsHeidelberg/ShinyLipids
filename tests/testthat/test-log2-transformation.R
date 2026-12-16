context("Log2 transformation")

input <- defaultInput()

path <- system.file("extdata/exampleDatabase.db", package = "ShinyLipids")
databaseConnection <- DBI::dbConnect(RSQLite::SQLite(), path)
rawData <- collectRawData(con = databaseConnection, id = 1)

# Helpers ####

inputWith <- function(...) {
  modifyList(input, list(...))
}

# Same steps as the plotData reactive in app_server
plotDataFor <- function(tmpInput) {
  rawData %>%
    imputeMissingIf(tmpInput) %>%
    addLipidProperties() %>%
    filterRawDataFor(tmpInput) %>%
    standardiseWithin(tmpInput) %>%
    createPlotData(tmpInput) %>%
    log2TransformIf(tmpInput)
}

log2PlotFor <- function(...) {
  tmpInput <- inputWith(...)
  plotData <- plotDataFor(tmpInput)
  createMainPlot(plotData, summarisePlotData(plotData, tmpInput), NULL, tmpInput)
}

yScaleOf <- function(plt) {
  plt$scales$get_scales("y")
}

yLabelsOf <- function(plt) {
  labels <- ggplot_build(plt)$layout$panel_params[[1]]$y$get_labels()
  labels[!is.na(labels)]
}

# Two samples with three replicates each, without zeros
twoSamples <- tibble(
  class  = "PC",
  sample = rep(c("A", "B"), each = 3),
  value  = c(0.1, 0.2, 0.4, 8, 9, 20)
)

# Run code inside the real server, with all inputs at their default values
testLog2Server <- function(expr) {
  session <- shiny::MockShinySession$new()
  session$options$golem_options <- list(db = databaseConnection)
  quo <- rlang::enquo(expr)
  shiny::testServer(app_server, !!quo, session = session)
}

# Default and checkbox ####

test_that("Log2 is off by default and covered by the reset button", {
  expect_false(input$log2Transform)
  # The reset button resets every name in defaultInput()
  expect_equal(sum(names(input) == "log2Transform"), 1)
})

test_that("The sidebar has an unticked log2 checkbox", {
  ui <- as.character(uiSidebar())
  checkbox <- regmatches(ui, regexpr("<input id=\"log2Transform\"[^>]*>", ui))
  expect_length(checkbox, 1)
  expect_match(checkbox, "type=\"checkbox\"")
  expect_false(grepl("checked", checkbox))
  expect_match(ui, "Log2 transform amounts", fixed = TRUE)
})

# log2TransformIf ####

test_that("Data is unchanged when log2 is off", {
  data <- tibble(value = c(-1, 0, NA, 1, 2, 8))
  expect_equal(log2TransformIf(data, inputWith(log2Transform = FALSE)), data)
  expect_equal(log2TransformIf(datasets::iris, input), datasets::iris)
})

test_that("Values are log2 transformed when log2 is on", {
  data <- tibble(value = c(0.25, 0.5, 1, 2, 8))
  res <- log2TransformIf(data, inputWith(log2Transform = TRUE))
  expect_equal(res$value, c(-2, -1, 0, 1, 3))
})

test_that("Zeros, negative and missing values are removed without warnings", {
  data <- tibble(value = c(-1, 0, NA, 1, 8))
  expect_silent(res <- log2TransformIf(data, inputWith(log2Transform = TRUE)))
  expect_equal(res$value, c(0, 3))
})

test_that("Other columns keep their values and stay with their row", {
  data <- tibble(sample = c("A", "B", "C"), value = c(0, 2, 8), n = 1:3)
  res <- log2TransformIf(data, inputWith(log2Transform = TRUE))
  expect_equal(res, tibble(sample = c("B", "C"), value = c(1, 3), n = 2:3))
})

test_that("Data without any positive value becomes empty but keeps its columns", {
  data <- tibble(sample = c("A", "B"), value = c(0, -1))
  expect_silent(res <- log2TransformIf(data, inputWith(log2Transform = TRUE)))
  expect_equal(nrow(res), 0)
  expect_equal(names(res), names(data))
})

# Order of the steps ####

test_that("Lipids are summed before the log2", {
  data <- tibble(
    class = "PC", sample = "A", sample_replicate = "A1",
    sample_replicate_technical = "A1a", sample_identifier = "1",
    lipid = c("PC 1", "PC 2"), value = c(2, 6)
  )
  tmpInput <- inputWith(log2Transform = TRUE)
  res <- data %>%
    createPlotData(tmpInput) %>%
    log2TransformIf(tmpInput)
  # log2(2 + 6), not log2(2) + log2(6)
  expect_equal(res$value, 3)
})

test_that("Means, SD, SEM and N are calculated from the log2 values", {
  tmpInput <- inputWith(log2Transform = TRUE)
  res <- tibble(class = "PC", sample = "A", value = c(0, 1, 2, 8)) %>%
    log2TransformIf(tmpInput) %>%
    summarisePlotData(tmpInput)
  expect_equal(res$value, mean(c(0, 1, 3)))
  expect_equal(res$SD, sd(c(0, 1, 3)))
  # The removed zero doesn't count
  expect_equal(res$N, 3)
  expect_equal(res$SEM, sd(c(0, 1, 3)) / sqrt(3))
})

# Confidence limits ####

test_that("Negative lower confidence limits are kept only when log2 is on", {
  data <- tibble(class = "PC", sample = "A", value = c(-1, 0, 3))
  expected <- mean(data$value) - qt(0.975, 2) * sd(data$value) / sqrt(3)
  expect_lt(expected, 0)
  lower <- function(...) summarisePlotData(data, inputWith(...))$CI_lower
  expect_equal(lower(log2Transform = TRUE), expected)
  expect_equal(lower(log2Transform = FALSE), 0)
  # An input list without the option behaves like log2 off
  expect_equal(lower(log2Transform = NULL), 0)
})

test_that("Other confidence limits don't depend on log2", {
  for (values in list(c(-3, -2, -1), c(5, 6, 7))) {
    data <- tibble(class = "PC", sample = "A", value = values)
    on  <- summarisePlotData(data, inputWith(log2Transform = TRUE))
    off <- summarisePlotData(data, inputWith(log2Transform = FALSE))
    expect_equal(on, off)
  }
})

test_that("A single log2 value has no confidence limits", {
  data <- tibble(class = "PC", sample = "A", value = -1)
  res <- summarisePlotData(data, inputWith(log2Transform = TRUE))
  expect_true(is.na(res$CI_lower))
  expect_true(is.na(res$CI_upper))
})

# T-tests ####

test_that("testPairwise takes the log only of values that aren't logged yet", {
  logged <- mutate(twoSamples, value = log2(value))
  expected <- t.test(log(twoSamples$value[1:3]), log(twoSamples$value[4:6]),
    var.equal = TRUE)$p.value
  expect_equal(testPairwise(twoSamples)$p.value, expected)
  expect_equal(testPairwise(twoSamples, isLog = FALSE)$p.value, expected)
  # Includes negative log2 values, whose log is undefined
  expect_silent(res <- testPairwise(logged, isLog = TRUE))
  expect_equal(res$p.value, expected)
})

test_that("All pairwise t-tests use the log2 option", {
  off <- doAllPairwiseComparisons(twoSamples, inputWith(log2Transform = FALSE))
  missing <- doAllPairwiseComparisons(twoSamples, inputWith(log2Transform = NULL))
  tmpInput <- inputWith(log2Transform = TRUE)
  on <- twoSamples %>%
    log2TransformIf(tmpInput) %>%
    doAllPairwiseComparisons(tmpInput)
  # Two empty results would be equal as well
  expect_equal(nrow(off), 1)
  expect_equal(on, off)
  expect_equal(missing, off)
})

test_that("A zero doesn't prevent the t-test when log2 is on", {
  data <- bind_rows(twoSamples, tibble(class = "PC", sample = "A", value = 0))
  tmpInput <- inputWith(log2Transform = TRUE)
  withZero <- data %>%
    log2TransformIf(tmpInput) %>%
    doAllPairwiseComparisons(tmpInput)
  withoutZero <- twoSamples %>%
    log2TransformIf(tmpInput) %>%
    doAllPairwiseComparisons(tmpInput)
  expect_equal(nrow(withZero), 1)
  expect_equal(withZero, withoutZero)
})

test_that("T-tests return an empty table when log2 removed a whole sample", {
  data <- mutate(twoSamples, value = if_else(sample == "A", 0, value))
  tmpInput <- inputWith(log2Transform = TRUE)
  res <- data %>%
    log2TransformIf(tmpInput) %>%
    doAllPairwiseComparisons(tmpInput)
  expect_equal(nrow(res), 0)
  expect_true(all(c("group1", "group2", "p.value") %in% names(res)))
})

# Main plot ####

test_that("The y-axis label and numbers match the log2 option", {
  plt <- log2PlotFor(log2Transform = FALSE)
  expect_equal(yScaleOf(plt)$name, "mean amount [ µM ]")

  plt <- log2PlotFor(log2Transform = TRUE)
  expect_equal(yScaleOf(plt)$name, "mean log2 amount [ µM ]")

  plt <- log2PlotFor(log2Transform = FALSE, standardisationFeatures = "sample_replicate")
  expect_equal(yScaleOf(plt)$name, "mean amount [ Mol % ]")
  expect_true(all(grepl("%", yLabelsOf(plt), fixed = TRUE)))

  plt <- log2PlotFor(log2Transform = TRUE, standardisationFeatures = "sample_replicate")
  expect_equal(yScaleOf(plt)$name, "mean log2 amount [ Mol % ]")
  # A log2 value isn't a percentage
  expect_false(any(grepl("%", yLabelsOf(plt), fixed = TRUE)))
})

test_that("Log1p is ignored with a caption when log2 is on", {
  withLog <- c("points", "bars", "log")

  plt <- log2PlotFor(log2Transform = TRUE, mainPlotAdditionalOptions = withLog)
  expect_equal(yScaleOf(plt)$name, "mean log2 amount [ µM ]")
  expect_equal(yScaleOf(plt)$trans$name, "identity")
  expect_equal(plt$labels$caption, "log1p scale is not available together with log2")

  plt <- log2PlotFor(log2Transform = FALSE, mainPlotAdditionalOptions = withLog)
  expect_equal(yScaleOf(plt)$name, "mean amount [ µM ], log1p scale")
  expect_equal(yScaleOf(plt)$trans$name, "log1p")
  expect_null(plt$labels$caption)

  plt <- log2PlotFor(log2Transform = TRUE)
  expect_equal(yScaleOf(plt)$trans$name, "identity")
  expect_null(plt$labels$caption)
})

test_that("The log1p caption is combined with the caption for N", {
  plt <- log2PlotFor(log2Transform = TRUE,
    mainPlotAdditionalOptions = c("points", "bars", "log", "N"))
  expect_equal(plt$labels$caption, paste("n = number of samples per group",
    "log1p scale is not available together with log2", sep = "\n"))
})

test_that("Error bars of log2 values may go below zero, also when log1p is ticked", {
  tmpInput <- inputWith(log2Transform = TRUE, errorbarType = "SD",
    mainPlotAdditionalOptions = c("points", "bars", "log"))
  data <- tibble(class = "PC", sample = "A", value = c(-2, 0, 3))
  meanData <- summarisePlotData(data, tmpInput)
  plt <- createMainPlot(data, meanData, NULL, tmpInput)
  isErrorbar <- purrr::map_lgl(plt$layers, ~ inherits(.x$geom, "GeomErrorbar"))
  errorbars <- layer_data(plt, which(isErrorbar)[1])
  expect_lt(errorbars$ymin, 0)
  expect_equal(errorbars$ymin, meanData$value - meanData$SD)
})

test_that("The log2 plot can be drawn with all other options", {
  tmpInput <- inputWith(log2Transform = TRUE, errorbarType = "CI",
    mainPlotAdditionalOptions = c("points", "bars", "mean", "values", "ind_values", "log",
      "N", "label", "free_y", "signif"))
  plotData <- plotDataFor(tmpInput)
  plt <- createMainPlot(plotData, summarisePlotData(plotData, tmpInput),
    doAllPairwiseComparisons(plotData, tmpInput), tmpInput)
  expect_is(suppressWarnings(ggplotGrob(plt)), "gtable")
})

# Server ####

test_that("Ticking log2 changes the data behind the plots, means and t-tests", {
  expectedOff <- plotDataFor(inputWith(log2Transform = FALSE))
  expectedOn  <- plotDataFor(inputWith(log2Transform = TRUE))
  # The example data has zeros to remove
  expect_lt(nrow(expectedOn), nrow(expectedOff))
  testLog2Server({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    expect_equal(sort(plotData()$value), sort(expectedOff$value))

    session$setInputs(log2Transform = TRUE)
    expect_equal(sort(plotData()$value), sort(expectedOn$value))
    expect_equal(sum(meanPlotData()$N), nrow(expectedOn))
    expect_true(any(meanPlotData()$CI_lower < 0 & meanPlotData()$value >= 0))
    expect_gt(nrow(pairwiseComparisons()), 0)
    expect_false(anyNA(pairwiseComparisons()$p.value))
    expect_equal(mainPlot()$scales$get_scales("y")$name, "mean log2 amount [ µM ]")

    session$setInputs(log2Transform = FALSE)
    expect_equal(sort(plotData()$value), sort(expectedOff$value))
  })
})

test_that("Log2 can't be combined with a baseline sample", {
  testLog2Server({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    session$setInputs(baselineSample = "1 - 0min Stim")
    expect_is(plotData(), "data.frame")
    session$setInputs(log2Transform = TRUE)
    expect_error(plotData(), "baseline sample", class = "validation")
    session$setInputs(baselineSample = "")
    expect_is(plotData(), "data.frame")
  })
})

test_that("Log2 only works with side by side bars by amount", {
  testLog2Server({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    for (mode in c("stack_amount", "sbs_percent", "stack_percent", "stack_percent_all")) {
      session$setInputs(stackMode = mode, log2Transform = FALSE)
      expect_is(plotData(), "data.frame")
      session$setInputs(log2Transform = TRUE)
      expect_error(plotData(), "Side by side by amount", class = "validation")
    }
    session$setInputs(stackMode = "none")
    expect_is(plotData(), "data.frame")
  })
})

test_that("The help of the Data tab explains log2", {
  server <- paste(deparse(app_server), collapse = "\n")
  expect_match(server, "<td>Log2 transform amounts</td>", fixed = TRUE)
  expect_match(server, "<code>log2(value)</code>", fixed = TRUE)
})

# PCA ####

test_that("Wide data drops dimensions with missing values only", {
  data <- tibble(
    sample = rep(c("A", "B"), each = 4),
    sample_replicate = rep(c("A1", "A2", "B1", "B2"), each = 2),
    class = rep(c("PC", "PE"), 4),
    value = c(1, 2, 3, NA, 5, 6, 7, 8)
  )
  res <- createWideData(data, input)
  expect_equal(names(res), c("sample", "sample_replicate", "PC"))
  expect_equal(res$PC, c(1, 3, 5, 7))
  # A missing row makes a gap as well
  res <- createWideData(filter(data, !is.na(value)), input)
  expect_equal(names(res), c("sample", "sample_replicate", "PC"))
})

test_that("Wide data without gaps is unchanged", {
  tmpInput <- inputWith(log2Transform = FALSE)
  plotData <- plotDataFor(tmpInput)
  expect_equal(createWideData(plotData, tmpInput),
    tidyr::pivot_wider(plotData, names_from = class, values_from = value))
})

test_that("PCA works when log2 or a missing imputation leaves gaps", {
  cases <- list(
    list(log2Transform = TRUE),
    list(log2Transform = FALSE, imputeMissingAs0 = FALSE),
    list(log2Transform = TRUE, aesX = "lipid")
  )
  for (case in cases) {
    tmpInput <- do.call(inputWith, case)
    plotData <- plotDataFor(tmpInput)
    wideData <- createWideData(plotData, tmpInput)
    # The example data has gaps in each case
    expect_lt(ncol(wideData), n_distinct(plotData[[tmpInput$aesX]]) + 2)
    expect_false(anyNA(wideData))
    pcaPrep <- createPcaPrep(wideData, tmpInput)
    expect_is(pcaPrep, "recipe")
    pcaTidy <- tidy(pcaPrep, id = "pca")
    expect_is(ggplotGrob(createPcaScoresPlot(juice(pcaPrep), pcaTidy, tmpInput)), "gtable")
    expect_is(ggplotGrob(createPcaLoadingsPlot(pcaTidy, tmpInput)), "gtable")
  }
})

test_that("The PCA explains why it needs 2 complete features", {
  testLog2Server({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    session$setInputs(log2Transform = TRUE)
    expect_is(ggplotGrob(pcaScoresPlot()), "gtable")
    expect_false("PA O-" %in% names(wideData()))

    # PA O- has gaps, so only PC is left
    session$setInputs(lipidClassToSelect = c("PA O-", "PC"))
    expect_error(wideData(), "Fewer than 2 features", class = "validation")

    session$setInputs(lipidClassToSelect = c("PA O-", "PC", "PE"))
    expect_equal(sum(vapply(wideData(), is.numeric, logical(1))), 2)
    expect_is(ggplotGrob(pcaScoresPlot()), "gtable")
  })
})

test_that("The variance plot shows only the components that exist", {
  data <- tibble(
    sample = rep(c("A", "B"), each = 3),
    sample_replicate = paste0("r", 1:6),
    PC = c(1, 2, 3, 5, 6, 8),
    PE = c(2, 1, 4, 3, 7, 6)
  )
  # 4 components selected, but 2 features only give 2
  for (centreAndScale in c(TRUE, FALSE)) {
    tmpInput <- inputWith(pcaNumberPrincipalComponents = 4,
      pcaCentre = centreAndScale, pcaScale = centreAndScale)
    plt <- pcaPlotPercentVariation(createPcaPrep(data, tmpInput), tmpInput)
    expect_equal(as.character(plt$data$component), c("PC1", "PC2"))
    expect_equal(sum(plt$data$percentVar), 1)
    expect_silent(ggplotGrob(plt))
  }

  # Fewer components selected than exist
  tmpInput <- inputWith(pcaNumberPrincipalComponents = 1)
  pcaPrep <- createPcaPrep(data, tmpInput)
  plt <- pcaPlotPercentVariation(pcaPrep, tmpInput)
  expect_equal(as.character(plt$data$component), "PC1")
  # The share is of all variation, not only of the components shown
  isPcaStep <- vapply(pcaPrep$steps, inherits, logical(1), what = "step_pca")
  sdev <- pcaPrep$steps[isPcaStep][[1]]$res$sdev
  expect_lt(plt$data$percentVar, 1)
  expect_equal(plt$data$percentVar, sdev[1]^2 / sum(sdev^2))
})

# Heatmap ####

heatmapFor <- function(...) {
  tmpInput <- inputWith(...)
  createHeatmap(summarisePlotData(plotDataFor(tmpInput), tmpInput), tmpInput)
}

test_that("The heatmap shows log2 in its label and ignores its log1p scale", {
  meanData <- summarisePlotData(plotDataFor(inputWith(log2Transform = TRUE)),
    inputWith(log2Transform = TRUE))
  # Some means are below -1, where log1p is undefined
  expect_true(any(meanData$value < -1))

  plt <- heatmapFor(log2Transform = TRUE, heatLogScale = TRUE)
  expect_equal(plt$labels$fill, "mean log2 amount [ µM ]")
  expect_equal(plt$data$value, meanData$value)
  expect_false(anyNA(plt$data$value))
  expect_equal(plt$labels$caption, "Logarithmic colorscale is not available together with log2")
  expect_is(ggplotGrob(plt), "gtable")
})

test_that("The heatmap label and caption match the log2 option", {
  plt <- heatmapFor(log2Transform = TRUE)
  expect_equal(plt$labels$fill, "mean log2 amount [ µM ]")
  expect_null(plt$labels$caption)

  plt <- heatmapFor(log2Transform = TRUE, standardisationFeatures = "sample_replicate")
  expect_equal(plt$labels$fill, "mean log2 amount [ Mol % ]")

  plt <- heatmapFor(log2Transform = FALSE)
  expect_equal(plt$labels$fill, "amount [ µM ]")
  expect_null(plt$labels$caption)

  # Without log2 the logarithmic colorscale still works
  tmpInput <- inputWith(log2Transform = FALSE, heatLogScale = TRUE)
  meanData <- summarisePlotData(plotDataFor(tmpInput), tmpInput)
  plt <- createHeatmap(meanData, tmpInput)
  expect_equal(plt$labels$fill, "log1p amount [ µM ]")
  expect_equal(plt$data$value, log1p(meanData$value))
  expect_null(plt$labels$caption)
})
