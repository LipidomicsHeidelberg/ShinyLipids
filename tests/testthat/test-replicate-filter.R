context("Replicate count filter")

input <- defaultInput()

path <- system.file("extdata/exampleDatabase.db", package = "ShinyLipids")
databaseConnection <- DBI::dbConnect(RSQLite::SQLite(), path)
rawData <- collectRawData(con = databaseConnection, id = 1)

# Helpers ####

inputWith <- function(...) {
  modifyList(input, list(...))
}

keptLipids <- function(data, ...) {
  sort(unique(filterByReplicateCount(data, inputWith(...))$lipid))
}

# One row per replicate: values of replicates 1, 2, 3, ...
lipidIn <- function(lipid, sample, values) {
  tibble(
    lipid = lipid,
    sample = sample,
    sample_replicate = paste0(sample, "_", seq_along(values)),
    value = values
  )
}

# Two samples with three replicates each
#   both:  A 3 of 3, B 3 of 3
#   onlyB: A has no rows at all, B 3 of 3
#   fewA:  A 2 of 3, B 1 of 3
#   once:  A 1 of 3, B 0 of 3
#   none:  only zeros and missing values
handData <- bind_rows(
  lipidIn("both", "A", c(1, 2, 3)),
  lipidIn("both", "B", c(4, 5, 6)),
  lipidIn("onlyB", "B", c(7, 8, 9)),
  lipidIn("fewA", "A", c(1, 0, 2)),
  lipidIn("fewA", "B", c(NA, 3, 0)),
  lipidIn("once", "A", c(0, 5, NA)),
  lipidIn("once", "B", c(0, 0, 0)),
  lipidIn("none", "A", c(0, NA, 0)),
  lipidIn("none", "B", c(NA, NA, 0))
)

# Run code inside the real server, with all inputs at their default values
testReplicateServer <- function(expr) {
  session <- shiny::MockShinySession$new()
  session$options$golem_options <- list(db = databaseConnection)
  quo <- rlang::enquo(expr)
  shiny::testServer(app_server, !!quo, session = session)
}

# Defaults and UI ####

test_that("The filter is off by default and covered by the reset button", {
  expect_equal(input$minReplicates, 1)
  expect_equal(input$replicateCountMode, "anySample")
  # The reset button resets every name in defaultInput()
  expect_equal(sum(names(input) == "minReplicates"), 1)
  expect_equal(sum(names(input) == "replicateCountMode"), 1)
})

test_that("The sidebar has a number input and a dropdown for the filter", {
  ui <- as.character(uiSidebar())
  number <- regmatches(ui, regexpr("<input id=\"minReplicates\"[^>]*>", ui))
  expect_length(number, 1)
  expect_match(number, "type=\"number\"")
  expect_match(number, "value=\"1\"")
  expect_match(number, "min=\"1\"")
  expect_match(ui, "Minimum replicates per lipid", fixed = TRUE)

  dropdown <- regmatches(ui, regexpr("<select id=\"replicateCountMode\".*?</select>", ui))
  expect_length(dropdown, 1)
  expect_match(dropdown, "<option value=\"anySample\" selected>In at least one sample</option>")
  expect_match(dropdown, "<option value=\"everySample\">In every sample</option>")
})

# filterByReplicateCount ####

test_that("With n = 1 every lipid with a positive value stays", {
  expect_equal(keptLipids(handData), c("both", "fewA", "once", "onlyB"))
  expect_equal(keptLipids(handData, replicateCountMode = "everySample"), c("both", "fewA"))
})

test_that("The default setting doesn't change the example data", {
  data <- imputeMissingIf(rawData, input)
  expect_equal(filterByReplicateCount(data, input), data)
})

test_that("In at least one sample: one passing sample is enough", {
  expect_equal(keptLipids(handData, minReplicates = 2), c("both", "fewA", "onlyB"))
  expect_equal(keptLipids(handData, minReplicates = 3), c("both", "onlyB"))
})

test_that("In every sample: all samples have to pass", {
  expect_equal(
    keptLipids(handData, minReplicates = 2, replicateCountMode = "everySample"),
    "both"
  )
  expect_equal(
    keptLipids(handData, minReplicates = 3, replicateCountMode = "everySample"),
    "both"
  )
})

test_that("A sample without any rows for a lipid counts as not passing", {
  # onlyB passes in B, but has no rows in A
  expect_true("onlyB" %in% keptLipids(handData, minReplicates = 3))
  expect_false("onlyB" %in% keptLipids(
    handData, minReplicates = 1, replicateCountMode = "everySample"
  ))
})

test_that("A sample with only zeros still has to pass in every sample", {
  withEmptySample <- bind_rows(handData, lipidIn("both", "C", c(0, NA, 0)))
  expect_length(
    keptLipids(withEmptySample, minReplicates = 1, replicateCountMode = "everySample"),
    0
  )
  expect_equal(keptLipids(withEmptySample, minReplicates = 3), c("both", "onlyB"))
})

test_that("Only the samples left in the data count", {
  onlyB <- filter(handData, sample == "B")
  expect_equal(
    keptLipids(onlyB, minReplicates = 3, replicateCountMode = "everySample"),
    c("both", "onlyB")
  )
})

test_that("Zeros and missing values don't count as detected", {
  # fewA has 2 positive values in A, once has 1
  expect_true("fewA" %in% keptLipids(handData, minReplicates = 2))
  expect_false("once" %in% keptLipids(handData, minReplicates = 2))
  expect_false("none" %in% keptLipids(handData))
})

test_that("Technical replicates of one replicate count once", {
  data <- tibble(
    lipid = "PC 34:1",
    sample = "A",
    sample_replicate = c("A_1", "A_1", "A_1", "A_2"),
    value = c(1, 2, 3, 4)
  )
  expect_equal(keptLipids(data, minReplicates = 2), "PC 34:1")
  expect_length(keptLipids(data, minReplicates = 3), 0)
})

test_that("Kept lipids keep all their rows and columns unchanged", {
  res <- filterByReplicateCount(handData, inputWith(minReplicates = 3))
  expect_equal(names(res), names(handData))
  expect_equal(res, filter(handData, lipid %in% c("both", "onlyB")))
})

test_that("A number above the replicate count leaves an empty table with all columns", {
  res <- filterByReplicateCount(handData, inputWith(minReplicates = 4))
  expect_equal(nrow(res), 0)
  expect_equal(names(res), names(handData))
})

test_that("In every sample keeps at most as many lipids as in at least one sample", {
  data <- imputeMissingIf(rawData, input)
  for (n in 1:5) {
    anySample <- keptLipids(data, minReplicates = n)
    everySample <- keptLipids(data, minReplicates = n, replicateCountMode = "everySample")
    expect_true(all(everySample %in% anySample))
  }
  # The example data has 4 replicates per sample, so higher numbers remove lipids
  expect_lt(length(keptLipids(data, minReplicates = 4)), length(keptLipids(data)))
})

# Server ####

test_that("The filter changes the data behind all plots", {
  testReplicateServer({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    nAll <- n_distinct(filteredData()$lipid)

    session$setInputs(minReplicates = 4)
    nAny <- n_distinct(filteredData()$lipid)
    expect_lt(nAny, nAll)
    expect_equal(n_distinct(mainData()$lipid), nAny)

    session$setInputs(replicateCountMode = "everySample")
    expect_lt(n_distinct(filteredData()$lipid), nAny)

    session$setInputs(minReplicates = 1, replicateCountMode = "anySample")
    expect_equal(n_distinct(filteredData()$lipid), nAll)
  })
})

test_that("The filter counts only the selected samples", {
  testReplicateServer({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    session$setInputs(minReplicates = 4, replicateCountMode = "everySample")
    nAllSamples <- n_distinct(filteredData()$lipid)

    session$setInputs(samplesToSelect = "1 - 0min Stim")
    expect_gt(n_distinct(filteredData()$lipid), nAllSamples)
  })
})

test_that("Too high a number explains that no data is left", {
  testReplicateServer({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    session$setInputs(minReplicates = 99)
    expect_error(mainData(), "no data left", class = "validation")
  })
})

test_that("Proportions of the total use only the lipids that pass the filter", {
  testReplicateServer({
    do.call(session$setInputs, c(list(id = 1), defaultInput()))
    session$setInputs(minReplicates = 4, replicateCountMode = "everySample")
    totals <- totalData() %>%
      group_by(id, sample_replicate_technical) %>%
      summarise(total = sum(value, na.rm = TRUE), .groups = "drop")
    expect_equal(totals$total, rep(100, nrow(totals)))
  })
})

test_that("The help of the Data tab explains the filter", {
  server <- paste(deparse(app_server), collapse = "\n")
  expect_match(server, "<td>Minimum replicates per lipid</td>", fixed = TRUE)
  expect_match(server, "<td>Count replicates</td>", fixed = TRUE)
})
