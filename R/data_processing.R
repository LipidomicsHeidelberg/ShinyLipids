#' Collect metadata from the database
#'
#' @param con DBIConnection. Database connection, created with e.g.
#'   \code{DBI::dbConnect(RPostgres::Postgres(), ...)} or
#'   \code{DBI::dbConnect(RSQLite::SQLite(), "<data/exampleDatabase.db>")}.
#' @return tibble. Metadata.
#' @export
collectMetaData <- function(con) {
  collect(tbl(con, sql("SELECT * FROM id_info"))) %>%
    mutate_at(vars(date_upload, date_sample, date_extraction, date_measured),
      possibly(parseDate, NA_real_)
    ) %>%
    arrange(id)
}

#' Lipid class order
#'
#' Get or create the order in which the different lipid classes are displayed on
#' their axis. If the database does not have the table
#' LIPID_CLASS_ORDER_COMPLETE, the order is generated here instead.
#'
#' @param con DBIConnection. Database connection.
#' @return character vector. Lipid classes.
#' @export
collectLipidClassOrder <- function(con) {
  if ("LIPID_CLASS_ORDER_COMPLETE" %in% DBI::dbListTables(con)) {
    res <- collect(tbl(con, "LIPID_CLASS_ORDER_COMPLETE")) %>%
      arrange(class_order) %>%
      pull(class)
  } else {
    res <- c(
      "PC", "PC O-", "LPC", "PE", "PE O-", "PE P-", "LPE",
      "PS", "PS O-", "PI", "PI O-", "PG", "PG O-", "LPG", "PA",
      "PA O-", "LPA", "CL", "MLCL", "Cer", "SM", "HexCer", "SGalCer",
      "GM3", "Sulf", "diHexCer", "Hex2Cer", "For", "IPC", "MIPC",
      "M(IP)2C", "Chol", "Desm", "Erg", "CE", "EE", "DAG", "TAG",
      "PIP", "PIP2", "PIP3", "GM1Cer", "GD1Cer", "MAG", "Epi", "PGP", "WE", "FA"
    )
  }
  res
}

#' Generate the SQL query for the selected dataset
#'
#' @param datasetId numeric. ID of the dataset.
#' @return string. SQL query.
#' @export
createQueryForId <- function(datasetId) {
  # The ID comes from the browser, so only a single whole number may reach the SQL
  id <- suppressWarnings(as.integer(datasetId))
  if (length(id) != 1L || is.na(id)) stop("Invalid dataset ID")
  paste("SELECT * FROM data2", "WHERE id =", id)
}

#' Dataset granted by a share token
#'
#' Asks the Flask app to check the token, so the signing key stays out of R.
#'
#' @param token string. Token from the share link.
#' @param endpoint string. Local Flask address that checks tokens.
#' @return integer. Dataset ID, or NULL if the token grants nothing.
#' @noRd
resolveShareToken <- function(token,
                              endpoint = "http://127.0.0.1:8000/share-dataset") {
  if (!is.character(token) || length(token) != 1L ||
        !grepl("^[A-Za-z0-9._-]+$", token)) {
    return(NULL)
  }
  reply <- tryCatch(
    suppressWarnings(readLines(paste0(endpoint, "?token=", token), warn = FALSE)),
    error = function(e) NULL
  )
  if (length(reply) != 1L || !grepl("^[0-9]+$", reply)) {
    return(NULL)
  }
  as.integer(reply)
}

#' Collect raw data from the database
#'
#' @param id numeric. ID of the dataset to collect.
#' @param con DBIConnection. Database connection.
#' @return tibble. Raw data.
#' @export
collectRawData <- function(id = 1, con) {
  con %>%
    tbl(sql(createQueryForId(id))) %>%
    collect() %>%
    filter(!is.na(value),
      !is.na(lipid)) %>%
    mutate_at(vars(sample_identifier, sample_replicate,
      sample_replicate_technical,
      category, func_cat),
    replace_na, "other")
}

#' Add lipid properties
#'
#' Based on the lipid column.
#'
#' @param data tibble. Raw data.
#' @param lipidClassOrder character vector. Order of the lipid classes.
#' @return tibble. Enhanced data.
#' @export
addLipidProperties <-
  function(data,
           lipidClassOrder = c(
             "PC", "PC O-", "LPC", "PE", "PE O-", "PE P-", "LPE",
             "PS", "PS O-", "PI", "PI O-", "PG", "PG O-", "LPG",
             "PA", "PA O-", "LPA", "CL", "MLCL", "Cer", "SM",
             "HexCer", "SGalCer", "GM3", "Sulf", "diHexCer",
             "Hex2Cer", "For", "IPC", "MIPC", "M(IP)2C", "Chol",
             "Desm", "Erg", "CE", "EE", "DAG", "TAG", "PIP",
             "PIP2", "PIP3", "GM1Cer", "GD1Cer", "MAG", "Epi",
             "PGP", "WE", "FA")) {
    data %>%
      separate(col = lipid,
        into = c("class", "chains"),
        sep = " ",
        fill = "right",
        remove = FALSE
      ) %>%
      mutate(
        class = stringr::str_trim(paste0(class,
          " ",
          stringr::str_replace_na(stringr::str_extract(chains, ".-"), ""))),
        class = quietly(forcats::fct_relevel)(class, lipidClassOrder)$result,
        chains           = replace_na(chains, "0:0"),
        individualChains = stringr::str_split(chains, "/"),
        length           = stringr::str_extract_all(chains, "\\d+(?=:)") %>%
          map_int(~ sum(as.integer(.x))),
        db               = stringr::str_extract_all(chains, "(?<=:)\\d+") %>%
          map_int(~ sum(as.integer(.x))),
        oh               = stringr::str_extract_all(chains, "(?<=;)\\d+") %>%
          map_int(~ sum(as.integer(.x)))
      ) %>%
      mutate(
        chain_sums = paste0(length, ":", db,
          if_else(oh > 0, paste0(";", oh), ""))
      ) %>%
      mutate_if(is.character, factor) %>%
      select(id, sample_identifier, lipid, value, everything()) %>%
      select(-individualChains)
  }

#' Impute implicit missing values as 0
#'
#' Imputes if \code{input$imputeMissingAs0 == TRUE}, else returns the input data.
#'
#' @param data tibble. Raw data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - imputeMissingAs0 logical.
#' @return tibble. Imputed data.
#' @export
imputeMissingIf <- function(data, input) {
  if (input$imputeMissingAs0) {
    data %>%
      complete(id,
        nesting(lipid, category, func_cat),
        nesting(sample, sample_replicate, sample_replicate_technical, sample_identifier),
        fill = list(value = 0))
  } else {
    data
  }
}

#' Standardise data within technical replicates
#'
#' @param data tibble. Data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - standardiseWithinTechnicalReplicate logical.
#' @return tibble. Standardised data.
#' @export
standardiseWithinTechnicalReplicatesIf <- function(data, input) {
  if (input$standardiseWithinTechnicalReplicate) {
    group_by(data, id, sample_replicate_technical) %>%
      mutate(value = value / sum(value) * 100) %>%
      ungroup()
  } else {
    data
  }
}

#' Filter data on a condition only if an input variable is not NULL
#'
#' @param data tibble. Data.
#' @param var character vector or NULL. Input variable.
#' @param condition expression. Evaluated in the context of the data.
#' @return tibble. Filtered data.
#' @noRd
filterIfNotNull <- function(data, var, condition) {
  if (!is.null(var)) {
    filter(data, {{ condition }})
  } else {
    data
  }
}

#' Filter raw data
#'
#' @param rawData tibble. Raw data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - categoryToSelect character vector or NULL.
#'   - lipidClassToSelect character vector or NULL.
#'   - lipidClassToRemove character vector or NULL.
#'   - functionalCategoryToSelect character vector or NULL.
#'   - filterLengthRange numeric vector or NULL.
#'   - filterDoubleBondsRange numeric vector or NULL.
#'   - filterOhRange numeric vector or NULL.
#'   - samplesToSelect character vector or NULL.
#'   - samplesToRemove character vector or NULL.
#'   - replicatesToSelect character vector or NULL.
#'   - replicatesToRemove character vector or NULL.
#'   - technicalReplicatesToRemove character vector or NULL.
#' @return tibble. Filtered data.
#' @export
filterRawDataFor <- function(rawData, input) {
  rawData %>%
    filterIfNotNull(input$categoryToSelect, category %in% input$categoryToSelect) %>%
    filterIfNotNull(input$lipidClassToSelect, class %in% input$lipidClassToSelect) %>%
    filterIfNotNull(input$lipidClassToRemove, !(class %in% input$lipidClassToRemove)) %>%
    filterIfNotNull(
      input$functionalCategoryToSelect,
      func_cat %in% input$functionalCategoryToSelect
    ) %>%
    filterIfNotNull(
      input$filterLengthRange,
      between(length, input$filterLengthRange[1], input$filterLengthRange[2])
    ) %>%
    filterIfNotNull(
      input$filterDoubleBondsRange,
      between(db, input$filterDoubleBondsRange[1], input$filterDoubleBondsRange[2])
    ) %>%
    filterIfNotNull(
      input$filterOhRange,
      between(oh, input$filterOhRange[1], input$filterOhRange[2])
    ) %>%
    filterIfNotNull(input$samplesToSelect, sample %in% input$samplesToSelect) %>%
    filterIfNotNull(input$samplesToRemove, !(sample %in% input$samplesToRemove)) %>%
    filterIfNotNull(input$replicatesToSelect, sample_replicate %in% input$replicatesToSelect) %>%
    filterIfNotNull(input$replicatesToRemove, !(sample_replicate %in% input$replicatesToRemove)) %>%
    filterIfNotNull(
      input$technicalReplicatesToRemove,
      !(sample_replicate_technical %in% input$technicalReplicatesToRemove)
    )
}

#' Keep lipids detected in enough replicates
#'
#' A lipid counts as detected in a replicate when its value is above 0.
#' A sample passes when the lipid is detected in at least
#' \code{input$minReplicates} of its replicates.
#'
#' @param data tibble. Filtered data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - minReplicates numeric.
#'   - replicateCountMode string. "anySample" keeps lipids where at least
#'     one sample passes, "everySample" keeps lipids where every sample passes.
#' @return tibble. Data with only the lipids that pass.
#' @export
filterByReplicateCount <- function(data, input) {
  nSamples <- n_distinct(data$sample)

  samplesPassing <- data %>%
    filter(value > 0) %>%
    group_by(lipid, sample) %>%
    summarise(nReplicates = n_distinct(sample_replicate), .groups = "drop") %>%
    filter(nReplicates >= input$minReplicates)

  samplesRequired <- if (input$replicateCountMode == "everySample") nSamples else 1

  lipidsToKeep <- samplesPassing %>%
    count(lipid, name = "nSamplesPassing") %>%
    filter(nSamplesPassing >= samplesRequired)

  data %>%
    semi_join(lipidsToKeep, by = "lipid")
}

#' Standardise raw data
#'
#' @param data tibble. Raw data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - baselineSample string.
#'   - standardisationFeatures character vector or NULL.
#'   - standardiseWithinTechnicalReplicate logical.
#' @return tibble. Standardised data.
#' @export
standardiseWithin <- function(data, input) {
  stdFeatures <- input$standardisationFeatures
  stdFeatures <- stdFeatures[stdFeatures != ""]
  if (input$standardiseWithinTechnicalReplicate) {
    stdFeatures <- c(stdFeatures, "sample_replicate_technical")
  }
  # Standardisation
  # If the user selects a lipid-level feature (e.g. class, category), sample_identifier
  # is added automatically so that each measurement is normalised independently.
  # If the user selects a sample-level feature (e.g. sample, sample_replicate),
  # sample_identifier is NOT added, preserving the intended pooling level.
  if (length(stdFeatures) > 0) {
    sampleVars <- c("sample", "sample_replicate",
      "sample_replicate_technical", "sample_identifier")
    hasSampleDim <- any(stdFeatures %in% sampleVars)
    groupVars <- if (hasSampleDim) {
      c("id", stdFeatures)
    } else {
      c("id", "sample_identifier", stdFeatures)
    }
    data <- data %>%
      group_by(!!!syms(groupVars)) %>%
      mutate(value = value / sum(value) * 100) %>%
      ungroup()
  }

  # Base level subtraction
  if (input$baselineSample != "") {
    baseline <- data %>%
      filter(sample == input$baselineSample) %>%
      group_by(lipid) %>%
      summarise(baseline = mean(value, na.rm = TRUE), .groups = "drop")
    data <- data %>%
      left_join(baseline, by = "lipid") %>%
      mutate(baseline = if_else(is.na(baseline), 0, baseline)) %>%
      mutate(value = value - baseline) %>%
      ungroup()
  }
  data
}

#' Express values as percent of all lipids
#'
#' Used for "Show proportion of total (all classes)": every value becomes its
#' share of the summed amount of all lipids in the same measurement (technical
#' replicate). The total includes classes hidden by the class filters but
#' respects all other filters. It replaces the standardisation of the Data tab,
#' which would otherwise distort the total.
#'
#' @param data tibble. Filtered data (amounts, not standardised).
#' @param allData tibble. The same data without the class filters.
#' @return tibble. Data with value in percent of the total.
#' @export
standardiseToTotal <- function(data, allData) {
  totals <- allData %>%
    group_by(id, sample_replicate_technical) %>%
    summarise(.total = sum(value, na.rm = TRUE), .groups = "drop")
  data %>%
    left_join(totals, by = c("id", "sample_replicate_technical")) %>%
    mutate(value = value / .total * 100) %>%
    select(-".total")
}

#' Create the data ready for plotting
#'
#' Based on the aesthetic mappings.
#'
#' @param data tibble. Data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - summariseTechnicalReplicates logical.
#'   - aesX string.
#'   - aesColour string.
#'   - aesFacetCol string, may be "".
#'   - aesFacetRow string, may be "".
#' @return tibble. Neat data.
#' @export
createPlotData <- function(data, input) {
  # Averaging over the technical replicates
  if (input$summariseTechnicalReplicates) {
    data <- data %>%
      group_by_at(vars(-sample_identifier,
        -sample_replicate_technical,
        -value)) %>%
      summarise(value = mean(value, na.rm = TRUE), .groups = "drop")
  }

  cols <- c("value", input$aesX, input$aesColour, input$aesFacetCol, input$aesFacetRow,
    if_else(input$summariseTechnicalReplicates,
      "sample_replicate", "sample_replicate_technical"))
  cols <- cols[cols != ""]
  cols <- unique(cols)

  data %>%
    group_by(!!!syms(cols[cols != "value"])) %>%
    summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
}

#' Log2 transform values
#'
#' Values of 0 or below are removed, as they have no log2.
#'
#' @param data tibble. Plot data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - log2Transform logical.
#' @return tibble. Log2 transformed data.
#' @export
log2TransformIf <- function(data, input) {
  if (input$log2Transform) {
    data %>%
      filter(value > 0) %>%
      mutate(value = log2(value))
  } else {
    data
  }
}

#' Summarise the plot data
#'
#' @param data tibble. Plot data.
#' @param input list. Input list from the shiny UI. Uses:
#'   - aesX string.
#'   - aesColour string.
#'   - aesFacetCol string, may be "".
#'   - aesFacetRow string, may be "".
#'   - log2Transform logical.
#' @return tibble. Data ready for summary plots like bar plots.
#' @export
summarisePlotData <- function(data, input) {
  # The t quantile for the 95% CI; undefined (NA) for groups with a single value
  tQuantile <- function(n) {
    out <- rep(NA_real_, length(n))
    out[n > 1] <- stats::qt(1 - (0.05 / 2), n[n > 1] - 1)
    out
  }

  cols <- c(input$aesX, input$aesColour, input$aesFacetCol, input$aesFacetRow)
  cols <- cols[cols != ""]
  cols <- unique(cols)

  data %>%
    group_by(!!!syms(cols)) %>%
    summarise(
      SD       = sd(value, na.rm = TRUE),
      SEM      = sd(value, na.rm = TRUE) / sqrt(n()),
      N        = n(),
      value    = mean(value, na.rm = TRUE),
      CI_lower = value - tQuantile(N) * SEM,
      CI_upper = value + tQuantile(N) * SEM,
      .groups  = "drop") %>%
    mutate(
      # Amounts can't be negative, but log2 values and means after baseline subtraction can be
      CI_lower = if_else(!isTRUE(input$log2Transform) & CI_lower < 0 & value >= 0, 0, CI_lower)
    )
}

# Significance Tests ####

#' Pairwise t-tests, because people like p-values and little stars
#'
#' @param data tibble. A subset of the data.
#' @param isLog logical. Whether the values are already log transformed.
#' @return tibble. Tidy result of the test, built with \code{broom::tidy}.
#' @noRd
testPairwise <- function(data, isLog = FALSE) {
  response <- data$value
  group    <- data$sample
  x <- if (isLog) response else log(response)
  pairwise.t.test(
    x = x, g = group,
    paired = FALSE, alternative = "two.sided"
  ) %>%
    broom::tidy()
}

#' Run all possible pairwise t-tests
#'
#' @param data tibble. The full dataset.
#' @param input list. Input list from the shiny UI. Uses:
#'   - aesX string.
#'   - log2Transform logical.
#' @return tibble. Tidy results of all tests, built with \code{broom::tidy}.
#' @noRd
doAllPairwiseComparisons <- function(data, input) {
  emptyResult <- tibble(group1 = character(), group2 = character(), p.value = numeric())
  res <- data %>%
    group_by(!!sym(input$aesX)) %>%
    nest() %>%
    mutate(pairwise = map(
      data,
      possibly(testPairwise, emptyResult),
      isLog = isTRUE(input$log2Transform)
    )) %>%
    select(-data) %>%
    unnest(pairwise)
  # unnest() drops the result columns when no test could be run at all
  if (!"p.value" %in% names(res)) {
    res <- bind_cols(res, emptyResult)
  }
  mutate(res, p.value = p.adjust(p.value, "BH"))
}
