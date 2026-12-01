#' Collect metadata from database
#'
#' @param con database connection object.
#' Create one yourself with e.g.
#' \code{DBI::dbConnect(RPostgres::Postgres(), ...)} or
#' \code{DBI::dbConnect(RSQLite::SQLite(), "<data/exampleDatabase.db>")}
#' @return tibble. Meta data
#' @export
collectMetaData <- function(con) {
  collect(tbl(con, sql("SELECT * FROM id_info"))) %>%
    mutate_at(vars(date_upload, date_sample, date_extraction, date_measured),
              possibly(parseDate, NA_real_)
    ) %>%
    arrange(id)
}

#' Lipid Class Order
#' 
#' Get or create the order in which the different lipid
#' classes are displayed on their axis.
#'
#' @param con A database connection
#' If the databse does not have the table
#' LIPID_CLASS_ORDER_COMPLETE, the order
#' is generated here instead.
#'
#' @return A vector of lipid classes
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
  return(res)
}

#' Generate SQL Query for the selected dataset
#'
#' @param datasetID numeric. ID of the dataset
#'
#' @return string. SQL Query
#' @export
createQueryForID <- function(datasetID) {
  paste("SELECT * FROM data2", "WHERE id =", datasetID)
}

#' Collect raw data from database
#'
#' @param con A database connection
#' @param id numeric. ID of dataset to collect
#'
#' @return tibble. Raw data
#' @export
collectRawData <- function(id = 1, con) {
  con %>% 
    tbl(sql(createQueryForID(id))) %>% 
    collect() %>%
    filter(!is.na(value),
           !is.na(lipid)) %>% 
    mutate_at(vars(sample_identifier, sample_replicate,
                   sample_replicate_technical,
                   category, func_cat),
              replace_na, "other")
}

#' Add Lipid properties
#' 
#' Based on lipid column
#'
#' @param data tibble. rawData
#' @param lipidClassOrder character vector, order of lipid classes
#'
#' @return tibble. enhanced data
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
#' Imputes if \code{input$imputeMissingAs0 == TRUE},
#' else returns input data.
#'
#' @param data :: tibble. rawData
#' @param input :: list. Input list from shiny ui. Uses
#' - imputeMissingAs0 :: logical
#'
#' @return tibble. imputed data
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

#' Standardize data within technical replicates
#' 
#' 
#'
#' @param data :: tibble. data
#' @param input :: list. Input list from shiny ui. Uses
#' - standardizeWithinTechnicalReplicate :: logical
#'
#' @return tibble. standardized data
#' @export
standardizeWithinTechnicalReplicatesIf <- function(data, input) {
  if (input$standardizeWithinTechnicalReplicate) {
    group_by(data, id, sample_replicate_technical) %>%
      mutate(value = value / sum(value) * 100) %>%
      ungroup()
  } else {
    data
  }
}

#' Filter if not null
#' 
#' Filter data based on condition
#' only if an input var is not NULL
#'
#' @param data :: tibble. data
#' @param var :: character vector | NULL
#' @param condition :: an expression to evaluate in
#' the context of the data
#'
#' @return tibble. filtered data
filterIfNotNull <- function(data, var, condition) {
  if (!is.null(var)) {
    filter(data, {{condition}})
  } else {
    data
  }
}

#' Filter raw data
#' 
#' @param rawData :: tibble. rawData
#' @param input :: list. Input list from shiny ui. Uses
#' - standardizeWithinTechnicalReplicate
#' - categoryToSelect :: string | NULL
#' - lipidClassToSelect :: string | NULL
#' - functionalCategoryToSelect :: string | NULL
#' - filterLengthRange :: string | NULL
#' - filterDoubleBondsRange :: string | NULL
#' - filterOhRange :: string | NULL
#' - samplesToSelect :: string | NULL
#' - samplesToRemove :: string | NULL
#' - replicatesToSelect :: string | NULL
#' - replicatesToRemove :: string | NULL
#' - technicalReplicatesToRemove :: string | NULL
#'
#' @return tibble. Lovely filtered data
#' @export
filterRawDataFor <- function(rawData, input) {
  rawData %>% 
    filterIfNotNull(input$categoryToSelect, category %in% input$categoryToSelect) %>% 
    filterIfNotNull(input$lipidClassToSelect, class %in% input$lipidClassToSelect) %>%
    filterIfNotNull(input$lipidClassToRemove, !(class %in% input$lipidClassToRemove)) %>%
    filterIfNotNull(input$functionalCategoryToSelect, func_cat %in% input$functionalCategoryToSelect) %>% 
    filterIfNotNull(input$filterLengthRange, between(length, input$filterLengthRange[1], input$filterLengthRange[2])) %>%
    filterIfNotNull(input$filterDoubleBondsRange, between(db, input$filterDoubleBondsRange[1], input$filterDoubleBondsRange[2])) %>%
    filterIfNotNull(input$filterOhRange, between(oh, input$filterOhRange[1], input$filterOhRange[2])) %>%
    filterIfNotNull(input$samplesToSelect, sample %in% input$samplesToSelect) %>% 
    filterIfNotNull(input$samplesToRemove, !(sample %in% input$samplesToRemove)) %>% 
    filterIfNotNull(input$replicatesToSelect, sample_replicate %in% input$replicatesToSelect) %>% 
    filterIfNotNull(input$replicatesToRemove, !(sample_replicate %in% input$replicatesToRemove)) %>% 
    filterIfNotNull(input$technicalReplicatesToRemove, !(sample_replicate_technical %in% input$technicalReplicatesToRemove))
}


#' Standardize raw data
#'
#' @param data tibble. Raw data
#' @param input list. Input list from shiny ui. Uses
#' - baselineSample
#' - standardizationFeatures :: tibble. rawData
#'
#' @return tibble. Standardized data
#' @export
standardizeWithin <- function(data, input) {
  stdFeatures <- input$standardizationFeatures
  stdFeatures <- stdFeatures[stdFeatures != ""]
  if (input$standardizeWithinTechnicalReplicate) {
    stdFeatures <- c(stdFeatures, "sample_replicate_technical")
  }
  # Standardization
  # If the user selects a lipid-level feature (e.g. class, category), sample_identifier
  # is added automatically so that each measurement is normalized independently.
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
      summarize(baseline = mean(value, na.rm = TRUE), .groups = "drop")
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
#' respects all other filters. It replaces the standardization of the Data tab,
#' which would otherwise distort the total.
#'
#' @param data :: tibble. Filtered data (amounts, not standardized)
#' @param allData :: tibble. The same data without the class filters
#'
#' @return tibble. data with value in percent of the total
#' @export
standardizeToTotal <- function(data, allData) {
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
#' @param data :: tibble
#' @param input :: list. Input list from shiny ui. Uses
#' - summariseTechnicalReplicates :: boolean
#' - aesX :: string
#' - aesColor :: string
#' - aesFacetCol :: string | ""
#' - aesFacetRow :: string | ""
#' 
#' @return :: tibble. neat data
#' @export
createPlotData <- function(data, input) {
  # Averaging over the technical replicates
  if (input$summariseTechnicalReplicates) {
    data <- data %>%
      group_by_at(vars(-sample_identifier,
                       -sample_replicate_technical,
                       -value)) %>%
      summarize(value = mean(value, na.rm = TRUE), .groups = "drop")
  }
  
  cols <- c("value", input$aesX, input$aesColor, input$aesFacetCol, input$aesFacetRow,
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
#' @param data :: tibble. plotData
#' @param input :: list. Input list from shiny ui. Uses
#' - log2Transform :: logical
#'
#' @return tibble. log2 transformed data
#' @export
log2TransformIf <- function(data, input) {
  if (input$log2Transform) {
    data %>%
      filter(value > 0) %>%
      mutate(value = log2(value))
  }  else {
    data
  }
}

#' Summarise the plot data
#' 
#' @param data tibble. plotData
#' @param input :: list. Input list from shiny ui. Uses
#' - aesX :: string
#' - aesColor :: string
#' - aesFacetCol :: string | ""
#' - aesFacetRow :: string | ""
#'
#' @return tibble. data ready for summmary plots like barplots
#' @export
summarisePlotData <- function(data, input) {
  # t quantile for the 95% CI; undefined (NA) for groups with a single value
  tQuantile <- function(N) {
    out <- rep(NA_real_, length(N))
    out[N > 1] <- stats::qt(1 - (0.05 / 2), N[N > 1] - 1)
    out
  }

  cols <- c(input$aesX, input$aesColor, input$aesFacetCol, input$aesFacetRow)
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
      # amounts can't be negative, but means can be after baseline subtraction
      CI_lower = if_else(CI_lower < 0 & value >= 0, 0, CI_lower)
    )
}

# Significance Tests ####

#' Pairwise t-tests
#' 
#' Because people like p-values and little stars.
#'
#' @param data tibble. a subset of the data
#'
#' @return
#' A tidy representation of the significance
#' test build with \code{broom::tidy}
testPairwise <- function(data) {
  response <- data$value
  group    <- data$sample
  pairwise.t.test(
    x = log(response), g = group,
    paired = FALSE, alternative = "two.sided"
  ) %>%
    broom::tidy()
}

#' Test all possible pairwise t-tests
#' 
#' Because people like p-values and little stars.
#'
#' @param data tibble. The full dataset
#' @param input :: list. Input list from shiny ui. Uses
#' - aesX :: string
#'
#' @return :: tibble.
#' A tidy representation of the significance
#' tests build with \code{broom::tidy} combined
#' into one tibble.
doAllPairwiseComparisons <- function(data, input) {
  emptyResult <- tibble(group1 = character(), group2 = character(), p.value = numeric())
  res <- data %>%
    group_by(!!sym(input$aesX)) %>%
    nest() %>%
    mutate(pairwise = map(data, possibly(testPairwise, emptyResult))) %>%
    select(-data) %>%
    unnest(pairwise)
  # unnest() drops the result columns when no test could be run at all
  if (!"p.value" %in% names(res)) {
    res <- bind_cols(res, emptyResult)
  }
  mutate(res, p.value = p.adjust(p.value, "BH"))
}
