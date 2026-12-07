context("Dataset ID validation and share mode")

path <- system.file("extdata/exampleDatabase.db", package = "ShinyLipids")

# The example database has one dataset; add a second to a temporary copy, so
# there is something a share visitor must not be able to reach
copy <- tempfile(fileext = ".db")
file.copy(path, copy)
databaseConnection <- DBI::dbConnect(RSQLite::SQLite(), copy)
sharedID <- 1L
otherID <- 2L
for (table in c("id_info", "data2")) {
  rows <- DBI::dbReadTable(databaseConnection, table)
  rows <- rows[rows$id == sharedID, ]
  rows$id <- otherID
  DBI::dbAppendTable(databaseConnection, table, rows)
}
allIDs <- c(sharedID, otherID)

test_that("only a single whole number reaches the SQL", {
  expect_equal(createQueryForId("7"), "SELECT * FROM data2 WHERE id = 7")
  for (bad in list("1 OR 1=1", "1; DROP TABLE data2", "(SELECT 1)", "", NULL,
                   c("1", "2"))) {
    expect_error(createQueryForId(bad), "Invalid dataset ID")
  }
})

test_that("malformed share tokens grant nothing", {
  for (bad in list(NULL, "", "a b", "x&y=1", "../x", c("a", "b"))) {
    expect_null(resolveShareToken(bad, endpoint = "http://127.0.0.1:1/none"))
  }
})

inputs <- defaultInput()
inputs <- inputs[!duplicated(names(inputs))]  # setInputs() rejects repeats

# testServer() does not pass app options through, so stand in for the lookup
localAppOptions <- function(..., env = parent.frame()) {
  options <- list(...)
  local_mocked_bindings(get_golem_options = function(which = NULL) options[[which]],
                        .package = "golem", .env = env)
}

test_that("share visitors only ever see the shared dataset", {
  local_mocked_bindings(resolveShareToken = function(...) sharedID)
  localAppOptions(db = databaseConnection, shareOnly = TRUE)

  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    session$setInputs(id = as.character(otherID))
    expect_equal(as.integer(metaData()$id), sharedID)
    expect_equal(unique(as.integer(rawData()$id)), sharedID)
  })
})

test_that("a share session without a valid token is closed", {
  local_mocked_bindings(resolveShareToken = function(...) NULL)
  localAppOptions(db = databaseConnection, shareOnly = TRUE)

  shiny::testServer(app_server, {
    expect_true(session$isClosed())
  })
})

test_that("lab users can still choose any dataset", {
  localAppOptions(db = databaseConnection)

  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    session$setInputs(id = as.character(otherID))
    expect_equal(nrow(metaData()), length(allIDs))
    expect_equal(unique(as.integer(rawData()$id)), otherID)
  })
})
