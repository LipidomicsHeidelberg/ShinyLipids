#' Create your own database
#'
#' Quickly create your own SQLite database dump from data frames without
#' additional software.
#'
#' @param path string. Where to save the database dump file.
#' @param metaData tibble. Information about your datasets. See the README on
#'   \href{https://github.com/jmbuhr/ShinyLipids}{github} for the columns it needs.
#' @param rawData tibble. Raw data of the datasets. See the README on
#'   \href{https://github.com/jmbuhr/ShinyLipids}{github} for the columns it needs.
#' @param overwrite logical. Overwrite an existing .db file? Default is FALSE.
#' @return NULL.
#' @export
createDatabase <- function(path = "databaseDump.db",
                           metaData,
                           rawData,
                           overwrite = FALSE) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbWriteTable(con, "id_info", metaData, overwrite = overwrite)
  DBI::dbWriteTable(con, "data2", rawData, overwrite = overwrite)
  DBI::dbDisconnect(con)
}
