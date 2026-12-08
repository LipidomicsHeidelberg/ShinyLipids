# Setup of the ShinyApp <- keep this comment for RStudio ####
options(shiny.autoload.r = FALSE)

# Deployment ####
# To deploy, run: rsconnect::deployApp()
# Or use the blue button in the top right corner
# of this file in RStudio

# For installation on a server running shiny-server
# remotes::install_github("jmbuhr/ShinyLipids",
#                         force = TRUE, dependencies = TRUE, upgrade = TRUE)

# Database connections ####
# Uncomment this to read from a database.
# In this example it is on the same server this App is running on
# databaseConnection <- DBI::dbConnect(RPostgres::Postgres(),
#                                      dbname = "ldb",
#                                      host = "localhost",
#                                      port = 5432,
#                                      user = Sys.getenv("DB_USER"))

# Local database file (for development)
# path <- "inst/extdata/Sqlite.db"
# databaseConnection <- DBI::dbConnect(RSQLite::SQLite(), path)

# Server database: ShinyLipids' own read-only login, nothing else.
# A pool instead of a single connection: it checks a connection before use and
# replaces it if PostgreSQL dropped it (restart, update), so the app recovers
# by itself instead of failing every query until shiny-server is restarted.
envFile <- "/etc/shinylipids/db.env"
if (file.exists(envFile)) {
  env <- readLines(envFile)
  dbUser <- sub("DB_USERNAME=", "", grep("^DB_USERNAME=", env, value = TRUE))
  dbPass <- sub("DB_PASSWORD=", "", grep("^DB_PASSWORD=", env, value = TRUE))
  databaseConnection <- pool::dbPool(RPostgres::Postgres(),
    dbname = "ldb",
    host = "localhost",
    port = 5432,
    user = dbUser,
    password = dbPass)
} else {
  # Fallback to local SQLite for development
  # TODO: Check better options for else
  path <- "inst/extdata/Sqlite.db"
  databaseConnection <- pool::dbPool(RSQLite::SQLite(), dbname = path)
}
shiny::onStop(function() pool::poolClose(databaseConnection))

# Run App ####
pkgload::load_all()
run_app(db = databaseConnection)
