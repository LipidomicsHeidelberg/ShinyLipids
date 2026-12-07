# Share-link instance of ShinyLipids
#
# Runs as its own process (systemd unit shinylipids-share), NOT under
# shiny-server: shiny-server lets one browser connection reach every app it
# hosts, so a share visitor must never be connected to it.

options(shiny.autoload.r = FALSE, shiny.sanitize.errors = TRUE)

# local() keeps the contents of the secrets file out of the app's variables
databaseConnection <- local({
  env <- readLines("/home/ubuntu/03_flask/.env")
  value <- function(key) {
    pattern <- paste0("^", key, "=")
    sub(pattern, "", grep(pattern, env, value = TRUE))
  }
  DBI::dbConnect(RPostgres::Postgres(),
                 dbname = "ldb",
                 host = "localhost",
                 port = 5432,
                 user = value("DB_USERNAME"),
                 password = value("DB_PASSWORD"))
})

pkgload::load_all()
shiny::runApp(run_app(db = databaseConnection, shareOnly = TRUE),
              host = "127.0.0.1",
              port = 3940,
              launch.browser = FALSE)
