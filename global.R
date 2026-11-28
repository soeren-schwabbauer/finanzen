source("functions/db_connection.R")
source("functions/load_price_data.R")

conn <- connect_databricks()

shiny::onStop(function() {
  if (DBI::dbIsValid(conn)) {
    DBI::dbDisconnect(conn)
  }
})