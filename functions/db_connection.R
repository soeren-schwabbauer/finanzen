connect_databricks <- function() {
  
  dbConnect(
    drv = odbc(),
    Driver = "Databricks ODBC Driver 64-bit",
    Host = Sys.getenv("DATABRICKS_HOST"),
    Port = 443,
    HTTPPath = Sys.getenv("DATABRICKS_HTTP_PATH"),
    SSL = 1,
    ThriftTransport = 2,
    AuthMech = 11,
    Auth_Flow = 2,
    OAuth2RedirectUrlPort = 8020,
    PWD = "beliebiges Passwort"
  )
  
}