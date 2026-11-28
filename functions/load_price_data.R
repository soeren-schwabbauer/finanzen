load_price_data <- function(id = NULL,
                            type = c("depot", "wallet", "sparbrief"),
                            conn = NULL) {
  
  type <- match.arg(type)
  
  if (type == "depot") {
    
    if (is.null(conn) || !DBI::dbIsValid(conn)) {
      stop("Keine gültige Databricks-Verbindung.")
    }
    
    data <- DBI::dbGetQuery(
      conn,
      "SELECT
          date AS datum,
          close_eur AS preis,
          isin AS id
       FROM workspace.finanzen_prices.etf_daily_closing_prices
       ORDER BY isin, date"
    )
    
    
  } else {
    
    url <- paste0(
      "https://raw.githubusercontent.com/soeren-schwabbauer/finanzen-prices/main/data/",
      type, "/", id, ".csv"
    )
    
    data <- read_csv(url, show_col_types = FALSE)
    
  }
  
  if (nrow(data) == 0) {
    stop("Keine Kursdaten für ", id, " gefunden.")
  }
  
  data %>%
    mutate(id = id, datum = as.Date(datum)) %>%
    arrange(datum) %>%
    group_by(id) %>%
    complete(datum = seq.Date(min(datum), Sys.Date(), by = "day")) %>%
    fill(preis, .direction = "down") %>%
    ungroup()
}
