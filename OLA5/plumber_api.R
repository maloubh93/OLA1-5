library(plumber)
library(DBI)
library(RMariaDB)

# Almindelig R-funktion til log
log_msg <- function(msg) {
  message(Sys.time(), " | ", msg)
}

# Almindelig R-funktion der gemmer i databasen
save_measurement <- function(distance, location = 0, measured) {

  con <- dbConnect(
    MariaDB(),
    host = "localhost",
    user = "ola",                          # ÆNDRET: min bruger i stedet for root
    password = Sys.getenv("RDB_PW"),       # ÆNDRET: min miljøvariabel i stedet for LOCALPW
    dbname = "rdb"                         # ÆNDRET: min database i stedet for iot
  )

  on.exit(dbDisconnect(con))

  query <- paste0("INSERT INTO measurements (distance_cm, location, measured_at) VALUES (",
                  distance, ",", location, ",", measured, ")")
  log_msg(query)
  dbExecute(con, query)
}

# Funktion der tager imod HTTP-kaldet
receive_measurement <- function(sensor_id = NA, distance_cm = NA, measured_at = NA, res, req) {

  log_msg("GET request received")
  log_msg(req$QUERY_STRING)

  location <- suppressWarnings(as.numeric(sensor_id))
  distance <- suppressWarnings(as.numeric(distance_cm))
  measured <- suppressWarnings(as.numeric(measured_at))

  tryCatch({
    save_measurement(distance, location, measured)
    log_msg("Measurement saved to MySQL")
    res$status <- 200
    return("OK")
  }, error = function(e) {
    log_msg(conditionMessage(e))
    res$status <- 500
    return("Database error")
  })
}

# Funktion der sender målinger tilbage (til R)
get_data <- function(from = 0, to = 9999999999999, limit = 20000) {

  con <- dbConnect(
    MariaDB(),
    host = "localhost",
    user = "ola",
    password = Sys.getenv("RDB_PW"),
    dbname = "rdb"
  )
  on.exit(dbDisconnect(con))

  dbGetQuery(
    con,
    "SELECT id, distance_cm, location, measured_at
       FROM measurements
      WHERE measured_at BETWEEN ? AND ?
      ORDER BY measured_at
      LIMIT ?",
    params = list(as.numeric(from), as.numeric(to), as.integer(limit))
  )
}

# Lav API'et
api <- pr()

# Registrer funktionen som endpoint
api <- pr_get(
  api,
  path = "/measurement",
  handler = receive_measurement,
  serializer = serializer_text()
)

# Registrer endpoint der sender data tilbage
api <- pr_get(
  api,
  path = "/data",
  handler = get_data
)

# Start HTTP-serveren
pr_run(
  api,
  host = "0.0.0.0",
  port = 8001
)


