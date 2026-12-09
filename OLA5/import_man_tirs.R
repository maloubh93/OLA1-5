# Importér mandag + tirsdag (kantinen) fra CSV ind i MySQL på serveren
# Kører på serveren: Rscript ~/ola5/import_man_tirs.R
# Forudsætter: ~/ola5/import_man_tirs.csv (lavet i R på Macen) og miljøvariablen RDB_PW

library(DBI)
library(RMariaDB)

# Filen med data (kolonner: distance_cm, location, measured_at)
# base R: read.csv (readr er ikke installeret på serveren)
import <- read.csv("/home/ubuntu/ola5/import_man_tirs.csv",
                   colClasses = c("numeric", "numeric", "numeric"))

# Forbind til databasen (samme som plumber_api.R)
con <- dbConnect(
  MariaDB(),
  host = "localhost",
  user = "ola",
  password = Sys.getenv("RDB_PW"),
  dbname = "rdb"
)
on.exit(dbDisconnect(con))

# Sikring: stop hvis der allerede ligger data i det tidsrum (så vi ikke importerer to gange)
fra <- min(import$measured_at)
til <- max(import$measured_at)
findes <- dbGetQuery(
  con,
  "SELECT COUNT(*) AS n FROM measurements WHERE measured_at BETWEEN ? AND ?",
  params = list(fra, til)
)$n

if (findes > 0) {
  stop("Der ligger allerede ", findes, " rækker i tidsrummet. Importen er stoppet.")
}

# Tæl før
foer <- as.numeric(dbGetQuery(con, "SELECT COUNT(*) AS n FROM measurements")$n)

# Læg rækkerne ind (id sættes automatisk af MySQL)
dbWriteTable(con, "measurements", import,
             append = TRUE, row.names = FALSE)

# Tæl efter
efter <- as.numeric(dbGetQuery(con, "SELECT COUNT(*) AS n FROM measurements")$n)

cat("Rækker i filen:  ", nrow(import), "\n")
cat("Rækker før:      ", foer, "\n")
cat("Rækker efter:    ", efter, "\n")
cat("Nye rækker:      ", efter - foer, "\n")
