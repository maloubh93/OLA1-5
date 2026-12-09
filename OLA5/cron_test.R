library(DBI)
library(RMariaDB)

con <- dbConnect(RMariaDB::MariaDB(),
                 user = "ola",
                 password = Sys.getenv("RDB_PW"),
                 dbname = "rdb",
                 host = "localhost")

ny <- data.frame(tid = as.character(Sys.time()), tekst = "scriptet kørte")
dbWriteTable(con, "cron_test", ny, append = TRUE)

dbDisconnect(con)
