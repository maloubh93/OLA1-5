### OPGAVE 2: GEM DE FØRSTE DATA I MYSQL (DATABASEN bilbasen) ###
# KRÆVER: DATABASEN bilbasen FINDES MED TABELLERNE FRA SQL/bilbasen_ddl.sql
# DATA:   MIT FØRSTE SCRAPE (13. NOVEMBER), LIGGER I data_13nov/
# INDHOLDSFORTEGNELSE
## Opsætning
## Læs data fra opgave 1
## Rens data, så de passer til databasen
##Forbind til databasen
## Skriv data til databasen (forhandler, bil, pris)
## Test af join

#______________________________________________________________________________#
## 1. OPSÆTNING
library(DBI)
library(dplyr)
library(stringr)

# TRUE = SKRIV DATA TIL DATABASEN (GØR KUN DET ÉN GANG, ELLERS FEJLER DEN PÅ carid)
skriv_til_db <- FALSE

#______________________________________________________________________________#
## LÆS DATA FRA OPGAVE 1 (FØRSTE SCRAPE, 13. NOVEMBER)
df_alle_biler <- bind_rows(                         
  readRDS("data_13nov/bmw_forhandler.rds"),
  readRDS("data_13nov/skoda_forhandler.rds"),
  readRDS("data_13nov/volvo_forhandler.rds"),
  readRDS("data_13nov/ford_forhandler.rds")
)
forhandler <- readRDS("data_13nov/forhandler_samlet.rds")   

nrow(df_alle_biler)                                
names(df_alle_biler)

#______________________________________________________________________________#
## RENS DATA, SÅ DE PASSER TIL DATABASEN

# DE GAMLE FILER HAR KOLONNENAVNE MED SPECIALTEGN, SOM SKAL RETTES
df_alle_biler <- df_alle_biler |>
  rename(carid     = skoda_nogle,
         bil_model = model_skoda,
         reg_aar   = reg_år,
         km_koert  = km_kørt)

n_distinct(df_alle_biler$carid)
nrow(forhandler)                                    
n_distinct(forhandler$forhandler_id)

# BILER, HVIS forhandler_id IKKE FINDES I forhandler-TABELLEN
sum(is.na(df_alle_biler$forhandler_id))
mangler <- setdiff(df_alle_biler$forhandler_id, forhandler$forhandler_id)
mangler

# DE UKENDTE forhandler_id SÆTTES TIL NA (SÅ FREMMEDNØGLEN IKKE BRYDES)
df_alle_biler <- df_alle_biler |>
  mutate(forhandler_id = if_else(forhandler_id %in% mangler, NA_character_, forhandler_id))

length(setdiff(na.omit(df_alle_biler$forhandler_id), forhandler$forhandler_id))   
sum(is.na(df_alle_biler$forhandler_id))             

# KM SKAL VÆRE ET TAL ("43.000 km" -> 43000)
df_alle_biler <- df_alle_biler |>
  mutate(km_koert = km_koert |> str_remove_all("[^0-9]") |> as.numeric())
head(df_alle_biler$km_koert)

# LÆNGDEN PÅ TEKSTERNE (BRUGT TIL AT VÆLGE VARCHAR-STØRRELSER I DDL)
max(nchar(forhandler$navn), na.rm = TRUE)
max(nchar(forhandler$adresse), na.rm = TRUE)
max(nchar(df_alle_biler$bil_model), na.rm = TRUE)
max(nchar(df_alle_biler$rak_typ), na.rm = TRUE)
max(nchar(df_alle_biler$detaljer), na.rm = TRUE)
max(nchar(df_alle_biler$beskrivelse), na.rm = TRUE)
max(nchar(df_alle_biler$lokation), na.rm = TRUE)
max(nchar(df_alle_biler$carid))

#______________________________________________________________________________#
## FORBIND TIL DATABASEN
# ADGANGSKODEN SKRIVES I EN POP-UP OG STÅR ALDRIG I SCRIPTET
con <- dbConnect(RMariaDB::MariaDB(),
                 host = "127.0.0.1", port = 3306,
                 user = "root",
                 password = rstudioapi::askForPassword("MySQL-kode"),
                 dbname = "bilbasen")
dbListTables(con)                                   

#______________________________________________________________________________#
## SKRIV DATA TIL DATABASEN
## HER BEGYNDER INDSÆTTELSEN ##
if (skriv_til_db) {
  # FORHANDLERE FØRST (bil PEGER PÅ forhandler MED EN FREMMEDNØGLE)
  forhandler_db <- forhandler |>
    select(forhandler_id, navn, adresse, cvr, annoncer)
  dbWriteTable(con, "forhandler", forhandler_db, append = TRUE, row.names = FALSE)
  
  # BILER
  bil_db <- df_alle_biler |>
    select(carid, bil_model, rak_typ, reg_aar, km_koert, detaljer,
           beskrivelse, lokation, forhandler_id, maerke)
  dbWriteTable(con, "bil", bil_db, append = TRUE, row.names = FALSE)
  
  # PRISER (EN RÆKKE PR. BIL OG scrapedate)
  pris_db <- df_alle_biler |>
    select(carid, pris, scrapedate)
  dbWriteTable(con, "pris", pris_db, append = TRUE, row.names = FALSE)
}
## INDSÆTTELSE SLUT ##

# TJEK AT ALT ER KOMMET MED
dbGetQuery(con, "SELECT COUNT(*) FROM forhandler")                         # 285
dbGetQuery(con, "SELECT COUNT(*) FROM bil")                                # 2211 (2213 EFTER KØRSEL II)
dbGetQuery(con, "SELECT COUNT(*) FROM bil WHERE forhandler_id IS NULL")    # BILER UDEN FORHANDLER
dbGetQuery(con, "SELECT COUNT(*) FROM pris")                               # 2211 (2216 EFTER KØRSEL II)
sum(is.na(df_alle_biler$pris))                                             # PRISER SOM ER NA

#______________________________________________________________________________#
## TEST AF JOIN: bil OG pris SAMMENSÆTTES PÅ carid
dbGetQuery(con,
           "SELECT b.carid, b.maerke, b.bil_model, p.pris, p.scrapedate
     FROM bil b
     JOIN pris p ON p.carid = b.carid
    LIMIT 5")