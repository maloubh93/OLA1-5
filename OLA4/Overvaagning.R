### OVERVÅGNING: MISTÆNKELIGE FLY OVER NORDSØEN ###
# HVAD GØR DET HER SCRIPT? Det kan køre ALENE og finder mistænkelige (cirklende) fly
# i Nordsø-boksen, ÉN gang. Kør det oppefra og ned. Det er den del, cron ville køre hver time.
# INDHOLDSFORTEGNELSE
## Opsætning
## Funktioner (hent_rute, maks_drej)
## Hent fly og ruter
## Find mistænkelige fly og gem listen
## Mail (vises kun)

#______________________________________________________________________________#
## OPSÆTNING

# INDSTILLINGER (KAN ÆNDRES)
max_fly <- 15          # ANTAL FLY JEG HENTER RUTE FOR (15 = TEST. SÆT TIL Inf FOR ALLE FLY)
graense <- 300         # GRÆNSE FOR DREJNING I GRADER

library(jsonlite)
library(httr)
library(dplyr)

source("util.R")       # getToken() OG getRawFromUrl()

# ADRESSER (TEKST)
base_url  <- "https://opensky-network.org/api"
endpointS <- "/states/all"
endpointT <- "/tracks/all"

# KOLONNENAVNE (VEKTORER)
colnavne_test <- c("icao24","callsign","startTime","endTime","time","lat","lng","alt","crs","grd")
df_navne      <- readRDS("vars.rds")        

# NORDSØ-BOKSEN (KILDE: WULF getCircI.R)
lamin <- 52.055129
lamax <- 56.196869
lomin <- -6.065140
lomax <- 4.305954

token <- getToken()

if (!dir.exists("output")) dir.create("output")      # MAPPE TIL RESULTATER

#______________________________________________________________________________#
## FUNKTIONER (KOPI AF FUNKTIONERNE I Opgave_3.R, SÅ SCRIPTET KAN KØRE ALENE)

# BRUGES TIL: AT HENTE RUTEN FOR ÉT FLY FRA OPENSKY
# INPUT  = ICAO (TEKST, ÉT FLY-ID)
# OUTPUT = DATAFRAME MED 10 KOLONNER, ELLER NULL HVIS FLYET IKKE HAR EN RUTE
# BRUGES I: afsnit 3 (loopet)
hent_rute <- function(icao){
  url <- paste0(base_url, endpointT, "?icao24=", icao, "&time=0")
  raw <- getRawFromUrl(url, token)
  if (raw$status_code != 200) {
    return(NULL)
  }
  current_fly   <- content(raw, as = "text", encoding = "UTF-8")
  currentJS_fly <- fromJSON(current_fly)
  fly_df        <- as.data.frame(currentJS_fly)
  colnames(fly_df) <- colnavne_test
  return(fly_df)
}

# BRUGES TIL: AT MÅLE STØRSTE SAMLEDE DREJNING INDEN FOR ET GLIDENDE VINDUE
# INPUT  = KURS (VEKTOR, GRADER), K (VINDUE, STANDARD 100 MÅLINGER)
# OUTPUT = ÉT TAL (GRADER)
# BRUGES I: afsnit 4
maks_drej <- function(kurs, k = 100){
  d <- diff(kurs)
  d <- (d + 180) %% 360 - 180
  if (length(d) <= k) {
    return(abs(sum(d)))
  }
  cs     <- cumsum(d)
  vindue <- cs[(k + 1):length(cs)] - cs[1:(length(cs) - k)]
  return(max(abs(vindue)))
}

#______________________________________________________________________________#
## HENT FLY OG RUTER
## HER BEGYNDER HENTNINGEN ##

# FLYLISTE
url_m  <- paste0(base_url, endpointS, "?lamin=", lamin, "&lomin=", lomin,
                 "&lamax=", lamax, "&lomax=", lomax)
rawres <- getRawFromUrl(url_m, token)
stopifnot(rawres$status_code == 200)                       

current   <- content(rawres, as = "text", encoding = "UTF-8")
currentJS <- fromJSON(current)
fly_nu    <- as.data.frame(currentJS$states)               
colnames(fly_nu) <- df_navne

ids <- fly_nu$icao24                                       
ids <- ids[1:min(max_fly, length(ids))]

# RUTE FOR HVERT FLY (tryCatch: GÅR ET FLY GALT, GÅR VI VIDERE)
ruter <- list()                                           
for (i in 1:length(ids)) {
  ruter[[i]] <- tryCatch( { hent_rute(ids[[i]]) },        
                          error = function(e) NULL )
  Sys.sleep(1)
}
alle <- bind_rows(ruter)                                  
nrow(alle)
## HENTNING SLUT ##

#______________________________________________________________________________#
## FIND MISTÆNKELIGE FLY OG GEM LISTEN
mistaenkelige <- data.frame()
if (nrow(alle) > 0) {
  maal_nu <- alle |>
    arrange(icao24, time) |>
    group_by(icao24) |>
    filter(n() > 5) |>
    summarise(maks_dr = maks_drej(crs))                
  mistaenkelige <- maal_nu |> filter(maks_dr > graense)
}

# GEM LISTEN MED DATO OG KLOKKESLÆT I NAVNET (EN FIL PR. KØRSEL)
fil <- paste0("output/mistaenkelige_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv")
write.csv(mistaenkelige, fil, row.names = FALSE)
cat("Gemt:", fil, "\n")

#______________________________________________________________________________#
## MAIL (VISES KUN I KONSOLLEN, SENDES IKKE RIGTIGT)
if (nrow(mistaenkelige) > 0) {
  tekst <- paste0("Mistænkelige fly (", nrow(mistaenkelige), "): ",
                  paste(mistaenkelige$icao24, collapse = ", "))
  til   <- "sigint-20@fe.dk"
  emne  <- "Mistænkelige fly over Nordsøen"
  cat("Til:", til, "\nEmne:", emne, "\n\n", tekst, "\n")
} else {
  cat("Alt er under kontrol\n")
}
