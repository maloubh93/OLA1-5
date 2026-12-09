### OPGAVE 3 OPENSKY ###
# INDHOLDSFORTEGNELSE
## Opsætning
## Funktioner (fly_plot, hent_rute, maks_drej)
## Opgave 3.1 og 3.2: frisk liste og ét fly
## Opgave 3.3: hent ruter for alle fly
## Opgave 3.4: min algoritme
## Opgave 3.5: automatisering (se Overvaagning.R)

#______________________________________________________________________________#
## OPSÆTNING
library(stringr)
library(jsonlite)
library(httr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(maps)

# ÆNDRE TIL TRUE HVIS DET SKAL HENTES IGEN (FLYLISTE OG RUTER)
hent_igen <- FALSE

# util.R INDEHOLDER 2 FUNKTIONER FRA UNDERVISNINGEN
#   getToken()                - HENTER ADGANGSNØGLE
#   getRawFromUrl(url, token) - SENDER GET-KALD MED TOKEN
source("util.R")

# ADRESSER (TEKST)
base_url  <- "https://opensky-network.org/api"
endpointS <- "/states/all"      # ALLE FLY LIGE NU
endpointT <- "/tracks/all"      # ÉT FLYS RUTE

# KOLONNENAVNE TIL EN RUTE (VEKTOR MED 10 TEKSTER, KILDE: WULF getCircI.R)
colnavne_test <- c("icao24","callsign","startTime","endTime","time","lat","lng","alt","crs","grd")

# KILDER TIL PLOTS
# DATOEN KOMMER FRA FILEN, SÅ DEN ALTID PASSER
kilde_mbh <- paste0("Data: OpenSky Network. Graf: genereret i RStudio. Hentet: ",
                    format(file.mtime("fly_liste.rds"), "%d-%m-%Y"))
kilde_wulf <- "Data: OpenSky Network (rds-fil fra Thorbjørn Wulf, 23-10-2025). Graf: genereret i RStudio"

#______________________________________________________________________________#
## FUNKTIONER

# BRUGES TIL: AT TEGNE 3 PLOTS FOR ÉT FLY (RUTE, KURS OVER TID, HØJDE OVER TID)
# INPUT  = DF (DATAFRAME MED EN RUTE), NAVN (TEKST TIL TITLEN), KILDE (TEKST TIL KILDEN)
# OUTPUT = 3 PLOTS (PRINTES), INGEN RETURVÆRDI
# BRUGES I: afsnit 3 (3.2) og afsnit 5 (3.4)
fly_plot <- function(df, navn, kilde) {
  df <- df |> mutate(tid = with_tz(as_datetime(time), "Europe/Copenhagen"))
  rute <- ggplot(df, aes(x = lng, y = lat)) +
    geom_path(colour = "firebrick", linewidth = 1) +
    coord_quickmap() +
    labs(title = paste("Rute:", navn), x = "Længdegrad", y = "Breddegrad",
         caption = kilde) +
    theme_minimal()
  kurs <- ggplot(df, aes(x = tid, y = crs)) +
    geom_line(colour = "darkgreen") +
    labs(title = paste("Kurs over tid:", navn), x = "Tid", y = "Kurs (grader)",
         caption = kilde) +
    theme_minimal()
  hoejde <- ggplot(df, aes(x = tid, y = alt)) +
    geom_line(colour = "steelblue") +
    labs(title = paste("Højde over tid:", navn), x = "Tid", y = "Højde (meter)",
         caption = kilde) +
    theme_minimal()
  print(rute)
  print(kurs)
  print(hoejde)
}


# BRUGES TIL: AT HENTE RUTEN FOR ÉT FLY FRA OPENSKY
# INPUT  = ICAO (TEKST, ÉT FLY-ID, FX fly_id[[11]])
# OUTPUT = DATAFRAME MED 10 KOLONNER, ELLER NULL HVIS FLYET IKKE HAR EN RUTE (STATUS IKKE 200)
# BRUGER OBJEKTET token (LAVES I AFSNIT 3)
# BRUGES I: afsnit 3 (test) og afsnit 4 (loop over alle fly)
hent_rute <- function(icao){
  url <- paste0(base_url, endpointT, "?icao24=", icao, "&time=0")
  raw <- getRawFromUrl(url, token)
  if (raw$status_code != 200) {          # FX 404 = INGEN RUTE
    return(NULL)
  }
  current_fly   <- content(raw, as = "text", encoding = "UTF-8")
  currentJS_fly <- fromJSON(current_fly)
  fly_df        <- as.data.frame(currentJS_fly)   # HELE LISTEN (KILDE: WULF)
  colnames(fly_df) <- colnavne_test
  return(fly_df)
}


# BRUGES TIL: AT MÅLE, HVOR MEGET ET FLY DREJER MAKSIMALT INDEN FOR ET GLIDENDE VINDUE (MIN ALGORITME)
# INPUT  = KURS (VEKTOR MED KURSEN I GRADER), K (VINDUETS STØRRELSE, STANDARD 100 MÅLINGER)
# OUTPUT = ÉT TAL: STØRSTE SAMLEDE DREJNING I GRADER
# BRUGES I: afsnit 5 (3.4)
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
## OPGAVE 3.1 OG 3.2: FRISK LISTE AF FLY OG ÉT FLY

# TOKEN (UDLØBER EFTER EN TID: KØR IGEN HVIS STATUS ER 401)
token <- getToken()

# NORDSØ-BOKSEN (KILDE: WULF getCircI.R)
lamin <- 52.055129
lamax <- 56.196869
lomin <- -6.065140
lomax <- 4.305954

# ADRESSEN TIL KALDET (TEKST)
fullurl <- paste0(base_url, endpointS, "?lamin=", lamin, "&lomin=", lomin,
                  "&lamax=", lamax, "&lomax=", lomax)
#______________________________________________________________________________#
## HER BEGYNDER HENTNINGEN AF FLYLISTEN ##
if (hent_igen) {
  rawres <- getRawFromUrl(fullurl, token)
  stopifnot(rawres$status_code == 200)                        
  current   <- content(rawres, as = "text", encoding = "UTF-8")  
  currentJS <- fromJSON(current)                                
  currentDF <- as.data.frame(currentJS$states)                  
  colnames(currentDF) <- readRDS("vars.rds")                     
  saveRDS(currentDF, "fly_liste.rds")
} else {
  currentDF <- readRDS("fly_liste.rds")
}
## HENTNING SLUT ##
#______________________________________________________________________________#
dim(currentDF)

# VEKTOR MED FLYENES ID (icao24)
fly_id <- currentDF$icao24
length(fly_id)

# BARPLOT: DE 10 HYPPIGSTE LANDE (dplyr TÆLLER, ggplot TEGNER)
currentDF |>
  count(origin_country) |>
  slice_max(n, n = 10) |>
  ggplot(aes(x = reorder(origin_country, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Flyenes oprindelsesland i Nordsø-boksen",
       subtitle = "De 10 hyppigste lande, øjebliksbillede",
       x = NULL, y = "Antal fly", caption = kilde_mbh) +
  theme_minimal()

# KORT: NORDSØ-BOKSEN OG FLYENE I DEN
# longitude/latitude ER TEKST I currentDF, SÅ DE SKAL GØRES TIL TAL
fly_pos <- currentDF |>
  mutate(lng = as.numeric(longitude), lat = as.numeric(latitude)) |>
  filter(!is.na(lng), !is.na(lat))

verden <- map_data("world")

ggplot() +
  geom_polygon(data = verden, aes(x = long, y = lat, group = group),
               fill = "darkseagreen3", colour = "grey40") +                  # LAND
  annotate("rect", xmin = lomin, xmax = lomax, ymin = lamin, ymax = lamax,
           fill = NA, colour = "firebrick", linewidth = 1) +                 # BOKSEN
  geom_point(data = fly_pos, aes(x = lng, y = lat), colour = "navy", size = 1.8) +
  coord_quickmap(xlim = c(-10, 9), ylim = c(50, 58.5)) +
  labs(title = "Nordsø-boksen og flyene i den",
       subtitle = paste(nrow(fly_pos), "fly, øjebliksbillede"),
       x = "Længdegrad", y = "Breddegrad", caption = kilde_mbh) +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "lightblue", colour = NA),   # HAV
        panel.grid = element_line(colour = "white", linewidth = 0.3))

ggsave("graf_nordsoboks.png", width = 8, height = 6, dpi = 150)

#______________________________________________________________________________#
## OPGAVE 3.2: ÉT FLY (OG ET CIRKLENDE FLY TIL SAMMENLIGNING)

# VÆLG ÉT FLY FRA VEKTOREN OG HENT RUTEN MED MIN FUNKTION
test_fly <- fly_id[[8]]
fly <- hent_rute(test_fly)          
if (is.null(fly)) {                 # FLYET ER LANDET, OG RUTEN FINDES IKKE MERE (404)
  fly <- readRDS("alle_ruter.rds") |> filter(icao24 == test_fly)  
}
dim(fly)

# 3 PLOTS FOR DET NORMALE FLY
fly_plot(fly, paste("fly ICAO", test_fly), kilde_mbh)     

# ET AF WULFS CIRKLENDE FLY (KILDE: WULFS rds-FIL)
circ <- readRDS("circjet.rds")
dim(circ)
fly_plot(circ, "cirklende fly ICAO407e67", kilde_wulf)

#______________________________________________________________________________#
## OPGAVE 3.3: HENT RUTER FOR ALLE FLY

## HER BEGYNDER HENTNINGEN AF ALLE RUTER ##
if (hent_igen) {
  ruter_alle <- list()                                   
  for (i in 1:length(fly_id)) {
    ruter_alle[[i]] <- tryCatch(
      { hent_rute(fly_id[[i]]) },                        
      error = function(e) {
        cat("Fejl ved fly", i, ":", conditionMessage(e), "\n")
        NULL
      }
    )
    Sys.sleep(1)
  }
  alle_ruter_df <- bind_rows(ruter_alle)                 
  saveRDS(alle_ruter_df, "alle_ruter.rds")
} else {
  alle_ruter_df <- readRDS("alle_ruter.rds")
}
## HENTNING SLUT ##
#______________________________________________________________________________#
# TJEK
dim(alle_ruter_df)
fly_med_rute  <- length(unique(alle_ruter_df$icao24))    
fly_uden_rute <- length(fly_id) - fly_med_rute           
fly_med_rute
fly_uden_rute

# STANDARDAFVIGELSE PÅ KURSEN PR. FLY (dplyr)
sd_fly <- alle_ruter_df |>
  group_by(icao24) |>
  summarise(sdcourse = sd(crs, na.rm = TRUE))
dim(sd_fly)
summary(sd_fly$sdcourse)

#______________________________________________________________________________#
## OPGAVE 3.4: MIN EGEN ALGORITME

# WULFS CIRKLENDE FLY (KILDE: WULFS rds-FILER). circ ER LÆST I AFSNIT 3.
circ2 <- readRDS("circjet2.rds");  circ3 <- readRDS("circjet3.rds")
circ4 <- readRDS("circjet4.rds");  circ5 <- readRDS("circjet5.rds")
circ6 <- readRDS("circjet6.rds");  circ7 <- readRDS("circjet7.rds")
circ_MT  <- readRDS("circMT.rds")
circ_cph <- readRDS("circjetcph.rds")
norm_cph <- readRDS("normjetcph.rds")

circ_alle <- bind_rows(circ, circ2, circ3, circ4, circ5, circ6, circ7)   # DATAFRAME, 7 CIRKLENDE FLY

# ALT SAMLET I ÉT DATAFRAME: MINE FLY + WULFS CIRKLENDE + WULFS NORMALE
samlet <- bind_rows(alle_ruter_df, circ_alle, circ_MT, circ_cph, norm_cph)
dim(samlet)
length(unique(samlet$icao24))

# ICAO PÅ DE FLY, SOM VED ER CIRKLENDE (VEKTOR)
circ_ids <- unique(c(circ_alle$icao24, circ_MT$icao24, circ_cph$icao24))
length(circ_ids)

# MÅL PR. FLY: ÉN RÆKKE PR. FLY 
maal <- samlet |>
  arrange(icao24, time) |>
  group_by(icao24) |>
  filter(n() > 5) |>                                      
  summarise(
    sdcourse  = sd(crs, na.rm = TRUE),                    
    lmres     = sd(residuals(lm(lat ~ lng))),             
    flyvet    = sum(sqrt(diff(lat)^2 + diff(lng)^2)),     
    luftlinje = sqrt((last(lat) - first(lat))^2 + (last(lng) - first(lng))^2),
    min_algo  = flyvet / luftlinje,                       
    maks_dr   = maks_drej(crs)                            
  ) |>
  mutate(isOff = ifelse(icao24 %in% circ_ids, 1, 0))      
dim(maal)
table(maal$isOff)

# KAN MÅLENE SKILLE DE CIRKLENDE FRA DE ØVRIGE?
maal |>
  group_by(isOff) |>
  summarise(antal      = n(),
            med_sd     = median(sdcourse),
            med_lmres  = median(lmres),
            med_algo   = median(min_algo),
            min_maks   = min(maks_dr),
            med_maks   = median(maks_dr))

#______________________________________________________________________________#
# TEST: HVOR HØJ SKAL GRÆNSEN VÆRE?
graenser <- c(250, 300, 350, 400, 450)
for (g in graenser) {
  fanget <- sum(maal$isOff == 1 & maal$maks_dr > g)      
  andre  <- sum(maal$isOff == 0 & maal$maks_dr > g)      
  cat("Grænse", g, ":", fanget, "af 9 fanget,", andre, "øvrige markeret\n")
}

# DE ØVRIGE FLY MED DEN STØRSTE DREJNING (MULIGE NYE CIRKLENDE FLY ELLER FALSKE ALARMER)
maal |> filter(isOff == 0) |> arrange(desc(maks_dr)) |> head(10)

# RESULTATET 
resultat <- maal |>
  mutate(myOwnAlg = ifelse(maks_dr > 300, 1, 0)) |>      
  select(icao = icao24, sdcourse, lmres, myOwnAlg, isOff)
dim(resultat)
head(resultat)
table(isOff = resultat$isOff, myOwnAlg = resultat$myOwnAlg)

#______________________________________________________________________________#
## OPGAVE 3.5: AUTOMATISERING

# HVAD GØR OVERVÅGNINGEN? (SE SCRIPTET Overvaagning.R)
#   1. HENTER FLYENE I NORDSØ-BOKSEN
#   2. HENTER RUTEN FOR HVERT FLY
#   3. MÅLER DREJNINGEN (maks_drej) OG FINDER FLY OVER 300 GRADER
#   4. GEMMER LISTEN I output/mistaenkelige_<dato>_<tid>.csv
#   5. VISER EN MAIL TIL sigint-20@fe.dk (SENDES IKKE RIGTIGT)
#
# PLANLAGT KØRSEL: PÅ EN SERVER KUNNE cron KØRE SCRIPTET HVER TIME:
#   0 * * * * cd <mappen> && Rscript Overvaagning.R

# ÆNDRE TIL TRUE FOR AT SIMULERE 3 PLANLAGTE KØRSLER (TAGER CA. 3 MINUTTER)
koer_simulation <- FALSE

## HER BEGYNDER SIMULERINGEN ##
if (koer_simulation) {
  for (k in 1:3) {
    cat("Kørsel", k, "kl.", format(Sys.time(), "%H:%M"), "\n")
    source("Overvaagning.R")                  # HER BRUGER JEG Overvaagning.R
    Sys.sleep(60)
  }
}
## SIMULERING SLUT ##
