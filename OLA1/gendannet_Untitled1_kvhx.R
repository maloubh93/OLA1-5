library(dplyr)
library(tidyverse)
library()
library()
library()

# Hent data
boliger <- read_csv("Data/Rådata/Boliger_samlet.csv", show_col_types = FALSE)
dim(boliger)
glimpse(boliger)

# Opgave 1 
## 1.1 find data

# lav en funktion der kan hente boliger
sog_bolig <- function( sog_vej, sog_vejnr, sog_postnr){
    filter(boliger,
    vej == sog_vej,
    vejnr == sog_vejnr,
    postnr == sog_postnr
  )
}

# bolig 1
sog_bolig("tousvej", "106", 8230)

# bolig 2
sog_bolig("egevej", "20",7100)

# søg med filter
filter(boliger, vej=="tousvej", vejnr=="106", postnr==8230)
filter(boliger, vej=="egevej", vejnr=="20", postnr==7100)

# antagelse : man kan ikke kun søge på vej og vejnr
boliger |> filter(
  !is.na(vej), 
  !is.na(vejnr)) |> 
  count(vej, vejnr) |> 
  filter(n > 1) |> 
nrow()

# Her optræder 343 forskellige adresser på mere end 1 række dvs. der er 343 rækker med samme adresse

# antagelse : man kan ikke kun søge på vej,vejnr og postnr
boliger |> filter(
  !is.na(vej), 
  !is.na(vejnr), 
  !is.na(postnr)) |> 
  count(vej, vejnr, postnr) |> 
  filter(n > 1) |> 
nrow()
# Her optræder 56 forskellige adresser på mere end 1 række på trods af det nye filter postnr.

# Hvilken type bolig er det?
dubletter <- boliger |> filter(
  !is.na(vej), 
  !is.na(vejnr), 
  !is.na(postnr)) |> 
  count(vej, vejnr, postnr) |> 
    filter(n > 1) 

nrow(dubletter)

boliger |> semi_join(dubletter, join_by(vej, vejnr, postnr)) |> 
  count(boligtype) |> 
  print()
  
# Genskab KVHX nøgle

test <- boliger |> 
  mutate(adresse_nogle=paste(postnr, vej, vejnr, etage, side, sep = "_")) |> 
  mutate(annonce_nogle=paste(adresse_nogle, bolig_id, sep = "_"))
  
# Test nye nøgler virker
test |> filter(
  vej == "aegirsvej",
  vejnr == "7") |> 
  select(adresse_nogle, annonce_nogle, etage, side, pris)
)

test |> count(adresse_nogle) |> 
  filter(n > 1) |> 
  nrow()
test |> count(annonce_nogle) |> 
  filter(n > 1) |> 
  nrow()
