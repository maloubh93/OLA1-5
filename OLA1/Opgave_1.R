# ============================================================================
# OLA1
# ÅBEN OLA1.Rproj FØR DU KØRER 
# Forfatter: Malou Bernt | GitHub: <link>
# ============================================================================
# INDHOLDSFORTEGNELSE
# Pakker
# Hent data
# Funktioner
# Opgave 1.2


#______________________________________________________________________________#
# PAKKER
library(tidyverse)


#______________________________________________________________________________#
# HENT DATA
boliger <- read_csv("Data/Rådata/Boliger_samlet.csv", show_col_types = FALSE)
dim(boliger)
glimpse(boliger)
#______________________________________________________________________________#
# 2. FUNKTIONER
# BRUGES TIL:
# INPUT  =
# OUTPUT =
# BRUGES I:

# BRUGES TIL: AT LOKALISERE EN BOLIG 
# INPUT  = ADRESSE, VEJNUMMER OG POSTNUMMER
# OUTPUT = Bolig 
# BRUGES I: opgave 1.1 find bolig 
sog_bolig <- function( sog_vej, sog_vejnr, sog_postnr){
  filter(boliger,
         vej == sog_vej,
         vejnr == sog_vejnr,
         postnr == sog_postnr
  )
}

#______________________________________________________________________________#
# OPGAVE 1.1

# FUNKTION sog_bolig
# BOLIG 1
sog_bolig("tousvej", "106", 8230)

# BOLIG 2
sog_bolig("egevej", "20",7100)

filter(boliger, vej=="tousvej", vejnr=="106", postnr==8230)
filter(boliger, vej=="egevej", vejnr=="20", postnr==7100)

boliger |> count(kilde)

#______________________________________________________________________________#
# OPGAVE 1.2

# BOLIG 1

# BOLIG 2
