# =============================================================
# OLA 1 - revurderet
# Bruger det udvidede datasæt (Newhomes + OLA 1-boliger)
# Kør scriptet med OLA1-mappen som working directory (åbn OLA 1.Rproj)
# =============================================================

library(tidyverse)

# =============================================================
# Opgave 1 - Data Science Modellen
# =============================================================

# -------------------------------------------------------------
# 1.1 Find data
# -------------------------------------------------------------

# Trin 1: indlæs datasættet og få overblik
boliger <- read_csv("Data/Rådata/Boliger_samlet.csv", show_col_types = FALSE)
dim(boliger)       # rækker og kolonner
glimpse(boliger)   # alle kolonner med datatype

# Trin 2: find de to huse fra opgaven (præcist match på adresse)
# Hus 1: Tousvej 106, 8230 Åbyhøj
hus1 <- boliger %>%
  filter(vej == "tousvej", vejnr == "106", postnr == 8230)
hus1

# Hus 2: Egevej 20, 7100 Vejle
hus2 <- boliger %>%
  filter(vej == "egevej", vejnr == "20", postnr == 7100)
hus2
