# =============================================================
# Rensning af newhomes.csv (det datasæt vores underviser (Wulf)
# har bekræftet vi må bruge - se Slack-samtale d. 20/9-2026).
#
# newhomes.csv er meget større end det oprindelige OLA 1-datasæt
# (11.900 rå rækker mod 2.552) og indeholder tre variabler vi
# efterspurgte i den oprindelige OLA 1-rapport, men ikke havde:
#   - bolig_id  (unikt ID for hver bolig)
#   - type      (boligtype: Villa, Ejerlejlighed, Rækkehus mv.)
#   - energi    (energimærke)
#
# Til gengæld er selve formatet rodet: adresse, postnr og by er
# klistret sammen i én tekststreng, og alle måltal (m², kr., Vær.
# osv.) er gemt som tekst med enheder indeni.
# =============================================================

library(dplyr)
library(readr)
library(stringr)

# -------------------------------------------------------------
# 1. Indlæs og fjern helt tomme rækker
# -------------------------------------------------------------
newhomes_raw <- read_csv(
  "newhomes.csv",
  col_types = cols(.default = col_character())
) %>%
  select(-1)  # den navnløse indeks-kolonne fra scrapingen

antal_foer <- nrow(newhomes_raw)
newhomes_raw <- newhomes_raw %>% filter(!is.na(bolig_id))
cat("Rådata:", antal_foer, "rækker ->", nrow(newhomes_raw),
    "efter fjernelse af", antal_foer - nrow(newhomes_raw), "helt tomme rækker\n")

# -------------------------------------------------------------
# 2. Fjern dubletter (samme bolig_id)
# -------------------------------------------------------------
# Undersøgt separat: dubletterne opstår fordi et prisfald-badge
# (fx "(-14%)") på nogle boligkort har skubbet "zip"-feltet ud af
# sin normale værdi under scrapingen, hvilket har genereret to
# råder for samme bolig_id - én med korrekt zip, én uden. De
# øvrige kolonner (pris, størrelse, type osv.) er upåvirkede.
# Vi beholder derfor bare den først fundne forekomst.
antal_foer <- nrow(newhomes_raw)
newhomes_raw <- newhomes_raw %>% distinct(bolig_id, .keep_all = TRUE)
cat("Fjernet", antal_foer - nrow(newhomes_raw), "dubletter (samme bolig_id)\n")

# -------------------------------------------------------------
# 3. Split adresse-slug i vej / vejnr / etage / side / postnr / by
# -------------------------------------------------------------
# Eksempler:
#   "elmekrogen-19-3200-helsinge"          -> ingen etage/side
#   "parken-12-0-th-3480-fredensborg"      -> etage 0, side "th"
#   "hyltebjerg-alle-50b-0-th-2720-vanloese"
adresse_moenster <- "^(.+?)-([0-9]+[a-zA-Z]?)(?:-([0-9]+)-(th|tv|mf))?-([0-9]{4})-(.+)$"

slug <- gsub("^/adresse/", "", newhomes_raw$addr)
m <- str_match(slug, adresse_moenster)

newhomes <- newhomes_raw %>%
  mutate(
    vej    = m[, 2],
    vejnr  = m[, 3],
    etage  = as.numeric(m[, 4]),
    side   = m[, 5],
    postnr = as.numeric(m[, 6]),
    by     = m[, 7]
  )

cat("\nAdresser der IKKE kunne splittes:", sum(is.na(newhomes$vej)),
    "af", nrow(newhomes), "\n")
# Disse beholdes stadig i datasættet - de mangler bare vej/postnr/by,
# ligesom nogle rækker gjorde i det oprindelige OLA 1-datasæt.

# -------------------------------------------------------------
# 4. Ryd talkolonner - hver kolonne har sit eget tekstformat
# -------------------------------------------------------------

# Særtilfælde opdaget ved inspektion: for boliger af typen "Helårsgrund"
# og "Fritidsgrund" (rene grunde uden bygning) findes der ingen bygnings-
# størrelse (kvm) på kildesiden. Det har forskudt de to følgende felter i
# den rå scraping, så "kvm" reelt indeholder ejerudgiften, og "ejerudg"
# reelt indeholder grundstørrelsen. Kolonnen "grund" indeholder i disse
# tilfælde en ugyldig værdi og bruges ikke. Værelser/liggetid/opført er
# upåvirket og stemmer fortsat med deres eget kolonnenavn.
er_grund_uden_bygning <- str_detect(newhomes$kvm, "^Ejerudg\\.|^Ydelse")
cat("\nRækker uden bygningsstørrelse (rene grunde, felter forskudt i rådata):",
    sum(er_grund_uden_bygning), "\n")

udgift_kilde <- ifelse(er_grund_uden_bygning, newhomes$kvm, newhomes$ejerudg)
grund_kilde  <- ifelse(er_grund_uden_bygning, newhomes$ejerudg, newhomes$grund)

# NB: ifelse() udregner altid BÅDE ja- og nej-grenen for alle rækker, før
# den vælger den rigtige værdi. Det giver harmløse "NAs introduced by
# coercion"-advarsler for de rækker hvor den kasserede gren forsøger at
# omdanne en tekst som "Ejerudg. 494 kr./md" til et tal via m²-formlen.
# Advarslerne er derfor forventede og uden betydning - vi undertrykker dem
# med suppressWarnings() i stedet for at lade dem forurene outputtet.
newhomes <- suppressWarnings(newhomes %>%
  mutate(
    pris      = as.numeric(gsub("\\.", "", gsub(" kr\\.", "", pris))),

    # Reel bygningsstørrelse findes ikke for rene grunde
    størrelse = ifelse(er_grund_uden_bygning, NA_real_,
                        as.numeric(gsub(" m²", "", kvm))),

    # "Grund - m²" betyder ingen selvstændig grund (typisk ejerlejlighed)
    grund     = ifelse(str_detect(grund_kilde, "^Grund -"), NA_real_,
                        as.numeric(gsub("Grund | m²|\\.", "", grund_kilde))),

    # "- Vær." betyder ukendt/ikke oplyst
    værelser  = ifelse(vaer == "- Vær.", NA_real_,
                        as.numeric(gsub(" Vær\\.", "", vaer))),

    opført    = as.numeric(gsub("Opført ", "", alder)),

    # "-" betyder ikke oplyst liggetid
    liggetid  = ifelse(liggetid == "-", NA_real_,
                        as.numeric(gsub(" dage?", "", liggetid))),

    # ejerudg-feltet bruger to forskellige labels: "Ejerudg." (ejerudgift)
    # og "Ydelse" (lånets ydelse) - det er ikke nødvendigvis det samme
    # begreb, så vi gemmer hvilken type det er, ved siden af beløbet.
    udgift_type = case_when(
      str_detect(udgift_kilde, "^Ejerudg\\.") ~ "Ejerudgift",
      str_detect(udgift_kilde, "^Ydelse")     ~ "Ydelse",
      TRUE ~ NA_character_
    ),
    # Mønsteret skal starte med et ciffer: "[0-9.]+" ramte punktummet i
    # "Ejerudg." først, og så blev tallet tomt (NA) for næsten alle boliger.
    mdudg = as.numeric(gsub("\\.", "", str_extract(udgift_kilde, "[0-9][0-9.]*"))),

    # Energimærke: "Energimærke C" -> "C", "Intet energimærke" -> NA
    energiniveau = ifelse(energi == "Intet energimærke", NA_character_,
                           gsub("Energimærke ", "", energi)),

    # kvmpris findes ikke i newhomes - beregnes i stedet ud fra pris/størrelse
    # (også mere pålideligt end det oprindelige datasæts kvmpris-felt, som vi
    # tidligere fandt afveg fra pris/størrelse i ca. 33% af tilfældene).
    # For rene grunde (ingen bygningsstørrelse) bliver kvmpris NA.
    kvmpris = pris / størrelse
  ))

# -------------------------------------------------------------
# 5. Split boligtype i primær og sekundær kategori
# -------------------------------------------------------------
# Nogle rækker har fx "Villa/Fritidsbolig" - vi tager den første som
# den primære boligtype, og gemmer resten separat.
type_split <- str_split_fixed(newhomes$type, "/", 2)
newhomes <- newhomes %>%
  mutate(
    boligtype           = type_split[, 1],
    boligtype_sekundaer  = ifelse(type_split[, 2] == "", NA_character_, type_split[, 2])
  )

cat("\nBoligtype-fordeling (primær):\n")
print(sort(table(newhomes$boligtype), decreasing = TRUE))

# -------------------------------------------------------------
# 6. Outliers - samme princip som i det oprindelige datasæt: flag, slet ikke
# -------------------------------------------------------------
newhomes <- newhomes %>%
  mutate(outlier_opfoert_mistaenkt = !is.na(opført) & opført < 1500)

cat("\nRækker med opført < 1500 (mistænkt fejl):",
    sum(newhomes$outlier_opfoert_mistaenkt), "\n")

# -------------------------------------------------------------
# 7. Feature engineering - samme referenceår som i det andet datasæt
# -------------------------------------------------------------
reference_aar <- 2026
newhomes <- newhomes %>%
  mutate(boligens_alder = reference_aar - opført)

# -------------------------------------------------------------
# 8. Vælg og gem de relevante kolonner
# -------------------------------------------------------------
newhomes_clean <- newhomes %>%
  select(
    bolig_id, pris, vej, vejnr, etage, side, postnr, by,
    kvmpris, størrelse, mdudg, udgift_type, grund, værelser,
    liggetid, opført, boligens_alder,
    boligtype, boligtype_sekundaer, energiniveau,
    outlier_opfoert_mistaenkt
  )

write_csv(newhomes_clean, "data/Newhomes_clean.csv")
saveRDS(newhomes_clean, "data/Newhomes_clean.rds")

cat("\n--- Færdig ---\n")
cat("Renset newhomes-datasæt gemt som data/Newhomes_clean.csv og .rds\n")
cat("Endeligt antal rækker:", nrow(newhomes_clean), "\n")
