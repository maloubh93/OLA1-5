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

# -------------------------------------------------------------
# 4. Ryd talkolonner - hver kolonne har sit eget tekstformat
# -------------------------------------------------------------
er_grund_uden_bygning <- str_detect(newhomes$kvm, "^Ejerudg\\.|^Ydelse")
cat("\nRækker uden bygningsstørrelse (rene grunde, felter forskudt i rådata):",
    sum(er_grund_uden_bygning), "\n")

udgift_kilde <- ifelse(er_grund_uden_bygning, newhomes$kvm, newhomes$ejerudg)
grund_kilde  <- ifelse(er_grund_uden_bygning, newhomes$ejerudg, newhomes$grund)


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
                                 mdudg = as.numeric(gsub("\\.", "", str_extract(udgift_kilde, "[0-9.]+"))),
                                 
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



# =============================================================
# Kombinerer det oprindelige OLA 1-datasæt (Boligsiden_clean) med
# det nye, større newhomes-datasæt (Newhomes_clean) til ét samlet
# datasæt.
#
# Vores underviser har bekræftet at vi må bruge begge datasæt (se
# Slack-samtale d. 20/9-2026), men anbefalede at gå med det, der har
# flest observationer. Vi udnytter derfor begge:
#   - Newhomes er grundstammen (11.339 boliger, med boligtype,
#     energimærke og unikt ID)
#   - De rækker fra det oprindelige OLA 1-datasæt, der IKKE allerede
#     findes i Newhomes (matchet på adresse), tilføjes som ekstra
#     observationer
#
# Kør Revurderet datascript.R og Newhomes_rensning.R først.
# =============================================================

library(dplyr)
library(readr)

boligsiden <- readRDS("data/Boligsiden_clean.rds")
newhomes   <- readRDS("data/Newhomes_clean.rds")

# -------------------------------------------------------------
# 1. Byg en matchnøgle på adresse (vej + vejnr + postnr) i begge
# -------------------------------------------------------------
lav_noegle <- function(vej, vejnr, postnr) {
  paste(tolower(trimws(vej)), trimws(vejnr), trimws(postnr), sep = "_")
}

boligsiden <- boligsiden %>%
  mutate(
    har_adresse = !is.na(vej) & !is.na(vejnr) & !is.na(postnr),
    noegle = ifelse(har_adresse, lav_noegle(vej, vejnr, postnr), NA_character_)
  )

newhomes_noegler <- newhomes %>%
  filter(!is.na(vej), !is.na(vejnr), !is.na(postnr)) %>%
  mutate(noegle = lav_noegle(vej, vejnr, postnr)) %>%
  pull(noegle) %>%
  unique()

# -------------------------------------------------------------
# 2. Fjern rækker fra det gamle datasæt der allerede findes i Newhomes
# -------------------------------------------------------------
antal_foer <- nrow(boligsiden)
boligsiden_unik <- boligsiden %>%
  filter(is.na(noegle) | !(noegle %in% newhomes_noegler))

cat("OLA 1-datasæt: fjernet", antal_foer - nrow(boligsiden_unik),
    "rækker der allerede findes i Newhomes (samme adresse)\n")
cat("OLA 1-rækker der tilføjes som nye observationer:", nrow(boligsiden_unik), "\n")
cat("Newhomes-rækker:", nrow(newhomes), "\n")

# -------------------------------------------------------------
# 3. Byg et fælles skema og saml datasættene
# -------------------------------------------------------------
newhomes_fælles <- newhomes %>%
  transmute(
    kilde = "Newhomes",
    bolig_id,
    pris, vej, vejnr = as.character(vejnr), postnr, by,
    kvmpris, størrelse, mdudg, grund, værelser, liggetid, opført, boligens_alder,
    boligtype, boligtype_sekundaer, energiniveau, udgift_type,
    etage, side,
    outlier_opfoert_mistaenkt,
    liggetid_antaget_0 = NA,
    kvmpris_flag = NA
  )

boligsiden_fælles <- boligsiden_unik %>%
  transmute(
    kilde = "OLA1_boligsiden",
    bolig_id = NA_character_,
    pris, vej, vejnr = as.character(vejnr), postnr, by,
    kvmpris, størrelse, mdudg, grund, værelser, liggetid, opført, boligens_alder,
    boligtype = NA_character_,
    boligtype_sekundaer = NA_character_,
    energiniveau = NA_character_,
    udgift_type = NA_character_,
    etage = NA_real_,
    side = NA_character_,
    outlier_opfoert_mistaenkt,
    liggetid_antaget_0,
    kvmpris_flag
  )

samlet <- bind_rows(newhomes_fælles, boligsiden_fælles)

cat("\n--- Samlet datasæt ---\n")
cat("Total antal rækker:", nrow(samlet), "\n")
cat("Fordelt på kilde:\n")
print(table(samlet$kilde))
cat("\nRækker med kendt boligtype:", sum(!is.na(samlet$boligtype)),
    sprintf("(%.1f%%)\n", 100 * mean(!is.na(samlet$boligtype))))
cat("Rækker med kendt by:", sum(!is.na(samlet$by)),
    sprintf("(%.1f%%)\n", 100 * mean(!is.na(samlet$by))))

# -------------------------------------------------------------
# 4. Gem det samlede datasæt
# -------------------------------------------------------------
write_csv(samlet, "data/Boliger_samlet.csv")
saveRDS(samlet, "data/Boliger_samlet.rds")

cat("\nSamlet datasæt gemt som data/Boliger_samlet.csv og .rds\n")

