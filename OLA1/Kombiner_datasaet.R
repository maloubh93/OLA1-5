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
