
source("Script/00_vaelg_lande.R")

# OxCGRT bruger 3-bogstavs landekoder (ISO alpha-3). Vi oversætter fra vores 2-bogstavs koder.
iso3 <- c(DK = "DNK", BE = "BEL", NL = "NLD", SE = "SWE", AT = "AUT", DE = "DEU", FR = "FRA",
          IT = "ITA", ES = "ESP", IE = "IRL", FI = "FIN", PL = "POL", EL = "GRC", UK = "GBR",
          PT = "PRT", NO = "NOR", CZ = "CZE", HU = "HUN", CH = "CHE")
stopifnot("Tilføj landekoden til iso3-listen" = all(lande %in% names(iso3)))

ox <- read.csv("data/Rådata/OxCGRT_compact_national_v1.csv", stringsAsFactors = FALSE, check.names = FALSE)
ox <- ox[ox$CountryCode %in% iso3[lande] & ox$Jurisdiction == "NAT_TOTAL", ]  
ox$dato <- as.Date(as.character(ox$Date), format = "%Y%m%d")

# De variable vi bruger (OxCGRT):
#  C6M  Stay at home requirements: 0 ingen, 1 anbefaling, 2 krav om at blive hjemme (undtagelser for motion,
#       indkøb m.m.), 3 krav med få undtagelser. "Lockdown" = niveau 2 eller 3.
#  C8EV International travel controls: 0 ingen, 1 screening, 2 karantæne, 3 forbud mod ankomster fra nogle
#       regioner, 4 forbud mod ankomster fra alle regioner (lukkede grænser).
ox$stay  <- ox[["C6M_Stay at home requirements"]]
ox$flag  <- ox[["C6M_Flag"]]                       # 1 = gælder hele landet, 0 = kun dele af landet
ox$rejse <- ox[["C8EV_International travel controls"]]

# Finder sammenhængende perioder, hvor en betingelse er sand. Giver start, slut og antal dage.
perioder <- function(dato, sand) {
  sand[is.na(sand)] <- FALSE
  r <- rle(sand); slut <- cumsum(r$lengths); start <- slut - r$lengths + 1
  i <- which(r$values)
  data.frame(start = dato[start[i]], slut = dato[slut[i]], dage = r$lengths[i])
}

foerste_bolge <- function(p, fra = as.Date("2020-02-15"), til = as.Date("2020-08-31")) {
  p <- p[p$start >= fra & p$start <= til, ]       # første periode, der starter i foråret 2020
  if (nrow(p) == 0) return(data.frame(start = as.Date(NA), slut = as.Date(NA), dage = NA))
  p[1, ]
}

resultat <- data.frame()
for (l in lande) {
  y <- ox[ox$CountryCode == iso3[l], ]
  y <- y[order(y$dato), ]

  # Lockdown: krav om at blive hjemme (C6M >= 2) gældende i hele landet (flag 1), første bølge 2020
  lock <- foerste_bolge(perioder(y$dato, y$stay >= 2 & !(y$flag %in% 0)))
  lock_alle <- sum(y$stay >= 2 & !(y$flag %in% 0), na.rm = TRUE)   # dage i alt 2020-2022

  # Turister: forbud mod ankomster fra nogle regioner (C8EV >= 3) og total lukning (C8EV = 4)
  forbud <- foerste_bolge(perioder(y$dato, y$rejse >= 3), fra = as.Date("2020-01-01"))
  total  <- foerste_bolge(perioder(y$dato, y$rejse == 4))

  resultat <- rbind(resultat, data.frame(
    kode = l,
    lockdown_start = lock$start, lockdown_slut = lock$slut, lockdown_dage = lock$dage,
    lockdown_dage_i_alt = lock_alle,
    forbud_start = forbud$start, forbud_slut = forbud$slut, forbud_dage = forbud$dage,
    lukket_start = total$start, genaabnet = total$slut + 1, lukket_dage = total$dage))
}
resultat


# ------------------------------------------------------------
# Lukning af det offentlige rum, også uden krav om at blive hjemme
# ------------------------------------------------------------
# OxCGRT scorer hver type lukning separat:
#  C1M  Skolelukning:            0 ingen, 1 anbefaling, 2 kræver lukning af nogle niveauer, 3 kræver lukning af alle
#  C2M  Lukning af arbejdspladser og butikker: 0 ingen, 1 anbefaling, 2 kræver lukning af nogle brancher,
#       3 kræver lukning af alle undtagen helt nødvendige
#  C3M  Aflysning af offentlige arrangementer: 0 ingen, 1 anbefaling, 2 kræver aflysning
#  C4M  Forsamlingsgrænser:      0 ingen, 1 over 1.000, 2 101-1.000, 3 11-100, 4 højst 10 personer
# Vi tæller et område som lukket ved score 2 eller højere (kravet gælder hele landet, flag 1).
# "Offentligt rum lukket" = skoler OG arbejdspladser/butikker lukket (score >= 2) samtidigt.
ox$skole  <- ox[["C1M_School closing"]];            ox$skole_f  <- ox[["C1M_Flag"]]
ox$arbejd <- ox[["C2M_Workplace closing"]];         ox$arbejd_f <- ox[["C2M_Flag"]]
ox$event  <- ox[["C3M_Cancel public events"]];      ox$event_f  <- ox[["C3M_Flag"]]
ox$forsam <- ox[["C4M_Restrictions on gatherings"]]; ox$forsam_f <- ox[["C4M_Flag"]]

hele <- function(v, f, min) !is.na(v) & v >= min & !(f %in% 0)   # score >= min og gælder hele landet

kort <- data.frame()
for (l in lande) {
  y <- ox[ox$CountryCode == iso3[l], ]
  y <- y[order(y$dato), ]
  sk <- hele(y$skole,  y$skole_f,  2)
  ar <- hele(y$arbejd, y$arbejd_f, 2)
  ev <- hele(y$event,  y$event_f,  2)
  fo <- hele(y$forsam, y$forsam_f, 3)               # højst 100 personer
  begge <- sk & ar                                  # skoler og arbejdspladser/butikker lukket samtidigt
  p_sk <- foerste_bolge(perioder(y$dato, sk)); p_ar <- foerste_bolge(perioder(y$dato, ar)); p_be <- foerste_bolge(perioder(y$dato, begge))
  kort <- rbind(kort, data.frame(
    kode = l,
    skole_start = p_sk$start, skole_slut = p_sk$slut, skole_dage = p_sk$dage,
    arbejd_start = p_ar$start, arbejd_slut = p_ar$slut, arbejd_dage = p_ar$dage,
    offentligt_start = p_be$start, offentligt_slut = p_be$slut, offentligt_dage = p_be$dage,
    offentligt_dage_i_alt = sum(begge),
    arrangementer_dage_i_alt = sum(ev), forsamlinger_dage_i_alt = sum(fo)))
}
kort

# Samlet tabel: lockdown (blive hjemme) og lukning af det offentlige rum
samlet_lukning <- merge(resultat[, c("kode", "lockdown_start", "lockdown_slut", "lockdown_dage", "lockdown_dage_i_alt")], kort, by = "kode")
samlet_lukning <- samlet_lukning[match(lande, samlet_lukning$kode), ]
samlet_lukning

