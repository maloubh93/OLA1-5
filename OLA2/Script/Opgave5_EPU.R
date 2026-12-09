# ============================================================
# OLA 2 - Bonus: Avisernes politiske usikkerhed (EPU) og forbrugsvækst i landene
# Kør fra projektets rod (åbn OLA2.Rproj). Kør først Opgave5.R.
# EPU-filer hentes med data/API/hent_EPU.R og ligger i data/Rådata.
#
# Idé (som i "Artikler mod FTI"): Har avisernes omtale af økonomisk-politisk usikkerhed
# (EPU) en sammenhæng med, hvor meget husholdningerne forbruger? Vi sammenligner EPU
# med den årlige realvækst i husholdningernes forbrug (fra opgave 5) land for land.
# ============================================================
library(readxl)
library(ggplot2)

stopifnot("Åbn OLA2.Rproj (working directory skal være projektets rod)" = dir.exists("data/Rådata"))
dir.create("Plots", showWarnings = FALSE)

# ------------------------------------------------------------
# 1. Indlæs EPU-indeks (månedlige) for hvert land
# ------------------------------------------------------------
# Hver fil er opbygget forskelligt, så vi læser dem én for én og samler dem til
# en fælles tabel med kolonnerne land, maaned (dato) og epu.
# Excel-datoer kan komme ind som rigtige datoer eller som tal (dage siden 1899-12-30)
excel_dato <- function(x) if (inherits(x, "POSIXct")) as.Date(x) else as.Date(as.numeric(x), origin = "1899-12-30")
ok_dato    <- function(x) if (inherits(x, "POSIXct")) !is.na(x) else {
  n <- suppressWarnings(as.numeric(x)); !is.na(n) & n > 30000 & n < 60000 }

# Danmark: csv med 3 linjers forklaring øverst. Datoer som m/d/aaaa. Vi bruger BBD-indekset.
dk <- read.csv("data/Rådata/EPU_Danmark.csv", skip = 3, header = FALSE,
               col.names = c("dato", "epu", "epu_udvidet"), stringsAsFactors = FALSE)
dk <- dk[grepl("^[0-9]+/[0-9]+/[0-9]{4}$", dk$dato), ]
dk <- data.frame(land = "DK", maaned = as.Date(dk$dato, format = "%m/%d/%Y"), epu = dk$epu)

# Belgien: første kolonne er Excel-dato, anden kolonne er Belgien samlet.
be <- read_excel("data/Rådata/EPU_Belgien.xlsx", skip = 1, col_names = c("d", "epu", "nl", "fr", "note"))
be <- be[ok_dato(be$d), ]
be <- data.frame(land = "BE", maaned = excel_dato(be$d), epu = as.numeric(be$epu))

# Nederlandene: EBO-indekset (samlet politisk usikkerhed i hollandske aviser).
nl <- read_excel("data/Rådata/EPU_Nederlandene.xlsx", sheet = 1, skip = 1, col_names = c("d", "epu", "epu_nl"))
nl <- nl[ok_dato(nl$d), ]
nl <- data.frame(land = "NL", maaned = excel_dato(nl$d), epu = as.numeric(nl$epu))

# Sverige: år og måned i hver sin kolonne.
se <- read_excel("data/Rådata/EPU_Sverige.xlsx", skip = 1, col_names = c("aar", "md", "epu"))
se <- se[!is.na(suppressWarnings(as.numeric(se$md))) & !is.na(suppressWarnings(as.numeric(se$aar))), ]
se <- data.frame(land = "SE", maaned = as.Date(sprintf("%s-%02d-01", se$aar, as.numeric(se$md))),
                 epu = as.numeric(se$epu))

# Tyskland, Frankrig, Italien og Spanien: alle i samlet fil (år, måned, én kolonne pr. land).
alle <- read_excel("data/Rådata/EPU_All_Country_Data.xlsx", sheet = 1)
alle <- alle[!is.na(alle$Month), ]
alle$maaned <- as.Date(sprintf("%s-%02d-01", alle$Year, as.numeric(alle$Month)))
stor <- data.frame()
engelsk <- c("Germany", "France", "Italy", "Spain", "Ireland", "Greece", "UK")   # kolonnenavne i filen
dansk   <- c("DE", "FR", "IT", "ES", "IE", "EL", "UK")                           # landekoder (ID), Eurostat-stil
for (i in seq_along(engelsk)) {
  x <- data.frame(land = dansk[i], maaned = alle$maaned, epu = alle[[engelsk[i]]])
  stor <- rbind(stor, x[!is.na(x$epu), ])
}
# (Østrig har ikke noget EPU-indeks.)

epu_maaned <- rbind(dk, be, nl, se, stor)
epu_maaned <- epu_maaned[!is.na(epu_maaned$epu) & !is.na(epu_maaned$maaned), ]

# Hvor langt går hvert indeks? (Nogle er stoppet, fx Nederlandene i 2020 og Danmark i 2021.)
dækning <- aggregate(maaned ~ land, data = epu_maaned, FUN = function(x) format(max(x), "%Y-%m"))
names(dækning)[2] <- "senest"
dækning

# ------------------------------------------------------------
# 2. Omregn EPU til kvartaler (gennemsnit af de tre måneder)
# ------------------------------------------------------------
epu_maaned$kvartal <- as.Date(paste0(format(epu_maaned$maaned, "%Y"), "-",
                                     sprintf("%02d", 3 * ((as.numeric(format(epu_maaned$maaned, "%m")) - 1) %/% 3) + 1),
                                     "-01"))
epu_kvartal <- aggregate(epu ~ land + kvartal, data = epu_maaned, FUN = mean)
antal_mdr   <- aggregate(epu ~ land + kvartal, data = epu_maaned, FUN = length)
epu_kvartal <- epu_kvartal[antal_mdr$epu == 3, ]     # kun kvartaler med alle tre måneder

# ------------------------------------------------------------
# 3. Saml med forbrugsvæksten fra opgave 5
# ------------------------------------------------------------
vaekst_bred <- read.csv("data/Klar/Aarlig_realvaekst_9_lande.csv", stringsAsFactors = FALSE)
vaekst_bred$time <- as.Date(vaekst_bred$time)
corona <- read.csv("data/Klar/Corona_perioder.csv", stringsAsFactors = FALSE)

# Landekoden (Eurostat/ISO) er ID i alle tabeller. Navne bruges kun til visning.
# De valgte lande kommer fra Script/00_vaelg_lande.R. Kun lande med et EPU-indeks kan bruges her.
source("Script/00_vaelg_lande.R")
lande_epu <- lande[lande %in% unique(epu_maaned$land) & lande %in% names(vaekst_bred)]
mangler   <- setdiff(lande, lande_epu)
if (length(mangler) > 0) cat("Ingen EPU-indeks (eller ingen vækstdata) for:", mangler, "\n")
stopifnot("Ingen af de valgte lande har et EPU-indeks" = length(lande_epu) > 0)
iso_kode   <- function(x) ifelse(x == "EL", "GR", ifelse(x == "UK", "GB", x))   # Eurostat -> ISO
landekoder <- read.csv2("data/Rådata/Landekoder.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
landekoder$TITEL[landekoder$KODE == "NL"] <- "Holland"   # opgaven bruger navnet Holland (DST's liste hedder Nederlandene)
landenavn  <- setNames(landekoder$TITEL[match(iso_kode(lande_epu), landekoder$KODE)], lande_epu)

saml <- data.frame()
for (l in lande_epu) {
  v <- data.frame(kvartal = vaekst_bred$time, vaekst = vaekst_bred[[l]])
  e <- epu_kvartal[epu_kvartal$land == l, c("kvartal", "epu")]
  m <- merge(v, e, by = "kvartal")              # kun kvartaler hvor begge findes
  m$land <- l
  c0 <- as.Date(corona$start[corona$kode == l]); c1 <- as.Date(corona$slut[corona$kode == l])
  m$corona <- m$kvartal >= c0 & m$kvartal <= c1
  saml <- rbind(saml, m)
}
saml$land <- factor(saml$land, levels = lande_epu)
saml$felt <- factor(paste0(saml$land, " - ", landenavn[as.character(saml$land)]),
                    levels = paste0(lande_epu, " - ", landenavn[lande_epu]))
table(saml$land)                                    # antal fælles kvartaler
aggregate(kvartal ~ land, data = saml, FUN = function(x) paste(format(min(x), "%Y"), "-", format(max(x), "%Y")))

# ------------------------------------------------------------
# 4. Korrelation mellem EPU og forbrugsvækst, land for land
# ------------------------------------------------------------
# Samme kvartal (lag 0) og EPU 1-4 kvartaler før væksten (lag 1-4): når usikkerheden
# stiger, falder forbruget så senere?
lag_kor <- function(d, lag, kun_uden_corona = FALSE) {
  d <- d[order(d$kvartal), ]
  n <- nrow(d)
  epu_lag <- c(rep(NA, lag), d$epu[seq_len(n - lag)])
  ok <- !is.na(epu_lag) & !is.na(d$vaekst)
  if (kun_uden_corona) ok <- ok & !d$corona
  cor(epu_lag[ok], d$vaekst[ok])
}
resultat <- data.frame(land = lande_epu, n = as.numeric(table(saml$land)))
for (lag in 0:4) {
  resultat[[paste0("lag", lag)]] <- sapply(lande_epu, function(l) lag_kor(saml[saml$land == l, ], lag))
}
resultat$uden_corona_lag0 <- sapply(lande_epu, function(l) lag_kor(saml[saml$land == l, ], 0, TRUE))
resultat[, -(1:2)] <- round(resultat[, -(1:2)], 2)
resultat

# Er sammenhængen signifikant? (samme kvartal, alle kvartaler)
p_vaerdi <- sapply(lande_epu, function(l) {
  d <- saml[saml$land == l, ]
  cor.test(d$epu, d$vaekst)$p.value
})
round(p_vaerdi, 3)

# ------------------------------------------------------------
# 5. Figurer
# ------------------------------------------------------------
# a) Punktdiagram: EPU mod forbrugsvækst, pr. land, med Coronakvartaler markeret
ggplot(saml, aes(x = epu, y = vaekst, colour = corona)) +
  geom_point(alpha = 0.7) +
  geom_smooth(data = saml, aes(group = 1), method = "lm", se = FALSE, colour = "black", linewidth = 0.6) +
  facet_wrap(~ felt, scales = "free_x") +
  scale_colour_manual(values = c("FALSE" = "#2166ac", "TRUE" = "#b2182b"),
                      labels = c("FALSE" = "Andre kvartaler", "TRUE" = "Coronakvartaler")) +
  labs(title = "Højere avisusikkerhed hænger kun svagt sammen med lavere forbrugsvækst",
       subtitle = "Kvartalsvis EPU (gennemsnit) mod årlig realvækst i husholdningernes forbrug",
       x = "EPU-indeks (aviser)", y = "Årlig realvækst (%)", colour = NULL,
       caption = "Kilder: Eurostat (namq_10_fcs) og policyuncertainty.com (Baker, Bloom & Davis m.fl.). Østrig har intet EPU-indeks.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))
ggsave("Plots/opg5_epu_punkter.png", width = 11, height = 7)

# b) Korrelation pr. land (samme kvartal), med og uden Corona
kor_data <- data.frame(land = rep(lande_epu, 2),
                       kor  = c(resultat$lag0, resultat$uden_corona_lag0),
                       type = rep(c("Alle kvartaler", "Uden Coronakvartaler"), each = length(lande_epu)))
kor_data$land <- factor(paste0(kor_data$land, " - ", landenavn[kor_data$land]),
                        levels = paste0(lande_epu, " - ", landenavn[lande_epu])[order(resultat$lag0)])
ggplot(kor_data, aes(x = land, y = kor, fill = type)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c("Alle kvartaler" = "#9ECAE1", "Uden Coronakvartaler" = "#08519C")) +
  labs(title = "Sammenhængen mellem avisusikkerhed og forbrugsvækst er forskellig fra land til land",
       subtitle = "Korrelation mellem EPU og årlig realvækst i husholdningernes forbrug (samme kvartal)",
       x = NULL, y = "Korrelation", fill = NULL,
       caption = "Kilder: Eurostat og policyuncertainty.com. Perioden er den fælles periode for hvert land.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))
ggsave("Plots/opg5_epu_korrelation.png", width = 10, height = 5.5)
