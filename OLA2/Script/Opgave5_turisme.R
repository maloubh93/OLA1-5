library(ggplot2)
source("Script/00_vaelg_lande.R")

# --- 1. Overnatninger: udenlandske gæster og i alt, månedlig -> kvartalsvis
tur <- read.csv("data/Rådata/Eurostat_tour_occ_nim.csv", stringsAsFactors = FALSE)
tur$time <- as.Date(tur$time)
tur$kvartal <- as.Date(paste0(format(tur$time, "%Y"), "-",
                              sprintf("%02d", 3 * ((as.numeric(format(tur$time, "%m")) - 1) %/% 3) + 1), "-01"))
tur_kv <- aggregate(values ~ geo + c_resid + kvartal, data = tur, FUN = sum)   # sum af tre måneder

# Hjælpefunktion: overnatninger for et land, en gæstetype og et kvartal
nat <- function(l, type, k) tur_kv$values[tur_kv$geo == l & tur_kv$c_resid == type & tur_kv$kvartal == as.Date(k)]

# --- 2. Forbrugsvæksten fra opgave 5 (årlig realvækst pr. kvartal)
vb <- read.csv("data/Klar/Aarlig_realvaekst_9_lande.csv", stringsAsFactors = FALSE)
vb$time <- as.Date(vb$time)
forbrug_q2 <- function(l) vb[[l]][vb$time == as.Date("2020-04-01")]               # 2. kvartal 2020
forbrug_20 <- function(l) mean(vb[[l]][vb$time >= as.Date("2020-01-01") & vb$time <= as.Date("2020-10-01")])   # gennemsnit 2020

# --- 3. Oxford: hvor stram var nedlukningen? (gennemsnitlig Stringency Index april-juni 2020)
ox <- read.csv("data/Rådata/OxCGRT_compact_national_v1.csv", stringsAsFactors = FALSE, check.names = FALSE)
iso3 <- c(DK = "DNK", BE = "BEL", NL = "NLD", SE = "SWE", AT = "AUT", DE = "DEU", FR = "FRA",
          IT = "ITA", ES = "ESP", IE = "IRL", FI = "FIN", PL = "POL", EL = "GRC", UK = "GBR")
ox <- ox[ox$CountryCode %in% iso3[lande] & ox$Jurisdiction == "NAT_TOTAL", ]
ox$dato <- as.Date(as.character(ox$Date), format = "%Y%m%d")
stram <- function(l) mean(ox$StringencyIndex_Average[ox$CountryCode == iso3[l] & ox$dato >= as.Date("2020-04-01") & ox$dato <= as.Date("2020-06-30")], na.rm = TRUE)

# --- 4. Samlet tabel pr. land
landekoder <- read.csv2("data/Rådata/Landekoder.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
landekoder$TITEL[landekoder$KODE == "NL"] <- "Holland"   # opgaven bruger navnet Holland (DST's liste hedder Nederlandene)
iso_kode   <- function(x) ifelse(x == "EL", "GR", ifelse(x == "UK", "GB", x))
tab <- data.frame(kode = lande, land = landekoder$TITEL[match(iso_kode(lande), landekoder$KODE)], stringsAsFactors = FALSE)
tab$udl_andel_2019 <- sapply(lande, function(l) {
  a <- tur_kv$values[tur_kv$geo == l & tur_kv$c_resid == "FOR"   & format(tur_kv$kvartal, "%Y") == "2019"]
  b <- tur_kv$values[tur_kv$geo == l & tur_kv$c_resid == "TOTAL" & format(tur_kv$kvartal, "%Y") == "2019"]
  sum(a) / sum(b) * 100 })                                                        # % af alle overnatninger, der er udlændinge
tab$udl_fald_q2 <- sapply(lande, function(l) (nat(l, "FOR", "2020-04-01") / nat(l, "FOR", "2019-04-01") - 1) * 100)   # % ændring Q2 2020 mod Q2 2019
tab$ind_fald_q2 <- sapply(lande, function(l) {
  d20 <- nat(l, "TOTAL", "2020-04-01") - nat(l, "FOR", "2020-04-01"); d19 <- nat(l, "TOTAL", "2019-04-01") - nat(l, "FOR", "2019-04-01")
  (d20 / d19 - 1) * 100 })                                                       # indenlandske gæster, samme periode
tab$forbrug_q2   <- sapply(lande, forbrug_q2)
tab$forbrug_2020 <- sapply(lande, forbrug_20)
tab$stringency   <- sapply(lande, stram)
tab[, -(1:2)] <- round(tab[, -(1:2)], 1)
tab <- tab[order(tab$forbrug_q2), ]
tab
write.csv(tab, "data/Klar/Turisme_og_forbrug.csv", row.names = FALSE)

# --- 5. Korrelationer (kun 9 lande, så de er vejledende)
kor <- function(x, y) cor(x, y)   # korrelation: ét tal mellem -1 og +1
saml <- rbind(
  "Udlændingeandel af overnatninger 2019  vs  forbrug 2. kvt. 2020" = kor(tab$udl_andel_2019, tab$forbrug_q2),
  "Fald i udenlandske overnatninger Q2    vs  forbrug 2. kvt. 2020" = kor(tab$udl_fald_q2, tab$forbrug_q2),
  "Stringency Index (apr-jun)             vs  forbrug 2. kvt. 2020" = kor(tab$stringency, tab$forbrug_q2))
round(saml, 2)

# --- 6. Figurer
farver <- c("#E69F00", "#56B4E9", "#009E73", "#D62728", "#0072B2", "#9467BD", "#CC79A7", "#8C564B", "#8C8C00", "#17BECF", "#E377C2", "#7F7F7F")
tab$farve <- rep_len(farver, nrow(tab))

lav_punkt <- function(x, y, xlab, titel, fil) {
  p <- ggplot(tab, aes(x = .data[[x]], y = .data[[y]])) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey60", linewidth = 0.6) +
    geom_point(size = 3, colour = "#08519C") +
    geom_text(aes(label = kode), vjust = -1, fontface = "bold", size = 4) +
    labs(title = titel, subtitle = "Hvert punkt er et land. Linjen er en simpel sammenhæng (9 lande, kun vejledende)",
         x = xlab, y = "Årlig realvækst i forbruget, 2. kvartal 2020 (%)",
         caption = "Kilder: Eurostat (namq_10_fcs og tour_occ_nim). Overnatninger på hoteller, ferieboliger og campingpladser.") +
    theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold"))
  ggsave(fil, p, width = 9, height = 5.5)
}
lav_punkt("udl_fald_q2", "forbrug_q2", "Ændring i udenlandske overnatninger, 2. kvt. 2020 mod 2. kvt. 2019 (%)",
          "Jo større fald i turisterne, jo større fald i forbruget?", "Plots/opg5_turisme_fald.png")
lav_punkt("udl_andel_2019", "forbrug_q2", "Udenlandske gæsters andel af alle overnatninger i 2019 (%)",
          "Faldt forbruget mest, hvor turisterne fyldte mest?", "Plots/opg5_turisme_andel.png")

# ============================================================
# BILAG: cor() og lm() på de ni lande (stand alone)
# Vi bruger tabellen "tab" fra ovenfor. Hver række er et land.
#   y (det vi vil forklare):  forbrug_q2      = forbrugsvækst i 2. kvartal 2020 (%)
#   x (forklaringen):         udl_andel_2019  = udenlandske gæsters andel af overnatninger i 2019 (%)
#                             stringency      = hvor streng nedlukningen var (Oxford, 0-100)
# ============================================================

# --- 7a. cor(): hænger x og y sammen? Ét tal mellem -1 og +1
cor(tab$udl_andel_2019, tab$forbrug_q2)   # korrelation: passer punkterne til en ret linje?
# Negativ = jo højere x, desto lavere y (større fald i forbruget). Tæt på 0 = ingen sammenhæng.

# --- 7b. lm(): hvor MEGET ændrer y sig, når x ændrer sig? lm = "linear model" = den rette linje i plottet
# Formlen y ~ x læses "y forklares af x". data = tab fortæller, hvor kolonnerne findes.
m1 <- lm(forbrug_q2 ~ udl_andel_2019, data = tab)
summary(m1)     # den samlede udskrift (se forklaring nedenfor)

# De tre tal vi bruger fra udskriften, hentet ud hver for sig:
coef(m1)                                  # (Intercept) og hældning
summary(m1)$r.squared                     # R2: andel af forskellene mellem landene, som x forklarer
summary(m1)$coefficients[2, "Pr(>|t|)"]   # p-værdi for hældningen: kan sammenhængen være tilfældig?

# --- 7c. Tjek: R2 er bare korrelationen i anden (kun når der er én forklaring)
cor(tab$udl_andel_2019, tab$forbrug_q2)^2   # skal være lig med summary(m1)$r.squared

# --- 7d. Multipel lineær regression: to forklaringer samtidig (turisme OG nedlukning)
m2 <- lm(forbrug_q2 ~ stringency, data = tab)                    # nedlukning alene
m3 <- lm(forbrug_q2 ~ udl_andel_2019 + stringency, data = tab)   # begge i samme model
summary(m3)

# Samlet oversigt: R2 for de tre modeller
data.frame(model = c("Turismeandel alene", "Nedlukning alene", "Begge"),
           R2 = round(c(summary(m1)$r.squared, summary(m2)$r.squared, summary(m3)$r.squared), 2))

