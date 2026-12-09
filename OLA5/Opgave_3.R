# Opgave 3: 
# Kør script fra OLA5.Rproj
#____________________________________________________________________________#
# Indholdsfortegnelse 
# 1. Pakker
# 2. Hent og rens data
# 3. Opgave 3.1
# 4. Opgave 3.2
# 5. CLM model 
#____________________________________________________________________________#
# Pakker
library(tidyverse)
library(ordinal)
library(car)
#____________________________________________________________________________#
# Hent data ned og rens 
data_regn <- read.csv2("Ekstern data/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
                       fileEncoding = "latin1")

dim(data_regn)
names(data_regn)[1:12]

# Rettelser til data
# Ret til kortere 
names(data_regn)[1] <- "svar"

# Ret tastefejl 
data_regn$svar[data_regn$svar == "Dårlig"] <- "Dårlige"

# Fjern "Ved ikke" (stort V!)
data_regn <- data_regn[data_regn$svar != "Ved ikke", ]
sum(is.na(data_regn$svar))

# Lav svar om fra dårligst til bedst 
data_regn$svar <- factor(data_regn$svar, 
                         levels = c("Meget dårlige",
                                    "Dårlige",
                                    "Neutrale",
                                    "Gode",
                                    "Meget gode"),
                         ordered = TRUE)
table(data_regn$svar)

#____________________________________________________________________________#
# OPGAVE 3.1 
ggplot(data_regn, aes(x = svar, fill = svar)) +
  geom_bar() +
  geom_text(stat = "count",
            aes(label = paste0(round(after_stat(count) / sum(after_stat(count)) * 100), " %")),
            vjust = -0.5) +
  scale_fill_manual(values = c("#B2182B", "#EF8A62", "#BDBDBD", "#67A9CF", "#2166AC"),
                    guide = "none") +
  labs(title = "Hvordan ser du mulighederne for at låne penge til din virksomhed?",
       x = NULL, y = "Antal virksomheder",
       caption = "Data: regnskaber_industri_transport_byg_5_25000_ansatte_anonym (fiktivt spørgsmål). Graf: genereret i RStudio") +
  theme_minimal()
ggsave("Plots/opg3_1_fordeling.png", width = 9, height = 5, dpi = 150)

#____________________________________________________________________________#
# OPGAVE 3.2

# Hvilke variabler er der 
length(names(data_regn))
names(data_regn)

# Fjern årstal 
unique(gsub("[.]?20[0-9]{2}.*$", "", names(data_regn)))
grep("2020", names(data_regn), value = TRUE)

# Rens data til dataframe 
# Udregn alder for virksomheder
etab_aar <- as.Date(data_regn$Etableringsdato, format = "%d-%m-%Y")
alder <- 2020 - as.numeric(format(etab_aar, "%Y"))

# Definer branchegruppe ud fra de første cifre 
gruppe <- floor(data_regn$Branchekode.primær / 10000)
branche <- ifelse(gruppe %in% 41:43, "Byggeri",
           ifelse(gruppe %in% 49:53, "Transport",
           ifelse(gruppe %in% 10:33, "Industri", "Andet")))
            

# Samle variabler ud fra 2020
data_20 <- data.frame(
  svar        = data_regn$svar,
  aktiver     = data_regn$Balance.2020..1.000.kr.,
  afkast      = data_regn$Afkastningsgrad.2020....,
  soliditet   = data_regn$Soliditetsgrad.2020....,
  ansatte     = data_regn$Antal.ansatte.Cvr.nr.,
  likviditet  = data_regn$Likviditetsgrad.2020....,
  alder       = alder,
  branche     = branche
)
nrow(data_20)

# Fjern alle rækker uden værdi 
data_20 <- na.omit(data_20)
nrow(data_20)
table(data_20$branche)

# De skæve variable
data_20$log_aktiver <- log(data_20$aktiver)
data_20$log_ansatte <- log(data_20$ansatte)
data_20$log_likviditet <- log(data_20$likviditet)

# Branche som en faktor med industri som sammenligningsgruppe
data_20$branche <- relevel(factor(data_20$branche), ref = "Industri")

cor(data_20$log_aktiver, data_20$log_ansatte)

#____________________________________________________________________________#
# CLM model 
model1 <- clm(svar~log_aktiver + 
                   afkast + 
                   soliditet + 
                   log_likviditet + 
                   alder + 
                   branche, 
                   data = data_20 )
summary(model1)
#____________________________________________________________________________#
# Multikollinearitet test

cor(data_20 [ , c("log_aktiver", 
                  "afkast", 
                  "soliditet", 
                  "log_likviditet", 
                  "alder", 
                  "log_ansatte")])

vif(lm(log_aktiver ~ afkast + 
                    soliditet + 
                    log_likviditet + 
                    alder, 
                    data = data_20))

# Test én variabel ad gangen 
m_aktiver    <- clm(svar ~ log_aktiver,    data = data_20)
m_afkast     <- clm(svar ~ afkast,         data = data_20)
m_soliditet  <- clm(svar ~ soliditet,      data = data_20)
m_likviditet <- clm(svar ~ log_likviditet, data = data_20)
m_alder      <- clm(svar ~ alder,          data = data_20)
m_ansatte    <- clm(svar ~ log_ansatte,    data = data_20)
m_branche    <- clm(svar ~ branche,        data = data_20)

summary(m_aktiver)
summary(m_afkast)
summary(m_soliditet)
summary(m_likviditet)
summary(m_alder)
summary(m_ansatte)
summary(m_branche)

#____________________________________________________________________________#
# Ansatte 
# model1 + log_ansatte
model2 <- clm(svar ~ log_aktiver + afkast + soliditet + log_likviditet +
                alder + branche + log_ansatte, data = data_20)
anova(model1, model2)

# en simpel model: kun størrelsesmål, forbedre ansatte modellen med kun aktiver
model_final <- clm(svar ~ log_aktiver + log_ansatte, data = data_20)
summary(model_final)
anova(m_aktiver, model_final)    
#____________________________________________________________________________#
# Aktiver og svar 
# Medianen af aktiver for hvert svar (aggregate)
tabel <- aggregate(aktiver ~ svar, data = data_20, FUN = median)
tabel$aktiver_mio <- tabel$aktiver / 1000      

# Plot
ggplot(tabel, aes(x = svar, y = aktiver_mio, fill = svar)) +
  geom_col() +
  geom_text(aes(label = round(aktiver_mio, 1)), vjust = -0.5) +
  scale_fill_manual(values = c("#B2182B", "#EF8A62", "#BDBDBD", "#67A9CF", "#2166AC"),
                    guide = "none") +
  labs(title = "Virksomheder, der synes godt om lånemulighederne, har flere aktiver",
       subtitle = "Medianen af aktiver (balance) i 2020 for hvert svar",
       x = NULL, y = "Aktiver i mio. kr. (median)",
       caption = "Data: regnskaber_industri_transport_byg_5_25000_ansatte_anonym (fiktivt spørgsmål). Graf: genereret i RStudio") +
  theme_minimal()
ggsave("Plots/opg3_3_aktiver.png", width = 9, height = 5, dpi = 150)
#____________________________________________________________________________#
# Konkluderende plot
data_20$stoerrelse <- cut(data_20$aktiver,
                          breaks = c(0, 2000, 5000, 15000, 50000, Inf),
                          labels = c("Under 2 mio. kr.", "2-5 mio. kr.", "5-15 mio. kr.",
                                     "15-50 mio. kr.", "Over 50 mio. kr."))

# Samlet de fem svar til tre grupper (som i artiklen)
data_20$gruppe <- ifelse(data_20$svar %in% c("Meget dårlige", "Dårlige"), "Dårlige",
                         ifelse(data_20$svar == "Neutrale", "Neutrale", "Gode"))
data_20$gruppe <- factor(data_20$gruppe, levels = c("Dårlige", "Neutrale", "Gode"))

# Procent inden for hver størrelsesgruppe
andel <- as.data.frame(prop.table(table(data_20$stoerrelse, data_20$gruppe), 1) * 100)
names(andel) <- c("stoerrelse", "gruppe", "pct")

# Graf
ggplot(andel, aes(x = stoerrelse, y = pct, fill = gruppe)) +
  geom_col() +
  geom_text(aes(label = ifelse(pct >= 4, paste0(round(pct), " %"), "")),
            position = position_stack(vjust = 0.5), colour = "white", fontface = "bold") +
  scale_fill_manual(values = c("Dårlige" = "#B2182B", "Neutrale" = "#9E9E9E", "Gode" = "#2166AC"),
                    name = "Vurdering af lånemuligheder") +
  labs(title = "Jo større virksomhed, jo nemmere er det at låne penge",
       subtitle = "Blandt de mindste virksomheder synes 12 % det er nemt at låne. Blandt de største er det 95 %.",
       x = "Virksomhedens aktiver (balance, 2020)", y = "Andel af virksomhederne (%)",
       caption = "Data: regnskaber_industri_transport_byg_5_25000_ansatte_anonym (fiktivt spørgsmål), 4.423 virksomheder. Graf: genereret i RStudio") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("Plots/opg3_konklusion.png", width = 9, height = 5.5, dpi = 150)

#____________________________________________________________________________#
# Robusthedstjek med 2019
data_19 <- data.frame(
  svar    = data_regn$svar,
  aktiver = data_regn$Balance.2019..1.000.kr.,
  ansatte = data_regn$Antal.ansatte.Cvr.nr.
)
data_19 <- na.omit(data_19)
data_19$log_aktiver <- log(data_19$aktiver)
data_19$log_ansatte <- log(data_19$ansatte)

model_19 <- clm(svar ~ log_aktiver + log_ansatte, data = data_19)
summary(model_19)
#____________________________________________________________________________#
# Test af modellens antagelse 
nominal_test(model_final)
scale_test(model_final)
#____________________________________________________________________________#
# Graf med forudsagte sandsynlighed 
# Model kun med aktiver (den enkle model til grafen)
m_aktiver <- clm(svar ~ log_aktiver, data = data_20)

# Lav en række aktiver fra 0,5 til 200 mio. kr. (i 100 trin)
nyt <- data.frame(aktiver_mio = exp(seq(log(0.5), log(200), length.out = 100)))
nyt$log_aktiver <- log(nyt$aktiver_mio * 1000)       # modellen er lavet på 1.000 kr.

# Predict: modellens sandsynlighed for hvert svar ved hver værdi af aktiver
p <- predict(m_aktiver, newdata = nyt, type = "prob")$fit

# Saml de fem svar til tre grupper
nyt$Dårlige  <- p[, "Meget dårlige"] + p[, "Dårlige"]
nyt$Neutrale <- p[, "Neutrale"]
nyt$Gode     <- p[, "Gode"] + p[, "Meget gode"]

# Lang form til ggplot
lang <- data.frame(
  aktiver_mio = rep(nyt$aktiver_mio, 3),
  gruppe = factor(rep(c("Dårlige", "Neutrale", "Gode"), each = nrow(nyt)),
                  levels = c("Dårlige", "Neutrale", "Gode")),
  pct = c(nyt$Dårlige, nyt$Neutrale, nyt$Gode) * 100
)

ggplot(lang, aes(x = aktiver_mio, y = pct, fill = gruppe)) +
  geom_area(alpha = 0.95) +
  scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50, 100, 200),
                labels = c("1", "2", "5", "10", "20", "50", "100", "200")) +
  scale_fill_manual(values = c("Dårlige" = "#B2182B", "Neutrale" = "#9E9E9E", "Gode" = "#2166AC"),
                    name = "Vurdering af lånemuligheder") +
  labs(title = "Modellen: ved 10 mio. kr. i aktiver er 7 ud af 10 virksomheder positive",
       subtitle = "Forudsagt andel pr. vurdering som funktion af virksomhedens aktiver",
       x = "Aktiver i mio. kr. (log-skala)", y = "Forudsagt andel (%)",
       caption = "Data: regnskaber_industri_transport_byg_5_25000_ansatte_anonym (fiktivt spørgsmål).\nModel: cumulative link model. Graf: genereret i RStudio") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("Plots/opg3_forudsagt.png", width = 9, height = 5.5, dpi = 150)
