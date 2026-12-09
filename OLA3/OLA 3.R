# OLA 3
cat("Opgave 1.1 KOMBINATIONSALGORITME") 

# IMPORT
mappe <- "/Users/berntgude/EK/R/Forbrug og tillid data"

source(file.path(mappe, "DI-FTI", "DI-FTI.R"))
source(file.path(mappe, "NKN1", "Merge.R"))

# TIDY

# DEFINERET KOLONNER OG RÆKKER

spm_11 <- ncol(samlet)-2

kva <- nrow(samlet)

# DATA TRANSFORMATION
# LISTER I LISTER
# THE BAUM WAY

combb <- rep(list(rep(list(rep(list())), kva)), spm_11)

# Ydre løkke j= antal spørgsmål i kombination 
# Indre løkke i= kvartal
for (j in 1:spm_11){
  for (i in 1:kva){
    combb[[j]][[i]] <- colMeans(
      matrix(as.numeric(combn(samlet[i, 3:ncol(samlet)], j)), nrow = j)
    )
  }
}


# THE VECTOR WAY
# Samme resultat som Baum way men listen forberedes først med en vector i stedet for rep
combv <- vector("list", spm_11)
for (j in 1:spm_11){
  combv[[j]] <- vector("list", kva)
}
for (j in 1:spm_11) {
  for (i in 1:kva) {
    combv[[j]][[i]] <- colMeans(
      matrix(as.numeric(combn(samlet[i, 3:ncol(samlet)], j)), nrow = j)
    )
  }
}

# FRA LISTE TIL MATRIX
# Rækker = kvartaler 
# Kolonner = kombinationer

combb_new <- list()
for (j in 1:spm_11) {
  combb_new[[j]] <- do.call(rbind, combb[[j]])
}
combb_matrix <- do.call(cbind, combb_new)
spm_navn <- names(samlet)[-(1:2)]
rownames(combb_matrix) <- samlet$kvartal

colnames(combb_matrix) <- unlist(lapply(1:spm_11, function(j){
  apply(combn(spm_navn, j), 2, paste, collapse= "|")
}))

# Tjek størrelse
dim(combb_matrix)

sapply(combb_new, ncol)

# Samme tjek for vector metode
combv_new <- list()
for (j in 1:spm_11){
  combv_new[[j]] <- do.call(rbind, combv[[j]])
}

combv_matrix <- do.call(cbind, combv_new)
rownames(combv_matrix) <- samlet$kvartal 
colnames(combv_matrix) <- unlist(lapply(1:spm_11, function(j){
  apply(combn(spm_navn, j), 2, paste, collapse= "|")
}))

dim(combv_matrix)

# KONTROL 
# De tre første spørgsmål i første kvartal (kolonne 3-5 i samlet = F2, F3, F4)
# De skal være identiske med de tre første kolonner i matricen (kombinationer med ét spørgsmål)
samlet[1, 3:5]
combb_matrix[1, 1:3]
combb_matrix[1, 67]


# Samme kontrol for vector metoden
samlet[1, 2:4]
combv_matrix[1, 1:3]
combv_matrix[1, 67]



# TJEKKE DEM MOD HINANDEN
all.equal(combb_matrix,  combv_matrix)

# TEST AF DATASÆT 

nrow(samlet)
ncol(samlet)

tail(samlet$kvartal)
tail(table(kvartal))

# KONKLUSION 
cat(" Kombinationerne af de 11 spørgsmål er 2047 mulige for 106 kvartaler. Hver kombination er gennemsnittet da de valgte på samme måde som DST's indikator.
    Dette er gjort på 2 måeder, liste i liste og med en vector, som begge giver samme resultat.")


cat("Opgave 1.2 R²")

nrow(combb_matrix)
nrow(samlet)

identical(rownames(combb_matrix), samlet$kvartal)

# Ny løkke R²
model_reg <- numeric(ncol(combb_matrix))
for (r in 1:ncol(combb_matrix)) {
  model <- lm(samlet$vaekst~combb_matrix[, r])
  model_reg[r] <- summary(model)$r.squared
  
}

# Giv kolonnerne navne 
names(model_reg) <- colnames(combb_matrix)
head(model_reg)  

# Tjek om data er korrekt
model_reg[1]
length(model_reg)
summary(model_reg)
sum(is.na(model_reg))

# Find den bedste kombination 
which.max(model_reg)
# F4|F7|F9|F10|F12|F13 
# 1456 
which.min(model_reg)
# F5 
# 4

model_reg["F4|F7|F9|F10|F12|F13"]
# 0.5009856 

# Top 10
top_10 <- sort(model_reg, decreasing = TRUE)[1:10]

storrelse <- rep(1:spm_11, times = sapply(combb_new, ncol))

length(storrelse)
table(storrelse)

plads <- match(names(top_10), names(model_reg))
antal_spm <- storrelse[plads]

#Samle i dataframe
top_10_tabel <- data.frame(
  kombination = names(top_10),
  antal_spm   = antal_spm,
  r2          = round(top_10, 3),
  row.names   = NULL
)

top_10_tabel

model_bedste <- lm(samlet$vaekst ~ combb_matrix[, "F4|F7|F9|F10|F12|F13"])
summary(model_bedste)

samlet$DI_FTI  <- (samlet$F2 + samlet$F4 + samlet$F9 + samlet$F10) / 4
samlet$DST_FTI <- (samlet$F2 + samlet$F3 + samlet$F4 + samlet$F5 + samlet$F9) / 5
model_DI  <- lm(vaekst ~ DI_FTI,  data = samlet)
model_DST <- lm(vaekst ~ DST_FTI, data = samlet)
summary(model_DI)
summary(model_DST)

tabel_12 <- data.frame(
  indikator      = c("Bedste kombination", "DI-FTI", "DST_FTI"),
  spoergsmaal    = c("F4,F7,F9,F10,F12,F13", "F2,F4,F9,F10", "F2,F3,F4,F5,F9"),
  r2             = round(c(summary(model_bedste)$r.squared, summary(model_DI)$r.squared, summary(model_DST)$r.squared), 3),
  adj_r2         = round(c(summary(model_bedste)$adj.r.squared, summary(model_DI)$adj.r.squared, summary(model_DST)$adj.r.squared), 3),
  korrelation    = round(c(sqrt(summary(model_bedste)$r.squared), cor(samlet$DI_FTI, samlet$vaekst), cor(samlet$DST_FTI, samlet$vaekst)), 2),
  haeldning      = round(c(coef(model_bedste)[2], coef(model_DI)[2], coef(model_DST)[2]), 3),
  resid_std_fejl = round(c(summary(model_bedste)$sigma, summary(model_DI)$sigma, summary(model_DST)$sigma), 2),
  row.names      = NULL
)
tabel_12



library(ggplot2)
args(hent_dmi)

model_bedste <- lm(samlet$vaekst ~ combb_matrix[, "F4|F7|F9|F10|F12|F13"])
summary(model_bedste)

cat("Opgave 5 Data Science modellen og DMI’s API") 
# Anholt 
anholt_fart <- hent_dmi(obs_url, "wind_speed_past1h", "06079", "2022-11-14","2022-11-21")
anholt_ret <- hent_dmi(obs_url, "wind_dir_past1h", "06079", "2022-11-14","2022-11-21")

anholt_wind <- inner_join(anholt_fart[c("observed", "value")],
                          anholt_ret[c("observed", "value")],
                          by = "observed")
colnames(anholt_wind) <- c("observed", "force", "dir")
head(anholt_wind)
nrow(anholt_wind)


# Århus
aarhus_fart<- hent_dmi(obs_url, "wind_speed_past1h", "06074", "2022-11-14","2022-11-21")
aarhus_ret <- hent_dmi(obs_url, "wind_dir_past1h", "06074", "2022-11-14","2022-11-21")

aarhus_wind <- inner_join(aarhus_fart
                          [c("observed", "value")],
                          aarhus_ret[c("observed", "value")],
                          by = "observed")
colnames(aarhus_wind) <- c("observed", "force", "dir")
head(aarhus_wind)
nrow(aarhus_wind)

#Samlet

anholt_wind$observed <- as.POSIXct(anholt_wind$observed, format= "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
aarhus_wind$observed <- as.POSIXct(aarhus_wind$observed, format= "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

anholt_wind <- arrange(anholt_wind, observed)
aarhus_wind <- arrange(aarhus_wind, observed)

anholt_wind$station <- "Anholt"
aarhus_wind$station <- "Århus"

vind <- bind_rows(anholt_wind, aarhus_wind)
head(vind)
nrow(vind)

# Første graf

ggplot(vind, aes(x = observed, y = force, color = station)) +
  geom_line()+
  labs(title = "Vind Anholt og Århus i perioden 14-21. november 2022", x = "Tid", y = "Vindhastighed (m/s)", color = "Station")


# Tilføj retning 
vind$pil <- (vind$dir + 180) %%360
vind_pile <- vind[format(vind$observed, "%H") %in% c("00", "06", "12", "18"), ]
nrow(vind_pile)

# Pilens størrelse
xbredde <- as.numeric(diff(range(vind$observed)), units = "secs")
yhoejde <- diff(range(vind$force))
laengde <- 0.025

dirx <- laengde * xbredde
diry <- laengde * yhoejde * 2

vind_pile$xend <- vind_pile$observed + sin(vind_pile$pil * pi / 180) * dirx
vind_pile$yend <- vind_pile$force    + cos(vind_pile$pil * pi / 180) * diry

# Kompas i hjørnet
kx <- min(vind$observed) + 1.2 * 86400    # kompassets midte, vandret (tid)
ky <- max(vind$force) * 0.80              # kompassets midte, lodret (m/s)

kompas <- data.frame(label  = c("N", "Ø", "S", "V"),
                     vinkel = c(0, 90, 180, 270))

kompas$xend <- kx + sin(kompas$vinkel * pi / 180) * dirx * 1.5
kompas$yend <- ky + cos(kompas$vinkel * pi / 180) * diry * 1.5
kompas$xlab <- kx + sin(kompas$vinkel * pi / 180) * dirx * 2.5
kompas$ylab <- ky + cos(kompas$vinkel * pi / 180) * diry * 2.5

#Tilføjelse til figur
ggplot(vind, aes(x = observed, y = force, color = station)) +
  geom_line() +
  geom_segment(data = kompas, aes(x = kx, y = ky, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.05, "inches")),
               color = "grey30", inherit.aes = FALSE) +
  geom_text(data = kompas, aes(x = xlab, y = ylab, label = label),
            color = "grey30", size = 3.5, inherit.aes = FALSE) +
  annotate("text", x = kx, y = ky - diry * 4.3,
           label = "Pil peger derhen,\nvinden blæser", size = 3, color = "grey30") +
  geom_segment(data = vind_pile,
               aes(xend = xend, yend = yend, color = "Vindretning"),
               arrow = arrow(length = unit(0.05, "inches"))) +
  scale_color_manual(values = c("Anholt"            = "#F8766D",
                                "Århus"             = "#00BFC4",
                                "Vindretning" = "black")) +
  labs(title = "Vind Anholt og Århus i perioden 14-21. november 2022", subtitle = "Anholt: stigende vind til hård vind (12,6 m/s) fra nordøst den 19. november.\nÅrhus: op til frisk vind (8,2 m/s) fra øst-sydøst den 16. november.", x = "Tid", y = "Vindhastighed (m/s)", color = "Forklaring", caption = "Data: DMI - Graf: genereret i RStudios")


# Stormen 2023

# Skrydstrup
skrydstrup_fart <- hent_dmi(obs_url, "wind_speed_past1h", "06110", "2023-10-18", "2023-10-24")
skrydstrup_ret  <- hent_dmi(obs_url, "wind_dir_past1h",   "06110", "2023-10-18", "2023-10-24")

skrydstrup_wind <- inner_join(skrydstrup_fart[c("observed", "value")],
                              skrydstrup_ret[c("observed", "value")],
                              by = "observed")
colnames(skrydstrup_wind) <- c("observed", "force", "dir")
head(skrydstrup_wind)
nrow(skrydstrup_wind)


# Kegnæs
kegnaes_fart<- hent_dmi(obs_url, "wind_speed_past1h", "06119", "2023-10-18","2023-10-24")
kegnaes_ret <- hent_dmi(obs_url, "wind_dir_past1h", "06119", "2023-10-18","2023-10-24")

kegnaes_wind <- inner_join(kegnaes_fart
                           [c("observed", "value")],
                           kegnaes_ret[c("observed", "value")],
                           by = "observed")
colnames(kegnaes_wind) <- c("observed", "force", "dir")
head(kegnaes_wind)
nrow(kegnaes_wind)

#Samlet

skrydstrup_wind$observed <- as.POSIXct(skrydstrup_wind$observed, format= "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
kegnaes_wind$observed <- as.POSIXct(kegnaes_wind$observed, format= "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

skrydstrup_wind <- arrange(skrydstrup_wind, observed)
kegnaes_wind <- arrange(kegnaes_wind, observed)

skrydstrup_wind$station <- "Skrydstrup"
kegnaes_wind$station <- "Kegnæs"

vind_syd <- bind_rows(skrydstrup_wind, kegnaes_wind)
head(vind_syd)
nrow(vind_syd)

# Tilføj retning 
vind_syd$pil <- (vind_syd$dir + 180) %%360
vind_pile_syd <- vind_syd[format(vind_syd$observed, "%H") %in% c("00", "06", "12", "18"), ]
nrow(vind_pile_syd)

# Pilens størrelse
xbredde_syd <- as.numeric(diff(range(vind_syd$observed)), units = "secs")
yhoejde_syd <- diff(range(vind_syd$force))
laengde <- 0.025

dirx_syd <- laengde * xbredde_syd
diry_syd <- laengde * yhoejde_syd * 2

vind_pile_syd$xend <- vind_pile_syd$observed + sin(vind_pile_syd$pil * pi / 180) * dirx_syd
vind_pile_syd$yend <- vind_pile_syd$force    + cos(vind_pile_syd$pil * pi / 180) * diry_syd

# Kompas i hjørnet
kx_syd <- min(vind_syd$observed) + 4.2 * 86400    # kompassets midte, vandret (tid)
ky_syd <- max(vind_syd$force) * 0.83              # kompassets midte, lodret (m/s)

kompas_syd <- data.frame(label  = c("N", "Ø", "S", "V"),
                         vinkel = c(0, 90, 180, 270))

kompas_syd$xend <- kx_syd + sin(kompas_syd$vinkel * pi / 180) * dirx_syd * 1.5
kompas_syd$yend <- ky_syd + cos(kompas_syd$vinkel * pi / 180) * diry_syd * 1.5
kompas_syd$xlab <- kx_syd + sin(kompas_syd$vinkel * pi / 180) * dirx_syd * 2.5
kompas_syd$ylab <- ky_syd + cos(kompas_syd$vinkel * pi / 180) * diry_syd * 2.5

#Tilføjelse til figur
ggplot(vind_syd, aes(x = observed, y = force, color = station)) +
  geom_line() +
  geom_segment(data = kompas_syd, aes(x = kx_syd, y = ky_syd, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.05, "inches")),
               color = "grey30", inherit.aes = FALSE) +
  geom_text(data = kompas_syd, aes(x = xlab, y = ylab, label = label),
            color = "grey30", size = 3.5, inherit.aes = FALSE) +
  annotate("text", x = kx_syd, y = ky_syd - diry_syd * 4.3,
           label = "Pil peger derhen,\nvinden blæser", size = 3, color = "grey30") +
  geom_segment(data = vind_pile_syd,
               aes(xend = xend, yend = yend, color = "Vindretning"),
               arrow = arrow(length = unit(0.05, "inches"))) +
  scale_color_manual(values = c("Skrydstrup"            = "steelblue",
                                "Kegnæs"             = "darkred",
                                "Vindretning" = "black")) +
  labs(title = "Storm Skrydstrup og Kegnæs i perioden 18-24. oktober 2023",
       subtitle = "Skrydstrup: op til hård vind (13,4 m/s) fra øst-nordøst den 20. oktober.\nKegnæs Fyr: stigende vind til storm (26,8 m/s) fra øst den 20. oktober.",
       x = "Tid", y = "Vindhastighed (m/s)", color = "Forklaring",
       caption = "Data: DMI - Graf: genereret i RStudios")