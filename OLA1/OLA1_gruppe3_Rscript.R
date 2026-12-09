## Skabe data ark 

library(dplyr)
install.packages("readr")
library(readr)

# Alle rækker der indeholder NA
Boligsiden_na <- Boligsiden %>% filter(if_any(everything(), is.na))

# Hvor stor % udgør manglende adresse
na_uden_adresse <- Boligsiden_na %>% filter(if_all(c(vej, vejnr, postnr, by), is.na))

# Andel i procent - ud af ALLE NA-rækker, hvor mange mangler adressen?
andel_uden_adresse <- nrow(na_uden_adresse) / nrow(Boligsiden_na) * 100
round(andel_uden_adresse, 1)

# Ark uden NA
Boligsiden_clean <- Boligsiden %>% filter(if_all(everything(), ~ !is.na(.)))

"Der er 185 observationer med NA. 93,5% af dem mangler adresse"

# Alle tal gøres numeriske 
# Fjern " kr." og punktummer, lav derefter om til tal
Boligsiden_clean$pris <- gsub(" kr.", "", Boligsiden_clean$pris)   # fjerner teksten " kr."
Boligsiden_clean$pris <- gsub("\\.", "", Boligsiden_clean$pris)    # fjerner punktummer (tusindtalsseparator)
Boligsiden_clean$pris <- as.numeric(Boligsiden_clean$pris)         # laver teksten om til et tal

Boligsiden_clean$kvmpris <- gsub("\\.", "", Boligsiden_clean$kvmpris)
Boligsiden_clean$kvmpris <- as.numeric(Boligsiden_clean$kvmpris)

Boligsiden_clean$mdudg <- gsub("\\.", "", Boligsiden_clean$mdudg)
Boligsiden_clean$mdudg <- as.numeric(Boligsiden_clean$mdudg)

Boligsiden_clean$liggetid <- gsub(" dag", "", Boligsiden_clean$liggetid)  # fjerner teksten " dag"
Boligsiden_clean$liggetid <- as.numeric(Boligsiden_clean$liggetid)       # laver om til tal

Boligsiden_clean$vejnr     <- as.numeric(Boligsiden_clean$vejnr)
Boligsiden_clean$postnr    <- as.numeric(Boligsiden_clean$postnr)
Boligsiden_clean$størrelse <- as.numeric(Boligsiden_clean$størrelse)
Boligsiden_clean$grund     <- as.numeric(Boligsiden_clean$grund)
Boligsiden_clean$værelser  <- as.numeric(Boligsiden_clean$værelser)
Boligsiden_clean$liggetid  <- as.numeric(Boligsiden_clean$liggetid)
Boligsiden_clean$opført    <- as.numeric(Boligsiden_clean$opført)

#Opgave 1
#1.1 Find data

#Vi startede med at importere CSV filen til R-studio og derfter navngav vi datasættet “Boligsiden”. 
# Dernæst brugte vi str(Boligsiden) for at se alle variablerne. For at have et bedre overlik rettede vi dataen til. 
# Vi valgte blandt andet at gøre alle vores variabler til tal (dem som vi ville bruge senere i vores opgave) og samtidig fjerne alle NA.
# Dermed kunne vi køre koder der kiggede efter vores udvalgte variabler. 
#I dette eksempel prøvede vi først at kigge efter kvadratmeter & grund. 

# Bolig 1
Boligsiden_clean[Boligsiden_clean$størrelse == "120" &
                   Boligsiden_clean$grund == "883", ]
# Bolig 2
Boligsiden_clean[Boligsiden_clean$størrelse == "170" &
                   Boligsiden_clean$grund == "737", ]


# Det skal dog nævnes at bolig 1 ikke har samme pris som opgivet datasæt, det samme gælder for liggetid. 

# 1.2 Vælg
#Ejendomme valgt:
 # Række 6:
  # https://www.boligsiden.dk/adresse/noerregaardsvej-1-9800-hjoerring 
Boligsiden_clean [6,]

# https://www.boligsiden.dk/adresse/tvedvej-152-5700-svendborg 
Boligsiden_clean[7,]

# 1,3 Beskriv variabler 
# Ud fra opgave 1.1 og 1.2 kan vi se at NA-værdierne kommer da ikke alle oplysninger fra Boligsiden er kommet korrekt med over i csv-filen. 
# Ud fra en sortering af NA er der 185 observationer hvoraf 93,5% mangler adresse.
# Dog kan man under variablen "liggetid" argumentere for at de værdier der har NA under denne, er skuffesager. 
# Dermed er de ikke officielt kommet på markedet endnu og liggetiden er dermed 0, eller NA. 

# En variabel som mangler i CSV-filen sammenlignet med Boligsiden.dk, er samlet boligskat. 
# På Boligsiden kan man se den samlede årlige boligskat for den enkelte bolig og vi mener at denne variabel kan være relevant, da den siger noget om de løbende omkostninger ved at eje boligen og dermed kan have betydning for boligens samlede økonomi.
# Desuden mangler der oplysninger ang. dato for udtræk af datasættet, da dette er vigtigt fordi data på boliger til salg kan ændre sig over tid, f.eks. pris, liggetid og status på salg. 
# Uden en dato er det derfor svært at afgøre om forskelle mellem CSV-filen og Boligsiden skyldes mangler i webscrapingen, eller om oplysningerne er blevet ændret efter at datasættet blev oprettet.
# Sammenlignet med Boligsiden mangler der især en variabel som kan unikt identificere den enkelte bolig. Det kunne f.eks. være boligens fulde adresse eller bolig id'et til boligen på Boligsiden. 
# Uden en sådan variabel kan det være svært at afgøre præcist, hvilken bolig en række i datasættet tilhører da flere boliger godt kan have samme pris, størrelse eller antal værelser. 

# 1.4 Research goal 
# Med udgangspunkt i Data Science Modellen har vi først defineret et formål med dataindsamlingen. 
# Vores research goal er: 
# Som dataanalytiker vil jeg indsamle strukturerede data om boliger til salg så jeg kan undersøge hvilke faktorer der påvirker pris pr. m². 
# Herefter er der indsamlet data fra Boligsiden.dk ved hjælp af webscraping. Oplysninger om boliger til salg er blevet hentet fra hjemmesiden og samlet i et struktureret datasæt i en CSV-fil. 
# Datasættet indeholder blandt andet oplysninger om pris, pris pr. m², boligens størrelse, grundareal, antal værelser, liggetid og byggeår. 
# Vores research goal kunne have optimeret processen da man på forhånd ville vide præcist, hvilke variable der var relevante at indsamle. 
# Når målet er at undersøge hvad der påvirker pris pr. m², bør webscrapingen især fokusere på variabler, som kan tænkes at have sammenhæng med denne, f.eks. boligstørrelse, grundareal, antal værelser, byggeår, liggetid og boligskat. 
# Det kunne have gjort datasættet mere målrettet og mindsket risikoen for manglende eller irrelevante oplysninger. 
# Med udgangspunkt i vores research goal kunne nogle af variablerne i datasættet være undladt. 
# Variabler som "vejnummer" bruges hovedsageligt til at identificere den enkelte bolig og bidrager derfor ikke direkte til undersøgelsen af, hvilke faktorer der påvirker pris pr. m². 


# 2.1
# Vi udvælger de relevante variabler som kan bruges gennem resten af opgave 2. 
#For at få et overblik over datasættet har vi lavet beskrivende statistik for de numeriske variabler. 
#Tabellen viser minimum, median, gennemsnit, maksimum og standardafvigelse og giver dermed et overblik over både niveauet og spredningen i data.

num_vars <- c("pris","kvmpris","størrelse","mdudg","grund","værelser","liggetid","opført")

# Min, 1. kvartil, median, gennemsnit, 3. kvartil, max
summary(Boligsiden_clean[num_vars])

# Standardafvigelse for hver variabel
sapply(Boligsiden_clean[num_vars], sd)

beskrivende_stat <- data.frame(
  variabel = num_vars,
  min      = sapply(Boligsiden_clean[num_vars], min),
  median   = sapply(Boligsiden_clean[num_vars], median),
  mean     = round(sapply(Boligsiden_clean[num_vars], mean), 1),
  max      = sapply(Boligsiden_clean[num_vars], max),
  sd       = round(sapply(Boligsiden_clean[num_vars], sd), 1)
)

beskrivende_stat

# pris <- For boligprisen er gennemsnittet ca. 3,29 mio. kr., mens medianen er ca. 2,30 mio. kr. Det viser, at nogle meget dyre boliger trækker gennemsnittet op. 
# kvmpris <- Samme mønster som ovenstående. Det afspejler at der er store forskelle prisforskelle mellem områder/boligtype
# størrelse <- For boligens størrelse er gennemsnittet 157 m² og medianen 150 m², hvilket viser en mere jævn fordeling. Der ser umiddelbart ud til at være en sammenhæng mellem størrelse og pris, da større boliger ofte vil have en højere pris.

#Det er dog vigtigt at pointere, at en eventuel sammenhæng mellem størrelse og pris ikke betyder, at størrelsen alene forklarer prisen. Andre variable, såsom geografisk placering, boligskat, boligens stand og byggeår, kan også have betydning.

# Y vælger vi at se på kvm pris da det er den som vi ønsker at kunne forklare udfra/forudsige.
# Vi bruger kvm prisen frem for "pris" da der allerede her tages højde for boligens størrelse og derfor gør
# boligerne bedre at sammenligne på tværs af størrelse.
# X vælger vi at bruge de numeriske variabler (størrelse,grund,værelser,liggetid,opført,mdug) da vi mener at disse
# teroretisk set kan påvirke prisniveauet. Fx. Vi antager at nyere boliger og større boligere er dyrere. 

install.packages("gt")
library(gt)

beskrivende_stat %>%
  gt() %>%
  tab_header(title = "Beskrivende statistik", subtitle = "Boliger til salg via boligsiden.dk") %>%
  fmt_number(columns = c(min, median, mean, max, sd), decimals = 1, sep_mark = ".", dec_mark = ",") %>%
  cols_label(
    variabel = "Variabel",
    min = "Min",
    median = "Median",
    mean = "Gennemsnit",
    max = "Max",
    sd = "Std.afv."
  ) %>%
  data_color(columns = mean, colors = scales::col_numeric(palette = c("#f0f9ff", "#2c7fb8"), domain = NULL)) %>%
  opt_row_striping()

# Opgave 2.2  Korrelation

# Forklaring på begrebet korrelation: 
  # Korrelation beskriver hvor stor en sammenhæng der er mellem to variable, X og Y. Korrelationen beskriver også i hvilken retning sammenhængen går. 
# Korrelationen ligger mellem -1 og +1. En positiv korrelation betyder at variablene typisk bevæger sig i samme retning, mens en negativ korrelation betyder at de bevæger sig i modsatte retninger. 
# En korrelation tæt på 0 viser at der kun er en svag eller ingen lineær sammenhæng.

# Korrelation mellem m^2 og pris, fra opgave 2.1:
  # For boligprisen er gennemsnittet ca. 3,29 mio. kr., mens medianen er ca. 2,30 mio. kr. 
# Det viser at nogle af de markant dyrere boliger trækker gennemsnittet op. 
# For boligens størrelse er gennemsnittet 157 m² og medianen 150 m² hvilket viser en mere jævn fordeling. Der ser umiddelbart ud til at være en sammenhæng mellem størrelse og pris, da større boliger ofte vil have en højere pris.
# Det er dog vigtigt at pointere at en eventuel sammenhæng mellem størrelse og pris ikke betyder at størrelsen alene forklarer prisen. Andre variabler såsom geografisk placering, boligskat, boligens stand og byggeår, kan også have betydning.


#opgave 2.3
#formel lm(y ~ x, data = din_dataframe)

# Regression 1
resultat1 <- lm(kvmpris ~ værelser, data = Boligsiden_clean)
mod_summary1 <- summary(resultat1)

# Regression 2
resultat2 <- lm(kvmpris ~ grund, data = Boligsiden_clean)
mod_summary2 <- summary(resultat2)

# Regression 3
Boligsiden_clean$postnr <- factor(Boligsiden_clean$postnr)
resultat3 <- lm(kvmpris ~ postnr, data = Boligsiden_clean)
mod_summary3 <- summary(resultat3)

# Regression 4
resultat4 <- lm(kvmpris ~ mdudg, data = Boligsiden_clean)
mod_summary4 <- summary(resultat4)

# Regression 5
resultat5 <- lm(kvmpris ~ opført, data = Boligsiden_clean)
mod_summary5 <- summary(resultat5)

# R-squared for alle regressioner
r_squared <- c(
  værelser = mod_summary1$r.squared,
  grund = mod_summary2$r.squared,
  postnr. = mod_summary3$r.squared,
  mdudg = mod_summary4$r.squared,
  opført = mod_summary5$r.squared
)
r_squared

# Vi har lavet 5 simple lineære regressioner med kvmpris som Y og følgende X-variable:
# Værelser, Grund, Post nr., Månedlige udgifter, Opført
# Modellen med post nr. som forklarende variabel har den højeste R²-værdi på 0,4. 
# Modellen forklarer derfor cirka 40% af variationen i kvadratmeterprisen og er blandt de fem modeller, den model, der bedst forklarer kvadratmeterprisen.

# 2.4 korrelation
kor_data <- c(
  mod_summary1$r.squared,
  mod_summary2$r.squared,
  mod_summary3$r.squared,
  mod_summary4$r.squared,
  mod_summary5$r.squared
)

kor_data <- Boligsiden_clean[, c(
  "kvmpris",
  "værelser",
  "grund",
  "størrelse",
  "mdudg",
  "opført"
)]

kor_matrix <- cor(kor_data, use = "complete.obs")

print(kor_matrix)
#Se specifikt 
#resultat1
resultat1svarkor <- kor_matrix["værelser",]
resultat1svarkor
#resultat2
resultat2svarkor <- kor_matrix["grund",]
resultat2svarkor 
#resultat3
resultat3svarkor <- kor_matrix["størrelse",]
resultat3svarkor
#resultat4
resultat4svarkor <- kor_matrix["mdudg",]
resultat4svarkor
#resultat5
resultat5svarkor <- kor_matrix["opført",]
resultat5svarkor

# 2.4 Korrelation og lineær regression 
# Korrelation og simpel lineær regression hænger tæt sammen da begge undersøger den lineære sammenhæng mellem to variable. 
# Korrelationen viser styrken og retningen af sammenhængen og ligger mellem -1 og 1. 
# En simpel lineær regression opstiller derimod en regressionslinje der beskriver, hvordan den afhængige variabel Y ændrer sig, når den forklarende variabel X ændrer sig. 
# Ved en simpel lineær regression er R² lig med korrelationskoefficienten i anden, altså R2=r2R² = r². Derfor vil en stærk korrelation også medføre en højere forklaringsgrad i regressionsmodellen. 

#opgave 3

die <- (1:6)
dies <- sample(die, size = 25000, replace = TRUE)
sum(dies == 5)

# Overblik uden at printe alle 25.000 tal
head(dies)
length(dies)
table(dies)

#opg 3.1 funktionen til sandsynlighedsberegning
terninger_25000 <- function() {
  terninger <- sample(1:6, size = 25000, replace = TRUE)
  antal_5 <- sum(terninger == 5)
  sandsynlighed <- antal_5 / 25000
  return(c(antal_5, sandsynlighed))
}
terninger_25000()
mean(sum(c(16.6,16.2,16.9,16.6,16.8,17,16.4,16.8,16.6)))

#opg 3.2
kast_6 <- function() {
  terninger <- sample(1:6, size = 6, replace = TRUE)
  sum(terninger)
}
kast_6()
#slå 10.000 gange
kast_10 <- function() {
  replicate(10000, kast_6())
}
resultater_10000 <- kast_10()
head(resultater_10000)
#Barplot over fordelingen
table(resultater_10000)
barplot(table(resultater_10000),
        main = "Fordeling af summer ved 6 terninger, 10.000 kast",
        xlab = "Sum af 6 terninger",
        ylab = "Antal gange",
        col = "honeydew1")

#opg 3.3
kast_100 <- function() {
  replicate(1000000, kast_6())
}
resultater_million <- kast_100()
head(resultater_million)
#barplot over 1 mio kast
table(resultater_million)
barplot(table(resultater_million),
        main = "Fordeling af summer ved 6 terninger, 1.000.000 kast",
        xlab = "Sum af 6 terninger",
        ylab = "Antal gange",
        col = "rosybrown")

#opg 3.4
lav_matrixr <- function() {
  rtal <- c(1, 2, 5, 3, 6)
  randomtal <- sample(rtal, size = 5)
  matrixr <- cbind(2:6, randomtal)
  return(matrixr)
}
lav_matrixr()
cbind(lav_matrixr())


#opgave 4 
#opg 4.1
Klasser <- rep(c("A", "B", "C", "D"), each = 9)
Uge <- rep(seq(1, 9), times = 4)
Score <- c(
  5, 6, 7, 8, 7, 9, 8, 7, 10,
  4, 5, 6, 6, 7, 8, 7, 9, 8,
  6, 7, 7, 8, 8, 9, 10, 9, 10,
  3, 4, 5, 5, 6, 7, 6, 8, 9)
Klasser<-data.frame(Klasser,Uge,Score)
View(Klasser)

#opg. 4.2
Klasse <- rep(c("A", "B", "C", "D"), each = 9)

Uge <- rep(seq(1, 9), times = 4)

Score <- c(
  5, 6, 7, 8, 7, 9, 8, 7, 10,
  4, 5, 6, 6, 7, 8, 7, 9, 8,
  6, 7, 7, 8, 8, 9, 10, 9, 10,
  3, 4, 5, 5, 6, 7, 6, 8, 9
)

Klasser <- data.frame(Klasse, Uge, Score)

# Opg. 4.2
Loopklasser <- data.frame(
  Klasse = character(9),
  Uge = numeric(9),
  Score = numeric(9)
)
j <- 1
for(i in 1:nrow(Klasser)){
  if(i %% 3 == 0){
    Loopklasser[j, 1] <- Klasser[i, 1]
    Loopklasser[j, 2] <- Klasser[i, 2]
    Loopklasser[j, 3] <- mean(Klasser$Score[(i-2):i])
    j <- j + 1
  }
}
#opg. 4.3
install.packages("tidyr")
library("tidyr")
tidyrklasser <- Loopklasser %>%
  pivot_wider(
    names_from = Klasse,
    values_from = Score
  )

