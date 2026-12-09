# Opgave 1: analyse af sensor data (HC-SR04 på NodeMCU)
# Kør script fra OLA5.Rproj
#____________________________________________________________________________#
# Indholdsfortegnelse 
# 1. Pakker
# 2. Læser testdata fra CSV
# 3. Henter testdata med API-kald
# 5. Baggrund, besøg og kø
# 6. Plots og grafer
#____________________________________________________________________________#
# PAKKER
library(readr)
library(dplyr)
library(httr)
library(jsonlite)
library(lubridate)
library(ggplot2)
#____________________________________________________________________________#
# LÆSER TESTDATA FRA CSV
# indlæs data
data <- read_csv("Afstand_raadata/test.csv",
                 col_types = cols(measured_at = col_double()))

# lav ms-tidsstemplet til dansk tid og fjern ugyldige målinger (-1)
data <- data |> 
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen")) |> 
  filter(distance_cm > 0) |> 
  arrange(tid)

head(data)

# behold kun test 2 (14:05 til 14:09)
test2 <- data |> 
  filter(tid >= ymd_hms("2026-12-02 14:05:00", tz = "Europe/Copenhagen"),
         tid <= ymd_hms("2026-12-02 14:09:00", tz = "Europe/Copenhagen"))

# ggplot2: afstand over tid
ggplot(test2, aes(x = tid, y = distance_cm)) +
  geom_line(colour = "steelblue") +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: afstand over tid",
       x = "Klokkeslæt", y = "Afstand (cm)",
       caption = "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio") +
  theme_minimal()
#____________________________________________________________________________#
# HENT DATA MED API-KALD
# Endpoint = /data

# server IP
server <- "http://56.228.134.163:8001/data"

# Tidsrum for test 2, som millisekunder siden 1970 (det format databasen bruger)
fra <- as.numeric(ymd_hms("2026-12-02 14:05:00", tz = "Europe/Copenhagen")) * 1000
til <- as.numeric(ymd_hms("2026-12-02 14:09:00", tz = "Europe/Copenhagen")) * 1000

# GET: kald API'et på min server
svar <- GET(server,
            query = list(from = format(fra, scientific = FALSE),
                         to   = format(til, scientific = FALSE)))

status_code(svar)

# content -> tekst -> fromJSON -> dataframe
tekst <- content(svar, as = "text", encoding = "UTF-8")
test2 <- fromJSON(tekst)

# læsbart tidspunkt og fjern ugyldige målinger (-1)
test2 <- test2 |> 
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen")) |> 
  filter(distance_cm > 0)

head(test2)

# ggplot2: afstand over tid
ggplot(test2, aes(x = tid, y = distance_cm)) +
  geom_line(colour = "steelblue") +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: afstand over tid",
       x = "Klokkeslæt", y = "Afstand (cm)",
       caption = "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio") +
  theme_minimal()
#____________________________________________________________________________#
# BAGGRUND
# baggrund = den afstand sensoren oftest ser (medianen) når ingen står foran
baggrund <- median(test2$distance_cm)

# "tæt på" = under 70 % af baggrunden
test2 <- test2 |> 
  mutate(taet = distance_cm < 0.7 * baggrund)

# rle finder sammenhængende striber af TRUE/FALSE
r <- rle(test2$taet)

# hvor hver stribe slutter og starter (række-numre)
slut  <- cumsum(r$lengths)
start <- slut - r$lengths + 1

# kun striberne hvor taet = TRUE (de er besøg)
besoeg <- which(r$values)

# saml resultatet i en dataframe
haendelser <- data.frame(ind = test2$tid[start[besoeg]],
                        ud  = test2$tid[slut[besoeg]])
haendelser$varighed_sek <- as.numeric(difftime(haendelser$ud, haendelser$ind, units = "secs"))

baggrund
nrow(haendelser)
haendelser
#____________________________________________________________________________#
# ggplot2: afstand over tid, besøg markeret med grøn, grænsen som stiplet streg
ggplot(test2, aes(x = tid, y = distance_cm)) +
  geom_rect(data = haendelser,
            aes(xmin = ind, xmax = ud + 1, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "darkgreen", alpha = 0.2) +
  geom_line(colour = "steelblue") +
  geom_hline(yintercept = 0.7 * baggrund, linetype = "dashed", colour = "grey40") +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: registrerede besøg (grøn) i afstandsdata",
       x = "Klokkeslæt", y = "Afstand (cm)",
       caption = "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio") +
  theme_minimal()

# gennemsnitlig afstand under hvert besøg (en løkke over besøgene)
haendelser$gns_afstand <- sapply(seq_along(besoeg), function(i) {
  mean(test2$distance_cm[start[besoeg[i]]:slut[besoeg[i]]])
})

# type: kø hvis besøget varer 10 sek. eller mere, ellers person
haendelser$type <- ifelse(haendelser$varighed_sek >= 10, "Kø (10 sek. eller mere)", "Person")
#____________________________________________________________________________#
# PLOTS OG GRAFER
# nummer på hver person
haendelser$nr <- 1:nrow(haendelser)

ggplot(test2, aes(x = tid, y = distance_cm)) +
  geom_rect(data = haendelser,
            aes(xmin = ind, xmax = ud + 1, ymin = -Inf, ymax = Inf, fill = type),
            inherit.aes = FALSE, alpha = 0.25) +
  geom_line(colour = "grey30") +
  geom_vline(data = haendelser, aes(xintercept = ind), colour = "darkgreen") +
  geom_text(data = haendelser, aes(x = ind, y = baggrund + 25, label = nr),
            inherit.aes = FALSE, hjust = -0.4, colour = "darkgreen", fontface = "bold") +
  scale_fill_manual(values = c("Person" = "darkgreen", "Kø (10 sek. eller mere)" = "red")) +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: hvornår kommer en ind, og hvornår er der kø",
       x = "Klokkeslæt", y = "Afstand (cm)", fill = "Type",
       caption = "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio") +
  theme_minimal() +
  theme(legend.position = "bottom")

ggplot(haendelser, aes(x = ind, y = gns_afstand)) +
  geom_hline(yintercept = baggrund, linetype = "dashed", colour = "grey50") +
  geom_segment(aes(xend = ind, y = baggrund, yend = gns_afstand, colour = type),
               linewidth = 1.2) +
  geom_point(aes(colour = type), size = 3) +
  scale_colour_manual(values = c("Person" = "darkgreen", "Kø (10 sek. eller mere)" = "red")) +
  scale_y_reverse() +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: registrerede personer",
       subtitle = paste(nrow(haendelser), "personer"),
       x = "Klokkeslæt", y = "Gennemsnitlig afstand under besøget (cm)", colour = "Type",
       caption = "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio") +
  theme_minimal() +
  theme(legend.position = "bottom")

