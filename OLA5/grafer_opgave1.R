# Opgave 1: grafer til besvarelsen
# Henter data med API-kald fra min server, finder besøg og tegner graferne.
# Resultatet gemmes i Plots/ (kør scriptet fra projektroden via OLA5.Rproj)

# tidy: pakker
library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(ggplot2)

dir.create("Plots", showWarnings = FALSE)

kilde <- "Data: HC-SR04-sensor (egne målinger). Graf: genereret i RStudio"
server <- "http://56.228.134.163:8001/data"   # RET: serverens IP, hvis den skifter

# ---------------------------------------------------------------
# Funktion 1: hent målinger fra API'et for et tidsrum (dansk tid)
# INPUT: fra og til som tekst, fx "2026-12-02 14:05:00"
# OUTPUT: dataframe med tid og distance_cm (uden -1)
# ---------------------------------------------------------------
hent_data <- function(fra, til) {
  fra_ms <- as.numeric(ymd_hms(fra, tz = "Europe/Copenhagen")) * 1000
  til_ms <- as.numeric(ymd_hms(til, tz = "Europe/Copenhagen")) * 1000

  svar <- GET(server, query = list(from  = format(fra_ms, scientific = FALSE),
                                   to    = format(til_ms, scientific = FALSE),
                                   limit = 20000))
  stopifnot(status_code(svar) == 200)

  fromJSON(content(svar, as = "text", encoding = "UTF-8")) %>%
    mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen")) %>%
    filter(distance_cm > 0)
}

# ---------------------------------------------------------------
# Funktion 2: find besøg (baggrund = median, tæt = under 70 %, rle)
# INPUT: data fra hent_data, mindste antal målinger i et besøg
# OUTPUT: liste med baggrund og dataframe med ét besøg pr. række
# ---------------------------------------------------------------
find_besog <- function(d, min_maalinger = 1) {
  baggrund <- median(d$distance_cm)
  taet     <- d$distance_cm < 0.7 * baggrund

  r      <- rle(taet)                       # base R: sammenhængende striber
  slut   <- cumsum(r$lengths)
  start  <- slut - r$lengths + 1
  besoeg <- which(r$values & r$lengths >= min_maalinger)

  b <- data.frame(ind = d$tid[start[besoeg]], ud = d$tid[slut[besoeg]])
  b$varighed_sek <- as.numeric(difftime(b$ud, b$ind, units = "secs"))
  b$gns_afstand  <- sapply(besoeg, function(i) mean(d$distance_cm[start[i]:slut[i]]))
  b$type <- ifelse(b$varighed_sek >= 10, "Kø (10 sek. eller mere)", "Person")
  b$nr   <- seq_len(nrow(b))

  list(baggrund = baggrund, besoeg = b)
}

farver <- c("Person" = "darkgreen", "Kø (10 sek. eller mere)" = "red")

# ---------------------------------------------------------------
# Test 2 (hjemme, 14:05-14:09): tidslinje og pindediagram
# ---------------------------------------------------------------
test2 <- hent_data("2026-12-02 14:05:00", "2026-12-02 14:09:00")
a2    <- find_besog(test2, min_maalinger = 1)
b2    <- a2$besoeg

graf_tidslinje <- ggplot(test2, aes(x = tid, y = distance_cm)) +
  geom_rect(data = b2,
            aes(xmin = ind, xmax = ud + 1, ymin = -Inf, ymax = Inf, fill = type),
            inherit.aes = FALSE, alpha = 0.25) +
  geom_line(colour = "grey30") +
  geom_vline(data = b2, aes(xintercept = ind), colour = "darkgreen") +
  geom_text(data = b2, aes(x = ind, y = a2$baggrund + 25, label = nr),
            inherit.aes = FALSE, hjust = -0.4, colour = "darkgreen", fontface = "bold") +
  geom_hline(yintercept = 0.7 * a2$baggrund, linetype = "dashed", colour = "grey40") +
  scale_fill_manual(values = farver) +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: hvornår kommer en ind, og hvornår er der kø",
       x = "Klokkeslæt", y = "Afstand (cm)", fill = "Type", caption = kilde) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("Plots/test2_tidslinje.png", graf_tidslinje, width = 9, height = 4.5, dpi = 150)

graf_pinde <- ggplot(b2, aes(x = ind, y = gns_afstand)) +
  geom_hline(yintercept = a2$baggrund, linetype = "dashed", colour = "grey50") +
  geom_segment(aes(xend = ind, y = a2$baggrund, yend = gns_afstand, colour = type),
               linewidth = 1.2) +
  geom_point(aes(colour = type), size = 3) +
  scale_colour_manual(values = farver) +
  scale_y_reverse() +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  labs(title = "Test 2: registrerede personer", subtitle = paste(nrow(b2), "personer"),
       x = "Klokkeslæt", y = "Gennemsnitlig afstand under besøget (cm)",
       colour = "Type", caption = kilde) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("Plots/test2_pinde.png", graf_pinde, width = 9, height = 4.5, dpi = 150)

# ---------------------------------------------------------------
# Kantinen, tirsdag 1. dec. 12:57-13:26 (baggrund ca. 116 cm)
# Besøg skal vare mindst 5 målinger (ca. 0,5 sek.) for at tælle (støj i kantinen)
# ---------------------------------------------------------------
tirs <- hent_data("2026-12-01 12:57:00", "2026-12-01 13:26:00")
at   <- find_besog(tirs, min_maalinger = 5)
bt   <- at$besoeg
koe  <- bt %>% filter(type != "Person")
koe$lab_y <- at$baggrund + 50 + 60 * (seq_len(nrow(koe)) %% 3)   # forskudt, så tekster ikke overlapper

graf_tirsdag <- ggplot(tirs, aes(x = tid, y = distance_cm)) +
  geom_rect(data = bt,
            aes(xmin = ind, xmax = ud + 1, ymin = -Inf, ymax = Inf, fill = type),
            inherit.aes = FALSE, alpha = 0.3) +
  geom_line(colour = "grey30", linewidth = 0.3) +
  geom_hline(yintercept = 0.7 * at$baggrund, linetype = "dashed", colour = "grey40") +
  geom_label(data = koe, aes(x = ind + (ud - ind) / 2, y = lab_y,
                             label = paste0("Kø: ", round(varighed_sek), " sek.")),
             inherit.aes = FALSE, colour = "red", fontface = "bold", size = 3,
             label.size = 0, alpha = 0.8) +
  scale_fill_manual(values = farver) +
  scale_x_datetime(date_labels = "%H:%M") +
  labs(title = "Kantinen, tirsdag: besøg og kø",
       subtitle = paste0(nrow(bt), " besøg på mindst ca. 0,5 sek., heraf ", nrow(koe),
                         " på 10 sek. eller mere (kø). Baggrund ca. ", round(at$baggrund), " cm"),
       x = "Klokkeslæt", y = "Afstand (cm)", fill = "Type", caption = kilde) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("Plots/kantine_tirsdag.png", graf_tirsdag, width = 11, height = 4.5, dpi = 150)

# ---------------------------------------------------------------
# Kantinen, mandag 30. nov. 12:02-12:08: kun rådata
# Her stod nogen foran sensoren det meste af tiden, så medianen kan ikke bruges som baggrund
# ---------------------------------------------------------------
mand <- hent_data("2026-11-30 12:02:00", "2026-11-30 12:08:00")

graf_mandag <- ggplot(mand, aes(x = tid, y = distance_cm)) +
  geom_line(colour = "steelblue", linewidth = 0.4) +
  geom_hline(yintercept = median(mand$distance_cm), linetype = "dashed", colour = "grey40") +
  scale_x_datetime(date_labels = "%H:%M") +
  labs(title = "Kantinen, mandag: rådata",
       subtitle = paste0("Medianen er kun ca. ", round(median(mand$distance_cm)),
                         " cm (stiplet), fordi nogen stod foran sensoren\n",
                         "det meste af tiden, så den kan ikke bruges som baggrund"),
       x = "Klokkeslæt", y = "Afstand (cm)", caption = kilde) +
  theme_minimal()
ggsave("Plots/kantine_mandag_raadata.png", graf_mandag, width = 9, height = 4.5, dpi = 150)

# Tal til teksten
cat("Test 2:", nrow(b2), "besøg\n")
cat("Tirsdag:", nrow(bt), "besøg,", nrow(koe), "kø, længste", round(max(bt$varighed_sek)), "sek.\n")
