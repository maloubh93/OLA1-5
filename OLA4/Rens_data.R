### OPGAVE 1.2 ANALYSE: KAN DET BETALE SIG AT IMPORTERE FRA TYSKLAND? ###
# INDHOLDSFORTEGNELSE
## 1. Opsætning og læs data
## 2. Rens Danmark
## 3. Rens Tyskland
## 4. Saml DK og DE
## 5. Sammenlign priser
## 6. Regression pr. model
## 7. Hypotese: besparelse efter afgift og plader

#______________________________________________________________________________#
## 1. OPSÆTNING OG LÆS DATA
library(dplyr)
library(stringr)
library(ggplot2)

# KURS: KR. PR. EURO (KILDE: DANMARKS NATIONALBANK)
kurs <- 7.47

# DANSKE BILER (FRA OPGAVE 1.1) OG TYSKE BILER (FRA OPGAVE 1.2)
df_alle_biler <- bind_rows(
  readRDS("bmw_forhandler.rds"),
  readRDS("skoda_forhandler.rds"),
  readRDS("volvo_forhandler.rds"),
  readRDS("ford_forhandler.rds"))

df_alle_biler_de <- bind_rows(
  readRDS("skoda_de.rds"),
  readRDS("bmw_de.rds"),
  readRDS("volvo_de.rds"),
  readRDS("ford_de.rds"))

nrow(df_alle_biler)
nrow(df_alle_biler_de)

#______________________________________________________________________________#
## RENS DANMARK
# Laver nye kolonner og vælger de fire modeller
biler_dk <- df_alle_biler |>
  mutate(reg_aar_tal = as.numeric(str_extract(reg_aar, "\\d{4}")),   # "9/2024" -> 2024
         km_tal      = as.numeric(str_remove_all(km_koert, "[^0-9]")), # "43.000 km" -> 43000
         model       = str_to_lower(str_remove(bil_model, "^\\w+ "))) |> # "Ford Mustang Mach-E" -> "mustang mach-e"
  filter(model %in% c("enyaq", "ix3", "xc40", "mustang mach-e"))

table(biler_dk$model)
summary(biler_dk$km_tal)
table(biler_dk$reg_aar_tal)

#______________________________________________________________________________#
## RENS TYSKLAND
# Samme kolonner som for Danmark og prisen regnes om fra euro til kroner
biler_de <- df_alle_biler_de |>
  mutate(reg_aar_tal = as.numeric(str_extract(reg_aar, "\\d{4}")),  # "08-2023" -> 2023
         km_tal      = km_koert,                                    # er allerede et tal
         pris_dkk    = pris_eur * kurs,                             # euro -> kroner
         model       = bil_model)                                   # hedder allerede enyaq, ix3 osv.

table(biler_de$model)
summary(biler_de$km_tal)
table(biler_de$reg_aar_tal)
summary(biler_de$pris_dkk)

#______________________________________________________________________________#
## VARIANT, GT OG TOMOTOR (UDLEDT AF TEKSTEN)
# DK: teksten står i rak_typ. DE: teksten står i titel_de.
biler_dk <- biler_dk |>
  mutate(variant = str_extract(rak_typ, "(?<!\\d)(50|60|80|85)(?!\\d)"),
         gt      = str_detect(rak_typ, "\\bGT\\b"),
         tomotor = str_detect(rak_typ, "Twin|P8"))

biler_de <- biler_de |>
  mutate(variant = str_extract(titel_de, "(?<!\\d)(50|60|80|85)(?!\\d)"),
         gt      = str_detect(titel_de, "\\bGT\\b"),
         tomotor = str_detect(titel_de, "Twin|AWD|P8|Allrad"))

table(biler_dk$model, biler_dk$variant, useNA = "ifany")
table(biler_de$model, biler_de$variant, useNA = "ifany")

#______________________________________________________________________________#
## SAMLE DK OG DE
# Samme kolonner i begge så de kan lægges under hinanden
dk_samlet <- biler_dk |>
  mutate(pris_dkk = pris, land = "DK") |>
  select(model, pris_dkk, km_tal, reg_aar_tal, variant, gt, tomotor, land)

de_samlet <- biler_de |>
  mutate(land = "DE") |>
  select(model, pris_dkk, km_tal, reg_aar_tal, variant, gt, tomotor, land)

bil_data_total <- bind_rows(de_samlet, dk_samlet)

table(bil_data_total$land)
table(bil_data_total$model, bil_data_total$land)

#______________________________________________________________________________#
## SAMMENLIGN PRISER
# Plot
sammenligning <- bil_data_total |>
  group_by(model, land) |>
  summarise(antal    = n(),
            gns_pris = mean(pris_dkk),
            gns_km   = mean(km_tal),
            gns_aar  = mean(reg_aar_tal),
            .groups = "drop")
sammenligning

# ggplot: søjler for gennemsnitspris, Danmark mod Tyskland
ggplot(sammenligning, aes(x = model, y = gns_pris, fill = land)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = format(round(gns_pris, -3), big.mark = ".", decimal.mark = ",")),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 3.5) +
  scale_fill_manual(values = c("DE" = "palegreen3", "DK" = "seagreen"),
                    labels = c("DE" = "Tyskland", "DK" = "Danmark")) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.12))) +
  scale_x_discrete(labels = c("enyaq" = "Skoda Enyaq", "ix3" = "BMW iX3",
                              "mustang mach-e" = "Ford Mustang Mach-E",
                              "xc40" = "Volvo XC40")) +
  labs(title    = "Gennemsnitspris pr. model, Danmark og Tyskland",
       subtitle = "Elbiler 2022-2024 fra forhandlere, mindst 6.000 km. Ikke korrigeret for km, årgang og variant.",
       x = NULL, y = "Gennemsnitspris (kr.)", fill = NULL,
       caption = paste0("Data: Bilbasen.dk og AutoScout24.de. Graf: genereret i RStudio. Kurs: ",
                        format(kurs, decimal.mark = ","), " kr./euro")) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.major.x = element_blank())
ggsave("graf_sammenligning.png", width = 9, height = 5, dpi = 150)

#______________________________________________________________________________#
## REGRESSION PR. MODEL
enyaq    <- bil_data_total |> filter(model == "enyaq")
lm_enyaq <- lm(pris_dkk ~ km_tal + reg_aar_tal + variant + land, data = enyaq)

bmw    <- bil_data_total |> filter(model == "ix3")
lm_bmw <- lm(pris_dkk ~ km_tal + reg_aar_tal + land, data = bmw)

# XC40: tomotor (to motorer)
volvo    <- bil_data_total |> filter(model == "xc40")
lm_volvo <- lm(pris_dkk ~ km_tal + reg_aar_tal + tomotor + land, data = volvo)

# Mustang Mach-E: gt
ford    <- bil_data_total |> filter(model == "mustang mach-e")
lm_ford <- lm(pris_dkk ~ km_tal + reg_aar_tal + gt + land, data = ford)

summary(lm_bmw)
summary(lm_volvo)
summary(lm_ford)

#______________________________________________________________________________#
## HYPOTESE: BESPARELSE EFTER AFGIFT OG PLADER
hypotese <- data.frame(
  model       = c("Skoda Enyaq", "BMW iX3", "Volvo XC40", "Ford Mustang Mach-E"),
  prisforskel = c(unname(coef(lm_enyaq)["landDK"]),
                  unname(coef(lm_bmw)["landDK"]),
                  unname(coef(lm_volvo)["landDK"]),
                  unname(coef(lm_ford)["landDK"])),
  p_vaerdi    = c(summary(lm_enyaq)$coefficients["landDK", "Pr(>|t|)"],
                  summary(lm_bmw)$coefficients["landDK", "Pr(>|t|)"],
                  summary(lm_volvo)$coefficients["landDK", "Pr(>|t|)"],
                  summary(lm_ford)$coefficients["landDK", "Pr(>|t|)"]))

hypotese <- hypotese |>
  mutate(sikker = ifelse(p_vaerdi < 0.05, "Ja", "Nej"))
hypotese

# BESPARELSE = PRISFORSKEL - AFGIFT - PLADER
# RÆKKEFØLGE SKAL PASSE TIL hypotese: Enyaq, iX3, XC40, Mach-E

hypotese$afgift <- c(6910, 40654, 6913, 0)    
hypotese$plader <- 110 * kurs                 

hypotese <- hypotese |>
  mutate(besparelse = prisforskel - afgift - plader,
         svar       = ifelse(sikker == "Ja" & besparelse > 0, "Ja", "Nej"))

# SAMME MED DEN LAVE AFGIFT (BEDSTE TILFÆLDE)
hypotese$afgift_lav <- c(0, 21792, 0, 0)      
hypotese <- hypotese |>
  mutate(besparelse_lav = prisforskel - afgift_lav - plader,
         svar_lav       = ifelse(sikker == "Ja" & besparelse_lav > 0, "Ja", "Nej"))
hypotese

#______________________________________________________________________________#
## BESPARELSE EFTER AFGIFT OG PLADER
# Plot
ggplot(hypotese, aes(x = reorder(model, besparelse), y = besparelse, fill = svar)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = besparelse, ymax = besparelse_lav,
                    colour = "Besparelse hvis afgiften er lav"),
                width = 0.2, linewidth = 0.8) +
  # tal inde i søjlen
  geom_text(aes(label = format(round(besparelse), big.mark = ".", decimal.mark = ","),
                vjust = ifelse(besparelse >= 0, 1.5, -0.5)),
            colour = "white", size = 3) +
  # tal på toppen af stregen (kun hvor der er en streg, så Mach-E ikke får to tal)
  geom_text(data = hypotese |> filter(besparelse_lav != besparelse),
            aes(y = besparelse_lav,
                label = format(round(besparelse_lav), big.mark = ".", decimal.mark = ",")),
            vjust = -0.8, size = 3.5) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c("Ja" = "palegreen3", "Nej" = "#C62828")) +
  scale_colour_manual(values = c("Besparelse hvis afgiften er lav" = "black")) +
  scale_y_continuous(breaks = seq(-10000, 50000, by = 5000),
                     labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
  labs(title = "Import fra Tyskland betaler sig på 3 af 4 modeller – ikke på Mustang Mach-E",
       subtitle = "Søjle: besparelse med høj registreringsafgift (forsigtig). Nypris er antaget.",
       x = NULL,
       y = "Besparelse efter afgift og plader (kr.)",
       fill = "Betaler det sig?",
       colour = NULL,
       caption = "Data: Bilbasen, AutoScout24, Motorregistret (17-11-2026), FDM. Graf: genereret i RStudio") +
  theme_minimal()

ggsave("graf_besparelse.png", width = 9, height = 5, dpi = 150)
