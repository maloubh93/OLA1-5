### OPGAVE 1.3 POWER (KAMPAGNESIDE) ###
# INDHOLDSFORTEGNELSE
## Opsætning
## Funktioner
## Hent Power (scroll og gem alle bokse)
## Rens og tjek
## Elgiganten

#______________________________________________________________________________#
## OPSÆTNING
library(chromote)
library(rvest)
library(stringr)
library(dplyr)
library(tidyverse)

# ÆNDRE TIL TRUE HVIS DET SKAL HENTES IGEN
hent_igen <- FALSE

test <- ChromoteSession$new()
test$view()

# ADRESSEN PÅ POWERS KAMPAGNESIDE (robots.txt forbyder ikke /kampagne/aktuelt)
url_power <- "https://www.power.dk/kampagne/aktuelt"

#______________________________________________________________________________#
## FIND ANTAL BOKSE
test$go_to(url_power); Sys.sleep(6)
html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
bokse <- read_html(html) |> html_elements("li.slide")
antal <- length(bokse)
antal

#______________________________________________________________________________#
## FUNKTIONER

# BRUGES TIL: AT SCROLLE 1 BOKS IND I SYNSFELTET OG GEMME DENS HTML SOM TEKST
# INPUT  = I (BOKSENS NUMMER FRA 1)
# OUTPUT = HTML FOR BOKSEN (TEKST)
# BRUGES I: afsnit 4 (loopet)
hent_boks_html <- function(i){
  # JavaScript tæller fra 0, R fra 1, derfor i - 1
  scroll <- paste0("document.querySelectorAll('li.slide')[", i - 1,
                   "].scrollIntoView({inline:'center', block:'center'})")
  test$Runtime$evaluate(scroll)
  Sys.sleep(1)                                   # venter så boksen når at indlæse
  html  <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  boks  <- read_html(html) |> html_elements("li.slide")
  as.character(boks[[i]])
}

# BRUGES TIL: AT LÆSE 1 BOKS (HTML-TEKST) OG RETURNERE 1 RÆKKE
# INPUT  = BOKS_HTML (TEKST FRA hent_boks_html)
# OUTPUT = DATAFRAME MED 1 RÆKKE (navn, pris, spar, før-tekst, lager, link)
# BRUGES I: afsnit 5 (rens og tjek)
hent_kampagne <- function(boks_html){
  boks  <- read_html(boks_html)
  navn  <- boks |> html_element("h3 a") |> html_text2()
  pris  <- boks |> html_element("data.main-price") |> html_attr("value") |> as.numeric()
  spar  <- boks |> html_element(".savings-label") |> html_text2()
  foer  <- boks |> html_element("pwr-product-previous-price-disclaimer") |> html_text2()
  lager <- boks |> html_element(".stock-storage") |> html_text2()
  link  <- boks |> html_element("a.stretched-link") |> html_attr("href")
  
  data.frame(
    navn = navn,
    pris = pris,
    spar = spar,
    foer_tekst = foer,
    lager = lager,
    link = paste0("https://www.power.dk", link),
    scrapedate = Sys.Date()
  )
}

# BRUGES TIL: AT LÆSE 1 PRODUKTKORT FRA ELGIGANTEN OG RETURNERE 1 RÆKKE
# INPUT  = KORT_NODE (HTML-ELEMENT, ET li)
# OUTPUT = DATAFRAME MED 1 RÆKKE (navn, pris, føpris, spar, lager, sku, link)
# BRUGES I: afsnit 6 (Elgiganten)
hent_kort <- function(kort_node){
  alle <- kort_node |> html_elements(".inc-vat .sr-only") |> html_text2()
  
  pris <- alle |> str_subset("^Pris")    |> str_remove_all("[^0-9]") |> as.numeric()
  foer <- alle |> str_subset("^Førpris") |> str_remove_all("[^0-9]") |> as.numeric()
  spar <- alle |> str_subset("^Spar")    |> str_remove_all("[^0-9]") |> as.numeric()
  
  # HVIS FELTET MANGLER, GIV NA I STEDET FOR EN TOM VÆRDI
  pris <- if (length(pris) == 0) NA else pris
  foer <- if (length(foer) == 0) NA else foer
  spar <- if (length(spar) == 0) NA else spar
  
  navn  <- kort_node |> html_element("h2 a") |> html_text2()
  link  <- kort_node |> html_element("h2 a") |> html_attr("href")
  sku   <- kort_node |> html_element("span.sku") |> html_text2()
  lager <- kort_node |> html_element("span.line-clamp-2") |> html_text2()
  
  data.frame(
    navn = navn, pris = pris, foer_pris = foer, spar = spar,
    lager = lager, sku = sku,
    link = paste0("https://www.elgiganten.dk", link),
    scrapedate = Sys.Date()
  )
}

#______________________________________________________________________________#
## HENT POWER (SCROLL OG GEM ALLE BOKSE)
## HER BEGYNDER SCRAPET ##
if (hent_igen) {
  bokse_html <- list()
  for (i in 1:antal) {
    bokse_html[[i]] <- tryCatch(
      { hent_boks_html(i) },
      error = function(e) { cat("Fejl ved boks", i, "\n"); NULL }
    )
  }
  saveRDS(bokse_html, "bokse_html.rds")
} else {
  bokse_html <- readRDS("bokse_html.rds")
}
## SCRAPE SLUT ##

length(bokse_html)

#______________________________________________________________________________#
## RENS OG TJEK
df_power <- lapply(bokse_html, hent_kampagne) |> bind_rows()
nrow(df_power)
colSums(is.na(df_power))
n_distinct(df_power$navn)

# 2 PRODUKTER STÅR TO GANGE: DET ER DUBLETTER, DEN ENE FJERNES (VIA LINKET)
df_power <- df_power |> distinct(link, .keep_all = TRUE)
nrow(df_power)

# FØRPRIS, DATOER OG RABAT UDLEDES AF TEKSTEN
datoer <- str_extract_all(df_power$foer_tekst, "\\d{1,2}/\\d{1,2}")   # fx "12/11"

df_power <- df_power |>
  mutate(
    foer_pris = foer_tekst |> str_extract("(?<=Førpris: )[0-9.]+") |>
      str_remove_all("\\.") |> as.numeric(),                          # "8.999" -> 8999
    start = sapply(datoer, function(x) x[1]),                         # første dato
    slut  = sapply(datoer, function(x) x[2]),                         # anden dato
    rabat_pct = round((foer_pris - pris) / foer_pris * 100, 1)
  )

colSums(is.na(df_power))
table(df_power$lager)
head(df_power)
saveRDS(df_power, "df_power.rds")

#______________________________________________________________________________#
## ELGIGANTEN (KATEGORIEN MOBIL OG TABLET)
# Elgiganten har ca. 3.000 tilbud, så jeg afgrænser til kategorien, hvor Powers produkter findes
# robots.txt forbyder ikke /tilbud
url_elgi <- "https://www.elgiganten.dk/tilbud/mobil-og-tablet"
test$go_to(url_elgi); Sys.sleep(8)
html_k <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
side_k <- read_html(html_k)

# ET PRODUKTKORT = ET li UNDER GRID-LISTEN
kort <- html_elements(side_k, "ol[class*='grid-flow-row-dense'] > li")
length(kort)


df_elgiganten <- lapply(kort, hent_kort) |> bind_rows()
nrow(df_elgiganten)
colSums(is.na(df_elgiganten))
n_distinct(df_elgiganten$link)

saveRDS(df_elgiganten, "df_elgiganten.rds")

#______________________________________________________________________________#
## SAMMENLIGN POWER OG ELGIGANTEN
power3 <- df_power |>
  filter(str_detect(navn, "iPhone 17 256|Galaxy S26 Ultra|Tab A11")) |>
  transmute(
    produkt = case_when(
      str_detect(navn, "iPhone 17")  ~ "iPhone 17 256 GB sort",
      str_detect(navn, "S26 Ultra")  ~ "Galaxy S26 Ultra 256 GB",
      str_detect(navn, "Tab A11")    ~ "Galaxy Tab A11+ 128 GB"),
    power_pris = pris,
    power_foer = foer_pris)

# ELGIGANTEN VALGT PÅ VARENUMMER (sku)
elgi3 <- df_elgiganten |>
  filter(sku %in% c("1006805", "982749", "1039737")) |>
  transmute(
    produkt = case_when(
      sku == "982749"  ~ "iPhone 17 256 GB sort",
      sku == "1039737" ~ "Galaxy S26 Ultra 256 GB",
      sku == "1006805" ~ "Galaxy Tab A11+ 128 GB"),
    elgi_pris = pris,
    elgi_foer = foer_pris)

# JOIN PÅ FÆLLES PRODUKTNAVN OG REGN FORSKELLEN
sammenligning <- inner_join(power3, elgi3, by = "produkt") |>
  mutate(forskel  = power_pris - elgi_pris,        # positiv = Elgiganten er billigst
         billigst = case_when(forskel > 0 ~ "Elgiganten",
                              forskel < 0 ~ "Power",
                              TRUE        ~ "Ens"))
sammenligning
saveRDS(sammenligning, "sammenligning_power_elgiganten.rds")

#______________________________________________________________________________#
## PLOT
pris_lang <- sammenligning |>
  select(produkt, Power = power_pris, Elgiganten = elgi_pris) |>
  pivot_longer(-produkt, names_to = "butik", values_to = "pris")

ggplot(pris_lang, aes(x = produkt, y = pris, fill = butik)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = scales::number(pris, big.mark = ".")),
            position = position_dodge(width = 0.8), vjust = -0.4, size = 3.5) +
  scale_x_discrete(labels = scales::label_wrap(16)) +
  scale_y_continuous(labels = scales::label_number(big.mark = "."),
                     expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(values = c(Power = "darkorange2", Elgiganten = "navyblue")) +
  labs(title = "Samme pris på to af tre produkter, Elgiganten er billigst på iPhone 17",
       x = NULL, y = "Pris i kr. (inkl. moms)", fill = NULL,
       caption = paste0("Data: Power.dk og Elgiganten.dk, hentet ",
                        format(max(df_power$scrapedate), "%d.%m.%Y"),
                        ". Graf: genereret i RStudio")) +
  theme_minimal()

ggsave("graf_power_elgiganten.png", width = 9, height = 5, dpi = 150)
