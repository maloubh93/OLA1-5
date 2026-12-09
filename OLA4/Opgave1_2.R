# ÅBEN OLA4.RPROJ FØR DU KØRER
### OPGAVE 1 BILBASEN OG AUTOSCOUT ###
# INDHOLDSFORTEGNELSE 
## 1. Opsætning med pakker og chromote
## 2. Funktioner
## 3. Hente biler for Skoda, BMW, Volvo og Ford
## 4. Samle og tjek 

#______________________________________________________________________________#


## Opsætning med pakker og chromote
library(chromote)
library(rvest)
library(stringr)
library(dplyr)

# BRUGES NÅR DER ALLEREDE ER HENTET FILER
# ÆNDRE TIL TRUE HVIS DET SKAL HENTES IGEN
hent_igen <- FALSE

test <- ChromoteSession$new()
test$view()

#______________________________________________________________________________#

#### HER ER ALLE FUNKTIONERNE ####

# BRUGES TIL: ADRESSE FOR ÉN MODEL PÅ AUTOSCOUT24 MED MINE FILTRE
# INPUT  = MAERKE (TEKST), MODEL (TEKST)
# OUTPUT = URL (TEKST)
# BRUGES I: antal_sider_de, hent_side_de
lav_url_de <- function(maerke, model) {
  paste0("https://www.autoscout24.de/lst/", maerke, "/", model, "/ft_elektro",
         "?&fregfrom=2022", "&fregto=2024", "&kmfrom=6000",
         "&custtype=D", "&cy=D", "&damaged_listing=exclude",
         "&powertype=kw", "&sort=standard", "&atype=C")
}


# BRUGES TIL: FUNKTION DER HENTER ANTAL SØGESIDER FOR 1 MODEL
# INPUT  = MAERKE (TEKST), MODEL (TEKST)
# OUTPUT = 1 TAL (ANTAL SIDER)
# BRUGES I: afsnit 3 (hent alle modeller)
antal_sider_de <- function(maerke, model) {
  test$go_to(lav_url_de(maerke, model)); Sys.sleep(6)
  html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  antal <- read_html(html) |> html_text2() |> str_extract("[\\d.]+(?= Angebote)") |>
    str_remove_all("\\.") |>
    as.numeric()
  ceiling(antal / 20)
}


# BRUGES TIL: AT LÆSE BIL-KORTENE (ARTICLE) PÅ EN SIDE OG RETURNERE EN RÆKKE PR. BIL
# INPUT  = DETALJE_DATA (HTML-ELEMENTER, ALLE KORT PÅ SIDEN)
# OUTPUT = DATAFRAME
# BRUGES I: hent_side_de
hent_bil_de <- function(detalje_data){
  carid         <- detalje_data |> html_attr("data-guid")
  bil_model     <- detalje_data |> html_attr("data-model")
  maerke        <- detalje_data |> html_attr("data-make")
  pris_eur      <- detalje_data |> html_attr("data-price") |> as.numeric()
  reg_aar       <- detalje_data |> html_attr("data-first-registration")
  km_koert      <- detalje_data |> html_attr("data-mileage") |> as.numeric()
  forhandler_id <- detalje_data |> html_attr("data-customer-id")
  forhandler    <- detalje_data |> html_element("[data-testid='dealer-company-name']") |> html_text2()
  postnr        <- detalje_data |> html_attr("data-listing-zip-code")
  titel_de      <- detalje_data |> html_element("h2") |> html_text2()
  
  df_de <- data.frame(
    carid = carid, bil_model = bil_model, maerke = maerke, pris_eur = pris_eur,
    reg_aar = reg_aar, km_koert = km_koert, titel_de = titel_de,
    forhandler_id = forhandler_id, forhandler = forhandler, postnr = postnr,
    land = "DE", scrapedate = Sys.Date()
  )
  return(df_de)
}


# BRUGES TIL: FUNKTION DER HENTER ALLE BILER PÅ 1 SØGESIDE
# INPUT  = MAERKE (TEKST), MODEL (TEKST), SIDE_NR (TAL)
# OUTPUT = DATAFRAME
# BRUGES I: hent_model_de
hent_side_de <- function(maerke, model, side_nr){
  test$go_to(paste0(lav_url_de(maerke, model), "&page=", side_nr)); Sys.sleep(sample(5:8, 1))
  html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  kort <- read_html(html) |> html_elements("article")
  if (length(kort) == 0) stop(paste("ingen biler på side", side_nr))
  hent_bil_de(kort)
}



# BRUGES TIL: FUNKTION DER HENTER ALLE SIDER FOR 1 MODEL MED ET LOOP
# INPUT  = MAERKE, MODEL, ANTAL (ANTAL SIDER)
# OUTPUT = DATAFRAME
# BRUGES I: afsnit 3 (hent alle modeller)
hent_model_de <- function(maerke, model, antal){
  liste <- list()
  for (i in 1:antal) {
    liste[[i]] <- tryCatch(
      { hent_side_de(maerke, model, i) },
      error = function(e) { cat("Fejl på side", i, "\n"); NULL }
    )
  }
  df <- bind_rows(liste) |> distinct(carid, .keep_all = TRUE)
  saveRDS(df, paste0(maerke, "_de.rds"))
  cat(maerke, model, ":", nrow(df), "biler\n")
  df
}

#______________________________________________________________________________#

## HER BEGYNDER SCRAPET FOR BILER DE ##
if (hent_igen) {
  hent_model_de("skoda", "enyaq",          antal_sider_de("skoda", "enyaq"))
  hent_model_de("bmw",   "ix3",            antal_sider_de("bmw", "ix3"))
  hent_model_de("volvo", "xc40",           antal_sider_de("volvo", "xc40"))
  hent_model_de("ford",  "mustang-mach-e", antal_sider_de("ford", "mustang-mach-e"))
}
## SCRAPE SLUT ##

#______________________________________________________________________________#
## SAMLE BILER RDS FILER I EN DATAFRAME
df_alle_biler_de <- bind_rows(
  readRDS("skoda_de.rds"),
  readRDS("bmw_de.rds"),
  readRDS("volvo_de.rds"),
  readRDS("ford_de.rds"))
#______________________________________________________________________________#

## SAMLE OG TJEK 
nrow(df_alle_biler_de)
table(df_alle_biler_de$bil_model)
sum(duplicated(df_alle_biler_de$carid))
colSums(is.na(df_alle_biler_de))


