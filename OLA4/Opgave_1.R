# ÅBEN OLA4.RPROJ FØR DU KØRER
### OPGAVE 1 BILBASEN OG AUTOSCOUT ###
# INDHOLDSFORTEGNELSE 
  ## 1. Opsætning med pakker og chromote
  ## 2. Funktioner
  ## 3. Hente biler for Skoda, BMW, Volvo og Ford
  ## 4. Hent forhandlere (1 bil pr. forhandler)
  ## 5. Samle og tjek 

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

maerker <- c("bmw", "skoda", "volvo", "ford")

#______________________________________________________________________________#

#### HER ER ALLE FUNKTIONERNE ####

# BRUGES TIL: FUNKTION DER HENTER ADRESSE FOR ET MÆRKE MED MINE FILTRE
# INPUT = MAERKE(TEKST)
# OUTPUT = URL (TEKST)
# BRUGES I: antal_sider - hent_side
lav_url <- function(maerke) {
  paste0("https://www.bilbasen.dk/brugt/bil/",
         maerke, 
         "?",
         "fuel=3", 
         "&regfrom=2022-01", 
         "&regto=2024-12", 
         "&mileagefrom=6000",
         "&includeengroscvr=true"
         , "&includeleasing=false", 
         "&sellertypes=dealer")
}


# BRUGES TIL: FUNKTION DER HENTER ANTAL SØGESIDER 1 MÆRKE HAR 
# INPUT = 1 BIL MAERKE 
# OUTPUT = 1 TAL (ANTAL SIDER)
# BRUGES I: Afsnit hvor jeg henter alle mærker
antal_sider <- function(maerke) {
  test$go_to(lav_url(maerke)); Sys.sleep(6)
  html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  read_html(html) |> html_text2() |> str_extract("(?<=Side 1 af )\\d+") |> 
    as.numeric()
}


# BRUGES TIL: FUNKTION DER HENTER ALLE BILER PÅ 1 SØGESIDE
# INPUT =  MAERKE (TEKST), SIDE_NR (TAL)
# OUTPUT = DATAFRAME
# BRUGES I: hent_maerke
hent_side <- function(maerke, side_nr){
  test$go_to(paste0(lav_url(maerke), "&page=", side_nr)); Sys.sleep(sample(5:8, 1))
  html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  kort <- read_html(html) |> html_elements("article")
  if (length(kort) == 0) stop(paste("ingen biler på side", side_nr))
  lapply(kort, hent_bil) |> bind_rows() |> mutate(maerke = maerke)
}


# BRUGES TIL: FUNKTION DER HENTER ALLE SIDER FOR 1 MÆRKE MED ET LOOP
# INPUT =  MAERKE, ANTAL (ANTAL SIDER)
# OUTPUT = DATAFRAME
# BRUGES I: Afsnit for jeg henter alle maerker
hent_maerke <- function(maerke, antal){
  liste <- list()
  for (i in 1:antal) {
    liste[[i]] <- tryCatch(
      { hent_side(maerke, i) },
      error = function(e) { cat("Fejl på side", i, "\n"); NULL }
    )
  }
  df <- bind_rows(liste) |> distinct(carid, .keep_all = TRUE)
  saveRDS(df, paste0(maerke, "_forhandler.rds"))
  cat(maerke, ":", nrow(df), "biler\n")
  df
}


# BRUGES TIL: AT LÆSE 1 BILKORT (ARTICLE) OG RETURNERE 1 RÆKKE
# INPUT = DETALJE_DATA (HTML ELEMENT)
# OUTPUT = DATAFRAME 
# BRUGES I: hent_side
hent_bil <- function(detalje_data){
# LINK  
  link <- detalje_data |> 
    html_element("a[data-e2e='search-result-link']") |> 
    html_attr("href") 
  carid <- link |>
    str_extract("\\d+$")
# BIL_MODEL  
  bil_model <- detalje_data |> 
    html_element("h3[data-e2e='listing-make-model']") |> 
    html_attr("data-e2e-value") 
# TYPE
  rak_typ <- detalje_data |> 
    html_element("[data-e2e='search-result-make-model']") |> 
    html_text2() |> 
    str_remove(fixed(bil_model)) |> 
    str_trim()
# PRIS
  pris <- detalje_data |> 
    html_element("[data-e2e='search-result-price']") |> 
    html_text2() |> 
    str_remove_all("[^0-9]") |> 
    as.numeric()  
# REG ÅR OG KØRTE KM
  reg_km <- detalje_data |> 
    html_elements(".Listing_properties___ptWv div") |> 
    html_text2()  
# BESKRIVELSE
  kort_beskriv <- detalje_data |> 
    html_elements(".ListingDetails_listItem___omDg") |> 
    html_text2() |> 
    paste(collapse = " | ")
# TEKST BOKS
  tekst_box <- detalje_data |> 
    html_element(".Listing_description__sCNNM") |> 
    html_text2()
# LOKATION AF BILEN
  lokation <- detalje_data |> 
    html_element(".Listing_location__nKGQz") |> 
    html_text2()
# FORHANDLER ID
  forhandler_id <- detalje_data |> 
    html_element("img.Listing_dealerLogoCard__wHl9H") |> 
    html_attr("src") |> 
    str_extract("(?<=bilinfo/)[0-9a-f-]{36}")
# NED I DATAFRAME
  df_maerke <- data.frame(
    carid       = carid,
    link        = link,
    bil_model   = bil_model,
    rak_typ     = rak_typ,
    pris        = pris,
    reg_aar     = reg_km [1],
    km_koert    = reg_km [2],
    detaljer    = kort_beskriv,
    beskrivelse = tekst_box,
    lokation    = lokation,
    forhandler_id = forhandler_id,
    scrapedate = Sys.Date()
  )
  return(df_maerke)
}


# BRUGES TIL: AT ÅBNE 1 BILS SIDE OG LÆSER FORHANDLER OPLYSNINGER
# INPUT = LINK (TEKST, FULDT LINK TIL ANNONCE)
# OUTPUT = DATAFRAME 
# BRUGES I: Afsnit hvor jeg skal hente data på 1 bil pr. forhandler
hent_forhandler <- function(link){
  test$go_to(link); Sys.sleep(sample(5:8,1))
  html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  bilside <- read_html(html)
  forhandler <- bilside |> 
    html_element("[data-e2e='vip-section-dealer-info']") |> 
    html_text2()
  
  navn <- str_split_i(forhandler, "\n",1)
  annonce <- str_split_i(forhandler, "\n", 2)
  annoncer <- as.numeric(str_extract(annonce, "\\d+"))
  adresse <- str_split_i(forhandler, "\n", 3)
  cvr <- str_extract(forhandler, "(?<=CVR-nr\\.: )\\d+")
  
  forhandler_info <- data.frame(
    carid = str_extract(link, "\\d+$"),
    navn = navn,
    adresse = adresse,
    annoncer = annoncer,
    cvr = cvr
  )
  forhandler_info
}
#______________________________________________________________________________#

## HER BEGYNDER SCRAPET FOR BILER ##
if (hent_igen) {
  sider <- sapply(maerker, antal_sider)
  sider
  hent_maerke("bmw",   sider["bmw"])
  hent_maerke("skoda", sider["skoda"])
  hent_maerke("volvo", sider["volvo"])
  hent_maerke("ford",  sider["ford"])
}

## SCRAPE SLUT ##

#______________________________________________________________________________#
## SAMLE BILER RDS FILER I EN DATAFRAME
df_alle_biler <- bind_rows(
  readRDS("bmw_forhandler.rds"),
  readRDS("skoda_forhandler.rds"),
  readRDS("volvo_forhandler.rds"),
  readRDS("ford_forhandler.rds"))
#______________________________________________________________________________#
## HENT FORHANDLER (1 BIL PR. FORHANDLER)
df_en_pr_handler <- df_alle_biler |>
  filter(!is.na(forhandler_id)) |>
  distinct(forhandler_id, .keep_all = TRUE)
#______________________________________________________________________________#
## HER BEGYNDER SCRAPET FOR FORHANDLER INFORMATION
if (hent_igen) {
liste_forhandler <- list()
for (i in 1:nrow(df_en_pr_handler)) {
  liste_forhandler[[i]] <- tryCatch(
    { hent_forhandler(df_en_pr_handler$link[i]) },
    error = function(e) { cat("Fejl ved bil", i, "\n"); NULL }
    )
  cat(i, "af", nrow(df_en_pr_handler), "\n")
  }
df_forhandler <- bind_rows(liste_forhandler)
saveRDS(df_forhandler, "forhandler_data.rds")
} else {
  df_forhandler <- readRDS("forhandler_data.rds")
}

## SCRAPE SLUT ##
#______________________________________________________________________________#

## SAMLE OG TJEK 
nrow(df_alle_biler)
table(df_alle_biler$maerke)
sum(duplicated(df_alle_biler$carid))
colSums(is.na(df_alle_biler))
nrow(df_forhandler)
colSums(is.na(df_forhandler))

