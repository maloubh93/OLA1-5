library(chromote)
library(rvest)
library(stringr)
library(dplyr)
library(RMariaDB)
library(DBI)

#____________________________________________________________________#
# Log fil 
# Bruges til: at skrive en linje med klokkesæt til logfilen

skriv_log <- function(tekst){
  cat(format(Sys.time(),"%Y-%m-%d %H:%M:%S"), tekst, "\n",
      file = "/home/ubuntu/git/ola5/bilbasen.log", append = TRUE)
}
skriv_log("scriptet startede")
#____________________________________________________________________#
# Opret forbindelse 
con <- dbConnect(RMariaDB::MariaDB(),
                 user = "ola",
                 password = Sys.getenv("RDB_PW"),
                 dbname = "bilbasen",
                 host   = "localhost")

test <- ChromoteSession$new()
maerker <- c("bmw", "skoda", "volvo", "ford")
#____________________________________________________________________#
# Funktioner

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
      error = function(e) { skriv_log(paste("Fejl på side", i, "for", maerke)); NULL }
    )
  }
  df <- bind_rows(liste) |> distinct(carid, .keep_all = TRUE)
  skriv_log(paste(maerke, ":", nrow(df), "biler"))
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
#______________________________________________________________________________#
# Test (ét mærke)
# sider <- antal_sider("bmw")
# skriv_log(paste("bmw har", sider, "sider"))

# Her starter mit scrape
skriv_log("henter biler for alle mærker")
alle_biler <- list()

for (m in maerker){
  antal <- antal_sider(m)
  skriv_log(paste(m, "har", antal, "sider"))
  alle_biler[[m]] <- hent_maerke(m, antal)
}
df_nu <- bind_rows(alle_biler)
skriv_log(paste("i alt", nrow(df_nu), "biler hentet"))

## SCRAPE SLUT ##

#______________________________________________________________________________#
# Gem i databasen

# stamdata: kun biler, der ikke allerede ligger i m_bil
kendte <- dbGetQuery(con, "SELECT carid FROM m_bil")$carid

nye <- df_nu |>
  mutate(carid = as.numeric(carid)) |>
  filter(!is.na(carid), !(carid %in% kendte)) |>
  distinct(carid, .keep_all = TRUE) |>
  select(carid, maerke, bil_model, rak_typ, reg_aar, km_koert,
         lokation, forhandler_id, link)

if (nrow(nye) > 0) dbAppendTable(con, "m_bil", nye)
skriv_log(paste("nye biler gemt i m_bil:", nrow(nye)))

# variable data: en pris pr. bil pr. kørsel
priser <- df_nu |>
  mutate(carid = as.numeric(carid)) |>
  filter(!is.na(carid), !is.na(pris)) |>
  distinct(carid, .keep_all = TRUE) |>
  transmute(carid, pris, scrapedate = Sys.Date(), koersel_tid = Sys.time())

dbAppendTable(con, "m_pris", priser)
skriv_log(paste("priser gemt i m_pris:", nrow(priser)))
#______________________________________________________________________________#
# Afslut 
test$close()
dbDisconnect(con)
skriv_log("scriptet sluttede")
