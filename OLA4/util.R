library(httr)
library(jsonlite)
clientId     <- Sys.getenv("OPENSKY_ID")       # LIGGER I ~/.Renviron, IKKE I SCRIPTET
clientSecret <- Sys.getenv("OPENSKY_SECRET")   # LIGGER I ~/.Renviron, IKKE I SCRIPTET

# Request an access token

getToken <- function() {
  token=NULL
  response <- POST(
    url = "https://auth.opensky-network.org/auth/realms/opensky-network/protocol/openid-connect/token",
    body = list(
      grant_type = "client_credentials",
      client_id = clientId,
      client_secret = clientSecret
    ),
    encode = "form"
  )
  
  # Parse the JSON response
  response$status_code
  if (response$status_code == 200) {
    content <- content(response, as = "parsed", type = "application/json")
    token <- content$access_token
  }
  return(token)
}

# Lav funktion
getRawFromUrl <- function(url,token) {
  rawres=GET(
    url = url,
    add_headers(Authorization = paste("Bearer", token, sep = " "))
  )
  status <- rawres$status_code
  
  if(rawres$status_code==401){
    token <- getToken() 
    rawres <- GET(
      url = url,
      add_headers(Authorization = paste("bearer", token, sep = " "))
    )
  }
  return(rawres)
}

