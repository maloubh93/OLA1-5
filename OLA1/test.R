library(chromote)
library(rvest)
library(stringr)
library(dplyr)
library(RMariaDB)
library(DBI)


con <- dbConnect(RMariaDB::MariaDB(),
                 host = "127.0.0.1", port = 3306,
                 user = "root",
                 password = Sys.getenv("localpw"),
                 dbname = "minibasen")

dbListTables(con)  

# Get miniurl 
mini_url <- "https://www.bilbasen.dk/brugt/bil/chevrolet?includeengroscvr=false&includeleasing=false&regfrom=2012-01"

test <- ChromoteSession$new()
test$view()

test$Page$navigate(mini_url)
html <- test$Runtime$evaluate("document.documentElement.outerHTML")$result$value
biler <- read_html(html) |> html_elements("article")

# Ydre loop

minibase <- as.data.frame(matrix(nrow = 0, ncol = 3))

# Indre loop 
for (bil in biler) {
 # bil <- biler[[1]] 
  
  price <- bil |> html_element(".Listing_price__6B3kE") |> html_text2()
  aar <- bil |> html_element(".ListingDetails_listItem___omDg") |> html_text2()
  carid <- bil |> html_element("a") |> html_attr("href") |> str_extract(pattern = "[0-9]+$")
  
  tempdf <- data.frame(
    pris = price,
    aar   = aar,
    carid = carid
  )  
  minibase <- rbind(minibase, tempdf)
}

dbWriteTable(con, "minibasen", minibase)

