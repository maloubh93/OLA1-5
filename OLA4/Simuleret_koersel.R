set.seed(1)
koersel2 <- df_alle_biler

# 5 biler er blevet solgt 
solgte <- sample(koersel2$carid, 5)
koersel2 <- koersel2 |> filter(!(carid %in% solgte))

# Tjek at de 5 er fjernet 2206
nrow(koersel2)

# 3 biler har ændret pris 
aendrede <- sample(koersel2$carid, 3)
koersel2 <- koersel2 |> mutate(pris = ifelse(carid %in% aendrede, pris - 10000, pris))

# Tjek om det er gået igennem
sum(is.na(koersel2$pris))
nrow(koersel2)

# Sæt ny og gammel pris side om side til tjek 
aendret <- koersel2 |> 
  inner_join(df_alle_biler, by = "carid", suffix = c("_ny", "_gammel")) |> 
  filter(pris_ny != pris_gammel) |> 
  select(carid, maerke_ny, bil_model_ny, pris_gammel, pris_ny)

# Tilføj 2 nye biler ved at kopiere 2 rækker og give dem nye carid
nye_biler <- head(koersel2, 2) |> 
  mutate(carid = c("9000001", "9000002"))
koersel2 <- bind_rows(koersel2, nye_biler)

# Tjek at de er tilføjet 2208
nrow(koersel2)

# Tilføj en ny dato
koersel2$scrapedate <- max(df_alle_biler$scrapedate) +1

# Tjek om det nye data er kommet på
nrow(koersel2)
nye_biler$carid %in% df_alle_biler$carid
unique(koersel2$scrapedate)

head(koersel2)

# Nu henter jeg forrige kørsel og finder forskellene 

gammel_bil <- dbReadTable(con, "bil")
gammel_pris <- dbReadTable(con, "pris")

gammel <- gammel_bil |> 
  filter(sold == FALSE) |> 
  inner_join(gammel_pris, by = "carid") |> 
  group_by(carid) |> 
  slice_max(scrapedate, n = 1, with_ties = FALSE) |> 
  ungroup()
nrow(gammel)

# Nye biler i koersel_2
nye <- anti_join(koersel2, gammel, by = "carid")
solgt <- anti_join(gammel, koersel2, by = "carid")

nrow(nye)
nrow(solgt)

# Opdater databasen med koersel_2
nrow(nye); nrow(solgt); nrow(aendret)

dbIsValid(con)


# Lav ny data til database med opdateringer 

# Ny bildata
bil_nye <- nye |> 
  select(
    carid, forhandler_id, maerke, bil_model, rak_typ, reg_aar, km_koert, detaljer, beskrivelse, lokation)
dbWriteTable(con, "bil", bil_nye, append=TRUE, row.names=FALSE)

# Tjek at alt er kommet med 2213
dbGetQuery(con, "SELECT COUNT(*) FROM bil")

pris_nye <- nye |> 
  select(carid, pris, )
dbWriteTable(con, "pris", pris_nye, append=TRUE, row.names=FALSE)

# Tjek at alt er kommet med 2213
dbGetQuery(con, "SELECT COUNT(*) FROM pris")

# Ændrede priser
pris_aendret <- aendret |> 
  transmute(carid, pris = pris_ny, scrapedate)
dbWriteTable(con, "pris", pris_aendret, append=TRUE, row.names=FALSE)

# Tjek at ændringen er gået igennem 2213
dbGetQuery(con, "SELECT COUNT(*) FROM pris")

# Find de solgte biler
for (id in solgt$carid) {
  dbExecute(con, "UPDATE bil SET sold = TRUE WHERE carid = ?", params = list(id))
  
}

# Tjek om det gik igennem 
dbGetQuery(con, "SELECT COUNT(*) FROM bil WHERE sold = TRUE")

solgte_db <- dbGetQuery(con, "SELECT carid FROM bil WHERE sold = TRUE")

# Der gik noget galt ved upload 
dbExecute(con, "UPDATE pris SET scrapedate = ? WHERE carid IN (?, ?)",
          params = list(as.character(ny_dato), "9000001", "9000002"))

dbGetQuery(con, "SELECT carid, pris, scrapedate FROM pris WHERE carid IN ('9000001', '9000002')")

dbGetQuery(con, "SELECT COUNT(*) FROM pris WHERE scrapedate IS NULL")


