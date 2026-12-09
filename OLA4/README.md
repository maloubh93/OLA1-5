# OLA 4 – Webscraping, SQL og OpenSky

Obligatorisk læringsaktivitet i Dataanalyse, 1. semester (EK / CPH Business).
Besvarelsen ligger i `OLA 4 aflevering` (Word/PDF), og alle scripts og data ligger her.

## Sådan kører du scripts
1. Åbn **`OLA4.Rproj`** i RStudio (så virker de relative stier).
2. Installer pakkerne, der står øverst i hvert script (fx `rvest`, `chromote`, `dplyr`, `ggplot2`, `DBI`, `RMariaDB`).
3. Alle scripts har en kontakt øverst (`hent_igen <- FALSE`). Med `FALSE` læses de gemte `.rds`-filer, så scriptet kan køres uden at hente data igen. Sæt den til `TRUE` for at scrape forfra.
4. OpenSky (opgave 3) kræver en adgangsnøgle. Den står **ikke** i scriptene. Læg den i `~/.Renviron` og genstart R:
   ```
   OPENSKY_ID=din_klient_id
   OPENSKY_SECRET=din_klient_secret
   ```

## Scripts
| Opgave | Script | Indhold |
|---|---|---|
| 1.1 | `Opgave_1.R` | Bilbasen: biler og forhandlere (BMW, Skoda, Volvo, Ford) |
| 1.2 | `Opgave1_2.R` | AutoScout24: tyske biler (iX3, Enyaq, XC40, Mustang Mach-E) |
| 1.2 | `Rens_data.R` | Rens, sammenligning DK/DE, regression og besparelse efter afgift |
| 1.3 | `Opgave_1_3_power.R` | Powers kampagneside og sammenligning med Elgiganten |
| 2 | `SQL/bilbasen_ddl.sql` | DDL: database og tabeller (`forhandler`, `bil`, `pris`) |
| 2.2 | `SQL.R` | Gem første scrape i MySQL |
| 2.2 | `SQL/bilbasen_komplet.sql` | Dump af databasen med data og kørsel II |
| 2.3 | `Simuleret_koersel.R` | Simuleret kørsel II: nye, ændrede og solgte biler |
| 3 | `Opgave_3.R` | OpenSky: hent fly, ruter, min algoritme (`maks_drej`) |
| 3.5 | `Overvaagning.R` | Overvågning: finder mistænkelige fly én gang (cron-klar) |
| | `util.R` | `getToken()` og `getRawFromUrl()` (fra undervisningen, læser nøglen fra `~/.Renviron`) |

## Data
- `data_13nov/` – første scrape fra Bilbasen (13. november 2026), bruges til databasen i opgave 2.
- `*_forhandler.rds`, `*_de.rds`, `forhandler_data.rds` – Bilbasen (20. nov.) og AutoScout24 (21. nov.).
- `df_power.rds`, `df_elgiganten.rds`, `bokse_html.rds` – Power og Elgiganten (22. nov.).
- `fly_liste.rds`, `alle_ruter.rds`, `output/` – OpenSky (22. nov.).
- `circ*.rds`, `normjetcph.rds` – cirklende fly fra Thorbjørn Wulf (`github.com/cphstud/DALE25W43`).

## Kilder
Bilbasen.dk, AutoScout24.de, power.dk, elgiganten.dk, OpenSky Network, bboxfinder.com, Danmarks Nationalbank (kurs).
