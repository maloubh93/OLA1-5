# OLA 1–5 – samlet aflevering

Malou Bernt · Dataanalyse, 1. semester · Cphbusiness · afleveret 10. december 2026

Dette repository samler koden fra de fem obligatoriske læringsaktiviteter (OLA). Den samlede rapport (PDF) er afleveret sammen med linket til dette repository. Hver OLA ligger i sin egen mappe.

| OLA | Emne | Mappe | Gruppe |
|---|---|---|---|
| 1 | Bolig-analyse (Boligsiden): rensning, beskrivende statistik, regression, terninger og loops | [`OLA1`](OLA1) | Gruppeopgave |
| 2 | Boliger, forbrugertillid, DST og Eurostat | [`OLA2`](OLA2) | Gruppeopgave |
| 3 | Forbrugertillid, kombinationsalgoritme, PCA og julehandel | [`OLA3`](OLA3) | Gruppeopgave |
| 4 | Elbiler fra Bilbasen, import fra Tyskland, Power og Elgiganten, SQL | [`OLA4`](OLA4) | Individuel |
| 5 | IoT-sensor (HC-SR04 + NodeMCU) til AWS og MySQL, automatisk dataindsamling med cron, cumulative link model | [`OLA5`](OLA5) | Individuel |

## Øvrige repositories
- OLA 3 (gruppens fælles kode): <https://github.com/rsloek/OLA3>
- OLA 5 (samme kode som i `OLA5`-mappen): <https://github.com/maloubh93/OLA5>

## Server og database
OLA 4 og OLA 5 bruger en MySQL-database på en Ubuntu-server hos AWS.
- Ingen adgangskoder ligger i koden. I OLA 5 hentes databasens kode fra miljøvariablen `RDB_PW` (`Sys.getenv("RDB_PW")`). I OLA 4 spørger scriptet efter koden (`rstudioapi::askForPassword`).
- Databasen til OLA 4 kan genskabes fra SQL-filerne i [`OLA4/SQL`](OLA4/SQL).
- `OLA5/sensor_node/sensor_node.ino` har pladsholdere (`DIT_WIFI_NAVN`, `DIN_ADGANGSKODE`) i stedet for wifi-oplysninger.
- `OLA5/plumber_api.R` er API'et på serveren, og `OLA5/bilbasen_cron.R` er scriptet, som cron kører automatisk. Loggen fra kørslerne ligger i `OLA5/Bilbasen.log`.

## Bemærkninger
- Store datafiler og midlertidige filer (`.RData`, `.rds`, `.Rhistory`) er ikke med. Data og resultater fremgår af rapporten.
- Scripts er skrevet i R (RStudio); sensorkoden er skrevet til Arduino IDE.
