# ============================================================
# OLA 2 - 5.2 uddybet: Hvorfor har nogle lande højere forbrugsvækst end andre?
# Idé: Husholdningernes samlede forbrug vokser, hvis der kommer flere indbyggere, eller hvis hver
# indbygger bruger mere. Vi deler derfor væksten i to dele:
#     forbrugsvækst  ≈  befolkningsvækst  +  vækst i forbrug pr. indbygger
# Vi sammenligner også med BNP-væksten.
# Kør fra projektets rod (åbn OLA2.Rproj). Kør først Opgave5.R og data/API/hent_Forklaring.R.
# ============================================================
source("Script/00_vaelg_lande.R")

vb <- read.csv("data/Klar/Aarlig_realvaekst_9_lande.csv", stringsAsFactors = FALSE)
vb$time <- as.Date(vb$time)
koder <- names(vb)[-1]
slut  <- max(vb$time)

# 1. Gennemsnitlig årlig forbrugsvækst (fra 5.2)
forbrug <- colMeans(vb[, koder])

# 2. BNP-vækst: samme beregning som for forbruget, (x_t / x_(t-4) - 1) * 100
bnp <- read.csv("data/Rådata/Eurostat_namq_10_gdp.csv", stringsAsFactors = FALSE)
bnp$time <- as.Date(bnp$time)
bnp_vaekst <- sapply(koder, function(k) {
  x <- bnp[bnp$geo == k, ]; x <- x[order(x$time), ]; n <- nrow(x)
  y <- c(rep(NA, 4), (x$values[5:n] / x$values[1:(n - 4)] - 1) * 100)
  mean(y[x$time >= as.Date("2000-01-01") & x$time <= slut], na.rm = TRUE)
})

# 3. Befolkningsvækst pr. år: gennemsnitlig årlig vækst fra 1. januar 2000 til seneste 1. januar
pop <- read.csv("data/Rådata/Eurostat_demo_pjan.csv", stringsAsFactors = FALSE)
pop$time <- as.Date(pop$time)
sidste_aar <- max(pop$time)
aar <- as.numeric(format(sidste_aar, "%Y")) - 2000
befolkning <- sapply(koder, function(k) {
  a <- pop$values[pop$geo == k & pop$time == as.Date("2000-01-01")]
  b <- pop$values[pop$geo == k & pop$time == sidste_aar]
  ((b / a)^(1 / aar) - 1) * 100
})

# 4. Samlet tabel
landekoder <- read.csv2("data/Rådata/Landekoder.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
landekoder$TITEL[landekoder$KODE == "NL"] <- "Holland"   # opgaven bruger navnet Holland (DST's liste hedder Nederlandene)
iso_kode   <- function(x) ifelse(x == "EL", "GR", ifelse(x == "UK", "GB", x))
tab <- data.frame(kode = koder, land = landekoder$TITEL[match(iso_kode(koder), landekoder$KODE)],
                  forbrug = as.numeric(forbrug), bnp = as.numeric(bnp_vaekst),
                  befolkning = as.numeric(befolkning))
tab$pr_indbygger <- tab$forbrug - tab$befolkning          # forbrugsvækst pr. indbygger (tilnærmelse)
tab <- tab[order(-tab$forbrug), ]
tab[, -(1:2)] <- round(tab[, -(1:2)], 2)
tab
write.csv(tab, "data/Klar/Forklaring_forbrugsvaekst.csv", row.names = FALSE)

# 5. Hænger forbrugsvæksten sammen med BNP og befolkning? (9 lande, vejledende)
round(c(med_bnp = cor(tab$forbrug, tab$bnp), med_befolkning = cor(tab$forbrug, tab$befolkning),
        med_pr_indbygger = cor(tab$forbrug, tab$pr_indbygger)), 2)

# 6. Figur: forbrugsvæksten som sum af befolkningsvækst og vækst pr. indbygger
tegn_forklaring <- function() {
  par(mar = c(5, 5, 4, 1))
  mat <- rbind(tab$befolkning, tab$pr_indbygger)
  colnames(mat) <- tab$kode
  b <- barplot(mat, col = c("#E69F00", "#0072B2"), ylim = c(0, max(tab$forbrug) * 1.2), las = 1,
               ylab = "Procent pr. år", main = "Forbrugsvækst = befolkningsvækst + vækst pr. indbygger")
  grid(nx = NA, ny = NULL, col = "grey88", lty = 1)                  # vandret gitter
  b <- barplot(mat, col = c("#E69F00", "#0072B2"), ylim = c(0, max(tab$forbrug) * 1.2), axes = FALSE, add = TRUE)   # søjlerne oven på gitteret
  text(b, tab$forbrug, labels = format(tab$forbrug, decimal.mark = ","), pos = 3, font = 2)
  legend("topright", legend = c("Befolkningsvækst", "Vækst i forbrug pr. indbygger"), fill = c("#E69F00", "#0072B2"), bty = "n")
  mtext("Gennemsnit 2000 til dags dato. Kilde: Eurostat (namq_10_fcs og demo_pjan)", side = 1, line = 4, adj = 1, cex = 0.8)
}
tegn_forklaring()                                                  # på skærmen
png("Plots/opg5_2_forklaring.png", width = 2400, height = 1500, res = 220); tegn_forklaring(); dev.off()
