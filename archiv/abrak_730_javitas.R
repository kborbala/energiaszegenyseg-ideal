# =====================================================================
# 730. R-lépés – javítás: 7 ábra újrarajzolása
#   K02–K04: a sziluettábrák alcíme nem takarja az "n =" feliratot
#   K07–K08: a gáz hőmérséklet-érzékenység magyar felirata
#   G04: a szezonális görbe saját skálán (eddig lapos volt)
#   G05: az fREML-tengelyfelirat nem lóg a számokra
# A PNG-ket felülírja az "abrak_730" mappában (ugyanazzal a névvel),
# a 7 javított oldalt pedig külön PDF-be is kiteszi:
# abrak_730/abrak_javitott_730.pdf
# =====================================================================

library(dplyr)
library(mgcv)
library(cluster)

szor <- function(a, b) a / (1 / b)
szinek <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a")

if (capabilities("cairo")) {
  grDevices::cairo_pdf("abrak_730/abrak_javitott_730.pdf", width = 10, height = 7, onefile = TRUE)
} else {
  grDevices::pdf("abrak_730/abrak_javitott_730.pdf", width = 10, height = 7, encoding = "ISOLatin2")
}
pdf_eszkoz <- dev.cur()

abra <- function(sorszam, fajlnev, cim, rajz, w = 10, h = 7) {
  fut <- function() { par(mfrow = c(1, 1), oma = c(0, 0, 0, 0), mar = c(5, 4, 4, 2)); tryCatch(rajz(), error = function(e) {
    plot.new(); title(paste(sorszam, cim))
    text(0.5, 0.5, paste("Hiba:", conditionMessage(e)), col = "red")
    cat("  HIBA a(z)", sorszam, "ábránál:", conditionMessage(e), "\n")
  }) }
  png(file.path("abrak_730", paste0(sorszam, "_", fajlnev, ".png")),
      width = w, height = h, units = "in", res = 150)
  fut(); dev.off()
  dev.set(pdf_eszkoz); fut()
  cat("Kész:", sorszam, cim, "\n")
}
cimsor <- function(sorszam, cim, alcim = NULL) {
  title(main = paste0(sorszam, ". ", cim), adj = 0, cex.main = 1.15)
  if (!is.null(alcim)) mtext(alcim, side = 3, line = 0.3, adj = 0, cex = 0.85, col = "grey30")
}

r570 <- readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")
mA <- r570$modellek$A; mB <- r570$modellek$C3; Z570 <- r570$Z
klA <- cutree(mA$ward, k = 4); klB <- cutree(mB$ward, k = 3)
r647 <- readRDS("IDEAL_forditott_anyagi_survey_647.rds")
klC <- cutree(r647$hierarchia, k = 4)

valtozo_nev <- c(
  atlag_W = "Átlagos villamos teljesítmény", hetkoznapi_alap_W = "Hétköznapi alapfogyasztás",
  cv_W = "Villany relatív ingadozása", esti_reggeli_kulonbseg = "Esti–reggeli eltérés",
  hetvegi_kulonbseg_arany = "Hétvégi villanyeltérés", napszakos_eltolodas = "Napszakos eltolódás",
  gaz_5C_kWh = "Gáz 5 °C-on", gaz_hofok_erzekenyseg = "Gáz hőmérséklet-érzékenység",
  gaz_hetvegi_kulonbseg_arany = "Hétvégi gázeltérés",
  belteri_hom_C = "Beltéri hőmérséklet", belteri_para_pct = "Beltéri páratartalom")
cimke <- function(v) ifelse(v %in% names(valtozo_nev), valtozo_nev[v], v)

# K02–K04
sziluett_abra <- function(sorszam, nev, cim, kl, tav, elotag) {
  abra(sorszam, nev, cim, function() {
    s <- silhouette(kl, tav)
    par(mar = c(5, 2, 4, 2))
    plot(s, col = szinek[seq_along(unique(kl))], border = NA, main = "",
         xlab = "Sziluettérték", cex.names = 0.6, do.n.k = TRUE, do.clus.stat = TRUE)
    cimsor(sorszam, paste0(cim, ", felülről ", elotag, "1, ", elotag, "2, …"))
  }, h = 8)
}
sziluett_abra("K02", "sziluett_A", "Sziluettábra, A modell (4 klaszter)", klA, mA$tav, "A")
sziluett_abra("K03", "sziluett_B", "Sziluettábra, B modell (3 klaszter)", klB, mB$tav, "B")
sziluett_abra("K04", "sziluett_C", "Sziluettábra, C modell (4 klaszter)", klC, r647$tavolsag, "C")

# K07–K08
profil_abra <- function(sorszam, nev, cim, kl, valtozok, elotag) {
  abra(sorszam, nev, cim, function() {
    Zs <- Z570[names(kl), valtozok, drop = FALSE]
    M <- sapply(valtozok, function(v) tapply(Zs[, v], kl, median))
    rownames(M) <- paste0(elotag, sort(unique(kl)))
    hatar <- max(abs(M)); szin <- hcl.colors(21, "Blue-Red 3")
    par(mar = c(13, 6, 4, 6))
    image(seq_len(ncol(M)), seq_len(nrow(M)), t(M), col = szin, zlim = c(-hatar, hatar),
          axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq_len(ncol(M)), labels = cimke(colnames(M)), las = 2, cex.axis = 0.85)
    axis(2, at = seq_len(nrow(M)), labels = rownames(M), las = 1)
    text(rep(seq_len(ncol(M)), each = nrow(M)), rep(seq_len(nrow(M)), ncol(M)),
         sprintf("%.1f", M), cex = 0.85)
    cimsor(sorszam, cim, "Standardizált változók mediánja (0 = mintaátlag; piros = magasabb, kék = alacsonyabb)")
  })
}
fogy_valt <- setdiff(colnames(Z570), c("belteri_hom_C", "belteri_para_pct"))
profil_abra("K07", "profil_A", "Klaszterprofilok, A modell", klA, fogy_valt, "A")
profil_abra("K08", "profil_B", "Klaszterprofilok, B modell", klB, colnames(Z570), "B")

# G04–G05
r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
m716 <- r716$modell

abra("G04", "szezon", "A beltéri hőmérséklet szezonális menete", function() {
  i <- which(sapply(m716$smooth, function(s) s$label) == "s(nap_szezon)")
  par(mar = c(5, 5, 4, 2))
  plot(m716, select = i, shade = TRUE, rug = FALSE, seWithMean = TRUE, scale = 0, xaxt = "n", las = 1,
       xlab = "", ylab = "Hatás (°C)", main = "")
  honapok <- as.Date(c("2017-11-01", "2017-12-01", "2018-01-01", "2018-02-01", "2018-03-01", "2018-04-01"))
  axis(1, at = as.numeric(honapok - as.Date("2017-11-01")) + 1,
       labels = c("nov.", "dec.", "jan.", "febr.", "márc.", "ápr."))
  abline(h = 0, col = "grey60")
  cimsor("G04", "A beltéri hőmérséklet szezonális menete", "A kültéri hőmérséklet hatásán felül, 95%-os sávval")
})

abra("G05", "rho_racs", "Az AR(1) paraméter (ρ) kiválasztása", function() {
  r1 <- read.csv2("IDEAL_GAMM_rho_racs_711.csv"); r2 <- read.csv2("IDEAL_GAMM_rho_racs_716.csv")
  par(mfrow = c(1, 2), mar = c(5, 7, 5, 1))
  plot(r1$rho, r1$fREML, type = "b", pch = 19, las = 1, xlab = "ρ", ylab = "")
  title(ylab = "fREML-pontszám", line = 5.5)
  title("Első rács (0,50–0,95)", cex.main = 0.95)
  plot(r2$rho, r2$fREML, type = "b", pch = 19, las = 1, xlab = "ρ", ylab = "")
  title(ylab = "fREML-pontszám", line = 5.5)
  abline(v = r716$rho, lty = 2, col = "red")
  title("Kiterjesztett rács, végleges képlet", cex.main = 0.95)
  mtext("G05. Az AR(1) paraméter (ρ) kiválasztása (kisebb pontszám = jobb)", side = 3, outer = TRUE,
        line = -1.5, adj = 0.02, font = 2, cex = 1.15)
})

dev.off(pdf_eszkoz)
cat("\nA 7 javított ábra elkészült: PNG-k az abrak_730 mappában, PDF: abrak_730/abrak_javitott_730.pdf\n")
