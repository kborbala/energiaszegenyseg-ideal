# =====================================================================
# 750. R-lépés – Az ábrák a dolgozatba szánt formában
#   Ugyanaz a 28 ábra, mint a 730-ban (K: klaszter, I: indexek, G: GAMM),
#   de dolgozatba illeszthető formában:
#     - nincs cím és alcím a képen (az ábracím a Wordbe kerül, alá),
#     - magyar tizedesvessző, magyar feliratok (a sziluettábrák is),
#     - a szöveggel egyező szóhasználat (reziduum, anyagi boldogulás,
#       családi ház, napszakos alakulás),
#     - technikai részletek (AIC, sorszámok) nélkül,
#     - 300 dpi-s PNG-k.
#   A fájlnevek ugyanazok (K01_..., G01_...), hogy a konzulens választása
#   megfeleltethető legyen. Kimenet: "abrak_dolgozat" mappa, benne
#   abrak_dolgozat_osszes.pdf és abracimek_dolgozat.csv (javasolt
#   ábracímek a Wordbe).
#   Semmit nem ír felül. Csillag nincs benne.
#
# Futtatás a mappából:
#   source("abrak_dolgozat_750.R", encoding = "UTF-8", echo = FALSE)
# =====================================================================

options(OutDec = ",")
library(dplyr)
library(mgcv)
library(cluster)

hid  <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szor <- function(a, b) a / (1 / b)
szinek <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a")

dir.create("abrak_dolgozat", showWarnings = FALSE)
lista_730 <- data.frame(sorszam = character(0), fajl = character(0), cim = character(0))

# Közös PDF (ékezetek miatt cairo, ha van)
if (capabilities("cairo")) {
  grDevices::cairo_pdf("abrak_dolgozat/abrak_dolgozat_osszes.pdf", width = 10, height = 7, onefile = TRUE)
} else {
  grDevices::pdf("abrak_dolgozat/abrak_dolgozat_osszes.pdf", width = 10, height = 7, encoding = "ISOLatin2")
}
pdf_eszkoz <- dev.cur()

abra <- function(sorszam, fajlnev, cim, rajz, w = 10, h = 7) {
  fut <- function() { par(mfrow = c(1, 1), oma = c(0, 0, 0, 0), mar = c(5, 4, 1.5, 2)); tryCatch(rajz(), error = function(e) {
    plot.new(); title(paste(sorszam, cim))
    text(0.5, 0.5, paste("Hiba:", conditionMessage(e)), col = "red")
    cat("  HIBA a(z)", sorszam, "ábránál:", conditionMessage(e), "\n")
  }) }
  png(file.path("abrak_dolgozat", paste0(sorszam, "_", fajlnev, ".png")),
      width = w, height = h, units = "in", res = 300)
  fut(); dev.off()
  dev.set(pdf_eszkoz); fut()
  lista_730[nrow(lista_730) + 1, ] <<- c(sorszam, paste0(sorszam, "_", fajlnev, ".png"), cim)
  cat("Kész:", sorszam, cim, "\n")
}

# A dolgozatban az ábracím a Wordbe kerül, ezért a képre nem írunk címet
cimsor <- function(...) invisible(NULL)
kihagy <- function(...) invisible(NULL)
tizedes <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",")


# =====================================================================
# Adatok betöltése
# =====================================================================

r570 <- readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")
mA <- r570$modellek$A; mB <- r570$modellek$C3; Z570 <- r570$Z
klA <- cutree(mA$ward, k = 4); klB <- cutree(mB$ward, k = 3)
r647 <- readRDS("IDEAL_forditott_anyagi_survey_647.rds")
klC <- cutree(r647$hierarchia, k = 4)
cat("Klaszterméretek – A:", table(klA), "| B:", table(klB), "| C:", table(klC), "\n")
cat("(Szövegben: A 12/29/93/11, B 14/41/90, C 49/47/21/55)\n")

belteri <- readRDS("belteri_profil_568.rds") |> mutate(homeid = hid(homeid))
index_720 <- readRDS("IDEAL_additiv_index_720.rds")$indexek
minta_148 <- unique(hid(readRDS("IDEAL_kiegeszito_metaadatok_700.rds")$minta_gamm148))

valtozo_nev <- c(
  atlag_W = "Átlagos villamos teljesítmény", hetkoznapi_alap_W = "Hétköznapi alapfogyasztás",
  cv_W = "Villany relatív ingadozása", esti_reggeli_kulonbseg = "Esti–reggeli eltérés",
  hetvegi_kulonbseg_arany = "Hétvégi villanyeltérés", napszakos_eltolodas = "Napszakos eltolódás",
  gaz_5C_kWh = "Gáz 5 °C-on", gaz_hofok_erzekenyseg = "Gáz hőmérséklet-érzékenység",
  gaz_hetvegi_kulonbseg_arany = "Hétvégi gázeltérés",
  belteri_hom_C = "Beltéri hőmérséklet", belteri_para_pct = "Beltéri páratartalom")
cimke <- function(v) ifelse(v %in% names(valtozo_nev), valtozo_nev[v], v)


# =====================================================================
# K. KLASZTERELEMZÉS
# =====================================================================

abra("K01", "sziluett_k_szerint", "Átlagos sziluettérték a klaszterszám szerint", function() {
  k <- 2:6
  s <- function(m, tav) sapply(k, function(kk) mean(silhouette(cutree(m, kk), tav)[, "sil_width"]))
  sA <- s(mA$ward, mA$tav); sB <- s(mB$ward, mB$tav); sC <- s(r647$hierarchia, r647$tavolsag)
  par(mar = c(5, 5, 1.5, 2))
  plot(k, sA, type = "b", pch = 19, col = szinek[1], ylim = c(0, max(c(sA, sB, sC)) + 0.05),
       xlab = "Klaszterek száma", ylab = "Átlagos sziluettérték", las = 1, lwd = 2)
  lines(k, sB, type = "b", pch = 17, col = szinek[2], lwd = 2)
  lines(k, sC, type = "b", pch = 15, col = szinek[3], lwd = 2)
  points(c(4, 3, 4), c(sA[3], sB[2], sC[3]), cex = 2.5, col = szinek[1:3])
  legend("topright", c("A modell (fogyasztás)", "B modell (+ beltéri)", "C modell (indexek)"),
         col = szinek[1:3], pch = c(19, 17, 15), lwd = 2, bty = "n")
  cimsor("K01", "Átlagos sziluettérték a klaszterszám szerint", "A bekarikázott pont a választott megoldás")
})

sziluett_abra <- function(sorszam, nev, cim, kl, tav, elotag) {
  abra(sorszam, nev, cim, function() {
    s <- silhouette(kl, tav)
    d <- data.frame(kl = s[, "cluster"], sw = s[, "sil_width"])
    d <- d[order(d$kl, -d$sw), ]
    y <- numeric(nrow(d)); pos <- 0
    for (i in seq_len(nrow(d))) {
      if (i > 1 && d$kl[i] != d$kl[i - 1]) pos <- pos + 3
      pos <- pos + 1; y[i] <- pos
    }
    y <- max(y) + 1 - y
    par(mar = c(5, 4, 1, 10))
    plot(NA, xlim = c(min(0, min(d$sw)), 1), ylim = c(0, max(y) + 1), yaxt = "n",
         xlab = "Sziluettérték", ylab = "", las = 1, bty = "n")
    rect(pmin(0, d$sw), y - 0.5, pmax(0, d$sw), y + 0.5, col = szinek[d$kl], border = NA)
    abline(v = 0, col = "grey40")
    abline(v = mean(d$sw), lty = 2, col = "grey50")
    for (kk in sort(unique(d$kl))) {
      yy <- mean(y[d$kl == kk])
      axis(2, at = yy, labels = paste0(elotag, kk), las = 1, tick = FALSE)
      mtext(paste0("n = ", sum(d$kl == kk), ", átlag ", tizedes(mean(d$sw[d$kl == kk]))),
            side = 4, at = yy, las = 1, line = 0.5, cex = 0.85)
    }
  }, h = 8)
}
sziluett_abra("K02", "sziluett_A", "Sziluettábra, A modell (4 klaszter)", klA, mA$tav, "A")
sziluett_abra("K03", "sziluett_B", "Sziluettábra, B modell (3 klaszter)", klB, mB$tav, "B")
sziluett_abra("K04", "sziluett_C", "Sziluettábra, C modell (4 klaszter)", klC, r647$tavolsag, "C")

dendro_abra <- function(sorszam, nev, cim, hc, k) {
  abra(sorszam, nev, cim, function() {
    par(mar = c(2, 5, 1.5, 2))
    plot(hc, labels = FALSE, hang = -1, main = "", xlab = "", sub = "", ylab = "Összevonási magasság", las = 1)
    rect.hclust(hc, k = k, border = szinek[1:k])
    cimsor(sorszam, cim, "Ward-módszer, euklideszi távolság; a keretek a választott felosztást jelölik")
  })
}
dendro_abra("K05", "dendrogram_A", "Dendrogram, A modell", mA$ward, 4)
dendro_abra("K06", "dendrogram_B", "Dendrogram, B modell", mB$ward, 3)

profil_abra <- function(sorszam, nev, cim, kl, valtozok, elotag) {
  abra(sorszam, nev, cim, function() {
    Zs <- Z570[names(kl), valtozok, drop = FALSE]
    M <- sapply(valtozok, function(v) tapply(Zs[, v], kl, median))
    rownames(M) <- paste0(elotag, sort(unique(kl)))
    hatar <- max(abs(M)); szin <- hcl.colors(21, "Blue-Red 3")
    par(mar = c(13, 6, 1.5, 6))
    image(seq_len(ncol(M)), seq_len(nrow(M)), t(M), col = szin, zlim = c(-hatar, hatar),
          axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq_len(ncol(M)), labels = cimke(colnames(M)), las = 2, cex.axis = 0.85)
    axis(2, at = seq_len(nrow(M)), labels = rownames(M), las = 1)
    text(rep(seq_len(ncol(M)), each = nrow(M)), rep(seq_len(nrow(M)), ncol(M)),
         tizedes(M, 1), cex = 0.85)
    cimsor(sorszam, cim, "Standardizált változók mediánja (0 = mintaátlag; piros = magasabb, kék = alacsonyabb)")
  })
}
fogy_valt <- setdiff(colnames(Z570), c("belteri_hom_C", "belteri_para_pct"))
profil_abra("K07", "profil_A", "Klaszterprofilok, A modell", klA, fogy_valt, "A")
profil_abra("K08", "profil_B", "Klaszterprofilok, B modell", klB, colnames(Z570), "B")

abra("K09", "belteri_A", "Beltéri hőmérséklet az A modell klasztereiben", function() {
  d <- data.frame(homeid = hid(names(klA)), A = factor(paste0("A", klA))) |>
    left_join(belteri, by = "homeid")
  par(mfrow = c(1, 2), mar = c(5, 5, 3, 1))
  boxplot(belteri_hom_C ~ A, data = d, col = adjustcolor(szinek, 0.4), las = 1,
          xlab = "", ylab = "Téli nappali átlaghőmérséklet (°C)")
  stripchart(belteri_hom_C ~ A, data = d, vertical = TRUE, method = "jitter", add = TRUE,
             pch = 16, cex = 0.6, col = "grey30")
  abline(h = 18, lty = 2, col = "red")
  boxplot(hideg_18_pct ~ A, data = d, col = adjustcolor(szinek, 0.4), las = 1,
          xlab = "", ylab = "18 °C alatti órák aránya (%)")
  stripchart(hideg_18_pct ~ A, data = d, vertical = TRUE, method = "jitter", add = TRUE,
             pch = 16, cex = 0.6, col = "grey30")
  kihagy("K09. Beltéri hőmérséklet az A modell klasztereiben", side = 3, outer = TRUE, line = -1.5,
        adj = 0.02, font = 2, cex = 1.15)
  kihagy("Külső ellenőrzés: a beltéri hőmérséklet nem vett részt az A modell klaszterezésében",
        side = 3, outer = TRUE, line = -2.8, adj = 0.02, cex = 0.85, col = "grey30")
})

pca_abra <- function(sorszam, nev, cim, kl, valtozok, elotag) {
  abra(sorszam, nev, cim, function() {
    pc <- prcomp(Z570[names(kl), valtozok])
    ar <- round(summary(pc)$importance[2, 1:2] / 0.01, 1)
    par(mar = c(5, 5, 1.5, 2))
    plot(pc$x[, 1:2], col = szinek[kl], pch = 16, las = 1,
         xlab = paste0("1. főkomponens (", tizedes(ar[1], 1), "%)"), ylab = paste0("2. főkomponens (", tizedes(ar[2], 1), "%)"))
    legend("topright", paste0(elotag, sort(unique(kl)), " (n = ", table(kl), ")"),
           col = szinek[sort(unique(kl))], pch = 16, bty = "n")
    cimsor(sorszam, cim, "A háztartások helyzete a klaszterező változók első két főkomponense szerint")
  })
}
pca_abra("K10", "pca_A", "A klaszterek a főkomponensek terében, A modell", klA, fogy_valt, "A")
pca_abra("K11", "pca_B", "A klaszterek a főkomponensek terében, B modell", klB, colnames(Z570), "B")

abra("K12", "C_indexek", "A C modell klaszterei az indexek szerint", function() {
  d <- r647$adat; d$C <- klC[as.character(d$homeid)]
  set.seed(730)
  par(mar = c(5, 5, 1.5, 2))
  plot(jitter(d$anyagi_index, 0.6), jitter(d$energia_index, 0.6), col = szinek[d$C], pch = 16, las = 1,
       xlab = "Anyagi index", ylab = "Energiaindex", xlim = c(0, 1), ylim = c(0, 1))
  legend("topright", paste0("C", 1:4, " (n = ", table(d$C), ")"), col = szinek, pch = 16, bty = "n")
  cimsor("K12", "A C modell klaszterei az indexek szerint", "Pontok enyhén szórva, mert sok az azonos érték")
})


# =====================================================================
# I. INDEXEK
# =====================================================================

abra("I01", "pontozas", "Az indexek komponenseinek pontozása", function() {
  par(mfrow = c(1, 2), mar = c(6, 5, 3, 1))
  k <- 1:5
  plot(k, ((k - 1) / 4)^3, type = "b", pch = 19, lwd = 2, col = szinek[1], ylim = c(0, 1), las = 1,
       xaxt = "n", xlab = "", ylab = "Pontszám")
  lines(k, (k - 1) / 4, type = "b", pch = 1, lty = 2, col = "grey40")
  axis(1, at = k, labels = c("Kényelmesen", "Jól", "Épphogy", "Elég nehezen", "Nagyon nehezen"),
       las = 2, cex.axis = 0.8)
  title("Anyagi boldogulás (5 kategória)", cex.main = 0.95)
  legend("topleft", c("Eredeti (köbös)", "Additív (lineáris)"), lty = c(1, 2), pch = c(19, 1),
         col = c(szinek[1], "grey40"), bty = "n")
  e <- 1:7
  plot(e, c(0, 0, 0, 0, 0.2, 0.55, 1), type = "b", pch = 19, lwd = 2, col = szinek[2], ylim = c(0, 1),
       las = 1, xlab = "Válasz (1 = legkedvezőbb, 7 = legkedvezőtlenebb)", ylab = "Pontszám")
  lines(e, (e - 1) / 6, type = "b", pch = 1, lty = 2, col = "grey40")
  title("Energiaállítások (7 fokú skála)", cex.main = 0.95)
  kihagy("I01. Az indexek komponenseinek pontozása", side = 3, outer = TRUE, line = -1.5,
        adj = 0.02, font = 2, cex = 1.15)
})

abra("I02", "index_eloszlas", "Az anyagi és az energiaindex eloszlása", function() {
  d <- index_720 |> filter(homeid %in% minta_148)
  par(mfrow = c(1, 2), mar = c(5, 5, 3, 1))
  hist(d$anyagi_eredeti, breaks = seq(0, 1, 0.05), col = adjustcolor(szinek[1], 0.6), border = "white",
       main = "", xlab = "Anyagi index", ylab = "Háztartások száma", las = 1)
  hist(d$energia_eredeti, breaks = seq(0, 1, 0.05), col = adjustcolor(szinek[2], 0.6), border = "white",
       main = "", xlab = "Energiaindex", ylab = "Háztartások száma", las = 1)
  kihagy("I02. Az anyagi és az energiaindex eloszlása (GAMM-minta, 148 háztartás)", side = 3,
        outer = TRUE, line = -1.5, adj = 0.02, font = 2, cex = 1.15)
  kihagy(paste0("Az energiaindex nulla a háztartások ",
               round(mean(d$energia_eredeti == 0, na.rm = TRUE) / 0.01), "%-ánál"),
        side = 3, outer = TRUE, line = -2.8, adj = 0.02, cex = 0.85, col = "grey30")
})

abra("I03", "index_kapcsolat", "Az anyagi és az energiaindex kapcsolata", function() {
  d <- index_720 |> filter(!is.na(anyagi_eredeti), !is.na(energia_eredeti))
  r <- cor(d$anyagi_eredeti, d$energia_eredeti, method = "spearman")
  set.seed(730)
  par(mar = c(5, 5, 1.5, 2))
  plot(jitter(d$anyagi_eredeti, 0.6), jitter(d$energia_eredeti, 0.6), pch = 16,
       col = adjustcolor("grey20", 0.5), las = 1, xlim = c(0, 1), ylim = c(0, 1),
       xlab = "Anyagi index", ylab = "Energiaindex")
  cimsor("I03", "Az anyagi és az energiaindex kapcsolata",
         paste0("Minden háztartás, ahol mindkét index van (n = ", nrow(d), "), Spearman-féle ρ = ", round(r, 2)))
})

abra("I04", "eredeti_vs_additiv", "Eredeti és egyszerű additív index", function() {
  d <- index_720 |> filter(homeid %in% minta_148)
  par(mfrow = c(1, 2), mar = c(5, 5, 3, 1))
  for (v in c("anyagi", "energia")) {
    x <- d[[paste0(v, "_eredeti")]]; y <- d[[paste0(v, "_additiv")]]
    plot(x, y, pch = 16, col = adjustcolor(szinek[ifelse(v == "anyagi", 1, 2)], 0.6), las = 1,
         xlim = c(0, 1), ylim = c(0, 1), xlab = "Eredeti index", ylab = "Additív index")
    title(paste0(ifelse(v == "anyagi", "Anyagi index", "Energiaindex"), ", r = ",
                 tizedes(cor(x, y, use = "complete.obs"))), cex.main = 0.95)
  }
  kihagy("I04. Eredeti és egyszerű additív index (GAMM-minta)", side = 3, outer = TRUE, line = -1.5,
        adj = 0.02, font = 2, cex = 1.15)
})

abra("I05", "komponensek", "Az indexek komponenseinek válaszeloszlása", function() {
  d <- index_720
  par(mfrow = c(2, 3), mar = c(4, 4, 3, 1), oma = c(0, 0, 0, 0))
  barplot(table(factor(d$jovedelem_sorrend, 1:15)), col = szinek[1], border = NA, las = 1,
          main = "Jövedelmi sáv (1 = legalacsonyabb)", cex.main = 0.9)
  barplot(table(factor(d$penzugyi_sorrend, 1:5)), col = szinek[1], border = NA, las = 1,
          names.arg = c("Kényelm.", "Jól", "Épphogy", "Elég neh.", "Nagyon neh."), cex.names = 0.75,
          main = "Anyagi boldogulás", cex.main = 0.9)
  plot.new()
  allit <- c(affordable_energy_4b_end = "Számlák megfizethetők (fordítva)",
             comfortable_temp_1e_end = "Kényelmes hőmérséklet (fordítva)",
             extra_clothes_need_2g_end = "Plusz ruha kell")
  for (v in names(allit)) {
    barplot(table(factor(d[[v]], 1:7)), col = c(rep("grey70", 4), rep(szinek[2], 3)), border = NA,
            las = 1, main = allit[[v]], cex.main = 0.9, xlab = "1 = legkedvezőbb, 7 = legkedvezőtlenebb")
  }
  kihagy("I05. Az indexek komponenseinek válaszeloszlása (255 háztartás, ahol van válasz)",
        side = 3, outer = TRUE, line = 0.8, adj = 0.02, font = 2, cex = 1.1)
})


# =====================================================================
# G. GAMM (végleges, 716-os modell)
# =====================================================================

r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
m716 <- r716$modell; m_oras <- r716$oras

# Alapadat az előrejelzésekhez: a modellkeret, ha a modell tárolja,
# különben a 710. lépés adatai (újraépítve, mint a 720. lépésben)
r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
if (!exists("gamm_710")) {
  gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
    mutate(het_napja = as.integer(format(datum_671, "%u")),
           hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"), levels = c("hetkoznap", "hetvege")),
           hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))
  kulteri_710 <- r656$idojaras |>
    arrange(location, datetime) |> group_by(location) |>
    mutate(kulteri_gord24_C = as.numeric(stats::filter(outdoor_temp_C, rep(1 / 24, 24), sides = 1))) |>
    ungroup() |> select(location, datetime, kulteri_gord24_C)
  gamm_710 <- gamm_672 |>
    select(-any_of(c("location", "location.x", "location.y"))) |>
    mutate(homeid_chr = hid(homeid)) |>
    left_join(r656$haztartas_terulet |> transmute(homeid_chr = hid(homeid), location = as.character(location)) |>
                distinct(), by = "homeid_chr") |>
    left_join(kulteri_710 |> mutate(location = as.character(location)), by = c("location", "datetime")) |>
    mutate(homeid = droplevels(factor(homeid)), gord24_center = kulteri_gord24_C - 5,
           haz_gord24 = if_else(epulettipus == "house_or_bungalow", gord24_center, 0)) |>
    arrange(homeid, datetime)
  rm(gamm_672, kulteri_710)
}
modell_valtozok <- intersect(all.vars(formula(m716)), names(gamm_710))
alap_sor <- gamm_710[which(complete.cases(gamm_710[, modell_valtozok]))[1], ]

# Napi kültéri átlagok a fűtési szezonban, térségenként
napi_kulteri <- r656$idojaras |>
  filter(datetime >= as.POSIXct("2017-11-01", tz = "UTC"), datetime < as.POSIXct("2018-04-01", tz = "UTC")) |>
  mutate(datum = as.Date(datetime)) |>
  group_by(location, datum) |>
  summarise(napi_C = mean(outdoor_temp_C), .groups = "drop")
hideg_napok <- napi_kulteri |> filter(napi_C < -2)
cat("\n--- −2 °C ALATTI NAPI ÁTLAGÚ NAPOK (térségenként) ---\n")
print(as.data.frame(hideg_napok |> count(location, name = "napok")), row.names = FALSE)
cat("Dátumok (bármely térségben):\n")
print(sort(unique(hideg_napok$datum)))
cat("Havonta (különböző napok):\n")
print(table(format(sort(unique(hideg_napok$datum)), "%Y-%m")))

# Simító hatása egy referenciaértékhez képest, 95%-os sávval
hatasgorbe <- function(m, valtozo, racs, ref = 5) {
  nd <- alap_sor[rep(1, length(racs) + 1), ]; nd[[valtozo]] <- c(racs, ref)
  X <- predict(m, nd, type = "lpmatrix")
  oszl <- grep(paste0("^s\\(", valtozo, "\\)"), colnames(X))
  n <- length(racs)
  D <- sweep(X[seq_len(n), oszl, drop = FALSE], 2, X[n + 1, oszl])
  b <- coef(m)[oszl]; V <- vcov(m)[oszl, oszl]
  becsles <- drop(tcrossprod(D, matrix(b, nrow = 1)))
  se <- sqrt(rowSums(szor(tcrossprod(D, V), D)))
  data.frame(x = racs, becsles = becsles, also = becsles - szor(1.96, se), felso = becsles + szor(1.96, se))
}
savos_gorbe <- function(g, szin, ...) {
  polygon(c(g$x, rev(g$x)), c(g$also, rev(g$felso)), col = adjustcolor(szin, 0.2), border = NA)
  lines(g$x, g$becsles, col = szin, lwd = 2.5, ...)
}

racs_k <- seq(floor(min(gamm_710$kulteri_gord24_C, na.rm = TRUE)), ceiling(max(gamm_710$kulteri_gord24_C, na.rm = TRUE)), by = 0.25)

abra("G01", "kulteri_hatas", "A kültéri hőmérséklet hatása a beltéri hőmérsékletre", function() {
  g <- hatasgorbe(m716, "kulteri_gord24_C", racs_k)
  par(mar = c(5, 5, 1.5, 2))
  plot(NA, xlim = range(racs_k), ylim = c(-2, 1.5), las = 1,
       xlab = "Kültéri hőmérséklet, 24 órás gördülő átlag (°C)",
       ylab = "Eltérés az 5 °C-os értékhez képest (°C)")
  abline(h = 0, col = "grey60"); abline(v = 5, lty = 3, col = "grey60")
  savos_gorbe(g, szinek[1])
  rug(napi_kulteri$napi_C, col = adjustcolor("grey20", 0.4))
  cimsor("G01", "A kültéri hőmérséklet hatása a beltéri hőmérsékletre",
         paste0("Végleges modell, 95%-os sáv; alul a napi kültéri átlagok; −2 °C alatti napok: ",
                length(unique(hideg_napok$datum))))
})

abra("G02", "kulteri_oras_vs_gord", "Órás és 24 órás gördülő átlagú kültéri hőmérséklet", function() {
  g24 <- hatasgorbe(m716, "kulteri_gord24_C", racs_k)
  racs_o <- seq(floor(min(gamm_710$outdoor_temp_C, na.rm = TRUE)), ceiling(max(gamm_710$outdoor_temp_C, na.rm = TRUE)), by = 0.25)
  go <- hatasgorbe(m_oras, "outdoor_temp_C", racs_o)
  par(mar = c(5, 5, 1.5, 2))
  plot(NA, xlim = range(c(racs_k, racs_o)), ylim = c(-2, 1.5), las = 1,
       xlab = "Kültéri hőmérséklet (°C)", ylab = "Eltérés az 5 °C-os értékhez képest (°C)")
  abline(h = 0, col = "grey60"); abline(v = 5, lty = 3, col = "grey60")
  savos_gorbe(go, szinek[2], lty = 2); savos_gorbe(g24, szinek[1])
  legend("topleft", c("24 órás gördülő átlag", "Órás érték"),
         col = szinek[1:2], lty = c(1, 2), lwd = 2.5, bty = "n")
  cimsor("G02", "Órás és 24 órás gördülő átlagú kültéri hőmérséklet", "Azonos szerkezetű modellek, 95%-os sávval")
})

abra("G03", "napi_gorbe", "Napi hőmérsékleti görbe hétköznap és hétvégén", function() {
  nd <- alap_sor[rep(1, 48), ]
  nd$ora <- rep(0:23, 2)
  nd$hetvege <- factor(rep(c("hetkoznap", "hetvege"), each = 24), levels = levels(gamm_710$hetvege))
  nd$hetvege_rend <- ordered(as.character(nd$hetvege), levels = levels(gamm_710$hetvege_rend))
  tm <- predict(m716, nd, type = "terms")
  oszl <- grep("^s\\(ora\\)", colnames(tm))
  y <- rowSums(tm[, oszl, drop = FALSE]) + (if ("hetvege" %in% colnames(tm)) tm[, "hetvege"] else 0)
  y <- y - mean(y[1:24])
  par(mar = c(5, 5, 1.5, 2))
  plot(0:23, y[1:24], type = "l", lwd = 2.5, col = szinek[1], las = 1, xaxt = "n",
       ylim = range(y) + c(-0.1, 0.1), xlab = "Óra (helyi idő)", ylab = "Eltérés a hétköznapi átlagtól (°C)")
  lines(0:23, y[25:48], lwd = 2.5, col = szinek[2], lty = 2)
  axis(1, at = seq(0, 23, 3)); abline(h = 0, col = "grey70")
  legend("topleft", c("Hétköznap", "Hétvége"), col = szinek[1:2], lty = c(1, 2), lwd = 2.5, bty = "n")
  cimsor("G03", "Napi hőmérsékleti görbe hétköznap és hétvégén",
         "Az átlagos napi ritmus a végleges modellből (a szezonális változás nélkül)")
})

abra("G04", "szezon", "A beltéri hőmérséklet szezonális menete", function() {
  i <- which(sapply(m716$smooth, function(s) s$label) == "s(nap_szezon)")
  par(mar = c(5, 5, 1.5, 2))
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
  par(mfrow = c(1, 2), mar = c(5, 7, 3, 1))
  plot(r1$rho, r1$fREML, type = "b", pch = 19, las = 1, xlab = "ρ", ylab = "")
  title(ylab = "fREML-pontszám", line = 5.5)
  title("Első rács (0,50–0,95)", cex.main = 0.95)
  plot(r2$rho, r2$fREML, type = "b", pch = 19, las = 1, xlab = "ρ", ylab = "")
  title(ylab = "fREML-pontszám", line = 5.5)
  abline(v = r716$rho, lty = 2, col = "red")
  title("Kiterjesztett rács, végleges képlet", cex.main = 0.95)
  kihagy("G05. Az AR(1) paraméter (ρ) kiválasztása (kisebb pontszám = jobb)", side = 3, outer = TRUE,
        line = -1.5, adj = 0.02, font = 2, cex = 1.15)
})

abra("G06", "rogzitett_hatasok", "A rögzített hatások becslése", function() {
  p <- summary(m716)$p.table
  nevek <- c(epites_kat1919_1944 = "Épült 1919–1944", epites_kat1945_1980 = "Épült 1945–1980",
             epites_kat1981_utan = "Épült 1981 után", epulettipushouse_or_bungalow = "Családi ház (a lakáshoz képest)",
             letszam_center = "Háztartáslétszám (fő)", hetvegehetvege = "Hétvége",
             anyagi_center = "Anyagi index", energia_center = "Energiaindex")
  nevek <- nevek[names(nevek) %in% rownames(p)]
  b <- p[names(nevek), 1]; se <- p[names(nevek), 2]
  lo <- b - szor(1.96, se); hi <- b + szor(1.96, se); y <- rev(seq_along(b))
  par(mar = c(5, 16, 1.5, 2))
  plot(b, y, xlim = range(c(lo, hi, 0)), pch = 19, yaxt = "n", ylab = "", las = 1,
       xlab = "Becsült hatás a beltéri hőmérsékletre (°C), 95%-os intervallum")
  segments(lo, y, hi, y, lwd = 2); abline(v = 0, lty = 2, col = "grey50")
  axis(2, at = y, labels = nevek, las = 1)
  cimsor("G06", "A rögzített hatások becslése",
         "Viszonyítás: 1919 előtt épült lakás, hétköznap, átlagos indexek, 5 °C-os kültéri átlag")
})

abra("G07", "interakciok", "Mennyiben tér el a kültéri hőmérséklet hatása", function() {
  p <- summary(m716)$p.table
  nevek <- c(haz_gord24 = "Családi ház × kültéri hőm.", "anyagi_center:gord24_center" = "Anyagi index × kültéri hőm.",
             "energia_center:gord24_center" = "Energiaindex × kültéri hőm.")
  nevek <- nevek[names(nevek) %in% rownames(p)]
  b <- p[names(nevek), 1]; se <- p[names(nevek), 2]; pv <- p[names(nevek), 4]
  lo <- b - szor(1.96, se); hi <- b + szor(1.96, se); y <- rev(seq_along(b))
  par(mar = c(5, 14, 1.5, 6))
  plot(b, y, xlim = range(c(lo, hi, 0)), pch = 19, yaxt = "n", ylab = "", las = 1,
       xlab = "A kültéri meredekség eltérése (°C / °C), 95%-os intervallum")
  segments(lo, y, hi, y, lwd = 2); abline(v = 0, lty = 2, col = "grey50")
  axis(2, at = y, labels = nevek, las = 1)
  axis(4, at = y, labels = paste0("p = ", formatC(pv, digits = 2, format = "fg", decimal.mark = ",")), las = 1, tick = FALSE)
  cimsor("G07", "Mennyiben tér el a kültéri hőmérséklet hatása", "Interakciók a végleges modellben")
})

abra("G08", "haztartasi_meredeksegek", "Háztartásonkénti kültéri érzékenység", function() {
  i <- which(sapply(m716$smooth, function(s) grepl("homeid", s$label) && grepl("gord24_center", s$label)))
  re <- coef(m716)[m716$smooth[[i[1]]]$first.para:m716$smooth[[i[1]]]$last.para]
  szintek <- levels(gamm_710$homeid)
  tip <- gamm_710 |> distinct(homeid, epulettipus)
  haz <- tip$epulettipus[match(szintek, as.character(tip$homeid))] == "house_or_bungalow"
  meredek <- re + ifelse(haz, coef(m716)["haz_gord24"], 0)
  par(mar = c(5, 5, 1.5, 2))
  boxplot(meredek ~ factor(ifelse(haz, "Családi ház", "Lakás")), col = adjustcolor(szinek[1:2], 0.4), las = 1,
          xlab = "", ylab = "Eltérés a közös kültéri hatástól (°C / °C)")
  stripchart(meredek ~ factor(ifelse(haz, "Családi ház", "Lakás")), vertical = TRUE, method = "jitter",
             add = TRUE, pch = 16, cex = 0.6, col = "grey30")
  abline(h = 0, lty = 2, col = "grey50")
  cimsor("G08", "Háztartásonkénti kültéri érzékenység",
         "Véletlen meredekség + a ház × kültéri tag; 0 = a közös görbe szerinti reakció")
})

abra("G09", "haztartasi_napi_gorbek", "Háztartásonkénti napi görbék", function() {
  i <- which(sapply(m716$smooth, function(s) inherits(s, "fs.interaction") || grepl("^s\\(ora,homeid\\)", s$label)))
  par(mar = c(5, 5, 1.5, 2))
  plot(m716, select = i[1], rug = FALSE, las = 1, xlab = "Óra (helyi idő)", ylab = "Hatás (°C)", main = "")
  cimsor("G09", "Háztartásonkénti napi görbék", "Minden vonal egy háztartás saját napi ritmusa (a szintjével együtt)")
})

abra("G10", "autokorrelacio", "A maradéktagok autokorrelációja", function() {
  r_std <- as.numeric(m716$std.rsd); r_nyers <- as.numeric(residuals(m716))
  kor_lag <- function(r, k) {
    i <- seq.int(k + 1L, nrow(gamm_710)); j <- i - k
    ok <- as.character(gamm_710$homeid[i]) == as.character(gamm_710$homeid[j]) &
      abs(as.numeric(gamm_710$datetime[i]) - as.numeric(gamm_710$datetime[j]) - szor(k, 3600)) < 1
    cor(r[i[ok]], r[j[ok]], use = "complete.obs")
  }
  k <- 1:48
  a_std <- sapply(k, function(x) kor_lag(r_std, x)); a_nyers <- sapply(k, function(x) kor_lag(r_nyers, x))
  par(mar = c(5, 5, 1.5, 2))
  plot(k, a_nyers, type = "h", lwd = 3, col = "grey70", ylim = c(min(0, a_std), 1), las = 1,
       xlab = "Késleltetés (óra)", ylab = "Korreláció")
  lines(k, a_std, type = "h", lwd = 3, col = szinek[1])
  abline(h = 0); abline(v = 24, lty = 3, col = "grey50")
  legend("topright", c("Nyers reziduum", "AR(1)-gyel szűrt reziduum"), col = c("grey70", szinek[1]), lwd = 3, bty = "n")
  cimsor("G10", "A maradéktagok autokorrelációja",
         paste0("Végleges modell; szűrt maradék 1 óránál ", round(a_std[1], 2), ", 24 óránál ", round(a_std[24], 2)))
})

abra("G11", "minta_148_vs_215", "A kültéri hatás a 148 és a 215 háztartásos modellben", function() {
  m215 <- readRDS("IDEAL_GAMM_215_vegleges_716.rds")$modell
  g148 <- hatasgorbe(m716, "kulteri_gord24_C", racs_k)
  alap_mentes <- alap_sor
  alap_sor <<- if (!is.null(m215$model)) m215$model[1, ] else alap_sor
  g215 <- tryCatch(hatasgorbe(m215, "kulteri_gord24_C", racs_k), finally = alap_sor <<- alap_mentes)
  par(mar = c(5, 5, 1.5, 2))
  plot(NA, xlim = range(racs_k), ylim = c(-2, 1.5), las = 1,
       xlab = "Kültéri hőmérséklet, 24 órás gördülő átlag (°C)", ylab = "Eltérés az 5 °C-os értékhez képest (°C)")
  abline(h = 0, col = "grey60"); abline(v = 5, lty = 3, col = "grey60")
  savos_gorbe(g215, szinek[3], lty = 2); savos_gorbe(g148, szinek[1])
  legend("topleft", c("148 háztartás, indexekkel", "215 háztartás, indexek nélkül"),
         col = szinek[c(1, 3)], lty = c(1, 2), lwd = 2.5, bty = "n")
  cimsor("G11", "A kültéri hatás a 148 és a 215 háztartásos modellben", "95%-os sávval")
})


# =====================================================================
# Lezárás
# =====================================================================

dev.off(pdf_eszkoz)
abracim <- c(
  K01 = "Az átlagos sziluettérték a klaszterek száma szerint a három modellben (a bekarikázott pont a választott megoldás)",
  K02 = "Az A modell sziluettábrája négy klaszterrel (a szaggatott vonal a teljes minta átlagos sziluettértéke)",
  K03 = "A B modell sziluettábrája három klaszterrel (a szaggatott vonal a teljes minta átlagos sziluettértéke)",
  K04 = "A C modell sziluettábrája négy klaszterrel (a szaggatott vonal a teljes minta átlagos sziluettértéke)",
  K05 = "Az A modell dendrogramja (Ward-módszer, euklideszi távolság, a keretek a négy klasztert jelölik)",
  K06 = "A B modell dendrogramja (Ward-módszer, euklideszi távolság, a keretek a három klasztert jelölik)",
  K07 = "Az A modell klasztereinek jellemzői a klaszterező változók standardizált mediánja szerint (0 = mintaátlag, piros = átlag feletti, kék = átlag alatti)",
  K08 = "A B modell klasztereinek jellemzői a klaszterező változók standardizált mediánja szerint (0 = mintaátlag, piros = átlag feletti, kék = átlag alatti)",
  K09 = "A téli nappali átlaghőmérséklet és a 18 °C alatti órák aránya az A modell klasztereiben (a beltéri hőmérséklet nem volt klaszterező változó, a piros vonal 18 °C)",
  K10 = "Az A modell klaszterei a klaszterező változók első két főkomponense szerint",
  K11 = "A B modell klaszterei a klaszterező változók első két főkomponense szerint",
  K12 = "A C modell klaszterei az anyagi index és az energiaindex szerint (a pontok enyhén szórva, mert sok az azonos érték)",
  I01 = "Az indexek komponenseinek pontozása az eredeti és az egyszerű additív változatban",
  I02 = "Az anyagi index és az energiaindex eloszlása a GAMM-mintában (148 háztartás)",
  I03 = "Az anyagi index és az energiaindex kapcsolata (172 háztartás, Spearman-féle ρ = 0,04)",
  I04 = "Az eredeti és az egyszerű additív indexek kapcsolata a GAMM-mintában",
  I05 = "Az indexek komponenseinek válaszeloszlása (narancs = a pontszámot adó kedvezőtlen válaszok)",
  G01 = "A kültéri hőmérséklet (24 órás gördülő átlag) becsült hatása a beltéri hőmérsékletre az 5 °C-os értékhez képest, 95%-os konfidenciasávval (alul a napi kültéri átlagok)",
  G02 = "A kültéri hőmérséklet becsült hatása órás értékkel és 24 órás gördülő átlaggal illesztett, egyébként azonos modellben",
  G03 = "A beltéri hőmérséklet átlagos napszakos alakulása hétköznap és hétvégén (eltérés a hétköznapi átlagtól)",
  G04 = "A beltéri hőmérséklet szezonális alakulása a kültéri hőmérséklet hatásán felül, 95%-os konfidenciasávval",
  G05 = "Az AR(1) paraméter (ρ) kiválasztása az fREML-pontszám alapján (kisebb érték jobb illeszkedést jelez)",
  G06 = "A végleges modell rögzített hatásai 95%-os konfidenciaintervallummal (viszonyítás 1919 előtt épült lakás, hétköznap, átlagos indexek, 5 °C-os kültéri átlag)",
  G07 = "A kültéri hőmérséklet hatásának eltérése az épülettípus és az indexek szerint a végleges modellben, 95%-os konfidenciaintervallummal",
  G08 = "A háztartások kültéri érzékenységének eltérése a közös hatástól épülettípus szerint",
  G09 = "A háztartásonkénti napszakos görbék a végleges modellben",
  G10 = "A reziduumok autokorrelációja a végleges modellben a késleltetés függvényében",
  G11 = "A kültéri hőmérséklet becsült hatása a 148 háztartásos (indexekkel) és a 215 háztartásos (indexek nélküli) modellben, 95%-os konfidenciasávval")
lista_730$javasolt_abracim <- unname(abracim[lista_730$sorszam])
lista_730$forras <- "Forrás: saját szerkesztés az IDEAL-adatok alapján"
write.csv2(lista_730[, c("sorszam", "fajl", "javasolt_abracim", "forras")],
           "abrak_dolgozat/abracimek_dolgozat.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\nElkészült ábrák:\n"); print(lista_730, row.names = FALSE)
cat("\nMinden ábra: abrak_dolgozat mappa; összesítve: abrak_dolgozat/abrak_dolgozat_osszes.pdf\n")
cat("A 750. R-lépés befejeződött.\n")
