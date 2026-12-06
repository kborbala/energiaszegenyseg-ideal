# =====================================================================
# 746. R-lépés – A konzulens kérései a konzultáció előtt
#   1. A végleges modell újraillesztése k = 10-es kültéri simítóval;
#      −3, 0 és 10 °C-os becslés 95%-os sávval a k = 30-as mellett,
#      valamint a két görbe egy ábrán
#   2. A reziduumok autokorrelációja 1 és 24 óránál (új modellek)
#   3. A 24 órás gördülő átlag ellenőrzése: visszatekintő ablak-e
#   4. Concurvity a végleges változókkal (egyszerűsített modell:
#      háztartási tagok nélkül, az órák 25%-án), k = 30 és k = 10
#
# A Dokumentumok mappából futtasd (ahol a .rds fájlok vannak).
# Kimenet: IDEAL_konzulensi_keresek_746.rds, kulteri_k10_k30_746.csv,
#          kulteri_k10_k30_746.png
# Az illesztés néhány percig tart. Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

library(dplyr)
library(mgcv)

options(OutDec = ",")
szor <- function(a, b) a / (1 / b)
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
if (!exists("szalak")) szalak <- max(1, parallel::detectCores() - 1)
szinek <- c("#1b9e77", "#d95f02")


# 0. Adatok (a gamm_710 újraépítése, ha nincs a munkamenetben) ----------

r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
if (!exists("gamm_710")) {
  cat("A gamm_710 újraépítése...\n")
  gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
    mutate(het_napja = as.integer(format(datum_671, "%u")),
           hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                            levels = c("hetkoznap", "hetvege")),
           hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))
  kulteri_710 <- r656$idojaras |>
    arrange(location, datetime) |>
    group_by(location) |>
    mutate(kulteri_gord24_C = as.numeric(stats::filter(outdoor_temp_C, rep(1 / 24, 24), sides = 1))) |>
    ungroup() |>
    select(location, datetime, kulteri_gord24_C)
  gamm_710 <- gamm_672 |>
    select(-any_of(c("location", "location.x", "location.y"))) |>
    mutate(homeid_chr = hid(homeid)) |>
    left_join(r656$haztartas_terulet |>
                transmute(homeid_chr = hid(homeid), location = as.character(location)) |>
                distinct(), by = "homeid_chr") |>
    left_join(kulteri_710 |> mutate(location = as.character(location)),
              by = c("location", "datetime")) |>
    mutate(homeid = droplevels(factor(homeid)),
           gord24_center = kulteri_gord24_C - 5,
           haz_gord24 = if_else(epulettipus == "house_or_bungalow", gord24_center, 0)) |>
    arrange(homeid, datetime)
  stopifnot(n_distinct(gamm_710$homeid) == 148, !anyNA(gamm_710$kulteri_gord24_C))
  rm(gamm_672, kulteri_710); gc()
}


# 3. A gördülő átlag ellenőrzése ------------------------------------------
# stats::filter(..., sides = 1): az adott óra és az azt megelőző 23 óra
# átlaga (visszatekintő ablak). Ellenőrzés kézzel három véletlen órán.

cat("\n--- 3. A 24 ÓRÁS GÖRDÜLŐ ÁTLAG ELLENŐRZÉSE ---\n")
set.seed(746)
id <- r656$idojaras |> mutate(location = as.character(location))
for (i in sample(which(!is.na(gamm_710$location)), 3)) {
  sor <- gamm_710[i, ]
  t1 <- sor$datetime
  vissza <- id |> filter(location == sor$location, datetime > t1 - 86400, datetime <= t1)
  kozep  <- id |> filter(location == sor$location, datetime > t1 - 43200, datetime <= t1 + 43200)
  cat(format(t1), sor$location,
      "| modellben:", round(sor$kulteri_gord24_C, 3),
      "| visszatekintő (előző 24 óra):", round(mean(vissza$outdoor_temp_C), 3),
      "| középre igazított:", round(mean(kozep$outdoor_temp_C), 3), "\n")
}


# 1. A végleges modell k = 10-es kültéri simítóval ------------------------

r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
m716 <- r716$modell; rho_716 <- r716$rho; acf_716 <- r716$acf
r716$oras <- NULL; rm(r716); gc()

keplet_szoveg <- paste(deparse(formula(m716), width.cutoff = 500), collapse = " ")
stopifnot(grepl("s(kulteri_gord24_C, k = 30)", keplet_szoveg, fixed = TRUE))
keplet_746 <- as.formula(sub("s(kulteri_gord24_C, k = 30)", "s(kulteri_gord24_C, k = 10)",
                             keplet_szoveg, fixed = TRUE))
cat("\n--- 1. ÚJRAILLESZTÉS k = 10-ZEL, ρ =", rho_716, "---\n"); print(keplet_746)

t0 <- Sys.time()
m746 <- bam(keplet_746, data = gamm_710, family = gaussian(), method = "fREML",
            discrete = TRUE, nthreads = szalak, rho = rho_716,
            AR.start = AR_start_671, knots = list(ora = c(-0.5, 23.5)))
cat("Illesztési idő:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")

# A kültéri simító görbéje és a −3, 0, 10 °C-os eltérés az 5 °C-hoz képest
kulteri_gorbe <- function(m, x) {
  i <- which(vapply(m$smooth, function(s) s$label, character(1)) == "s(kulteri_gord24_C)")
  sm <- m$smooth[[i]]
  X <- PredictMat(sm, data.frame(kulteri_gord24_C = c(x, 5)))
  n <- length(x)
  D <- sweep(X[seq_len(n), , drop = FALSE], 2, X[n + 1, ])
  idx <- sm$first.para:sm$last.para
  b <- coef(m)[idx]; V <- vcov(m)[idx, idx]
  est <- drop(tcrossprod(D, matrix(b, nrow = 1)))
  se <- sqrt(rowSums(szor(tcrossprod(D, t(V)), D)))
  data.frame(kulteri_C = x, elteres_C = est, also95 = est - szor(1.96, se), felso95 = est + szor(1.96, se))
}
edf_kulteri <- function(m) summary(m)$s.table["s(kulteri_gord24_C)", "edf"]

tabla <- rbind(
  cbind(modell = "k = 30 (végleges)", kulteri_gorbe(m716, c(-3, 0, 10))),
  cbind(modell = "k = 10", kulteri_gorbe(m746, c(-3, 0, 10))))
tabla[, 3:5] <- round(tabla[, 3:5], 3)
cat("\nKültéri hatás az 5 °C-os értékhez képest (°C, 95%-os sáv):\n")
print(tabla, row.names = FALSE)
cat("\nA kültéri simító edf-je: k = 30:", round(edf_kulteri(m716), 2),
    "| k = 10:", round(edf_kulteri(m746), 2), "\n")
cat("AIC: k = 30:", round(AIC(m716), 1), "| k = 10:", round(AIC(m746), 1), "\n")
cat("Magyarázott deviancia: k = 30:", round(summary(m716)$dev.expl / 0.01, 2),
    "% | k = 10:", round(summary(m746)$dev.expl / 0.01, 2), "%\n")
write.csv2(tabla, "kulteri_k10_k30_746.csv", row.names = FALSE)

# Monotonitás −3 és 0 °C között
racs <- seq(-5, 14, by = 0.25)
g30 <- kulteri_gorbe(m716, racs); g10 <- kulteri_gorbe(m746, racs)
szakasz <- racs >= -3 & racs <= 0
cat("Monoton növekvő −3 és 0 °C között?  k = 30:", all(diff(g30$elteres_C[szakasz]) >= 0),
    "| k = 10:", all(diff(g10$elteres_C[szakasz]) >= 0), "\n")

# A többi rögzített hatás változik-e?
p30 <- summary(m716)$p.table; p10 <- summary(m746)$p.table
kozos <- intersect(rownames(p30), rownames(p10))
cat("\nRögzített hatások, k = 30 és k = 10:\n")
print(data.frame(tag = kozos,
                 becsles_k30 = round(p30[kozos, 1], 4), p_k30 = signif(p30[kozos, 4], 3),
                 becsles_k10 = round(p10[kozos, 1], 4), p_k10 = signif(p10[kozos, 4], 3)),
      row.names = FALSE)

# Ábra: a két görbe egymás mellett
rajz <- function() {
  par(mar = c(5, 5, 1.5, 2))
  plot(NA, xlim = range(racs), ylim = c(-2, 1.5), las = 1,
       xlab = "Kültéri hőmérséklet, 24 órás gördülő átlag (°C)",
       ylab = "Eltérés az 5 °C-os értékhez képest (°C)")
  abline(h = 0, col = "grey60"); abline(v = 5, lty = 3, col = "grey60")
  for (j in 1:2) {
    g <- list(g30, g10)[[j]]
    polygon(c(g$kulteri_C, rev(g$kulteri_C)), c(g$also95, rev(g$felso95)),
            col = adjustcolor(szinek[j], 0.2), border = NA)
    lines(g$kulteri_C, g$elteres_C, col = szinek[j], lwd = 2.5, lty = j)
  }
  legend("topleft", c(paste0("k = 30 (végleges, edf ", round(edf_kulteri(m716), 1), ")"),
                      paste0("k = 10 (edf ", round(edf_kulteri(m746), 1), ")")),
         col = szinek, lty = 1:2, lwd = 2.5, bty = "n")
}
png("kulteri_k10_k30_746.png", width = 10, height = 7, units = "in", res = 300); rajz(); dev.off()
rajz()


# 2. A reziduumok autokorrelációja ----------------------------------------

kor_lag <- function(m, adat, k) {
  r <- as.numeric(m$std.rsd)
  i <- seq.int(k + 1L, nrow(adat)); j <- i - k
  ok <- as.character(adat$homeid[i]) == as.character(adat$homeid[j]) &
    abs(as.numeric(adat$datetime[i]) - as.numeric(adat$datetime[j]) - szor(k, 3600)) < 1
  cor(r[i[ok]], r[j[ok]], use = "complete.obs")
}
acf_746 <- c(lag1 = kor_lag(m746, gamm_710, 1), lag24 = kor_lag(m746, gamm_710, 24))
acf_716_ujra <- c(lag1 = kor_lag(m716, gamm_710, 1), lag24 = kor_lag(m716, gamm_710, 24))
cat("\n--- 2. REZIDUÁLIS KORRELÁCIÓ (AR(1)-gyel szűrt, standardizált reziduumok) ---\n")
cat("Végleges modell (k = 30), most számolva:", round(acf_716_ujra, 3),
    "| a 716-ban mentett:", round(as.numeric(acf_716), 3), "\n")
cat("k = 10-es modell:", round(acf_746, 3), "\n")
cat("Régi modell (672), a 740. lépésből: 0,403 és 0,343\n")


# 4. Concurvity a végleges változókkal (egyszerűsített modell) -----------
# A teljes modellen a háztartásonkénti tagok miatt (kb. 1800 oszlop,
# 400 ezer sor) nem fér a memóriába, ezért, mint a 714-ben: háztartási
# tagok nélkül, az órák véletlen 25%-án. A concurvity a magyarázó
# változók szerkezetétől függ, ehhez ez elegendő.

set.seed(714)
conc_adat <- gamm_710[sort(sample(nrow(gamm_710), round(nrow(gamm_710) / 4))), ]
conc <- function(k_kulteri) {
  m <- bam(as.formula(paste0(
    "temperature_C ~ s(kulteri_gord24_C, k = ", k_kulteri, ") + s(ora, bs = 'cc', k = 16) + ",
    "s(nap_szezon, k = 35) + ti(ora, nap_szezon, bs = c('cc', 'cr'), k = c(10, 12)) + ",
    "s(ora, by = hetvege_rend, bs = 'cc', k = 10)")),
    data = conc_adat, method = "fREML", discrete = TRUE, nthreads = szalak,
    knots = list(ora = c(-0.5, 23.5)))
  teljes <- concurvity(m, full = TRUE)
  paros <- concurvity(m, full = FALSE)
  sor <- grep("kulteri_gord24_C", rownames(paros$worst))
  oszl <- grep("^s\\(nap_szezon\\)$", colnames(paros$worst))
  list(teljes = round(teljes, 3),
       kulteri_szezon = round(c(worst = paros$worst[sor, oszl], observed = paros$observed[sor, oszl],
                                estimate = paros$estimate[sor, oszl]), 3),
       kulteri_sor_worst = round(paros$worst[sor, , drop = FALSE], 3))
}
cat("\n--- 4. CONCURVITY (háztartási tagok nélkül, az órák 25%-a) ---\n")
conc30 <- conc(30); conc10 <- conc(10)
cat("\nk = 30, teljes concurvity simítónként:\n"); print(conc30$teljes)
cat("\nk = 30, kültéri és szezonális simító páronként (worst / observed / estimate):\n"); print(conc30$kulteri_szezon)
cat("\nk = 10, kültéri és szezonális simító páronként (worst / observed / estimate):\n"); print(conc10$kulteri_szezon)
cat("\nk = 30, a kültéri simító sora minden taggal (worst):\n"); print(conc30$kulteri_sor_worst)
cat("\nÖsszevetésül a 714. lépés (órás kültéri, k = 20): teljes, kültéri worst 0,898, observed 0,445;",
    "kültéri és szezon páronként (worst) 0,387\n")

saveRDS(list(modell_k10 = m746, kulteri_tabla = tabla, gorbe_k30 = g30, gorbe_k10 = g10,
             acf_k10 = acf_746, acf_k30 = acf_716_ujra, conc_k30 = conc30, conc_k10 = conc10),
        "IDEAL_konzulensi_keresek_746.rds")
cat("\nA 746. R-lépés befejeződött.\n")
