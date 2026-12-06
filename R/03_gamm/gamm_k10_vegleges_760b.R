# =====================================================================
# 760. R-lépés – A k = 10-es végleges modell minden eredménye a
# dolgozathoz, valamint az A modell klasztereinek érzékenységvizsgálata
#
#   1. A k = 10-es modell (a 746-ban mentett) rögzített hatásai a
#      k = 30-as mellett, simítótábla (edf, F, p), illeszkedés, ACF,
#      k.check, modellképlet
#   2. A kültéri hatás −3, 0, 5 és 10 °C-on, 95%-os sávval
#   3. A hétvégi napi eltérés óránként, 95%-os sávval
#   4. A 215 háztartásos általános modell k = 10-zel
#   5. Érzékenységvizsgálat: az A modell klaszterei a GAMM-ben
#      (klasztertagság és klasztertagság × kültéri hőmérséklet)
#
# 760b: ugyanaz, mint a 760, de minden nagy lépés után ment (köztes .rds),
# és újraindításkor a már kész lépéseket átugorja. Ha a gép elalszik vagy
# megszakad a futás, elég újra elindítani, onnan folytatja.
# Az idő lépésenként kiíródik (=== ... [óra:perc]).
#
# A Dokumentumok mappából futtasd. Kb. 10–20 perc, a 4. és 5. lépés a leghosszabb.
# Futtatás:
#   sink("kimenet_760.txt", split = TRUE)
#   source(file.choose(), encoding = "UTF-8", echo = FALSE)
#   sink()
# Kimenet: IDEAL_GAMM_k10_760.rds és több .csv / .txt (lásd a végén).
# Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

library(dplyr)
library(mgcv)
options(OutDec = ",")
szor <- function(a, b) a / (1 / b)
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
lepes <- function(cim) cat("\n", cim, " [", format(Sys.time(), "%H:%M"), "]\n", sep = "")
if (!exists("szalak")) szalak <- max(1, parallel::detectCores() - 1)


# 0. Adatok ---------------------------------------------------------------

r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
kulteri_710 <- r656$idojaras |>
  arrange(location, datetime) |>
  group_by(location) |>
  mutate(kulteri_gord24_C = as.numeric(stats::filter(outdoor_temp_C, rep(1 / 24, 24), sides = 1))) |>
  ungroup() |>
  select(location, datetime, kulteri_gord24_C)
terulet <- r656$haztartas_terulet |>
  transmute(homeid_chr = hid(homeid), location = as.character(location)) |>
  distinct()

hetvege_valt <- function(d) d |>
  mutate(het_napja = as.integer(format(as.Date(datetime), "%u")),
         hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                          levels = c("hetkoznap", "hetvege")),
         hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))

kulterivel <- function(d) d |>
  select(-any_of(c("location", "location.x", "location.y"))) |>
  mutate(homeid_chr = hid(homeid)) |>
  left_join(terulet, by = "homeid_chr") |>
  left_join(kulteri_710 |> mutate(location = as.character(location)),
            by = c("location", "datetime")) |>
  mutate(homeid = droplevels(factor(homeid)),
         gord24_center = kulteri_gord24_C - 5)

if (!exists("gamm_710")) {
  cat("A gamm_710 újraépítése...\n")
  gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
    mutate(het_napja = as.integer(format(datum_671, "%u")),
           hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                            levels = c("hetkoznap", "hetvege")),
           hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))
  gamm_710 <- kulterivel(gamm_672) |>
    mutate(haz_gord24 = if_else(epulettipus == "house_or_bungalow", gord24_center, 0)) |>
    arrange(homeid, datetime)
  stopifnot(n_distinct(gamm_710$homeid) == 148, !anyNA(gamm_710$kulteri_gord24_C))
  rm(gamm_672); gc()
}

r746 <- readRDS("IDEAL_konzulensi_keresek_746.rds")
m10 <- r746$modell_k10
r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
m30 <- r716$modell; rho <- r716$rho
rm(r716); gc()
cat("ρ =", rho, "\n")


# 1. Rögzített hatások, simítótábla, illeszkedés ------------------------
if (file.exists("IDEAL_GAMM_k10_760_resz1.rds")) {
  lepes("=== 1–3. LÉPÉS MÁR KÉSZ, betöltés ===")
  list2env(readRDS("IDEAL_GAMM_k10_760_resz1.rds"), environment())
} else {
lepes("=== 1. LÉPÉS INDUL ===")

p10 <- summary(m10)$p.table; p30 <- summary(m30)$p.table
kozos <- intersect(rownames(p30), rownames(p10))
rogzitett <- data.frame(
  tag = kozos,
  becsles_k10 = round(p10[kozos, 1], 4), se_k10 = round(p10[kozos, 2], 4),
  p_k10 = signif(p10[kozos, 4], 3),
  becsles_k30 = round(p30[kozos, 1], 4), se_k30 = round(p30[kozos, 2], 4),
  p_k30 = signif(p30[kozos, 4], 3),
  kulonbseg = round(p10[kozos, 1] - p30[kozos, 1], 4), row.names = NULL)
cat("\n=== 1. RÖGZÍTETT HATÁSOK, k = 10 és k = 30 ===\n")
print(rogzitett, row.names = FALSE)
cat("\nAz interakciók standard hibája a régi (672) modellhez képest:",
    "anyagi", round(p10["anyagi_center:gord24_center", 2] / 0.0096, 1), "-szoros,",
    "energia", round(p10["energia_center:gord24_center", 2] / 0.0071, 1), "-szoros\n")

s10 <- summary(m10)$s.table
simito <- data.frame(simito = rownames(s10), edf = round(s10[, "edf"], 2),
                     ref_df = round(s10[, "Ref.df"], 2), F = round(s10[, "F"], 2),
                     p = signif(s10[, "p-value"], 3), row.names = NULL)
cat("\n=== SIMÍTÓTÁBLA (k = 10) ===\n"); print(simito, row.names = FALSE)

illeszkedes <- data.frame(
  modell = c("k = 10", "k = 30"),
  dev_expl_szazalek = round(c(summary(m10)$dev.expl, summary(m30)$dev.expl) / 0.01, 2),
  r2 = round(c(summary(m10)$r.sq, summary(m30)$r.sq), 4),
  AIC = round(c(AIC(m10), AIC(m30)), 1),
  acf_lag1 = round(c(r746$acf_k10[1], r746$acf_k30[1]), 3),
  acf_lag24 = round(c(r746$acf_k10[2], r746$acf_k30[2]), 3))
cat("\n=== ILLESZKEDÉS ===\n"); print(illeszkedes, row.names = FALSE)

cat("\n=== k.check (k = 10) ===\n")
kc <- tryCatch(k.check(m10, subsample = 5000), error = function(e) {
  cat("A k.check nem futott le:", conditionMessage(e), "\n"); NULL })
if (!is.null(kc)) print(round(kc, 3))

keplet_szoveg <- paste(deparse(formula(m10), width.cutoff = 500), collapse = " ")
writeLines(c(keplet_szoveg, paste("rho =", rho), "method = fREML, discrete = TRUE",
             "knots = list(ora = c(-0.5, 23.5))"), "IDEAL_GAMM_modellkeplet_k10_760.txt")
cat("\nKéplet:\n", keplet_szoveg, "\n")


# 2. A kültéri hatás ----------------------------------------------------
lepes("=== 2. LÉPÉS INDUL ===")

kulteri_gorbe <- function(m, x) {
  i <- which(vapply(m$smooth, function(s) s$label, character(1)) == "s(kulteri_gord24_C)")
  sm <- m$smooth[[i]]
  X <- PredictMat(sm, data.frame(kulteri_gord24_C = c(x, 5)))
  n <- length(x)
  D <- sweep(X[seq_len(n), , drop = FALSE], 2, X[n + 1, ])
  idx <- sm$first.para:sm$last.para
  b <- coef(m)[idx]; V <- vcov(m)[idx, idx]
  est <- drop(tcrossprod(D, matrix(b, nrow = 1)))
  se <- sqrt(rowSums(szor(tcrossprod(D, V), D)))
  data.frame(kulteri_C = x, elteres_C = round(est, 3),
             also95 = round(est - szor(1.96, se), 3), felso95 = round(est + szor(1.96, se), 3))
}
kulteri <- kulteri_gorbe(m10, c(-3, 0, 5, 10))
cat("\n=== 2. KÜLTÉRI HATÁS (k = 10, 148 háztartás), 5 °C-hoz képest ===\n")
print(kulteri, row.names = FALSE)


# 3. Hétvégi napi eltérés -------------------------------------------------
lepes("=== 3. LÉPÉS INDUL ===")

hetvegi_elteres <- function(m, adat) {
  nd <- adat[rep(1, 48), ]
  nd$ora <- rep(0:23, 2)
  nd$hetvege <- factor(rep(c("hetkoznap", "hetvege"), each = 24), levels = c("hetkoznap", "hetvege"))
  nd$hetvege_rend <- ordered(as.character(nd$hetvege), levels = c("hetkoznap", "hetvege"))
  X <- predict(m, nd, type = "lpmatrix")
  D <- X[25:48, , drop = FALSE] - X[1:24, , drop = FALSE]
  b <- coef(m); V <- vcov(m)
  est <- drop(tcrossprod(D, matrix(b, nrow = 1)))
  se <- sqrt(rowSums(szor(tcrossprod(D, V), D)))
  data.frame(ora = 0:23, elteres_C = round(est, 3),
             also95 = round(est - szor(1.96, se), 3), felso95 = round(est + szor(1.96, se), 3))
}
hetvegi <- hetvegi_elteres(m10, gamm_710)
cat("\n=== 3. HÉTVÉGI ELTÉRÉS A HÉTKÖZNAPHOZ KÉPEST (k = 10, 148 háztartás) ===\n")
print(hetvegi, row.names = FALSE)
cat("Minimum:", hetvegi$ora[which.min(hetvegi$elteres_C)], "óra,",
    "maximum:", hetvegi$ora[which.max(hetvegi$elteres_C)], "óra; napi átlag:",
    round(mean(hetvegi$elteres_C), 3), "\n")
saveRDS(list(rogzitett = rogzitett, simito = simito, illeszkedes = illeszkedes, kc = kc,
             keplet_szoveg = keplet_szoveg, kulteri = kulteri, hetvegi = hetvegi),
        "IDEAL_GAMM_k10_760_resz1.rds")
write.csv2(rogzitett, "IDEAL_GAMM_k10_rogzitett_760.csv", row.names = FALSE)
write.csv2(simito, "IDEAL_GAMM_k10_simitotabla_760.csv", row.names = FALSE)
write.csv2(illeszkedes, "IDEAL_GAMM_k10_illeszkedes_760.csv", row.names = FALSE)
write.csv2(kulteri, "IDEAL_GAMM_k10_kulteri_760.csv", row.names = FALSE)
write.csv2(hetvegi, "IDEAL_GAMM_k10_hetvegi_760.csv", row.names = FALSE)
lepes("1–3. lépés elmentve (IDEAL_GAMM_k10_760_resz1.rds)")
}


# 4. A 215 háztartásos általános modell k = 10-zel ------------------------

if (file.exists("IDEAL_GAMM_k10_760_resz2.rds")) {
  lepes("=== 4. LÉPÉS MÁR KÉSZ, betöltés ===")
  eredmeny_215 <- readRDS("IDEAL_GAMM_k10_760_resz2.rds")
} else {
lepes("=== 4. 215 HÁZTARTÁS, k = 10 – INDUL (ez a leghosszabb) ===")
gamm_215 <- kulterivel(readRDS("IDEAL_GAMM_kibovitett_215_679.rds")$modelladat) |>
  arrange(homeid, datetime)
if (!"hetvege_rend" %in% names(gamm_215)) gamm_215 <- hetvege_valt(gamm_215)
stopifnot(n_distinct(gamm_215$homeid) == 215, !anyNA(gamm_215$kulteri_gord24_C))

t0 <- Sys.time()
m215 <- bam(temperature_C ~
              s(kulteri_gord24_C, k = 10) +
              s(ora, bs = "cc", k = 16) +
              s(nap_szezon, k = 35) +
              ti(ora, nap_szezon, bs = c("cc", "cr"), k = c(10, 12)) +
              hetvege +
              s(ora, by = hetvege_rend, bs = "cc", k = 10) +
              s(homeid, gord24_center, bs = "re") +
              s(ora, homeid, bs = "fs", xt = list(bs = "cc"), k = 10),
            data = gamm_215, family = gaussian(), method = "fREML",
            discrete = TRUE, nthreads = szalak, rho = rho,
            AR.start = AR_start_679, knots = list(ora = c(-0.5, 23.5)))
cat("Illesztési idő:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")
kor_lag <- function(m, adat, k) {
  r <- as.numeric(m$std.rsd)
  i <- seq.int(k + 1L, nrow(adat)); j <- i - k
  ok <- as.character(adat$homeid[i]) == as.character(adat$homeid[j]) &
    abs(as.numeric(adat$datetime[i]) - as.numeric(adat$datetime[j]) - szor(k, 3600)) < 1
  cor(r[i[ok]], r[j[ok]], use = "complete.obs")
}
eredmeny_215 <- list(
  dev_expl = round(summary(m215)$dev.expl / 0.01, 2), r2 = round(summary(m215)$r.sq, 4),
  hetvege = round(summary(m215)$p.table["hetvegehetvege", ], 4),
  kulteri = kulteri_gorbe(m215, c(-3, 0, 5, 10)),
  hetvegi = hetvegi_elteres(m215, gamm_215),
  acf = round(c(lag1 = kor_lag(m215, gamm_215, 1), lag24 = kor_lag(m215, gamm_215, 24)), 3),
  edf_kulteri = round(summary(m215)$s.table["s(kulteri_gord24_C)", "edf"], 2))
cat("Dev. expl.:", eredmeny_215$dev_expl, "% | R²:", eredmeny_215$r2,
    "| kültéri edf:", eredmeny_215$edf_kulteri, "\n")
cat("Hétvége:\n"); print(eredmeny_215$hetvege)
cat("Kültéri hatás:\n"); print(eredmeny_215$kulteri, row.names = FALSE)
hv215 <- eredmeny_215$hetvegi
cat("Hétvégi eltérés 7 órakor:", hv215$elteres_C[8], "[", hv215$also95[8], ";", hv215$felso95[8], "],",
    "15 órakor:", hv215$elteres_C[16], ", 16 órakor:", hv215$elteres_C[17], "\n")
cat("ACF (215):", eredmeny_215$acf, "\n")
rm(m215); gc()
saveRDS(eredmeny_215, "IDEAL_GAMM_k10_760_resz2.rds")
lepes("4. lépés elmentve (IDEAL_GAMM_k10_760_resz2.rds)")
}


# 5. Érzékenységvizsgálat: az A modell klaszterei ---------------------------
# A B modell klaszterei nem kerülhetnek be, mert a beltéri hőmérséklet
# részt vett a kialakításukban. Viszonyítás: A3 (a legnagyobb csoport).

if (file.exists("IDEAL_GAMM_k10_760_resz3.rds")) {
  lepes("=== 5. LÉPÉS MÁR KÉSZ, betöltés ===")
  list2env(readRDS("IDEAL_GAMM_k10_760_resz3.rds"), environment())
} else {
lepes("=== 5. AZ A MODELL KLASZTEREI A GAMM-BEN – INDUL ===")
klaszter <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")$klaszter_kieg |>
  transmute(homeid_chr = hid(homeid), A = factor(paste0("A", A_klaszter)))
gamm_A <- gamm_710 |>
  mutate(homeid_chr = hid(homeid)) |>
  select(-any_of("A")) |>
  inner_join(klaszter, by = "homeid_chr") |>
  mutate(homeid = droplevels(homeid), A = relevel(droplevels(A), ref = "A3")) |>
  arrange(homeid, datetime)
hh_A <- gamm_A |> distinct(homeid, A)
cat("Háztartások a GAMM- és a klaszterminta metszetében:", nrow(hh_A), "\n")
print(table(hh_A$A))

keplet_A <- update(formula(m10), . ~ . + A + A:gord24_center)
t0 <- Sys.time()
mA0 <- bam(formula(m10), data = gamm_A, family = gaussian(), method = "fREML",
           discrete = TRUE, nthreads = szalak, rho = rho,
           AR.start = AR_start_671, knots = list(ora = c(-0.5, 23.5)))
mA <- bam(keplet_A, data = gamm_A, family = gaussian(), method = "fREML",
          discrete = TRUE, nthreads = szalak, rho = rho,
          AR.start = AR_start_671, knots = list(ora = c(-0.5, 23.5)))
cat("Illesztési idő:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")

pA <- summary(mA)$p.table; pA0 <- summary(mA0)$p.table
klaszter_tagok <- data.frame(tag = rownames(pA)[grepl("^A", rownames(pA))],
                             round(pA[grepl("^A", rownames(pA)), , drop = FALSE], 4), row.names = NULL)
cat("\nA klasztertagság hatása (viszonyítás: A3):\n"); print(klaszter_tagok, row.names = FALSE)
kozosA <- intersect(rownames(pA0), rownames(pA))
klaszter_osszevet <- data.frame(
  tag = kozosA,
  becsles_nelkule = round(pA0[kozosA, 1], 4), p_nelkule = signif(pA0[kozosA, 4], 3),
  becsles_vele = round(pA[kozosA, 1], 4), p_vele = signif(pA[kozosA, 4], 3), row.names = NULL)
cat("\nA többi rögzített hatás a klaszterekkel és nélkülük (ugyanazon a mintán):\n")
print(klaszter_osszevet, row.names = FALSE)
cat("Dev. expl.:", round(summary(mA0)$dev.expl / 0.01, 2), "% ->", round(summary(mA)$dev.expl / 0.01, 2),
    "% | AIC:", round(AIC(mA0), 1), "->", round(AIC(mA), 1), "\n")
rm(mA, mA0); gc()
saveRDS(list(hh_A = hh_A, klaszter_tagok = klaszter_tagok, klaszter_osszevet = klaszter_osszevet),
        "IDEAL_GAMM_k10_760_resz3.rds")
write.csv2(klaszter_tagok, "IDEAL_GAMM_k10_A_klaszter_760.csv", row.names = FALSE)
lepes("5. lépés elmentve (IDEAL_GAMM_k10_760_resz3.rds)")
}


# Mentés --------------------------------------------------------------------

saveRDS(list(rogzitett = rogzitett, simito = simito, illeszkedes = illeszkedes,
             kcheck = kc, keplet = keplet_szoveg, kulteri = kulteri, hetvegi = hetvegi,
             eredmeny_215 = eredmeny_215, klaszter_A = list(n = table(hh_A$A),
             tagok = klaszter_tagok, osszevetes = klaszter_osszevet)),
        "IDEAL_GAMM_k10_760.rds")
lepes("A 760. R-lépés befejeződött. Ha minden rendben, a _resz1–3.rds fájlok törölhetők.")
