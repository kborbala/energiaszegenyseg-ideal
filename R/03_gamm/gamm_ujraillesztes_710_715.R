# =====================================================================
# 710–715. R-lépés – A GAMM újraillesztése a konzulensi javaslatok szerint
#
#   710: Modelladat + 24 órás gördülő átlag és 24 órás késleltetett
#        kültéri hőmérséklet
#   711: ρ-rács (0,50–0,95, 0,05-ös lépés) – a legkisebb fREML-pontszám
#   712: Új fő társadalmi-lakhatási modell a választott ρ-val
#        (véletlen meredekség + háztartásonkénti ciklikus napszaki görbe),
#        simítótábla, modellképlet, régi–új összevetés, autokorreláció
#   713: Bázisdimenzió (k.check) és nagyobb k-val illesztett változat
#   714: concurvity() és a kültéri hőmérséklet alternatív formái
#   715: A 215 háztartásos általános modell ugyanezzel a szerkezettel
#
# A 672. lépés adataira épül. Semmit nem ír felül: minden objektum és
# fájl új, _71x végződésű nevet kap.
#
# FIGYELEM: a háztartásonkénti napszaki görbe miatt egy illesztés jóval
# lassabb, mint korábban. A 711. lépés minden illesztés után menti az
# eredményt, így ha megszakad, újraindításkor onnan folytatja.
# =====================================================================

library(dplyr)
library(mgcv)

szalak <- max(1, parallel::detectCores() - 1)   # használt processzormagok
cat("Használt szálak:", szalak, "\n")

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))


# =====================================================================
# 710. Modelladat
# =====================================================================

# A 672. lépés adatai (ha nincsenek a környezetben, a 671-es mentésből
# a 672. lépés hétvége-változóival együtt újraépítjük)
if (!exists("gamm_672")) {
  gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
    mutate(
      het_napja = as.integer(format(datum_671, "%u")),
      hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                       levels = c("hetkoznap", "hetvege")),
      hetvege_rend = ordered(as.character(hetvege),
                             levels = c("hetkoznap", "hetvege"))
    )
}

# Teljes órás időjárási idősor (656. lépés) és a háztartások térsége
if (!exists("idojaras_656") || !exists("home_geo_656")) {
  r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
  idojaras_656 <- r656$idojaras
  home_geo_656 <- r656$haztartas_terulet
}

# 24 órás gördülő átlag (az adott és az előző 23 óra) és 24 órával
# korábbi kültéri hőmérséklet, a teljes, hiánytalan időjárási idősorból
kulteri_710 <- idojaras_656 |>
  arrange(location, datetime) |>
  group_by(location) |>
  mutate(
    kulteri_gord24_C = as.numeric(stats::filter(outdoor_temp_C, rep(1 / 24, 24), sides = 1)),
    kulteri_kes24_C  = lag(outdoor_temp_C, 24)
  ) |>
  ungroup() |>
  select(location, datetime, outdoor_check_C = outdoor_temp_C,
         kulteri_gord24_C, kulteri_kes24_C)

# A térséget a home_geo_656-ból kapcsoljuk hozzá; ha a modelladatban
# már van location oszlop, azt előbb eltávolítjuk, hogy ne duplázódjon
gamm_710 <- gamm_672 |>
  select(-any_of(c("location", "location.x", "location.y"))) |>
  mutate(homeid_chr = hid(homeid)) |>
  left_join(
    home_geo_656 |>
      transmute(homeid_chr = hid(homeid), location = as.character(location)) |>
      distinct(),
    by = "homeid_chr"
  ) |>
  left_join(kulteri_710 |> mutate(location = as.character(location)),
            by = c("location", "datetime")) |>
  mutate(
    homeid = droplevels(factor(homeid)),
    gord24_center = kulteri_gord24_C - 5,
    kes24_center  = kulteri_kes24_C - 5,
    haz = as.numeric(epulettipus == "house_or_bungalow"),
    haz_gord24 = haz * gord24_center,
    haz_kes24  = haz * kes24_center
  ) |>
  arrange(homeid, datetime)

# Ellenőrzések: a sorok száma nem változhat, és az órás kültéri
# hőmérsékletnek egyeznie kell a modellben eddig használttal
stopifnot(
  nrow(gamm_710) == nrow(gamm_672),
  n_distinct(gamm_710$homeid) == 148,
  !anyNA(gamm_710$kulteri_gord24_C),
  !anyNA(gamm_710$kulteri_kes24_C),
  max(abs(gamm_710$outdoor_check_C - gamm_710$outdoor_temp_C)) < 1e-6
)

cat("\n--- 710. MODELLADAT ---\n")
cat("Háztartások:", n_distinct(gamm_710$homeid), " | órák:", nrow(gamm_710), "\n")
cat("Korreláció: órás és 24 órás gördülő átlag:",
    round(cor(gamm_710$outdoor_temp_C, gamm_710$kulteri_gord24_C), 3), "\n")


# =====================================================================
# A modell szerkezete (712. lépés fő modellje)
#
# Új elemek a 672-eshez képest:
#   s(homeid, outdoor_center, bs = "re")  – háztartási véletlen meredekség
#   s(ora, homeid, bs = "fs", xt = list(bs = "cc"), k = 8)
#       – háztartásonkénti ciklikus napszaki görbe
# A ciklikus "fs" tag háztartásonként saját szintet is tartalmaz,
# ezért a korábbi s(homeid, bs = "re") véletlen tengelymetszet kikerül
# (a kettő együtt nem lenne azonosítható).
# =====================================================================

keplet_712 <- function(k_kulteri = 20, k_szezon = 20, k_ti = c(8, 8), k_fs = 8,
                       kulteri = "outdoor_temp_C", kozep = "outdoor_center",
                       haz_inter = "haz_kulteri") {
  as.formula(paste0(
    "temperature_C ~ anyagi_center + energia_center + epulettipus + epites_kat + letszam_center + ",
    "anyagi_center:", kozep, " + energia_center:", kozep, " + ", haz_inter, " + hetvege + ",
    "s(", kulteri, ", k = ", k_kulteri, ") + ",
    "s(ora, bs = 'cc', k = 16) + ",
    "s(nap_szezon, k = ", k_szezon, ") + ",
    "ti(ora, nap_szezon, bs = c('cc', 'cr'), k = c(", k_ti[1], ", ", k_ti[2], ")) + ",
    "s(ora, by = hetvege_rend, bs = 'cc', k = 10) + ",
    "s(homeid, ", kozep, ", bs = 're') + ",
    "s(ora, homeid, bs = 'fs', xt = list(bs = 'cc'), k = ", k_fs, ")"
  ))
}

illeszt_712 <- function(keplet, adat, rho) {
  bam(keplet, data = adat, family = gaussian(), method = "fREML",
      discrete = TRUE, nthreads = szalak, rho = rho,
      AR.start = AR_start_671,   # oszlopnév: a bam az adatból olvassa
      knots = list(ora = c(-0.5, 23.5)))
}

cat("\nA fő modell képlete:\n"); print(keplet_712())


# =====================================================================
# 711. ρ-rács: a legkisebb fREML-pontszám
# =====================================================================

rho_racs_711 <- seq(0.50, 0.95, by = 0.05)
rho_fajl_711 <- "IDEAL_GAMM_rho_racs_711.csv"

rho_eredmeny_711 <- if (file.exists(rho_fajl_711)) {
  read.csv2(rho_fajl_711)
} else {
  data.frame(rho = numeric(0), fREML = numeric(0), perc = numeric(0))
}

legjobb_modell_711 <- NULL; legjobb_rho_711 <- NA
for (r in rho_racs_711) {
  if (any(abs(rho_eredmeny_711$rho - r) < 1e-9)) next
  cat("\nρ =", r, " illesztése...\n")
  t0 <- Sys.time()
  m <- illeszt_712(keplet_712(), gamm_710, rho = r)
  perc <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  rho_eredmeny_711 <- rbind(rho_eredmeny_711,
                            data.frame(rho = r, fREML = as.numeric(m$gcv.ubre), perc = perc))
  write.csv2(rho_eredmeny_711, rho_fajl_711, row.names = FALSE)
  cat("  fREML =", round(m$gcv.ubre, 1), " | idő:", perc, "perc\n")
  # Az eddigi legjobb modellt megtartjuk, hogy a 712. lépésben ne
  # kelljen újra illeszteni
  if (as.numeric(m$gcv.ubre) <= min(rho_eredmeny_711$fREML)) {
    legjobb_modell_711 <- m; legjobb_rho_711 <- r
  }
  rm(m); gc()
}

rho_eredmeny_711 <- rho_eredmeny_711[order(rho_eredmeny_711$rho), ]
rho_valasztott_711 <- rho_eredmeny_711$rho[which.min(rho_eredmeny_711$fREML)]

cat("\n--- 711. ρ-RÁCS ---\n"); print(rho_eredmeny_711)
cat("Választott ρ:", rho_valasztott_711, "\n")
if (rho_valasztott_711 %in% range(rho_racs_711)) {
  cat("FIGYELEM: a minimum a rács szélén van, érdemes a rácsot kiterjeszteni.\n")
}
plot(rho_eredmeny_711$rho, rho_eredmeny_711$fREML, type = "b",
     xlab = "ρ", ylab = "fREML-pontszám", main = "ρ kiválasztása")
abline(v = rho_valasztott_711, lty = 2, col = "red")


# =====================================================================
# 712. Új fő modell a választott ρ-val
# =====================================================================

gamm_fo_712 <- if (!is.null(legjobb_modell_711) &&
                   isTRUE(abs(legjobb_rho_711 - rho_valasztott_711) < 1e-9)) {
  legjobb_modell_711
} else {
  illeszt_712(keplet_712(), gamm_710, rho = rho_valasztott_711)
}
rm(legjobb_modell_711); gc()

cat("\n--- 712. ÚJ FŐ MODELL ---\n")
print(summary(gamm_fo_712))

# Simítótábla (edf, Ref.df, F, p) – a függelékbe
simito_tabla <- function(m) {
  s <- summary(m)$s.table
  data.frame(tag = rownames(s), edf = round(s[, "edf"], 2),
             Ref.df = round(s[, "Ref.df"], 2), F = round(s[, "F"], 2),
             p = format.pval(s[, "p-value"], digits = 3, eps = 2e-16), row.names = NULL)
}
egyutthato_tabla <- function(m) {
  p <- summary(m)$p.table
  data.frame(tag = rownames(p), becsles = round(p[, 1], 4), se = round(p[, 2], 4),
             t = round(p[, 3], 2), p = format.pval(p[, 4], digits = 3, eps = 2e-16), row.names = NULL)
}

cat("\nSimítótábla:\n"); print(simito_tabla(gamm_fo_712))
write.csv2(simito_tabla(gamm_fo_712), "IDEAL_GAMM_simitotabla_712.csv", row.names = FALSE)
write.csv2(egyutthato_tabla(gamm_fo_712), "IDEAL_GAMM_egyutthatok_712.csv", row.names = FALSE)
writeLines(c(paste(deparse(formula(gamm_fo_712), width.cutoff = 500), collapse = " "),
             paste("rho =", rho_valasztott_711)),
           "IDEAL_GAMM_modellkeplet_712.txt")

# Régi (672) és új (712) modell: a fontos rögzített hatások
m672 <- if (exists("gamm_hetvege_672")) gamm_hetvege_672 else
  readRDS("IDEAL_GAMM_hetvegi_mintazatok_672.rds")$modell

kulcs <- "anyagi|energia|epulettipus|epites_kat|letszam|haz_kulteri|hetvege$|hetvegehetvege"
osszevet_712 <- full_join(
  egyutthato_tabla(m672) |> filter(grepl(kulcs, tag)) |>
    rename(becsles_672 = becsles, se_672 = se, p_672 = p) |> select(-t),
  egyutthato_tabla(gamm_fo_712) |> filter(grepl(kulcs, tag)) |>
    rename(becsles_712 = becsles, se_712 = se, p_712 = p) |> select(-t),
  by = "tag"
) |>
  mutate(se_arany = round(se_712 / se_672, 2))

cat("\n--- RÉGI (672) ÉS ÚJ (712) MODELL: RÖGZÍTETT HATÁSOK ---\n")
cat("(se_arany: hányszorosára nőtt a standard hiba)\n")
print(osszevet_712)
write.csv2(osszevet_712, "IDEAL_GAMM_regi_uj_osszevetes_712.csv", row.names = FALSE)

cat("\nIllesztés: magyarázott deviancia",
    round(100 * summary(gamm_fo_712)$dev.expl, 2), "% | korrigált R²",
    round(summary(gamm_fo_712)$r.sq, 4), "| AIC", round(AIC(gamm_fo_712), 1), "\n")

# Reziduális autokorreláció 1 és 24 óránál (AR-korrigált reziduumokkal),
# csak ugyanazon háztartás pontosan k órával korábbi mérésével párosítva
kor_lag <- function(m, adat, k) {
  r <- as.numeric(m$std.rsd)
  i <- seq.int(k + 1L, nrow(adat)); j <- i - k
  ok <- as.character(adat$homeid[i]) == as.character(adat$homeid[j]) &
    abs(as.numeric(adat$datetime[i]) - as.numeric(adat$datetime[j]) - k * 3600) < 1
  cor(r[i[ok]], r[j[ok]], use = "complete.obs")
}
acf_712 <- c(lag1 = kor_lag(gamm_fo_712, gamm_710, 1),
             lag24 = kor_lag(gamm_fo_712, gamm_710, 24))
cat("\nReziduális korreláció (új modell):", round(acf_712, 3), "\n")
cat("Összevetésül a 672-es modell: lag-1 ≈ 0,40, lag-24 ≈ 0,34\n")

saveRDS(list(modell = gamm_fo_712, rho_racs = rho_eredmeny_711,
             rho = rho_valasztott_711, osszevetes = osszevet_712, acf = acf_712),
        "IDEAL_GAMM_uj_fomodell_712.rds")


# =====================================================================
# 713. Bázisdimenzió: k.check és nagyobb k-val illesztett változat
# =====================================================================

cat("\n--- 713. k.check (új fő modell) ---\n")
kc_712 <- k.check(gamm_fo_712)
print(kc_712)

# Nagyobb bázisdimenzió a kültéri, a szezonális és az interakciós tagra,
# valamint a háztartásonkénti napszaki görbére
gamm_k_713 <- illeszt_712(
  keplet_712(k_kulteri = 30, k_szezon = 35, k_ti = c(10, 12), k_fs = 10),
  gamm_710, rho = rho_valasztott_711
)
cat("\nk.check (nagyobb k):\n"); kc_713 <- k.check(gamm_k_713); print(kc_713)

osszevet_713 <- full_join(
  egyutthato_tabla(gamm_fo_712) |> filter(grepl(kulcs, tag)) |>
    select(tag, becsles_712 = becsles, se_712 = se, p_712 = p),
  egyutthato_tabla(gamm_k_713) |> filter(grepl(kulcs, tag)) |>
    select(tag, becsles_k = becsles, se_k = se, p_k = p),
  by = "tag"
)
cat("\nRögzített hatások: alap k vs. nagyobb k\n"); print(osszevet_713)
cat("\nSimítótábla (nagyobb k):\n"); print(simito_tabla(gamm_k_713))
cat("AIC: alap k", round(AIC(gamm_fo_712), 1), " | nagyobb k", round(AIC(gamm_k_713), 1), "\n")

saveRDS(list(modell = gamm_k_713, kcheck_alap = kc_712, kcheck_nagy = kc_713,
             osszevetes = osszevet_713),
        "IDEAL_GAMM_kvizsgalat_713.rds")


# =====================================================================
# 714. concurvity() és a kültéri hőmérséklet alternatív formái
# =====================================================================

# A concurvity() a teljes modellmátrixot felépíti, ami a háztartásonkénti
# tagokkal (több mint ezer oszlop × 400 ezer sor) nem férne a memóriába.
# Mivel a kérdés az időjárási és időbeli simítók átfedése, ezeket egy
# háztartási tagok nélküli modellben, az órák véletlen 25%-os
# részmintáján vizsgáljuk. A concurvity a magyarázó változók
# szerkezetétől függ, ehhez a részminta elegendő.
set.seed(714)
conc_adat_714 <- gamm_710[sort(sample(nrow(gamm_710), round(0.25 * nrow(gamm_710)))), ]
gamm_conc_714 <- bam(
  temperature_C ~ s(outdoor_temp_C, k = 20) + s(ora, bs = "cc", k = 16) +
    s(nap_szezon, k = 20) + ti(ora, nap_szezon, bs = c("cc", "cr"), k = c(8, 8)) +
    s(ora, by = hetvege_rend, bs = "cc", k = 10),
  data = conc_adat_714, method = "fREML", discrete = TRUE, nthreads = szalak,
  knots = list(ora = c(-0.5, 23.5))
)

cat("\n--- 714. CONCURVITY (teljes) ---\n")
conc_teljes_714 <- concurvity(gamm_conc_714, full = TRUE)
print(round(conc_teljes_714, 3))

cat("\nPáronkénti concurvity, a kültéri hőmérséklet simítója sorában (worst):\n")
conc_paros_714 <- concurvity(gamm_conc_714, full = FALSE)
kulteri_sor <- grep("outdoor_temp_C", rownames(conc_paros_714$worst))
print(round(conc_paros_714$worst[kulteri_sor, , drop = FALSE], 3))

# Alternatív kültéri hőmérséklet: 24 órás gördülő átlag, illetve
# 24 órával korábbi érték (a simítóban és az interakciókban is)
gamm_gord_714 <- illeszt_712(
  keplet_712(kulteri = "kulteri_gord24_C", kozep = "gord24_center", haz_inter = "haz_gord24"),
  gamm_710, rho = rho_valasztott_711
)
gamm_kes_714 <- illeszt_712(
  keplet_712(kulteri = "kulteri_kes24_C", kozep = "kes24_center", haz_inter = "haz_kes24"),
  gamm_710, rho = rho_valasztott_711
)

# A kültéri hatás nagysága: becsült beltéri eltérés −3, 0 és 10 °C-on
# az 5 °C-hoz képest (a simítófüggvény alapján)
kulteri_hatas <- function(m, valtozo) {
  nd <- gamm_710[rep(1, 4), ]
  nd[[valtozo]] <- c(-3, 0, 5, 10)
  p <- predict(m, nd, type = "terms")
  oszlop <- grep(paste0("s\\(", valtozo), colnames(p))
  round(p[, oszlop] - p[3, oszlop], 3)
}

osszevet_714 <- data.frame(
  valtozat = c("órás (alap)", "24 órás gördülő átlag", "24 órával korábbi"),
  AIC = round(c(AIC(gamm_fo_712), AIC(gamm_gord_714), AIC(gamm_kes_714)), 1),
  dev_expl_pct = round(100 * c(summary(gamm_fo_712)$dev.expl,
                               summary(gamm_gord_714)$dev.expl,
                               summary(gamm_kes_714)$dev.expl), 2),
  rbind(kulteri_hatas(gamm_fo_712, "outdoor_temp_C"),
        kulteri_hatas(gamm_gord_714, "kulteri_gord24_C"),
        kulteri_hatas(gamm_kes_714, "kulteri_kes24_C"))
)
names(osszevet_714)[4:7] <- c("minusz3C", "nulla_C", "ot_C_ref", "tiz_C")
cat("\n--- 714. KÜLTÉRI HŐMÉRSÉKLET VÁLTOZATAI ---\n")
cat("(becsült beltéri eltérés az 5 °C-os értékhez képest, °C)\n")
print(osszevet_714)

cat("\nRögzített hatások a gördülő átlagos változatban:\n")
print(egyutthato_tabla(gamm_gord_714) |> filter(grepl(kulcs, tag)))

saveRDS(list(conc_teljes = conc_teljes_714, conc_paros = conc_paros_714,
             gordulo = gamm_gord_714, kesleltetett = gamm_kes_714,
             osszevetes = osszevet_714),
        "IDEAL_GAMM_concurvity_kulteri_714.rds")


# =====================================================================
# 715. A 215 háztartásos általános modell ugyanezzel a szerkezettel
# (társadalmi változók nélkül, ugyanazzal a ρ-val)
# =====================================================================

if (!exists("gamm_679")) {
  gamm_679 <- readRDS("IDEAL_GAMM_kibovitett_215_679.rds")$modelladat
}
gamm_715 <- gamm_679 |>
  mutate(homeid = droplevels(factor(homeid)),
         outdoor_center = outdoor_temp_C - 5) |>
  arrange(homeid, datetime)

gamm_nagy_715 <- bam(
  temperature_C ~
    s(outdoor_temp_C, k = 20) +
    s(ora, bs = "cc", k = 16) +
    s(nap_szezon, k = 20) +
    ti(ora, nap_szezon, bs = c("cc", "cr"), k = c(8, 8)) +
    hetvege +
    s(ora, by = hetvege_rend, bs = "cc", k = 10) +
    s(homeid, outdoor_center, bs = "re") +
    s(ora, homeid, bs = "fs", xt = list(bs = "cc"), k = 8),
  data = gamm_715, family = gaussian(), method = "fREML",
  discrete = TRUE, nthreads = szalak, rho = rho_valasztott_711,
  AR.start = AR_start_679,
  knots = list(ora = c(-0.5, 23.5))
)

cat("\n--- 715. 215 HÁZTARTÁSOS ÁLTALÁNOS MODELL (új szerkezet) ---\n")
print(summary(gamm_nagy_715))
cat("\nSimítótábla:\n"); print(simito_tabla(gamm_nagy_715))
write.csv2(simito_tabla(gamm_nagy_715), "IDEAL_GAMM_simitotabla_215_715.csv", row.names = FALSE)

cat("\nKültéri hatás (215 háztartás, °C, 5 °C-hoz képest):\n")
nd715 <- gamm_715[rep(1, 4), ]; nd715$outdoor_temp_C <- c(-3, 0, 5, 10)
p715 <- predict(gamm_nagy_715, nd715, type = "terms")[, "s(outdoor_temp_C)"]
print(round(p715 - p715[3], 3))

acf_715 <- c(lag1 = kor_lag(gamm_nagy_715, gamm_715, 1),
             lag24 = kor_lag(gamm_nagy_715, gamm_715, 24))
cat("Reziduális korreláció (215 háztartás):", round(acf_715, 3), "\n")

saveRDS(list(modell = gamm_nagy_715, acf = acf_715, rho = rho_valasztott_711),
        "IDEAL_GAMM_215_uj_715.rds")

cat("\nA 710–715. R-lépés befejeződött.\n")
