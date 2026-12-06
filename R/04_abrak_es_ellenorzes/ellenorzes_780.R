# =====================================================================
# 780. R-lépés – A régi (684–696.) ellenőrzések számainak kiíratása
#   Nem illeszt újra semmit, csak beolvassa a korábban elmentett
#   .rds fájlokat, és kiírja azokat a számokat, amelyek a dolgozatban
#   szerepelnek (háztartásszintű ellenőrzések, építési kor stabilitása,
#   napi gázmodell és érzékenységvizsgálata).
#   Kimenet: ellenorzes_780.txt (minden kiírás) és ellenorzes_780_*.csv
#   A Dokumentumok mappából futtasd (ahol az .rds fájlok vannak):
#     source("ellenorzes_780.R", encoding = "UTF-8", echo = FALSE)
#   Kb. 1 perc. Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

options(OutDec = ",", width = 150)
sink("ellenorzes_780.txt", split = TRUE)
szor <- function(a, b) a / (1 / b)
olvas <- function(f) {
  if (!file.exists(f)) { cat("\n!!! NINCS MEG:", f, "\n"); return(NULL) }
  cat("\nBeolvasva:", f, "\n"); readRDS(f)
}
tabla <- function(cim, x, fajl = NULL) {
  cat("\n===", cim, "===\n")
  if (is.null(x)) { cat("(nincs)\n"); return(invisible()) }
  if (is.data.frame(x) || is.matrix(x)) print(x, row.names = FALSE, digits = 5) else print(x, digits = 5)
  if (!is.null(fajl) && (is.data.frame(x) || is.matrix(x)))
    write.csv2(as.data.frame(x), paste0("ellenorzes_780_", fajl, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

# ---------------------------------------------------------------------
# 1. 684 – háztartásonkénti kültéri meredekségek regressziója
#    (szöveg: anyagi -0,0012, p 0,982; energia +0,0059, p 0,892;
#     ház -0,080 [-0,131; -0,029], p 0,003)
# ---------------------------------------------------------------------
r684 <- olvas("IDEAL_GAMM_haztartasi_robusztussag_684.rds")
if (!is.null(r684)) {
  tabla("684 – kültéri meredekségek, HC3", r684$HC3_eredmenyek, "684_meredekseg_HC3")
  cat("Háztartások a regresszióban:", nobs(r684$regresszio), "\n")
}

# ---------------------------------------------------------------------
# 2. 685 – a hőmérséklet szintje (a 215-ös általános modelltől való eltérés)
#    (szöveg: anyagi -0,029, p 0,974; energia -0,932, p 0,193;
#     1981 után +1,829 [0,672; 2,987], p 0,002)
# ---------------------------------------------------------------------
r685 <- olvas("IDEAL_GAMM_homersekleti_szint_robusztussag_685.rds")
if (!is.null(r685)) {
  tabla("685 – hőmérsékleti szint, HC3", r685$HC3_eredmenyek, "685_szint_HC3")
  cat("Háztartások:", nobs(r685$regresszio), "| R²:", round(summary(r685$regresszio)$r.squared, 4), "\n")
}

# ---------------------------------------------------------------------
# 3. 686 – az építési kor stabilitása
#    (szöveg: ≥60 nap +1,827; LOO +1,563 és +2,048 között;
#     bootstrap 99,8% pozitív, 95%: 0,756–2,806)
# ---------------------------------------------------------------------
r686 <- olvas("IDEAL_GAMM_epitesi_korszak_stabilitas_686.rds")
if (!is.null(r686)) {
  tabla("686 – leíró (építési kor szerint)", r686$leiro, "686_leiro")
  tabla("686 – teljes minta", r686$teljes_minta, "686_teljes")
  tabla("686 – legalább 60 mérési nap", r686$legalabb_60_nap, "686_60nap")
  loo <- r686$leave_one_out
  if (is.data.frame(loo)) {
    tabla("686 – egyenkénti kihagyás (összefoglaló)", summary(loo))
    write.csv2(loo, "ellenorzes_780_686_loo.csv", row.names = FALSE, fileEncoding = "UTF-8")
  } else tabla("686 – egyenkénti kihagyás", loo)
  b <- r686$bootstrap
  if (is.numeric(b)) {
    cat("\n=== 686 – bootstrap ===\n")
    cat("Ismétlések:", length(b), "| pozitív arány:", round(mean(b > 0), 4),
        "| 95%-os intervallum:", round(quantile(b, c(0.025, 0.975)), 3), "\n")
  } else tabla("686 – bootstrap", b)
}

# ---------------------------------------------------------------------
# 4. 693 – napi gázmodell AR(1)-gyel
#    (szöveg: 48 háztartás, 2198 nap, átlag 45,8 nap; medián 59,6, átlag 81,2 kWh;
#     ρ = 0,2208; 87,0% (R² 0,866); 0 °C +24,4%, 10 °C -19,1%; edf 1,35; hétvége ~4%)
# ---------------------------------------------------------------------
r693 <- olvas("IDEAL_GAMM_napi_gaz_AR1_693.rds")
if (!is.null(r693)) {
  d <- r693$modelladat; m <- r693$modell
  cat("\n=== 693 – minta ===\n")
  cat("Háztartások:", length(unique(d$homeid)), "| napok:", nrow(d),
      "| átlagos nap/háztartás:", round(nrow(d) / length(unique(d$homeid)), 1), "\n")
  kwh <- if ("gaz_kWh" %in% names(d)) d$gaz_kWh else exp(d$log_gaz_kWh)
  cat("Napi fogyasztás medián:", round(median(kwh), 1), "| átlag:", round(mean(kwh), 1), "kWh\n")
  cat("AR(1) ρ:", r693$AR_rho, "\n")
  s <- summary(m)
  cat("Dev. expl.:", round(s$dev.expl / 0.01, 2), "% | korrigált R²:", round(s$r.sq, 4), "\n")
  tabla("693 – simítótábla", s$s.table, "693_simitok")
  tabla("693 – rögzített hatások", s$p.table, "693_rogzitett")
  tabla("693 – hőmérsékleti pontok (5 °C-hoz képest)", r693$homersekleti_pontok, "693_pontok")
  tabla("693 – modell-összehasonlítás", r693$modellosszehasonlitas)
  tabla("693 – reziduális lag-1", r693$rezidualis_lag1)
}

# ---------------------------------------------------------------------
# 5. 694 – a gázmodell érzékenységvizsgálata (8. táblázat)
#    (szöveg: 10%: 30 hh, 27,4 / -20,8; 25%: 48, 24,4 / -19,1;
#     50%: 59, 26,1 / -19,7; 300 kWh nélkül: 47, 24,3 / -18,8)
# ---------------------------------------------------------------------
r694 <- olvas("IDEAL_GAMM_gaz_erzekenyseg_694.rds")
if (!is.null(r694)) {
  tabla("694 – érzékenység", r694$eredmenyek, "694_erzekenyseg")
  tabla("694 – eltérések az alapmodelltől", r694$elteresek)
}

# ---------------------------------------------------------------------
# 6. 695 – háztartásonkénti gázmeredekségek
#    (szöveg: 46/48 negatív; medián -0,050; GAMM 0–5 °C: -0,044;
#     felső kvartilis 12/12 negatív)
# ---------------------------------------------------------------------
r695 <- olvas("IDEAL_GAMM_gaz_haztartasi_meredeksegek_695.rds")
if (!is.null(r695)) {
  hm <- r695$haztartasi_meredeksegek
  if (is.data.frame(hm)) {
    num <- names(hm)[sapply(hm, is.numeric)]
    cat("\n=== 695 – háztartásonkénti meredekségek (numerikus oszlopok összefoglalója) ===\n")
    print(summary(hm[, num, drop = FALSE]))
    mer <- grep("meredek|kulteri|slope", num, value = TRUE)[1]
    if (!is.na(mer)) cat("Oszlop:", mer, "| negatív:", sum(hm[[mer]] < 0, na.rm = TRUE), "/", sum(!is.na(hm[[mer]])),
                         "| medián:", round(median(hm[[mer]], na.rm = TRUE), 4), "\n")
    write.csv2(hm, "ellenorzes_780_695_meredeksegek.csv", row.names = FALSE, fileEncoding = "UTF-8")
  }
  tabla("695 – fogyasztási csoportok", r695$fogyasztasi_csoportok, "695_csoportok")
  tabla("695 – közös GAMM-meredekség", r695$kozos_GAMM_meredekseg)
}

# ---------------------------------------------------------------------
# 7. 696 – a gázelemzés összefoglaló mutatói
# ---------------------------------------------------------------------
f696 <- file.path("IDEAL_GAMM_gaz_eredmenyek_696", "gazfogyasztasi_eredmenyek_696.rds")
r696 <- olvas(f696)
if (!is.null(r696)) tabla("696 – fő mutatók", r696$fomutatok, "696_fomutatok")

cat("\nA 780. R-lépés befejeződött. Minden kiírás: ellenorzes_780.txt\n")
sink()
