# =====================================================================
# 701–703. R-lépés – Kiegészítő elemzések a 700. lépés változóival
#   701: Próbák a klaszterek közötti különbségekre
#   702: Négyzetméterre vetített gázfogyasztás (klaszterek, építési kor)
#   703: Fűtésidőzítés a fűtési előremenő csőhőmérőkből (hétköznap/hétvége)
# A 700. lépésre épül. Semmit nem ír felül.
# =====================================================================

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))

# A 700. lépés eredményei (ha nincsenek a környezetben, fájlból)
if (!exists("kieg_700") || !exists("klaszter_kieg_700") || !exists("minta_gamm148")) {
  r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
  kieg_700          <- r700$kiegeszito
  klaszter_kieg_700 <- r700$klaszter_kieg
  minta_gamm148     <- r700$minta_gamm148
}

# A klaszterminta fogyasztási és beltéri változói (570. lépés)
if (!exists("kozos_adat_570")) {
  kozos_adat_570 <- readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")$adat
}

klaszter_adat_701 <- klaszter_kieg_700 |>
  left_join(
    kozos_adat_570 |>
      mutate(homeid = hid(homeid)) |>
      select(homeid, atlag_W, gaz_5C_kWh, belteri_hom_C),
    by = "homeid"
  ) |>
  mutate(
    A = factor(paste0("A", A_klaszter)),
    B = factor(paste0("B", B_klaszter))
  )

stopifnot(nrow(klaszter_adat_701) == 145)


# =====================================================================
# 701. Próbák a klaszterek közötti különbségekre
# Folytonos / sorrendi változók: Kruskal–Wallis + epszilon² hatásméret
# Kétértékű változók: Fisher-féle egzakt próba (szimulált p-érték)
# Többszörös tesztelés: Holm-korrekció modellenként
# =====================================================================

folytonos_701 <- c("otthon_napkozben_nap", "alapterulet_m2", "egysegar_p_kWh_gas",
                   "otthoni_felnott_szama", "damp_probs_1d_end",
                   "extra_clothes_choice_2g_end", "importance_spend_4b_end")
ketertekuu_701 <- c("kiegeszito_futes", "elektromos_takaro", "van_65_feletti",
                   "gazkandallo")
folytonos_701  <- intersect(folytonos_701, names(klaszter_adat_701))
ketertekuu_701 <- intersect(ketertekuu_701, names(klaszter_adat_701))

kw_proba <- function(d, valtozo, csop) {
  dd <- d |> filter(!is.na(.data[[valtozo]]))
  k  <- kruskal.test(dd[[valtozo]] ~ dd[[csop]])
  n  <- nrow(dd)
  tibble(
    modell = csop, valtozo = valtozo, proba = "Kruskal–Wallis", n = n,
    statisztika = unname(k$statistic),
    hatasmeret = unname((k$statistic - length(unique(dd[[csop]])) + 1) / (n - length(unique(dd[[csop]])))),
    p = k$p.value
  )
}

fisher_proba <- function(d, valtozo, csop) {
  dd <- d |> filter(!is.na(.data[[valtozo]]))
  tab <- table(dd[[csop]], dd[[valtozo]])
  if (ncol(tab) < 2) {
    return(tibble(modell = csop, valtozo = valtozo, proba = "Fisher",
                  n = nrow(dd), statisztika = NA_real_, hatasmeret = NA_real_, p = NA_real_))
  }
  set.seed(2026)
  f <- fisher.test(tab, simulate.p.value = TRUE, B = 20000)
  cramer_v <- sqrt(suppressWarnings(chisq.test(tab, correct = FALSE)$statistic) /
                     (sum(tab) * (min(dim(tab)) - 1)))
  tibble(modell = csop, valtozo = valtozo, proba = "Fisher", n = nrow(dd),
         statisztika = NA_real_, hatasmeret = unname(cramer_v), p = f$p.value)
}

probak_701 <- bind_rows(
  lapply(c("A", "B"), function(m) {
    bind_rows(
      lapply(folytonos_701, function(v) kw_proba(klaszter_adat_701, v, m)),
      lapply(ketertekuu_701, function(v) fisher_proba(klaszter_adat_701, v, m))
    )
  })
) |>
  group_by(modell) |>
  mutate(p_holm = p.adjust(p, method = "holm")) |>
  ungroup() |>
  mutate(across(c(statisztika, hatasmeret), ~ round(.x, 3)),
         across(c(p, p_holm), ~ signif(.x, 3)))

cat("\n--- 701. PRÓBÁK (hatásméret: KW-nál epszilon², Fishernél Cramér-V) ---\n")
print(probak_701, n = Inf, width = Inf)

# Leíró táblák a próbák mellé
leiro_701 <- function(csop) {
  klaszter_adat_701 |>
    group_by(.data[[csop]]) |>
    summarise(
      n = n(),
      across(all_of(folytonos_701), ~ median(.x, na.rm = TRUE), .names = "{.col}_med"),
      across(all_of(ketertekuu_701), ~ round(100 * mean(.x, na.rm = TRUE), 1), .names = "{.col}_pct"),
      .groups = "drop"
    )
}
cat("\n--- A MODELL, LEÍRÓ ---\n"); print(leiro_701("A"), width = Inf)
cat("\n--- B MODELL, LEÍRÓ ---\n"); print(leiro_701("B"), width = Inf)

# Célzott összevetés: az A4 a többi alacsony fogyasztású (A2) csoporthoz,
# illetve a B2 a többiekhez az otthonlét szerint
cat("\nB2 vs. többi, otthon napközben (Wilcoxon):\n")
print(wilcox.test(otthon_napkozben_nap ~ (B == "B2"), data = klaszter_adat_701, exact = FALSE))


# =====================================================================
# 702. Négyzetméterre vetített gázfogyasztás
# gaz_5C_kWh: 5 °C-ra becsült napi gázfogyasztás (561. lépés)
# =====================================================================

home_702 <- if (exists("home_700")) home_700 else {
  if (!exists("metadata_path")) stop("Futtasd előbb a 700. lépés 0. pontját (metadata_path).")
  read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE)
}

epites_kat_702 <- function(x) {
  ev <- suppressWarnings(as.numeric(str_extract(x, "\\d{4}")))
  ev <- ifelse(str_detect(x, regex("before", ignore_case = TRUE)), ev - 1, ev)
  case_when(
    is.na(ev)  ~ NA_character_,
    ev < 1919  ~ "1919 előtt",
    ev < 1945  ~ "1919–1944",
    ev < 1981  ~ "1945–1980",
    TRUE       ~ "1981 után"
  )
}

gaz_m2_702 <- klaszter_adat_701 |>
  left_join(
    home_702 |>
      transmute(homeid = hid(homeid), build_era, hometype,
                epites_kat = factor(epites_kat_702(build_era),
                                    levels = c("1919 előtt", "1919–1944", "1945–1980", "1981 után"))),
    by = "homeid"
  ) |>
  mutate(gaz_5C_kWh_m2 = gaz_5C_kWh / alapterulet_m2)

cat("\nAz építési kategóriák ellenőrzése (eredeti → összevont):\n")
print(count(gaz_m2_702, build_era, epites_kat), n = Inf)

cat("\n--- 702. GÁZ / m² KLASZTERENKÉNT ---\n")
for (m in c("A", "B")) {
  print(
    gaz_m2_702 |>
      group_by(.data[[m]]) |>
      summarise(n = n(),
                gaz_5C_kWh_med = median(gaz_5C_kWh, na.rm = TRUE),
                alapterulet_med = median(alapterulet_m2, na.rm = TRUE),
                gaz_kWh_m2_med = round(median(gaz_5C_kWh_m2, na.rm = TRUE), 3),
                .groups = "drop")
  )
  print(kruskal.test(gaz_5C_kWh_m2 ~ gaz_m2_702[[m]], data = gaz_m2_702))
}

cat("\n--- 702. ÉPÍTÉSI IDŐSZAK: BELTÉRI HŐMÉRSÉKLET ÉS GÁZ / m² ---\n")
print(
  gaz_m2_702 |>
    group_by(epites_kat) |>
    summarise(n = n(),
              belteri_hom_med = round(median(belteri_hom_C, na.rm = TRUE), 2),
              alapterulet_med = median(alapterulet_m2, na.rm = TRUE),
              gaz_kWh_m2_med = round(median(gaz_5C_kWh_m2, na.rm = TRUE), 3),
              lakas_pct = round(100 * mean(hometype == "flat", na.rm = TRUE), 1),
              .groups = "drop")
)
print(kruskal.test(gaz_5C_kWh_m2 ~ epites_kat, data = gaz_m2_702))

# Egyszerű ellenőrző regresszió: melegebb-e az 1981 után épült lakás
# akkor is, ha az alapterületet és a lakástípust figyelembe vesszük,
# és több vagy kevesebb gázt használ-e négyzetméterenként.
m_hom_702 <- lm(belteri_hom_C ~ epites_kat + hometype + log(alapterulet_m2), data = gaz_m2_702)
m_gaz_702 <- lm(log(gaz_5C_kWh_m2) ~ epites_kat + hometype, data = gaz_m2_702 |> filter(gaz_5C_kWh_m2 > 0))

hc3 <- function(m) {
  X <- model.matrix(m); e <- residuals(m); h <- hatvalues(m)
  V <- solve(crossprod(X)) %*% crossprod(X * (e / (1 - h))) %*% solve(crossprod(X))
  se <- sqrt(diag(V)); b <- coef(m)
  data.frame(becsles = round(b, 4), se_HC3 = round(se, 4),
             p_HC3 = signif(2 * pt(-abs(b / se), df = m$df.residual), 3))
}
cat("\nBeltéri hőmérséklet ~ építési kor + típus + log(alapterület), HC3:\n"); print(hc3(m_hom_702))
cat("N =", nobs(m_hom_702), "\n")
cat("\nlog(gáz/m²) ~ építési kor + típus, HC3:\n"); print(hc3(m_gaz_702))
cat("N =", nobs(m_gaz_702), "\n")


# =====================================================================
# 703. Fűtésidőzítés a fűtési előremenő csőhőmérőkből
# Nyers 12 másodperces adat, fejléc nélkül: időbélyeg (UTC), érték
# (tized °C). A fűtési időszak: 2017-11-01 – 2018-03-31.
# Egy 5 perces szakaszt fűtöttnek tekintünk, ha az előremenő cső
# átlaghőmérséklete legalább max(30 °C; a háztartás saját téli
# 10. percentilise + 10 °C). Érzékenységvizsgálat: 35 °C-os alsó határ.
# =====================================================================

stopifnot(exists("sensor_path"), dir.exists(sensor_path))

cso_fajlok_703 <- list.files(sensor_path, pattern = "central-heating-flow",
                             recursive = TRUE, full.names = TRUE)
cso_fajlok_703 <- cso_fajlok_703[hid(str_extract(basename(cso_fajlok_703), "home\\d+")) %in% minta_gamm148]
cat("\nBeolvasandó csőhőmérő-fájlok:", length(cso_fajlok_703), "\n")

kezdet_703 <- as.POSIXct("2017-11-01 00:00:00", tz = "UTC")
veg_703    <- as.POSIXct("2018-04-01 00:00:00", tz = "UTC")

feldolgoz_703 <- function(fajl, also_hatar = 30) {
  x <- read_csv(fajl, col_names = c("ido", "ertek"),
                col_types = cols(ido = col_datetime(), ertek = col_double()),
                progress = FALSE)
  x <- x |> filter(ido >= kezdet_703, ido < veg_703, !is.na(ertek))
  if (nrow(x) < 1000) return(NULL)
  x |>
    mutate(t5 = as.POSIXct(floor(as.numeric(ido) / 300) * 300, origin = "1970-01-01", tz = "UTC"),
           hom = ertek / 10) |>
    group_by(t5) |>
    summarise(hom = mean(hom), .groups = "drop") |>
    mutate(
      homeid = hid(str_extract(basename(fajl), "home\\d+")),
      kuszob = max(also_hatar, quantile(hom, 0.10, na.rm = TRUE) + 10),
      futes  = hom >= kuszob,
      helyi  = as.POSIXct(format(t5, tz = "Europe/London"), tz = "Europe/London"),
      datum  = as.Date(format(t5, tz = "Europe/London")),
      ora    = as.integer(format(t5, "%H", tz = "Europe/London")) +
               as.integer(format(t5, "%M", tz = "Europe/London")) / 60,
      hetvege = format(t5, "%u", tz = "Europe/London") %in% c("6", "7")
    )
}

# Napi mutatók: első fűtési időpont 4 óra után, fűtött órák napszakonként
napi_703 <- function(d) {
  d |>
    group_by(homeid, datum, hetvege) |>
    summarise(
      n5 = n(),
      kuszob = first(kuszob),
      elso_futes_ora = suppressWarnings(min(ora[futes & ora >= 4])),
      futott_ora_osszes  = sum(futes) / 12,
      futott_ora_reggel  = sum(futes & ora >= 5  & ora < 10) / 12,
      futott_ora_napkozb = sum(futes & ora >= 10 & ora < 17) / 12,
      futott_ora_este    = sum(futes & ora >= 17 & ora < 23) / 12,
      .groups = "drop"
    ) |>
    filter(n5 >= 0.75 * 288) |>      # legalább 75%-os napi lefedettség
    mutate(elso_futes_ora = ifelse(is.finite(elso_futes_ora), elso_futes_ora, NA))
}

eredmeny_703 <- lapply(seq_along(cso_fajlok_703), function(i) {
  if (i %% 10 == 0) cat("  ", i, "/", length(cso_fajlok_703), "\n")
  d <- feldolgoz_703(cso_fajlok_703[i], also_hatar = 30)
  if (is.null(d)) return(NULL)
  d35 <- d |> mutate(kuszob = pmax(kuszob, 35), futes = hom >= kuszob)
  list(alap = napi_703(d), erz35 = napi_703(d35))
})
eredmeny_703 <- Filter(Negate(is.null), eredmeny_703)

napi_alap_703  <- bind_rows(lapply(eredmeny_703, `[[`, "alap"))
napi_erz35_703 <- bind_rows(lapply(eredmeny_703, `[[`, "erz35"))

cat("\nHáztartások napi adattal:", n_distinct(napi_alap_703$homeid),
    " | napok:", nrow(napi_alap_703), "\n")
cat("A háztartási küszöbök eloszlása (°C):\n")
print(summary(distinct(napi_alap_703, homeid, kuszob)$kuszob))

# Háztartásszintű hétköznap/hétvége összevetés
haz_703 <- function(napi) {
  napi |>
    group_by(homeid, hetvege) |>
    summarise(
      napok = n(),
      elso_futes_ora = median(elso_futes_ora, na.rm = TRUE),
      futott_ora_osszes  = mean(futott_ora_osszes),
      futott_ora_reggel  = mean(futott_ora_reggel),
      futott_ora_napkozb = mean(futott_ora_napkozb),
      futott_ora_este    = mean(futott_ora_este),
      .groups = "drop"
    ) |>
    pivot_wider(names_from = hetvege, values_from = -c(homeid, hetvege),
                names_glue = "{.value}_{ifelse(hetvege, 'hetvege', 'hetkoznap')}") |>
    filter(napok_hetkoznap >= 15, napok_hetvege >= 6)
}

haz_alap_703  <- haz_703(napi_alap_703)
haz_erz35_703 <- haz_703(napi_erz35_703)

paros_703 <- function(h, cimke) {
  valt <- c("elso_futes_ora", "futott_ora_osszes", "futott_ora_reggel",
            "futott_ora_napkozb", "futott_ora_este")
  bind_rows(lapply(valt, function(v) {
    a <- h[[paste0(v, "_hetkoznap")]]; b <- h[[paste0(v, "_hetvege")]]
    ok <- !is.na(a) & !is.na(b)
    w <- wilcox.test(b[ok], a[ok], paired = TRUE, exact = FALSE)
    tibble(valtozat = cimke, valtozo = v, n_haztartas = sum(ok),
           hetkoznap_med = round(median(a[ok]), 2),
           hetvege_med   = round(median(b[ok]), 2),
           kulonbseg_med = round(median(b[ok] - a[ok]), 2),
           p = signif(w$p.value, 3))
  }))
}

cat("\n--- 703. HÉTKÖZNAP vs. HÉTVÉGE (páros Wilcoxon, háztartásszint) ---\n")
print(bind_rows(paros_703(haz_alap_703, "alap (30 °C)"),
                paros_703(haz_erz35_703, "35 °C")), n = Inf, width = Inf)

# Az A4 és a többi klaszter, valamint az otthonlét szerint
klaszter_futes_703 <- haz_alap_703 |>
  inner_join(klaszter_adat_701 |> select(homeid, A, B, otthon_napkozben_nap), by = "homeid") |>
  mutate(
    hetvegi_tobblet_napkozb = futott_ora_napkozb_hetvege - futott_ora_napkozb_hetkoznap,
    hetvegi_tobblet_osszes  = futott_ora_osszes_hetvege  - futott_ora_osszes_hetkoznap
  )

cat("\nKlasztermintából csőadattal:", nrow(klaszter_futes_703), "háztartás\n")
for (m in c("A", "B")) {
  print(
    klaszter_futes_703 |>
      group_by(.data[[m]]) |>
      summarise(n = n(),
                futott_ora_hetkoznap_med = round(median(futott_ora_osszes_hetkoznap), 2),
                futott_ora_hetvege_med   = round(median(futott_ora_osszes_hetvege), 2),
                napkozbeni_hetvegi_tobblet_med = round(median(hetvegi_tobblet_napkozb), 2),
                .groups = "drop"),
    width = Inf
  )
}

cat("\nOtthonlét és hétvégi napközbeni fűtési többlet (Spearman):\n")
print(cor.test(klaszter_futes_703$otthon_napkozben_nap,
               klaszter_futes_703$hetvegi_tobblet_napkozb,
               method = "spearman", exact = FALSE))

# Egy háztartás ellenőrző ábrája: a küszöb ésszerűségének szemrevételezése
pelda_703 <- feldolgoz_703(cso_fajlok_703[1])
if (!is.null(pelda_703)) {
  egy_het <- pelda_703 |> filter(datum >= as.Date("2018-01-15"), datum < as.Date("2018-01-22"))
  plot(egy_het$helyi, egy_het$hom, type = "l",
       main = paste("Fűtési előremenő cső –", pelda_703$homeid[1]),
       xlab = "", ylab = "°C")
  abline(h = pelda_703$kuszob[1], col = "red", lty = 2)
}

# Mentés
saveRDS(
  list(probak = probak_701, gaz_m2 = gaz_m2_702,
       hom_regresszio = hc3(m_hom_702), gaz_regresszio = hc3(m_gaz_702),
       napi_alap = napi_alap_703, napi_erz35 = napi_erz35_703,
       haz_alap = haz_alap_703, haz_erz35 = haz_erz35_703,
       klaszter_futes = klaszter_futes_703),
  "IDEAL_kiegeszito_elemzesek_701_703.rds"
)
cat("\nA 701–703. R-lépés befejeződött.\n")
