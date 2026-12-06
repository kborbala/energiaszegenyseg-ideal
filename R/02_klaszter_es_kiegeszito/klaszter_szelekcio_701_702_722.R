# =====================================================================
# 701, 702 és 722. R-lépés
#   701: Próbák a klaszterek közötti különbségekre (700. lépés változói)
#   702: Négyzetméterre vetített gázfogyasztás (klaszterek, építési kor)
#   722: Bővített szelekciós összevetés: a klaszter- (145), a GAMM- (148)
#        és az általános GAMM-minta (215) a 255-ből kimaradt
#        háztartásokhoz képest, a 721. lépés változóin felül otthonlét,
#        életkor, alapterület, kiegészítő fűtés, gázár, településtípus,
#        a záró kérdőív kitöltése és a két index szerint.
#        Holm-korrekció mintánként.
#
# A 700., 720. és 721. lépés mentett fájljaira épül. Semmit nem ír felül.
# A kódban nincs csillag: a szorzást a szor() függvény végzi.
#
# Futtatás:
#   sink("kimenet_701_702_722.txt", split = TRUE)
#   source("klaszter_szelekcio_701_702_722.R", encoding = "UTF-8", echo = TRUE)
#   sink()
# =====================================================================

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szor <- function(a, b) a / (1 / b)          # a szorozva b-vel
szazalek <- function(x) round(mean(x, na.rm = TRUE) / 0.01, 1)

if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))

# Mentett eredmények
r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
kieg_700          <- r700$kiegeszito |> mutate(homeid = hid(homeid))
klaszter_kieg_700 <- r700$klaszter_kieg |> mutate(homeid = hid(homeid))
minta_148 <- unique(hid(r700$minta_gamm148))
minta_215 <- unique(hid(readRDS("IDEAL_GAMM_kibovitett_215_679.rds")$modelladat$homeid))

kozos_adat_570 <- readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")$adat |>
  mutate(homeid = hid(homeid))

klaszter_adat_701 <- klaszter_kieg_700 |>
  left_join(kozos_adat_570 |> select(homeid, any_of(c("atlag_W", "gaz_5C_kWh", "belteri_hom_C"))),
            by = "homeid") |>
  mutate(A = factor(paste0("A", A_klaszter)),
         B = factor(paste0("B", B_klaszter)))
minta_145 <- unique(klaszter_adat_701$homeid)

stopifnot(nrow(klaszter_adat_701) == 145, length(minta_148) == 148, length(minta_215) == 215)
cat("Klaszterméretek – A:", paste(names(table(klaszter_adat_701$A)), table(klaszter_adat_701$A), collapse = ", "),
    " | B:", paste(names(table(klaszter_adat_701$B)), table(klaszter_adat_701$B), collapse = ", "), "\n")
cat("(A szövegben: A1=12, A2=29, A3=93, A4=11; B1=14, B2=41, B3=90)\n")


# =====================================================================
# 701. Próbák a klaszterek közötti különbségekre
#   Folytonos / sorrendi: Kruskal–Wallis + epszilon² hatásméret
#   Kétértékű: Fisher-féle egzakt próba (szimulált p) + Cramér-V
#   Holm-korrekció modellenként
# =====================================================================

folytonos_701 <- intersect(c("otthon_napkozben_nap", "alapterulet_m2", "egysegar_p_kWh_gas",
                             "otthoni_felnott_szama", "damp_probs_1d_end",
                             "extra_clothes_choice_2g_end", "importance_spend_4b_end"),
                           names(klaszter_adat_701))
ketertekuu_701 <- intersect(c("kiegeszito_futes", "elektromos_takaro", "van_65_feletti", "gazkandallo"),
                            names(klaszter_adat_701))
cat("\nVizsgált folytonos változók:", folytonos_701, "\n")
cat("Vizsgált kétértékű változók:", ketertekuu_701, "\n")

kw_proba <- function(d, valtozo, csop) {
  dd <- d |> filter(!is.na(.data[[valtozo]]))
  k  <- kruskal.test(dd[[valtozo]] ~ dd[[csop]])
  n  <- nrow(dd); g <- length(unique(dd[[csop]]))
  tibble(modell = csop, valtozo = valtozo, proba = "Kruskal–Wallis", n = n,
         hatasmeret = unname((k$statistic - g + 1) / (n - g)), p = k$p.value)
}

fisher_proba <- function(d, valtozo, csop) {
  dd <- d |> filter(!is.na(.data[[valtozo]]))
  tab <- table(dd[[csop]], dd[[valtozo]])
  if (ncol(tab) < 2) {
    return(tibble(modell = csop, valtozo = valtozo, proba = "Fisher", n = nrow(dd),
                  hatasmeret = NA_real_, p = NA_real_))
  }
  set.seed(2026)
  f <- fisher.test(tab, simulate.p.value = TRUE, B = 20000)
  v <- sqrt(suppressWarnings(chisq.test(tab, correct = FALSE)$statistic) /
              (sum(tab) / (1 / (min(dim(tab)) - 1))))
  tibble(modell = csop, valtozo = valtozo, proba = "Fisher", n = nrow(dd),
         hatasmeret = unname(v), p = f$p.value)
}

probak_701 <- bind_rows(lapply(c("A", "B"), function(m) bind_rows(
  lapply(folytonos_701, function(v) kw_proba(klaszter_adat_701, v, m)),
  lapply(ketertekuu_701, function(v) fisher_proba(klaszter_adat_701, v, m))
))) |>
  group_by(modell) |>
  mutate(p_holm = p.adjust(p, method = "holm")) |>
  ungroup() |>
  mutate(hatasmeret = round(hatasmeret, 3), across(c(p, p_holm), ~ signif(.x, 3)))

cat("\n--- 701. PRÓBÁK (hatásméret: KW-nál epszilon², Fishernél Cramér-V) ---\n")
print(as.data.frame(probak_701), row.names = FALSE)

leiro_701 <- function(csop) {
  klaszter_adat_701 |>
    group_by(klaszter = .data[[csop]]) |>
    summarise(n = n(),
              across(all_of(folytonos_701), ~ median(.x, na.rm = TRUE), .names = "{.col}_med"),
              across(all_of(ketertekuu_701), ~ szazalek(.x), .names = "{.col}_pct"),
              .groups = "drop")
}
regi_szel <- options(width = 250)
cat("\n--- 701. A MODELL, LEÍRÓ (medián, illetve %) ---\n"); print(as.data.frame(leiro_701("A")), row.names = FALSE)
cat("\n--- 701. B MODELL, LEÍRÓ (medián, illetve %) ---\n"); print(as.data.frame(leiro_701("B")), row.names = FALSE)
options(regi_szel)

cat("\nB2 vs. többi, napközbeni otthonlét (Wilcoxon):\n")
print(wilcox.test(otthon_napkozben_nap ~ (B == "B2"), data = klaszter_adat_701, exact = FALSE))
cat("A4 vs. többi, napközbeni otthonlét (Wilcoxon):\n")
print(wilcox.test(otthon_napkozben_nap ~ (A == "A4"), data = klaszter_adat_701, exact = FALSE))


# =====================================================================
# 702. Négyzetméterre vetített gázfogyasztás
#   gaz_5C_kWh: 5 °C-ra becsült napi gázfogyasztás (561. lépés)
# =====================================================================

home_702 <- read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE)

gaz_m2_702 <- klaszter_adat_701 |>
  left_join(
    home_702 |>
      transmute(homeid = hid(homeid), build_era, hometype,
                epites_kat = case_when(
                  build_era %in% c("Before 1850", "1850-1899", "1900-1918") ~ "1919 előtt",
                  build_era %in% c("1919-1930", "1931-1944") ~ "1919–1944",
                  build_era %in% c("1945-1964", "1965-1980") ~ "1945–1980",
                  build_era %in% c("1981-1990", "1991-1995", "1996-2001", "2002 or later") ~ "1981 után"),
                epites_kat = factor(epites_kat, levels = c("1919 előtt", "1919–1944", "1945–1980", "1981 után"))),
    by = "homeid"
  ) |>
  mutate(gaz_5C_kWh_m2 = gaz_5C_kWh / alapterulet_m2)

cat("\nÉpítési kategóriák (eredeti → összevont):\n")
print(as.data.frame(count(gaz_m2_702, build_era, epites_kat)), row.names = FALSE)

cat("\n--- 702. GÁZ / m² KLASZTERENKÉNT ---\n")
for (m in c("A", "B")) {
  print(as.data.frame(
    gaz_m2_702 |>
      group_by(klaszter = .data[[m]]) |>
      summarise(n = n(),
                gaz_5C_kWh_med = round(median(gaz_5C_kWh, na.rm = TRUE), 2),
                alapterulet_med = median(alapterulet_m2, na.rm = TRUE),
                gaz_kWh_m2_med = round(median(gaz_5C_kWh_m2, na.rm = TRUE), 3),
                .groups = "drop")), row.names = FALSE)
  cat("Kruskal–Wallis p (gáz/m²):",
      signif(kruskal.test(gaz_m2_702$gaz_5C_kWh_m2, gaz_m2_702[[m]])$p.value, 3), "\n\n")
}

cat("--- 702. ÉPÍTÉSI IDŐSZAK: BELTÉRI HŐMÉRSÉKLET ÉS GÁZ / m² ---\n")
print(as.data.frame(
  gaz_m2_702 |>
    group_by(epites_kat) |>
    summarise(n = n(),
              belteri_hom_med = round(median(belteri_hom_C, na.rm = TRUE), 2),
              alapterulet_med = median(alapterulet_m2, na.rm = TRUE),
              gaz_kWh_m2_med = round(median(gaz_5C_kWh_m2, na.rm = TRUE), 3),
              lakas_pct = szazalek(hometype == "flat"),
              .groups = "drop")), row.names = FALSE)
cat("Kruskal–Wallis p (gáz/m² építési kor szerint):",
    signif(kruskal.test(gaz_5C_kWh_m2 ~ epites_kat, data = gaz_m2_702)$p.value, 3), "\n")

# Melegebb-e az 1981 után épült lakás az alapterület és a lakástípus
# figyelembevételével is, és mennyi gázt használ négyzetméterenként?
m_hom_702 <- lm(belteri_hom_C ~ epites_kat + hometype + log(alapterulet_m2), data = gaz_m2_702)
m_gaz_702 <- lm(log(gaz_5C_kWh_m2) ~ epites_kat + hometype,
                data = gaz_m2_702 |> filter(gaz_5C_kWh_m2 > 0))

hc3 <- function(m) {                        # robusztus (HC3) standard hiba
  X <- model.matrix(m); w <- residuals(m) / (1 - hatvalues(m))
  B <- solve(crossprod(X))
  M <- crossprod(szor(X, w))                # X sorai a w súlyokkal szorozva
  V <- tcrossprod(tcrossprod(B, M), B)      # B M B
  se <- sqrt(diag(V)); b <- coef(m)
  data.frame(becsles = round(b, 4), se_HC3 = round(se, 4),
             p_HC3 = signif(szor(2, pt(-abs(b / se), df = m$df.residual)), 3))
}
cat("\nBeltéri hőmérséklet ~ építési kor + típus + log(alapterület), HC3:\n"); print(hc3(m_hom_702))
cat("N =", nobs(m_hom_702), "\n")
cat("\nlog(gáz/m²) ~ építési kor + típus, HC3:\n"); print(hc3(m_gaz_702))
cat("N =", nobs(m_gaz_702), "\n")

saveRDS(list(probak = probak_701, leiro_A = leiro_701("A"), leiro_B = leiro_701("B"),
             gaz_m2 = gaz_m2_702, hom_regresszio = hc3(m_hom_702), gaz_regresszio = hc3(m_gaz_702)),
        "IDEAL_klaszter_probak_701_702.rds")


# =====================================================================
# 722. Bővített szelekciós összevetés
# =====================================================================

home_721 <- readRDS("IDEAL_szelekcio_721.rds")$adat
index_720 <- readRDS("IDEAL_additiv_index_720.rds")$indexek |>
  select(homeid, anyagi_eredeti, energia_eredeti)

szel_722 <- home_721 |>
  left_join(kieg_700 |> select(homeid, any_of(c(
    "otthon_napkozben_nap", "van_65_feletti", "van_5_alatti", "alapterulet_m2",
    "kiegeszito_futes", "elektromos_takaro", "egysegar_p_kWh_gas", "varosi_videki"))),
    by = "homeid") |>
  left_join(index_720, by = "homeid") |>
  mutate(nagyvarosi = as.numeric(varosi_videki) == 1,
         zaro_kerdoiv = !is.na(energia_eredeti))
stopifnot(nrow(szel_722) == 255)

valtozok_722 <- tribble(
  ~valtozo,               ~cimke,                                   ~tipus,
  "jovedelmi_sav",        "Jövedelmi sáv (1–15)",                   "szam",
  "median_alatt",         "Ekvivalált jövedelem medián alatt",      "log",
  "letszam",              "Létszám",                                "szam",
  "egyszemelyes",         "Egyszemélyes háztartás",                 "log",
  "haz",                  "Ház (nem lakás)",                        "log",
  "epites_kat",           "Építési időszak",                        "kat",
  "otthon_napkozben_nap", "Napközben otthon (nap/hét)",             "szam",
  "van_65_feletti",       "Van 65 év feletti lakó",                 "log",
  "van_5_alatti",         "Van 5 év alatti lakó",                   "log",
  "alapterulet_m2",       "Alapterület (m²)",                       "szam",
  "kiegeszito_futes",     "Van kiegészítő fűtés",                   "log",
  "elektromos_takaro",    "Van elektromos takaró",                  "log",
  "egysegar_p_kWh_gas",   "Gáz egységár (penny/kWh)",               "szam",
  "nagyvarosi",           "Nagyvárosi terület (1. kategória)",      "log",
  "zaro_kerdoiv",         "Kitöltötte a záró kérdőívet",            "log",
  "anyagi_eredeti",       "Anyagi index",                           "szam",
  "energia_eredeti",      "Energiaindex (ahol van)",                "szam"
) |> filter(valtozo %in% names(szel_722))

hianyzo_722 <- setdiff(c("otthon_napkozben_nap", "van_65_feletti", "alapterulet_m2",
                         "kiegeszito_futes", "egysegar_p_kWh_gas", "nagyvarosi"), names(szel_722))
if (length(hianyzo_722)) cat("FIGYELEM, nem található változók:", hianyzo_722, "\n")

osszevet_722 <- function(ids, nev) {
  d <- szel_722 |> mutate(bent = homeid %in% ids)
  bind_rows(lapply(seq_len(nrow(valtozok_722)), function(i) {
    v <- valtozok_722$valtozo[i]; tp <- valtozok_722$tipus[i]
    x <- d[[v]]; b <- x[d$bent]; k <- x[!d$bent]
    if (tp == "szam") {
      ert_b <- as.character(round(median(b, na.rm = TRUE), 2))
      ert_k <- as.character(round(median(k, na.rm = TRUE), 2))
      p <- if (sum(!is.na(b)) > 1 && sum(!is.na(k)) > 1)
        wilcox.test(b, k, exact = FALSE)$p.value else NA_real_
    } else if (tp == "log") {
      ert_b <- paste0(szazalek(b), "%"); ert_k <- paste0(szazalek(k), "%")
      tb <- table(d$bent, x)
      p <- if (all(dim(tb) == 2)) fisher.test(tb)$p.value else NA_real_
    } else {
      ep <- function(z) paste0(names(table(z)), ": ", round(prop.table(table(z)) / 0.01, 0), "%", collapse = "; ")
      ert_b <- ep(b); ert_k <- ep(k)
      p <- fisher.test(table(d$bent, x), simulate.p.value = TRUE, B = 20000)$p.value
    }
    tibble(minta = nev, valtozo = valtozok_722$cimke[i],
           n_bent = sum(!is.na(b)), n_kimaradt = sum(!is.na(k)),
           bent = ert_b, kimaradt = ert_k, p = p)
  })) |>
    mutate(p_holm = p.adjust(p, method = "holm"),
           across(c(p, p_holm), ~ signif(.x, 3)))
}

set.seed(722)
szelekcio_722 <- bind_rows(
  osszevet_722(minta_145, "Klaszter (145)"),
  osszevet_722(minta_148, "GAMM (148)"),
  osszevet_722(minta_215, "Általános GAMM (215)")
)

cat("\n--- 722. BŐVÍTETT SZELEKCIÓS ÖSSZEVETÉS (bent vs. kimaradt a 255-ből) ---\n")
cat("(számszerű változók: medián, Wilcoxon; kétértékűek: %, Fisher; építési időszak: szimulált Fisher;\n",
    " p_holm: Holm-korrekció mintánként)\n")
regi_szel <- options(width = 250)
for (mn in unique(szelekcio_722$minta)) {
  cat("\n", mn, "\n")
  print(as.data.frame(szelekcio_722 |> filter(minta == mn) |> select(-minta)),
        row.names = FALSE, right = FALSE)
}
options(regi_szel)

write.csv2(szelekcio_722, "IDEAL_szelekcio_bovitett_722.csv", row.names = FALSE)
saveRDS(list(adat = szel_722, tabla = szelekcio_722), "IDEAL_szelekcio_bovitett_722.rds")

cat("\nA 701., 702. és 722. R-lépés befejeződött.\n")
