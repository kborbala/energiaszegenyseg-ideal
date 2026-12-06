# =====================================================================
# 723–724. R-lépés – Fűtéskorlátozás vagy kevés otthonlét?
#   723: Az A modell klasztereinek beltéri hőmérséklete (külső
#        ellenőrzés: az A modellben nem szerepelt a beltéri hőmérséklet)
#   724: Fűtött órák klaszterenként a fűtési előremenő csőhőmérőkből
#        (a 703. lépés napi adataiból), plusz a magas küszöbök listája
# Semmit nem ír felül. Csillag nincs benne.
#
# A 724. részhez a 703. lépés adatai kellenek. Ha az R-munkamenetben
# még megvan a haz_alap_703 (vagy a napi_alap_703), azt használja.
# Ha nincs, a csőfájlokat újra beolvassa, ehhez a sensor_path kell
# (ugyanaz, mint a 703. futtatásnál), és ez hosszabb ideig tart.
# =====================================================================

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szazalek <- function(x) round(mean(x, na.rm = TRUE) / 0.01, 1)

r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
klaszter_723 <- r700$klaszter_kieg |>
  mutate(homeid = hid(homeid),
         A = factor(paste0("A", A_klaszter)),
         B = factor(paste0("B", B_klaszter))) |>
  select(homeid, A, B, any_of("otthon_napkozben_nap"))
stopifnot(nrow(klaszter_723) == 145)


# =====================================================================
# 723. Az A modell klasztereinek beltéri hőmérséklete
#   belteri_hom_C: téli (dec–feb) havi átlagok átlaga, nappali
#   hideg_18_pct: a 18 °C alatti órák aránya (havonta számolva, átlagolva)
# =====================================================================

belteri_723 <- readRDS("belteri_profil_568.rds") |>
  mutate(homeid = hid(homeid)) |>
  select(homeid, any_of(c("belteri_hom_C", "median_hom_C", "hideg_18_pct")))

kl_bel_723 <- klaszter_723 |> left_join(belteri_723, by = "homeid")
cat("Beltéri adattal:", sum(!is.na(kl_bel_723$belteri_hom_C)), "háztartás a 145-ből\n")

cat("\n--- 723. BELTÉRI HŐMÉRSÉKLET AZ A MODELL KLASZTEREIBEN ---\n")
print(as.data.frame(
  kl_bel_723 |>
    group_by(A) |>
    summarise(n = n(),
              belteri_hom_med = round(median(belteri_hom_C, na.rm = TRUE), 2),
              belteri_hom_also_kvartilis = round(quantile(belteri_hom_C, 0.25, na.rm = TRUE), 2),
              belteri_hom_felso_kvartilis = round(quantile(belteri_hom_C, 0.75, na.rm = TRUE), 2),
              hideg_18_pct_med = round(median(hideg_18_pct, na.rm = TRUE), 1),
              otthon_napkozben_med = median(otthon_napkozben_nap, na.rm = TRUE),
              .groups = "drop")), row.names = FALSE)

cat("\nKruskal–Wallis, A modell – beltéri átlag: p =",
    signif(kruskal.test(belteri_hom_C ~ A, data = kl_bel_723)$p.value, 3),
    " | 18 °C alatti órák: p =",
    signif(kruskal.test(hideg_18_pct ~ A, data = kl_bel_723)$p.value, 3), "\n")

egy_vs_tobbi <- function(d, valtozo, csop, szint) {
  x <- d[[valtozo]]; g <- d[[csop]] == szint
  w <- wilcox.test(x[g], x[!g], exact = FALSE)
  data.frame(csoport = szint, valtozo = valtozo,
             csoport_med = round(median(x[g], na.rm = TRUE), 2),
             tobbi_med = round(median(x[!g], na.rm = TRUE), 2),
             p = signif(w$p.value, 3))
}
cat("\nA4 és A2 a többiekhez képest (Wilcoxon):\n")
print(bind_rows(
  egy_vs_tobbi(kl_bel_723, "belteri_hom_C", "A", "A4"),
  egy_vs_tobbi(kl_bel_723, "hideg_18_pct", "A", "A4"),
  egy_vs_tobbi(kl_bel_723, "belteri_hom_C", "A", "A2"),
  egy_vs_tobbi(kl_bel_723, "hideg_18_pct", "A", "A2")
), row.names = FALSE)

cat("\nÖsszefügg-e a napközbeni otthonlét a beltéri hőmérséklettel? (Spearman, 145)\n")
print(cor.test(kl_bel_723$otthon_napkozben_nap, kl_bel_723$belteri_hom_C,
               method = "spearman", exact = FALSE))

cat("\n(Csak tájékoztatásul, NEM független ellenőrzés, mert a B modellben\n",
    " a beltéri hőmérséklet is klaszterező változó volt:)\n")
print(as.data.frame(
  kl_bel_723 |>
    group_by(B) |>
    summarise(n = n(),
              belteri_hom_med = round(median(belteri_hom_C, na.rm = TRUE), 2),
              hideg_18_pct_med = round(median(hideg_18_pct, na.rm = TRUE), 1),
              .groups = "drop")), row.names = FALSE)


# =====================================================================
# 724. Fűtött órák klaszterenként (csőhőmérők)
# =====================================================================

kezdet_703 <- as.POSIXct("2017-11-01 00:00:00", tz = "UTC")
veg_703    <- as.POSIXct("2018-04-01 00:00:00", tz = "UTC")

feldolgoz_703 <- function(fajl, also_hatar = 30) {
  x <- read_csv(fajl, col_names = c("ido", "ertek"),
                col_types = cols(ido = col_datetime(), ertek = col_double()),
                progress = FALSE)
  x <- x |> filter(ido >= kezdet_703, ido < veg_703, !is.na(ertek))
  if (nrow(x) < 1000) return(NULL)
  x |>
    mutate(t5 = as.POSIXct(floor(as.numeric(ido) / 300) / (1 / 300), origin = "1970-01-01", tz = "UTC"),
           hom = ertek / 10) |>
    group_by(t5) |>
    summarise(hom = mean(hom), .groups = "drop") |>
    mutate(
      homeid = hid(str_extract(basename(fajl), "home\\d+")),
      kuszob = max(also_hatar, quantile(hom, 0.10, na.rm = TRUE) + 10),
      futes  = hom >= kuszob,
      datum  = as.Date(format(t5, tz = "Europe/London")),
      ora    = as.integer(format(t5, "%H", tz = "Europe/London")) +
               as.integer(format(t5, "%M", tz = "Europe/London")) / 60,
      hetvege = format(t5, "%u", tz = "Europe/London") %in% c("6", "7")
    )
}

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
    filter(n5 >= 0.75 / (1 / 288)) |>
    mutate(elso_futes_ora = ifelse(is.finite(elso_futes_ora), elso_futes_ora, NA))
}

if (!exists("napi_alap_703")) {
  if (!exists("sensor_path") || !dir.exists(sensor_path)) {
    stop("Nincs napi_alap_703 a környezetben: add meg a sensor_path-t (mint a 703. lépésnél), és futtasd újra.")
  }
  cso_fajlok <- list.files(sensor_path, pattern = "central-heating-flow",
                           recursive = TRUE, full.names = TRUE)
  cso_fajlok <- cso_fajlok[hid(str_extract(basename(cso_fajlok), "home\\d+")) %in% klaszter_723$homeid]
  cat("\nBeolvasandó csőhőmérő-fájlok (klasztermintából):", length(cso_fajlok), "\n")
  napi_alap_703 <- bind_rows(lapply(seq_along(cso_fajlok), function(i) {
    if (i %% 10 == 0) cat("  ", i, "/", length(cso_fajlok), "\n")
    d <- feldolgoz_703(cso_fajlok[i])
    if (is.null(d)) NULL else napi_703(d)
  }))
}

# Háztartásszint: a teljes időszak átlagai, valamint hétköznap és hétvége
haz_724 <- napi_alap_703 |>
  group_by(homeid) |>
  summarise(
    napok = n(),
    kuszob = first(kuszob),
    futott_ora_nap = mean(futott_ora_osszes),
    futott_ora_reggel = mean(futott_ora_reggel),
    futott_ora_napkozb_hetkoznap = mean(futott_ora_napkozb[!hetvege]),
    futott_ora_este = mean(futott_ora_este),
    elso_futes_ora_hetkoznap = median(elso_futes_ora[!hetvege], na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(napok >= 30)

kl_futes_724 <- klaszter_723 |>
  inner_join(haz_724, by = "homeid") |>
  left_join(belteri_723, by = "homeid")
cat("\nKlasztermintából csőadattal (legalább 30 nap):", nrow(kl_futes_724), "háztartás\n")

valt_724 <- c("futott_ora_nap", "futott_ora_reggel", "futott_ora_napkozb_hetkoznap",
              "futott_ora_este", "elso_futes_ora_hetkoznap")

for (m in c("A", "B")) {
  cat("\n--- 724.", m, "MODELL: FŰTÖTT ÓRÁK NAPONTA (medián) ---\n")
  print(as.data.frame(
    kl_futes_724 |>
      group_by(klaszter = .data[[m]]) |>
      summarise(n = n(), across(all_of(valt_724), ~ round(median(.x, na.rm = TRUE), 2)),
                .groups = "drop")), row.names = FALSE)
  kw <- sapply(valt_724, function(v) kruskal.test(kl_futes_724[[v]], kl_futes_724[[m]])$p.value)
  cat("Kruskal–Wallis p (Holm-korrigált):\n")
  print(signif(p.adjust(kw, method = "holm"), 3))
}

cat("\nA4 és B2 a többiekhez képest (Wilcoxon, nem korrigált):\n")
print(bind_rows(
  lapply(valt_724, function(v) egy_vs_tobbi(kl_futes_724, v, "A", "A4")),
  lapply(valt_724, function(v) egy_vs_tobbi(kl_futes_724, v, "B", "B2"))
), row.names = FALSE)

cat("\nFűtött órák és napközbeni otthonlét (Spearman):\n")
print(cor.test(kl_futes_724$otthon_napkozben_nap, kl_futes_724$futott_ora_nap,
               method = "spearman", exact = FALSE))
cat("\nFűtött órák és beltéri átlaghőmérséklet (Spearman):\n")
print(cor.test(kl_futes_724$futott_ora_nap, kl_futes_724$belteri_hom_C,
               method = "spearman", exact = FALSE))

# A magas (legalább 50 °C-os) küszöbű háztartások ellenőrzése
cat("\n--- MAGAS FŰTÉSI KÜSZÖBÖK (legalább 50 °C) ---\n")
magas_724 <- napi_alap_703 |>
  group_by(homeid) |>
  summarise(kuszob = first(kuszob), napok = n(),
            futott_ora_nap = round(mean(futott_ora_osszes), 2),
            nap_futes_nelkul_pct = szazalek(futott_ora_osszes == 0),
            .groups = "drop") |>
  filter(kuszob >= 50) |>
  left_join(klaszter_723 |> select(homeid, A, B), by = "homeid")
print(as.data.frame(magas_724), row.names = FALSE)
cat("Összes háztartás a csőadatban:", n_distinct(napi_alap_703$homeid),
    " | ebből legalább 50 °C-os küszöbbel:", nrow(magas_724), "\n")

saveRDS(list(belteri = kl_bel_723, futes = kl_futes_724, magas_kuszob = magas_724),
        "IDEAL_klaszter_futes_723_724.rds")
cat("\nA 723–724. R-lépés befejeződött.\n")
