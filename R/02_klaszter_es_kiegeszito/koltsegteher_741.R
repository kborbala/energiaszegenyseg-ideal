# =====================================================================
# 741. R-lépés – Gázköltség a jövedelemhez képest (közelítő költségteher)
#   és a Meyer-féle három dimenzió közelítése a saját adatokon
#
#   Éves gázfogyasztás: a klaszterezésnél becsült háztartási gázmodellből
#     (napi kWh = alfa + béta · fűtési foknap, foknap = max(0; 15 − T)),
#     egy teljes évre (2017.04.01–2018.03.31) a lakóhely napi kültéri
#     átlaghőmérsékletével; alfa = gaz_5C_kWh − 10 · béta.
#   Éves gázköltség: kWh · egységár + 365 · napi alapdíj (a tariff tábla
#     szerint, ÁFÁ-val), fontban.
#   Jövedelem: a bruttó jövedelmi sáv közepe (a legalsó, 10 800 £ alatti
#     sávnál 5 400 £, érzékenységvizsgálat 10 800 £-tal; a legfelsőnél
#     105 000 £).
#   Alacsony jövedelem: az IDEAL saját equivalised_income változója
#     (a nemzeti medián ekvivalens jövedelem alatt).
#
#   Közelítések (Meyer és munkatársai 2018 alapján, csak az alacsony
#   jövedelmű háztartásokban):
#     mért:    a gázköltség aránya nagyobb, mint a mintabeli medián kétszerese
#     rejtett: az éves gázfogyasztás kisebb, mint a hasonló létszámú és a
#              hasonló alapterületű háztartások mediánjának átlagának fele
#              (az 1981 után épült lakások nélkül, mert ott az alacsony
#              fogyasztás a jó szigetelésből is adódhat)
#     észlelt: a „könnyen tudom kényelmes hőmérsékleten tartani az
#              otthonomat hideg napokon” állítással nem értett egyet
#              (5–7 a 7 fokú skálán)
#
# Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

library(dplyr)
library(readr)

szor <- function(a, b) a / (1 / b)
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szazalek <- function(x) round(mean(x, na.rm = TRUE) / 0.01, 1)

if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))


# 1. Adatok ------------------------------------------------------------

r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
kieg <- r700$kiegeszito |> mutate(homeid = hid(homeid))
klaszter <- r700$klaszter_kieg |>
  mutate(homeid = hid(homeid), A = paste0("A", A_klaszter), B = paste0("B", B_klaszter)) |>
  select(homeid, A, B)

gaz <- readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")$adat |>
  mutate(homeid = hid(homeid)) |>
  select(homeid, any_of(c("gaz_5C_kWh", "gaz_hofok_erzekenyseg", "belteri_hom_C")))
stopifnot(all(c("gaz_5C_kWh", "gaz_hofok_erzekenyseg") %in% names(gaz)))

home <- read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE) |>
  transmute(homeid = hid(homeid), residents, income_band, equivalised_income, hometype, build_era)

index <- readRDS("IDEAL_additiv_index_720.rds")$indexek |>
  mutate(homeid = hid(homeid)) |>
  select(homeid, any_of(c("anyagi_eredeti", "energia_eredeti", "comfortable_temp_1e_end")))

r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
terulet <- r656$haztartas_terulet |>
  transmute(homeid = hid(homeid), location = as.character(location)) |> distinct()

# Jövedelmi sáv közepe (a számokat a szövegből olvassuk ki, a £ jel
# kódolásától függetlenül)
sav_kozep <- function(x, legalso = 5400) {
  vapply(x, function(s) {
    if (is.na(s) || s == "Missing") return(NA_real_)
    n <- as.numeric(gsub(",", "", regmatches(s, gregexpr("[0-9][0-9,]+", s))[[1]]))
    if (grepl("less than", s)) return(legalso)
    if (grepl("or more", s)) return(105000)
    if (length(n) == 2) return((n[1] + n[2] + 1) / 2)
    NA_real_
  }, numeric(1), USE.NAMES = FALSE)
}


# 2. Éves gázfogyasztás a háztartási gázmodellből -----------------------

napi_T <- r656$idojaras |>
  filter(datetime >= as.POSIXct("2017-04-01", tz = "UTC"),
         datetime <  as.POSIXct("2018-04-01", tz = "UTC")) |>
  mutate(datum = as.Date(datetime), location = as.character(location)) |>
  group_by(location, datum) |>
  summarise(T = mean(outdoor_temp_C), .groups = "drop") |>
  mutate(foknap = pmax(0, 15 - T))
cat("Napok térségenként (365 kell):\n"); print(table(napi_T$location))

eves_kwh <- function(g5, beta, loc) {
  fn <- napi_T$foknap[napi_T$location == loc]
  if (length(fn) < 360 || is.na(g5) || is.na(beta)) return(NA_real_)
  alfa <- g5 - szor(10, beta)
  sum(pmax(0, alfa + szor(beta, fn)))
}


# 3. Költségteher háztartásonként ---------------------------------------

d <- klaszter |>
  left_join(gaz, by = "homeid") |>
  left_join(home, by = "homeid") |>
  left_join(kieg |> select(homeid, alapterulet_m2, any_of(c("egysegar_p_kWh_gas", "napidij_p_gas"))),
            by = "homeid") |>
  left_join(index, by = "homeid") |>
  left_join(terulet, by = "homeid") |>
  mutate(
    epites_kat = case_when(
      build_era %in% c("Before 1850", "1850-1899", "1900-1918") ~ "1919 előtt",
      build_era %in% c("1919-1930", "1931-1944") ~ "1919–1944",
      build_era %in% c("1945-1964", "1965-1980") ~ "1945–1980",
      build_era %in% c("1981-1990", "1991-1995", "1996-2001", "2002 or later") ~ "1981 után"),
    epites_kat = factor(epites_kat, levels = c("1919 előtt", "1919–1944", "1945–1980", "1981 után")),
    jovedelem_kozep = sav_kozep(income_band),
    jovedelem_kozep_alt = sav_kozep(income_band, legalso = 10800),
    alacsony_jov = equivalised_income == "below_median"
  )

if (!"napidij_p_gas" %in% names(d)) d$napidij_p_gas <- NA_real_
alapdij_median <- median(d$napidij_p_gas, na.rm = TRUE)
d <- d |>
  rowwise() |>
  mutate(gaz_kwh_ev = eves_kwh(gaz_5C_kWh, gaz_hofok_erzekenyseg, location)) |>
  ungroup() |>
  mutate(
    alapdij_potolt = is.na(napidij_p_gas) & !is.na(egysegar_p_kWh_gas),
    napidij_hasznalt = coalesce(napidij_p_gas, alapdij_median),
    gaz_koltseg_ev_GBP = (szor(gaz_kwh_ev, egysegar_p_kWh_gas) + szor(365, napidij_hasznalt)) / 100,
    koltseg_arany_pct = gaz_koltseg_ev_GBP / jovedelem_kozep / 0.01,
    koltseg_arany_pct_alt = gaz_koltseg_ev_GBP / jovedelem_kozep_alt / 0.01
  )

cat("\n--- LEFEDETTSÉG (145 klaszteres háztartás) ---\n")
cat("Éves gázfogyasztás becsülhető:", sum(!is.na(d$gaz_kwh_ev)),
    "| gázegységár van:", sum(!is.na(d$egysegar_p_kWh_gas)),
    "| ebből alapdíj pótolva a mintamediánnal:", sum(d$alapdij_potolt),
    "| jövedelmi sáv van:", sum(!is.na(d$jovedelem_kozep)),
    "| költségteher számolható:", sum(!is.na(d$koltseg_arany_pct)), "\n")

k <- d |> filter(!is.na(koltseg_arany_pct))
cat("\n--- ÉVES GÁZFOGYASZTÁS, KÖLTSÉG ÉS KÖLTSÉGTEHER (medián [alsó; felső kvartilis]) ---\n")
kv <- function(x, j = 1) paste0(round(median(x, na.rm = TRUE), j), " [",
                                round(quantile(x, 0.25, na.rm = TRUE), j), "; ",
                                round(quantile(x, 0.75, na.rm = TRUE), j), "]")
cat("Éves gáz (kWh):", kv(k$gaz_kwh_ev, 0), "\n")
cat("Éves gázköltség (£):", kv(k$gaz_koltseg_ev_GBP, 0), "\n")
cat("Költségteher (% a bruttó jövedelemből):", kv(k$koltseg_arany_pct, 2), "\n")
cat("Alacsony jövedelműek (nemzeti medián alatt):", sum(k$alacsony_jov, na.rm = TRUE), "a", nrow(k), "háztartásból\n")
cat("Legalsó jövedelmi sávban (10 800 £ alatt):", sum(grepl("less than", k$income_band)), "háztartás\n")


# 4. A Meyer-féle három dimenzió közelítése -----------------------------

kuszob_mert <- szor(2, median(k$koltseg_arany_pct))
k <- k |>
  mutate(
    letszam_csop = cut(residents, c(0, 1, 2, Inf), labels = c("1 fő", "2 fő", "3+ fő")),
    terulet_csop = cut(alapterulet_m2, quantile(alapterulet_m2, c(0, 1/3, 2/3, 1), na.rm = TRUE),
                       include.lowest = TRUE, labels = c("kicsi", "közepes", "nagy"))
  ) |>
  group_by(letszam_csop) |> mutate(med_letszam = median(gaz_kwh_ev, na.rm = TRUE)) |> ungroup() |>
  group_by(terulet_csop) |> mutate(med_terulet = median(gaz_kwh_ev, na.rm = TRUE)) |> ungroup() |>
  mutate(
    kuszob_rejtett = (med_letszam + med_terulet) / 4,
    mert    = alacsony_jov & koltseg_arany_pct > kuszob_mert,
    mert_alt = alacsony_jov & koltseg_arany_pct_alt > kuszob_mert,
    rejtett = alacsony_jov & gaz_kwh_ev < kuszob_rejtett & epites_kat != "1981 után",
    eszlelt = alacsony_jov & comfortable_temp_1e_end >= 5,
    tiz_szazalek = koltseg_arany_pct > 10
  )

cat("\n--- A MEYER-FÉLE DIMENZIÓK KÖZELÍTÉSE (csak alacsony jövedelműek) ---\n")
cat("Mért: költségteher >", round(kuszob_mert, 2), "% (a mintamedián kétszerese)\n")
osszeg <- function(v) c(n = sum(v, na.rm = TRUE), ervenyes = sum(!is.na(v)), pct = szazalek(v))
print(rbind(mert = osszeg(k$mert),
            mert_legalso_sav_10800 = osszeg(k$mert_alt),
            rejtett = osszeg(k$rejtett),
            eszlelt = osszeg(k$eszlelt),
            tiz_szazalekos_szabaly_mindenki = osszeg(k$tiz_szazalek)))

cat("\nÁtfedés (csak ahol mindhárom ismert):\n")
atf <- k |> filter(!is.na(mert), !is.na(rejtett), !is.na(eszlelt))
print(as.data.frame(atf |> count(mert, rejtett, eszlelt)), row.names = FALSE)


# 5. Klaszterek és építési kor szerint -----------------------------------

csoport <- function(v) {
  as.data.frame(
    k |> group_by(csoport = .data[[v]]) |>
      summarise(n = n(),
                gaz_kwh_ev_med = round(median(gaz_kwh_ev, na.rm = TRUE)),
                koltseg_GBP_med = round(median(gaz_koltseg_ev_GBP, na.rm = TRUE)),
                koltseg_arany_med = round(median(koltseg_arany_pct, na.rm = TRUE), 2),
                alacsony_jov_pct = szazalek(alacsony_jov),
                mert_n = sum(mert, na.rm = TRUE),
                rejtett_n = sum(rejtett, na.rm = TRUE),
                eszlelt_n = sum(eszlelt, na.rm = TRUE),
                .groups = "drop"))
}
for (v in c("A", "B", "epites_kat")) {
  cat("\n---", v, "szerint ---\n"); print(csoport(v), row.names = FALSE)
  cat("Kruskal–Wallis, költségteher: p =",
      signif(kruskal.test(k$koltseg_arany_pct, factor(k[[v]]))$p.value, 3), "\n")
}


# 6. Kapcsolat a többi mutatóval (Spearman) ------------------------------

cat("\n--- KÖLTSÉGTEHER ÉS MÁS MUTATÓK (Spearman) ---\n")
for (v in c("anyagi_eredeti", "energia_eredeti", "belteri_hom_C")) {
  if (!v %in% names(k)) next
  ct <- suppressWarnings(cor.test(k$koltseg_arany_pct, k[[v]], method = "spearman", exact = FALSE))
  cat(v, ": rho =", round(ct$estimate, 2), " p =", signif(ct$p.value, 3),
      " (n =", sum(!is.na(k[[v]])), ")\n")
}

saveRDS(list(adat = k, kuszob_mert = kuszob_mert), "IDEAL_koltsegteher_741.rds")
write.csv2(k |> select(homeid, A, B, epites_kat, income_band, equivalised_income, gaz_kwh_ev,
                       gaz_koltseg_ev_GBP, koltseg_arany_pct, mert, rejtett, eszlelt),
           "IDEAL_koltsegteher_741.csv", row.names = FALSE)
cat("\nA 741. R-lépés befejeződött.\n")
