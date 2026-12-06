# =====================================================================
# 700. R-lépés – Kiegészítő háztartási metaadatok és kérdőíves változók
# Otthonlét, lakás jellemzői, kiegészítő fűtés, tarifa, további
# kérdőíves kérdések háztartásszintre összesítve, a meglévő
# mintákhoz (GAMM 148, klaszter 145, C modell 172) kapcsolva.
# Semmit nem ír felül, csak új objektumokat és új fájlokat hoz létre.
# =====================================================================

library(dplyr)
library(tidyr)
library(readr)
library(stringr)

# 0. Elérési utak és segédfüggvények -----------------------------------

# Ha a metadata_path nincs a környezetben, a 98. lépés alapján:
if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))

# Egységes háztartásazonosító: "home123"
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))

# Kérdőíves válasz első számjegye (pl. "5: Agree" -> 5)
szam <- function(x) suppressWarnings(as.numeric(str_extract(as.character(x), "^\\d")))

olvas <- function(fajl) {
  read_csv(file.path(metadata_path, "metadata", fajl), show_col_types = FALSE)
}

# 1. Táblák betöltése ----------------------------------------------------

home_700      <- olvas("home.csv")
person_700    <- olvas("person.csv")
room_700      <- olvas("room.csv")
appliance_700 <- olvas("appliance.csv")
other_app_700 <- olvas("other_appliance.csv")
tariff_700    <- olvas("tariff.csv")

survey_700 <- read_csv(
  file.path(metadata_path, "surveys", "survey_responses.csv"),
  show_col_types = FALSE
)

# 2. Otthonlét és lakás alapadatai (home tábla) -------------------------

haz_home_700 <- home_700 |>
  transmute(
    homeid = hid(homeid),
    otthon_napkozben_nap = suppressWarnings(as.numeric(occupied_days)),
    otthon_ejjel_nap     = suppressWarnings(as.numeric(occupied_nights)),
    bejarati_emelet      = entry_floor,
    varosi_videki        = urban_rural_class,
    smart_automation
  )

# 3. Lakók: életkor és munkaerőpiaci helyzet (person tábla) -------------

otthoni_statusz <- c(
  "Retired", "Looking after home/family", "Permanently sick/disabled",
  "Unemployed (not seeking work)", "Unemployed (seeking work)"
)

haz_person_700 <- person_700 |>
  mutate(
    homeid = hid(homeid),
    kor_also = suppressWarnings(as.numeric(str_extract(ageband, "^\\d+")))
  ) |>
  group_by(homeid) |>
  summarise(
    lakok_szama_person   = n(),
    van_65_feletti       = any(kor_also >= 65, na.rm = TRUE),
    van_5_alatti         = any(kor_also < 5, na.rm = TRUE),
    nyugdijasok_szama    = sum(workingstatus == "Retired", na.rm = TRUE),
    otthoni_felnott_szama = sum(workingstatus %in% otthoni_statusz, na.rm = TRUE),
    dolgozok_szama       = sum(workingstatus %in% c("Paid work", "Self-employed"), na.rm = TRUE),
    .groups = "drop"
  )

# 4. Lakás fizikai jellemzői (room tábla) -------------------------------
# floorarea: tized m², height: cm

haz_room_700 <- room_700 |>
  mutate(homeid = hid(homeid)) |>
  filter(type != "outside") |>
  group_by(homeid) |>
  summarise(
    alapterulet_m2   = sum(floorarea, na.rm = TRUE) / 10,
    legter_m3        = sum((floorarea / 10) * (height / 100), na.rm = TRUE),
    helyisegek_szama = n(),
    radiatoros_helyisegek = sum(radiators == 1, na.rm = TRUE),
    trv_minden_radiatoron = mean(trvs[radiators == 1] == "All", na.rm = TRUE),
    termosztat_helyisege  = paste(unique(type[thermostat == 1]), collapse = ";"),
    nappali_kulso_falak   = suppressWarnings(max(
      externalwalls[type %in% c("livingroom", "kitchenliving")], na.rm = TRUE
    )),
    emeletek_szama   = n_distinct(storey),
    .groups = "drop"
  ) |>
  mutate(
    nappali_kulso_falak = ifelse(is.finite(nappali_kulso_falak), nappali_kulso_falak, NA),
    termosztat_helyisege = na_if(termosztat_helyisege, "")
  )

# 5. Kiegészítő fűtés (appliance és other_appliance tábla) --------------

haz_app_700 <- appliance_700 |>
  mutate(homeid = hid(homeid), number = coalesce(as.numeric(number), 1)) |>
  group_by(homeid) |>
  summarise(
    gazkandallo   = any(appliancetype == "gasfire" & number > 0),
    fakalyha      = any(appliancetype == "woodburningstove" & number > 0),
    elektromos_futotest_beepitett = any(appliancetype == "electricheater" & number > 0),
    .groups = "drop"
  )

haz_other_700 <- other_app_700 |>
  mutate(homeid = hid(homeid), number = suppressWarnings(as.numeric(number))) |>
  group_by(homeid) |>
  summarise(
    hordozhato_elektromos_hosugarzo = any(appliancename == "electric_heater" & number > 0, na.rm = TRUE),
    hordozhato_gazos_hosugarzo      = any(appliancename == "gas_heater" & number > 0, na.rm = TRUE),
    elektromos_takaro               = any(appliancename == "electric_blanket" & number > 0, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Tarifa (pence, ÁFÁ-val) – háztartásonként a megadott értékek átlaga -

haz_tarifa_700 <- tariff_700 |>
  mutate(homeid = hid(homeid)) |>
  group_by(homeid, energytype) |>
  summarise(
    egysegar_p_kWh = mean(as.numeric(unit_charge_pence_per_kwh), na.rm = TRUE),
    napidij_p      = mean(as.numeric(daily_standing_charge_pence), na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = energytype,
    values_from = c(egysegar_p_kWh, napidij_p)
  )

# 7. További kérdőíves kérdések ----------------------------------------
# Hétfokú skálák: háztartáson belül a legkedvezőtlenebb (max) választ
# vesszük, az energiaindex logikájával összhangban. A fontossági
# kérdéseknél a háztartás átlagát.

keresett <- c(
  damp_probs_1d_end           = "max",
  extra_clothes_choice_2g_end = "max",
  extra_clothes_avoid_2g_end  = "max",
  finances_energy_1d_end      = "min",   # alacsony = elégedetlen
  payless_gas_4b_end          = "max",
  importance_comfort_4b_end   = "mean",
  importance_spend_4b_end     = "mean",
  importance_comfort_4b_initial = "mean",
  importance_spend_4b_initial   = "mean"
)
megvan <- intersect(names(keresett), names(survey_700))
cat("Megtalált kérdőíves oszlopok:\n"); print(megvan)
cat("Hiányzó oszlopok:\n"); print(setdiff(names(keresett), names(survey_700)))

# A jövedelemváltozás oszlopának neve eltérhet, ezért kereséssel:
jov_oszlop <- grep("^income_change", names(survey_700), value = TRUE)
cat("Jövedelemváltozás oszlopa:", jov_oszlop, "\n")

agg <- function(x, f) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_real_)
  switch(f, max = max(x), min = min(x), mean = mean(x))
}

haz_survey_700 <- survey_700 |>
  mutate(homeid = hid(homeid), across(all_of(megvan), szam)) |>
  group_by(homeid) |>
  summarise(
    across(all_of(megvan), ~ agg(.x, keresett[[cur_column()]])),
    .groups = "drop"
  )

if (length(jov_oszlop) == 1) {
  haz_jov_700 <- survey_700 |>
    mutate(homeid = hid(homeid)) |>
    filter(!is.na(.data[[jov_oszlop]])) |>
    group_by(homeid) |>
    summarise(jovedelem_valtozas = first(.data[[jov_oszlop]]), .groups = "drop")
  haz_survey_700 <- left_join(haz_survey_700, haz_jov_700, by = "homeid")
}

# 8. Egy háztartásszintű táblába ---------------------------------------

kieg_700 <- haz_home_700 |>
  left_join(haz_person_700, by = "homeid") |>
  left_join(haz_room_700,   by = "homeid") |>
  left_join(haz_app_700,    by = "homeid") |>
  left_join(haz_other_700,  by = "homeid") |>
  left_join(haz_tarifa_700, by = "homeid") |>
  left_join(haz_survey_700, by = "homeid") |>
  mutate(
    across(c(gazkandallo, fakalyha, elektromos_futotest_beepitett,
             hordozhato_elektromos_hosugarzo, hordozhato_gazos_hosugarzo,
             elektromos_takaro),
           ~ coalesce(.x, FALSE)),
    kiegeszito_futes = gazkandallo | fakalyha | elektromos_futotest_beepitett |
      hordozhato_elektromos_hosugarzo | hordozhato_gazos_hosugarzo
  )

stopifnot(!anyDuplicated(kieg_700$homeid))
cat("Háztartások a kiegészítő táblában:", nrow(kieg_700), "\n")

# 9. A meglévő minták háztartáslistái ----------------------------------

minta_gamm148 <- if (exists("gamm_672")) {
  unique(hid(gamm_672$homeid))
} else {
  unique(hid(readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat$homeid))
}

adat_570 <- if (exists("kozos_adat_570") && exists("modellek_570")) {
  list(adat = kozos_adat_570, modellek = modellek_570)
} else {
  readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")
}

klaszter_A <- cutree(adat_570$modellek$A$ward, k = 4)
klaszter_B <- cutree(adat_570$modellek$C3$ward, k = 3)

minta_klaszter145 <- tibble(
  homeid = hid(names(klaszter_A)),
  A_klaszter = unname(klaszter_A)
) |>
  left_join(
    tibble(homeid = hid(names(klaszter_B)), B_klaszter = unname(klaszter_B)),
    by = "homeid"
  )

adat_647 <- if (exists("forditott_645") && exists("hc_forditott_647")) {
  forditott_645 |> mutate(homeid = hid(homeid),
                          C_klaszter = cutree(hc_forditott_647, k = 4)[as.character(forditott_645$homeid)])
} else {
  r <- readRDS("IDEAL_forditott_anyagi_survey_647.rds")
  r$adat |> mutate(homeid_eredeti = as.character(homeid), homeid = hid(homeid),
                   C_klaszter = cutree(r$hierarchia, k = 4)[homeid_eredeti])
}

stopifnot(
  length(minta_gamm148) == 148,
  nrow(minta_klaszter145) == 145,
  nrow(adat_647) == 172
)

# A klaszterszámok és a szövegbeli nevek (A1–A4, B1–B3) megfeleltetése
# a csoportméretek alapján ellenőrizhető:
cat("\nA modell csoportméretei (szöveg: A1=12, A2=29, A3=93, A4=11):\n")
print(table(minta_klaszter145$A_klaszter))
cat("B modell csoportméretei (szöveg: B1=14, B2=41, B3=90):\n")
print(table(minta_klaszter145$B_klaszter))

# 10. Lefedettség: hány háztartásnál van meg az egyes változó ----------

lefedettseg <- function(ids, nev) {
  kieg_700 |>
    filter(homeid %in% ids) |>
    summarise(across(-homeid, ~ sum(!is.na(.x)))) |>
    pivot_longer(everything(), names_to = "valtozo", values_to = "nem_hianyzo") |>
    mutate(minta = nev, n_minta = length(ids))
}

lefed_700 <- bind_rows(
  lefedettseg(minta_gamm148, "GAMM 148"),
  lefedettseg(minta_klaszter145$homeid, "Klaszter 145"),
  lefedettseg(adat_647$homeid, "C modell 172")
) |>
  pivot_wider(id_cols = valtozo, names_from = minta, values_from = nem_hianyzo)

cat("\n--- LEFEDETTSÉG (nem hiányzó háztartások száma) ---\n")
print(lefed_700, n = Inf)

# 11. Leíró áttekintés klaszterenként ----------------------------------

klaszter_kieg_700 <- minta_klaszter145 |>
  left_join(kieg_700, by = "homeid")

attekint <- function(d, csop) {
  d |>
    group_by(.data[[csop]]) |>
    summarise(
      n = n(),
      otthon_napkozben_median = median(otthon_napkozben_nap, na.rm = TRUE),
      van_65_feletti_pct      = round(100 * mean(van_65_feletti, na.rm = TRUE), 1),
      alapterulet_median_m2   = median(alapterulet_m2, na.rm = TRUE),
      kiegeszito_futes_pct    = round(100 * mean(kiegeszito_futes, na.rm = TRUE), 1),
      elektromos_takaro_pct   = round(100 * mean(elektromos_takaro, na.rm = TRUE), 1),
      gaz_egysegar_median     = median(egysegar_p_kWh_gas, na.rm = TRUE),
      .groups = "drop"
    )
}

cat("\n--- A MODELL ---\n");  print(attekint(klaszter_kieg_700, "A_klaszter"), width = Inf)
cat("\n--- B MODELL ---\n");  print(attekint(klaszter_kieg_700, "B_klaszter"), width = Inf)

# 12. Vannak-e fűtéscső-hőmérő (tempprobe) fájlok? ---------------------

if (exists("sensor_path") && dir.exists(sensor_path)) {
  csovek <- list.files(sensor_path, pattern = "central-heating-flow", recursive = TRUE)
  cat("\nFűtési előremenő csőhőmérő fájlok száma:", length(csovek), "\n")
  if (length(csovek)) {
    cat("Ebből a GAMM 148 mintában:",
        sum(hid(str_extract(csovek, "home\\d+")) %in% minta_gamm148), "háztartás\n")
  }
} else {
  cat("\nA sensor_path nincs beállítva, a csőhőmérők ellenőrzése kimaradt.\n")
}

# 13. Mentés -------------------------------------------------------------

saveRDS(
  list(
    kiegeszito = kieg_700,
    lefedettseg = lefed_700,
    klaszter_kieg = klaszter_kieg_700,
    minta_gamm148 = minta_gamm148,
    c_modell = adat_647 |> select(homeid, C_klaszter)
  ),
  "IDEAL_kiegeszito_metaadatok_700.rds"
)
write.csv2(kieg_700, "IDEAL_kiegeszito_metaadatok_700.csv", row.names = FALSE)

cat("\nA 700. R-lépés befejeződött.\n")
