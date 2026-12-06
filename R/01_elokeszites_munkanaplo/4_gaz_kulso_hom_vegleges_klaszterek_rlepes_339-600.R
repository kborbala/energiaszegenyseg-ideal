# Az eredeti munkanapló (harmadik ideal3.R) 4. része, 29315–41175. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").

# 339. R-lépés – Korábbi gázfogyasztási objektumok áttekintése

gaz_objektumok <- c(
  "gaz_tel_osszefoglalo",
  "gaz_teli_honapok",
  "gaz_heti_osszefoglalo",
  "gaz_kozos_hetek",
  "gaz_hatas",
  "gaz_tel_fo"
)

data.frame(
  objektum = gaz_objektumok,
  osztaly = sapply(gaz_objektumok, function(x) class(get(x))[1]),
  sorok = sapply(gaz_objektumok, function(x) NROW(get(x))),
  oszlopok = sapply(gaz_objektumok, function(x) NCOL(get(x)))
)



# 340. R-lépés – Gázfogyasztási összesítések szerkezete

lapply(
  c(
    "gaz_tel_osszefoglalo",
    "gaz_teli_honapok",
    "gaz_heti_osszefoglalo",
    "gaz_kozos_hetek"
  ),
  function(x) {
    cat("\n---", x, "---\n")
    print(head(get(x), 3))
  }
)





# 341. R-lépés – A korábbi napi gázadatok szerkezete

list(
  meret = dim(gaz_100_napi),
  valtozok = names(gaz_100_napi),
  elso_sorok = head(gaz_100_napi, 5)
)



# 342. R-lépés – Gázfogyasztási objektumok áttekintése

gaz_nevek <- ls(pattern = "gaz|gas|futes", ignore.case = TRUE)

data.frame(
  objektum = gaz_nevek,
  sorok = sapply(gaz_nevek, function(x) NROW(get(x))),
  oszlopok = sapply(gaz_nevek, function(x) NCOL(get(x)))
)




# 342. R-lépés – Gázfogyasztási objektumok áttekintése (javítva)

gaz_nevek <- ls()[
  grepl("gaz|gas|futes", ls(), ignore.case = TRUE)
]

data.frame(
  objektum = gaz_nevek,
  sorok = sapply(gaz_nevek, function(x) NROW(get(x))),
  oszlopok = sapply(gaz_nevek, function(x) NCOL(get(x)))
)


# 343. R-lépés – Gázfogyasztási profilok és adatminőségi mutatók

lapply(
  c(
    "gaz_176_profil",
    "gaz_prop_176",
    "teli_gaz_suruseg",
    "gas_quality_check"
  ),
  function(x) {
    cat("\n---", x, "---\n")
    print(head(get(x), 5))
  }
)




# 344. R-lépés – Téli gázadatok lefedettségének vizsgálata

teli_gaz_suruseg %>%
  summarise(
    osszes_haztartas = n(),
    minimum = min(orak_aranya_szazalek, na.rm = TRUE),
    also_kvartilis = quantile(orak_aranya_szazalek, 0.25, na.rm = TRUE),
    median = median(orak_aranya_szazalek, na.rm = TRUE),
    felso_kvartilis = quantile(orak_aranya_szazalek, 0.75, na.rm = TRUE),
    maximum = max(orak_aranya_szazalek, na.rm = TRUE),
    legalabb_25 = sum(orak_aranya_szazalek >= 25, na.rm = TRUE),
    legalabb_50 = sum(orak_aranya_szazalek >= 50, na.rm = TRUE),
    legalabb_75 = sum(orak_aranya_szazalek >= 75, na.rm = TRUE)
  )




# 345. R-lépés – Rekordgyakoriság és adatátviteli minőség

teli_gaz_suruseg %>%
  left_join(
    gas_quality_check %>%
      select(homeid, mean_propagation, total_gas_kWh),
    by = "homeid"
  ) %>%
  summarise(
    haztartasok = n(),
    median_propagation = median(mean_propagation, na.rm = TRUE),
    p25_propagation = quantile(mean_propagation, 0.25, na.rm = TRUE),
    p75_propagation = quantile(mean_propagation, 0.75, na.rm = TRUE),
    korrelacio_rekord_propagation = cor(
      orak_aranya_szazalek,
      mean_propagation,
      method = "spearman",
      use = "complete.obs"
    ),
    korrelacio_rekord_fogyasztas = cor(
      orak_aranya_szazalek,
      total_gas_kWh,
      method = "spearman",
      use = "complete.obs"
    )
  )


# 346. R-lépés – A rekordgyakoriság és a fogyasztás összefüggése

teli_gaz_suruseg %>%
  inner_join(
    gas_quality_check %>%
      select(homeid, total_gas_kWh),
    by = "homeid"
  ) %>%
  summarise(
    spearman_rho = cor(
      orak_aranya_szazalek,
      total_gas_kWh,
      method = "spearman",
      use = "complete.obs"
    ),
    haztartasok = n()
  )


# 347. R-lépés – A gyanús intervallumok fogyasztási aránya

gaz_tel_fo %>%
  group_by(homeid) %>%
  summarise(
    osszes_Wh = sum(gas_Wh, na.rm = TRUE),
    gyanus_Wh = sum(
      gas_Wh[gyanus_osszevont %in% TRUE],
      na.rm = TRUE
    ),
    gyanus_db = sum(gyanus_osszevont %in% TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    gyanus_arany = if_else(
      osszes_Wh > 0,
      100 * gyanus_Wh / osszes_Wh,
      NA_real_
    )
  ) %>%
  summarise(
    haztartasok = n(),
    erintett_haztartasok = sum(gyanus_db > 0),
    median_gyanus_arany_erintetteknel =
      median(gyanus_arany[gyanus_db > 0], na.rm = TRUE),
    maximum_gyanus_arany = max(gyanus_arany, na.rm = TRUE),
    legalabb_10_szazalek = sum(gyanus_arany >= 10, na.rm = TRUE),
    legalabb_25_szazalek = sum(gyanus_arany >= 25, na.rm = TRUE)
  )


# 348. R-lépés – Hosszú intervallumok fogyasztási aránya

gaz_gyanus_arany_348 <- gaz_tel_fo %>%
  group_by(homeid) %>%
  summarise(
    osszes_Wh = sum(gas_Wh, na.rm = TRUE),
    gyanus_Wh = sum(gas_Wh[gyanus_osszevont %in% TRUE], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    gyanus_arany = if_else(
      osszes_Wh > 0,
      100 * gyanus_Wh / osszes_Wh,
      NA_real_
    )
  )

gaz_gyanus_arany_348 %>%
  summarise(
    osszes = n(),
    nulla = sum(gyanus_arany == 0, na.rm = TRUE),
    maximum_5 = sum(gyanus_arany <= 5, na.rm = TRUE),
    maximum_10 = sum(gyanus_arany <= 10, na.rm = TRUE),
    maximum_25 = sum(gyanus_arany <= 25, na.rm = TRUE),
    maximum_50 = sum(gyanus_arany <= 50, na.rm = TRUE),
    hianyzo = sum(is.na(gyanus_arany))
  )



# 349. R-lépés – Gázadatok minőségi mutatóinak összevetése

gaz_minoseg_349 <- gaz_gyanus_arany_348 %>%
  left_join(
    gas_quality_check %>%
      select(homeid, mean_propagation),
    by = "homeid"
  )

gaz_minoseg_349 %>%
  mutate(
    gyanus_kategoria = case_when(
      gyanus_arany == 0 ~ "0%",
      gyanus_arany <= 5 ~ "0–5%",
      gyanus_arany <= 10 ~ "5–10%",
      gyanus_arany <= 25 ~ "10–25%",
      TRUE ~ "25% felett"
    )
  ) %>%
  group_by(gyanus_kategoria) %>%
  summarise(
    haztartasok = n(),
    median_propagation = median(mean_propagation, na.rm = TRUE),
    min_propagation = min(mean_propagation, na.rm = TRUE),
    .groups = "drop"
  )




# 350. R-lépés – Havi gázfogyasztási adatok áttekintése

lapply(
  c("gaz_havi_rekordok", "gaz_harom_honap"),
  function(x) {
    cat("\n---", x, "---\n")
    print(head(get(x), 5))
  }
)



# 351. R-lépés – Havi gázfogyasztás (kWh)

gaz_havi_fogyasztas_351 <- gaz_tel_fo %>%
  mutate(
    honap = format(datetime, "%Y-%m")
  ) %>%
  group_by(homeid, honap) %>%
  summarise(
    fogyasztas_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = honap,
    values_from = fogyasztas_kWh
  )

list(
  meret = dim(gaz_havi_fogyasztas_351),
  valtozok = names(gaz_havi_fogyasztas_351),
  elso_sorok = head(gaz_havi_fogyasztas_351, 5)
)




# 352. R-lépés – Hónaphatárokon átnyúló gázmérések

gaz_tel_fo %>%
  mutate(
    elozo_idopont = datetime -
      as.numeric(hours_since_previous) * 3600,
    honaphatart_atlep = !is.na(elozo_idopont) &
      format(elozo_idopont, "%Y-%m") != format(datetime, "%Y-%m")
  ) %>%
  group_by(honaphatart_atlep) %>%
  summarise(
    meresek = n(),
    haztartasok = n_distinct(homeid),
    fogyasztas_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    .groups = "drop"
  )




# 353. R-lépés – Hónaphatáron átnyúló fogyasztás aránya háztartásonként

gaz_honaphatar_353 <- gaz_tel_fo %>%
  mutate(
    elozo_idopont = datetime -
      as.numeric(hours_since_previous) * 3600,
    honaphatart_atlep = !is.na(elozo_idopont) &
      format(elozo_idopont, "%Y-%m") != format(datetime, "%Y-%m")
  ) %>%
  group_by(homeid) %>%
  summarise(
    osszes_Wh = sum(gas_Wh, na.rm = TRUE),
    atnyulo_Wh = sum(gas_Wh[honaphatart_atlep], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    atnyulo_arany = 100 * atnyulo_Wh / osszes_Wh
  )

gaz_honaphatar_353 %>%
  summarise(
    haztartasok = n(),
    median_arany = median(atnyulo_arany, na.rm = TRUE),
    p95_arany = quantile(atnyulo_arany, 0.95, na.rm = TRUE),
    maximum_arany = max(atnyulo_arany, na.rm = TRUE),
    ot_szazalek_felett = sum(atnyulo_arany > 5, na.rm = TRUE),
    tiz_szazalek_felett = sum(atnyulo_arany > 10, na.rm = TRUE)
  )




# 354. R-lépés – Havi adatminőségi mutatók keresése

lapply(
  c(
    "gas_coverage",
    "gas_teljes_lefedettseg",
    "gaz_lefedettseg",
    "winter_gas_coverage"
  ),
  function(x) {
    cat("\n---", x, "---\n")
    print(head(get(x), 3))
  }
)





# 355. R-lépés – A havi gázfogyasztási profilok ellenőrzése

gaz_havi_fogyasztas_351 %>%
  summarise(
    haztartasok = n(),
    mindharom_honap_adat = sum(
      !is.na(`2017-12`) &
        !is.na(`2018-01`) &
        !is.na(`2018-02`)
    ),
    mindharom_honap_pozitiv = sum(
      `2017-12` > 0 &
        `2018-01` > 0 &
        `2018-02` > 0,
      na.rm = TRUE
    ),
    december_median_kWh = median(`2017-12`, na.rm = TRUE),
    januar_median_kWh = median(`2018-01`, na.rm = TRUE),
    februar_median_kWh = median(`2018-02`, na.rm = TRUE),
    december_max_kWh = max(`2017-12`, na.rm = TRUE),
    januar_max_kWh = max(`2018-01`, na.rm = TRUE),
    februar_max_kWh = max(`2018-02`, na.rm = TRUE)
  )






# 514. R-lépés – Az IDEAL gyökérmappa tartalmának ellenőrzése

# A gaz_mappa ismert útvonalából
# visszalépünk az IDEAL gyökérmappájába
ideal_gyoker_514 <- dirname(dirname(gaz_mappa))

# Megnézzük, létezik-e a mappa
dir.exists(ideal_gyoker_514)

# Kilistázzuk a közvetlen almappákat és fájlokat
list.files(ideal_gyoker_514)




save.image(file = "szakdolgozat_backup_20261031.RData")





# 516. R-lépés – Az RData fájl objektumainak listázása
# A jelenlegi munkakörnyezet módosítása nélkül

backup_fajl_516 <- file.choose()

backup_objektumok_516 <- load(
  backup_fajl_516,
  envir = new.env()
)

length(backup_objektumok_516)

grep(
  "gas|gaz|pulse|propagation|coverage|havi",
  backup_objektumok_516,
  value = TRUE,
  ignore.case = TRUE
)




# 517. R-lépés – Gázfogyasztási és adatminőségi objektumok áttekintése

vizsgalt_objektumok_517 <- c(
  "gas_teljes",
  "gaz_havi_fogyasztas_351",
  "propagation_data",
  "winter_propagation",
  "winter_propagation_stats",
  "gas_quality_check",
  "gaz_minoseg_349",
  "gas_teljes_lefedettseg",
  "winter_monthly_coverage",
  "havi_lefedettseg_405"
)

lapply(vizsgalt_objektumok_517, function(nev) {
  
  if (!exists(nev, envir = .GlobalEnv)) {
    return(data.frame(
      objektum = nev,
      allapot = "Nem található"
    ))
  }
  
  adat <- get(nev, envir = .GlobalEnv)
  
  data.frame(
    objektum = nev,
    osztaly = paste(class(adat), collapse = ", "),
    sorok = if (is.data.frame(adat)) nrow(adat) else NA,
    oszlopok = if (is.data.frame(adat)) ncol(adat) else NA,
    valtozok = paste(head(names(adat), 20), collapse = ", ")
  )
  
}) |>
  dplyr::bind_rows() |>
  print(width = Inf)
print(width = Inf)
print(eredmeny_517, n = Inf, width = 200)



# 517. R-lépés – Az adatminőségi objektumok áttekintése

vizsgalt_objektumok_517 <- c(
  "gas_teljes",
  "gaz_havi_fogyasztas_351",
  "propagation_data",
  "winter_propagation",
  "winter_propagation_stats",
  "gas_quality_check",
  "gaz_minoseg_349",
  "gas_teljes_lefedettseg",
  "winter_monthly_coverage",
  "havi_lefedettseg_405"
)

eredmeny_517 <- do.call(
  rbind,
  lapply(vizsgalt_objektumok_517, function(nev) {
    
    if (!exists(nev, envir = .GlobalEnv)) {
      return(data.frame(
        objektum = nev,
        osztaly = "Nem található",
        sorok = NA_integer_,
        oszlopok = NA_integer_,
        valtozok = ""
      ))
    }
    
    adat <- get(nev, envir = .GlobalEnv)
    
    data.frame(
      objektum = nev,
      osztaly = paste(class(adat), collapse = ", "),
      sorok = if (is.data.frame(adat)) nrow(adat) else NA_integer_,
      oszlopok = if (is.data.frame(adat)) ncol(adat) else NA_integer_,
      valtozok = paste(head(names(adat), 20), collapse = ", ")
    )
  })
)

print(eredmeny_517, row.names = FALSE)



# 518. R-lépés – Havi adatminőségi mutatók ellenőrzése

cat("\n--- Havi lefedettség első sorai ---\n")
print(head(winter_monthly_coverage, 9))

cat("\n--- Hónapok és háztartások ---\n")
print(table(winter_monthly_coverage$month))
print(dplyr::n_distinct(winter_monthly_coverage$homeid))

cat("\n--- Havi lefedettség eloszlása ---\n")
print(summary(winter_monthly_coverage$monthly_coverage))

cat("\n--- Lehetséges és közös órák ---\n")
print(summary(
  winter_monthly_coverage[
    c("n_common_hours", "possible_hours")
  ]
))

cat("\n--- Téli adatátviteli mutatók ---\n")
print(summary(
  winter_propagation_stats[
    c("mean_propagation", "share_zero")
  ]
))

cat("\n--- Hiányzó értékek ---\n")
print(colSums(is.na(winter_monthly_coverage)))




# 518. R-lépés – Havi adatminőségi mutatók ellenőrzése

cat("\n--- Havi lefedettség első sorai ---\n")
print(head(winter_monthly_coverage, 9))

cat("\n--- Hónapok és háztartások ---\n")
print(table(winter_monthly_coverage$month))
print(dplyr::n_distinct(winter_monthly_coverage$homeid))

cat("\n--- Havi lefedettség eloszlása ---\n")
print(summary(winter_monthly_coverage$monthly_coverage))

cat("\n--- Lehetséges és közös órák ---\n")
print(summary(
  winter_monthly_coverage[
    c("n_common_hours", "possible_hours")
  ]
))

cat("\n--- Téli adatátviteli mutatók ---\n")
print(summary(
  winter_propagation_stats[
    c("mean_propagation", "share_zero")
  ]
))

cat("\n--- Hiányzó értékek ---\n")
print(colSums(is.na(winter_monthly_coverage)))





# 519. R-lépés – A havi lefedettség forrásának ellenőrzése

cat("\n--- Havi lefedettség ---\n")
print(head(winter_monthly_coverage, 6))

cat("\n--- Téli propagation adatok ---\n")
print(head(winter_propagation, 6))

cat("\n--- Havi lefedettség és propagation összevetése ---\n")

ellenorzes_519 <- winter_monthly_coverage |>
  dplyr::left_join(
    winter_propagation |>
      dplyr::mutate(
        month = as.numeric(format(time, "%m"))
      ) |>
      dplyr::group_by(homeid, month) |>
      dplyr::summarise(
        atlag_propagation = mean(
          propagation_pct,
          na.rm = TRUE
        ),
        propagation_orak = dplyr::n(),
        .groups = "drop"
      ),
    by = c("homeid", "month")
  )

print(head(ellenorzes_519, 9))

cat("\n--- Összefüggés ---\n")
print(
  cor(
    ellenorzes_519$monthly_coverage,
    ellenorzes_519$atlag_propagation,
    use = "complete.obs"
  )
)




# 520. R-lépés – Lefedettség és pozitív propagation összevetése

pozitiv_propagation_520 <- winter_propagation |>
  dplyr::mutate(
    month = as.numeric(format(time, "%m"))
  ) |>
  dplyr::group_by(homeid, month) |>
  dplyr::summarise(
    pozitiv_orak = sum(
      !is.na(propagation_pct) & propagation_pct > 0
    ),
    .groups = "drop"
  )

ellenorzes_520 <- winter_monthly_coverage |>
  dplyr::left_join(
    pozitiv_propagation_520,
    by = c("homeid", "month")
  ) |>
  dplyr::mutate(
    kulonbseg = n_common_hours - pozitiv_orak
  )

cat("\n--- Különbségek összefoglalása ---\n")
print(summary(ellenorzes_520$kulonbseg))

cat("\n--- Pontos egyezések száma ---\n")
print(sum(ellenorzes_520$kulonbseg == 0, na.rm = TRUE))

cat("\n--- Első 12 háztartás-hónap ---\n")
print(
  head(
    ellenorzes_520 |>
      dplyr::select(
        homeid, month, n_common_hours,
        pozitiv_orak, kulonbseg
      ),
    12
  )
)




# 521. R-lépés – Közös nullás propagation-időszakok

prop_orankent_521 <- winter_propagation |>
  dplyr::group_by(time) |>
  dplyr::summarise(
    haztartasok = dplyr::n_distinct(homeid),
    nulla_haztartasok = sum(
      !is.na(propagation_pct) & propagation_pct == 0
    ),
    pozitiv_haztartasok = sum(
      !is.na(propagation_pct) & propagation_pct > 0
    ),
    nulla_arany = nulla_haztartasok / haztartasok,
    .groups = "drop"
  ) |>
  dplyr::mutate(
    month = as.numeric(format(time, "%m"))
  )

cat("\n--- Nullás órák aránya havonta ---\n")

print(
  prop_orankent_521 |>
    dplyr::group_by(month) |>
    dplyr::summarise(
      orak = dplyr::n(),
      minden_haztartas_nulla = sum(nulla_arany == 1),
      legalabb_90_szazalek_nulla = sum(nulla_arany >= 0.9),
      median_nulla_arany = median(nulla_arany),
      .groups = "drop"
    )
)

cat("\n--- Legnagyobb közös kiesések ---\n")

print(
  prop_orankent_521 |>
    dplyr::arrange(dplyr::desc(nulla_arany)) |>
    dplyr::select(
      time, haztartasok,
      nulla_haztartasok, nulla_arany
    ) |>
    head(15)
)




# 522. R-lépés – Gázérzékelő-specifikus objektumok keresése

objektumnevek_522 <- ls(envir = .GlobalEnv)

gaz_prop_objektumok_522 <- grep(
  "gas|gaz|propagation|sensor",
  objektumnevek_522,
  value = TRUE,
  ignore.case = TRUE
)

print(gaz_prop_objektumok_522)



# 523. R-lépés – Érzékelőadatok áttekintése

vizsgalt_523 <- c(
  "prop_gaz100",
  "gaz_prop_176",
  "main_sensor_coverage",
  "sensor_inventory",
  "propagation_files"
)

for (nev in vizsgalt_523) {
  
  cat("\n\n---", nev, "---\n")
  
  if (!exists(nev, envir = .GlobalEnv)) {
    cat("Az objektum nem található.\n")
    next
  }
  
  adat <- get(nev, envir = .GlobalEnv)
  
  cat("Osztály:", paste(class(adat), collapse = ", "), "\n")
  
  if (is.data.frame(adat)) {
    cat("Méret:", nrow(adat), "sor,",
        ncol(adat), "oszlop\n")
    
    cat("Változók:\n")
    print(names(adat))
    
    cat("Első sorok:\n")
    print(head(adat, 3))
  } else {
    cat("Hossz:", length(adat), "\n")
    print(utils::head(adat, 5))
  }
}





# 524. R-lépés – Gázszenzor-propagation fájlok keresése

cat("\n--- Korábban azonosított fájl ---\n")
print(prop_gaz_fajl)

cat("\n--- Propagation könyvtár ---\n")
print(dirname(prop_gaz_fajl))

cat("\n--- Gázhoz kapcsolódó propagation fájlok ---\n")

prop_konyvtar_524 <- dirname(prop_gaz_fajl)

if (dir.exists(prop_konyvtar_524)) {
  
  gaz_prop_fajlok_524 <- list.files(
    prop_konyvtar_524,
    pattern = "gas",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  cat("Talált fájlok száma:",
      length(gaz_prop_fajlok_524), "\n")
  
  print(head(basename(gaz_prop_fajlok_524), 20))
  
} else {
  
  cat("A könyvtár nem érhető el ezen az útvonalon.\n")
  
}





# 525. R-lépés – Gázszenzorok és fogyasztási minta összevetése

gaz_szenzor_id_525 <- data.frame(
  fajl = gaz_prop_fajlok_524,
  homeid = sub(
    "^((home[0-9]+)).*$",
    "\\1",
    basename(gaz_prop_fajlok_524)
  )
)

fogyasztasi_id_525 <- unique(
  gaz_havi_fogyasztas_351$homeid
)

cat("\n--- Gázszenzor-propagation fájlok ---\n")
cat("Fájlok száma:", nrow(gaz_szenzor_id_525), "\n")
cat("Különböző háztartások:",
    length(unique(gaz_szenzor_id_525$homeid)), "\n")

cat("\n--- Fogyasztási mintával való egyezés ---\n")
cat("Fogyasztási mintában szereplő háztartások:",
    length(fogyasztasi_id_525), "\n")

cat("Propagation fájllal rendelkező háztartások:",
    sum(fogyasztasi_id_525 %in% gaz_szenzor_id_525$homeid),
    "\n")

cat("\n--- Propagation fájl nélküli háztartások ---\n")
print(
  setdiff(
    fogyasztasi_id_525,
    gaz_szenzor_id_525$homeid
  )
)

cat("\n--- Több gázszenzor-fájllal rendelkező háztartások ---\n")
print(
  gaz_szenzor_id_525 |>
    dplyr::count(homeid) |>
    dplyr::filter(n > 1)
)




# 526. R-lépés – Téli gázadatok szerkezetének ellenőrzése

vizsgalt_526 <- c(
  "gaz_tel_fo",
  "gaz_teli_honapok",
  "gaz_havi_fogyasztas_351",
  "winter_gas",
  "gaz_100_napi"
)

for (nev in vizsgalt_526) {
  
  cat("\n---", nev, "---\n")
  
  if (!exists(nev, envir = .GlobalEnv)) {
    cat("Nem található.\n")
    next
  }
  
  adat <- get(nev, envir = .GlobalEnv)
  
  cat("Osztály:", paste(class(adat), collapse = ", "), "\n")
  
  if (is.data.frame(adat)) {
    cat("Méret:", nrow(adat), "x", ncol(adat), "\n")
    print(names(adat))
    print(head(adat, 3))
  } else {
    cat("Hossz:", length(adat), "\n")
    print(utils::head(adat, 3))
  }
}



# 527. R-lépés – Téli gázadatok háztartásszáma

cat("\n--- Eredeti téli gázadatok ---\n")

cat(
  "Összes háztartás:",
  dplyr::n_distinct(gaz_tel_fo$homeid),
  "\n"
)

cat("\n--- Háztartások havonként ---\n")

havi_haztartasok_527 <- gaz_tel_fo |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  dplyr::filter(
    honap %in% c("2017-12", "2018-01", "2018-02")
  ) |>
  dplyr::group_by(honap) |>
  dplyr::summarise(
    haztartasok = dplyr::n_distinct(homeid),
    pozitiv_fogyasztasu = dplyr::n_distinct(
      homeid[!is.na(gas_Wh) & gas_Wh > 0]
    ),
    .groups = "drop"
  )

print(havi_haztartasok_527)

cat("\n--- Mindhárom hónapban pozitív fogyasztás ---\n")

mindharom_527 <- gaz_tel_fo |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  dplyr::filter(
    honap %in% c("2017-12", "2018-01", "2018-02"),
    !is.na(gas_Wh),
    gas_Wh > 0
  ) |>
  dplyr::distinct(homeid, honap) |>
  dplyr::count(homeid, name = "honapok") |>
  dplyr::filter(honapok == 3)

cat(
  "Háztartások száma:",
  nrow(mindharom_527),
  "\n"
)

cat("\n--- Korábbi fogyasztási minta ---\n")

cat(
  "Háztartások száma:",
  dplyr::n_distinct(gaz_havi_fogyasztas_351$homeid),
  "\n"
)



# 528. R-lépés – A négy hiányos havi profil vizsgálata

hianyos_id_528 <- setdiff(
  unique(gaz_tel_fo$homeid),
  mindharom_527$homeid
)

cat("\n--- Hiányos havi profilú háztartások ---\n")
print(hianyos_id_528)

cat("\n--- Havi gázfogyasztásuk (kWh) ---\n")

hianyos_havi_528 <- gaz_tel_fo |>
  dplyr::filter(homeid %in% hianyos_id_528) |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  dplyr::filter(
    honap %in% c("2017-12", "2018-01", "2018-02")
  ) |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    rekordok = dplyr::n(),
    fogyasztas_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    .groups = "drop"
  ) |>
  tidyr::complete(
    homeid = hianyos_id_528,
    honap = c("2017-12", "2018-01", "2018-02")
  ) |>
  dplyr::arrange(homeid, honap)

print(hianyos_havi_528)







# 529. R-lépés – Téli mintanagyság a propagation-adatok alapján

teli_minta_529 <- propagation_data |>
  dplyr::filter(
    format(time, "%Y-%m") %in%
      c("2017-12", "2018-01", "2018-02")
  ) |>
  tidyr::pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) |>
  dplyr::mutate(
    homeid = paste0("home", homeid),
    honap = format(time, "%Y-%m")
  ) |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    ervenyes_orak = sum(!is.na(propagation_pct)),
    pozitiv_orak = sum(
      !is.na(propagation_pct) & propagation_pct > 0
    ),
    .groups = "drop"
  )

cat("\n--- Havi mintanagyság ---\n")

print(
  teli_minta_529 |>
    dplyr::group_by(honap) |>
    dplyr::summarise(
      nem_hianyzo_adattal = sum(ervenyes_orak > 0),
      pozitiv_propagationnel = sum(pozitiv_orak > 0),
      .groups = "drop"
    )
)

cat("\n--- Teljes téli időszak ---\n")

print(
  teli_minta_529 |>
    dplyr::group_by(homeid) |>
    dplyr::summarise(
      van_adat = any(ervenyes_orak > 0),
      van_pozitiv = any(pozitiv_orak > 0),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      legalabb_egy_nem_hianyzo = sum(van_adat),
      legalabb_egy_pozitiv = sum(van_pozitiv)
    )
)






# 530. R-lépés – Téli aktív és gázfogyasztási minta átfedése

aktiv_teli_id_530 <- teli_minta_529 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    van_pozitiv = any(pozitiv_orak > 0),
    .groups = "drop"
  ) |>
  dplyr::filter(van_pozitiv) |>
  dplyr::pull(homeid)

gaz_teli_id_530 <- unique(gaz_tel_fo$homeid)

cat("\n--- Minták átfedése ---\n")

cat(
  "Pozitív propagationnel rendelkező háztartások:",
  length(aktiv_teli_id_530), "\n"
)

cat(
  "Gázfogyasztási adattal rendelkező háztartások:",
  length(gaz_teli_id_530), "\n"
)

cat(
  "Mindkét mintában szereplők:",
  length(intersect(aktiv_teli_id_530, gaz_teli_id_530)),
  "\n"
)

cat(
  "Pozitív propagation, de nincs gázfogyasztási adat:",
  length(setdiff(aktiv_teli_id_530, gaz_teli_id_530)),
  "\n"
)

cat(
  "Gázfogyasztási adat, de nincs pozitív propagation:",
  length(setdiff(gaz_teli_id_530, aktiv_teli_id_530)),
  "\n"
)

cat("\n--- Utóbbi háztartások azonosítói ---\n")
print(setdiff(gaz_teli_id_530, aktiv_teli_id_530))





# 532. R-lépés – Közös kiesések és utólagos gázrekordok

# 1. Öthavi propagation-adatok
prop_532 <- propagation_data[
  format(propagation_data$time, "%Y-%m", tz = "UTC") %in%
    c("2017-11", "2017-12", "2018-01",
      "2018-02", "2018-03"),
]

rendszer_532 <- data.frame(
  ora = as.POSIXct(
    format(prop_532$time, "%Y-%m-%d %H:00:00",
           tz = "UTC"),
    tz = "UTC"
  ),
  pozitiv_haztartasok = rowSums(
    as.matrix(prop_532[, -1, drop = FALSE]) > 0,
    na.rm = TRUE
  )
) |>
  dplyr::arrange(ora) |>
  dplyr::mutate(
    teljes_nullas = pozitiv_haztartasok == 0,
    elozo_nullas = dplyr::lag(
      teljes_nullas, default = FALSE
    ),
    oras_folytonos = dplyr::coalesce(
      as.numeric(difftime(
        ora, dplyr::lag(ora), units = "hours"
      )) == 1,
      FALSE
    ),
    uj_blokk = teljes_nullas &
      (!elozo_nullas | !oras_folytonos),
    blokk = cumsum(uj_blokk)
  )

# 2. Összefüggő, közös nullás időszakok
kiesesek_532 <- rendszer_532 |>
  dplyr::filter(teljes_nullas) |>
  dplyr::group_by(blokk) |>
  dplyr::summarise(
    kezdet = min(ora),
    vege = max(ora),
    orak = dplyr::n(),
    .groups = "drop"
  )

cat("\n--- Közös nullás időszakok ---\n")
cat("Nullás órák:", sum(rendszer_532$teljes_nullas), "\n")
cat("Különálló időszakok:", nrow(kiesesek_532), "\n")

print(
  kiesesek_532 |>
    dplyr::arrange(dplyr::desc(orak)) |>
    head(15)
)

# 3. Gázrekordok óránként
gaz_oras_532 <- gas_teljes |>
  dplyr::mutate(
    ora = as.POSIXct(
      format(datetime, "%Y-%m-%d %H:00:00",
             tz = "UTC"),
      tz = "UTC"
    )
  ) |>
  dplyr::filter(
    ora >= as.POSIXct("2017-11-01", tz = "UTC"),
    ora < as.POSIXct("2018-04-01", tz = "UTC")
  ) |>
  dplyr::group_by(ora) |>
  dplyr::summarise(
    gazrekordok = dplyr::n(),
    gaz_haztartasok = dplyr::n_distinct(homeid),
    osszes_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    legnagyobb_rekord_kWh =
      max(gas_Wh, na.rm = TRUE) / 1000,
    .groups = "drop"
  )

# 4. Volt-e gázrekord a teljesen nullás órákban?
cat("\n--- Gázrekordok közös nullás órákban ---\n")

print(
  rendszer_532 |>
    dplyr::filter(teljes_nullas) |>
    dplyr::left_join(gaz_oras_532, by = "ora") |>
    dplyr::summarise(
      vizsgalt_orak = dplyr::n(),
      gazrekordos_orak = sum(!is.na(gazrekordok)),
      osszes_gazrekord = sum(gazrekordok, na.rm = TRUE)
    )
)

# 5. Gázfogyasztás a kiesések utáni első órában
cat("\n--- Kiesések utáni első órák ---\n")

kieses_utan_532 <- kiesesek_532 |>
  dplyr::mutate(
    utana_ora = vege + 3600
  ) |>
  dplyr::left_join(
    gaz_oras_532,
    by = c("utana_ora" = "ora")
  ) |>
  dplyr::arrange(dplyr::desc(osszes_kWh))

print(
  kieses_utan_532 |>
    dplyr::select(
      kezdet, orak, utana_ora,
      gaz_haztartasok, osszes_kWh,
      legnagyobb_rekord_kWh
    ) |>
    head(15)
)




# 533. R-lépés – Gázfogyasztás a közös nullás időszakok körül

# Óratípusok azonosítása
ora_tipus_533 <- rendszer_532 |>
  dplyr::mutate(
    elozo_nullas = dplyr::lag(
      teljes_nullas, default = FALSE
    ),
    ora_tipus = dplyr::case_when(
      teljes_nullas ~ "Kozos nullas ora",
      elozo_nullas ~ "Nullas idoszak utan",
      TRUE ~ "Egyeb ora"
    )
  ) |>
  dplyr::select(ora, ora_tipus)

# Gázrekordok hozzárendelése az óratípusokhoz
gaz_reszletes_533 <- gas_teljes |>
  dplyr::mutate(
    ora = as.POSIXct(
      format(datetime, "%Y-%m-%d %H:00:00", tz = "UTC"),
      tz = "UTC"
    ),
    fogyasztas_kWh = gas_Wh / 1000
  ) |>
  dplyr::inner_join(
    ora_tipus_533,
    by = "ora"
  )

# Óránkénti összesítés
gaz_oras_533 <- gaz_reszletes_533 |>
  dplyr::group_by(ora, ora_tipus) |>
  dplyr::summarise(
    haztartasok = dplyr::n_distinct(homeid),
    osszes_kWh = sum(fogyasztas_kWh, na.rm = TRUE),
    kWh_haztartasonkent =
      osszes_kWh / haztartasok,
    .groups = "drop"
  )

cat("\n--- Gázfogyasztás óratípusonként ---\n")

print(
  gaz_oras_533 |>
    dplyr::group_by(ora_tipus) |>
    dplyr::summarise(
      gazrekordos_orak = dplyr::n(),
      atlag_haztartasszam = mean(haztartasok),
      median_kWh_haztartasonkent =
        median(kWh_haztartasonkent),
      atlag_kWh_haztartasonkent =
        mean(kWh_haztartasonkent),
      .groups = "drop"
    )
)

cat("\n--- Egyedi gázrekordok eloszlása ---\n")

print(
  gaz_reszletes_533 |>
    dplyr::group_by(ora_tipus) |>
    dplyr::summarise(
      rekordok = dplyr::n(),
      median_kWh = median(fogyasztas_kWh, na.rm = TRUE),
      p95_kWh = as.numeric(
        quantile(fogyasztas_kWh, 0.95, na.rm = TRUE)
      ),
      p99_kWh = as.numeric(
        quantile(fogyasztas_kWh, 0.99, na.rm = TRUE)
      ),
      rekordok_30kWh_felett = sum(
        fogyasztas_kWh > 30, na.rm = TRUE
      ),
      .groups = "drop"
    )
)





# 534. R-lépés – Napi gázfogyasztás és adatsűrűség

gaz_napi_534 <- gas_teljes |>
  dplyr::mutate(
    datum = as.Date(datetime),
    honap = format(datetime, "%Y-%m")
  ) |>
  dplyr::filter(
    honap %in% c(
      "2017-11", "2017-12", "2018-01",
      "2018-02", "2018-03"
    )
  ) |>
  dplyr::group_by(homeid, datum, honap) |>
  dplyr::summarise(
    napi_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    rekordok = dplyr::n(),
    .groups = "drop"
  )

gaz_napi_havi_534 <- gaz_napi_534 |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    rekordos_napok = dplyr::n(),
    havi_kWh = sum(napi_kWh),
    atlag_rekordos_napi_kWh = mean(napi_kWh),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    honap_napjai = as.integer(
      as.Date(paste0(honap, "-01")) |>
        (\(x) seq(x, by = "month", length.out = 2)[2])()
      - as.Date(paste0(honap, "-01"))
    ),
    rekordos_napok_aranya =
      rekordos_napok / honap_napjai
  )

cat("\n--- Havi adatsűrűség ---\n")

print(
  gaz_napi_havi_534 |>
    dplyr::group_by(honap) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      legalabb_14_nap = sum(rekordos_napok >= 14),
      legalabb_25_nap = sum(rekordos_napok >= 25),
      median_rekordos_nap = median(rekordos_napok),
      .groups = "drop"
    )
)

cat("\n--- Háztartások megfigyelt napjainak száma ---\n")

print(
  gaz_napi_534 |>
    dplyr::group_by(homeid) |>
    dplyr::summarise(
      napok = dplyr::n_distinct(datum),
      honapok = dplyr::n_distinct(honap),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      minimum_nap = min(napok),
      median_nap = median(napok),
      maximum_nap = max(napok),
      legalabb_30_nap = sum(napok >= 30),
      legalabb_60_nap = sum(napok >= 60),
      legalabb_90_nap = sum(napok >= 90)
    )
)






# 534. R-lépés – Javítás: havi adatsűrűség

gaz_napi_havi_534 <- gaz_napi_534 |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    rekordos_napok = dplyr::n(),
    havi_kWh = sum(napi_kWh),
    atlag_rekordos_napi_kWh = mean(napi_kWh),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    honap_napjai = as.integer(
      c(
        "2017-11" = 30,
        "2017-12" = 31,
        "2018-01" = 31,
        "2018-02" = 28,
        "2018-03" = 31
      )[honap]
    ),
    rekordos_napok_aranya =
      rekordos_napok / honap_napjai
  )

cat("\n--- Havi adatsűrűség ---\n")

print(
  gaz_napi_havi_534 |>
    dplyr::group_by(honap) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      legalabb_14_nap = sum(rekordos_napok >= 14),
      legalabb_25_nap = sum(rekordos_napok >= 25),
      median_rekordos_nap = median(rekordos_napok),
      .groups = "drop"
    )
)

cat("\n--- Háztartások megfigyelt napjainak száma ---\n")

print(
  gaz_napi_534 |>
    dplyr::group_by(homeid) |>
    dplyr::summarise(
      napok = dplyr::n_distinct(datum),
      honapok = dplyr::n_distinct(honap),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      minimum_nap = min(napok),
      median_nap = median(napok),
      maximum_nap = max(napok),
      legalabb_30_nap = sum(napok >= 30),
      legalabb_60_nap = sum(napok >= 60),
      legalabb_90_nap = sum(napok >= 90)
    )
)




# 535. R-lépés – A teljes téli gázminta vizsgálata

gaz_teljes_tel_535 <- gaz_napi_534 |>
  dplyr::filter(
    honap %in% c("2017-12", "2018-01", "2018-02")
  ) |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    rekordos_napok = dplyr::n_distinct(datum),
    rekordos_honapok = dplyr::n_distinct(honap),
    teli_kWh = sum(napi_kWh, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n--- Teljes téli gázminta ---\n")

print(
  gaz_teljes_tel_535 |>
    dplyr::summarise(
      legalabb_egy_nap = dplyr::n(),
      mindharom_honap = sum(rekordos_honapok == 3),
      legalabb_14_nap = sum(rekordos_napok >= 14),
      legalabb_30_nap = sum(rekordos_napok >= 30),
      legalabb_60_nap = sum(rekordos_napok >= 60),
      legalabb_75_nap = sum(rekordos_napok >= 75),
      median_rekordos_nap = median(rekordos_napok)
    )
)

cat("\n--- Korábbi 151 háztartásos mintához képest ---\n")

print(
  gaz_teljes_tel_535 |>
    dplyr::mutate(
      korabbi_mintaban =
        homeid %in% gaz_teli_id_530
    ) |>
    dplyr::group_by(korabbi_mintaban) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      median_nap = median(rekordos_napok),
      legalabb_30_nap = sum(rekordos_napok >= 30),
      legalabb_60_nap = sum(rekordos_napok >= 60),
      .groups = "drop"
    )
)

cat("\n--- Rekordos napok eloszlása ---\n")

print(
  summary(gaz_teljes_tel_535$rekordos_napok)
)




# 536. R-lépés – Villamosenergia-klaszterezési objektumok

objektumok_536 <- ls(envir = .GlobalEnv)

jeloltek_536 <- grep(
  "klasz|cluster|pam|vill|electric|profil|ward",
  objektumok_536,
  value = TRUE,
  ignore.case = TRUE
)

cat("\n--- Lehetséges klaszterezési objektumok ---\n")
print(jeloltek_536)

cat("\n--- Az adatállományok szerkezete ---\n")

for (nev in jeloltek_536) {
  
  adat <- get(nev, envir = .GlobalEnv)
  
  if (is.data.frame(adat)) {
    
    cat("\n", nev, "\n")
    cat("Sorok:", nrow(adat),
        "| Oszlopok:", ncol(adat), "\n")
    
    cat("Első változók:\n")
    print(head(names(adat), 12))
    
    if ("homeid" %in% names(adat)) {
      cat(
        "Különböző háztartások:",
        dplyr::n_distinct(adat$homeid),
        "\n"
      )
    }
  }
}





# 537. R-lépés – Közös minta és korábbi klaszterezés

villany_id_537 <- unique(
  klaszter_jeloltek_420$homeid
)

gaz_id_537 <- unique(
  gaz_teljes_tel_535$homeid
)

kozos_id_537 <- intersect(
  villany_id_537,
  gaz_id_537
)

cat("\n--- Közös elemzési minta ---\n")

cat("Villamosenergia-profillal:", length(villany_id_537), "\n")
cat("Téli gázrekorddal:", length(gaz_id_537), "\n")
cat("Mindkettővel:", length(kozos_id_537), "\n")

cat(
  "Villamosenergia-profil, de nincs gázrekord:",
  length(setdiff(villany_id_537, gaz_id_537)),
  "\n"
)

cat("\n--- Közös háztartások gázadatainak sűrűsége ---\n")

print(
  gaz_teljes_tel_535 |>
    dplyr::filter(homeid %in% kozos_id_537) |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      mindharom_honap = sum(rekordos_honapok == 3),
      legalabb_30_nap = sum(rekordos_napok >= 30),
      legalabb_60_nap = sum(rekordos_napok >= 60),
      median_nap = median(rekordos_napok)
    )
)

cat("\n--- Korábbi Ward-objektum ---\n")

print(class(ward_421))

if (inherits(ward_421, "hclust")) {
  cat("Módszer:", ward_421$method, "\n")
  cat("Háztartások száma:", length(ward_421$order), "\n")
}

cat("\n--- Korábbi klaszterezési mátrix ---\n")

print(class(klaszter_matrix_421))
print(dim(klaszter_matrix_421))
print(colnames(klaszter_matrix_421))

cat("\n--- Villamosenergia-profilváltozók hiányzó értékei ---\n")

print(
  colSums(is.na(klaszter_jeloltek_420))
)




# 538. R-lépés – Külső hőmérsékleti adatok azonosítása

homerseklet_objektumok_538 <- grep(
  "temp|weather|outdoor|outside|kult|meteo|climate",
  ls(envir = .GlobalEnv),
  value = TRUE,
  ignore.case = TRUE
)

cat("\n--- Hőmérséklethez kapcsolódó objektumok ---\n")
print(homerseklet_objektumok_538)

cat("\n--- Adatállományok szerkezete ---\n")

for (nev in homerseklet_objektumok_538) {
  
  adat <- get(nev, envir = .GlobalEnv)
  
  if (is.data.frame(adat)) {
    
    cat("\nObjektum:", nev, "\n")
    cat(
      "Méret:", nrow(adat), "sor,",
      ncol(adat), "oszlop\n"
    )
    
    cat("Változók:\n")
    print(head(names(adat), 15))
    
  } else {
    
    cat(
      "\nObjektum:", nev,
      "| Osztály:", paste(class(adat), collapse = ", "),
      "| Hossz:", length(adat), "\n"
    )
  }
}



# 539. R-lépés – Kültéri hőmérsékleti adatok keresése

cat("\n--- Összes hőmérséklet-érzékelő helyiségtípusai ---\n")

print(
  temperature_inventory |>
    dplyr::count(room_type, sort = TRUE),
  n = Inf
)

cat("\n--- Feldolgozott téli hőmérsékleti adatok ---\n")

print(
  winter_temperature |>
    dplyr::group_by(room_type) |>
    dplyr::summarise(
      haztartasok = dplyr::n_distinct(homeid),
      rekordok = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(haztartasok)),
  n = Inf
)

cat("\n--- Kültérinek jelölt érzékelők ---\n")

kulteri_szenzorok_539 <- temperature_inventory |>
  dplyr::filter(
    grepl(
      "outside|outdoor|external|garden",
      room_type,
      ignore.case = TRUE
    )
  )

cat(
  "Kültéri érzékelők:",
  nrow(kulteri_szenzorok_539), "\n"
)

cat(
  "Érintett háztartások:",
  dplyr::n_distinct(kulteri_szenzorok_539$homeid),
  "\n"
)

print(head(kulteri_szenzorok_539, 10))





# 540. R-lépés – Meteorológiai fájlok keresése

ideal_gyoker_540 <- dirname(
  dirname(
    dirname(prop_gaz_fajl)
  )
)

cat("\n--- IDEAL-adatbázis gyökérkönyvtára ---\n")
print(ideal_gyoker_540)

cat("\n--- Főkönyvtárak ---\n")
print(
  basename(
    list.dirs(
      ideal_gyoker_540,
      recursive = FALSE
    )
  )
)

cat("\n--- Meteorológiai fájlok keresése ---\n")

idojaras_fajlok_540 <- list.files(
  ideal_gyoker_540,
  pattern = "weather|meteo|forecast|weatherfeed",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

cat(
  "Talált fájlok száma:",
  length(idojaras_fajlok_540),
  "\n"
)

print(
  head(
    data.frame(
      fajl = basename(idojaras_fajlok_540),
      utvonal = idojaras_fajlok_540
    ),
    40
  ),
  row.names = FALSE
)




# 541. R-lépés – Forecast-adatállomány szerkezetének vizsgálata

forecast_fajl_541 <- idojaras_fajlok_540[
  basename(idojaras_fajlok_540) == "forecast.csv.gz"
][1]

cat("\n--- Fájl mérete ---\n")

print(
  round(file.info(forecast_fajl_541)$size / 1024^2, 2)
)

cat("\n--- Első 6 sor (eredeti formátumban) ---\n")

kapcsolat_541 <- gzfile(forecast_fajl_541, open = "rt")

forecast_sorok_541 <- readLines(
  kapcsolat_541,
  n = 6,
  warn = FALSE
)

close(kapcsolat_541)

cat(
  paste(forecast_sorok_541, collapse = "\n"),
  "\n"
)

cat("\n--- Változónevek és mintamegfigyelések ---\n")

forecast_minta_541 <- read.csv(
  text = paste(forecast_sorok_541, collapse = "\n"),
  check.names = FALSE
)

print(names(forecast_minta_541))
print(forecast_minta_541, row.names = FALSE)




# 542. R-lépés – Forecast-adatok helyes beolvasása

forecast_542 <- read.delim(
  gzfile(forecast_fajl_541),
  header = TRUE,
  sep = "\t",
  stringsAsFactors = FALSE
)

forecast_542$dateforecastfor <- as.Date(
  forecast_542$dateforecastfor
)

forecast_542$dateforecastmade <- as.Date(
  forecast_542$dateforecastmade
)

cat("\n--- Adatállomány mérete ---\n")
print(dim(forecast_542))

cat("\n--- Változók ---\n")
print(names(forecast_542))

cat("\n--- Időbeli lefedettség ---\n")
print(
  range(forecast_542$dateforecastfor, na.rm = TRUE)
)

cat("\n--- Földrajzi térségek ---\n")
print(
  table(forecast_542$locationid)
)

cat("\n--- A vizsgált fűtési időszak adatai ---\n")

forecast_tel_542 <- forecast_542 |>
  dplyr::filter(
    dateforecastfor >= as.Date("2017-11-01"),
    dateforecastfor <= as.Date("2018-03-31")
  )

print(
  forecast_tel_542 |>
    dplyr::mutate(
      honap = format(dateforecastfor, "%Y-%m")
    ) |>
    dplyr::count(locationid, honap)
)

cat("\n--- Téli rekordok száma ---\n")
print(nrow(forecast_tel_542))

cat("\n--- Mintamegfigyelések ---\n")
print(head(forecast_tel_542, 5))





# 543. R-lépés – Korábbi Open-Meteo-adatok ellenőrzése

idojaras_objektumok_543 <- c(
  "weather_edinburgh_244",
  "weather_raw_244",
  "weather_url_243",
  "weather_url_244"
)

for (nev in idojaras_objektumok_543) {
  
  cat("\n---", nev, "---\n")
  
  if (!exists(nev, envir = .GlobalEnv)) {
    cat("Nem található a munkakörnyezetben.\n")
    next
  }
  
  adat <- get(nev, envir = .GlobalEnv)
  
  cat("Osztály:", paste(class(adat), collapse = ", "), "\n")
  
  if (is.data.frame(adat)) {
    cat("Méret:", nrow(adat), "x", ncol(adat), "\n")
    print(names(adat))
    print(head(adat, 3))
    
    if ("datetime" %in% names(adat)) {
      cat("Időbeli lefedettség:\n")
      print(range(adat$datetime, na.rm = TRUE))
    }
  } else {
    print(utils::head(adat, 3))
  }
}




# 544. R-lépés – Environment objektumainak átvizsgálása

objektumok_544 <- ls(envir = .GlobalEnv)

cat("\n--- Összes objektum száma ---\n")
print(length(objektumok_544))

# Keresőkifejezések
minta_544 <- paste(
  c(
    "weather", "meteo", "outdoor", "outside",
    "external", "climate", "forecast",
    "idojar", "kulso", "kult",
    "homersek", "temperature", "temp",
    "open.meteo"
  ),
  collapse = "|"
)

# Objektumok nevének keresése
cat("\n--- Név alapján lehetséges objektumok ---\n")

print(
  grep(
    minta_544,
    objektumok_544,
    value = TRUE,
    ignore.case = TRUE
  )
)

# Adatkeretek változóneveinek vizsgálata
talalatok_544 <- list()

for (nev in objektumok_544) {
  
  adat <- get(nev, envir = .GlobalEnv)
  
  if (!is.data.frame(adat)) next
  
  egyezo_valtozok <- grep(
    minta_544,
    names(adat),
    value = TRUE,
    ignore.case = TRUE
  )
  
  if (length(egyezo_valtozok) > 0) {
    
    talalatok_544[[nev]] <- data.frame(
      objektum = nev,
      sorok = nrow(adat),
      oszlopok = ncol(adat),
      egyezo_valtozok = paste(
        egyezo_valtozok,
        collapse = ", "
      )
    )
  }
}

cat("\n--- Meteorológiai változókat tartalmazó adatkeretek ---\n")

if (length(talalatok_544) > 0) {
  
  eredmeny_544 <- dplyr::bind_rows(talalatok_544)
  
  print(
    eredmeny_544,
    row.names = FALSE
  )
  
} else {
  
  cat("Nem találtunk megfelelő változónevet.\n")
  
}




# 545. R-lépés – Open-Meteo történeti hőmérséklet

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite")
}

weather_url_545 <- paste0(
  "https://archive-api.open-meteo.com/v1/archive?",
  "latitude=55.9533&longitude=-3.1883",
  "&start_date=2017-11-01",
  "&end_date=2018-03-31",
  "&hourly=temperature_2m",
  "&daily=temperature_2m_mean",
  "&timezone=GMT",
  "&models=era5"
)

weather_raw_545 <- jsonlite::fromJSON(
  weather_url_545
)

weather_hourly_545 <- data.frame(
  datetime = as.POSIXct(
    weather_raw_545$hourly$time,
    format = "%Y-%m-%dT%H:%M",
    tz = "UTC"
  ),
  outdoor_temp_C =
    weather_raw_545$hourly$temperature_2m
)

weather_daily_545 <- data.frame(
  datum = as.Date(weather_raw_545$daily$time),
  outdoor_temp_C =
    weather_raw_545$daily$temperature_2m_mean
)

cat("\n--- Óránkénti meteorológiai adatok ---\n")
print(dim(weather_hourly_545))
print(range(weather_hourly_545$datetime))

cat("\n--- Napi meteorológiai adatok ---\n")
print(dim(weather_daily_545))
print(range(weather_daily_545$datum))
print(head(weather_daily_545, 5))

cat("\n--- Havi átlaghőmérsékletek ---\n")

print(
  weather_daily_545 |>
    dplyr::mutate(
      honap = format(datum, "%Y-%m")
    ) |>
    dplyr::group_by(honap) |>
    dplyr::summarise(
      napok = dplyr::n(),
      atlag_C = round(mean(outdoor_temp_C, na.rm = TRUE), 2),
      min_C = min(outdoor_temp_C, na.rm = TRUE),
      max_C = max(outdoor_temp_C, na.rm = TRUE),
      .groups = "drop"
    )
)

# Külön mentés, hogy később se veszítsük el
saveRDS(
  weather_daily_545,
  "weather_edinburgh_daily_2017_2018.rds"
)



# 546. R-lépés – Háztartások térségi besorolása

cat("\n--- Korábbi földrajzi objektumok ---\n")

print(
  sapply(
    c(
      "home_metadata",
      "weather_locations_245",
      "weather_regions_245",
      "home_locations_246",
      "electricity_weather_246"
    ),
    exists,
    envir = .GlobalEnv
  )
)

if (exists("home_metadata") &&
    all(c("homeid", "location") %in% names(home_metadata))) {
  
  cat("\n--- Teljes IDEAL-minta térségenként ---\n")
  
  print(
    home_metadata |>
      dplyr::count(location, sort = TRUE)
  )
  
  kozos_tersegek_546 <- home_metadata |>
    dplyr::filter(homeid %in% kozos_id_537) |>
    dplyr::select(homeid, location) |>
    dplyr::distinct()
  
  cat("\n--- Közös villamosenergia–gáz minta térségenként ---\n")
  
  print(
    kozos_tersegek_546 |>
      dplyr::count(location, sort = TRUE)
  )
  
  cat("\n--- Térségi besorolással rendelkező háztartások ---\n")
  
  cat(
    nrow(kozos_tersegek_546),
    "/",
    length(kozos_id_537),
    "\n"
  )
  
} else {
  
  cat(
    "\nA home_metadata vagy a szükséges változók",
    "nem találhatók.\n"
  )
  
}




# 547. R-lépés – Földrajzi változók keresése a home_data-ban

cat("\n--- home_data változónevei ---\n")
print(names(home_data))

cat("\n--- Földrajzi besorolásra utaló változók ---\n")

foldrajzi_valtozok_547 <- grep(
  "location|region|area|district|weather|postcode|city|local",
  names(home_data),
  value = TRUE,
  ignore.case = TRUE
)

print(foldrajzi_valtozok_547)

cat("\n--- Első 5 háztartás metaadatai ---\n")

print(
  head(home_data, 5),
  width = Inf
)

if (length(foldrajzi_valtozok_547) > 0) {
  
  cat("\n--- Földrajzi változók értékei ---\n")
  
  for (nev in foldrajzi_valtozok_547) {
    cat("\nVáltozó:", nev, "\n")
    print(table(home_data[[nev]], useNA = "ifany"))
  }
}





# 547. R-lépés – Javítás: térségi besorolások

cat("\n--- Első 10 háztartás térsége ---\n")

print(
  head(
    home_data[, c("homeid", "location")],
    10
  ),
  row.names = FALSE
)

cat("\n--- Teljes IDEAL-minta térségenként ---\n")

print(
  home_data |>
    dplyr::count(location, sort = TRUE)
)

# A közös villamosenergia–gáz minta térségei
kozos_tersegek_547 <- home_data |>
  dplyr::filter(homeid %in% kozos_id_537) |>
  dplyr::select(homeid, location) |>
  dplyr::distinct()

cat("\n--- Közös 151 háztartás térségenként ---\n")

print(
  kozos_tersegek_547 |>
    dplyr::count(location, sort = TRUE)
)

cat("\n--- Térségi besorolás ellenőrzése ---\n")

cat(
  "Közös mintában:",
  length(kozos_id_537), "\n"
)

cat(
  "Térséggel azonosított:",
  sum(!is.na(kozos_tersegek_547$location)),
  "\n"
)

cat(
  "Hiányzó térségi besorolás:",
  length(setdiff(
    kozos_id_537,
    kozos_tersegek_547$homeid[
      !is.na(kozos_tersegek_547$location)
    ]
  )),
  "\n"
)




# 548. R-lépés – Háztartás-azonosítók egységesítése

home_locations_548 <- home_data |>
  dplyr::mutate(
    homeid = paste0(
      "home",
      sub("^home", "", as.character(homeid))
    )
  ) |>
  dplyr::select(homeid, location) |>
  dplyr::distinct()

# A közös villamosenergia–gáz minta térségei
kozos_tersegek_548 <- data.frame(
  homeid = kozos_id_537
) |>
  dplyr::left_join(
    home_locations_548,
    by = "homeid"
  )

cat("\n--- Közös 151 háztartás térségenként ---\n")

print(
  kozos_tersegek_548 |>
    dplyr::count(location, sort = TRUE)
)

cat("\n--- Összekapcsolás ellenőrzése ---\n")

cat(
  "Közös mintában:",
  nrow(kozos_tersegek_548), "\n"
)

cat(
  "Térségi besorolással rendelkezik:",
  sum(!is.na(kozos_tersegek_548$location)),
  "\n"
)

cat(
  "Hiányzó térségi besorolás:",
  sum(is.na(kozos_tersegek_548$location)),
  "\n"
)

cat("\n--- Első 10 háztartás ---\n")

print(
  head(kozos_tersegek_548, 10),
  row.names = FALSE
)




# 549. R-lépés – Öt térség történeti hőmérséklete

weather_locations_549 <- data.frame(
  location = c(
    "Edinburgh",
    "Midlothian",
    "EastLothian",
    "WestLothian",
    "Fife"
  ),
  latitude = c(
    55.9533, 55.8931, 55.9560, 55.8834, 56.1967
  ),
  longitude = c(
    -3.1883, -3.0681, -2.7740, -3.5221, -3.1732
  )
)

weather_regions_549 <- dplyr::bind_rows(
  lapply(seq_len(nrow(weather_locations_549)), function(i) {
    
    regio <- weather_locations_549[i, ]
    
    url <- paste0(
      "https://archive-api.open-meteo.com/v1/archive?",
      "latitude=", regio$latitude,
      "&longitude=", regio$longitude,
      "&start_date=2017-11-01",
      "&end_date=2018-03-31",
      "&daily=temperature_2m_mean",
      "&timezone=GMT",
      "&models=era5"
    )
    
    adat <- jsonlite::fromJSON(url)
    
    if (is.null(adat$daily$time) ||
        length(adat$daily$time) != 151) {
      stop(paste("Hiányos meteorológiai adatok:", regio$location))
    }
    
    data.frame(
      location = regio$location,
      datum = as.Date(adat$daily$time),
      outdoor_temp_C = adat$daily$temperature_2m_mean
    )
  })
)

cat("\n--- Meteorológiai adatok térségenként ---\n")

print(
  weather_regions_549 |>
    dplyr::group_by(location) |>
    dplyr::summarise(
      napok = dplyr::n(),
      hianyzo = sum(is.na(outdoor_temp_C)),
      atlag_C = round(mean(outdoor_temp_C, na.rm = TRUE), 2),
      minimum_C = min(outdoor_temp_C, na.rm = TRUE),
      maximum_C = max(outdoor_temp_C, na.rm = TRUE),
      .groups = "drop"
    )
)

cat("\n--- Teljes adatállomány ---\n")
print(dim(weather_regions_549))

# Adatok megőrzése
saveRDS(
  weather_regions_549,
  "weather_regions_daily_2017_2018.rds"
)



# 550. R-lépés – Gázfogyasztás és külső hőmérséklet

# 1. A 151 közös háztartás napi gázadatai
gaz_idojaras_550 <- gaz_napi_534 |>
  dplyr::filter(homeid %in% kozos_id_537) |>
  dplyr::left_join(
    kozos_tersegek_548,
    by = "homeid"
  ) |>
  dplyr::left_join(
    weather_regions_549,
    by = c("location", "datum")
  )

cat("\n--- Összekapcsolás ellenőrzése ---\n")

print(
  gaz_idojaras_550 |>
    dplyr::summarise(
      haztartasok = dplyr::n_distinct(homeid),
      napi_megfigyelesek = dplyr::n(),
      hianyzo_terseg = sum(is.na(location)),
      hianyzo_homerseklet = sum(is.na(outdoor_temp_C))
    )
)

# 2. Háztartásonkénti megfigyelési mennyiség
gaz_hofok_profil_550 <- gaz_idojaras_550 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    napok = sum(
      !is.na(napi_kWh) & !is.na(outdoor_temp_C)
    ),
    min_kulso_C = min(outdoor_temp_C, na.rm = TRUE),
    max_kulso_C = max(outdoor_temp_C, na.rm = TRUE),
    homersekleti_tartomany =
      max_kulso_C - min_kulso_C,
    atlag_napi_kWh = mean(napi_kWh, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n--- Háztartásonkénti megfigyelések ---\n")

print(
  summary(
    gaz_hofok_profil_550[
      c(
        "napok",
        "homersekleti_tartomany",
        "atlag_napi_kWh"
      )
    ]
  )
)

cat("\n--- Hőmérsékleti görbéhez lehetséges minta ---\n")

print(
  gaz_hofok_profil_550 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      legalabb_30_nap = sum(napok >= 30),
      legalabb_60_nap = sum(napok >= 60),
      legalabb_90_nap = sum(napok >= 90),
      legalabb_5_fok_tartomany =
        sum(homersekleti_tartomany >= 5),
      legalabb_30_nap_es_5_fok =
        sum(napok >= 30 &
              homersekleti_tartomany >= 5)
    )
)

cat("\n--- Napi fogyasztás szélsőértékei ---\n")

print(
  quantile(
    gaz_idojaras_550$napi_kWh,
    probs = c(0, 0.25, 0.5, 0.75, 0.95, 0.99, 1),
    na.rm = TRUE
  )
)





# 551. R-lépés – Kiugró napi gázfogyasztások vizsgálata

# 1. A húsz legnagyobb napi fogyasztás
kiugro_napok_551 <- gaz_idojaras_550 |>
  dplyr::arrange(dplyr::desc(napi_kWh)) |>
  dplyr::slice_head(n = 20) |>
  dplyr::select(
    homeid, datum, napi_kWh,
    rekordok, outdoor_temp_C
  )

# 2. A mögöttük álló egyedi gázrekordok
kiugro_reszletek_551 <- gas_teljes |>
  dplyr::mutate(
    datum = as.Date(datetime),
    rekord_kWh = gas_Wh / 1000
  ) |>
  dplyr::inner_join(
    kiugro_napok_551 |>
      dplyr::select(homeid, datum),
    by = c("homeid", "datum")
  ) |>
  dplyr::group_by(homeid, datum) |>
  dplyr::summarise(
    legnagyobb_rekord_kWh =
      max(rekord_kWh, na.rm = TRUE),
    harom_legnagyobb_kWh =
      sum(sort(rekord_kWh, decreasing = TRUE)[
        seq_len(min(3, dplyr::n()))
      ]),
    max_elozo_idokoz_ora =
      if (all(is.na(hours_since_previous))) NA_real_
    else max(hours_since_previous, na.rm = TRUE),
    .groups = "drop"
  )

# 3. A kiugró napok jellemzői
eredmeny_551 <- kiugro_napok_551 |>
  dplyr::left_join(
    kiugro_reszletek_551,
    by = c("homeid", "datum")
  ) |>
  dplyr::mutate(
    legnagyobb_rekord_aranya =
      round(100 * legnagyobb_rekord_kWh / napi_kWh, 1)
  )

cat("\n--- Húsz legmagasabb napi gázfogyasztás ---\n")

print(
  as.data.frame(eredmeny_551),
  row.names = FALSE
)

cat("\n--- Szélsőértékes napok összesítése ---\n")

print(
  eredmeny_551 |>
    dplyr::summarise(
      erintett_haztartasok = dplyr::n_distinct(homeid),
      egy_rekord_dominanja = sum(
        legnagyobb_rekord_aranya >= 80,
        na.rm = TRUE
      ),
      median_legnagyobb_rekord_arany =
        median(legnagyobb_rekord_aranya, na.rm = TRUE),
      median_max_idokoz_ora =
        median(max_elozo_idokoz_ora, na.rm = TRUE)
    )
)


# 552. R-lépés – Gázrekordok időköz szerinti vizsgálata

gaz_idokoz_552 <- gas_teljes |>
  dplyr::filter(
    homeid %in% kozos_id_537,
    as.Date(datetime) >= as.Date("2017-11-01"),
    as.Date(datetime) <= as.Date("2018-03-31")
  ) |>
  dplyr::mutate(
    kWh = gas_Wh / 1000,
    idokoz_kategoria = dplyr::case_when(
      is.na(hours_since_previous) ~ "Ismeretlen",
      hours_since_previous <= 1 ~ "0-1 ora",
      hours_since_previous <= 6 ~ "1-6 ora",
      hours_since_previous <= 24 ~ "6-24 ora",
      hours_since_previous <= 72 ~ "24-72 ora",
      TRUE ~ "72 ora felett"
    )
  )

ossz_kWh_552 <- sum(gaz_idokoz_552$kWh, na.rm = TRUE)
ossz_rekord_552 <- nrow(gaz_idokoz_552)

cat("\n--- Rekordok és energia időköz szerint ---\n")

print(
  gaz_idokoz_552 |>
    dplyr::group_by(idokoz_kategoria) |>
    dplyr::summarise(
      rekordok = dplyr::n(),
      haztartasok = dplyr::n_distinct(homeid),
      osszes_kWh = sum(kWh, na.rm = TRUE),
      median_rekord_kWh = median(kWh, na.rm = TRUE),
      maximum_rekord_kWh = max(kWh, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      rekord_arany_pct = round(
        100 * rekordok / ossz_rekord_552, 2
      ),
      energia_arany_pct = round(
        100 * osszes_kWh / ossz_kWh_552, 2
      )
    )
)

cat("\n--- Hosszú szünetek hatása háztartásonként ---\n")

haztartasi_idokoz_552 <- gaz_idokoz_552 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    osszes_kWh = sum(kWh, na.rm = TRUE),
    hosszu_kWh = sum(
      kWh[!is.na(hours_since_previous) &
            hours_since_previous > 24],
      na.rm = TRUE
    ),
    hosszu_arany = 100 * hosszu_kWh / osszes_kWh,
    .groups = "drop"
  )

print(
  haztartasi_idokoz_552 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      median_hosszu_arany = median(hosszu_arany),
      p90_hosszu_arany = as.numeric(
        quantile(hosszu_arany, 0.90)
      ),
      arany_10_pct_felett = sum(hosszu_arany > 10),
      arany_25_pct_felett = sum(hosszu_arany > 25)
    )
)




# 553. R-lépés – Bizonytalan gázrekordok és napok

# 1. Hosszú szünet utáni rekordok jelölése
gaz_jelolt_553 <- gaz_idokoz_552 |>
  dplyr::mutate(
    datum = as.Date(datetime),
    hosszu_szunet = !is.na(hours_since_previous) &
      hours_since_previous > 24
  )

# 2. Napi adatminőségi mutatók
gaz_napi_minoseg_553 <- gaz_jelolt_553 |>
  dplyr::group_by(homeid, datum) |>
  dplyr::summarise(
    napi_kWh = sum(kWh, na.rm = TRUE),
    hosszu_rekordok = sum(hosszu_szunet),
    hosszu_kWh = sum(
      kWh[hosszu_szunet],
      na.rm = TRUE
    ),
    hosszu_arany = dplyr::if_else(
      napi_kWh > 0,
      100 * hosszu_kWh / napi_kWh,
      NA_real_
    ),
    .groups = "drop"
  )

# 3. Háztartásonkénti összesítés
gaz_minoseg_haz_553 <- gaz_napi_minoseg_553 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    osszes_nap = dplyr::n(),
    erintett_nap = sum(hosszu_rekordok > 0),
    erintetlen_nap = sum(hosszu_rekordok == 0),
    osszes_kWh = sum(napi_kWh),
    hosszu_kWh = sum(hosszu_kWh),
    hosszu_arany_pct =
      100 * hosszu_kWh / osszes_kWh,
    .groups = "drop"
  )

cat("\n--- Az összes háztartás áttekintése ---\n")

print(
  gaz_minoseg_haz_553 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      erintett_napok = sum(erintett_nap),
      erintetlen_napok = sum(erintetlen_nap),
      legalabb_60_erintetlen_nap =
        sum(erintetlen_nap >= 60),
      legalabb_90_erintetlen_nap =
        sum(erintetlen_nap >= 90)
    )
)

cat("\n--- 10% feletti érintettségű háztartások ---\n")

print(
  as.data.frame(
    gaz_minoseg_haz_553 |>
      dplyr::filter(hosszu_arany_pct > 10) |>
      dplyr::arrange(
        dplyr::desc(hosszu_arany_pct)
      ) |>
      dplyr::mutate(
        hosszu_arany_pct =
          round(hosszu_arany_pct, 2)
      )
  ),
  row.names = FALSE
)

cat("\n--- Érintetlen napok eloszlása ---\n")

print(
  summary(gaz_minoseg_haz_553$erintetlen_nap)
)




# 554. R-lépés – Robusztus gázfogyasztási görbék

# 1. Napi adatok és adatminőség összekapcsolása

gaz_modell_adat_554 <- gaz_idojaras_550 |>
  dplyr::left_join(
    gaz_napi_minoseg_553 |>
      dplyr::select(homeid, datum, hosszu_rekordok),
    by = c("homeid", "datum")
  ) |>
  dplyr::mutate(
    futesi_foknap = pmax(0, 15 - outdoor_temp_C)
  ) |>
  dplyr::filter(
    hosszu_rekordok == 0,
    is.finite(napi_kWh),
    is.finite(outdoor_temp_C),
    napi_kWh >= 0
  )

# 2. Háztartásonkénti adatalkalmasság

alkalmassag_554 <- gaz_modell_adat_554 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    napok = dplyr::n(),
    hofok_tartomany =
      max(outdoor_temp_C) - min(outdoor_temp_C),
    alkalmas = napok >= 30 & hofok_tartomany >= 5,
    .groups = "drop"
  )

cat("\n--- Görbebecslésre alkalmas háztartások ---\n")

print(
  alkalmassag_554 |>
    dplyr::count(alkalmas)
)

# 3. Robusztus regresszió háztartásonként

if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("A MASS csomag szükséges.")
}

modellezheto_id_554 <- alkalmassag_554 |>
  dplyr::filter(alkalmas) |>
  dplyr::pull(homeid)

adat_lista_554 <- split(
  gaz_modell_adat_554 |>
    dplyr::filter(homeid %in% modellezheto_id_554),
  gaz_modell_adat_554 |>
    dplyr::filter(homeid %in% modellezheto_id_554) |>
    dplyr::pull(homeid)
)

gaz_modellek_554 <- dplyr::bind_rows(
  lapply(names(adat_lista_554), function(id) {
    
    adat <- adat_lista_554[[id]]
    
    modell <- tryCatch(
      MASS::rlm(
        napi_kWh ~ futesi_foknap,
        data = adat,
        maxit = 200
      ),
      error = function(e) NULL
    )
    
    if (is.null(modell)) {
      return(data.frame(
        homeid = id,
        napok = nrow(adat),
        gaz_5C_kWh = NA_real_,
        gaz_hofok_erzekenyseg = NA_real_,
        maradek_MAD_kWh = NA_real_
      ))
    }
    
    beta <- unname(coef(modell)[2])
    alfa <- unname(coef(modell)[1])
    
    data.frame(
      homeid = id,
      napok = nrow(adat),
      gaz_5C_kWh = alfa + beta * 10,
      gaz_hofok_erzekenyseg = beta,
      maradek_MAD_kWh = mad(residuals(modell))
    )
  })
)

# 4. Eredmények ellenőrzése

cat("\n--- Sikeres modellek ---\n")

cat(
  "Becsült háztartások:",
  nrow(gaz_modellek_554), "\n"
)

cat(
  "Hiányzó becslések:",
  sum(!is.finite(gaz_modellek_554$gaz_5C_kWh) |
        !is.finite(gaz_modellek_554$gaz_hofok_erzekenyseg)),
  "\n"
)

cat("\n--- Becsült gázprofil-változók ---\n")

print(
  summary(
    gaz_modellek_554[
      c(
        "gaz_5C_kWh",
        "gaz_hofok_erzekenyseg",
        "maradek_MAD_kWh"
      )
    ]
  )
)

cat("\n--- Szokatlan becslések ---\n")

print(
  gaz_modellek_554 |>
    dplyr::summarise(
      negativ_5C_fogyasztas = sum(
        gaz_5C_kWh < 0, na.rm = TRUE
      ),
      negativ_hofok_erzekenyseg = sum(
        gaz_hofok_erzekenyseg < 0, na.rm = TRUE
      )
    )
)

cat("\n--- Első 10 becsült háztartás ---\n")

print(
  head(gaz_modellek_554, 10),
  row.names = FALSE
)





# 555. R-lépés – Közös villamosenergia–gáz profilok

# A hat korábban kialakított villamosenergia-változó
villany_valtozok_555 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas"
)

cat("\n--- Villamosenergia-adatbázis változói ---\n")
print(names(klaszter_jeloltek_420))

cat("\n--- A szükséges változók ellenőrzése ---\n")

hianyzok_555 <- setdiff(
  c("homeid", villany_valtozok_555),
  names(klaszter_jeloltek_420)
)

print(hianyzok_555)

if (length(hianyzok_555) > 0) {
  cat(
    "\nAz egyesítés előtt ellenőrizni kell",
    "a hiányzó változóneveket.\n"
  )
} else {
  
  # Háztartás-azonosítók egységesítése
  villany_profil_555 <- klaszter_jeloltek_420 |>
    dplyr::mutate(
      homeid = paste0(
        "home",
        sub("^home", "", as.character(homeid))
      )
    ) |>
    dplyr::select(
      dplyr::all_of(c("homeid", villany_valtozok_555))
    )
  
  # Közös háztartási profil
  kozos_profil_555 <- villany_profil_555 |>
    dplyr::inner_join(
      gaz_modellek_554 |>
        dplyr::select(
          homeid,
          napok,
          gaz_5C_kWh,
          gaz_hofok_erzekenyseg,
          maradek_MAD_kWh
        ),
      by = "homeid"
    )
  
  cat("\n--- Közös profiladatbázis mérete ---\n")
  print(dim(kozos_profil_555))
  
  cat("\n--- Hiányzó és nem véges értékek ---\n")
  print(
    sapply(
      kozos_profil_555[
        c(
          villany_valtozok_555,
          "gaz_5C_kWh",
          "gaz_hofok_erzekenyseg"
        )
      ],
      function(x) sum(!is.finite(x))
    )
  )
  
  cat("\n--- Villamosenergia–gáz profilok összefüggései ---\n")
  
  print(
    round(
      cor(
        kozos_profil_555[
          c(
            villany_valtozok_555,
            "gaz_5C_kWh",
            "gaz_hofok_erzekenyseg"
          )
        ],
        use = "pairwise.complete.obs"
      ),
      2
    )
  )
  
  cat("\n--- Az egyesített adatok első öt sora ---\n")
  
  print(
    head(kozos_profil_555, 5),
    row.names = FALSE
  )
  
  # Külön mentés
  saveRDS(
    kozos_profil_555,
    "kozos_villany_gaz_profilok_555.rds"
  )
}



# 556. R-lépés – Közös villamosenergia–gáz klaszterezés

# 1. Klaszterképző változók

gaz_valtozok_556 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg"
)

ossz_valtozok_556 <- c(
  villany_valtozok_555,
  gaz_valtozok_556
)

# 2. Standardizálás

X_556 <- scale(
  as.matrix(
    kozos_profil_555[, ossz_valtozok_556]
  )
)

rownames(X_556) <- kozos_profil_555$homeid

stopifnot(
  nrow(X_556) == 148,
  all(is.finite(X_556)),
  all(apply(X_556, 2, sd) > 0)
)

# 3. Változócsoportok kiegyensúlyozott súlyozása

X_556[, villany_valtozok_555] <-
  X_556[, villany_valtozok_555] /
  sqrt(length(villany_valtozok_555))

X_556[, gaz_valtozok_556] <-
  X_556[, gaz_valtozok_556] /
  sqrt(length(gaz_valtozok_556))

# 4. Euklideszi távolság és Ward.D2 klaszterezés

tavolsag_556 <- dist(
  X_556,
  method = "euclidean"
)

ward_556 <- hclust(
  tavolsag_556,
  method = "ward.D2"
)

# 5. Dendrogram

plot(
  ward_556,
  labels = FALSE,
  hang = -1,
  main = "Villamosenergia–gáz hierarchikus klaszterezés",
  xlab = "Háztartások (n = 148)",
  ylab = "Összevonási magasság"
)

# 6. Klaszterszám vizsgálata sziluettmutatóval

if (!requireNamespace("cluster", quietly = TRUE)) {
  stop("A cluster csomag szükséges.")
}

silhouette_556 <- dplyr::bind_rows(
  lapply(2:10, function(k) {
    
    besorolas <- cutree(
      ward_556,
      k = k
    )
    
    sil <- cluster::silhouette(
      besorolas,
      tavolsag_556
    )
    
    meretek <- table(besorolas)
    
    data.frame(
      k = k,
      atlag_silhouette = mean(sil[, "sil_width"]),
      legkisebb_klaszter = min(meretek),
      legnagyobb_klaszter = max(meretek),
      egyelemu_klaszterek = sum(meretek == 1)
    )
  })
)

cat("\n--- Klaszterszámok összehasonlítása ---\n")

print(
  silhouette_556 |>
    dplyr::mutate(
      atlag_silhouette =
        round(atlag_silhouette, 4)
    )
)

# 7. Legnagyobb sziluettértékű megoldás

legjobb_k_556 <- silhouette_556$k[
  which.max(silhouette_556$atlag_silhouette)
]

cat("\n--- Legnagyobb átlagos sziluettérték ---\n")
cat("Klaszterszám:", legjobb_k_556, "\n")

cat("\n--- Klaszterméretek ennél a megoldásnál ---\n")

print(
  table(
    cutree(
      ward_556,
      k = legjobb_k_556
    )
  )
)

# 8. Eredmények megőrzése

saveRDS(
  list(
    matrix = X_556,
    ward = ward_556,
    silhouette = silhouette_556
  ),
  "kozos_hierarchikus_klaszterezes_556.rds"
)



# 557. R-lépés – Két- és háromklaszteres megoldások összehasonlítása

# 1. Klaszterbesorolások
besorolas_2_557 <- cutree(ward_556, k = 2)
besorolas_3_557 <- cutree(ward_556, k = 3)

profil_557 <- kozos_profil_555 |>
  dplyr::mutate(
    klaszter_2 = unname(besorolas_2_557[homeid]),
    klaszter_3 = unname(besorolas_3_557[homeid])
  )

stopifnot(
  !anyNA(profil_557$klaszter_2),
  !anyNA(profil_557$klaszter_3)
)

# 2. Standardizált profilok az értelmezéshez
z_557 <- as.data.frame(
  scale(kozos_profil_555[, ossz_valtozok_556])
)

names(z_557) <- ossz_valtozok_556

profil_z_557 <- dplyr::bind_cols(
  profil_557[, c("homeid", "klaszter_2", "klaszter_3")],
  z_557
)

# 3. Mindkét megoldás jellemzői
for (k in c(2, 3)) {
  
  nev <- paste0("klaszter_", k)
  
  cat("\n==============================\n")
  cat(k, "KLASZTERES MEGOLDÁS\n")
  cat("==============================\n")
  
  cat("\n--- Klaszterméretek és eredeti átlagok ---\n")
  
  print(
    as.data.frame(
      profil_557 |>
        dplyr::group_by(.data[[nev]]) |>
        dplyr::summarise(
          n = dplyr::n(),
          dplyr::across(
            dplyr::all_of(ossz_valtozok_556),
            ~ round(mean(.x), 2)
          ),
          .groups = "drop"
        )
    ),
    row.names = FALSE
  )
  
  cat("\n--- Standardizált klaszterprofilok ---\n")
  
  print(
    as.data.frame(
      profil_z_557 |>
        dplyr::group_by(.data[[nev]]) |>
        dplyr::summarise(
          n = dplyr::n(),
          dplyr::across(
            dplyr::all_of(ossz_valtozok_556),
            ~ round(mean(.x), 2)
          ),
          .groups = "drop"
        )
    ),
    row.names = FALSE
  )
  
  cat("\n--- Klaszterenkénti átlagos sziluett ---\n")
  
  sil <- cluster::silhouette(
    cutree(ward_556, k = k),
    tavolsag_556
  )
  
  print(
    aggregate(
      sil[, "sil_width"],
      by = list(klaszter = sil[, "cluster"]),
      FUN = function(x) round(mean(x), 4)
    )
  )
}

# 4. Hogyan oszlik fel a két nagy klaszter háromra?

cat("\n--- A két megoldás kereszttáblája ---\n")

print(
  table(
    K2 = profil_557$klaszter_2,
    K3 = profil_557$klaszter_3
  )
)

# 5. A háromklaszteres megoldás legkisebb csoportja

legkisebb_557 <- as.integer(
  names(which.min(table(profil_557$klaszter_3)))
)

cat("\n--- A legkisebb klaszter háztartásai (k = 3) ---\n")

print(
  profil_557 |>
    dplyr::filter(klaszter_3 == legkisebb_557) |>
    dplyr::select(
      homeid,
      atlag_W,
      gaz_5C_kWh,
      gaz_hofok_erzekenyseg,
      napok
    ),
  row.names = FALSE
)

# 6. Besorolások mentése
saveRDS(
  profil_557,
  "kozos_klaszterprofilok_557.rds"
)



# 558. R-lépés – Hétvégi gázfogyasztási hatás

# 1. Hétvégi napok megjelölése
gaz_hetvege_adat_558 <- gaz_modell_adat_554 |>
  dplyr::mutate(
    hetvege = as.integer(
      as.POSIXlt(datum)$wday %in% c(0, 6)
    )
  )

# 2. Háztartásonként külön robusztus modell
adat_lista_558 <- split(
  gaz_hetvege_adat_558,
  gaz_hetvege_adat_558$homeid
)

gaz_hetvege_558 <- dplyr::bind_rows(
  lapply(names(adat_lista_558), function(id) {
    
    adat <- adat_lista_558[[id]]
    
    n_hetkoznap <- sum(adat$hetvege == 0)
    n_hetvege <- sum(adat$hetvege == 1)
    
    if (
      nrow(adat) < 30 ||
      n_hetkoznap < 15 ||
      n_hetvege < 8 ||
      diff(range(adat$outdoor_temp_C)) < 5
    ) {
      return(data.frame(
        homeid = id,
        n_hetkoznap = n_hetkoznap,
        n_hetvege = n_hetvege,
        hetvegi_kulonbseg_kWh = NA_real_,
        hetvegi_kulonbseg_arany = NA_real_
      ))
    }
    
    modell <- tryCatch(
      MASS::rlm(
        napi_kWh ~ futesi_foknap + hetvege,
        data = adat,
        maxit = 200
      ),
      error = function(e) NULL
    )
    
    if (is.null(modell)) {
      return(data.frame(
        homeid = id,
        n_hetkoznap = n_hetkoznap,
        n_hetvege = n_hetvege,
        hetvegi_kulonbseg_kWh = NA_real_,
        hetvegi_kulonbseg_arany = NA_real_
      ))
    }
    
    egyutthatok <- coef(modell)
    
    # Hétköznapi becsült fogyasztás 5 °C-on
    hetkoznap_5C <- unname(
      egyutthatok["(Intercept)"] +
        10 * egyutthatok["futesi_foknap"]
    )
    
    # Hétvégi többlet vagy csökkenés
    hetvegi_hatas <- unname(
      egyutthatok["hetvege"]
    )
    
    data.frame(
      homeid = id,
      n_hetkoznap = n_hetkoznap,
      n_hetvege = n_hetvege,
      hetvegi_kulonbseg_kWh = hetvegi_hatas,
      hetvegi_kulonbseg_arany =
        if (hetkoznap_5C > 0) {
          100 * hetvegi_hatas / hetkoznap_5C
        } else {
          NA_real_
        }
    )
  })
)

# 3. Eredmények összesítése
cat("\n--- Hétvégi hatás: becslések ---\n")

print(
  summary(
    gaz_hetvege_558[
      c(
        "n_hetkoznap",
        "n_hetvege",
        "hetvegi_kulonbseg_kWh",
        "hetvegi_kulonbseg_arany"
      )
    ]
  )
)

cat("\n--- Becslések érvényessége ---\n")

print(
  gaz_hetvege_558 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      sikeres = sum(is.finite(
        hetvegi_kulonbseg_kWh
      )),
      pozitiv_hetvegi_hatas = sum(
        hetvegi_kulonbseg_kWh > 0,
        na.rm = TRUE
      ),
      negativ_hetvegi_hatas = sum(
        hetvegi_kulonbseg_kWh < 0,
        na.rm = TRUE
      )
    )
)

cat("\n--- Kapcsolat a jelenlegi gázmutatókkal ---\n")

print(
  round(
    cor(
      dplyr::inner_join(
        gaz_modellek_554,
        gaz_hetvege_558,
        by = "homeid"
      ) |>
        dplyr::select(
          gaz_5C_kWh,
          gaz_hofok_erzekenyseg,
          hetvegi_kulonbseg_kWh,
          hetvegi_kulonbseg_arany
        ),
      use = "pairwise.complete.obs"
    ),
    2
  )
)




# 559. R-lépés – Hétvégi gázmutató bevonása

# 1. Az új gázváltozó hozzákapcsolása
kozos_profil_559 <- kozos_profil_555 |>
  dplyr::left_join(
    gaz_hetvege_558 |>
      dplyr::select(
        homeid,
        hetvegi_kulonbseg_arany
      ),
    by = "homeid"
  )

# 2. Klaszterképző változók
gaz_valtozok_559 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "hetvegi_kulonbseg_arany"
)

ossz_valtozok_559 <- c(
  villany_valtozok_555,
  gaz_valtozok_559
)

stopifnot(
  nrow(kozos_profil_559) == 148,
  !anyDuplicated(kozos_profil_559$homeid),
  all(is.finite(
    as.matrix(kozos_profil_559[, ossz_valtozok_559])
  ))
)

# 3. Standardizálás
X_559 <- scale(
  as.matrix(
    kozos_profil_559[, ossz_valtozok_559]
  )
)

rownames(X_559) <- kozos_profil_559$homeid

# 4. Villamosenergia és gáz azonos csoportsúlya
X_559[, villany_valtozok_555] <-
  X_559[, villany_valtozok_555] /
  sqrt(length(villany_valtozok_555))

X_559[, gaz_valtozok_559] <-
  X_559[, gaz_valtozok_559] /
  sqrt(length(gaz_valtozok_559))

# 5. Ward.D2 hierarchikus klaszterezés
tavolsag_559 <- dist(X_559, method = "euclidean")

ward_559 <- hclust(
  tavolsag_559,
  method = "ward.D2"
)

# 6. Sziluettértékek 2, 3 és 4 klaszterre
silhouette_559 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    besorolas <- cutree(ward_559, k = k)
    
    sil <- cluster::silhouette(
      besorolas,
      tavolsag_559
    )
    
    data.frame(
      k = k,
      atlag_silhouette = mean(sil[, "sil_width"]),
      legkisebb_klaszter = min(table(besorolas)),
      meretek = paste(
        as.integer(table(besorolas)),
        collapse = ", "
      )
    )
  })
)

# 7. Összehasonlítás az eredeti modellel
ossz_silhouette_559 <- silhouette_556 |>
  dplyr::filter(k %in% 2:4) |>
  dplyr::select(
    k,
    regi_silhouette = atlag_silhouette
  ) |>
  dplyr::left_join(
    silhouette_559 |>
      dplyr::rename(
        uj_silhouette = atlag_silhouette
      ),
    by = "k"
  ) |>
  dplyr::mutate(
    valtozas = uj_silhouette - regi_silhouette
  )

cat("\n--- Régi és új klaszterezés összehasonlítása ---\n")

print(
  ossz_silhouette_559 |>
    dplyr::mutate(
      dplyr::across(
        c(regi_silhouette, uj_silhouette, valtozas),
        ~ round(.x, 4)
      )
    )
)

# 8. Az új három- és négyklaszteres profilok
for (k in c(3, 4)) {
  
  kozos_profil_559[[paste0("klaszter_", k)]] <-
    unname(cutree(ward_559, k = k)[
      kozos_profil_559$homeid
    ])
  
  cat("\n---", k, "klaszteres megoldás ---\n")
  
  print(
    kozos_profil_559 |>
      dplyr::group_by(
        .data[[paste0("klaszter_", k)]]
      ) |>
      dplyr::summarise(
        n = dplyr::n(),
        atlag_W = round(mean(atlag_W), 1),
        gaz_5C_kWh = round(mean(gaz_5C_kWh), 1),
        hofok_erzekenyseg =
          round(mean(gaz_hofok_erzekenyseg), 2),
        hetvegi_kulonbseg_pct =
          round(mean(hetvegi_kulonbseg_arany), 1),
        .groups = "drop"
      )
  )
}

# 9. Besorolások összevetése a korábbi három klaszterrel
cat("\n--- Régi és új háromklaszteres besorolás ---\n")

print(
  table(
    regi = profil_557$klaszter_3[
      match(
        kozos_profil_559$homeid,
        profil_557$homeid
      )
    ],
    uj = kozos_profil_559$klaszter_3
  )
)

# 10. Mentés
saveRDS(
  list(
    profil = kozos_profil_559,
    ward = ward_559,
    silhouette = silhouette_559
  ),
  "kozos_klaszterezes_hetvegi_gazzal_559.rds"
)


# 559. R-lépés – JAVÍTOTT
# Három gázváltozós hierarchikus klaszterezés

# 1. Gáz hétvégi változójának átnevezése és hozzákapcsolása

kozos_profil_559 <- kozos_profil_555 |>
  dplyr::left_join(
    gaz_hetvege_558 |>
      dplyr::select(
        homeid,
        gaz_hetvegi_kulonbseg_arany =
          hetvegi_kulonbseg_arany
      ),
    by = "homeid"
  )

# 2. Klaszterképző változók

gaz_valtozok_559 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "gaz_hetvegi_kulonbseg_arany"
)

ossz_valtozok_559 <- c(
  villany_valtozok_555,
  gaz_valtozok_559
)

# 3. Ellenőrzés

stopifnot(
  nrow(kozos_profil_559) == 148,
  !anyDuplicated(kozos_profil_559$homeid),
  all(is.finite(
    as.matrix(
      kozos_profil_559[, ossz_valtozok_559]
    )
  ))
)

cat("\n--- Klaszterképző változók ---\n")
print(ossz_valtozok_559)

# 4. Standardizálás

X_559 <- scale(
  as.matrix(
    kozos_profil_559[, ossz_valtozok_559]
  )
)

rownames(X_559) <- kozos_profil_559$homeid

# 5. A két energiahordozó azonos csoportsúlya

X_559[, villany_valtozok_555] <-
  X_559[, villany_valtozok_555] /
  sqrt(length(villany_valtozok_555))

X_559[, gaz_valtozok_559] <-
  X_559[, gaz_valtozok_559] /
  sqrt(length(gaz_valtozok_559))

# 6. Ward.D2 hierarchikus klaszterezés

tavolsag_559 <- dist(
  X_559,
  method = "euclidean"
)

ward_559 <- hclust(
  tavolsag_559,
  method = "ward.D2"
)

# 7. Sziluettértékek 2, 3 és 4 klaszterre

silhouette_559 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    besorolas <- cutree(ward_559, k = k)
    
    sil <- cluster::silhouette(
      besorolas,
      tavolsag_559
    )
    
    data.frame(
      k = k,
      atlag_silhouette = mean(sil[, "sil_width"]),
      legkisebb_klaszter = min(table(besorolas)),
      meretek = paste(
        as.integer(table(besorolas)),
        collapse = ", "
      )
    )
  })
)

# 8. Korábbi és új megoldás összehasonlítása

ossz_silhouette_559 <- silhouette_556 |>
  dplyr::filter(k %in% 2:4) |>
  dplyr::select(
    k,
    regi_silhouette = atlag_silhouette
  ) |>
  dplyr::left_join(
    silhouette_559 |>
      dplyr::rename(
        uj_silhouette = atlag_silhouette
      ),
    by = "k"
  ) |>
  dplyr::mutate(
    valtozas = uj_silhouette - regi_silhouette
  )

cat("\n--- Régi és új klaszterezés ---\n")

print(
  ossz_silhouette_559 |>
    dplyr::mutate(
      dplyr::across(
        c(regi_silhouette, uj_silhouette, valtozas),
        ~ round(.x, 4)
      )
    )
)

# 9. Az új 2, 3 és 4 klaszteres megoldások

for (k in 2:4) {
  
  nev <- paste0("klaszter_", k)
  
  kozos_profil_559[[nev]] <- unname(
    cutree(ward_559, k = k)[
      kozos_profil_559$homeid
    ]
  )
  
  cat("\n---", k, "klaszteres megoldás ---\n")
  
  print(
    kozos_profil_559 |>
      dplyr::group_by(.data[[nev]]) |>
      dplyr::summarise(
        n = dplyr::n(),
        atlag_W = round(mean(atlag_W), 1),
        gaz_5C_kWh = round(mean(gaz_5C_kWh), 1),
        hofok_erzekenyseg =
          round(mean(gaz_hofok_erzekenyseg), 2),
        gaz_hetvegi_elteres_pct =
          round(mean(gaz_hetvegi_kulonbseg_arany), 1),
        .groups = "drop"
      )
  )
}

# 10. A régi és új háromklaszteres megoldás összevetése

cat("\n--- Régi és új háromklaszteres besorolás ---\n")

print(
  table(
    regi = profil_557$klaszter_3[
      match(
        kozos_profil_559$homeid,
        profil_557$homeid
      )
    ],
    uj = kozos_profil_559$klaszter_3
  )
)

# 11. Mentés

saveRDS(
  list(
    profil = kozos_profil_559,
    ward = ward_559,
    silhouette = silhouette_559
  ),
  "kozos_klaszterezes_hetvegi_gazzal_559.rds"
)



# 560. R-lépés – Napi gázadatok alkalmasságának ellenőrzése

# 1. Napi gázrekordok és adatminőségi jelzők
gaz_napi_560 <- gaz_idojaras_550 |>
  dplyr::filter(
    homeid %in% kozos_profil_559$homeid
  ) |>
  dplyr::left_join(
    gaz_napi_minoseg_553 |>
      dplyr::select(
        homeid, datum, hosszu_rekordok
      ),
    by = c("homeid", "datum")
  ) |>
  dplyr::mutate(
    hosszu_szunet_nelkul = hosszu_rekordok == 0
  )

# 2. Háztartásonkénti adatminőség
gaz_alkalmassag_560 <- gaz_napi_560 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    nap_rekorddal = dplyr::n(),
    nap_hosszu_szunet_nelkul =
      sum(hosszu_szunet_nelkul),
    median_rekord_napon =
      median(rekordok[hosszu_szunet_nelkul]),
    keves_rekordos_nap =
      sum(
        hosszu_szunet_nelkul &
          rekordok <= 2
      ),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    napok_aranya_pct =
      100 * nap_hosszu_szunet_nelkul / 151,
    keves_rekordos_arany_pct =
      100 * keves_rekordos_nap /
      nap_hosszu_szunet_nelkul
  ) |>
  dplyr::left_join(
    gaz_modellek_554 |>
      dplyr::mutate(
        relativ_MAD_pct =
          100 * maradek_MAD_kWh / gaz_5C_kWh
      ) |>
      dplyr::select(homeid, relativ_MAD_pct),
    by = "homeid"
  )

# 3. Adatlefedettség
cat("\n--- Napi adatok elérhetősége ---\n")

print(
  summary(
    gaz_alkalmassag_560[
      c(
        "nap_rekorddal",
        "nap_hosszu_szunet_nelkul",
        "napok_aranya_pct",
        "median_rekord_napon",
        "keves_rekordos_arany_pct"
      )
    ]
  )
)

# 4. Megfelelő megfigyelésszámú háztartások
cat("\n--- Megfigyelésszám szerinti alkalmasság ---\n")

print(
  gaz_alkalmassag_560 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      legalabb_90_nap =
        sum(nap_hosszu_szunet_nelkul >= 90),
      legalabb_120_nap =
        sum(nap_hosszu_szunet_nelkul >= 120),
      legalabb_140_nap =
        sum(nap_hosszu_szunet_nelkul >= 140),
      median_legalabb_6_rekord =
        sum(median_rekord_napon >= 6)
    )
)

# 5. A már becsült relatív napi ingadozás
cat("\n--- Relatív napi ingadozás (MAD %) ---\n")

print(
  summary(gaz_alkalmassag_560$relativ_MAD_pct)
)

# 6. A változékonyság és az adatminőség kapcsolata
cat("\n--- Korrelációk az adatminőségi mutatókkal ---\n")

print(
  round(
    cor(
      gaz_alkalmassag_560[
        c(
          "relativ_MAD_pct",
          "nap_hosszu_szunet_nelkul",
          "median_rekord_napon",
          "keves_rekordos_arany_pct"
        )
      ],
      method = "spearman",
      use = "complete.obs"
    ),
    2
  )
)






# 561. R-lépés – Háromhavi gázprofilok becslése

# 1. December–februári napi adatok
gaz_tel_adat_561 <- gaz_modell_adat_554 |>
  dplyr::filter(
    datum >= as.Date("2017-12-01"),
    datum <= as.Date("2018-02-28"),
    homeid %in% kozos_profil_559$homeid
  ) |>
  dplyr::mutate(
    hetvege = as.integer(
      as.POSIXlt(datum)$wday %in% c(0, 6)
    )
  )

# 2. Háztartásonkénti robusztus modellek
adat_lista_561 <- split(
  gaz_tel_adat_561,
  gaz_tel_adat_561$homeid
)

gaz_tel_modellek_561 <- dplyr::bind_rows(
  lapply(names(adat_lista_561), function(id) {
    
    adat <- adat_lista_561[[id]]
    
    n_hetkoznap <- sum(adat$hetvege == 0)
    n_hetvege <- sum(adat$hetvege == 1)
    
    if (
      nrow(adat) < 30 ||
      n_hetkoznap < 15 ||
      n_hetvege < 8 ||
      diff(range(adat$outdoor_temp_C)) < 5
    ) {
      return(data.frame(
        homeid = id,
        napok_tel = nrow(adat),
        gaz_5C_tel = NA_real_,
        hofok_tel = NA_real_,
        hetvege_tel_pct = NA_real_
      ))
    }
    
    # Ugyanaz a modell, mint az 554. lépésben
    m1 <- tryCatch(
      MASS::rlm(
        napi_kWh ~ futesi_foknap,
        data = adat,
        maxit = 200
      ),
      error = function(e) NULL
    )
    
    # Ugyanaz a modell, mint az 558. lépésben
    m2 <- tryCatch(
      MASS::rlm(
        napi_kWh ~ futesi_foknap + hetvege,
        data = adat,
        maxit = 200
      ),
      error = function(e) NULL
    )
    
    if (is.null(m1) || is.null(m2)) {
      return(data.frame(
        homeid = id,
        napok_tel = nrow(adat),
        gaz_5C_tel = NA_real_,
        hofok_tel = NA_real_,
        hetvege_tel_pct = NA_real_
      ))
    }
    
    b1 <- coef(m1)
    b2 <- coef(m2)
    
    gaz_5C <- unname(
      b1["(Intercept)"] +
        10 * b1["futesi_foknap"]
    )
    
    hetkoznapi_5C <- unname(
      b2["(Intercept)"] +
        10 * b2["futesi_foknap"]
    )
    
    data.frame(
      homeid = id,
      napok_tel = nrow(adat),
      gaz_5C_tel = gaz_5C,
      hofok_tel = unname(b1["futesi_foknap"]),
      hetvege_tel_pct =
        if (hetkoznapi_5C > 0) {
          100 * unname(b2["hetvege"]) /
            hetkoznapi_5C
        } else {
          NA_real_
        }
    )
  })
)

# 3. Öthavi és háromhavi profilok összekapcsolása
gaz_osszehasonlitas_561 <- kozos_profil_559 |>
  dplyr::select(
    homeid,
    gaz_5C_kWh,
    gaz_hofok_erzekenyseg,
    gaz_hetvegi_kulonbseg_arany
  ) |>
  dplyr::left_join(
    gaz_tel_modellek_561,
    by = "homeid"
  )

# 4. Minta ellenőrzése
cat("\n--- Háromhavi modellezhetőség ---\n")

print(
  gaz_osszehasonlitas_561 |>
    dplyr::summarise(
      eredeti_haztartasok = dplyr::n(),
      sikeres_haromhavi = sum(
        is.finite(gaz_5C_tel) &
          is.finite(hofok_tel) &
          is.finite(hetvege_tel_pct)
      ),
      hianyzo_haromhavi = sum(
        !is.finite(gaz_5C_tel) |
          !is.finite(hofok_tel) |
          !is.finite(hetvege_tel_pct)
      )
    )
)

# 5. Korreláció a két időszak becslései között
cat("\n--- Háromhavi és öthavi becslések korrelációja ---\n")

print(
  data.frame(
    mutato = c(
      "Gázfogyasztás 5 °C-on",
      "Hőmérsékleti érzékenység",
      "Hétvégi különbség"
    ),
    spearman_rho = round(c(
      cor(
        gaz_osszehasonlitas_561$gaz_5C_kWh,
        gaz_osszehasonlitas_561$gaz_5C_tel,
        method = "spearman",
        use = "complete.obs"
      ),
      cor(
        gaz_osszehasonlitas_561$gaz_hofok_erzekenyseg,
        gaz_osszehasonlitas_561$hofok_tel,
        method = "spearman",
        use = "complete.obs"
      ),
      cor(
        gaz_osszehasonlitas_561$gaz_hetvegi_kulonbseg_arany,
        gaz_osszehasonlitas_561$hetvege_tel_pct,
        method = "spearman",
        use = "complete.obs"
      )
    ), 3)
  )
)

# 6. Háromhavi becslések eloszlása
cat("\n--- Háromhavi gázprofilok ---\n")

print(
  summary(
    gaz_osszehasonlitas_561[
      c(
        "napok_tel",
        "gaz_5C_tel",
        "hofok_tel",
        "hetvege_tel_pct"
      )
    ]
  )
)

# 7. Mentés
saveRDS(
  gaz_osszehasonlitas_561,
  "gaz_harom_ot_honap_osszehasonlitas_561.rds"
)




# 562. R-lépés – Háromhavi és öthavi klaszterezés

# 1. Háromhavi, közös profiladatbázis
profil_tel_562 <- kozos_profil_559 |>
  dplyr::select(
    homeid,
    dplyr::all_of(villany_valtozok_555)
  ) |>
  dplyr::inner_join(
    gaz_tel_modellek_561 |>
      dplyr::transmute(
        homeid,
        gaz_5C_kWh = gaz_5C_tel,
        gaz_hofok_erzekenyseg = hofok_tel,
        gaz_hetvegi_kulonbseg_arany = hetvege_tel_pct,
        napok_tel
      ),
    by = "homeid"
  ) |>
  dplyr::filter(
    dplyr::if_all(
      dplyr::all_of(ossz_valtozok_559),
      is.finite
    )
  )

# 2. Ugyanazon háztartások öthavi adatai
profil_ot_562 <- kozos_profil_559[
  match(profil_tel_562$homeid, kozos_profil_559$homeid),
]

stopifnot(
  nrow(profil_tel_562) == 145,
  identical(profil_tel_562$homeid, profil_ot_562$homeid)
)

# 3. Azonos klaszterezési eljárás
klaszter_fuggveny_562 <- function(adat) {
  
  X <- scale(
    as.matrix(adat[, ossz_valtozok_559])
  )
  
  rownames(X) <- adat$homeid
  
  X[, villany_valtozok_555] <-
    X[, villany_valtozok_555] /
    sqrt(length(villany_valtozok_555))
  
  X[, gaz_valtozok_559] <-
    X[, gaz_valtozok_559] /
    sqrt(length(gaz_valtozok_559))
  
  tav <- dist(X, method = "euclidean")
  ward <- hclust(tav, method = "ward.D2")
  
  list(X = X, tav = tav, ward = ward)
}

tel_562 <- klaszter_fuggveny_562(profil_tel_562)
ot_562  <- klaszter_fuggveny_562(profil_ot_562)

# 4. Korrigált Rand-index
ARI_562 <- function(a, b) {
  
  tab <- table(a, b)
  n <- sum(tab)
  
  A <- sum(choose(tab, 2))
  B <- sum(choose(rowSums(tab), 2))
  C <- sum(choose(colSums(tab), 2))
  
  vart <- B * C / choose(n, 2)
  maximum <- (B + C) / 2
  
  if (maximum == vart) return(NA_real_)
  
  (A - vart) / (maximum - vart)
}

# 5. Klaszterszámok összehasonlítása
osszehasonlitas_562 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    b_tel <- cutree(tel_562$ward, k = k)
    b_ot  <- cutree(ot_562$ward, k = k)
    
    sil_tel <- cluster::silhouette(b_tel, tel_562$tav)
    sil_ot  <- cluster::silhouette(b_ot, ot_562$tav)
    
    data.frame(
      k = k,
      silhouette_tel = mean(sil_tel[, "sil_width"]),
      silhouette_ot = mean(sil_ot[, "sil_width"]),
      ARI = ARI_562(b_tel, b_ot),
      meretek_tel = paste(
        as.integer(table(b_tel)), collapse = ", "
      ),
      meretek_ot = paste(
        as.integer(table(b_ot)), collapse = ", "
      )
    )
  })
)

cat("\n--- Klaszterezések összehasonlítása ---\n")

print(
  osszehasonlitas_562 |>
    dplyr::mutate(
      dplyr::across(
        c(silhouette_tel, silhouette_ot, ARI),
        ~ round(.x, 4)
      )
    ),
  row.names = FALSE
)

# 6. A háromhavi 2, 3 és 4 klaszteres profilok
for (k in 2:4) {
  
  nev <- paste0("klaszter_", k)
  
  profil_tel_562[[nev]] <- unname(
    cutree(tel_562$ward, k = k)[profil_tel_562$homeid]
  )
  
  cat("\n--- Háromhavi", k, "klaszteres profil ---\n")
  
  print(
    profil_tel_562 |>
      dplyr::group_by(.data[[nev]]) |>
      dplyr::summarise(
        n = dplyr::n(),
        atlag_W = round(mean(atlag_W), 1),
        gaz_5C_kWh = round(mean(gaz_5C_kWh), 1),
        hofok_erzekenyseg =
          round(mean(gaz_hofok_erzekenyseg), 2),
        gaz_hetvegi_pct =
          round(mean(gaz_hetvegi_kulonbseg_arany), 1),
        .groups = "drop"
      )
  )
}

# 7. Eredmények mentése
saveRDS(
  list(
    profil_tel = profil_tel_562,
    profil_ot = profil_ot_562,
    klaszter_tel = tel_562,
    klaszter_ot = ot_562,
    osszehasonlitas = osszehasonlitas_562
  ),
  "klaszter_stabilitas_562.rds"
)



# 563. R-lépés – 148 és 145 háztartás összehasonlítása

# 1. Kieső háztartások
kiesok_563 <- kozos_profil_559 |>
  dplyr::filter(
    !homeid %in% profil_tel_562$homeid
  )

cat("\n--- A három kieső háztartás ---\n")

print(
  as.data.frame(
    kiesok_563 |>
      dplyr::select(
        homeid, napok, atlag_W,
        gaz_5C_kWh,
        gaz_hofok_erzekenyseg,
        gaz_hetvegi_kulonbseg_arany,
        klaszter_2, klaszter_3, klaszter_4
      )
  ),
  row.names = FALSE
)

# 2. Szélsőségesség az eredeti 148-as mintában
Z_563 <- scale(
  as.matrix(
    kozos_profil_559[, ossz_valtozok_559]
  )
)

szelsoseg_563 <- data.frame(
  homeid = kozos_profil_559$homeid,
  tavolsag = sqrt(rowSums(Z_563^2))
) |>
  dplyr::arrange(dplyr::desc(tavolsag)) |>
  dplyr::mutate(rang = dplyr::row_number())

cat("\n--- Kiesők távolsága a mintaközépponttól ---\n")

print(
  szelsoseg_563 |>
    dplyr::filter(homeid %in% kiesok_563$homeid)
)

# 3. Eredeti és szűkített öthavi klaszterezés
#    Egyezés vizsgálata azonos 145 háztartáson

egyezes_563 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    regi <- unname(
      cutree(ward_559, k = k)[
        profil_ot_562$homeid
      ]
    )
    
    uj <- unname(
      cutree(ot_562$ward, k = k)[
        profil_ot_562$homeid
      ]
    )
    
    data.frame(
      k = k,
      ARI = ARI_562(regi, uj),
      eredeti_meretek = paste(
        as.integer(table(regi)), collapse = ", "
      ),
      uj_meretek = paste(
        as.integer(table(uj)), collapse = ", "
      )
    )
  })
)

cat("\n--- Mintaszűkítés hatása ---\n")

print(
  egyezes_563 |>
    dplyr::mutate(ARI = round(ARI, 4))
)

# 4. A kétklaszteres besorolás részletes egyezése
cat("\n--- Kétklaszteres kereszttábla ---\n")

print(
  table(
    eredeti = unname(
      cutree(ward_559, k = 2)[
        profil_ot_562$homeid
      ]
    ),
    szukitett = unname(
      cutree(ot_562$ward, k = 2)[
        profil_ot_562$homeid
      ]
    )
  )
)





# 564. R-lépés – Mintaszűkítés és standardizálás

# 1. Egyenként, majd együtt kihagyott háztartások
vizsgalatok_564 <- c(
  kiesok_563$homeid,
  "mindharom"
)

eredmeny_564 <- dplyr::bind_rows(
  lapply(vizsgalatok_564, function(kihagyas) {
    
    kiesok <- if (kihagyas == "mindharom") {
      kiesok_563$homeid
    } else {
      kihagyas
    }
    
    # Eredeti standardizálás megtartása
    X <- X_559[
      !rownames(X_559) %in% kiesok,
      ,
      drop = FALSE
    ]
    
    uj_ward <- hclust(
      dist(X, method = "euclidean"),
      method = "ward.D2"
    )
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        regi <- cutree(ward_559, k = k)[
          rownames(X)
        ]
        
        uj <- cutree(uj_ward, k = k)[
          rownames(X)
        ]
        
        data.frame(
          kihagyas = kihagyas,
          megmaradt_n = nrow(X),
          k = k,
          ARI = ARI_562(regi, uj)
        )
      })
    )
  })
)

cat("\n--- Mintaszűkítés hatása változatlan skálázással ---\n")

print(
  eredmeny_564 |>
    dplyr::mutate(ARI = round(ARI, 4))
)

# 2. A három háztartás együttes kihagyása:
# változatlan vs. újraszámított standardizálás

X_fix_564 <- X_559[
  profil_ot_562$homeid,
  ,
  drop = FALSE
]

ward_fix_564 <- hclust(
  dist(X_fix_564),
  method = "ward.D2"
)

standardizalas_564 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    eredeti <- cutree(ward_559, k = k)[
      profil_ot_562$homeid
    ]
    
    fix <- cutree(ward_fix_564, k = k)[
      profil_ot_562$homeid
    ]
    
    ujra <- cutree(ot_562$ward, k = k)[
      profil_ot_562$homeid
    ]
    
    data.frame(
      k = k,
      ARI_mintaszukites = ARI_562(eredeti, fix),
      ARI_ujrastandardizalas = ARI_562(fix, ujra),
      ARI_teljes_valtozas = ARI_562(eredeti, ujra)
    )
  })
)

cat("\n--- A két hatás elkülönítése ---\n")

print(
  standardizalas_564 |>
    dplyr::mutate(
      dplyr::across(
        starts_with("ARI"),
        ~ round(.x, 4)
      )
    )
)






# 565. R-lépés – Beltéri adatok és közös minta

# 1. Vizsgálati időszak
kezdet_565 <- as.POSIXct(
  "2017-12-01 00:00:00", tz = "UTC"
)

vege_565 <- as.POSIXct(
  "2018-03-01 00:00:00", tz = "UTC"
)

elvart_orak_565 <- as.numeric(
  difftime(vege_565, kezdet_565, units = "hours")
)

cat("\nElvárt órák száma:", elvart_orak_565, "\n")

# 2. Beltéri hőmérsékleti megfigyelések
homerseklet_565 <- winter_temperature_hourly |>
  dplyr::filter(
    datetime >= kezdet_565,
    datetime < vege_565,
    homeid %in% profil_tel_562$homeid,
    is.finite(temperature_C)
  ) |>
  dplyr::distinct(homeid, datetime, .keep_all = TRUE)

# 3. Beltéri páratartalom-megfigyelések
paratartalom_565 <- winter_humidity_hourly |>
  dplyr::filter(
    datetime >= kezdet_565,
    datetime < vege_565,
    homeid %in% profil_tel_562$homeid,
    is.finite(humidity_pct)
  ) |>
  dplyr::distinct(homeid, datetime, .keep_all = TRUE)

# 4. Háztartásonként rendelkezésre álló órák
hom_ora_565 <- homerseklet_565 |>
  dplyr::count(homeid, name = "hom_orak")

para_ora_565 <- paratartalom_565 |>
  dplyr::count(homeid, name = "para_orak")

# 5. Azonos időpontban meglévő kétféle mérés
kozos_ora_565 <- homerseklet_565 |>
  dplyr::select(homeid, datetime) |>
  dplyr::inner_join(
    paratartalom_565 |>
      dplyr::select(homeid, datetime),
    by = c("homeid", "datetime")
  ) |>
  dplyr::count(homeid, name = "kozos_orak")

# 6. Teljes közös mintatábla
belteri_lefedettseg_565 <- tibble::tibble(
  homeid = profil_tel_562$homeid
) |>
  dplyr::left_join(hom_ora_565, by = "homeid") |>
  dplyr::left_join(para_ora_565, by = "homeid") |>
  dplyr::left_join(kozos_ora_565, by = "homeid") |>
  dplyr::mutate(
    dplyr::across(
      c(hom_orak, para_orak, kozos_orak),
      ~ dplyr::coalesce(.x, 0L)
    ),
    hom_pct = 100 * hom_orak / elvart_orak_565,
    para_pct = 100 * para_orak / elvart_orak_565,
    kozos_pct = 100 * kozos_orak / elvart_orak_565
  )

# 7. Hány háztartásnak van beltéri adata?
cat("\n--- Elérhető háztartások ---\n")

print(
  belteri_lefedettseg_565 |>
    dplyr::summarise(
      fogyasztasi_minta = dplyr::n(),
      van_homerseklet = sum(hom_orak > 0),
      van_paratartalom = sum(para_orak > 0),
      van_mindketto = sum(
        hom_orak > 0 & para_orak > 0
      ),
      van_azonos_oraban_mindketto =
        sum(kozos_orak > 0)
    )
)

# 8. Lefedettségi küszöbök összehasonlítása
cat("\n--- Lehetséges C modell-minták ---\n")

print(
  dplyr::bind_rows(
    lapply(c(25, 50, 75, 90), function(kuszob) {
      
      tibble::tibble(
        lefedettseg_pct = kuszob,
        mindket_valtozo = sum(
          belteri_lefedettseg_565$hom_pct >= kuszob &
            belteri_lefedettseg_565$para_pct >= kuszob
        ),
        azonos_orakban = sum(
          belteri_lefedettseg_565$kozos_pct >= kuszob
        )
      )
    })
  )
)

# 9. Lefedettség eloszlása
cat("\n--- Órás lefedettség (%) ---\n")

print(
  summary(
    belteri_lefedettseg_565[
      c("hom_pct", "para_pct", "kozos_pct")
    ]
  )
)

# 10. Mért értékek tartománya
cat("\n--- Beltéri mérési értékek ---\n")

print(
  data.frame(
    valtozo = c("Hőmérséklet (°C)", "Páratartalom (%)"),
    minimum = c(
      min(homerseklet_565$temperature_C),
      min(paratartalom_565$humidity_pct)
    ),
    median = c(
      median(homerseklet_565$temperature_C),
      median(paratartalom_565$humidity_pct)
    ),
    maximum = c(
      max(homerseklet_565$temperature_C),
      max(paratartalom_565$humidity_pct)
    )
  )
)

# 11. Ellenőrzési eredmény mentése
saveRDS(
  belteri_lefedettseg_565,
  "belteri_lefedettseg_565.rds"
)



# 566. R-lépés – Beltéri mérések ellenőrzése

# 1. Eredeti adatkészletek szerkezete
cat("\n--- Hőmérsékleti adatok oszlopai ---\n")
print(names(winter_temperature_hourly))

cat("\n--- Páratartalom-adatok oszlopai ---\n")
print(names(winter_humidity_hourly))

# 2. Eredeti, téli megfigyelések
hom_nyers_566 <- winter_temperature_hourly |>
  dplyr::filter(
    datetime >= kezdet_565,
    datetime < vege_565,
    homeid %in% profil_tel_562$homeid,
    is.finite(temperature_C)
  )

para_nyers_566 <- winter_humidity_hourly |>
  dplyr::filter(
    datetime >= kezdet_565,
    datetime < vege_565,
    homeid %in% profil_tel_562$homeid,
    is.finite(humidity_pct)
  )

# 3. Többszörös rekordok ugyanarra a háztartás-órára
duplak_566 <- function(adat) {
  orak <- adat |>
    dplyr::count(homeid, datetime, name = "rekordok")
  
  data.frame(
    eredeti_rekordok = nrow(adat),
    egyedi_haztartas_orak = nrow(orak),
    tobbszoros_orak = sum(orak$rekordok > 1),
    max_rekord_orankent = max(orak$rekordok)
  )
}

cat("\n--- Háztartás-óránkénti rekordok ---\n")

print(
  dplyr::bind_rows(
    homerseklet = duplak_566(hom_nyers_566),
    paratartalom = duplak_566(para_nyers_566),
    .id = "adat"
  )
)

# 4. Az órás hőmérsékleti szélsőértékek gyakorisága
cat("\n--- Hőmérsékleti szélsőértékek ---\n")

print(
  homerseklet_565 |>
    dplyr::summarise(
      megfigyelesek = dplyr::n(),
      hom_10_alatt = sum(temperature_C < 10),
      hom_12_alatt = sum(temperature_C < 12),
      hom_30_felett = sum(temperature_C > 30),
      haztartas_10_alatt =
        dplyr::n_distinct(homeid[temperature_C < 10]),
      haztartas_30_felett =
        dplyr::n_distinct(homeid[temperature_C > 30])
    )
)

# 5. Páratartalmi szélsőértékek
cat("\n--- Páratartalmi szélsőértékek ---\n")

print(
  paratartalom_565 |>
    dplyr::summarise(
      megfigyelesek = dplyr::n(),
      para_20_alatt = sum(humidity_pct < 20),
      para_60_felett = sum(humidity_pct > 60),
      para_80_felett = sum(humidity_pct > 80),
      haztartas_80_felett =
        dplyr::n_distinct(homeid[humidity_pct > 80])
    )
)

# 6. Havi mérési lefedettség háztartásonként
havi_lefedettseg_566 <- homerseklet_565 |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m", tz = "UTC")
  ) |>
  dplyr::count(homeid, honap, name = "orak") |>
  dplyr::mutate(
    elvart_orak = dplyr::case_when(
      honap == "2017-12" ~ 744,
      honap == "2018-01" ~ 744,
      honap == "2018-02" ~ 672,
      TRUE ~ NA_real_
    ),
    lefedettseg_pct = 100 * orak / elvart_orak
  )

cat("\n--- Havi lefedettség ---\n")

print(
  havi_lefedettseg_566 |>
    dplyr::group_by(honap) |>
    dplyr::summarise(
      haztartasok_adattal = dplyr::n_distinct(homeid),
      minimum_pct = round(min(lefedettseg_pct), 1),
      median_pct = round(median(lefedettseg_pct), 1),
      legalabb_80_pct = sum(lefedettseg_pct >= 80),
      .groups = "drop"
    )
)

# 7. A két beltéri adatsor időpontjainak egyezése
cat("\n--- Hőmérséklet és páratartalom közös órái ---\n")

print(
  belteri_lefedettseg_565 |>
    dplyr::summarise(
      teljesen_azonos_orak =
        sum(
          hom_orak == para_orak &
            hom_orak == kozos_orak
        ),
      eltero_lefedettsegu_haztartasok =
        sum(
          hom_orak != para_orak |
            hom_orak != kozos_orak
        )
    )
)








# 567. R-lépés – Beltéri adatok megbízhatósága

# 1. Mért helyiségek számának eloszlása
cat("\n--- Mért helyiségek száma ---\n")

print(
  hom_nyers_566 |>
    dplyr::count(n_rooms_measured, name = "orak") |>
    dplyr::mutate(
      arany_pct = round(100 * orak / sum(orak), 2)
    ) |>
    dplyr::arrange(n_rooms_measured)
)

# 2. Háztartásonkénti mérési jellemzők
belteri_minoseg_567 <- hom_nyers_566 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    hom_orak = dplyr::n(),
    
    median_szobaszam = if (
      all(is.na(n_rooms_measured))
    ) NA_real_ else median(
      n_rooms_measured, na.rm = TRUE
    ),
    
    kulonbozo_szobaszamok =
      dplyr::n_distinct(
        n_rooms_measured, na.rm = TRUE
      ),
    
    egy_szoba_pct = if (
      all(is.na(n_rooms_measured))
    ) NA_real_ else
      100 * mean(n_rooms_measured == 1, na.rm = TRUE),
    
    hom_10_alatt = sum(temperature_C < 10),
    hom_30_felett = sum(temperature_C > 30),
    
    hom_10_alatt_pct =
      100 * mean(temperature_C < 10),
    
    hom_30_felett_pct =
      100 * mean(temperature_C > 30),
    
    .groups = "drop"
  )

# 3. Havi lefedettség összekapcsolása
havi_minoseg_567 <- havi_lefedettseg_566 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    honapok_adattal = dplyr::n(),
    legrosszabb_honap_pct =
      min(lefedettseg_pct),
    honapok_80_felett =
      sum(lefedettseg_pct >= 80),
    .groups = "drop"
  )

belteri_minoseg_567 <- belteri_minoseg_567 |>
  dplyr::left_join(
    havi_minoseg_567,
    by = "homeid"
  )

# 4. Helyiségszám és havi lefedettség
cat("\n--- Háztartási adatminőség ---\n")

print(
  belteri_minoseg_567 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      
      valtozo_szobaszam =
        sum(kulonbozo_szobaszamok > 1),
      
      hianyzo_szobaszam =
        sum(is.na(median_szobaszam)),
      
      mindharom_honap_80pct =
        sum(honapok_80_felett == 3),
      
      mindharom_honap_70pct =
        sum(
          honapok_adattal == 3 &
            legrosszabb_honap_pct >= 70
        ),
      
      legalabb_egy_honap_50pct_alatt =
        sum(legrosszabb_honap_pct < 50)
    )
)

# 5. Alacsony hőmérsékletű háztartások
cat("\n--- Legtöbb 10 °C alatti mérés ---\n")

print(
  belteri_minoseg_567 |>
    dplyr::filter(hom_10_alatt > 0) |>
    dplyr::arrange(
      dplyr::desc(hom_10_alatt)
    ) |>
    dplyr::select(
      homeid, hom_orak, median_szobaszam,
      kulonbozo_szobaszamok,
      hom_10_alatt, hom_10_alatt_pct
    ) |>
    dplyr::slice_head(n = 10)
)

# 6. Magas hőmérsékletű háztartások
cat("\n--- 30 °C feletti mérések ---\n")

print(
  belteri_minoseg_567 |>
    dplyr::filter(hom_30_felett > 0) |>
    dplyr::arrange(
      dplyr::desc(hom_30_felett)
    ) |>
    dplyr::select(
      homeid, hom_orak, median_szobaszam,
      kulonbozo_szobaszamok,
      hom_30_felett, hom_30_felett_pct
    )
)

# 7. Legrosszabb havi lefedettség
cat("\n--- Legalacsonyabb havi lefedettség ---\n")

print(
  belteri_minoseg_567 |>
    dplyr::arrange(legrosszabb_honap_pct) |>
    dplyr::select(
      homeid, honapok_adattal,
      legrosszabb_honap_pct,
      honapok_80_felett,
      kulonbozo_szobaszamok
    ) |>
    dplyr::slice_head(n = 10)
)

# 8. Mentés
saveRDS(
  belteri_minoseg_567,
  "belteri_minoseg_567.rds"
)



# 568. R-lépés – Beltéri környezeti profilok

# 1. Hőmérséklet havi átlagai
hom_havi_568 <- homerseklet_565 |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m", tz = "UTC")
  ) |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    atlag_hom = mean(temperature_C),
    median_hom = median(temperature_C),
    hideg_18_pct = 100 * mean(temperature_C < 18),
    .groups = "drop"
  )

# 2. Páratartalom havi átlagai
para_havi_568 <- paratartalom_565 |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m", tz = "UTC")
  ) |>
  dplyr::group_by(homeid, honap) |>
  dplyr::summarise(
    atlag_para = mean(humidity_pct),
    median_para = median(humidity_pct),
    magas_para_60_pct = 100 * mean(humidity_pct > 60),
    .groups = "drop"
  )

# 3. Három hónap azonos súlyú összesítése
belteri_profil_568 <- hom_havi_568 |>
  dplyr::inner_join(
    para_havi_568,
    by = c("homeid", "honap")
  ) |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    honapok = dplyr::n(),
    
    belteri_hom_C = mean(atlag_hom),
    belteri_para_pct = mean(atlag_para),
    
    hideg_18_pct = mean(hideg_18_pct),
    magas_para_60_pct = mean(magas_para_60_pct),
    
    havi_hom_tartomany =
      max(atlag_hom) - min(atlag_hom),
    
    .groups = "drop"
  )

# 4. Az összes órás mérésből számított
#    egyszerű átlag és medián
hom_alternativ_568 <- homerseklet_565 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    egyszeru_hom_C = mean(temperature_C),
    median_hom_C = median(temperature_C),
    .groups = "drop"
  )

para_alternativ_568 <- paratartalom_565 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    egyszeru_para_pct = mean(humidity_pct),
    median_para_pct = median(humidity_pct),
    .groups = "drop"
  )

belteri_profil_568 <- belteri_profil_568 |>
  dplyr::left_join(hom_alternativ_568, by = "homeid") |>
  dplyr::left_join(para_alternativ_568, by = "homeid") |>
  dplyr::left_join(
    belteri_minoseg_567 |>
      dplyr::select(
        homeid,
        kulonbozo_szobaszamok,
        legrosszabb_honap_pct
      ),
    by = "homeid"
  )

# 5. Mintanagyság és hiányok
cat("\n--- Beltéri profilok elkészültek ---\n")

print(
  belteri_profil_568 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      mindharom_honap = sum(honapok == 3),
      hianyzo_hom = sum(!is.finite(belteri_hom_C)),
      hianyzo_para = sum(!is.finite(belteri_para_pct))
    )
)

# 6. A két fő változó eloszlása
cat("\n--- Beltéri környezeti változók ---\n")

print(
  summary(
    belteri_profil_568[
      c(
        "belteri_hom_C",
        "belteri_para_pct",
        "hideg_18_pct",
        "magas_para_60_pct"
      )
    ]
  )
)

# 7. Átlagolási módszerek különbsége
cat("\n--- Átlagolási módszerek eltérései ---\n")

print(
  belteri_profil_568 |>
    dplyr::summarise(
      median_hom_elteres =
        median(abs(belteri_hom_C - egyszeru_hom_C)),
      max_hom_elteres =
        max(abs(belteri_hom_C - egyszeru_hom_C)),
      
      median_para_elteres =
        median(abs(belteri_para_pct - egyszeru_para_pct)),
      max_para_elteres =
        max(abs(belteri_para_pct - egyszeru_para_pct)),
      
      median_hom_median_elteres =
        median(abs(belteri_hom_C - median_hom_C)),
      
      median_para_median_elteres =
        median(abs(belteri_para_pct - median_para_pct))
    )
)

# 8. Kiemelt háztartások ellenőrzése
cat("\n--- Szélsőséges és változó helyiségszámú háztartások ---\n")

kiemelt_id_568 <- unique(c(
  "home268", "home120", "home202", "home183",
  belteri_profil_568$homeid[
    belteri_profil_568$kulonbozo_szobaszamok > 1
  ]
))

print(
  as.data.frame(
    belteri_profil_568 |>
      dplyr::filter(homeid %in% kiemelt_id_568) |>
      dplyr::select(
        homeid,
        belteri_hom_C,
        belteri_para_pct,
        hideg_18_pct,
        magas_para_60_pct,
        kulonbozo_szobaszamok,
        legrosszabb_honap_pct
      ) |>
      dplyr::mutate(
        dplyr::across(where(is.numeric), ~ round(.x, 2))
      )
  ),
  row.names = FALSE
)

# 9. Hőmérséklet és páratartalom kapcsolata
cat("\n--- Beltéri változók korrelációja ---\n")

print(
  round(
    cor(
      belteri_profil_568[
        c(
          "belteri_hom_C",
          "belteri_para_pct",
          "hideg_18_pct",
          "magas_para_60_pct"
        )
      ],
      method = "spearman"
    ),
    3
  )
)

# 10. Mentés
saveRDS(
  belteri_profil_568,
  "belteri_profil_568.rds"
)



# 569. R-lépés – Beltéri változók robusztussága

# 1. Havi mediánokból készített alternatív mutatók
belteri_robosztus_569 <- hom_havi_568 |>
  dplyr::select(homeid, honap, median_hom) |>
  dplyr::inner_join(
    para_havi_568 |>
      dplyr::select(homeid, honap, median_para),
    by = c("homeid", "honap")
  ) |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    robusztus_hom_C = mean(median_hom),
    robusztus_para_pct = mean(median_para),
    .groups = "drop"
  )

# 2. Összekapcsolás az elsődleges változókkal
belteri_ellenorzes_569 <- belteri_profil_568 |>
  dplyr::left_join(
    belteri_robosztus_569,
    by = "homeid"
  ) |>
  dplyr::mutate(
    hom_elteres_C =
      robusztus_hom_C - belteri_hom_C,
    
    para_elteres_pctpont =
      robusztus_para_pct - belteri_para_pct,
    
    abs_hom_elteres = abs(hom_elteres_C),
    abs_para_elteres = abs(para_elteres_pctpont)
  )

stopifnot(
  nrow(belteri_ellenorzes_569) == 145,
  all(is.finite(
    belteri_ellenorzes_569$robusztus_hom_C
  )),
  all(is.finite(
    belteri_ellenorzes_569$robusztus_para_pct
  ))
)

# 3. Mekkora az átlag és a robusztus változat eltérése?
cat("\n--- Az összesítési mód hatása ---\n")

print(
  belteri_ellenorzes_569 |>
    dplyr::summarise(
      median_hom_elteres_C =
        round(median(abs_hom_elteres), 3),
      
      max_hom_elteres_C =
        round(max(abs_hom_elteres), 3),
      
      hom_elteres_1C_felett =
        sum(abs_hom_elteres > 1),
      
      median_para_elteres =
        round(median(abs_para_elteres), 3),
      
      max_para_elteres =
        round(max(abs_para_elteres), 3),
      
      para_elteres_5pont_felett =
        sum(abs_para_elteres > 5)
    )
)

# 4. A háztartások sorrendjének egyezése
cat("\n--- Spearman-korrelációk ---\n")

print(
  data.frame(
    mutato = c(
      "Beltéri hőmérséklet",
      "Relatív páratartalom"
    ),
    spearman_rho = round(
      c(
        cor(
          belteri_ellenorzes_569$belteri_hom_C,
          belteri_ellenorzes_569$robusztus_hom_C,
          method = "spearman"
        ),
        cor(
          belteri_ellenorzes_569$belteri_para_pct,
          belteri_ellenorzes_569$robusztus_para_pct,
          method = "spearman"
        )
      ),
      4
    )
  )
)

# 5. Legnagyobb hőmérsékleti eltérések
cat("\n--- Legnagyobb hőmérsékleti eltérések ---\n")

print(
  belteri_ellenorzes_569 |>
    dplyr::arrange(dplyr::desc(abs_hom_elteres)) |>
    dplyr::select(
      homeid,
      belteri_hom_C,
      robusztus_hom_C,
      hom_elteres_C,
      hideg_18_pct,
      legrosszabb_honap_pct
    ) |>
    dplyr::slice_head(n = 10) |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    )
)

# 6. Legnagyobb páratartalmi eltérések
cat("\n--- Legnagyobb páratartalmi eltérések ---\n")

print(
  belteri_ellenorzes_569 |>
    dplyr::arrange(dplyr::desc(abs_para_elteres)) |>
    dplyr::select(
      homeid,
      belteri_para_pct,
      robusztus_para_pct,
      para_elteres_pctpont,
      magas_para_60_pct,
      legrosszabb_honap_pct
    ) |>
    dplyr::slice_head(n = 10) |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    )
)

# 7. Mentés
saveRDS(
  belteri_ellenorzes_569,
  "belteri_robusztussag_569.rds"
)



# 570. R-lépés – A és C modell súlyozási összehasonlítása

# 1. Azonos háztartások, minden klaszterváltozóval
kozos_adat_570 <- profil_tel_562 |>
  dplyr::left_join(
    belteri_profil_568 |>
      dplyr::select(
        homeid,
        belteri_hom_C,
        belteri_para_pct
      ),
    by = "homeid"
  )

belteri_valtozok_570 <- c(
  "belteri_hom_C",
  "belteri_para_pct"
)

valtozok_C_570 <- c(
  ossz_valtozok_559,
  belteri_valtozok_570
)

stopifnot(
  nrow(kozos_adat_570) == 145,
  !anyDuplicated(kozos_adat_570$homeid),
  all(is.finite(
    as.matrix(kozos_adat_570[, valtozok_C_570])
  ))
)

# 2. Egységes standardizálás
Z_570 <- scale(
  as.matrix(kozos_adat_570[, valtozok_C_570])
)

rownames(Z_570) <- kozos_adat_570$homeid

# 3. Súlyozó függvény
# A súlyok összege minden modellben 1.
sulyoz_570 <- function(
    Z, villany_suly, gaz_suly,
    hom_suly = 0, para_suly = 0
) {
  
  sulyok <- c(
    villany_suly, gaz_suly,
    hom_suly, para_suly
  )
  
  stopifnot(
    all(sulyok >= 0),
    abs(sum(sulyok) - 1) < 1e-8
  )
  
  aktiv <- c(
    villany_valtozok_555,
    gaz_valtozok_559,
    if (hom_suly > 0) "belteri_hom_C",
    if (para_suly > 0) "belteri_para_pct"
  )
  
  X <- Z[, aktiv, drop = FALSE]
  
  X[, villany_valtozok_555] <-
    X[, villany_valtozok_555] *
    sqrt(villany_suly / length(villany_valtozok_555))
  
  X[, gaz_valtozok_559] <-
    X[, gaz_valtozok_559] *
    sqrt(gaz_suly / length(gaz_valtozok_559))
  
  if (hom_suly > 0) {
    X[, "belteri_hom_C"] <-
      X[, "belteri_hom_C"] * sqrt(hom_suly)
  }
  
  if (para_suly > 0) {
    X[, "belteri_para_pct"] <-
      X[, "belteri_para_pct"] * sqrt(para_suly)
  }
  
  X
}

# 4. A modell és a három C-modellváltozat
X_lista_570 <- list(
  A = sulyoz_570(
    Z_570, 0.5, 0.5
  ),
  C1 = sulyoz_570(
    Z_570, 0.4, 0.4, 0.1, 0.1
  ),
  C2 = sulyoz_570(
    Z_570, 1/3, 1/3, 1/6, 1/6
  ),
  C3 = sulyoz_570(
    Z_570, 6/11, 3/11, 1/11, 1/11
  )
)

# 5. Hierarchikus klaszterezés
modellek_570 <- lapply(
  X_lista_570,
  function(X) {
    tav <- dist(X, method = "euclidean")
    ward <- hclust(tav, method = "ward.D2")
    
    list(
      tav = tav,
      ward = ward
    )
  }
)

# 6. Sziluettértékek és klaszterméretek
eredmenyek_570 <- dplyr::bind_rows(
  lapply(names(modellek_570), function(nev) {
    
    modell <- modellek_570[[nev]]
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        besorolas <- cutree(
          modell$ward, k = k
        )
        
        sil <- cluster::silhouette(
          besorolas, modell$tav
        )
        
        data.frame(
          modell = nev,
          k = k,
          silhouette = mean(sil[, "sil_width"]),
          legkisebb_klaszter =
            min(table(besorolas)),
          meretek = paste(
            as.integer(table(besorolas)),
            collapse = ", "
          )
        )
      })
    )
  })
)

cat("\n--- Sziluettértékek és klaszterméretek ---\n")

print(
  eredmenyek_570 |>
    dplyr::mutate(
      silhouette = round(silhouette, 4)
    ),
  row.names = FALSE
)

# 7. C modellek egyezése az A modellel
# és a C1 alapváltozattal
egyezes_570 <- dplyr::bind_rows(
  lapply(2:4, function(k) {
    
    alap_A <- cutree(
      modellek_570$A$ward, k = k
    )
    
    alap_C1 <- cutree(
      modellek_570$C1$ward, k = k
    )
    
    dplyr::bind_rows(
      lapply(c("C1", "C2", "C3"), function(nev) {
        
        aktualis <- cutree(
          modellek_570[[nev]]$ward, k = k
        )
        
        data.frame(
          k = k,
          modell = nev,
          ARI_A_modellel =
            ARI_562(alap_A, aktualis),
          ARI_C1_modellel =
            ARI_562(alap_C1, aktualis)
        )
      })
    )
  })
)

cat("\n--- Klaszterbesorolások egyezése ---\n")

print(
  egyezes_570 |>
    dplyr::mutate(
      dplyr::across(
        starts_with("ARI"),
        ~ round(.x, 4)
      )
    ),
  row.names = FALSE
)

# 8. Eredmények mentése
saveRDS(
  list(
    adat = kozos_adat_570,
    Z = Z_570,
    modellek = modellek_570,
    eredmenyek = eredmenyek_570,
    egyezes = egyezes_570
  ),
  "A_C_sulyozasi_osszehasonlitas_570.rds"
)




# 571. R-lépés – A és C modellek klaszterprofiljai

# 1. Kiegészítő beltéri mutatók hozzákapcsolása
profil_571 <- kozos_adat_570 |>
  dplyr::left_join(
    belteri_profil_568 |>
      dplyr::select(
        homeid,
        hideg_18_pct,
        magas_para_60_pct
      ),
    by = "homeid"
  )

stopifnot(
  nrow(profil_571) == 145,
  identical(
    profil_571$homeid,
    kozos_adat_570$homeid
  )
)

# 2. Klaszterprofilok minden modellre
profilok_571 <- dplyr::bind_rows(
  lapply(names(modellek_570), function(nev) {
    
    dplyr::bind_rows(
      lapply(3:4, function(k) {
        
        besorolas <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )
        
        sil <- cluster::silhouette(
          besorolas,
          modellek_570[[nev]]$tav
        )
        
        adat <- profil_571
        
        adat$klaszter <- unname(
          besorolas[adat$homeid]
        )
        
        # A sziluettszélességek sorrendjének
        # ellenőrzése és hozzárendelése
        stopifnot(
          identical(
            as.integer(adat$klaszter),
            as.integer(sil[, "cluster"])
          )
        )
        
        adat$sil_width <- sil[, "sil_width"]
        
        adat |>
          dplyr::group_by(klaszter) |>
          dplyr::summarise(
            n = dplyr::n(),
            
            atlag_W = round(
              mean(atlag_W), 1
            ),
            
            gaz_5C_kWh = round(
              mean(gaz_5C_kWh), 1
            ),
            
            hofok_erzekenyseg = round(
              mean(gaz_hofok_erzekenyseg), 2
            ),
            
            gaz_hetvege_pct = round(
              mean(gaz_hetvegi_kulonbseg_arany), 1
            ),
            
            hom_C = round(
              mean(belteri_hom_C), 2
            ),
            
            para_pct = round(
              mean(belteri_para_pct), 1
            ),
            
            hideg_18_pct = round(
              mean(hideg_18_pct), 1
            ),
            
            magas_para_60_pct = round(
              mean(magas_para_60_pct), 1
            ),
            
            atlag_silhouette = round(
              mean(sil_width), 3
            ),
            
            negativ_sil_pct = round(
              100 * mean(sil_width < 0), 1
            ),
            
            .groups = "drop"
          ) |>
          dplyr::mutate(
            modell = nev,
            k = k,
            .before = 1
          )
      })
    )
  })
)

# 3. Háromklaszteres eredmények
cat("\n--- HÁROMKLASZTERES PROFILOK ---\n")

print(
  as.data.frame(
    profilok_571 |>
      dplyr::filter(k == 3)
  ),
  row.names = FALSE
)

# 4. Négyklaszteres eredmények
cat("\n--- NÉGYKLASZTERES PROFILOK ---\n")

print(
  as.data.frame(
    profilok_571 |>
      dplyr::filter(k == 4)
  ),
  row.names = FALSE
)

# 5. Különösen hideg és párás háztartások
# klaszterbesorolásának ellenőrzése
kiemelt_571 <- c(
  "home268", "home120",
  "home202", "home183"
)

kiemelt_besorolas_571 <- dplyr::bind_rows(
  lapply(names(modellek_570), function(nev) {
    
    dplyr::bind_rows(
      lapply(3:4, function(k) {
        
        besorolas <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )
        
        data.frame(
          modell = nev,
          k = k,
          homeid = kiemelt_571,
          klaszter = unname(
            besorolas[kiemelt_571]
          )
        )
      })
    )
  })
)

cat("\n--- Kiemelt háztartások besorolása ---\n")

print(
  kiemelt_besorolas_571,
  row.names = FALSE
)

# 6. Mentés
saveRDS(
  list(
    profilok = profilok_571,
    kiemelt_besorolas = kiemelt_besorolas_571
  ),
  "A_C_klaszterprofilok_571.rds"
)



# 572. R-lépés – Részmintás klaszterstabilitás

set.seed(572)

# 1. Vizsgált súlyozások
sulyok_572 <- list(
  A  = c(0.5, 0.5, 0, 0),
  C1 = c(0.4, 0.4, 0.1, 0.1),
  C2 = c(1/3, 1/3, 1/6, 1/6),
  C3 = c(6/11, 3/11, 1/11, 1/11)
)

# 2. Ismételt 80%-os részmintavétel
stabilitas_572 <- dplyr::bind_rows(
  lapply(seq_len(100), function(ismetles) {
    
    idx <- sort(
      sample(
        seq_len(nrow(kozos_adat_570)),
        size = floor(0.8 * nrow(kozos_adat_570)),
        replace = FALSE
      )
    )
    
    id <- kozos_adat_570$homeid[idx]
    
    # Újrastandardizálás a részmintán
    Z_uj <- scale(
      as.matrix(
        kozos_adat_570[idx, valtozok_C_570]
      )
    )
    
    rownames(Z_uj) <- id
    
    dplyr::bind_rows(
      lapply(names(sulyok_572), function(nev) {
        
        w <- sulyok_572[[nev]]
        
        # Eredeti skálázás
        X_fix <- X_lista_570[[nev]][
          id, , drop = FALSE
        ]
        
        # Új skálázás
        X_uj <- sulyoz_570(
          Z_uj, w[1], w[2], w[3], w[4]
        )
        
        ward_fix <- hclust(
          dist(X_fix), method = "ward.D2"
        )
        
        ward_uj <- hclust(
          dist(X_uj), method = "ward.D2"
        )
        
        dplyr::bind_rows(
          lapply(c("rogzitett", "ujraszamolt"),
                 function(skala) {
                   
                   ward <- if (skala == "rogzitett") {
                     ward_fix
                   } else {
                     ward_uj
                   }
                   
                   dplyr::bind_rows(
                     lapply(2:4, function(k) {
                       
                       eredeti <- cutree(
                         modellek_570[[nev]]$ward,
                         k = k
                       )[id]
                       
                       uj <- cutree(
                         ward, k = k
                       )[id]
                       
                       data.frame(
                         ismetles = ismetles,
                         modell = nev,
                         skala = skala,
                         k = k,
                         ARI = ARI_562(eredeti, uj)
                       )
                     })
                   )
                 })
        )
      })
    )
  })
)

# 3. Összefoglaló stabilitási mutatók
stabilitas_ossz_572 <- stabilitas_572 |>
  dplyr::group_by(modell, skala, k) |>
  dplyr::summarise(
    median_ARI = median(ARI),
    atlag_ARI = mean(ARI),
    P10_ARI = unname(quantile(ARI, 0.10)),
    P90_ARI = unname(quantile(ARI, 0.90)),
    ARI_075_felett_pct = 100 * mean(ARI >= 0.75),
    .groups = "drop"
  )

cat("\n--- RÉSZMINTÁS STABILITÁS ---\n")

print(
  as.data.frame(
    stabilitas_ossz_572 |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 4. Stabilitási eredmények mentése
saveRDS(
  list(
    reszletes = stabilitas_572,
    osszefoglalo = stabilitas_ossz_572,
    seed = 572,
    ismetlesek = 100,
    mintaarany = 0.8
  ),
  "klaszter_stabilitas_572.rds"
)





# 573. R-lépés – Klaszterenkénti stabilitás

set.seed(572)

# 1. Vizsgált modell-klaszterszám párok
jeloltek_573 <- data.frame(
  modell = c("A", "A", "C1", "C3", "C3"),
  k = c(3, 4, 4, 3, 4)
)

# 2. Jaccard-index két halmaz között
jaccard_573 <- function(a, b) {
  metszet <- length(intersect(a, b))
  unio <- length(union(a, b))
  
  if (unio == 0) return(NA_real_)
  
  metszet / unio
}

# 3. Az eredeti klaszterhez legjobban
# illeszkedő részmintás klaszter
legjobb_jaccard_573 <- function(
    eredeti_besorolas, uj_besorolas, klaszter_id
) {
  
  eredeti_tagok <- names(eredeti_besorolas)[
    eredeti_besorolas == klaszter_id
  ]
  
  uj_csoportok <- split(
    names(uj_besorolas),
    uj_besorolas
  )
  
  max(vapply(
    uj_csoportok,
    function(tagok) {
      jaccard_573(eredeti_tagok, tagok)
    },
    numeric(1)
  ))
}

# 4. Ismételt részmintás ellenőrzés
klaszter_stabilitas_573 <- dplyr::bind_rows(
  lapply(seq_len(100), function(ismetles) {
    
    idx <- sort(sample(
      seq_len(nrow(kozos_adat_570)),
      size = floor(0.8 * nrow(kozos_adat_570)),
      replace = FALSE
    ))
    
    id <- kozos_adat_570$homeid[idx]
    
    Z_uj <- scale(
      as.matrix(
        kozos_adat_570[idx, valtozok_C_570]
      )
    )
    rownames(Z_uj) <- id
    
    dplyr::bind_rows(
      lapply(seq_len(nrow(jeloltek_573)), function(j) {
        
        nev <- jeloltek_573$modell[j]
        k <- jeloltek_573$k[j]
        w <- sulyok_572[[nev]]
        
        eredeti <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )[id]
        
        X_uj <- sulyoz_570(
          Z_uj, w[1], w[2], w[3], w[4]
        )
        
        uj_ward <- hclust(
          dist(X_uj),
          method = "ward.D2"
        )
        
        uj <- cutree(uj_ward, k = k)
        uj <- uj[id]
        
        dplyr::bind_rows(
          lapply(sort(unique(eredeti)), function(csoport) {
            
            data.frame(
              ismetles = ismetles,
              modell = nev,
              k = k,
              klaszter = csoport,
              jaccard = legjobb_jaccard_573(
                eredeti, uj, csoport
              )
            )
          })
        )
      })
    )
  })
)

# 5. Eredeti klaszterméretek
eredeti_meretek_573 <- dplyr::bind_rows(
  lapply(seq_len(nrow(jeloltek_573)), function(j) {
    
    nev <- jeloltek_573$modell[j]
    k <- jeloltek_573$k[j]
    
    tb <- table(cutree(
      modellek_570[[nev]]$ward,
      k = k
    ))
    
    data.frame(
      modell = nev,
      k = k,
      klaszter = as.integer(names(tb)),
      eredeti_n = as.integer(tb)
    )
  })
)

# 6. Klaszterenkénti stabilitás
klaszter_stabilitas_ossz_573 <-
  klaszter_stabilitas_573 |>
  dplyr::group_by(modell, k, klaszter) |>
  dplyr::summarise(
    median_jaccard = median(jaccard),
    P10_jaccard = unname(quantile(jaccard, 0.10)),
    P90_jaccard = unname(quantile(jaccard, 0.90)),
    jaccard_075_pct = 100 * mean(jaccard >= 0.75),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    eredeti_meretek_573,
    by = c("modell", "k", "klaszter")
  ) |>
  dplyr::select(
    modell, k, klaszter, eredeti_n,
    median_jaccard,
    P10_jaccard,
    P90_jaccard,
    jaccard_075_pct
  )

cat("\n--- KLASZTERENKÉNTI STABILITÁS ---\n")

print(
  as.data.frame(
    klaszter_stabilitas_ossz_573 |>
      dplyr::mutate(
        dplyr::across(
          c(
            median_jaccard,
            P10_jaccard,
            P90_jaccard,
            jaccard_075_pct
          ),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 7. Mentés
saveRDS(
  list(
    reszletes = klaszter_stabilitas_573,
    osszefoglalo = klaszter_stabilitas_ossz_573
  ),
  "klaszterenkenti_stabilitas_573.rds"
)


# 574. R-lépés – A hétvégi gázváltozó hatása

# 1. Csökkentett gázváltozó-készlet
gaz_valtozok_574 <- setdiff(
  gaz_valtozok_559,
  "gaz_hetvegi_kulonbseg_arany"
)

# 2. Standardizált változók átvétele
#    Azonos 145 háztartás, változatlan skálázás
Z_574 <- Z_570[, c(
  villany_valtozok_555,
  gaz_valtozok_574,
  belteri_valtozok_570
), drop = FALSE]

# 3. Csökkentett modellek súlyozása
keszit_574 <- function(nev) {
  
  if (nev == "A") {
    w <- c(0.5, 0.5, 0, 0)
  } else if (nev == "C1") {
    w <- c(0.4, 0.4, 0.1, 0.1)
  } else {
    # C3: mind a 10 változó azonos súlya
    w <- c(6/10, 2/10, 1/10, 1/10)
  }
  
  X <- Z_574
  
  if (nev == "A") {
    X <- X[, c(
      villany_valtozok_555,
      gaz_valtozok_574
    ), drop = FALSE]
  }
  
  X[, villany_valtozok_555] <-
    X[, villany_valtozok_555] *
    sqrt(w[1] / 6)
  
  X[, gaz_valtozok_574] <-
    X[, gaz_valtozok_574] *
    sqrt(w[2] / 2)
  
  if (nev != "A") {
    X[, "belteri_hom_C"] <-
      X[, "belteri_hom_C"] * sqrt(w[3])
    
    X[, "belteri_para_pct"] <-
      X[, "belteri_para_pct"] * sqrt(w[4])
  }
  
  tav <- dist(X)
  ward <- hclust(tav, method = "ward.D2")
  
  list(tav = tav, ward = ward)
}

# 4. A három vizsgált modell
modellek_574 <- lapply(
  c("A", "C1", "C3"),
  keszit_574
)

# 5. Eredeti és csökkentett változatok
#    összehasonlítása
osszehasonlitas_574 <- dplyr::bind_rows(
  lapply(names(modellek_574), function(nev) {
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        regi <- cutree(
          modellek_570[[nev]]$ward, k = k
        )
        
        uj <- cutree(
          modellek_574[[nev]]$ward, k = k
        )
        
        sil <- cluster::silhouette(
          uj,
          modellek_574[[nev]]$tav
        )
        
        data.frame(
          modell = nev,
          k = k,
          ARI = ARI_562(regi, uj),
          uj_silhouette =
            mean(sil[, "sil_width"]),
          uj_meretek = paste(
            as.integer(table(uj)),
            collapse = ", "
          )
        )
      })
    )
  })
)

cat("\n--- Hétvégi gázváltozó elhagyásának hatása ---\n")

print(
  osszehasonlitas_574 |>
    dplyr::mutate(
      dplyr::across(
        c(ARI, uj_silhouette),
        ~ round(.x, 4)
      )
    ),
  row.names = FALSE
)

# 6. Az A4 hidegebb, 11 fős klaszterének
#    fennmaradása
eredeti_A4 <- cutree(
  modellek_570$A$ward, k = 4
)

uj_A4 <- cutree(
  modellek_574$A$ward, k = 4
)

eredeti_hideg <- names(eredeti_A4)[
  eredeti_A4 == 4
]

uj_csoportok <- split(
  names(uj_A4), uj_A4
)

hideg_jaccard_574 <- sapply(
  uj_csoportok,
  function(tagok) {
    length(intersect(eredeti_hideg, tagok)) /
      length(union(eredeti_hideg, tagok))
  }
)

cat("\n--- A4 hideg klaszterének egyezése ---\n")

print(round(hideg_jaccard_574, 4))

cat(
  "\nLegjobb Jaccard:",
  round(max(hideg_jaccard_574), 4),
  "\n"
)

# 7. Mentés
saveRDS(
  list(
    modellek = modellek_574,
    osszehasonlitas = osszehasonlitas_574,
    hideg_jaccard = hideg_jaccard_574
  ),
  "hetvegi_gaz_erzekenyseg_574.rds"
)




# 575. R-lépés – A 574. lépés hibájának javítása

# 1. A meglévő modellek elnevezése
names(modellek_574) <- c("A", "C1", "C3")

print(names(modellek_574))

# 2. Összehasonlító eredmények újraszámítása
osszehasonlitas_574 <- dplyr::bind_rows(
  lapply(names(modellek_574), function(nev) {
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        regi <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )
        
        uj <- cutree(
          modellek_574[[nev]]$ward,
          k = k
        )
        
        sil <- cluster::silhouette(
          uj,
          modellek_574[[nev]]$tav
        )
        
        data.frame(
          modell = nev,
          k = k,
          ARI = ARI_562(regi, uj),
          uj_silhouette = mean(sil[, "sil_width"]),
          uj_meretek = paste(
            as.integer(table(uj)),
            collapse = ", "
          )
        )
      })
    )
  })
)

cat("\n--- Hétvégi gázváltozó elhagyásának hatása ---\n")

print(
  as.data.frame(
    osszehasonlitas_574 |>
      dplyr::mutate(
        dplyr::across(
          c(ARI, uj_silhouette),
          ~ round(.x, 4)
        )
      )
  ),
  row.names = FALSE
)

# 3. Az A4 eredeti hidegebb klasztere
eredeti_A4 <- cutree(
  modellek_570$A$ward,
  k = 4
)

uj_A4 <- cutree(
  modellek_574$A$ward,
  k = 4
)

eredeti_hideg <- names(eredeti_A4)[
  eredeti_A4 == 4
]

# 4. Egyezés az új klaszterekkel
uj_csoportok <- split(
  names(uj_A4),
  uj_A4
)

hideg_jaccard_574 <- sapply(
  uj_csoportok,
  function(tagok) {
    length(intersect(eredeti_hideg, tagok)) /
      length(union(eredeti_hideg, tagok))
  }
)

cat("\n--- A4 hidegebb klaszterének egyezése ---\n")

print(round(hideg_jaccard_574, 4))

cat(
  "\nLegjobb Jaccard:",
  round(max(hideg_jaccard_574), 4),
  "\n"
)

# 5. Eredmények mentése
saveRDS(
  list(
    modellek = modellek_574,
    osszehasonlitas = osszehasonlitas_574,
    hideg_jaccard = hideg_jaccard_574
  ),
  "hetvegi_gaz_erzekenyseg_574.rds"
)




# 576. R-lépés – Változóelhagyás és újrasúlyozás

# 1. Az elhagyandó változó
kihagyott_576 <- "gaz_hetvegi_kulonbseg_arany"

# 2. Eredeti súlyok megtartása mellett
#    egyszerűen elhagyjuk a változó oszlopát
X_fix_576 <- lapply(
  X_lista_570[c("A", "C1", "C3")],
  function(X) {
    X[, setdiff(colnames(X), kihagyott_576),
      drop = FALSE]
  }
)

# 3. Klaszterezés változatlan megmaradó súlyokkal
modellek_fix_576 <- lapply(
  X_fix_576,
  function(X) {
    tav <- dist(X, method = "euclidean")
    ward <- hclust(tav, method = "ward.D2")
    list(tav = tav, ward = ward)
  }
)

# 4. Három modellváltozat összehasonlítása
eredmenyek_576 <- dplyr::bind_rows(
  lapply(c("A", "C1", "C3"), function(nev) {
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        eredeti <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )
        
        csak_elhagyas <- cutree(
          modellek_fix_576[[nev]]$ward,
          k = k
        )
        
        ujrasulyozott <- cutree(
          modellek_574[[nev]]$ward,
          k = k
        )
        
        data.frame(
          modell = nev,
          k = k,
          
          ARI_elhagyas = ARI_562(
            eredeti, csak_elhagyas
          ),
          
          ARI_ujrasulyozas = ARI_562(
            csak_elhagyas, ujrasulyozott
          ),
          
          ARI_teljes = ARI_562(
            eredeti, ujrasulyozott
          ),
          
          fix_meretek = paste(
            as.integer(table(csak_elhagyas)),
            collapse = ", "
          )
        )
      })
    )
  })
)

cat("\n--- Változóelhagyás vs. újrasúlyozás ---\n")

print(
  as.data.frame(
    eredmenyek_576 |>
      dplyr::mutate(
        dplyr::across(
          starts_with("ARI"),
          ~ round(.x, 4)
        )
      )
  ),
  row.names = FALSE
)

# 5. Az A4 hidegebb klaszterének
#    fennmaradása az eredeti súlyok mellett
eredeti_A4_576 <- cutree(
  modellek_570$A$ward, k = 4
)

fix_A4_576 <- cutree(
  modellek_fix_576$A$ward, k = 4
)

hideg_id_576 <- names(eredeti_A4_576)[
  eredeti_A4_576 == 4
]

atfedes_576 <- dplyr::bind_rows(
  lapply(sort(unique(fix_A4_576)), function(csoport) {
    
    uj_tagok <- names(fix_A4_576)[
      fix_A4_576 == csoport
    ]
    
    kozos <- length(
      intersect(hideg_id_576, uj_tagok)
    )
    
    data.frame(
      uj_klaszter = csoport,
      uj_klaszter_n = length(uj_tagok),
      eredeti_11_bol = kozos,
      jaccard = kozos /
        length(union(hideg_id_576, uj_tagok))
    )
  })
)

cat("\n--- A4 hidegebb csoportjának átfedése ---\n")

print(
  atfedes_576 |>
    dplyr::mutate(
      jaccard = round(jaccard, 4)
    ),
  row.names = FALSE
)

# 6. Gázváltozók közötti korrelációk
cat("\n--- Gázváltozók Spearman-korrelációja ---\n")

print(
  round(
    cor(
      kozos_adat_570[, gaz_valtozok_559],
      method = "spearman"
    ),
    3
  )
)

# 7. Mentés
saveRDS(
  list(
    modellek = modellek_fix_576,
    osszehasonlitas = eredmenyek_576,
    hideg_atfedes = atfedes_576
  ),
  "gazvaltozo_elhagyas_kontroll_576.rds"
)



# 577. R-lépés – Korreláló gázváltozók hatása

# 1. Külön-külön elhagyandó változók
kihagyasok_577 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg"
)

vizsgalt_modellek_577 <- c("A", "C1", "C3")

stopifnot(
  all(kihagyasok_577 %in% colnames(X_lista_570$A))
)

# 2. Csökkentett modellek létrehozása
modellek_577 <- list()

for (nev in vizsgalt_modellek_577) {
  
  for (kihagyott in kihagyasok_577) {
    
    X <- X_lista_570[[nev]][
      ,
      setdiff(
        colnames(X_lista_570[[nev]]),
        kihagyott
      ),
      drop = FALSE
    ]
    
    tav <- dist(X, method = "euclidean")
    ward <- hclust(tav, method = "ward.D2")
    
    kulcs <- paste(nev, kihagyott, sep = "__")
    
    modellek_577[[kulcs]] <- list(
      tav = tav,
      ward = ward
    )
  }
}

# 3. Klaszterbesorolások összehasonlítása
eredmenyek_577 <- dplyr::bind_rows(
  lapply(vizsgalt_modellek_577, function(nev) {
    
    dplyr::bind_rows(
      lapply(kihagyasok_577, function(kihagyott) {
        
        kulcs <- paste(nev, kihagyott, sep = "__")
        modell_uj <- modellek_577[[kulcs]]
        
        dplyr::bind_rows(
          lapply(3:4, function(k) {
            
            eredeti <- cutree(
              modellek_570[[nev]]$ward,
              k = k
            )
            
            uj <- cutree(
              modell_uj$ward,
              k = k
            )
            
            sil <- cluster::silhouette(
              uj,
              modell_uj$tav
            )
            
            data.frame(
              modell = nev,
              kihagyott = kihagyott,
              k = k,
              ARI = ARI_562(eredeti, uj),
              silhouette = mean(sil[, "sil_width"]),
              meretek = paste(
                as.integer(table(uj)),
                collapse = ", "
              )
            )
          })
        )
      })
    )
  })
)

cat("\n--- Korreláló gázváltozók elhagyása ---\n")

print(
  as.data.frame(
    eredmenyek_577 |>
      dplyr::mutate(
        dplyr::across(
          c(ARI, silhouette),
          ~ round(.x, 4)
        )
      )
  ),
  row.names = FALSE
)

# 4. Az A4 hidegebb klaszterének ellenőrzése
eredeti_A4_577 <- cutree(
  modellek_570$A$ward,
  k = 4
)

hideg_id_577 <- names(eredeti_A4_577)[
  eredeti_A4_577 == 4
]

hideg_atfedes_577 <- dplyr::bind_rows(
  lapply(kihagyasok_577, function(kihagyott) {
    
    kulcs <- paste("A", kihagyott, sep = "__")
    
    uj <- cutree(
      modellek_577[[kulcs]]$ward,
      k = 4
    )
    
    uj_csoportok <- split(names(uj), uj)
    
    atfedes <- vapply(
      uj_csoportok,
      function(tagok) {
        
        kozos <- length(
          intersect(hideg_id_577, tagok)
        )
        
        kozos / length(
          union(hideg_id_577, tagok)
        )
      },
      numeric(1)
    )
    
    legjobb <- names(which.max(atfedes))
    
    data.frame(
      kihagyott = kihagyott,
      legjobb_uj_klaszter = legjobb,
      uj_klaszter_n =
        length(uj_csoportok[[legjobb]]),
      eredeti_11_bol =
        length(intersect(
          hideg_id_577,
          uj_csoportok[[legjobb]]
        )),
      legjobb_jaccard = max(atfedes)
    )
  })
)

cat("\n--- A4 hidegebb klaszterének fennmaradása ---\n")

print(
  hideg_atfedes_577 |>
    dplyr::mutate(
      legjobb_jaccard = round(legjobb_jaccard, 4)
    ),
  row.names = FALSE
)

# 5. Mentés
saveRDS(
  list(
    modellek = modellek_577,
    eredmenyek = eredmenyek_577,
    hideg_atfedes = hideg_atfedes_577
  ),
  "gaz_korrelacio_erzekenyseg_577.rds"
)





# 578. R-lépés – Hétvégi gázváltozó diagnosztikája

# 1. Az elemzéshez használt változók
gaz_diagnosztika_578 <- kozos_adat_570 |>
  dplyr::select(
    homeid,
    gaz_5C_kWh,
    gaz_hofok_erzekenyseg,
    gaz_hetvegi_kulonbseg_arany,
    napok_tel
  )

# 2. A hétvégi gázváltozó eloszlása
cat("\n--- Hétvégi gázváltozó eloszlása ---\n")

print(
  summary(
    gaz_diagnosztika_578$
      gaz_hetvegi_kulonbseg_arany
  )
)

cat("\n--- Részletes percentilisek ---\n")

print(
  round(
    quantile(
      gaz_diagnosztika_578$
        gaz_hetvegi_kulonbseg_arany,
      probs = c(
        0, 0.01, 0.05, 0.10, 0.25,
        0.50, 0.75, 0.90, 0.95, 0.99, 1
      )
    ),
    2
  )
)

# 3. Szélsőséges értékek gyakorisága
cat("\n--- Szélsőséges hétvégi eltérések ---\n")

print(
  gaz_diagnosztika_578 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      negativ = sum(
        gaz_hetvegi_kulonbseg_arany < 0
      ),
      abs_20_felett = sum(
        abs(gaz_hetvegi_kulonbseg_arany) > 20
      ),
      abs_50_felett = sum(
        abs(gaz_hetvegi_kulonbseg_arany) > 50
      ),
      abs_100_felett = sum(
        abs(gaz_hetvegi_kulonbseg_arany) > 100
      )
    )
)

# 4. A legnagyobb abszolút hétvégi eltérések
cat("\n--- Legszélsőségesebb háztartások ---\n")

print(
  gaz_diagnosztika_578 |>
    dplyr::mutate(
      abs_hetvege = abs(
        gaz_hetvegi_kulonbseg_arany
      )
    ) |>
    dplyr::arrange(
      dplyr::desc(abs_hetvege)
    ) |>
    dplyr::select(
      homeid,
      gaz_hetvegi_kulonbseg_arany,
      gaz_5C_kWh,
      gaz_hofok_erzekenyseg,
      napok_tel
    ) |>
    dplyr::slice_head(n = 15)
)

# 5. Összefüggés a fogyasztási szinttel
#    és a mérési napok számával
cat("\n--- Spearman-korrelációk ---\n")

print(
  round(
    cor(
      gaz_diagnosztika_578[, c(
        "gaz_hetvegi_kulonbseg_arany",
        "gaz_5C_kWh",
        "gaz_hofok_erzekenyseg",
        "napok_tel"
      )],
      method = "spearman",
      use = "complete.obs"
    ),
    3
  )
)

# 6. Az A4 eredeti hidegebb klasztere
gaz_diagnosztika_578$A4_klaszter <-
  unname(
    cutree(
      modellek_570$A$ward,
      k = 4
    )[gaz_diagnosztika_578$homeid]
  )

cat("\n--- Hétvégi gázváltozó az A4 klasztereiben ---\n")

print(
  gaz_diagnosztika_578 |>
    dplyr::group_by(A4_klaszter) |>
    dplyr::summarise(
      n = dplyr::n(),
      hetvege_atlag = mean(
        gaz_hetvegi_kulonbseg_arany
      ),
      hetvege_median = median(
        gaz_hetvegi_kulonbseg_arany
      ),
      hetvege_min = min(
        gaz_hetvegi_kulonbseg_arany
      ),
      hetvege_max = max(
        gaz_hetvegi_kulonbseg_arany
      ),
      median_napok = median(napok_tel),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    )
)

# 7. A háromhavi gázmodell szerkezete
cat("\n--- Háromhavi gázmodellek oszlopai ---\n")

print(names(gaz_tel_modellek_561))

cat("\n--- Gázmodell-adatok oszlopai ---\n")

print(names(gaz_modell_adat_554))

# 8. Mentés
saveRDS(
  gaz_diagnosztika_578,
  "gaz_hetvege_diagnosztika_578.rds"
)




# 579. R-lépés – Hétvégi és hétköznapi adatlefedettség

# 1. A teljes téli naptár
naptar_579 <- tibble::tibble(
  datum = seq(
    as.Date("2017-12-01"),
    as.Date("2018-02-28"),
    by = "day"
  )
) |>
  dplyr::mutate(
    hetvege = as.POSIXlt(datum)$wday %in% c(0, 6)
  )

elvart_hetvege_579 <- sum(naptar_579$hetvege)
elvart_hetkoznap_579 <- sum(!naptar_579$hetvege)

cat("\n--- Elvárt napok ---\n")
print(data.frame(
  osszes = nrow(naptar_579),
  hetvege = elvart_hetvege_579,
  hetkoznap = elvart_hetkoznap_579
))

# 2. Ténylegesen felhasználható gáznapi adatok
gaz_napi_579 <- gaz_modell_adat_554 |>
  dplyr::filter(
    datum >= as.Date("2017-12-01"),
    datum <= as.Date("2018-02-28"),
    homeid %in% gaz_diagnosztika_578$homeid,
    is.finite(napi_kWh),
    is.finite(futesi_foknap)
  ) |>
  dplyr::mutate(
    hetvege = as.POSIXlt(datum)$wday %in% c(0, 6)
  )

# 3. Ellenőrzés: egy háztartásra egy napi rekord
dupla_nap_579 <- gaz_napi_579 |>
  dplyr::count(homeid, datum) |>
  dplyr::filter(n > 1)

cat("\nDuplikált háztartás-napok száma:",
    nrow(dupla_nap_579), "\n")

stopifnot(nrow(dupla_nap_579) == 0)

# 4. Háztartásonkénti napok és lefedettség
gaz_lefedettseg_579 <- gaz_napi_579 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    osszes_nap = dplyr::n(),
    hetvegi_napok = sum(hetvege),
    hetkoznapi_napok = sum(!hetvege),
    
    atlag_hetvegi_kWh = if (any(hetvege)) {
      mean(napi_kWh[hetvege])
    } else NA_real_,
    
    atlag_hetkoznapi_kWh = if (any(!hetvege)) {
      mean(napi_kWh[!hetvege])
    } else NA_real_,
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    hetvegi_lefedettseg_pct =
      100 * hetvegi_napok / elvart_hetvege_579,
    
    hetkoznapi_lefedettseg_pct =
      100 * hetkoznapi_napok / elvart_hetkoznap_579
  ) |>
  dplyr::right_join(
    gaz_diagnosztika_578,
    by = "homeid"
  )

stopifnot(nrow(gaz_lefedettseg_579) == 145)

# 5. Ellenőrzés a korábbi modellezési napszámmal
cat("\n--- Napszámok egyezése ---\n")

print(
  gaz_lefedettseg_579 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      egyezo_napszam =
        sum(osszes_nap == napok_tel, na.rm = TRUE),
      eltero_napszam =
        sum(osszes_nap != napok_tel, na.rm = TRUE),
      max_abs_elteres =
        max(abs(osszes_nap - napok_tel), na.rm = TRUE)
    )
)

# 6. Lefedettség az A4 klaszterek szerint
cat("\n--- Lefedettség az A4 klaszterekben ---\n")

print(
  gaz_lefedettseg_579 |>
    dplyr::group_by(A4_klaszter) |>
    dplyr::summarise(
      n = dplyr::n(),
      median_osszes_nap = median(osszes_nap),
      median_hetvegi_nap = median(hetvegi_napok),
      median_hetkoznapi_nap = median(hetkoznapi_napok),
      
      median_hetvegi_lefedettseg =
        median(hetvegi_lefedettseg_pct),
      
      median_hetkoznapi_lefedettseg =
        median(hetkoznapi_lefedettseg_pct),
      
      hetvegi_lefedettseg_50_alatt =
        sum(hetvegi_lefedettseg_pct < 50),
      
      .groups = "drop"
    ) |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric),
        ~ round(.x, 2)
      )
    )
)

# 7. Az A4 negyedik klaszterének mind a 11 tagja
cat("\n--- A4 negyedik klaszter: egyedi ellenőrzés ---\n")

print(
  as.data.frame(
    gaz_lefedettseg_579 |>
      dplyr::filter(A4_klaszter == 4) |>
      dplyr::select(
        homeid,
        osszes_nap,
        hetvegi_napok,
        hetkoznapi_napok,
        hetvegi_lefedettseg_pct,
        hetkoznapi_lefedettseg_pct,
        gaz_hetvegi_kulonbseg_arany,
        gaz_5C_kWh
      ) |>
      dplyr::arrange(
        hetvegi_lefedettseg_pct
      ) |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

# 8. A hétvégi hatás nagysága és lefedettsége
cat("\n--- Kapcsolat a hétvégi becsléssel ---\n")

print(
  round(
    cor(
      gaz_lefedettseg_579[, c(
        "gaz_hetvegi_kulonbseg_arany",
        "hetvegi_lefedettseg_pct",
        "hetkoznapi_lefedettseg_pct",
        "gaz_5C_kWh"
      )],
      method = "spearman",
      use = "complete.obs"
    ),
    3
  )
)

# 9. Mentés
saveRDS(
  gaz_lefedettseg_579,
  "gaz_hetvegi_lefedettseg_579.rds"
)


# 580. R-lépés – A hétvégi gázhatás bizonytalansága

set.seed(580)

# 1. A vizsgált 11 háztartás
id_580 <- gaz_lefedettseg_579 |>
  dplyr::filter(A4_klaszter == 4) |>
  dplyr::pull(homeid)

stopifnot(length(id_580) == 11)

# 2. Téli napi adatok, hétvége és heti blokk
adat_580 <- gaz_napi_579 |>
  dplyr::filter(homeid %in% id_580) |>
  dplyr::mutate(
    hetvege = as.integer(hetvege),
    heti_blokk = as.integer(
      datum - as.Date("2017-12-01")
    ) %/% 7L,
    ido = as.integer(
      datum - as.Date("2017-12-01")
    )
  )

# 3. Robusztus regressziós együttható
illeszt_580 <- function(adat, idotrend = FALSE) {
  
  if (
    sum(adat$hetvege == 1) < 4 ||
    sum(adat$hetvege == 0) < 4
  ) {
    return(NA_real_)
  }
  
  formula <- if (idotrend) {
    napi_kWh ~ futesi_foknap + hetvege + ido
  } else {
    napi_kWh ~ futesi_foknap + hetvege
  }
  
  fit <- tryCatch(
    suppressWarnings(
      MASS::rlm(
        formula,
        data = adat,
        maxit = 100
      )
    ),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(NA_real_)
  }
  
  beta <- unname(coef(fit)["hetvege"])
  
  if (length(beta) != 1 || !is.finite(beta)) {
    return(NA_real_)
  }
  
  beta
}

# 4. Háztartásonkénti heti blokk-bootstrap
ellenorzes_580 <- dplyr::bind_rows(
  lapply(id_580, function(id) {
    
    adat <- adat_580 |>
      dplyr::filter(homeid == id)
    
    beta <- illeszt_580(adat)
    
    # Időtrenddel kiegészített érzékenységvizsgálat
    beta_trend <- illeszt_580(
      adat,
      idotrend = TRUE
    )
    
    hetek <- split(
      adat,
      adat$heti_blokk
    )
    
    boot <- replicate(200, {
      
      kivalasztott <- sample(
        seq_along(hetek),
        size = length(hetek),
        replace = TRUE
      )
      
      uj_adat <- dplyr::bind_rows(
        hetek[kivalasztott]
      )
      
      illeszt_580(uj_adat)
    })
    
    ervenyes <- boot[is.finite(boot)]
    
    ci <- if (length(ervenyes) >= 100) {
      unname(quantile(
        ervenyes,
        probs = c(0.025, 0.975)
      ))
    } else {
      c(NA_real_, NA_real_)
    }
    
    data.frame(
      homeid = id,
      napok = nrow(adat),
      hetvegi_napok = sum(adat$hetvege),
      beta_kWh_nap = beta,
      beta_trend_kWh_nap = beta_trend,
      boot_also = ci[1],
      boot_felso = ci[2],
      pozitiv_boot_pct = if (
        length(ervenyes) > 0
      ) {
        100 * mean(ervenyes > 0)
      } else {
        NA_real_
      },
      sikeres_boot = length(ervenyes)
    )
  })
)

# 5. Eredeti százalékos becslések hozzákapcsolása
ellenorzes_580 <- ellenorzes_580 |>
  dplyr::left_join(
    gaz_lefedettseg_579 |>
      dplyr::select(
        homeid,
        gaz_hetvegi_kulonbseg_arany
      ),
    by = "homeid"
  ) |>
  dplyr::arrange(pozitiv_boot_pct)

# 6. Egyedi eredmények
cat("\n--- Hétvégi együtthatók és bizonytalanságuk ---\n")

print(
  as.data.frame(
    ellenorzes_580 |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

# 7. Összesítő
cat("\n--- A 11 háztartás összesítése ---\n")

print(
  ellenorzes_580 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      
      pozitiv_alapbecsles =
        sum(beta_kWh_nap > 0, na.rm = TRUE),
      
      pozitiv_idotrenddel =
        sum(beta_trend_kWh_nap > 0, na.rm = TRUE),
      
      boot_intervallum_teljesen_pozitiv =
        sum(boot_also > 0, na.rm = TRUE),
      
      pozitiv_boot_90pct_felett =
        sum(pozitiv_boot_pct >= 90, na.rm = TRUE),
      
      keves_sikeres_boot =
        sum(sikeres_boot < 180)
    )
)

# 8. Mentés
saveRDS(
  ellenorzes_580,
  "hetvegi_gaz_bootstrap_580.rds"
)




# 581. R-lépés – Szélsőséges háztartások befolyása

# 1. Vizsgált kizárási forgatókönyvek
kihagyasok_581 <- list(
  home213 = "home213",
  home235 = "home235",
  mindketto = c("home213", "home235")
)

vizsgalt_modellek_581 <- c("A", "C1", "C3")

stopifnot(
  all(
    c("home213", "home235") %in%
      rownames(X_lista_570$A)
  )
)

# 2. A klaszterstruktúra érzékenysége
eredmenyek_581 <- dplyr::bind_rows(
  lapply(names(kihagyasok_581), function(forgatokonyv) {
    
    kiesok <- kihagyasok_581[[forgatokonyv]]
    
    dplyr::bind_rows(
      lapply(vizsgalt_modellek_581, function(nev) {
        
        X <- X_lista_570[[nev]][
          !rownames(X_lista_570[[nev]]) %in% kiesok,
          ,
          drop = FALSE
        ]
        
        id <- rownames(X)
        
        ward_uj <- hclust(
          dist(X),
          method = "ward.D2"
        )
        
        dplyr::bind_rows(
          lapply(3:4, function(k) {
            
            eredeti <- cutree(
              modellek_570[[nev]]$ward,
              k = k
            )[id]
            
            uj <- cutree(
              ward_uj,
              k = k
            )[id]
            
            data.frame(
              kihagyas = forgatokonyv,
              modell = nev,
              k = k,
              megmaradt_n = length(id),
              ARI = ARI_562(eredeti, uj),
              uj_meretek = paste(
                as.integer(table(uj)),
                collapse = ", "
              )
            )
          })
        )
      })
    )
  })
)

cat("\n--- Klaszterstruktúra érzékenysége ---\n")

print(
  as.data.frame(
    eredmenyek_581 |>
      dplyr::mutate(
        ARI = round(ARI, 4)
      )
  ),
  row.names = FALSE
)

# 3. Az A4 eredeti hidegebb csoportja
eredeti_A4_581 <- cutree(
  modellek_570$A$ward,
  k = 4
)

hideg_id_581 <- names(eredeti_A4_581)[
  eredeti_A4_581 == 4
]

# 4. Fennmarad-e a hidegebb csoport?
hideg_stabilitas_581 <- dplyr::bind_rows(
  lapply(names(kihagyasok_581), function(forgatokonyv) {
    
    kiesok <- kihagyasok_581[[forgatokonyv]]
    
    X <- X_lista_570$A[
      !rownames(X_lista_570$A) %in% kiesok,
      ,
      drop = FALSE
    ]
    
    ward_uj <- hclust(
      dist(X),
      method = "ward.D2"
    )
    
    uj <- cutree(ward_uj, k = 4)
    
    eredeti_megmaradt <- intersect(
      hideg_id_581,
      rownames(X)
    )
    
    uj_csoportok <- split(names(uj), uj)
    
    atfedesek <- vapply(
      uj_csoportok,
      function(tagok) {
        
        kozos <- length(
          intersect(eredeti_megmaradt, tagok)
        )
        
        kozos / length(
          union(eredeti_megmaradt, tagok)
        )
      },
      numeric(1)
    )
    
    legjobb <- names(which.max(atfedesek))
    
    data.frame(
      kihagyas = forgatokonyv,
      eredeti_hideg_megmaradt =
        length(eredeti_megmaradt),
      legjobb_uj_klaszter = legjobb,
      uj_klaszter_n =
        length(uj_csoportok[[legjobb]]),
      kozos_haztartasok =
        length(intersect(
          eredeti_megmaradt,
          uj_csoportok[[legjobb]]
        )),
      legjobb_jaccard = max(atfedesek)
    )
  })
)

cat("\n--- A4 hidegebb klaszterének fennmaradása ---\n")

print(
  as.data.frame(
    hideg_stabilitas_581 |>
      dplyr::mutate(
        legjobb_jaccard =
          round(legjobb_jaccard, 4)
      )
  ),
  row.names = FALSE
)

# 5. Mentés
saveRDS(
  list(
    osszehasonlitas = eredmenyek_581,
    hideg_stabilitas = hideg_stabilitas_581
  ),
  "szelsoseges_gaz_hatas_581.rds"
)



# 582. R-lépés – Klaszterbesorolások rögzítése

# 1. A közös 145 háztartás azonosítói
id_582 <- kozos_adat_570$homeid

stopifnot(
  length(id_582) == 145,
  !anyDuplicated(id_582)
)

# 2. Kiválasztott klaszterbesorolások
klaszterek_582 <- data.frame(
  homeid = id_582,
  
  A3 = as.integer(
    cutree(modellek_570$A$ward, k = 3)[id_582]
  ),
  
  A4 = as.integer(
    cutree(modellek_570$A$ward, k = 4)[id_582]
  ),
  
  C3 = as.integer(
    cutree(modellek_570$C3$ward, k = 3)[id_582]
  ),
  
  C1_4 = as.integer(
    cutree(modellek_570$C1$ward, k = 4)[id_582]
  )
)

stopifnot(
  nrow(klaszterek_582) == 145,
  !anyNA(klaszterek_582)
)

# 3. Klaszterméretek ellenőrzése
cat("\n--- Rögzített klaszterméretek ---\n")

for (nev in c("A3", "A4", "C3", "C1_4")) {
  cat("\n", nev, "\n", sep = "")
  print(table(klaszterek_582[[nev]]))
}

# 4. Mely A4 klaszterek olvadnak össze A3 esetén?
cat("\n--- A3 és A4 keresztbesorolása ---\n")

print(
  table(
    A3 = klaszterek_582$A3,
    A4 = klaszterek_582$A4
  )
)

# 5. A és C modell közötti átjárás
cat("\n--- A4 és C3 keresztbesorolása ---\n")

print(
  table(
    A4 = klaszterek_582$A4,
    C3 = klaszterek_582$C3
  )
)

# 6. Survey-adatkészlet szerkezete
cat("\n--- Survey-adatok mérete ---\n")
print(dim(home_data))

cat("\n--- Survey-változók nevei ---\n")
print(names(home_data))

cat("\n--- Lehetséges háztartás-azonosítók ---\n")

azonosito_jeloltek_582 <- grep(
  "home|house|hh|(^id$)|(_id$)",
  names(home_data),
  ignore.case = TRUE,
  value = TRUE
)

print(azonosito_jeloltek_582)

# 7. Azonosítójelöltek típusa és néhány értéke
if (length(azonosito_jeloltek_582) > 0) {
  
  for (nev in azonosito_jeloltek_582) {
    
    cat("\nOszlop:", nev, "\n")
    cat("Típus:", class(home_data[[nev]])[1], "\n")
    cat(
      "Egyedi értékek száma:",
      dplyr::n_distinct(home_data[[nev]]),
      "\n"
    )
    
    print(head(home_data[[nev]], 8))
  }
}

# 8. Klaszterbesorolások mentése
saveRDS(
  klaszterek_582,
  "klaszterbesorolasok_582.rds"
)

write.csv(
  klaszterek_582,
  "klaszterbesorolasok_582.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 583. R-lépés – Survey-adatok kapcsolása

# 1. Közös, numerikus háztartás-azonosító
klaszterek_id_583 <- klaszterek_582 |>
  dplyr::mutate(
    survey_id = as.integer(sub("^home", "", homeid))
  )

survey_id_583 <- home_data |>
  dplyr::rename(survey_id = homeid) |>
  dplyr::mutate(survey_talalat = TRUE)

stopifnot(
  !anyNA(klaszterek_id_583$survey_id),
  !anyDuplicated(klaszterek_id_583$survey_id),
  !anyDuplicated(survey_id_583$survey_id)
)

# 2. Összekapcsolás
survey_klaszter_583 <- klaszterek_id_583 |>
  dplyr::left_join(
    survey_id_583,
    by = "survey_id"
  ) |>
  dplyr::mutate(
    survey_talalat = dplyr::coalesce(
      survey_talalat, FALSE
    )
  )

# 3. Kapcsolás ellenőrzése
cat("\n--- Összekapcsolás eredménye ---\n")

print(
  survey_klaszter_583 |>
    dplyr::summarise(
      klaszter_haztartasok = dplyr::n(),
      sikeres_kapcsolas = sum(survey_talalat),
      sikertelen_kapcsolas = sum(!survey_talalat),
      egyedi_azonositok =
        dplyr::n_distinct(homeid)
    )
)

cat("\n--- Nem párosított háztartások ---\n")

print(
  survey_klaszter_583 |>
    dplyr::filter(!survey_talalat) |>
    dplyr::select(homeid, survey_id)
)

stopifnot(
  nrow(survey_klaszter_583) == 145,
  all(survey_klaszter_583$survey_talalat)
)

# 4. Survey-változók adattípusa és hiányzása
hianyzik_583 <- function(x) {
  if (is.character(x)) {
    is.na(x) | trimws(x) == ""
  } else {
    is.na(x)
  }
}

survey_valtozok_583 <- setdiff(
  names(home_data),
  "homeid"
)

survey_minoseg_583 <- dplyr::bind_rows(
  lapply(survey_valtozok_583, function(nev) {
    
    x <- survey_klaszter_583[[nev]]
    hiany <- hianyzik_583(x)
    
    data.frame(
      valtozo = nev,
      tipus = class(x)[1],
      hianyzo_db = sum(hiany),
      hianyzo_pct = round(100 * mean(hiany), 1),
      egyedi_ertekek =
        dplyr::n_distinct(x[!hiany])
    )
  })
)

cat("\n--- Survey-változók adatminősége ---\n")

print(
  as.data.frame(
    survey_minoseg_583 |>
      dplyr::arrange(
        dplyr::desc(hianyzo_pct),
        valtozo
      )
  ),
  row.names = FALSE
)

# 5. Kulcsváltozók értékkészlete
kulcs_valtozok_583 <- c(
  "income_band",
  "equivalised_income",
  "residents",
  "hometype",
  "build_era",
  "occupancy",
  "study_class",
  "urban_rural_name"
)

for (nev in kulcs_valtozok_583) {
  
  cat("\n---", nev, "---\n")
  x <- survey_klaszter_583[[nev]]
  
  cat("Adattípus:", class(x)[1], "\n")
  
  if (is.numeric(x)) {
    print(summary(x))
  } else {
    print(
      sort(
        table(
          x,
          useNA = "ifany"
        ),
        decreasing = TRUE
      )
    )
  }
}

# 6. Jövedelmi adatok elérhetősége
#    a kiválasztott klaszterekben
cat("\n--- Jövedelmi adatok az A4 klaszterekben ---\n")

print(
  survey_klaszter_583 |>
    dplyr::group_by(A4) |>
    dplyr::summarise(
      n = dplyr::n(),
      income_band_megvan =
        sum(!hianyzik_583(income_band)),
      equivalised_income_megvan =
        sum(!hianyzik_583(equivalised_income)),
      residents_megvan =
        sum(!hianyzik_583(residents)),
      .groups = "drop"
    )
)

cat("\n--- Jövedelmi adatok a C3 klaszterekben ---\n")

print(
  survey_klaszter_583 |>
    dplyr::group_by(C3) |>
    dplyr::summarise(
      n = dplyr::n(),
      income_band_megvan =
        sum(!hianyzik_583(income_band)),
      equivalised_income_megvan =
        sum(!hianyzik_583(equivalised_income)),
      residents_megvan =
        sum(!hianyzik_583(residents)),
      .groups = "drop"
    )
)

# 7. Ellenőrzött adatok mentése
saveRDS(
  survey_klaszter_583,
  "survey_klaszter_583.rds"
)

saveRDS(
  survey_minoseg_583,
  "survey_valtozok_minosege_583.rds"
)




# 584. R-lépés – Társadalmi-lakhatási profilok

# 1. Hiánykódok tisztítása és épületkor-csoportok
survey_profil_584 <- survey_klaszter_583 |>
  dplyr::mutate(
    income_band = dplyr::na_if(
      income_band, "Missing"
    ),
    equivalised_income = dplyr::na_if(
      equivalised_income, "missing"
    ),
    occupancy = dplyr::na_if(
      occupancy, "missing"
    ),
    
    epitesi_korszak = dplyr::case_when(
      build_era %in% c(
        "Before 1850", "1850-1899", "1900-1918"
      ) ~ "1919 előtt",
      
      build_era %in% c(
        "1919-1930", "1931-1944", "1945-1964"
      ) ~ "1919-1964",
      
      build_era %in% c(
        "1965-1980", "1981-1990"
      ) ~ "1965-1990",
      
      build_era %in% c(
        "1991-1995", "1996-2001", "2002 or later"
      ) ~ "1991 után",
      
      TRUE ~ NA_character_
    )
  )

# 2. Ellenőrzés: az építési korszakok
#    mindegyikét sikerült-e besorolni
cat("\n--- Tisztított változók ellenőrzése ---\n")

print(
  survey_profil_584 |>
    dplyr::summarise(
      n = dplyr::n(),
      income_hiany = sum(is.na(income_band)),
      eq_income_hiany =
        sum(is.na(equivalised_income)),
      occupancy_hiany = sum(is.na(occupancy)),
      epitesi_korszak_hiany =
        sum(is.na(epitesi_korszak)),
      nulla_lakos = sum(residents == 0, na.rm = TRUE)
    )
)

stopifnot(
  nrow(survey_profil_584) == 145,
  !anyNA(survey_profil_584$epitesi_korszak)
)

# 3. Klaszterprofil-készítő függvény
profil_keszit_584 <- function(adat, modell) {
  
  adat |>
    dplyr::group_by(
      klaszter = .data[[modell]]
    ) |>
    dplyr::summarise(
      n = dplyr::n(),
      
      lakos_atlag = mean(residents, na.rm = TRUE),
      lakos_median = median(residents, na.rm = TRUE),
      nulla_lakos = sum(residents == 0, na.rm = TRUE),
      
      eq_jov_ervenyes =
        sum(!is.na(equivalised_income)),
      
      median_alatti_db = sum(
        equivalised_income == "below_median",
        na.rm = TRUE
      ),
      
      income_hiany = sum(is.na(income_band)),
      
      lakas_pct = 100 * mean(
        hometype == "flat", na.rm = TRUE
      ),
      
      regi_epulet_pct = 100 * mean(
        epitesi_korszak == "1919 előtt",
        na.rm = TRUE
      ),
      
      egyeduli_occupancy_pct = 100 * mean(
        occupancy == "single",
        na.rm = TRUE
      ),
      
      enhanced_db = sum(study_class == "enhanced"),
      treatment_db = sum(study_class == "treatment"),
      control_db = sum(study_class == "control"),
      
      .groups = "drop"
    ) |>
    dplyr::mutate(
      modell = modell,
      
      median_alatti_pct = dplyr::if_else(
        eq_jov_ervenyes > 0,
        100 * median_alatti_db / eq_jov_ervenyes,
        NA_real_
      )
    ) |>
    dplyr::select(
      modell, klaszter, n,
      lakos_atlag, lakos_median, nulla_lakos,
      eq_jov_ervenyes, median_alatti_db,
      median_alatti_pct, income_hiany,
      lakas_pct, regi_epulet_pct,
      egyeduli_occupancy_pct,
      enhanced_db, treatment_db, control_db
    )
}

# 4. A4 és C3 társadalmi-lakhatási profilok
profilok_584 <- dplyr::bind_rows(
  profil_keszit_584(survey_profil_584, "A4"),
  profil_keszit_584(survey_profil_584, "C3")
)

cat("\n--- TÁRSADALMI-LAKHATÁSI PROFILOK ---\n")

print(
  as.data.frame(
    profilok_584 |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

# 5. Ekvivalens jövedelmi helyzet:
#    pontos gyakoriságok
for (modell in c("A4", "C3")) {
  
  cat(
    "\n--- Ekvivalens jövedelem:",
    modell, "---\n"
  )
  
  print(
    table(
      klaszter = survey_profil_584[[modell]],
      jovedelem = survey_profil_584$equivalised_income,
      useNA = "ifany"
    )
  )
}

# 6. Építési korszak: pontos gyakoriságok
for (modell in c("A4", "C3")) {
  
  cat(
    "\n--- Építési korszak:",
    modell, "---\n"
  )
  
  print(
    table(
      klaszter = survey_profil_584[[modell]],
      korszak = survey_profil_584$epitesi_korszak
    )
  )
}

# 7. A háztartáslétszám nulla értékeinek
#    egyedi ellenőrzése
cat("\n--- Nulla lakost tartalmazó háztartások ---\n")

print(
  survey_profil_584 |>
    dplyr::filter(residents == 0) |>
    dplyr::select(
      homeid, A4, C3,
      residents, occupancy,
      occupied_days, occupied_nights,
      hometype, equivalised_income
    )
)

# 8. Mentés
saveRDS(
  list(
    tisztitott_adat = survey_profil_584,
    profilok = profilok_584
  ),
  "tarsadalmi_lakhatasi_profilok_584.rds"
)

# 585. R-lépés – Téli adatlefedettség klaszterenként

# 1. A vizsgált hónapok
honapok_585 <- c(
  "2017-12",
  "2018-01",
  "2018-02"
)

# 2. Beltéri hőmérséklet havi lefedettsége
hom_havi_585 <- winter_temperature_hourly |>
  dplyr::filter(
    homeid %in% kozos_adat_570$homeid
  ) |>
  dplyr::mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  dplyr::filter(
    honap %in% honapok_585
  ) |>
  dplyr::distinct(
    homeid, honap, datetime
  ) |>
  dplyr::count(
    homeid, honap,
    name = "meresi_orak"
  ) |>
  dplyr::mutate(
    elvart_orak = dplyr::case_when(
      honap == "2017-12" ~ 744,
      honap == "2018-01" ~ 744,
      honap == "2018-02" ~ 672
    ),
    lefedettseg_pct =
      100 * meresi_orak / elvart_orak
  )

# 3. Háztartásonkénti beltéri lefedettség
hom_lefedettseg_585 <- hom_havi_585 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    hom_honapok = dplyr::n(),
    hom_min_havi_pct =
      min(lefedettseg_pct),
    hom_atlag_havi_pct =
      mean(lefedettseg_pct),
    .groups = "drop"
  )

# 4. Gáz- és hőmérsékleti lefedettség egyesítése
minoseg_585 <- kozos_adat_570 |>
  dplyr::select(homeid) |>
  dplyr::left_join(
    gaz_lefedettseg_579 |>
      dplyr::select(
        homeid,
        osszes_nap,
        hetvegi_lefedettseg_pct
      ),
    by = "homeid"
  ) |>
  dplyr::left_join(
    hom_lefedettseg_585,
    by = "homeid"
  )

# 5. Alapellenőrzés
cat("\n--- Teljes minta adatminősége ---\n")

print(
  minoseg_585 |>
    dplyr::summarise(
      haztartasok = dplyr::n(),
      hianyzo_gaz = sum(is.na(osszes_nap)),
      hianyzo_hom = sum(is.na(hom_honapok)),
      mindharom_honap =
        sum(hom_honapok == 3, na.rm = TRUE),
      gaz_60_nap_alatt =
        sum(osszes_nap < 60, na.rm = TRUE),
      hom_havi_70_alatt =
        sum(hom_min_havi_pct < 70, na.rm = TRUE)
    )
)

stopifnot(
  nrow(minoseg_585) == 145,
  !anyNA(minoseg_585),
  all(minoseg_585$hom_honapok == 3)
)

# 6. A és C modellek: 2, 3 és 4 klaszter
besorolasok_585 <- dplyr::bind_rows(
  lapply(c("A", "C1", "C2", "C3"), function(nev) {
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        besorolas <- cutree(
          modellek_570[[nev]]$ward,
          k = k
        )
        
        data.frame(
          homeid = names(besorolas),
          modell = nev,
          k = k,
          klaszter = as.integer(besorolas)
        )
      })
    )
  })
)

# 7. Klaszterenkénti adatminőség
minoseg_klaszterek_585 <- besorolasok_585 |>
  dplyr::left_join(
    minoseg_585,
    by = "homeid"
  ) |>
  dplyr::group_by(
    modell, k, klaszter
  ) |>
  dplyr::summarise(
    n = dplyr::n(),
    
    median_gaz_nap =
      median(osszes_nap),
    
    gaz_60_alatt =
      sum(osszes_nap < 60),
    
    median_hom_min_havi_pct =
      median(hom_min_havi_pct),
    
    hom_havi_70_alatt =
      sum(hom_min_havi_pct < 70),
    
    .groups = "drop"
  )

cat("\n--- Klaszterenkénti adatminőség ---\n")

print(
  as.data.frame(
    minoseg_klaszterek_585 |>
      dplyr::mutate(
        median_hom_min_havi_pct =
          round(median_hom_min_havi_pct, 1)
      )
  ),
  row.names = FALSE
)

# 8. A leggyengébben lefedett háztartások
cat("\n--- Leggyengébb lefedettségű háztartások ---\n")

print(
  as.data.frame(
    minoseg_585 |>
      dplyr::left_join(
        klaszterek_582 |>
          dplyr::select(
            homeid, A3, A4, C3
          ),
        by = "homeid"
      ) |>
      dplyr::arrange(
        hom_min_havi_pct,
        osszes_nap
      ) |>
      dplyr::slice_head(n = 15) |>
      dplyr::mutate(
        dplyr::across(
          c(
            hom_min_havi_pct,
            hom_atlag_havi_pct,
            hetvegi_lefedettseg_pct
          ),
          ~ round(.x, 1)
        )
      )
  ),
  row.names = FALSE
)

# 9. Mentés
saveRDS(
  list(
    haztartasi_minoseg = minoseg_585,
    klaszterenkenti_minoseg = minoseg_klaszterek_585
  ),
  "teli_klaszter_adatminoseg_585.rds"
)






# 586. R-lépés – Sziluett + WSS + klaszterméretek

modellek_586 <- c("A", "C1", "C2", "C3")

# 1. Klaszteren belüli négyzetösszeg
WSS_586 <- function(X, besorolas) {
  
  csoportok <- split(
    seq_len(nrow(X)),
    besorolas
  )
  
  sum(vapply(csoportok, function(idx) {
    
    Xi <- X[idx, , drop = FALSE]
    
    kozep <- colMeans(Xi)
    
    sum(
      sweep(Xi, 2, kozep, "-")^2
    )
    
  }, numeric(1)))
}

# 2. Modell- és klaszterszám szerinti mutatók
eredmenyek_586 <- dplyr::bind_rows(
  lapply(modellek_586, function(nev) {
    
    X <- as.matrix(X_lista_570[[nev]])
    modell <- modellek_570[[nev]]
    
    TSS <- sum(
      scale(X, center = TRUE, scale = FALSE)^2
    )
    
    dplyr::bind_rows(
      lapply(1:6, function(k) {
        
        besorolas <- cutree(
          modell$ward,
          k = k
        )
        
        meretek <- as.integer(
          table(besorolas)
        )
        
        wss <- WSS_586(X, besorolas)
        
        if (k >= 2) {
          
          sil <- cluster::silhouette(
            besorolas,
            modell$tav
          )
          
          sil_ertekek <- sil[, "sil_width"]
          
          atlag_sil <- mean(sil_ertekek)
          negativ_pct <- 100 * mean(
            sil_ertekek < 0
          )
          
          klaszter_sil <- tapply(
            sil_ertekek,
            sil[, "cluster"],
            mean
          )
          
          leggyengebb <- min(klaszter_sil)
          
        } else {
          
          atlag_sil <- NA_real_
          negativ_pct <- NA_real_
          leggyengebb <- NA_real_
          
        }
        
        data.frame(
          modell = nev,
          k = k,
          WSS = wss,
          magyarazott_pct =
            100 * (1 - wss / TSS),
          atlag_sziluett = atlag_sil,
          negativ_pct = negativ_pct,
          leggyengebb_klaszter_sil = leggyengebb,
          min_klaszter_n = min(meretek),
          max_klaszter_n = max(meretek),
          meretek = paste(
            meretek,
            collapse = ", "
          )
        )
      })
    )
  })
)

# 3. WSS javulása az előző klaszterszámhoz képest
eredmenyek_586 <- eredmenyek_586 |>
  dplyr::group_by(modell) |>
  dplyr::arrange(k, .by_group = TRUE) |>
  dplyr::mutate(
    WSS_csokkenes_pct =
      100 * (dplyr::lag(WSS) - WSS) /
      dplyr::lag(WSS)
  ) |>
  dplyr::ungroup()

# 4. Elsődleges összehasonlítás: k = 2, 3, 4
cat("\n--- A ÉS C MODELLEK: 2–3–4 KLASZTER ---\n")

print(
  as.data.frame(
    eredmenyek_586 |>
      dplyr::filter(k %in% 2:4) |>
      dplyr::select(
        modell, k,
        atlag_sziluett,
        negativ_pct,
        leggyengebb_klaszter_sil,
        magyarazott_pct,
        WSS_csokkenes_pct,
        min_klaszter_n,
        meretek
      ) |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 5. A WSS alakulása: 1–6 klaszter
cat("\n--- WSS ÉS MAGYARÁZOTT VARIANCIA ---\n")

print(
  as.data.frame(
    eredmenyek_586 |>
      dplyr::select(
        modell, k, WSS,
        magyarazott_pct,
        WSS_csokkenes_pct
      ) |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 6. Könyökpontdiagramok
op <- par(mfrow = c(2, 2))

for (nev in modellek_586) {
  
  d <- eredmenyek_586[
    eredmenyek_586$modell == nev,
  ]
  
  plot(
    d$k,
    d$WSS,
    type = "b",
    pch = 19,
    xlab = "Klaszterek száma",
    ylab = "Klaszteren belüli négyzetösszeg",
    main = paste("Modell:", nev),
    xaxt = "n"
  )
  
  axis(1, at = 1:6)
  
  abline(
    v = c(2, 3, 4),
    lty = 3,
    col = "grey70"
  )
}

par(op)

# 7. Mentés
saveRDS(
  eredmenyek_586,
  "klaszter_silhouette_WSS_586.rds"
)



# 587. R-lépés – Klaszterszerkezet végső ellenőrzése

modellek_587 <- c("A", "C1", "C2", "C3")

# 1. Klaszterenkénti sziluettmutatók
sziluett_klaszter_587 <- dplyr::bind_rows(
  lapply(modellek_587, function(nev) {
    
    dplyr::bind_rows(
      lapply(2:4, function(k) {
        
        modell <- modellek_570[[nev]]
        
        besorolas <- cutree(
          modell$ward,
          k = k
        )
        
        sil <- cluster::silhouette(
          besorolas,
          modell$tav
        )
        
        adat <- data.frame(
          klaszter = as.integer(sil[, "cluster"]),
          sziluett = as.numeric(sil[, "sil_width"])
        )
        
        adat |>
          dplyr::group_by(klaszter) |>
          dplyr::summarise(
            n = dplyr::n(),
            atlag_sziluett = mean(sziluett),
            median_sziluett = median(sziluett),
            negativ_db = sum(sziluett < 0),
            negativ_pct = 100 * mean(sziluett < 0),
            gyenge_025_pct = 100 * mean(sziluett < 0.25),
            .groups = "drop"
          ) |>
          dplyr::mutate(
            modell = nev,
            k = k
          ) |>
          dplyr::select(
            modell, k, klaszter,
            dplyr::everything()
          )
      })
    )
  })
)

cat("\n--- KLASZTERENKÉNTI SZILUETTEK ---\n")

print(
  as.data.frame(
    sziluett_klaszter_587 |>
      dplyr::mutate(
        dplyr::across(
          c(
            atlag_sziluett,
            median_sziluett,
            negativ_pct,
            gyenge_025_pct
          ),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 2. Klaszterek szétválása:
#    2 -> 3 és 3 -> 4 klaszter

atmenetek_587 <- list()

for (nev in modellek_587) {
  
  ward <- modellek_570[[nev]]$ward
  
  for (k in 2:3) {
    
    regi <- cutree(ward, k = k)
    uj <- cutree(ward, k = k + 1)
    
    kulcs <- paste0(nev, "_", k, "_", k + 1)
    
    atmenetek_587[[kulcs]] <- table(
      korabbi = regi,
      uj = uj
    )
    
    cat(
      "\n---", nev, ":",
      k, "->", k + 1,
      "klaszter ---\n"
    )
    
    print(atmenetek_587[[kulcs]])
  }
}

# 3. A leggyengébben elkülönülő klaszterek

cat("\n--- LEGALACSONYABB SZILUETTŰ CSOPORTOK ---\n")

print(
  as.data.frame(
    sziluett_klaszter_587 |>
      dplyr::arrange(atlag_sziluett) |>
      dplyr::slice_head(n = 12) |>
      dplyr::mutate(
        dplyr::across(
          c(
            atlag_sziluett,
            median_sziluett,
            negativ_pct,
            gyenge_025_pct
          ),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 4. Mentés

saveRDS(
  list(
    sziluettek = sziluett_klaszter_587,
    atmenetek = atmenetek_587
  ),
  "klaszter_szerkezet_587.rds"
)





# 588. R-lépés – Végleges klaszterprofilok

# 1. A vizsgált változók
valtozok_588 <- c(
  villany_valtozok_555,
  gaz_valtozok_559,
  "belteri_hom_C",
  "belteri_para_pct"
)

stopifnot(
  length(valtozok_588) == 11,
  !anyDuplicated(valtozok_588),
  all(valtozok_588 %in% names(kozos_adat_570))
)

# 2. Végleges besorolások
adat_588 <- kozos_adat_570 |>
  dplyr::select(
    homeid,
    dplyr::all_of(valtozok_588)
  ) |>
  dplyr::left_join(
    klaszterek_582 |>
      dplyr::select(homeid, A4, C3),
    by = "homeid"
  ) |>
  dplyr::mutate(
    A2 = as.integer(
      cutree(
        modellek_570$A$ward,
        k = 2
      )[homeid]
    )
  )

stopifnot(
  nrow(adat_588) == 145,
  !anyDuplicated(adat_588$homeid),
  !anyNA(adat_588)
)

# 3. Klaszterprofilok eredeti mértékegységben
profil_keszit_588 <- function(modell) {
  
  adat_588 |>
    dplyr::group_by(
      klaszter = .data[[modell]]
    ) |>
    dplyr::summarise(
      n = dplyr::n(),
      dplyr::across(
        dplyr::all_of(valtozok_588),
        ~ mean(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      modell = modell,
      .before = 1
    )
}

profilok_588 <- dplyr::bind_rows(
  profil_keszit_588("A2"),
  profil_keszit_588("A4"),
  profil_keszit_588("C3")
)

# 4. Fogyasztási eredmények
cat("\n--- VILLAMOSENERGIA-PROFILOK ---\n")

print(
  as.data.frame(
    profilok_588 |>
      dplyr::select(
        modell, klaszter, n,
        dplyr::all_of(villany_valtozok_555)
      ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(villany_valtozok_555),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

cat("\n--- GÁZ- ÉS BELTÉRI PROFILOK ---\n")

print(
  as.data.frame(
    profilok_588 |>
      dplyr::select(
        modell, klaszter, n,
        dplyr::all_of(gaz_valtozok_559),
        belteri_hom_C,
        belteri_para_pct
      ) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(
            c(
              gaz_valtozok_559,
              "belteri_hom_C",
              "belteri_para_pct"
            )
          ),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

# 5. Standardizált változók
#    Mindhárom felosztásnál ugyanazt
#    a közös mintabeli standardizálást használjuk
Z_588 <- as.data.frame(
  scale(
    as.matrix(
      adat_588[, valtozok_588]
    )
  )
)

Z_588$homeid <- adat_588$homeid

standard_adat_588 <- adat_588 |>
  dplyr::select(homeid, A2, A4, C3) |>
  dplyr::left_join(
    Z_588,
    by = "homeid"
  )

# 6. Standardizált klaszterátlagok
standard_profil_588 <- dplyr::bind_rows(
  lapply(c("A4", "C3"), function(modell) {
    
    standard_adat_588 |>
      dplyr::group_by(
        klaszter = .data[[modell]]
      ) |>
      dplyr::summarise(
        dplyr::across(
          dplyr::all_of(valtozok_588),
          mean
        ),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        modell = modell,
        .before = 1
      )
  })
)

# 7. Hőtérkép előkészítése
abra_adat_588 <- standard_profil_588 |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(valtozok_588),
    names_to = "valtozo",
    values_to = "standard_atlag"
  ) |>
  dplyr::mutate(
    valtozo = factor(
      valtozo,
      levels = rev(valtozok_588)
    ),
    klaszter = factor(klaszter)
  )

# 8. A4 hőtérkép
abra_A4_588 <- ggplot2::ggplot(
  dplyr::filter(
    abra_adat_588,
    modell == "A4"
  ),
  ggplot2::aes(
    x = klaszter,
    y = valtozo,
    fill = standard_atlag
  )
) +
  ggplot2::geom_tile(
    color = "white"
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = sprintf(
        "%.2f",
        standard_atlag
      )
    ),
    size = 3
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#3478A5",
    mid = "white",
    high = "#C65B4B",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "A modell – 4 klaszter",
    subtitle = "Standardizált klaszterátlagok",
    x = "Klaszter",
    y = NULL,
    fill = "Standardizált átlag"
  ) +
  ggplot2::theme_minimal()

# 9. C3 hőtérkép
abra_C3_588 <- ggplot2::ggplot(
  dplyr::filter(
    abra_adat_588,
    modell == "C3"
  ),
  ggplot2::aes(
    x = klaszter,
    y = valtozo,
    fill = standard_atlag
  )
) +
  ggplot2::geom_tile(
    color = "white"
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = sprintf(
        "%.2f",
        standard_atlag
      )
    ),
    size = 3
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#3478A5",
    mid = "white",
    high = "#C65B4B",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "C3 modell – 3 klaszter",
    subtitle = "Standardizált klaszterátlagok",
    x = "Klaszter",
    y = NULL,
    fill = "Standardizált átlag"
  ) +
  ggplot2::theme_minimal()

# 10. Ábrák megjelenítése
print(abra_A4_588)
print(abra_C3_588)

# 11. Mentés
write.csv(
  profilok_588,
  "vegleges_klaszterprofilok_588.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

ggplot2::ggsave(
  "A4_klaszterprofil_588.png",
  plot = abra_A4_588,
  width = 9,
  height = 6,
  dpi = 300
)

ggplot2::ggsave(
  "C3_klaszterprofil_588.png",
  plot = abra_C3_588,
  width = 9,
  height = 6,
  dpi = 300
)

saveRDS(
  list(
    adatok = adat_588,
    profilok = profilok_588,
    standard_profilok = standard_profil_588
  ),
  "vegleges_klaszterprofilok_588.rds"
)



# 589. R-lépés – A szegénységi PCA előkészítése

# 1. Survey-adatkészletek ellenőrzése
survey_objektumok_589 <- c(
  "survey_responses",
  "survey_responses_numeric",
  "survey_question_wordings",
  "survey_questions"
)

cat("\n--- Elérhető survey-objektumok ---\n")

print(
  data.frame(
    objektum = survey_objektumok_589,
    letezik = vapply(
      survey_objektumok_589,
      exists,
      logical(1),
      envir = .GlobalEnv
    )
  ),
  row.names = FALSE
)

# 2. A numerikus survey-adatokat részesítjük előnyben
forras_nev_589 <- if (
  exists("survey_responses_numeric")
) {
  "survey_responses_numeric"
} else {
  "survey_responses"
}

stopifnot(exists(forras_nev_589))

survey_589 <- get(forras_nev_589)

cat("\nFelhasznált survey-forrás:", forras_nev_589, "\n")
print(dim(survey_589))

stopifnot("homeid" %in% names(survey_589))

# 3. Anyagi és hőkomfortkérdések keresése
kereso_589 <- paste(
  c(
    "afford", "financ", "income",
    "bill", "money", "cost",
    "poverty", "depriv", "arrear",
    "heat", "warm", "cold",
    "comfort", "clothes", "damp",
    "pay", "fuel", "hardship"
  ),
  collapse = "|"
)

jeloltek_589 <- grep(
  kereso_589,
  names(survey_589),
  ignore.case = TRUE,
  value = TRUE
)

cat("\n--- Lehetséges kérdőíves változók ---\n")
print(jeloltek_589)

# 4. Korábban azonosított releváns kérdések
alap_nevek_589 <- c(
  "affordable_energy_4b",
  "finances_energy_1d",
  "comfortable_temp_1e",
  "extra_clothes_need_2g",
  "damp_probs_1d"
)

cel_valtozok_589 <- names(survey_589)[
  vapply(
    names(survey_589),
    function(nev) {
      any(
        vapply(
          alap_nevek_589,
          function(alap) {
            nev == alap ||
              startsWith(nev, paste0(alap, "_"))
          },
          logical(1)
        )
      )
    },
    logical(1)
  )
]

cat("\n--- Kiemelt kérdések elérhető változatai ---\n")
print(cel_valtozok_589)

# 5. A 145 bevont háztartás megjelölése
azonosito_589 <- function(x) {
  sub("^home", "", trimws(as.character(x)))
}

bevont_id_589 <- azonosito_589(
  klaszterek_582$homeid
)

survey_589$vizsgalati_id_589 <- azonosito_589(
  survey_589$homeid
)

survey_589$bevont_589 <-
  survey_589$vizsgalati_id_589 %in% bevont_id_589

cat("\n--- A survey lefedettsége ---\n")

print(
  survey_589 |>
    dplyr::summarise(
      szemelyrekordok = dplyr::n(),
      osszes_haztartas =
        dplyr::n_distinct(vizsgalati_id_589),
      bevont_szemelyrekord =
        sum(bevont_589),
      bevont_haztartas =
        dplyr::n_distinct(
          vizsgalati_id_589[bevont_589]
        )
    )
)

# 6. Válaszok és háztartási lefedettség
ervenyes_589 <- function(x) {
  z <- tolower(trimws(as.character(x)))
  
  !is.na(x) &
    !(z %in% c(
      "", "na", "nan", "missing",
      "not answered", "not applicable"
    ))
}

lefedettseg_589 <- dplyr::bind_rows(
  lapply(cel_valtozok_589, function(nev) {
    
    x <- survey_589[[nev]]
    jo <- ervenyes_589(x)
    
    data.frame(
      valtozo = nev,
      tipus = class(x)[1],
      ervenyes_valasz = sum(jo),
      osszes_haztartas =
        dplyr::n_distinct(
          survey_589$vizsgalati_id_589[jo]
        ),
      bevont_haztartas =
        dplyr::n_distinct(
          survey_589$vizsgalati_id_589[
            jo & survey_589$bevont_589
          ]
        )
    )
  })
)

cat("\n--- Kiemelt változók lefedettsége ---\n")

print(
  as.data.frame(lefedettseg_589),
  row.names = FALSE
)

# 7. Válaszkategóriák ellenőrzése
for (nev in cel_valtozok_589) {
  
  cat("\n---", nev, "---\n")
  
  print(
    table(
      survey_589[[nev]],
      useNA = "ifany"
    )
  )
}

# 8. Kérdésszövegek ellenőrzése
kerdes_obj_589 <- if (
  exists("survey_question_wordings")
) {
  "survey_question_wordings"
} else if (exists("survey_questions")) {
  "survey_questions"
} else {
  NA_character_
}

if (!is.na(kerdes_obj_589)) {
  
  kerdesek_589 <- get(kerdes_obj_589)
  
  talalat_589 <- apply(
    as.data.frame(kerdesek_589),
    1,
    function(sor) {
      any(
        vapply(
          alap_nevek_589,
          function(alap) {
            grepl(
              alap,
              paste(sor, collapse = " "),
              fixed = TRUE
            )
          },
          logical(1)
        )
      )
    }
  )
  
  cat("\n--- Kérdésszövegek és metaadatok ---\n")
  
  print(
    as.data.frame(
      kerdesek_589[talalat_589, , drop = FALSE]
    ),
    row.names = FALSE
  )
}

# 9. Jövedelmi helyzet a 145 háztartásban
cat("\n--- Ekvivalens jövedelmi besorolás ---\n")

print(
  table(
    survey_klaszter_583$equivalised_income,
    useNA = "ifany"
  )
)

# 10. Ellenőrzés eredményeinek mentése
saveRDS(
  list(
    forras = forras_nev_589,
    jeloltek = jeloltek_589,
    cel_valtozok = cel_valtozok_589,
    lefedettseg = lefedettseg_589
  ),
  "anyagi_PCA_elokeszites_589.rds"
)




# 590. R-lépés – Anyagi és energiaszegénységi
# kérdések teljesebb áttekintése

# 1. A kérdőív metaadatai
kerdesek_590 <- as.data.frame(survey_questions)

cat("\n--- Kérdésmetaadatok oszlopai ---\n")
print(names(kerdesek_590))

# 2. Külön keresés:
# általános anyagi helyzet és energia-megfizethetőség

anyagi_minta_590 <- paste(
  c(
    "income", "financial", "finances",
    "money", "afford", "debt", "arrears",
    "poverty", "deprivation", "benefit",
    "saving", "struggl", "paying",
    "payment", "rent", "mortgage",
    "hardship", "bills", "cost of living"
  ),
  collapse = "|"
)

energia_minta_590 <- paste(
  c(
    "energy bill", "gas bill",
    "electricity bill", "keep warm",
    "comfortable temperature",
    "extra clothes", "heating cost",
    "damp problems", "pay less",
    "affordable energy"
  ),
  collapse = "|"
)

meta_szoveg_590 <- apply(
  kerdesek_590,
  1,
  function(x) paste(x, collapse = " ")
)

anyagi_kerdes_590 <- grepl(
  anyagi_minta_590,
  meta_szoveg_590,
  ignore.case = TRUE
)

energia_kerdes_590 <- grepl(
  energia_minta_590,
  meta_szoveg_590,
  ignore.case = TRUE
)

# 3. Mely metaadatoszlopokat írjuk ki?
kiirando_590 <- intersect(
  c(
    "questionid",
    "uniquequestionid_initial",
    "uniquequestionid_mid",
    "uniquequestionid_end",
    "question_wording_initial",
    "question_wording_mid",
    "question_wording_end",
    "superquestion_wording_initial",
    "superquestion_wording_mid",
    "superquestion_wording_end"
  ),
  names(kerdesek_590)
)

cat("\n--- ÁLTALÁNOS ANYAGI KÉRDÉSEK ---\n")

print(
  kerdesek_590[
    anyagi_kerdes_590,
    kiirando_590,
    drop = FALSE
  ],
  row.names = FALSE
)

cat("\n--- ENERGIA-MEGFIZETHETŐSÉGI KÉRDÉSEK ---\n")

print(
  kerdesek_590[
    energia_kerdes_590,
    kiirando_590,
    drop = FALSE
  ],
  row.names = FALSE
)

# 4. Elérhető kérdőíves változók
valtozo_minta_590 <- paste(
  c(
    "income", "financ", "money",
    "afford", "debt", "arrear",
    "benefit", "saving", "rent",
    "mortgage", "bill", "payless",
    "paymore", "comfortable_temp",
    "extra_clothes", "damp_probs"
  ),
  collapse = "|"
)

jeloltek_590 <- grep(
  valtozo_minta_590,
  names(survey_responses),
  ignore.case = TRUE,
  value = TRUE
)

cat("\n--- KÉRDŐÍVES VÁLTOZÓJELÖLTEK ---\n")
print(jeloltek_590)

# 5. Azonosítók egységesítése
azonosito_590 <- function(x) {
  paste0(
    "home",
    sub("^home", "", as.character(x))
  )
}

survey_id_590 <- azonosito_590(
  survey_responses$homeid
)

bevont_590 <- survey_id_590 %in%
  klaszterek_582$homeid

# 6. Valóban kitöltött válaszok azonosítása
ervenyes_590 <- function(x) {
  
  z <- tolower(
    trimws(as.character(x))
  )
  
  !is.na(z) & !z %in% c(
    "", "na", "nan", "missing",
    "not answered", "not applicable",
    "refused", "don't know",
    "do not know"
  )
}

# 7. Háztartásszintű lefedettség
lefedettseg_590 <- dplyr::bind_rows(
  lapply(jeloltek_590, function(nev) {
    
    x <- survey_responses[[nev]]
    jo <- ervenyes_590(x)
    
    id_ervenyes <- survey_id_590[
      jo & bevont_590
    ]
    
    data.frame(
      valtozo = nev,
      
      ervenyes_valasz_db =
        sum(jo & bevont_590),
      
      ervenyes_haztartas_db =
        length(unique(id_ervenyes)),
      
      bevont_lefedettseg_pct =
        100 * length(unique(id_ervenyes)) /
        length(unique(klaszterek_582$homeid)),
      
      valaszkategoriak_szama =
        length(unique(as.character(x[jo])))
    )
  })
)

cat("\n--- HÁZTARTÁSSZINTŰ LEFEDETTSÉG ---\n")

print(
  as.data.frame(
    lefedettseg_590 |>
      dplyr::arrange(
        dplyr::desc(ervenyes_haztartas_db)
      ) |>
      dplyr::mutate(
        bevont_lefedettseg_pct =
          round(bevont_lefedettseg_pct, 1)
      )
  ),
  row.names = FALSE
)

# 8. Többszörösen szereplő háztartások:
# fontos a későbbi aggregálási szabályhoz
cat("\n--- KÉRDŐÍVES REKORDOK HÁZTARTÁSONKÉNT ---\n")

print(
  table(
    table(survey_id_590)
  )
)

cat("\n--- BEVONT HÁZTARTÁSOK REKORDSZÁMA ---\n")

print(
  table(
    table(survey_id_590[bevont_590])
  )
)

# 9. Potenciálisan releváns válaszkategóriák
# a pénzügyi és megfizethetőségi kérdésekből
fontos_590 <- intersect(
  c(
    "finances_managing_1d_initial",
    "finances_managing_1d_mid",
    "income_change_initial",
    "incomeband_certainty_initial",
    "income_band_mid",
    "affordable_energy_4b_end",
    "finances_energy_1d_end",
    "comfortable_temp_1e_end",
    "extra_clothes_need_2g_end"
  ),
  names(survey_responses)
)

for (nev in fontos_590) {
  
  cat("\n---", nev, "---\n")
  
  x <- survey_responses[[nev]][bevont_590]
  x <- x[ervenyes_590(x)]
  
  print(
    sort(
      table(x),
      decreasing = TRUE
    )
  )
}

# 10. A háztartási jövedelmi mutatók
cat("\n--- HOME_DATA JÖVEDELMI VÁLTOZÓI ---\n")

print(
  table(
    home_data$equivalised_income,
    useNA = "ifany"
  )
)

print(
  table(
    home_data$income_band,
    useNA = "ifany"
  )
)

# 11. Mentés
saveRDS(
  list(
    anyagi_kerdesek =
      kerdesek_590[anyagi_kerdes_590, , drop = FALSE],
    energia_kerdesek =
      kerdesek_590[energia_kerdes_590, , drop = FALSE],
    valtozojeloltek = jeloltek_590,
    lefedettseg = lefedettseg_590
  ),
  "szegenysegi_index_valtozok_590.rds"
)



# 591. R-lépés – Anyagi adatok közös lefedettsége

# 1. Hiányzó válaszok egységes kezelése
tisztit_591 <- function(x) {
  z <- trimws(as.character(x))
  
  z[tolower(z) %in% c(
    "", "na", "nan", "missing",
    "not answered", "not applicable",
    "refused", "don't know", "do not know"
  )] <- NA_character_
  
  z
}

# 2. Azonosítók egységesítése
survey_penzugy_591 <- survey_responses |>
  dplyr::transmute(
    homeid = paste0(
      "home",
      sub("^home", "", as.character(homeid))
    ),
    penzugyek = tisztit_591(
      finances_managing_1d_initial
    ),
    jovedelem_valtozas = tisztit_591(
      income_change_initial
    )
  )

# 3. Több válasz esetén csak az egyértelmű
#    háztartási értéket fogadjuk el
egyertelmu_591 <- function(x) {
  u <- unique(stats::na.omit(x))
  
  if (length(u) == 1) u else NA_character_
}

haztartasi_survey_591 <- survey_penzugy_591 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    rekordok = dplyr::n(),
    
    penzugyek_kulonbozo =
      dplyr::n_distinct(
        penzugyek, na.rm = TRUE
      ),
    
    penzugyek = egyertelmu_591(penzugyek),
    
    jovedelem_valtozas_kulonbozo =
      dplyr::n_distinct(
        jovedelem_valtozas, na.rm = TRUE
      ),
    
    jovedelem_valtozas =
      egyertelmu_591(jovedelem_valtozas),
    
    .groups = "drop"
  )

# 4. Kapcsolás a 145 háztartáshoz
anyagi_adat_591 <- survey_klaszter_583 |>
  dplyr::select(
    homeid, A4, C3,
    equivalised_income,
    income_band,
    residents
  ) |>
  dplyr::left_join(
    haztartasi_survey_591,
    by = "homeid"
  ) |>
  dplyr::mutate(
    equivalised_income =
      tisztit_591(equivalised_income),
    
    income_band =
      tisztit_591(income_band),
    
    van_eq = !is.na(equivalised_income),
    van_sav = !is.na(income_band),
    van_penzugy = !is.na(penzugyek),
    
    van_anyagi_adat =
      van_eq | van_sav | van_penzugy,
    
    teljes_harom =
      van_eq & van_sav & van_penzugy
  )

stopifnot(
  nrow(anyagi_adat_591) == 145,
  !anyDuplicated(anyagi_adat_591$homeid)
)

# 5. Összesített lefedettség
cat("\n--- ANYAGI ADATOK LEFEDETTSÉGE ---\n")

print(
  anyagi_adat_591 |>
    dplyr::summarise(
      osszes_haztartas = dplyr::n(),
      eq_jovedelem = sum(van_eq),
      jovedelem_sav = sum(van_sav),
      penzugyi_helyzet = sum(van_penzugy),
      mindharom_megvan = sum(teljes_harom),
      legalabb_egy_megvan = sum(van_anyagi_adat),
      egyik_sem = sum(!van_anyagi_adat)
    )
)

# 6. A három változó közös elérhetősége
cat("\n--- HIÁNYZÁSI MINTÁZATOK ---\n")

print(
  as.data.frame(
    anyagi_adat_591 |>
      dplyr::count(
        van_eq, van_sav, van_penzugy,
        name = "haztartasok"
      ) |>
      dplyr::arrange(
        dplyr::desc(haztartasok)
      )
  ),
  row.names = FALSE
)

# 7. Ellentmondó pénzügyi válaszok
cat("\n--- TÖBBSZÖRÖS, ELTÉRŐ VÁLASZOK ---\n")

print(
  anyagi_adat_591 |>
    dplyr::filter(
      penzugyek_kulonbozo > 1 |
        jovedelem_valtozas_kulonbozo > 1
    ) |>
    dplyr::select(
      homeid, rekordok,
      penzugyek_kulonbozo,
      jovedelem_valtozas_kulonbozo
    )
)

# 8. Nem teljes jövedelmi és pénzügyi adatok
cat("\n--- HIÁNYOS HÁZTARTÁSOK ---\n")

print(
  as.data.frame(
    anyagi_adat_591 |>
      dplyr::filter(!teljes_harom) |>
      dplyr::select(
        homeid, A4, C3,
        equivalised_income,
        income_band,
        penzugyek,
        jovedelem_valtozas
      )
  ),
  row.names = FALSE
)

# 9. Pénzügyi válaszkategóriák
cat("\n--- SZUBJEKTÍV PÉNZÜGYI HELYZET ---\n")

print(
  table(
    anyagi_adat_591$penzugyek,
    useNA = "ifany"
  )
)

# 10. Mentés
saveRDS(
  anyagi_adat_591,
  "anyagi_lefedettseg_591.rds"
)



















# 591. R-lépés – Anyagi adatok közös lefedettsége

# 1. Hiányzó válaszok egységes kezelése
tisztit_591 <- function(x) {
  z <- trimws(as.character(x))
  
  z[tolower(z) %in% c(
    "", "na", "nan", "missing",
    "not answered", "not applicable",
    "refused", "don't know", "do not know"
  )] <- NA_character_
  
  z
}

# 2. Azonosítók egységesítése
survey_penzugy_591 <- survey_responses |>
  dplyr::transmute(
    homeid = paste0(
      "home",
      sub("^home", "", as.character(homeid))
    ),
    penzugyek = tisztit_591(
      finances_managing_1d_initial
    ),
    jovedelem_valtozas = tisztit_591(
      income_change_initial
    )
  )

# 3. Több válasz esetén csak az egyértelmű
#    háztartási értéket fogadjuk el
egyertelmu_591 <- function(x) {
  u <- unique(stats::na.omit(x))
  
  if (length(u) == 1) u else NA_character_
}

haztartasi_survey_591 <- survey_penzugy_591 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    rekordok = dplyr::n(),
    
    penzugyek_kulonbozo =
      dplyr::n_distinct(
        penzugyek, na.rm = TRUE
      ),
    
    penzugyek = egyertelmu_591(penzugyek),
    
    jovedelem_valtozas_kulonbozo =
      dplyr::n_distinct(
        jovedelem_valtozas, na.rm = TRUE
      ),
    
    jovedelem_valtozas =
      egyertelmu_591(jovedelem_valtozas),
    
    .groups = "drop"
  )

# 4. Kapcsolás a 145 háztartáshoz
anyagi_adat_591 <- survey_klaszter_583 |>
  dplyr::select(
    homeid, A4, C3,
    equivalised_income,
    income_band,
    residents
  ) |>
  dplyr::left_join(
    haztartasi_survey_591,
    by = "homeid"
  ) |>
  dplyr::mutate(
    equivalised_income =
      tisztit_591(equivalised_income),
    
    income_band =
      tisztit_591(income_band),
    
    van_eq = !is.na(equivalised_income),
    van_sav = !is.na(income_band),
    van_penzugy = !is.na(penzugyek),
    
    van_anyagi_adat =
      van_eq | van_sav | van_penzugy,
    
    teljes_harom =
      van_eq & van_sav & van_penzugy
  )

stopifnot(
  nrow(anyagi_adat_591) == 145,
  !anyDuplicated(anyagi_adat_591$homeid)
)

# 5. Összesített lefedettség
cat("\n--- ANYAGI ADATOK LEFEDETTSÉGE ---\n")

print(
  anyagi_adat_591 |>
    dplyr::summarise(
      osszes_haztartas = dplyr::n(),
      eq_jovedelem = sum(van_eq),
      jovedelem_sav = sum(van_sav),
      penzugyi_helyzet = sum(van_penzugy),
      mindharom_megvan = sum(teljes_harom),
      legalabb_egy_megvan = sum(van_anyagi_adat),
      egyik_sem = sum(!van_anyagi_adat)
    )
)

# 6. A három változó közös elérhetősége
cat("\n--- HIÁNYZÁSI MINTÁZATOK ---\n")

print(
  as.data.frame(
    anyagi_adat_591 |>
      dplyr::count(
        van_eq, van_sav, van_penzugy,
        name = "haztartasok"
      ) |>
      dplyr::arrange(
        dplyr::desc(haztartasok)
      )
  ),
  row.names = FALSE
)

# 7. Ellentmondó pénzügyi válaszok
cat("\n--- TÖBBSZÖRÖS, ELTÉRŐ VÁLASZOK ---\n")

print(
  anyagi_adat_591 |>
    dplyr::filter(
      penzugyek_kulonbozo > 1 |
        jovedelem_valtozas_kulonbozo > 1
    ) |>
    dplyr::select(
      homeid, rekordok,
      penzugyek_kulonbozo,
      jovedelem_valtozas_kulonbozo
    )
)

# 8. Nem teljes jövedelmi és pénzügyi adatok
cat("\n--- HIÁNYOS HÁZTARTÁSOK ---\n")

print(
  as.data.frame(
    anyagi_adat_591 |>
      dplyr::filter(!teljes_harom) |>
      dplyr::select(
        homeid, A4, C3,
        equivalised_income,
        income_band,
        penzugyek,
        jovedelem_valtozas
      )
  ),
  row.names = FALSE
)

# 9. Pénzügyi válaszkategóriák
cat("\n--- SZUBJEKTÍV PÉNZÜGYI HELYZET ---\n")

print(
  table(
    anyagi_adat_591$penzugyek,
    useNA = "ifany"
  )
)

# 10. Mentés
saveRDS(
  anyagi_adat_591,
  "anyagi_lefedettseg_591.rds"
)




















# 592. R-lépés – Az anyagi sérülékenység
# két alapmutatójának kapcsolata

# 1. Pénzügyi helyzet sorrendi kódolása
# A magasabb érték kedvezőtlenebb helyzetet jelent

penzugyi_szintek_592 <- c(
  "Living comfortably",
  "Doing alright",
  "Just about getting by",
  "Finding it quite difficult",
  "Finding it very difficult"
)

anyagi_adat_592 <- anyagi_adat_591 |>
  dplyr::mutate(
    penzugyi_kockazat = match(
      penzugyek,
      penzugyi_szintek_592
    ) - 1,
    
    jovedelmi_kockazat = dplyr::case_when(
      equivalised_income == "above_median" ~ 0,
      equivalised_income == "below_median" ~ 1,
      TRUE ~ NA_real_
    )
  )

# 2. Ellenőrzés: minden nem hiányzó válasz
# sikeresen kódolható-e

stopifnot(
  all(
    is.na(anyagi_adat_592$penzugyek) |
      !is.na(anyagi_adat_592$penzugyi_kockazat)
  ),
  
  sum(complete.cases(
    anyagi_adat_592[
      c("penzugyi_kockazat", "jovedelmi_kockazat")
    ]
  )) == 137
)

# 3. A két mutató kereszttáblája
cat("\n--- JÖVEDELEM ÉS PÉNZÜGYI HELYZET ---\n")

tabla_592 <- table(
  jovedelmi_helyzet =
    anyagi_adat_592$equivalised_income,
  
  penzugyi_helyzet =
    anyagi_adat_592$penzugyek,
  
  useNA = "ifany"
)

print(tabla_592)

# 4. A medián alatti jövedelműek aránya
# pénzügyi válaszkategóriánként

cat("\n--- MEDIÁN ALATTI JÖVEDELEM ARÁNYA ---\n")

print(
  as.data.frame(
    anyagi_adat_592 |>
      dplyr::filter(
        !is.na(penzugyi_kockazat)
      ) |>
      dplyr::group_by(
        penzugyek,
        penzugyi_kockazat
      ) |>
      dplyr::summarise(
        n = dplyr::n(),
        
        ismert_jovedelem =
          sum(!is.na(jovedelmi_kockazat)),
        
        median_alatti_db =
          sum(jovedelmi_kockazat == 1,
              na.rm = TRUE),
        
        median_alatti_pct =
          100 * mean(
            jovedelmi_kockazat == 1,
            na.rm = TRUE
          ),
        
        .groups = "drop"
      ) |>
      dplyr::arrange(penzugyi_kockazat)
  ),
  row.names = FALSE
)

# 5. A két változó kapcsolata
cat("\n--- SPEARMAN-KORRELÁCIÓ ---\n")

teljes_592 <- anyagi_adat_592 |>
  dplyr::filter(
    !is.na(penzugyi_kockazat),
    !is.na(jovedelmi_kockazat)
  )

print(
  suppressWarnings(
    cor.test(
      teljes_592$penzugyi_kockazat,
      teljes_592$jovedelmi_kockazat,
      method = "spearman",
      exact = FALSE
    )
  )
)

# 6. Mely háztartásoknál hiányzik
# a két alapváltozó valamelyike?

cat("\n--- HIÁNYOS ALAPMUTATÓK ---\n")

print(
  as.data.frame(
    anyagi_adat_592 |>
      dplyr::filter(
        is.na(penzugyi_kockazat) |
          is.na(jovedelmi_kockazat)
      ) |>
      dplyr::select(
        homeid, A4, C3,
        equivalised_income,
        income_band,
        penzugyek,
        jovedelem_valtozas
      )
  ),
  row.names = FALSE
)

# 7. A hiányos háztartásoknál
# további survey-válaszok felmérése

hianyos_id_592 <- anyagi_adat_592$homeid[
  is.na(anyagi_adat_592$penzugyi_kockazat) |
    is.na(anyagi_adat_592$jovedelmi_kockazat)
]

kiegeszito_valtozok_592 <- intersect(
  c(
    "finances_managing_1d_mid",
    "affordable_energy_4b_end",
    "finances_energy_1d_end",
    "comfortable_temp_1e_end",
    "extra_clothes_need_2g_end"
  ),
  names(survey_responses)
)

kiegeszito_592 <- survey_responses |>
  dplyr::mutate(
    homeid_egyseges = paste0(
      "home",
      sub("^home", "", as.character(homeid))
    )
  ) |>
  dplyr::filter(
    homeid_egyseges %in% hianyos_id_592
  ) |>
  dplyr::select(
    homeid_egyseges,
    dplyr::all_of(kiegeszito_valtozok_592)
  )

cat("\n--- KIEGÉSZÍTŐ SURVEY-VÁLASZOK ---\n")

print(
  as.data.frame(kiegeszito_592),
  row.names = FALSE
)

# 8. Mentés
saveRDS(
  list(
    adat = anyagi_adat_592,
    korrelacios_minta = teljes_592,
    kiegeszito_valaszok = kiegeszito_592
  ),
  "anyagi_mutatok_kapcsolata_592.rds"
)


























# 593. R-lépés – Jövedelmi és pénzügyi
# mutatók összehasonlítása

# 1. A 15 jövedelmi sáv sorrendje
savok_593 <- anyagi_adat_592 |>
  dplyr::filter(!is.na(income_band)) |>
  dplyr::distinct(income_band) |>
  dplyr::mutate(
    also_hatar = dplyr::case_when(
      grepl("^less than", income_band) ~ 0,
      TRUE ~ as.numeric(
        gsub(
          "[^0-9]", "",
          sub(" to .*", "", income_band)
        )
      )
    )
  ) |>
  dplyr::arrange(also_hatar) |>
  dplyr::mutate(
    sav_sorszam = dplyr::row_number()
  )

stopifnot(
  nrow(savok_593) == 15,
  !anyNA(savok_593$also_hatar),
  !anyDuplicated(savok_593$also_hatar)
)

cat("\n--- JÖVEDELMI SÁVOK SORRENDJE ---\n")

print(
  as.data.frame(savok_593),
  row.names = FALSE
)

# 2. Anyagi mutatók közös táblája
anyagi_adat_593 <- anyagi_adat_592 |>
  dplyr::left_join(
    savok_593 |>
      dplyr::select(
        income_band,
        sav_sorszam
      ),
    by = "income_band"
  ) |>
  dplyr::mutate(
    # Magasabb érték = kedvezőtlenebb helyzet
    jovedelem_sav_kockazat =
      (15 - sav_sorszam) / 14,
    
    penzugyi_skala =
      penzugyi_kockazat / 4
  )

stopifnot(
  nrow(anyagi_adat_593) == 145,
  !anyDuplicated(anyagi_adat_593$homeid)
)

# 3. Páronkénti Spearman-korrelációk
parok_593 <- list(
  c("jovedelem_sav_kockazat",
    "penzugyi_skala"),
  
  c("jovedelem_sav_kockazat",
    "jovedelmi_kockazat"),
  
  c("penzugyi_skala",
    "jovedelmi_kockazat")
)

korrelaciok_593 <- dplyr::bind_rows(
  lapply(parok_593, function(par) {
    
    adat <- anyagi_adat_593[
      stats::complete.cases(
        anyagi_adat_593[, par]
      ),
      par,
      drop = FALSE
    ]
    
    teszt <- suppressWarnings(
      stats::cor.test(
        adat[[1]],
        adat[[2]],
        method = "spearman",
        exact = FALSE
      )
    )
    
    data.frame(
      valtozo_1 = par[1],
      valtozo_2 = par[2],
      n = nrow(adat),
      rho = unname(teszt$estimate),
      p_ertek = teszt$p.value
    )
  })
)

cat("\n--- ANYAGI MUTATÓK KAPCSOLATA ---\n")

print(
  as.data.frame(
    korrelaciok_593 |>
      dplyr::mutate(
        rho = round(rho, 3),
        p_ertek = signif(p_ertek, 3)
      )
  ),
  row.names = FALSE
)

# 4. Közös elérhetőség
cat("\n--- ADATLEFEDETTSÉG ---\n")

print(
  anyagi_adat_593 |>
    dplyr::summarise(
      osszes = dplyr::n(),
      
      jovedelem_sav =
        sum(!is.na(jovedelem_sav_kockazat)),
      
      penzugyi_helyzet =
        sum(!is.na(penzugyi_skala)),
      
      ekvivalens_jovedelem =
        sum(!is.na(jovedelmi_kockazat)),
      
      mindharom =
        sum(stats::complete.cases(
          jovedelem_sav_kockazat,
          penzugyi_skala,
          jovedelmi_kockazat
        )),
      
      legalabb_ketto =
        sum(
          rowSums(!is.na(
            as.data.frame(
              dplyr::pick(
                jovedelem_sav_kockazat,
                penzugyi_skala,
                jovedelmi_kockazat
              )
            )
          )) >= 2
        )
    )
)

# 5. A szubjektív helyzet és jövedelmi sáv
# kapcsolata kategóriánként

cat("\n--- JÖVEDELMI SÁVOK PÉNZÜGYI HELYZET SZERINT ---\n")

print(
  as.data.frame(
    anyagi_adat_593 |>
      dplyr::group_by(penzugyek) |>
      dplyr::summarise(
        n = dplyr::n(),
        
        ismert_sav =
          sum(!is.na(sav_sorszam)),
        
        median_jovedelmi_sav =
          median(sav_sorszam, na.rm = TRUE),
        
        atlagos_sav_kockazat =
          mean(
            jovedelem_sav_kockazat,
            na.rm = TRUE
          ),
        
        .groups = "drop"
      ) |>
      dplyr::mutate(
        atlagos_sav_kockazat =
          round(atlagos_sav_kockazat, 3)
      )
  ),
  row.names = FALSE
)

# 6. Mentés
saveRDS(
  list(
    adat = anyagi_adat_593,
    savok = savok_593,
    korrelaciok = korrelaciok_593
  ),
  "anyagi_mutatok_osszehasonlitasa_593.rds"
)




# 594. R-lépés
# Teljes survey: rejtett szegénységi indikátorok keresése

library(dplyr)

stopifnot(
  exists("survey_questions"),
  exists("survey_responses"),
  exists("home_data"),
  exists("klaszterek_582")
)

# 1. Keresési dimenziók

mintak_594 <- list(
  
  # Közvetlen anyagi nehézségek és nélkülözés
  anyagi = paste(c(
    "income", "financ", "money", "afford",
    "poverty", "depriv", "hardship",
    "difficult", "struggl", "expens",
    "unexpected", "emergen", "arrear",
    "debt", "loan", "borrow", "credit",
    "saving", "bill", "payment",
    "pay for", "paying", "cost",
    "food", "meal", "holiday",
    "vacation", "replace", "worn",
    "necessit", "without"
  ), collapse = "|"),
  
  # Energia-megfizethetőség és kényszerű spórolás
  energia = paste(c(
    "heating", "warm", "cold",
    "fuel", "energy", "electric",
    "gas", "thermostat", "comfort",
    "extra clothes", "affordable",
    "turn off", "turn down",
    "heat less", "save energy",
    "draught", "draft",
    "damp", "mould", "mold",
    "insulat", "double glaz",
    "window", "repair", "leak"
  ), collapse = "|"),
  
  # Közvetett társadalmi és lakhatási háttér
  hatter = paste(c(
    "employ", "unemploy", "occupation",
    "retire", "pension", "benefit",
    "disabil", "illness", "health",
    "stress", "wellbeing",
    "social", "leisure",
    "rent", "mortgage", "tenure",
    "housing", "hometype",
    "household", "resident"
  ), collapse = "|")
)

# 2. A kérdőív metaadatainak áttekintése

meta_594 <- as.data.frame(survey_questions)

cat("\n--- METAADATOK OSZLOPAI ---\n")
print(names(meta_594))

teljes_szoveg_594 <- apply(
  meta_594, 1,
  function(x) paste(x, collapse = " ")
)

# Elsődleges besorolás, a témák átfedhetnek
meta_tema_594 <- dplyr::case_when(
  grepl(mintak_594$anyagi,
        teljes_szoveg_594,
        ignore.case = TRUE) ~ "1_ANYAGI",
  
  grepl(mintak_594$energia,
        teljes_szoveg_594,
        ignore.case = TRUE) ~ "2_ENERGIA",
  
  grepl(mintak_594$hatter,
        teljes_szoveg_594,
        ignore.case = TRUE) ~ "3_HATTER",
  
  TRUE ~ "4_EGYEB"
)

# A tényleges kérdésszövegek azonosítása
szoveg_oszlopok_594 <- grep(
  "wording|question_text|label|description",
  names(meta_594),
  ignore.case = TRUE,
  value = TRUE
)

kerdesszoveg_594 <- if (
  length(szoveg_oszlopok_594) > 0
) {
  apply(
    meta_594[, szoveg_oszlopok_594,
             drop = FALSE],
    1,
    function(x) paste(
      unique(x[!is.na(x) & nzchar(as.character(x))]),
      collapse = " | "
    )
  )
} else {
  teljes_szoveg_594
}

# Kérdésazonosító, ha van
azon_oszlop_594 <- intersect(
  c("questionid", "question_id"),
  names(meta_594)
)

azon_594 <- if (length(azon_oszlop_594)) {
  as.character(meta_594[[azon_oszlop_594[1]]])
} else {
  as.character(seq_len(nrow(meta_594)))
}

meta_talalat_594 <- data.frame(
  kerdes_id = azon_594,
  tema = meta_tema_594,
  kerdes = as.character(kerdesszoveg_594),
  stringsAsFactors = FALSE
)

cat("\n--- KÉRDÉSEK SZÁMA TÉMÁNKÉNT ---\n")
print(table(meta_talalat_594$tema))

cat("\n--- ANYAGI KÉRDÉSEK ---\n")
print(
  head(
    transform(
      subset(meta_talalat_594, tema == "1_ANYAGI"),
      kerdes = substr(kerdes, 1, 180)
    ),
    70
  ),
  row.names = FALSE
)

cat("\n--- ENERGIA- ÉS HŐKOMFORTKÉRDÉSEK ---\n")
print(
  head(
    transform(
      subset(meta_talalat_594, tema == "2_ENERGIA"),
      kerdes = substr(kerdes, 1, 180)
    ),
    60
  ),
  row.names = FALSE
)

# 3. Valamennyi kérdőíves változó átvizsgálása

valtozo_nevek_594 <- names(survey_responses)

valtozo_tema_594 <- dplyr::case_when(
  grepl(mintak_594$anyagi,
        valtozo_nevek_594,
        ignore.case = TRUE) ~ "1_ANYAGI",
  
  grepl(mintak_594$energia,
        valtozo_nevek_594,
        ignore.case = TRUE) ~ "2_ENERGIA",
  
  grepl(mintak_594$hatter,
        valtozo_nevek_594,
        ignore.case = TRUE) ~ "3_HATTER",
  
  TRUE ~ "4_EGYEB"
)

# 4. Háztartás-azonosítók
azonosit_594 <- function(x) {
  paste0("home", sub("^home", "",
                     trimws(as.character(x))))
}

survey_id_594 <- azonosit_594(
  survey_responses$homeid
)

bevont_id_594 <- unique(
  azonosit_594(klaszterek_582$homeid)
)

bevont_594 <- survey_id_594 %in% bevont_id_594

# 5. Hiányzó értékek kezelése
ervenyes_594 <- function(x) {
  z <- tolower(trimws(as.character(x)))
  
  !is.na(x) &
    !(z %in% c(
      "", "na", "nan", "missing",
      "not answered", "not applicable",
      "refused", "don't know", "do not know"
    ))
}

# 6. Változónkénti háztartási lefedettség
jeloltek_594 <- valtozo_nevek_594[
  valtozo_tema_594 != "4_EGYEB"
]

lefedettseg_594 <- dplyr::bind_rows(
  lapply(jeloltek_594, function(v) {
    
    jo <- ervenyes_594(survey_responses[[v]])
    
    data.frame(
      valtozo = v,
      tema = valtozo_tema_594[
        match(v, valtozo_nevek_594)
      ],
      osszes_haztartas = length(unique(
        survey_id_594[jo]
      )),
      bevont_haztartas = length(unique(
        survey_id_594[jo & bevont_594]
      )),
      valaszkategoriak = length(unique(
        as.character(survey_responses[[v]][jo])
      ))
    )
  })
) |>
  dplyr::arrange(
    tema,
    dplyr::desc(bevont_haztartas)
  )

cat("\n--- ANYAGI VÁLTOZÓK LEFEDETTSÉGE ---\n")

print(
  as.data.frame(
    lefedettseg_594 |>
      dplyr::filter(tema == "1_ANYAGI")
  ),
  row.names = FALSE
)

cat("\n--- ENERGIÁVAL KAPCSOLATOS VÁLTOZÓK ---\n")

print(
  as.data.frame(
    lefedettseg_594 |>
      dplyr::filter(tema == "2_ENERGIA") |>
      dplyr::slice_head(n = 65)
  ),
  row.names = FALSE
)

# 7. A home_data további lehetséges változói
cat("\n--- HOME_DATA VÁLTOZÓK ---\n")

print(
  grep(
    paste(unlist(mintak_594), collapse = "|"),
    names(home_data),
    ignore.case = TRUE,
    value = TRUE
  )
)

# 8. A teljes eredmény mentése
# Nem veszítjük el a képernyőn nem megjelenített sorokat sem

saveRDS(
  list(
    metadata = meta_594,
    kerdes_attekintes = meta_talalat_594,
    osszes_survey_valtozo = data.frame(
      valtozo = valtozo_nevek_594,
      tema = valtozo_tema_594
    ),
    lefedettseg = lefedettseg_594
  ),
  "survey_szegenysegi_valtozok_594.rds"
)

write.csv(
  meta_talalat_594,
  "survey_kerdes_attekintes_594.csv",
  row.names = FALSE
)

write.csv(
  lefedettseg_594,
  "survey_valtozo_lefedettseg_594.csv",
  row.names = FALSE
)














# 595. R-lépés – Teljes survey-kérdéskatalógus

library(dplyr)

stopifnot(
  exists("survey_questions"),
  exists("survey_responses"),
  exists("klaszterek_582"),
  exists("ervenyes_594"),
  exists("azonosit_594")
)

# 1. A kérdésszövegek tisztítása
szoveg_tisztitas_595 <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("<[^>]*>", " ", x)
  x <- gsub("&[^;[:space:]]+;", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  trimws(x)
}

# 2. A legelső ténylegesen elérhető
# kérdésmegfogalmazás kiválasztása
elso_szoveg_595 <- function(sor) {
  z <- szoveg_tisztitas_595(sor)
  z <- z[nzchar(z)]
  
  if (length(z) == 0) {
    return(NA_character_)
  }
  
  z[1]
}

szoveg_mezok_595 <- c(
  "question_wording_initial",
  "question_wording_mid",
  "question_wording_end",
  "superquestion_wording_initial",
  "superquestion_wording_mid",
  "superquestion_wording_end"
)

kodkonyv_595 <- survey_questions |>
  dplyr::mutate(
    kerdes = apply(
      dplyr::select(
        survey_questions,
        dplyr::all_of(szoveg_mezok_595)
      ),
      1,
      elso_szoveg_595
    )
  ) |>
  dplyr::select(questionid, kerdes)

# 3. Survey-változók kérdésazonosítója
valtozok_595 <- setdiff(
  names(survey_responses),
  "homeid"
)

alapnev_595 <- sub(
  "_(initial|mid|end)$",
  "",
  valtozok_595
)

# 4. Háztartás-azonosítók
survey_id_595 <- azonosit_594(
  survey_responses$homeid
)

bevont_id_595 <- unique(
  azonosit_594(klaszterek_582$homeid)
)

# 5. Egy kérdés lefedettsége az összes
# rendelkezésre álló survey-hullámban

lefedettseg_kerdes_595 <- function(id) {
  
  v <- valtozok_595[
    alapnev_595 == id
  ]
  
  if (length(v) == 0) {
    return(data.frame(
      valtozok = "",
      valtozok_szama = 0L,
      osszes_haztartas = 0L,
      bevont_haztartas = 0L
    ))
  }
  
  ervenyes_matrix <- vapply(
    v,
    function(nm) {
      ervenyes_594(
        survey_responses[[nm]]
      )
    },
    logical(nrow(survey_responses))
  )
  
  if (is.null(dim(ervenyes_matrix))) {
    ervenyes_matrix <- matrix(
      ervenyes_matrix,
      ncol = 1
    )
  }
  
  van_valasz <- rowSums(
    ervenyes_matrix
  ) > 0
  
  data.frame(
    valtozok = paste(v, collapse = ", "),
    valtozok_szama = length(v),
    
    osszes_haztartas = length(unique(
      survey_id_595[van_valasz]
    )),
    
    bevont_haztartas = length(unique(
      survey_id_595[
        van_valasz &
          survey_id_595 %in% bevont_id_595
      ]
    ))
  )
}

lefedettseg_595 <- dplyr::bind_rows(
  lapply(
    kodkonyv_595$questionid,
    lefedettseg_kerdes_595
  )
)

# 6. A teljes kérdéskatalógus
kodkonyv_595 <- dplyr::bind_cols(
  kodkonyv_595,
  lefedettseg_595
)

stopifnot(
  nrow(kodkonyv_595) ==
    nrow(survey_questions),
  
  !anyDuplicated(kodkonyv_595$questionid)
)

# 7. Szegénységi szempontból
# potenciálisan releváns kérdések

minta_595 <- paste(
  c(
    "financ", "income", "afford",
    "extra_clothes", "comfortable_temp",
    "damp", "payless", "satis_energy",
    "energy_saving", "buyappliances_price",
    "access_", "employ", "benefit",
    "pension", "health", "heat",
    "warm", "cold", "saveenergy",
    "expens", "debt", "rent",
    "mortgage", "difficult",
    "cost", "bill", "need to",
    "have to", "unable", "without"
  ),
  collapse = "|"
)

kodkonyv_595 <- kodkonyv_595 |>
  dplyr::mutate(
    vizsgalando = grepl(
      minta_595,
      paste(questionid, kerdes),
      ignore.case = TRUE
    ),
    
    lefedettseg_pct = round(
      100 * bevont_haztartas /
        length(bevont_id_595),
      1
    )
  )

cat("\n--- ÖSSZES KÉRDÉS ---\n")
cat("Kérdések:", nrow(kodkonyv_595), "\n")
cat(
  "Vizsgálandó kérdések:",
  sum(kodkonyv_595$vizsgalando),
  "\n"
)

cat("\n--- SZEGÉNYSÉGI SZEMPONTBÓL VIZSGÁLANDÓ KÉRDÉSEK ---\n")

print(
  as.data.frame(
    kodkonyv_595 |>
      dplyr::filter(vizsgalando) |>
      dplyr::mutate(
        kerdes = substr(kerdes, 1, 170)
      ) |>
      dplyr::select(
        questionid,
        bevont_haztartas,
        lefedettseg_pct,
        kerdes
      ) |>
      dplyr::arrange(
        dplyr::desc(bevont_haztartas)
      )
  ),
  row.names = FALSE
)

# 8. A keresésből kimaradt kérdések
# Ezek között is lehet rejtett indikátor

cat("\n--- EGYÉB KÉRDÉSEK – KÉZI ELLENŐRZÉSHEZ ---\n")

print(
  as.data.frame(
    kodkonyv_595 |>
      dplyr::filter(!vizsgalando) |>
      dplyr::mutate(
        kerdes = substr(kerdes, 1, 130)
      ) |>
      dplyr::select(
        questionid,
        bevont_haztartas,
        kerdes
      )
  ),
  row.names = FALSE
)

# 9. Az eddig ismert home_data-változók
# lefedettsége külön

cat("\n--- HOME_DATA ANYAGI INFORMÁCIÓK ---\n")

print(
  anyagi_adat_593 |>
    dplyr::summarise(
      osszes = dplyr::n(),
      
      jovedelmi_sav =
        sum(!is.na(income_band)),
      
      ekvivalens_jovedelem =
        sum(!is.na(equivalised_income)),
      
      penzugyi_helyzet =
        sum(!is.na(penzugyek))
    )
)

# 10. Teljes katalógus mentése
write.csv(
  kodkonyv_595,
  "IDEAL_teljes_survey_kodkonyv_595.csv",
  row.names = FALSE,
  na = ""
)

saveRDS(
  kodkonyv_595,
  "IDEAL_teljes_survey_kodkonyv_595.rds"
)








# 595. R-lépés – Teljes survey-kérdéskatalógus

library(dplyr)

stopifnot(
  exists("survey_questions"),
  exists("survey_responses"),
  exists("klaszterek_582"),
  exists("ervenyes_594"),
  exists("azonosit_594")
)

# 1. A kérdésszövegek tisztítása
szoveg_tisztitas_595 <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("<[^>]*>", " ", x)
  x <- gsub("&[^;[:space:]]+;", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  trimws(x)
}

# 2. A legelső ténylegesen elérhető
# kérdésmegfogalmazás kiválasztása
elso_szoveg_595 <- function(sor) {
  z <- szoveg_tisztitas_595(sor)
  z <- z[nzchar(z)]
  
  if (length(z) == 0) {
    return(NA_character_)
  }
  
  z[1]
}

szoveg_mezok_595 <- c(
  "question_wording_initial",
  "question_wording_mid",
  "question_wording_end",
  "superquestion_wording_initial",
  "superquestion_wording_mid",
  "superquestion_wording_end"
)

kodkonyv_595 <- survey_questions |>
  dplyr::mutate(
    kerdes = apply(
      dplyr::select(
        survey_questions,
        dplyr::all_of(szoveg_mezok_595)
      ),
      1,
      elso_szoveg_595
    )
  ) |>
  dplyr::select(questionid, kerdes)

# 3. Survey-változók kérdésazonosítója
valtozok_595 <- setdiff(
  names(survey_responses),
  "homeid"
)

alapnev_595 <- sub(
  "_(initial|mid|end)$",
  "",
  valtozok_595
)

# 4. Háztartás-azonosítók
survey_id_595 <- azonosit_594(
  survey_responses$homeid
)

bevont_id_595 <- unique(
  azonosit_594(klaszterek_582$homeid)
)

# 5. Egy kérdés lefedettsége az összes
# rendelkezésre álló survey-hullámban

lefedettseg_kerdes_595 <- function(id) {
  
  v <- valtozok_595[
    alapnev_595 == id
  ]
  
  if (length(v) == 0) {
    return(data.frame(
      valtozok = "",
      valtozok_szama = 0L,
      osszes_haztartas = 0L,
      bevont_haztartas = 0L
    ))
  }
  
  ervenyes_matrix <- vapply(
    v,
    function(nm) {
      ervenyes_594(
        survey_responses[[nm]]
      )
    },
    logical(nrow(survey_responses))
  )
  
  if (is.null(dim(ervenyes_matrix))) {
    ervenyes_matrix <- matrix(
      ervenyes_matrix,
      ncol = 1
    )
  }
  
  van_valasz <- rowSums(
    ervenyes_matrix
  ) > 0
  
  data.frame(
    valtozok = paste(v, collapse = ", "),
    valtozok_szama = length(v),
    
    osszes_haztartas = length(unique(
      survey_id_595[van_valasz]
    )),
    
    bevont_haztartas = length(unique(
      survey_id_595[
        van_valasz &
          survey_id_595 %in% bevont_id_595
      ]
    ))
  )
}

lefedettseg_595 <- dplyr::bind_rows(
  lapply(
    kodkonyv_595$questionid,
    lefedettseg_kerdes_595
  )
)

# 6. A teljes kérdéskatalógus
kodkonyv_595 <- dplyr::bind_cols(
  kodkonyv_595,
  lefedettseg_595
)

stopifnot(
  nrow(kodkonyv_595) ==
    nrow(survey_questions),
  
  !anyDuplicated(kodkonyv_595$questionid)
)

# 7. Szegénységi szempontból
# potenciálisan releváns kérdések

minta_595 <- paste(
  c(
    "financ", "income", "afford",
    "extra_clothes", "comfortable_temp",
    "damp", "payless", "satis_energy",
    "energy_saving", "buyappliances_price",
    "access_", "employ", "benefit",
    "pension", "health", "heat",
    "warm", "cold", "saveenergy",
    "expens", "debt", "rent",
    "mortgage", "difficult",
    "cost", "bill", "need to",
    "have to", "unable", "without"
  ),
  collapse = "|"
)

kodkonyv_595 <- kodkonyv_595 |>
  dplyr::mutate(
    vizsgalando = grepl(
      minta_595,
      paste(questionid, kerdes),
      ignore.case = TRUE
    ),
    
    lefedettseg_pct = round(
      100 * bevont_haztartas /
        length(bevont_id_595),
      1
    )
  )

cat("\n--- ÖSSZES KÉRDÉS ---\n")
cat("Kérdések:", nrow(kodkonyv_595), "\n")
cat(
  "Vizsgálandó kérdések:",
  sum(kodkonyv_595$vizsgalando),
  "\n"
)

cat("\n--- SZEGÉNYSÉGI SZEMPONTBÓL VIZSGÁLANDÓ KÉRDÉSEK ---\n")

print(
  as.data.frame(
    kodkonyv_595 |>
      dplyr::filter(vizsgalando) |>
      dplyr::mutate(
        kerdes = substr(kerdes, 1, 170)
      ) |>
      dplyr::select(
        questionid,
        bevont_haztartas,
        lefedettseg_pct,
        kerdes
      ) |>
      dplyr::arrange(
        dplyr::desc(bevont_haztartas)
      )
  ),
  row.names = FALSE
)

# 8. A keresésből kimaradt kérdések
# Ezek között is lehet rejtett indikátor

cat("\n--- EGYÉB KÉRDÉSEK – KÉZI ELLENŐRZÉSHEZ ---\n")

print(
  as.data.frame(
    kodkonyv_595 |>
      dplyr::filter(!vizsgalando) |>
      dplyr::mutate(
        kerdes = substr(kerdes, 1, 130)
      ) |>
      dplyr::select(
        questionid,
        bevont_haztartas,
        kerdes
      )
  ),
  row.names = FALSE
)

# 9. Az eddig ismert home_data-változók
# lefedettsége külön

cat("\n--- HOME_DATA ANYAGI INFORMÁCIÓK ---\n")

print(
  anyagi_adat_593 |>
    dplyr::summarise(
      osszes = dplyr::n(),
      
      jovedelmi_sav =
        sum(!is.na(income_band)),
      
      ekvivalens_jovedelem =
        sum(!is.na(equivalised_income)),
      
      penzugyi_helyzet =
        sum(!is.na(penzugyek))
    )
)

# 10. Teljes katalógus mentése
write.csv(
  kodkonyv_595,
  "IDEAL_teljes_survey_kodkonyv_595.csv",
  row.names = FALSE,
  na = ""
)

saveRDS(
  kodkonyv_595,
  "IDEAL_teljes_survey_kodkonyv_595.rds"
)


























# 596. R-lépés – Lehetséges deprivációs
# indikátorok válaszkategóriái és lefedettsége

library(dplyr)

# 1. Vizsgálandó kérdőíves változók

jeloltek_596 <- c(
  # Általános pénzügyi helyzet
  "finances_managing_1d_initial",
  "income_change_initial",
  
  # Energia megfizethetősége
  "affordable_energy_4b_end",
  "finances_energy_1d_end",
  "payless_elec_4b_end",
  "payless_gas_4b_end",
  
  # Hőkomfort, kényszerű alkalmazkodás
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end",
  "extra_clothes_choice_2g_end",
  "extra_clothes_avoid_2g_end",
  
  # Lakásproblémák
  "damp_probs_1d_end",
  
  # Közvetett pénzügyi jelzések
  "importance_spend_4b_initial",
  "buyappliances_price_4b_initial",
  "whyparticipate_money_4b_initial",
  
  # Energiatakarékossági akadály
  "ttmsoc_activitiesE_2h_initial"
)

# 2. Változónevek ellenőrzése

hianyzo_596 <- setdiff(
  jeloltek_596,
  names(survey_responses)
)

if (length(hianyzo_596) > 0) {
  stop(
    "Hiányzó változók: ",
    paste(hianyzo_596, collapse = ", ")
  )
}

# 3. Egységes háztartásazonosítók

id_596 <- azonosit_594(
  survey_responses$homeid
)

klaszter_id_596 <- unique(
  azonosit_594(klaszterek_582$homeid)
)

stopifnot(length(klaszter_id_596) == 145)

# 4. Egy háztartás válaszainak összesítése
# Eltérő érvényes válasz esetén nem
# választunk önkényesen a rekordok közül.

haztartasi_valasz_596 <- function(v) {
  
  x <- trimws(
    as.character(survey_responses[[v]])
  )
  
  x[!ervenyes_594(x)] <- NA_character_
  
  data.frame(
    homeid = id_596,
    valasz = x
  ) |>
    dplyr::group_by(homeid) |>
    dplyr::summarise(
      eltero_valaszok = dplyr::n_distinct(
        valasz,
        na.rm = TRUE
      ),
      
      valasz = {
        u <- unique(valasz[!is.na(valasz)])
        if (length(u) == 1) {
          u
        } else {
          NA_character_
        }
      },
      
      .groups = "drop"
    )
}

adatok_596 <- setNames(
  lapply(
    jeloltek_596,
    haztartasi_valasz_596
  ),
  jeloltek_596
)

# 5. Lefedettségi összefoglaló

lefedettseg_596 <- dplyr::bind_rows(
  lapply(names(adatok_596), function(v) {
    
    adat <- adatok_596[[v]]
    
    bevont <- adat$homeid %in% klaszter_id_596
    
    data.frame(
      valtozo = v,
      
      osszes_ervenyes =
        sum(!is.na(adat$valasz)),
      
      klaszter_ervenyes =
        sum(!is.na(adat$valasz) & bevont),
      
      klaszter_pct = round(
        100 * sum(!is.na(adat$valasz) & bevont) /
          length(klaszter_id_596),
        1
      ),
      
      ellentmondo_osszes =
        sum(adat$eltero_valaszok > 1),
      
      ellentmondo_klaszter =
        sum(adat$eltero_valaszok > 1 & bevont)
    )
  })
)

cat("\n--- DEPRIVÁCIÓS JELÖLTEK LEFEDETTSÉGE ---\n")

print(
  as.data.frame(lefedettseg_596),
  row.names = FALSE
)

# 6. Pontos válaszkategóriák és gyakoriságok

kategoriak_596 <- dplyr::bind_rows(
  lapply(names(adatok_596), function(v) {
    
    adat <- adatok_596[[v]]
    
    teljes_tabla <- adat |>
      dplyr::filter(!is.na(valasz)) |>
      dplyr::count(
        valasz,
        name = "n_osszes"
      )
    
    klaszter_tabla <- adat |>
      dplyr::filter(
        !is.na(valasz),
        homeid %in% klaszter_id_596
      ) |>
      dplyr::count(
        valasz,
        name = "n_145"
      )
    
    dplyr::full_join(
      teljes_tabla,
      klaszter_tabla,
      by = "valasz"
    ) |>
      dplyr::mutate(
        valtozo = v,
        n_osszes = dplyr::coalesce(n_osszes, 0L),
        n_145 = dplyr::coalesce(n_145, 0L),
        .before = 1
      )
  })
)

cat("\n--- VÁLASZKATEGÓRIÁK ÉS GYAKORISÁGOK ---\n")

print(
  as.data.frame(kategoriak_596),
  row.names = FALSE
)

# 7. A kérdések pontos megfogalmazása

kerdesek_596 <- data.frame(
  valtozo = jeloltek_596,
  questionid = sub(
    "_(initial|mid|end)$",
    "",
    jeloltek_596
  )
) |>
  dplyr::left_join(
    kodkonyv_595 |>
      dplyr::select(questionid, kerdes),
    by = "questionid"
  )

cat("\n--- KÉRDÉSEK PONTOS SZÖVEGE ---\n")

print(
  as.data.frame(kerdesek_596),
  row.names = FALSE
)

# 8. A home_data teljes változólistája
# Ebből látjuk, milyen további
# lakhatási és társadalmi háttéradataink vannak.

cat("\n--- HOME_DATA OSZLOPOK ---\n")

print(names(home_data))

# 9. Mentés

saveRDS(
  list(
    lefedettseg = lefedettseg_596,
    kategoriak = kategoriak_596,
    kerdesek = kerdesek_596,
    haztartasi_valaszok = adatok_596
  ),
  "IDEAL_deprivacios_jeloltek_596.rds"
)

write.csv(
  kategoriak_596,
  "IDEAL_deprivacios_valaszkategoriak_596.csv",
  row.names = FALSE
)




# 597. R-lépés – Halmozódó és rejtett sérülékenység

library(dplyr)

# 1. Likert-válaszok számmá alakítása
likert_597 <- function(v) {
  
  adat <- adatok_596[[v]][
    , c("homeid", "valasz")
  ]
  
  adat$valasz <- suppressWarnings(
    as.integer(
      sub("^([1-7]).*", "\\1", adat$valasz)
    )
  )
  
  names(adat)[2] <- v
  adat
}

valtozok_597 <- c(
  "affordable_energy_4b_end",
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end"
)

# 2. A 145 háztartás közös állománya
adat_597 <- anyagi_adat_593 |>
  dplyr::mutate(
    homeid = azonosit_594(homeid)
  )

for (v in valtozok_597) {
  adat_597 <- dplyr::left_join(
    adat_597,
    likert_597(v),
    by = "homeid"
  )
}

stopifnot(
  nrow(adat_597) == 145,
  !anyDuplicated(adat_597$homeid)
)

# 3. Előzetes bináris hátrányjelzők
adat_597 <- adat_597 |>
  dplyr::mutate(
    
    # 1 = medián alatti ekvivalens jövedelem
    jel_jovedelem = dplyr::case_when(
      jovedelmi_kockazat == 1 ~ 1L,
      jovedelmi_kockazat == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    
    # 1 = pénzügyi boldogulási nehézség
    jel_penzugy = dplyr::case_when(
      penzugyek %in% c(
        "Just about getting by",
        "Finding it quite difficult",
        "Finding it very difficult"
      ) ~ 1L,
      
      penzugyek %in% c(
        "Doing alright",
        "Living comfortably"
      ) ~ 0L,
      
      TRUE ~ NA_integer_
    ),
    
    # 1–3: megfizethetőségi nehézség
    # 4: semleges, ezért itt nem besorolható
    # 5–7: megfizethetőnek tartja
    jel_energia = dplyr::case_when(
      affordable_energy_4b_end <= 3 ~ 1L,
      affordable_energy_4b_end >= 5 ~ 0L,
      TRUE ~ NA_integer_
    ),
    
    # Hőkomfort: külön ellenőrző mutatók
    jel_hokomfort = dplyr::case_when(
      comfortable_temp_1e_end <= 3 ~ 1L,
      comfortable_temp_1e_end >= 5 ~ 0L,
      TRUE ~ NA_integer_
    ),
    
    jel_tobbletruha = dplyr::case_when(
      extra_clothes_need_2g_end >= 5 ~ 1L,
      extra_clothes_need_2g_end <= 3 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

# 4. A három alapdimenzió átfedése
alap_597 <- adat_597 |>
  dplyr::select(
    jel_jovedelem,
    jel_penzugy,
    jel_energia
  )

adat_597$n_ismert <- rowSums(
  !is.na(alap_597)
)

adat_597$n_hatrany <- rowSums(
  alap_597,
  na.rm = TRUE
)

adat_597$teljes_harom <- (
  adat_597$n_ismert == 3
)

cat("\n--- EGYES HÁTRÁNYJELZÉSEK ---\n")

for (v in c(
  "jel_jovedelem",
  "jel_penzugy",
  "jel_energia",
  "jel_hokomfort",
  "jel_tobbletruha"
)) {
  cat("\n", v, "\n")
  print(table(
    adat_597[[v]],
    useNA = "always"
  ))
}

cat("\n--- HÁROM ALAPDIMENZIÓ LEFEDETTSÉGE ---\n")

print(
  table(adat_597$n_ismert)
)

# 5. Hátrányok halmozódása – teljes adatokon
cat("\n--- HALMOZÓDÓ HÁTRÁNYOK ---\n")

print(
  adat_597 |>
    dplyr::filter(teljes_harom) |>
    dplyr::count(
      n_hatrany,
      name = "haztartas"
    ) |>
    dplyr::mutate(
      arany_pct = round(
        100 * haztartas / sum(haztartas),
        1
      )
    )
)

# 6. Melyik dimenziókombináció fordul elő?
cat("\n--- HÁTRÁNYOK KONKRÉT KOMBINÁCIÓI ---\n")

print(
  adat_597 |>
    dplyr::filter(teljes_harom) |>
    dplyr::count(
      jel_jovedelem,
      jel_penzugy,
      jel_energia,
      name = "haztartas"
    ) |>
    dplyr::arrange(
      dplyr::desc(haztartas)
    ),
  n = Inf
)

# 7. Rejtett energia-megfizethetőségi probléma
# Medián feletti jövedelem és kedvező
# szubjektív pénzügyi helyzet mellett

rejtett_597 <- adat_597 |>
  dplyr::filter(
    jel_jovedelem == 0,
    jel_penzugy == 0
  ) |>
  dplyr::mutate(
    energia_problemaval =
      jel_energia == 1,
    
    komfort_problemaval =
      jel_hokomfort == 1,
    
    ruhazati_alkalmazkodassal =
      jel_tobbletruha == 1
  )

cat("\n--- KEDVEZŐ JÖVEDELMŰ ÉS PÉNZÜGYI HELYZETŰ HÁZTARTÁSOK ---\n")

print(
  rejtett_597 |>
    dplyr::summarise(
      haztartas = dplyr::n(),
      
      energia_valasz =
        sum(!is.na(jel_energia)),
      
      energia_nehezseg =
        sum(energia_problemaval, na.rm = TRUE),
      
      komfort_valasz =
        sum(!is.na(jel_hokomfort)),
      
      komfort_nehezseg =
        sum(komfort_problemaval, na.rm = TRUE),
      
      tobbletruha_valasz =
        sum(!is.na(jel_tobbletruha)),
      
      kenyszeru_tobbletruha =
        sum(ruhazati_alkalmazkodassal, na.rm = TRUE)
    )
)

cat("\n--- REJTETT ENERGIA-MEGFIZETHETŐSÉGI ESETEK ---\n")

print(
  rejtett_597 |>
    dplyr::filter(energia_problemaval %in% TRUE) |>
    dplyr::select(
      homeid,
      income_band,
      penzugyek,
      affordable_energy_4b_end,
      jel_hokomfort,
      jel_tobbletruha
    ),
  n = Inf
)

# 8. Mentés
saveRDS(
  list(
    adat = adat_597,
    rejtett = rejtett_597
  ),
  "IDEAL_serulekenysegi_atfedes_597.rds"
)











# 597. R-lépés – Folytatás a kiírási hiba után

library(dplyr)

stopifnot(
  exists("adat_597"),
  nrow(adat_597) == 145,
  !anyDuplicated(adat_597$homeid)
)

# 1. A három hátrány konkrét kombinációi

cat("\n--- HÁTRÁNYOK KOMBINÁCIÓI ---\n")

kombinaciok_597 <- adat_597 |>
  filter(teljes_harom) |>
  count(
    jel_jovedelem,
    jel_penzugy,
    jel_energia,
    name = "haztartas"
  ) |>
  arrange(desc(haztartas))

print(
  as.data.frame(kombinaciok_597),
  row.names = FALSE
)

# 2. Kedvező jövedelmi és pénzügyi
# helyzetű háztartások

rejtett_597 <- adat_597 |>
  filter(
    jel_jovedelem == 0,
    jel_penzugy == 0
  )

cat("\n--- KEDVEZŐ ANYAGI HELYZETŰ CSOPORT ---\n")

print(
  rejtett_597 |>
    summarise(
      osszes = n(),
      
      energia_ismert =
        sum(!is.na(jel_energia)),
      
      energia_nehezseg =
        sum(jel_energia == 1, na.rm = TRUE),
      
      hokomfort_ismert =
        sum(!is.na(jel_hokomfort)),
      
      hokomfort_nehezseg =
        sum(jel_hokomfort == 1, na.rm = TRUE),
      
      tobbletruha_ismert =
        sum(!is.na(jel_tobbletruha)),
      
      kenyszeru_tobbletruha =
        sum(jel_tobbletruha == 1, na.rm = TRUE)
    )
)

# 3. Azon háztartások, amelyeknél
# legalább egy energiasérülékenységi
# jelzés megjelenik

rejtett_597 <- rejtett_597 |>
  mutate(
    energiajelzesek_szama = rowSums(
      cbind(
        jel_energia,
        jel_hokomfort,
        jel_tobbletruha
      ),
      na.rm = TRUE
    ),
    energiaadatok_szama = rowSums(
      !is.na(cbind(
        jel_energia,
        jel_hokomfort,
        jel_tobbletruha
      ))
    )
  )

cat("\n--- REJTETT ENERGIASÉRÜLÉKENYSÉGI ESETEK ---\n")

print(
  as.data.frame(
    rejtett_597 |>
      filter(energiajelzesek_szama > 0) |>
      select(
        homeid,
        income_band,
        penzugyek,
        jel_energia,
        jel_hokomfort,
        jel_tobbletruha,
        energiajelzesek_szama
      )
  ),
  row.names = FALSE
)

# 4. Összesítés: mennyi információnk van?

cat("\n--- ENERGIAJELZÉSEK SZÁMA ---\n")

print(
  as.data.frame(
    rejtett_597 |>
      count(
        energiaadatok_szama,
        energiajelzesek_szama,
        name = "haztartas"
      ) |>
      arrange(
        energiaadatok_szama,
        energiajelzesek_szama
      )
  ),
  row.names = FALSE
)

# 5. Eredmények mentése

saveRDS(
  list(
    adat = adat_597,
    kombinaciok = kombinaciok_597,
    rejtett = rejtett_597
  ),
  "IDEAL_serulekenysegi_atfedes_597.rds"
)









# 598. R-lépés – Nyers válaszok ellenőrzése

library(dplyr)

valtozok_598 <- c(
  "finances_managing_1d_initial",
  "affordable_energy_4b_end",
  "finances_energy_1d_end",
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end",
  "extra_clothes_choice_2g_end",
  "damp_probs_1d_end"
)

stopifnot(all(
  valtozok_598 %in% names(survey_responses)
))

# Eredeti kérdőíves sorok, háztartási azonosítóval
nyers_598 <- survey_responses |>
  mutate(
    homeid_598 = azonosit_594(homeid)
  ) |>
  filter(
    homeid_598 %in% klaszter_id_596
  )

# Válaszok tisztítása a korábbi szabállyal
for (v in valtozok_598) {
  x <- trimws(as.character(nyers_598[[v]]))
  x[!ervenyes_594(x)] <- NA_character_
  nyers_598[[v]] <- x
}

# Hány kérdőíves rekord van háztartásonként?
cat("\n--- HÁZTARTÁSONKÉNTI REKORDSZÁM ---\n")

rekordok_598 <- nyers_598 |>
  count(homeid_598, name = "rekordok")

print(
  as.data.frame(
    rekordok_598 |>
      count(rekordok, name = "haztartasok")
  ),
  row.names = FALSE
)

# Kérdésenként megvizsgáljuk az eltérő válaszokat
ellenorzes_598 <- bind_rows(
  lapply(valtozok_598, function(v) {
    
    nyers_598 |>
      transmute(
        homeid = homeid_598,
        valasz = .data[[v]]
      ) |>
      group_by(homeid) |>
      summarise(
        n_eltero = n_distinct(
          valasz,
          na.rm = TRUE
        ),
        
        valaszok = paste(
          unique(valasz[!is.na(valasz)]),
          collapse = " | "
        ),
        
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        .before = 1
      )
  })
)

cat("\n--- ELTÉRŐ VÁLASZOK SZÁMA ---\n")

print(
  as.data.frame(
    ellenorzes_598 |>
      group_by(valtozo) |>
      summarise(
        erintett_haztartas =
          sum(n_eltero > 1),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

cat("\n--- ELTÉRŐ VÁLASZOK RÉSZLETESEN ---\n")

print(
  as.data.frame(
    ellenorzes_598 |>
      filter(n_eltero > 1) |>
      arrange(valtozo, homeid)
  ),
  row.names = FALSE
)

# A három legérdekesebb, rejtett
# sérülékenységet jelző háztartás

cat("\n--- KIEMELT HÁZTARTÁSOK NYERS VÁLASZAI ---\n")

kiemelt_598 <- nyers_598 |>
  filter(
    homeid_598 %in% c(
      "home122",
      "home160",
      "home164"
    )
  ) |>
  select(
    homeid_598,
    all_of(valtozok_598)
  )

print(
  as.data.frame(kiemelt_598),
  row.names = FALSE
)

# Mentés
saveRDS(
  list(
    rekordok = rekordok_598,
    ellenorzes = ellenorzes_598,
    kiemelt = kiemelt_598
  ),
  "IDEAL_valaszellenorzes_598.rds"
)


















# 599. R-lépés – Háztartási válaszok
# aggregálási lehetőségeinek ellenőrzése

library(dplyr)

# 1. Megnézzük, milyen azonosítóink vannak
azonosito_oszlopok_599 <- grep(
  "respond|person|participant|survey|interview|record|date|time|^homeid$",
  names(survey_responses),
  ignore.case = TRUE,
  value = TRUE
)

cat("\n--- AZONOSÍTÓ JELLEGŰ OSZLOPOK ---\n")
print(azonosito_oszlopok_599)

# 2. A kiemelt, eltérő válaszú háztartások
erintett_599 <- c(
  "home123", "home151",
  "home230", "home253"
)

# 3. Hat fontos, hétfokú Likert-változó
valtozok_599 <- c(
  "affordable_energy_4b_end",
  "finances_energy_1d_end",
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end",
  "extra_clothes_choice_2g_end",
  "damp_probs_1d_end"
)

# 4. Az 1–7 közötti értékek kiolvasása
likert_szam_599 <- function(x) {
  z <- trimws(as.character(x))
  
  jo <- !is.na(z) & grepl(
    "^[1-7]($|[^0-9])", z
  )
  
  eredmeny <- rep(NA_real_, length(z))
  
  eredmeny[jo] <- as.numeric(
    substr(z[jo], 1, 1)
  )
  
  eredmeny
}

adat_599 <- survey_responses |>
  mutate(
    homeid = azonosit_594(homeid)
  ) |>
  filter(
    homeid %in% klaszter_id_596
  )

for (v in valtozok_599) {
  adat_599[[v]] <- likert_szam_599(
    adat_599[[v]]
  )
}

# 5. Kérdésenként háztartási átlag,
# minimum, maximum és válaszszám

osszesites_599 <- bind_rows(
  lapply(valtozok_599, function(v) {
    
    adat_599 |>
      group_by(homeid) |>
      summarise(
        n_valasz = sum(!is.na(.data[[v]])),
        
        atlag = if (
          all(is.na(.data[[v]]))
        ) NA_real_ else
          mean(.data[[v]], na.rm = TRUE),
        
        minimum = if (
          all(is.na(.data[[v]]))
        ) NA_real_ else
          min(.data[[v]], na.rm = TRUE),
        
        maximum = if (
          all(is.na(.data[[v]]))
        ) NA_real_ else
          max(.data[[v]], na.rm = TRUE),
        
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        elteres = maximum - minimum,
        .before = 1
      )
  })
)

# 6. Mennyivel nő a használható lefedettség?
cat("\n--- LEFEDETTSÉG AZ ÖSSZESÍTÉS UTÁN ---\n")

print(
  as.data.frame(
    osszesites_599 |>
      group_by(valtozo) |>
      summarise(
        ervenyes_haztartas =
          sum(!is.na(atlag)),
        
        tobb_ervenyes_valasz =
          sum(n_valasz > 1),
        
        eltero_valasz =
          sum(elteres > 0, na.rm = TRUE),
        
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 7. A négy problémás háztartás
# válaszainak összehasonlítása

cat("\n--- ELTÉRŐ VÁLASZÚ HÁZTARTÁSOK ---\n")

print(
  as.data.frame(
    osszesites_599 |>
      filter(
        homeid %in% erintett_599,
        n_valasz > 1
      ) |>
      arrange(homeid, valtozo)
  ),
  row.names = FALSE
)

# 8. Ellenőrizzük, hogy az átlag
# eltakarhat-e jelentős eltéréseket

cat("\n--- VÁLASZKÜLÖNBSÉGEK MÉRETE ---\n")

print(
  as.data.frame(
    osszesites_599 |>
      filter(n_valasz > 1) |>
      mutate(
        kulonbseg = case_when(
          elteres == 0 ~ "0 - egyező",
          elteres <= 2 ~ "1-2 pont",
          elteres <= 4 ~ "3-4 pont",
          elteres > 4 ~ "5-6 pont",
          TRUE ~ "Ismeretlen"
        )
      ) |>
      count(
        valtozo,
        kulonbseg,
        name = "haztartas"
      )
  ),
  row.names = FALSE
)

# 9. Az eredmények mentése
saveRDS(
  osszesites_599,
  "IDEAL_haztartasi_valaszaggregalas_599.rds"
)









# 600. R-lépés – Többválaszos háztartások
# és személyazonosítók ellenőrzése

library(dplyr)

stopifnot(
  exists("adat_599"),
  exists("valtozok_599"),
  "personid" %in% names(adat_599)
)

# 1. Személyek és rekordok száma háztartásonként

szemelyek_600 <- adat_599 |>
  group_by(homeid) |>
  summarise(
    rekordok = n(),
    szemelyek = n_distinct(
      personid,
      na.rm = TRUE
    ),
    hianyzo_personid = sum(is.na(personid)),
    .groups = "drop"
  )

cat("\n--- REKORDOK ÉS SZEMÉLYEK ---\n")

print(
  as.data.frame(
    szemelyek_600 |>
      count(
        rekordok,
        szemelyek,
        name = "haztartasok"
      )
  ),
  row.names = FALSE
)

# 2. A négy eltérő válaszú háztartás

cat("\n--- A NÉGY ÉRINTETT HÁZTARTÁS ---\n")

print(
  as.data.frame(
    adat_599 |>
      filter(homeid %in% erintett_599) |>
      select(
        homeid,
        personid,
        all_of(valtozok_599)
      ) |>
      arrange(homeid, personid)
  ),
  row.names = FALSE
)

# 3. Kérdésenként és személyenként
# megvizsgáljuk az ismétlődő válaszokat

szemely_valaszok_600 <- bind_rows(
  lapply(valtozok_599, function(v) {
    
    adat_599 |>
      group_by(homeid, personid) |>
      summarise(
        rekordok = n(),
        ervenyes_valaszok =
          sum(!is.na(.data[[v]])),
        kulonbozo_valaszok =
          n_distinct(
            .data[[v]],
            na.rm = TRUE
          ),
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        .before = 1
      )
  })
)

cat("\n--- UGYANAZ A SZEMÉLY ADOTT-E ELTÉRŐ VÁLASZOKAT? ---\n")

print(
  as.data.frame(
    szemely_valaszok_600 |>
      filter(kulonbozo_valaszok > 1) |>
      arrange(valtozo, homeid)
  ),
  row.names = FALSE
)

# 4. Az érintett háztartásokban
# hány személy válaszolt kérdésenként?

cat("\n--- ÉRVÉNYES VÁLASZADÓK SZÁMA ---\n")

print(
  as.data.frame(
    szemely_valaszok_600 |>
      filter(
        homeid %in% erintett_599,
        ervenyes_valaszok > 0
      ) |>
      group_by(homeid, valtozo) |>
      summarise(
        valaszado_szemelyek = n(),
        .groups = "drop"
      ) |>
      arrange(homeid, valtozo)
  ),
  row.names = FALSE
)

# 5. Mentés

saveRDS(
  list(
    haztartasok = szemelyek_600,
    szemely_valaszok = szemely_valaszok_600
  ),
  "IDEAL_szemelyszintu_ellenorzes_600.rds"
)
