# Az eredeti munkanapló (harmadik ideal3.R) 6. része, 50291–63633. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").

# 649. R-lépés
# Fordított klaszterezés végleges lezárása

library(dplyr)

stopifnot(
  exists("forditott_adat_648"),
  exists("profil_648"),
  exists("tarsadalmi_648"),
  exists("sil_forditott_647"),
  exists("hc_forditott_647")
)

# 1. Háztartásszámok és adatlefedettség

lefedettseg_649 <- forditott_adat_648 |>
  group_by(S_k4) |>
  summarise(
    n = n(),
    n_fogyasztas = sum(!is.na(atlag_W)),
    lefedettseg_pct = round(
      100 * n_fogyasztas / n, 2
    ),
    .groups = "drop"
  )

cat("\n--- VÉGLEGES MINTA ÉS LEFEDETTSÉG ---\n")
print(as.data.frame(lefedettseg_649),
      row.names = FALSE)

# 2. Feltáró különbségvizsgálatok

valtozok_649 <- c(
  "atlag_W",
  "gaz_5C_kWh",
  "belteri_hom_C"
)

tesztek_649 <- bind_rows(
  lapply(valtozok_649, function(v) {
    
    d <- forditott_adat_648 |>
      filter(
        !is.na(.data[[v]]),
        !is.na(S_k4)
      )
    
    teszt <- kruskal.test(
      d[[v]],
      as.factor(d$S_k4)
    )
    
    data.frame(
      valtozo = v,
      n = nrow(d),
      H = unname(teszt$statistic),
      df = unname(teszt$parameter),
      p = teszt$p.value
    )
  })
) |>
  mutate(
    p_Holm = p.adjust(p, method = "holm")
  )

cat("\n--- FELTÁRÓ KRUSKAL–WALLIS-PRÓBÁK ---\n")

print(
  as.data.frame(tesztek_649),
  row.names = FALSE,
  digits = 4
)

# 3. Végleges leíró táblázat

tarsadalmi_649 <- tarsadalmi_648 |>
  rename(klaszter = S_k4)

fogyasztas_649 <- profil_648 |>
  filter(megoldas == "S_k4") |>
  select(
    klaszter,
    n_fogyasztas,
    villany_W,
    gaz_5C_kWh,
    hom_C,
    hideg_orak_pct,
    hom_18_alatt_db,
    hom_18_alatt_pct
  )

vegleges_tabla_649 <- tarsadalmi_649 |>
  left_join(
    fogyasztas_649,
    by = "klaszter"
  ) |>
  left_join(
    lefedettseg_649 |>
      transmute(
        klaszter = S_k4,
        lefedettseg_pct
      ),
    by = "klaszter"
  )

cat("\n--- VÉGLEGES FORDÍTOTT KLASZTERPROFIL ---\n")

print(
  as.data.frame(vegleges_tabla_649),
  row.names = FALSE
)

# 4. Archiválás

forditott_vegleges_649 <- list(
  besorolasok = forditott_adat_648 |>
    select(homeid, S_k3, S_k4),
  
  klaszterszamok = sil_forditott_647,
  tarsadalmi_profil = tarsadalmi_648,
  fogyasztasi_profil = profil_648,
  vegleges_tabla = vegleges_tabla_649,
  lefedettseg = lefedettseg_649,
  kulonbsegvizsgalatok = tesztek_649,
  hierarchia = hc_forditott_647
)

saveRDS(
  forditott_vegleges_649,
  "IDEAL_forditott_klaszter_vegleges_649.rds"
)

write.csv2(
  vegleges_tabla_649,
  "IDEAL_forditott_klaszter_leiro_649.csv",
  row.names = FALSE
)

write.csv2(
  tesztek_649,
  "IDEAL_forditott_klaszter_tesztek_649.csv",
  row.names = FALSE
)

# 5. Visszaellenőrzés

ellenorzes_649 <- readRDS(
  "IDEAL_forditott_klaszter_vegleges_649.rds"
)

stopifnot(
  nrow(ellenorzes_649$besorolasok) == 172,
  sum(ellenorzes_649$vegleges_tabla$n) == 172,
  sum(
    ellenorzes_649$vegleges_tabla$n_fogyasztas
  ) == 103
)

cat("\nA fordított klaszterezés archiválása sikeres.\n")







# 650. R-lépés
# GAMM: az idősoros adatforrások feltérképezése

library(dplyr)

jeloltek_650 <- c(
  "hom_nyers_566",
  "winter_temperature",
  "winter_temperature_hourly",
  "winter_temperature_home_stats",
  "weather_edinburgh_244",
  "daily_weather_248",
  "gaz_teljes",
  "gaz_teljes_lefedettseg",
  "gamm_adat_110",
  "napi_111",
  "indexek_612",
  "lakas_615"
)

eredmenyek_650 <- list()

for (nm in jeloltek_650) {
  
  cat("\n----------------------------------\n")
  cat("OBJEKTUM:", nm, "\n")
  
  if (!exists(nm, envir = .GlobalEnv)) {
    cat("Nem található.\n")
    next
  }
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat(
    "Típus:",
    paste(class(x), collapse = "/"),
    "\n"
  )
  
  if (!is.data.frame(x)) next
  
  cat(
    "Méret:",
    nrow(x), "x", ncol(x), "\n"
  )
  
  cat("Változók:\n")
  print(names(x))
  
  n_home <- if ("homeid" %in% names(x)) {
    n_distinct(x$homeid, na.rm = TRUE)
  } else {
    NA_integer_
  }
  
  cat("Háztartások:", n_home, "\n")
  
  # Lehetséges időváltozók
  
  ido_nevek <- names(x)[
    grepl(
      "date|time|datum|hour|timestamp|nap$|ido",
      names(x),
      ignore.case = TRUE
    )
  ]
  
  if (length(ido_nevek) > 0) {
    
    cat("Időváltozók:\n")
    
    for (v in ido_nevek) {
      
      z <- x[[v]]
      
      cat(
        v,
        "| típus:",
        paste(class(z), collapse = "/"),
        "| példák:",
        paste(
          head(unique(as.character(z)), 3),
          collapse = ", "
        ),
        "\n"
      )
    }
  }
  
  eredmenyek_650[[nm]] <- data.frame(
    objektum = nm,
    sorok = nrow(x),
    oszlopok = ncol(x),
    haztartasok = n_home
  )
}

cat("\n--- ÖSSZEFOGLALÓ ---\n")

osszefoglalo_650 <- bind_rows(
  eredmenyek_650
)

print(
  as.data.frame(osszefoglalo_650),
  row.names = FALSE
)

# További releváns objektumok keresése

cat("\n--- TOVÁBBI LEHETSÉGES OBJEKTUMOK ---\n")

osszes_nev_650 <- ls(
  envir = .GlobalEnv
)

tovabbi_650 <- osszes_nev_650[
  grepl(
    "weather|temperature|gamm|^gaz_|^hom_|^napi_|belteri",
    osszes_nev_650,
    ignore.case = TRUE
  )
]

print(head(tovabbi_650, 80))

# Archiválás

saveRDS(
  list(
    adatforrasok = osszefoglalo_650,
    tovabbi_jeloltek = tovabbi_650
  ),
  "IDEAL_GAMM_adatforrasok_650.rds"
)





# 651. R-lépés
# GAMM: időbeli lefedettség és további adatforrások

library(dplyr)

stopifnot(
  exists("winter_temperature_hourly"),
  exists("winter_temperature")
)

# 1. Meglévő hőmérsékleti állományok időhatárai

cat("\n--- IDŐBELI HATÁROK ---\n")

for (nm in c(
  "winter_temperature",
  "winter_temperature_hourly",
  "hom_nyers_566"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\n", nm, "\n")
  cat("Első mérés:", as.character(
    min(x$datetime, na.rm = TRUE)
  ), "\n")
  cat("Utolsó mérés:", as.character(
    max(x$datetime, na.rm = TRUE)
  ), "\n")
  cat("Háztartások:", n_distinct(x$homeid), "\n")
}

# 2. Havi lefedettség az órás állományban

havi_651 <- winter_temperature_hourly |>
  filter(
    !is.na(homeid),
    !is.na(datetime),
    !is.na(temperature_C)
  ) |>
  distinct(homeid, datetime, .keep_all = TRUE) |>
  mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  count(honap, homeid, name = "orak") |>
  group_by(honap) |>
  summarise(
    haztartasok = n(),
    osszes_oras_meres = sum(orak),
    median_orak_haztartasonkent = median(orak),
    minimum_orak = min(orak),
    maximum_orak = max(orak),
    .groups = "drop"
  ) |>
  arrange(honap)

cat("\n--- HAVI LEFEDETTSÉG ---\n")
print(
  as.data.frame(havi_651),
  row.names = FALSE
)

# 3. További beltéri és kültéri
# hőmérsékleti objektumok keresése

cat("\n--- POTENCIÁLIS IDŐSOROS OBJEKTUMOK ---\n")

mintazat_651 <- paste(
  c(
    "temperature",
    "weather",
    "idojar",
    "időjár",
    "outdoor",
    "kulso",
    "külső",
    "kinti",
    "meteo",
    "^hom_",
    "^belteri",
    "sensor",
    "szenzor"
  ),
  collapse = "|"
)

nevek_651 <- grep(
  mintazat_651,
  ls(envir = .GlobalEnv),
  value = TRUE,
  ignore.case = TRUE
)

metadata_651 <- bind_rows(
  lapply(nevek_651, function(nm) {
    
    x <- get(nm, envir = .GlobalEnv)
    
    if (!is.data.frame(x)) return(NULL)
    
    ido <- names(x)[
      vapply(
        x,
        function(z) inherits(z, "POSIXt") ||
          inherits(z, "Date"),
        logical(1)
      )
    ]
    
    ido_nev <- if (length(ido)) ido[1] else NA_character_
    
    kezdet <- veg <- NA_character_
    
    if (length(ido) &&
        any(!is.na(x[[ido[1]]]))) {
      
      kezdet <- as.character(
        min(x[[ido[1]]], na.rm = TRUE)
      )
      
      veg <- as.character(
        max(x[[ido[1]]], na.rm = TRUE)
      )
    }
    
    data.frame(
      objektum = nm,
      sorok = nrow(x),
      haztartasok = if ("homeid" %in% names(x)) {
        n_distinct(x$homeid, na.rm = TRUE)
      } else {
        NA_integer_
      },
      idovaltozo = ido_nev,
      kezdet = kezdet,
      veg = veg
    )
  })
)

cat("\n--- TALÁLT ADATÁLLOMÁNYOK ---\n")

print(
  as.data.frame(
    metadata_651 |>
      arrange(desc(sorok)) |>
      head(60)
  ),
  row.names = FALSE
)

# 4. Kültéri időjárási adatforrások
# változóneveinek megtekintése

idojaras_nevek_651 <- grep(
  "weather|idojar|időjár|outdoor|kulso|külső|kinti|meteo",
  ls(envir = .GlobalEnv),
  value = TRUE,
  ignore.case = TRUE
)

cat("\n--- IDŐJÁRÁSI OBJEKTUMOK ---\n")

if (length(idojaras_nevek_651) == 0) {
  cat("Nem található név alapján időjárási objektum.\n")
} else {
  
  for (nm in head(idojaras_nevek_651, 30)) {
    
    cat("\n", nm, "\n")
    
    x <- get(nm, envir = .GlobalEnv)
    
    if (is.data.frame(x)) {
      print(names(x))
    } else {
      cat(
        "Típus:",
        paste(class(x), collapse = "/"),
        "\n"
      )
    }
  }
}

# 5. Az aktuális munkamappa és adatfájlok

cat("\n--- AKTUÁLIS MUNKAMAPPA ---\n")
print(getwd())

cat("\n--- LEHETSÉGES NYERS ADATFÁJLOK ---\n")

fajlok_651 <- list.files(
  path = ".",
  recursive = FALSE,
  full.names = FALSE
)

print(
  head(
    fajlok_651[
      grepl(
        "temp|weather|climate|sensor|ideal|data|csv",
        fajlok_651,
        ignore.case = TRUE
      )
    ],
    60
  )
)

# 6. Eredmények mentése

saveRDS(
  list(
    havi_lefedettseg = havi_651,
    objektumok = metadata_651,
    idojaras_jeloltek = idojaras_nevek_651,
    munkamappa_fajlok = fajlok_651
  ),
  "IDEAL_GAMM_lefedettseg_651.rds"
)




# 652. R-lépés
# Hosszabb hőmérsékleti idősorok és
# területi időjárási adatforrások ellenőrzése

library(dplyr)

# 1. Kulcsfontosságú adatforrások szerkezete

jeloltek_652 <- c(
  "temperature_coverage",
  "temperature_inventory",
  "winter_temperature_homes",
  "temperature_rooms_by_home",
  "main_sensor_coverage",
  "weather_hourly_545",
  "weather_regions_549",
  "weather_locations_549",
  "gaz_idojaras_550"
)

for (nm in jeloltek_652) {
  
  cat("\n============================\n")
  cat("OBJEKTUM:", nm, "\n")
  cat("============================\n")
  
  if (!exists(nm, envir = .GlobalEnv)) {
    cat("Nem található.\n")
    next
  }
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("Típus:", paste(class(x), collapse = "/"), "\n")
  
  if (!is.data.frame(x)) next
  
  cat("Méret:", nrow(x), "x", ncol(x), "\n")
  cat("Változók:\n")
  print(names(x))
  
  cat("Első három rekord:\n")
  print(utils::head(x, 3))
}

# 2. Hőmérsékleti lefedettség időhatárai

cat("\n--- HŐMÉRSÉKLETI LEFEDETTSÉG ---\n")

if (exists("temperature_coverage")) {
  
  tc <- temperature_coverage
  
  cat(
    "Háztartások:",
    n_distinct(tc$homeid),
    "\n"
  )
  
  for (v in intersect(
    c("first_datetime", "last_datetime"),
    names(tc)
  )) {
    
    z <- tc[[v]]
    z <- z[!is.na(z)]
    
    cat(
      v, ":",
      as.character(min(z)), "–",
      as.character(max(z)),
      "\n"
    )
  }
}

# 3. Időjárási időszakok és területek

cat("\n--- IDŐJÁRÁSI ADATOK ---\n")

for (nm in c(
  "weather_hourly_545",
  "weather_regions_549"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  ido <- intersect(
    c("datetime", "datum"),
    names(x)
  )
  
  if (length(ido) > 0) {
    
    z <- x[[ido[1]]]
    
    cat(
      nm, ":",
      as.character(min(z, na.rm = TRUE)),
      "–",
      as.character(max(z, na.rm = TRUE)),
      "\n"
    )
  }
  
  if ("location" %in% names(x)) {
    
    cat("Területek és rekordszámok:\n")
    print(table(x$location, useNA = "ifany"))
  }
  
  if ("outdoor_temp_C" %in% names(x)) {
    
    cat(
      "Hiányzó kültéri hőmérsékletek:",
      sum(is.na(x$outdoor_temp_C)),
      "\n"
    )
  }
}

# 4. Meglévő nyers fájlokhoz kapcsolódó
# útvonal- és fájllista objektumok

cat("\n--- FÁJL- ÉS ÚTVONALOBJEKTUMOK ---\n")

obj_nevek_652 <- grep(
  "temperat|sensor|szenzor|mappa|fajl|files|path|raw|idojar|weather",
  ls(envir = .GlobalEnv),
  value = TRUE,
  ignore.case = TRUE
)

for (nm in obj_nevek_652) {
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (is.character(x)) {
    
    cat(
      "\n", nm,
      "| elemszám:", length(x),
      "\n"
    )
    
    print(head(x, 5))
    
  } else if (is.list(x) && !is.data.frame(x)) {
    
    cat(
      "\n", nm,
      "| listaelemek:", length(x),
      "\n"
    )
    
    print(head(names(x), 10))
  }
}

# 5. A munkamappa közvetlen almappái

cat("\n--- ALMAPPÁK ---\n")

print(
  list.dirs(
    path = getwd(),
    recursive = FALSE,
    full.names = FALSE
  )
)

# 6. Összefoglaló mentése

saveRDS(
  list(
    objektumnevek = obj_nevek_652,
    idojaras_nevek = c(
      "weather_hourly_545",
      "weather_regions_549"
    )
  ),
  "IDEAL_GAMM_adatforras_feltaras_652.rds"
)



# 653. R-lépés
# GAMM: eredeti hőmérsékleti fájlok és
# hosszabb időbeli lefedettség

library(dplyr)

stopifnot(
  exists("temperature_inventory"),
  exists("temperature_coverage"),
  exists("temperature_rooms_by_home")
)

# 1. Fájlok elérhetősége

fajlok_653 <- temperature_inventory |>
  mutate(
    letezik = file.exists(file),
    kiterjesztes = tools::file_ext(filename)
  )

cat("\n--- FÁJLOK ELÉRHETŐSÉGE ---\n")

cat("Összes fájl:", nrow(fajlok_653), "\n")
cat("Elérhető fájlok:", sum(fajlok_653$letezik), "\n")

cat(
  "Elérhető fájllal rendelkező háztartások:",
  n_distinct(fajlok_653$homeid[fajlok_653$letezik]),
  "\n"
)

cat("\nFájlformátumok:\n")
print(table(fajlok_653$kiterjesztes))

# 2. Egy valóban elérhető fájl ellenőrzése

cat("\n--- MINTAFÁJL ---\n")

elso_653 <- which(fajlok_653$letezik)[1]

if (!is.na(elso_653)) {
  
  mintafajl_653 <- fajlok_653$file[elso_653]
  
  cat("Fájlnév:\n")
  print(basename(mintafajl_653))
  
  cat("Teljes elérési út:\n")
  print(mintafajl_653)
  
  cat("Méret (MB):\n")
  print(round(
    file.info(mintafajl_653)$size / 1024^2,
    2
  ))
  
  ext_653 <- tolower(
    tools::file_ext(mintafajl_653)
  )
  
  if (ext_653 %in% c("csv", "txt", "tsv", "gz")) {
    
    cat("\nElső három sor:\n")
    
    con_653 <- if (ext_653 == "gz") {
      gzfile(mintafajl_653, open = "rt")
    } else {
      file(mintafajl_653, open = "rt")
    }
    
    tryCatch(
      print(substr(
        readLines(con_653, n = 3, warn = FALSE),
        1, 250
      )),
      error = function(e) {
        cat("Beolvasási hiba:", conditionMessage(e), "\n")
      },
      finally = close(con_653)
    )
  }
}

# 3. Szenzorok helyiségtípusai

cat("\n--- HELYISÉGTÍPUSOK ---\n")

print(
  sort(
    table(temperature_inventory$room_type),
    decreasing = TRUE
  )
)

cat("\n--- NAPPALIVAL ÉS HÁLÓVAL RENDELKEZŐ OTTHONOK ---\n")

print(
  temperature_rooms_by_home |>
    summarise(
      osszes = n(),
      nappali = sum(has_livingroom, na.rm = TRUE),
      haloszoba = sum(has_bedroom, na.rm = TRUE),
      mindketto = sum(
        has_livingroom & has_bedroom,
        na.rm = TRUE
      )
    )
)

# 4. Lehetséges lefedettség két fűtési szezonban
# Az időhatárok alapján, nem teljes adatminőségi szűrés

lefedettseg_653 <- temperature_coverage |>
  mutate(
    homeid = as.character(homeid),
    
    szezon_1617 =
      first_datetime <= as.POSIXct(
        "2017-02-28 23:00:00"
      ) &
      last_datetime >= as.POSIXct(
        "2016-11-01 00:00:00"
      ),
    
    szezon_1718 =
      first_datetime <= as.POSIXct(
        "2018-02-28 23:00:00"
      ) &
      last_datetime >= as.POSIXct(
        "2017-11-01 00:00:00"
      )
  ) |>
  group_by(homeid) |>
  summarise(
    van_1617 = any(szezon_1617, na.rm = TRUE),
    van_1718 = any(szezon_1718, na.rm = TRUE),
    
    max_orak = max(n_hourly_rows, na.rm = TRUE),
    max_napok = max(n_observed_days, na.rm = TRUE),
    
    .groups = "drop"
  )

cat("\n--- LEHETSÉGES SZEZONÁLIS MINTA ---\n")

print(
  lefedettseg_653 |>
    summarise(
      osszes_haztartas = n(),
      szezon_1617 = sum(van_1617),
      szezon_1718 = sum(van_1718),
      mindket_szezon = sum(van_1617 & van_1718),
      legalabb_egy = sum(van_1617 | van_1718)
    )
)

cat("\n--- MÉRÉSI HOSSZ HÁZTARTÁSONKÉNT ---\n")

print(summary(lefedettseg_653$max_napok))
print(summary(lefedettseg_653$max_orak))

# 5. Mentés

saveRDS(
  list(
    fajlok = fajlok_653,
    lefedettseg = lefedettseg_653
  ),
  "IDEAL_GAMM_nyers_fajlok_653.rds"
)







# 654. R-lépés – JAVÍTOTT VÁLTOZAT
# Teljes beltéri hőmérsékleti panel: 2016–2018

library(dplyr)

stopifnot(
  exists("temperature_inventory"),
  exists("temperature_coverage")
)

# 1. Szenzorok és mérési lefedettség

szenzorok_654 <- temperature_inventory |>
  left_join(
    temperature_coverage |>
      select(
        homeid, roomid,
        first_datetime, last_datetime,
        n_hourly_rows
      ),
    by = c("homeid", "roomid")
  ) |>
  mutate(
    room_priority = case_when(
      room_type == "livingroom" ~ 1L,
      room_type == "kitchenliving" ~ 2L,
      room_type == "bedroom" ~ 3L,
      TRUE ~ 4L
    ),
    letezik = file.exists(file)
  ) |>
  filter(
    letezik,
    !is.na(n_hourly_rows)
  )

# 2. Háztartásonként egy elsődleges szenzor
# Nappali előnyben; azon belül a leghosszabb mérés

valasztott_654 <- szenzorok_654 |>
  arrange(
    homeid,
    room_priority,
    desc(n_hourly_rows)
  ) |>
  group_by(homeid) |>
  slice(1) |>
  ungroup()

stopifnot(
  !anyDuplicated(valasztott_654$homeid)
)

cat("\n--- KIVÁLASZTOTT SZENZOROK ---\n")
cat("Háztartások:", nrow(valasztott_654), "\n")
print(table(valasztott_654$room_type))

# 3. Egy teljes szenzorfájl beolvasása

beolvas_654 <- function(i) {
  
  f <- valasztott_654$file[i]
  
  con <- gzfile(f, open = "rt")
  on.exit(close(con), add = TRUE)
  
  nyers <- read.csv(
    con,
    header = FALSE,
    col.names = c("ido_szoveg", "hom_tized"),
    stringsAsFactors = FALSE
  )
  
  data.frame(
    homeid = valasztott_654$homeid[i],
    roomid = valasztott_654$roomid[i],
    room_type = valasztott_654$room_type[i],
    
    datetime = as.POSIXct(
      nyers$ido_szoveg,
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"
    ),
    
    temperature_C =
      suppressWarnings(
        as.numeric(nyers$hom_tized) / 10
      )
  )
}

# 4. Teljes időszak beolvasása
# NINCS öt hónapos szűrés

reszek_654 <- lapply(
  seq_len(nrow(valasztott_654)),
  function(i) {
    tryCatch(
      beolvas_654(i),
      error = function(e) {
        message(
          "Hiba: ",
          valasztott_654$homeid[i],
          " – ",
          conditionMessage(e)
        )
        NULL
      }
    )
  }
)

panel_nyers_654 <- bind_rows(reszek_654)

# 5. Hibás mérési értékek kizárása

panel_654 <- panel_nyers_654 |>
  filter(
    !is.na(datetime),
    is.finite(temperature_C),
    between(temperature_C, 0, 45)
  ) |>
  arrange(homeid, datetime) |>
  distinct(
    homeid, datetime,
    .keep_all = TRUE
  )

# 6. Teljes panel összefoglalása

cat("\n--- TELJES HŐMÉRSÉKLETI PANEL ---\n")

cat("Órás rekordok:", nrow(panel_654), "\n")

cat(
  "Háztartások:",
  n_distinct(panel_654$homeid),
  "\n"
)

cat(
  "Első mérés:",
  as.character(min(panel_654$datetime)),
  "\n"
)

cat(
  "Utolsó mérés:",
  as.character(max(panel_654$datetime)),
  "\n"
)

print(summary(panel_654$temperature_C))

# 7. Havi lefedettség

havi_654 <- panel_654 |>
  mutate(
    honap = format(datetime, "%Y-%m")
  ) |>
  count(honap, homeid, name = "orak") |>
  group_by(honap) |>
  summarise(
    haztartasok = n(),
    osszes_oras_meres = sum(orak),
    median_orak = median(orak),
    legalabb_300_ora = sum(orak >= 300),
    legalabb_500_ora = sum(orak >= 500),
    .groups = "drop"
  ) |>
  arrange(honap)

cat("\n--- TELJES HAVI LEFEDETTSÉG ---\n")

print(
  as.data.frame(havi_654),
  row.names = FALSE
)

# 8. Háztartásonkénti lefedettség

haztartas_654 <- panel_654 |>
  group_by(homeid, room_type) |>
  summarise(
    orak = n(),
    napok = n_distinct(as.Date(datetime)),
    hom_median = median(temperature_C),
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LEFEDETTSÉG ---\n")

print(summary(haztartas_654$orak))
print(summary(haztartas_654$napok))

# 9. Archiválás

saveRDS(
  list(
    panel = panel_654,
    valasztott_szenzorok = valasztott_654,
    havi_lefedettseg = havi_654,
    haztartasi_lefedettseg = haztartas_654
  ),
  "IDEAL_GAMM_teljes_oras_panel_654.rds"
)

cat("\nA teljes órás panel mentése sikeres.\n")






# 655. R-lépés
# GAMM: kültéri időjárási források és
# háztartási területi kapcsolatok feltárása

library(dplyr)

cat("\n--- 1. IDŐJÁRÁSI FORRÁSOBJEKTUMOK ---\n")

forrasok_655 <- c(
  "weather_raw_545",
  "idojaras_fajlok_540",
  "idojaras_objektumok_543",
  "weather_url_545",
  "weather_hourly_545",
  "weather_regions_549",
  "weather_locations_549"
)

for (nm in forrasok_655) {
  
  cat("\nOBJEKTUM:", nm, "\n")
  
  if (!exists(nm, envir = .GlobalEnv)) {
    cat("Nem található.\n")
    next
  }
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat(
    "Osztály:",
    paste(class(x), collapse = "/"),
    "\n"
  )
  
  cat("Elemszám:", length(x), "\n")
  
  if (is.data.frame(x)) {
    
    cat("Méret:", nrow(x), "x", ncol(x), "\n")
    print(names(x))
    print(head(x, 3))
    
  } else if (is.character(x)) {
    
    print(head(x, 10))
    
    cat(
      "Létező helyi fájlok:",
      sum(file.exists(x)),
      "\n"
    )
    
  } else if (is.list(x)) {
    
    cat("Listaelemek:\n")
    print(head(names(x), 20))
    
    cat("Első elemek szerkezete:\n")
    
    for (j in head(seq_along(x), 3)) {
      
      y <- x[[j]]
      
      cat(
        j,
        "| típus:",
        paste(class(y), collapse = "/"),
        "| elemszám:",
        length(y),
        "\n"
      )
      
      if (is.data.frame(y)) {
        print(names(y))
        print(head(y, 2))
      }
    }
  }
}

# 2. A meglévő háztartás-terület kapcsolat

cat("\n--- 2. HÁZTARTÁSOK TERÜLETI BESOROLÁSA ---\n")

if (exists("gaz_idojaras_550")) {
  
  teruletek_655 <- gaz_idojaras_550 |>
    distinct(homeid, location)
  
  cat(
    "Területhez rendelt háztartások:",
    n_distinct(teruletek_655$homeid),
    "\n"
  )
  
  print(
    teruletek_655 |>
      count(location, name = "haztartasok")
  )
  
  cat(
    "Több területhez rendelt háztartások:",
    teruletek_655 |>
      count(homeid) |>
      filter(n > 1) |>
      nrow(),
    "\n"
  )
  
  if (exists("panel_654")) {
    
    cat(
      "Teljes beltéri mintával közös háztartások:",
      sum(
        unique(panel_654$homeid) %in%
          teruletek_655$homeid
      ),
      "\n"
    )
  }
}

# 3. További földrajzi változókat
# tartalmazó adatállományok keresése

cat("\n--- 3. TOVÁBBI TERÜLETI ADATFORRÁSOK ---\n")

objektumnevek_655 <- ls(envir = .GlobalEnv)

teruleti_jeloltek_655 <- list()

for (nm in objektumnevek_655) {
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!is.data.frame(x)) next
  if (!"homeid" %in% names(x)) next
  
  geo <- grep(
    "location|region|postcode|postal|latitude|longitude",
    names(x),
    ignore.case = TRUE,
    value = TRUE
  )
  
  if (length(geo) == 0) next
  
  teruleti_jeloltek_655[[nm]] <- data.frame(
    objektum = nm,
    haztartasok = n_distinct(
      x$homeid, na.rm = TRUE
    ),
    teruleti_valtozok = paste(
      geo, collapse = ", "
    )
  )
}

teruleti_jeloltek_655 <- bind_rows(
  teruleti_jeloltek_655
)

print(
  as.data.frame(teruleti_jeloltek_655),
  row.names = FALSE
)

# 4. Az eddigi időjárási lefedettség
# rövid ellenőrzése

cat("\n--- 4. KÜLTÉRI IDŐSOROK ---\n")

for (nm in c(
  "weather_hourly_545",
  "weather_regions_549"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  ido <- intersect(
    c("datetime", "datum"),
    names(x)
  )
  
  if (length(ido) == 0) next
  
  cat(
    nm, ":",
    as.character(min(x[[ido[1]]], na.rm = TRUE)),
    "–",
    as.character(max(x[[ido[1]]], na.rm = TRUE)),
    "\n"
  )
}

# 5. Mentés

saveRDS(
  list(
    teruleti_jeloltek = teruleti_jeloltek_655,
    teruleti_kapcsolat =
      if (exists("teruletek_655")) {
        teruletek_655
      } else NULL
  ),
  "IDEAL_GAMM_idojaras_forrasok_655.rds"
)






# 656. R-lépés
# GAMM: teljes időszakra kiterjedő
# regionális, órás kültéri hőmérséklet

library(dplyr)

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  install.packages("jsonlite")
}

stopifnot(
  exists("home_locations_548"),
  exists("weather_locations_549"),
  exists("panel_654")
)

# 1. Háztartások területi besorolása

home_geo_656 <- home_locations_548 |>
  select(homeid, location) |>
  mutate(
    homeid = as.character(homeid),
    location = trimws(as.character(location))
  ) |>
  distinct()

cat("\n--- HÁZTARTÁSOK TERÜLETI BESOROLÁSA ---\n")

print(
  home_geo_656 |>
    count(location, sort = TRUE)
)

cat(
  "Háztartások:",
  n_distinct(home_geo_656$homeid),
  "\n"
)

cat(
  "Hiányzó terület:",
  sum(
    is.na(home_geo_656$location) |
      home_geo_656$location == ""
  ),
  "\n"
)

# 2. Regionális koordináták

regiok_656 <- weather_locations_549 |>
  mutate(
    location = trimws(as.character(location))
  ) |>
  distinct(location, .keep_all = TRUE)

cat("\n--- REGIONÁLIS KOORDINÁTÁK ---\n")
print(regiok_656)

# 3. Ellenőrzés: minden háztartás
# pontosan egy ismert régióhoz tartozzon

hibas_656 <- home_geo_656 |>
  anti_join(regiok_656, by = "location")

dupla_656 <- home_geo_656 |>
  count(homeid) |>
  filter(n > 1)

if (
  nrow(hibas_656) > 0 ||
  nrow(dupla_656) > 0 ||
  anyNA(home_geo_656$location) ||
  any(home_geo_656$location == "")
) {
  print(hibas_656)
  print(dupla_656)
  stop("A területi hozzárendelést javítani kell.")
}

# 4. Azonos ERA5-forrás minden régióra

leker_656 <- function(i) {
  
  reg <- regiok_656[i, ]
  
  url <- paste0(
    "https://archive-api.open-meteo.com/v1/archive",
    "?latitude=", reg$latitude,
    "&longitude=", reg$longitude,
    "&start_date=2016-08-10",
    "&end_date=2018-06-30",
    "&hourly=temperature_2m",
    "&timezone=GMT",
    "&models=era5"
  )
  
  cat("\nLekérés:", reg$location, "\n")
  
  adat <- jsonlite::fromJSON(url)
  
  if (
    is.null(adat$hourly$time) ||
    is.null(adat$hourly$temperature_2m)
  ) {
    stop("Hiányos API-válasz: ", reg$location)
  }
  
  eredmeny <- data.frame(
    location = reg$location,
    datetime = as.POSIXct(
      adat$hourly$time,
      format = "%Y-%m-%dT%H:%M",
      tz = "UTC"
    ),
    outdoor_temp_C =
      as.numeric(adat$hourly$temperature_2m)
  )
  
  stopifnot(
    !anyNA(eredmeny$datetime),
    !anyDuplicated(eredmeny$datetime)
  )
  
  cat("Órás rekordok:", nrow(eredmeny), "\n")
  cat(
    "Hiányzó hőmérsékletek:",
    sum(is.na(eredmeny$outdoor_temp_C)),
    "\n"
  )
  
  eredmeny
}

# 5. Az öt régió lekérése

options(timeout = 120)

idojaras_reszek_656 <- lapply(
  seq_len(nrow(regiok_656)),
  function(i) {
    
    tryCatch(
      leker_656(i),
      error = function(e) {
        message(
          "Lekérési hiba: ",
          regiok_656$location[i],
          " – ",
          conditionMessage(e)
        )
        NULL
      }
    )
  }
)

idojaras_656 <- bind_rows(
  idojaras_reszek_656
)

# 6. Lekért időjárási adatok ellenőrzése

cat("\n--- REGIONÁLIS LEFEDETTSÉG ---\n")

ellenorzes_656 <- idojaras_656 |>
  group_by(location) |>
  summarise(
    orak = n(),
    elso = min(datetime),
    utolso = max(datetime),
    hianyzo = sum(is.na(outdoor_temp_C)),
    .groups = "drop"
  )

print(as.data.frame(ellenorzes_656))

cat(
  "\nLekért régiók:",
  n_distinct(idojaras_656$location),
  "/",
  nrow(regiok_656),
  "\n"
)

# 7. A 255 háztartásból hányhoz
# van lekért regionális idősor?

elerheto_regiok_656 <- unique(
  idojaras_656$location
)

cat(
  "Időjárással lefedhető háztartások:",
  sum(
    home_geo_656$location %in%
      elerheto_regiok_656
  ),
  "\n"
)

# 8. Mentés

saveRDS(
  list(
    idojaras = idojaras_656,
    haztartas_terulet = home_geo_656,
    regio_koordinatak = regiok_656,
    ellenorzes = ellenorzes_656
  ),
  "IDEAL_GAMM_teljes_idojaras_656.rds"
)

cat("\nA 656. lépés befejeződött.\n")





# 657. R-lépés
# A teljes órás GAMM-panel összeállítása
# Beltéri + regionális kültéri hőmérséklet

library(dplyr)

stopifnot(
  exists("panel_654"),
  exists("home_geo_656"),
  exists("idojaras_656")
)

# 1. Kapcsolókulcsok ellenőrzése

cat("\n--- KAPCSOLÓKULCSOK ---\n")

cat(
  "Beltéri rekordok:",
  nrow(panel_654), "\n"
)

cat(
  "Duplikált háztartás-időpontok:",
  sum(duplicated(
    panel_654[c("homeid", "datetime")]
  )), "\n"
)

cat(
  "Duplikált háztartás-régió kapcsolatok:",
  sum(duplicated(home_geo_656$homeid)),
  "\n"
)

cat(
  "Duplikált régió-időpontok:",
  sum(duplicated(
    idojaras_656[c("location", "datetime")]
  )), "\n"
)

stopifnot(
  !anyDuplicated(
    panel_654[c("homeid", "datetime")]
  ),
  !anyDuplicated(home_geo_656$homeid),
  !anyDuplicated(
    idojaras_656[c("location", "datetime")]
  )
)

# 2. Időzónák ellenőrzése

cat("\n--- IDŐZÓNÁK ---\n")

cat(
  "Beltéri:",
  attr(panel_654$datetime, "tzone"),
  "\n"
)

cat(
  "Kültéri:",
  attr(idojaras_656$datetime, "tzone"),
  "\n"
)

# Mindkét idősor UTC időpontokkal készült.
# A kapcsolás a tényleges POSIXct időpont alapján történik.

# 3. Háztartások területi besorolása

panel_geo_657 <- panel_654 |>
  left_join(
    home_geo_656,
    by = "homeid"
  )

stopifnot(
  nrow(panel_geo_657) == nrow(panel_654)
)

cat("\n--- TERÜLETI KAPCSOLÁS ---\n")

cat(
  "Hiányzó régió:",
  sum(is.na(panel_geo_657$location)),
  "\n"
)

# 4. Órás kültéri hőmérséklet hozzákapcsolása

gamm_panel_657 <- panel_geo_657 |>
  left_join(
    idojaras_656 |>
      select(
        location,
        datetime,
        outdoor_temp_C
      ),
    by = c("location", "datetime")
  ) |>
  arrange(homeid, datetime)

# 5. Kapcsolás ellenőrzése

cat("\n--- GAMM-PANEL ELLENŐRZÉSE ---\n")

cat(
  "Eredeti beltéri rekordok:",
  nrow(panel_654), "\n"
)

cat(
  "Összekapcsolt rekordok:",
  nrow(gamm_panel_657), "\n"
)

cat(
  "Háztartások:",
  n_distinct(gamm_panel_657$homeid),
  "\n"
)

cat(
  "Hiányzó kültéri hőmérséklet:",
  sum(is.na(gamm_panel_657$outdoor_temp_C)),
  "\n"
)

cat(
  "Időszak:",
  as.character(min(gamm_panel_657$datetime)),
  "–",
  as.character(max(gamm_panel_657$datetime)),
  "\n"
)

stopifnot(
  nrow(gamm_panel_657) == nrow(panel_654)
)

# 6. A két hőmérsékleti változó eloszlása

cat("\n--- HŐMÉRSÉKLETI ELOSZLÁSOK ---\n")

cat("\nBeltéri hőmérséklet:\n")
print(summary(gamm_panel_657$temperature_C))

cat("\nKültéri hőmérséklet:\n")
print(summary(gamm_panel_657$outdoor_temp_C))

cat("\nSzélsőséges beltéri értékek:\n")

print(
  gamm_panel_657 |>
    summarise(
      nulla_fok = sum(temperature_C == 0),
      ot_fok_alatt = sum(temperature_C < 5),
      harminc_fok_felett = sum(temperature_C > 30)
    )
)

# Ezeket még nem szűrjük ki automatikusan.

# 7. Havonkénti elemzési lefedettség

havi_657 <- gamm_panel_657 |>
  filter(!is.na(outdoor_temp_C)) |>
  mutate(
    honap = format(
      datetime,
      "%Y-%m",
      tz = "UTC"
    )
  ) |>
  group_by(honap) |>
  summarise(
    haztartasok = n_distinct(homeid),
    orak = n(),
    belteri_atlag_C = mean(temperature_C),
    kulteri_atlag_C = mean(outdoor_temp_C),
    .groups = "drop"
  ) |>
  arrange(honap)

cat("\n--- HAVI GAMM-LEFEDETTSÉG ---\n")

print(
  as.data.frame(havi_657),
  row.names = FALSE
)

# 8. Háztartásonkénti modelladat-mennyiség

haztartas_657 <- gamm_panel_657 |>
  group_by(homeid, location, room_type) |>
  summarise(
    ervenyes_orak = sum(
      !is.na(outdoor_temp_C)
    ),
    meresi_napok = n_distinct(
      as.Date(datetime, tz = "UTC")
    ),
    belteri_median_C = median(
      temperature_C,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LEFEDETTSÉG ---\n")

print(summary(haztartas_657$ervenyes_orak))
print(summary(haztartas_657$meresi_napok))

# 9. Regionális minta

cat("\n--- REGIONÁLIS MINTA ---\n")

print(
  gamm_panel_657 |>
    group_by(location) |>
    summarise(
      haztartasok = n_distinct(homeid),
      orak = n(),
      .groups = "drop"
    )
)

# 10. Mentés

saveRDS(
  list(
    panel = gamm_panel_657,
    havi_lefedettseg = havi_657,
    haztartasi_lefedettseg = haztartas_657
  ),
  "IDEAL_GAMM_teljes_osszekapcsolt_panel_657.rds"
)

cat("\nA 657. R-lépés befejeződött.\n")




# 658. R-lépés
# GAMM: adatminőség és elemzési minta

library(dplyr)

stopifnot(
  exists("gamm_panel_657"),
  exists("indexek_612"),
  exists("lakas_615")
)

# 1. Gyanús hőmérsékleti értékek
# háztartásonként

minoseg_658 <- gamm_panel_657 |>
  group_by(homeid) |>
  summarise(
    orak = n(),
    nulla = sum(temperature_C == 0),
    ot_alatt = sum(temperature_C < 5),
    harminc_felett = sum(temperature_C > 30),
    nulla_arany = mean(temperature_C == 0),
    median_C = median(temperature_C),
    .groups = "drop"
  )

cat("\n--- GYANÚS MÉRÉSEK ---\n")

print(
  minoseg_658 |>
    summarise(
      haztartasok = n(),
      nullas_haztartasok = sum(nulla > 0),
      ot_alatti_haztartasok = sum(ot_alatt > 0),
      harminc_feletti_haztartasok =
        sum(harminc_felett > 0),
      osszes_nulla = sum(nulla),
      osszes_ot_alatt = sum(ot_alatt),
      osszes_30_felett = sum(harminc_felett)
    )
)

cat("\nLegtöbb nulla értékkel rendelkező háztartások:\n")

print(
  minoseg_658 |>
    arrange(desc(nulla)) |>
    head(12)
)

# 2. Időbeli folytonosság
# Csak egymást követő megfigyelt órák
# között vizsgáljuk a hőmérsékleti ugrásokat.

folytonossag_658 <- gamm_panel_657 |>
  group_by(homeid) |>
  arrange(datetime, .by_group = TRUE) |>
  mutate(
    ora_kulonbseg = as.numeric(
      difftime(
        datetime,
        lag(datetime),
        units = "hours"
      )
    ),
    hom_valtozas = abs(
      temperature_C - lag(temperature_C)
    )
  ) |>
  summarise(
    megfigyelt_orak = n(),
    megszakitasok = sum(
      ora_kulonbseg > 1,
      na.rm = TRUE
    ),
    nagy_ugrasok = sum(
      ora_kulonbseg == 1 &
        hom_valtozas >= 8,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("\n--- IDŐBELI FOLYTONOSSÁG ---\n")

print(summary(folytonossag_658$megszakitasok))
print(summary(folytonossag_658$nagy_ugrasok))

cat("\nLegtöbb nagy hőmérsékleti ugrás:\n")

print(
  folytonossag_658 |>
    arrange(desc(nagy_ugrasok)) |>
    head(10)
)

# 3. Kérdőíves és lakhatási adatok ellenőrzése

stopifnot(
  !anyDuplicated(indexek_612$homeid),
  !anyDuplicated(lakas_615$homeid)
)

hatter_658 <- indexek_612 |>
  select(
    homeid,
    anyagi_index,
    energia_index
  ) |>
  left_join(
    lakas_615 |>
      select(
        homeid,
        letszam,
        epulettipus,
        epitesi_idoszak
      ),
    by = "homeid"
  )

# 4. Modelladatbázis:
# pontosan 0 °C-os mérések egyelőre kizárva
# a fő elemzési adatállományból.
#
# Az eredeti panel változatlanul megmarad.
# Az alacsony, de pozitív hőmérsékleteket
# még nem zárjuk ki automatikusan.

gamm_adat_658 <- gamm_panel_657 |>
  filter(
    temperature_C > 0,
    is.finite(outdoor_temp_C)
  ) |>
  left_join(
    hatter_658,
    by = "homeid"
  ) |>
  mutate(
    homeid = factor(homeid),
    location = factor(location),
    honap = as.integer(
      format(datetime, "%m", tz = "UTC")
    ),
    datum = as.Date(datetime, tz = "UTC"),
    futesi_szezon = honap %in%
      c(11, 12, 1, 2, 3)
  ) |>
  arrange(homeid, datetime)

# 5. Teljes minta

cat("\n--- ELŐKÉSZÍTETT GAMM-MINTA ---\n")

cat(
  "Rekordok:",
  nrow(gamm_adat_658),
  "\n"
)

cat(
  "Háztartások:",
  n_distinct(gamm_adat_658$homeid),
  "\n"
)

cat(
  "Kizárt nulla fokos rekordok:",
  nrow(gamm_panel_657) -
    nrow(gamm_adat_658),
  "\n"
)

cat("\n--- TÁRSADALMI ÉS LAKHATÁSI LEFEDETTSÉG ---\n")

hatter_lefedettseg_658 <- gamm_adat_658 |>
  distinct(
    homeid,
    anyagi_index,
    energia_index,
    letszam,
    epulettipus,
    epitesi_idoszak
  ) |>
  summarise(
    osszes_haztartas = n(),
    anyagi_index = sum(!is.na(anyagi_index)),
    energia_index = sum(!is.na(energia_index)),
    mindket_index = sum(
      !is.na(anyagi_index) &
        !is.na(energia_index)
    ),
    letszam = sum(!is.na(letszam) & letszam > 0),
    epulettipus = sum(!is.na(epulettipus)),
    epitesi_idoszak =
      sum(!is.na(epitesi_idoszak))
  )

print(hatter_lefedettseg_658)

# 6. Fűtési és nem fűtési időszak

cat("\n--- SZEZONÁLIS MEGOSZLÁS ---\n")

print(
  gamm_adat_658 |>
    group_by(futesi_szezon) |>
    summarise(
      orak = n(),
      haztartasok = n_distinct(homeid),
      belteri_atlag_C = mean(temperature_C),
      kulteri_atlag_C = mean(outdoor_temp_C),
      .groups = "drop"
    )
)

# 7. Eredmények archiválása

saveRDS(
  list(
    modelladat = gamm_adat_658,
    minoseg = minoseg_658,
    folytonossag = folytonossag_658,
    hatter_lefedettseg = hatter_lefedettseg_658
  ),
  "IDEAL_GAMM_modelladat_658.rds"
)

cat("\nA 658. R-lépés befejeződött.\n")





# 659. R-lépés
# Első teljes mintás GAMM – mgcv::bam()

library(dplyr)
library(mgcv)

stopifnot(exists("gamm_adat_658"))

# 1. Kérdőíves lefedettség hibájának javítása

index_lefedettseg_659 <- gamm_adat_658 |>
  distinct(
    homeid,
    anyagi_index,
    energia_index
  ) |>
  summarise(
    osszes = n(),
    anyagi = sum(!is.na(anyagi_index)),
    energia = sum(!is.na(energia_index)),
    mindketto = sum(
      !is.na(anyagi_index) &
        !is.na(energia_index)
    )
  )

cat("\n--- JAVÍTOTT INDEXLEFEDETTSÉG ---\n")
print(index_lefedettseg_659)

# 2. A modellhez szükséges időváltozók

gamm_adat_659 <- gamm_adat_658 |>
  mutate(
    # Helyi óra: brit nyári időszámítás figyelembevételével
    ora = as.POSIXlt(
      datetime,
      tz = "Europe/London"
    )$hour,
    
    # Éven belüli naptári nap
    evnap = as.integer(
      format(datetime, "%j", tz = "UTC")
    ),
    
    homeid = factor(homeid)
  ) |>
  filter(
    is.finite(temperature_C),
    is.finite(outdoor_temp_C),
    !is.na(ora),
    !is.na(evnap)
  ) |>
  arrange(homeid, datetime)

cat("\n--- MODELLMINTA ---\n")

cat("Rekordok:", nrow(gamm_adat_659), "\n")
cat(
  "Háztartások:",
  n_distinct(gamm_adat_659$homeid),
  "\n"
)

print(summary(gamm_adat_659$ora))
print(summary(gamm_adat_659$evnap))

# 3. Első GAMM illesztése
# Az időbeli autokorrelációt később kezeljük.

cat("\n--- GAMM ILLESZTÉSE ---\n")

kezdes_659 <- Sys.time()

gamm_alap_659 <- bam(
  temperature_C ~
    
    # Kültéri hőmérséklet nemlineáris hatása
    s(outdoor_temp_C, k = 12) +
    
    # Napszaki ciklus
    s(ora, bs = "cc", k = 12) +
    
    # Éves szezonális ciklus
    s(evnap, bs = "cc", k = 12) +
    
    # Háztartási véletlen intercept
    s(homeid, bs = "re"),
  
  data = gamm_adat_659,
  
  family = gaussian(),
  
  method = "fREML",
  
  discrete = TRUE,
  
  nthreads = 2,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

ido_659 <- difftime(
  Sys.time(),
  kezdes_659,
  units = "mins"
)

cat(
  "\nIllesztési idő (perc):",
  round(as.numeric(ido_659), 2),
  "\n"
)

# 4. Modellösszefoglaló

cat("\n--- ELSŐ GAMM EREDMÉNYEI ---\n")

osszefoglalo_659 <- summary(gamm_alap_659)

print(osszefoglalo_659)

cat("\n--- MODELLMUTATÓK ---\n")

cat(
  "Magyarázott deviancia:",
  round(100 * osszefoglalo_659$dev.expl, 2),
  "%\n"
)

cat(
  "Korrigált R-négyzet:",
  round(osszefoglalo_659$r.sq, 4),
  "\n"
)

cat(
  "AIC:",
  round(AIC(gamm_alap_659), 2),
  "\n"
)

cat(
  "Megfigyelések:",
  nobs(gamm_alap_659),
  "\n"
)

# 5. Az eredmények azonnali archiválása

saveRDS(
  list(
    modell = gamm_alap_659,
    index_lefedettseg = index_lefedettseg_659,
    illesztesi_ido_perc = as.numeric(ido_659),
    formula = formula(gamm_alap_659)
  ),
  "IDEAL_GAMM_elso_alapmodell_659.rds"
)

cat("\nAz első GAMM mentése sikeres.\n")






# 660. R-lépés
# GAMM: reziduális autokorreláció és k-diagnosztika

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_alap_659"),
  exists("gamm_adat_659")
)

# 1. Reziduumok kinyerése

rez_660 <- residuals(
  gamm_alap_659,
  type = "response"
)

stopifnot(
  length(rez_660) == nrow(gamm_adat_659)
)

# 2. Háztartásonként időrendbe rendezett reziduumok

rez_adat_660 <- gamm_adat_659 |>
  select(homeid, datetime) |>
  mutate(
    reziduum = as.numeric(rez_660)
  ) |>
  group_by(homeid) |>
  arrange(datetime, .by_group = TRUE) |>
  mutate(
    elozo_ido = lag(datetime),
    elozo_rez = lag(reziduum),
    
    ora_elteres = as.numeric(
      difftime(
        datetime,
        elozo_ido,
        units = "hours"
      )
    ),
    
    folyamatos = !is.na(ora_elteres) &
      abs(ora_elteres - 1) < 0.001
  ) |>
  ungroup()

# 3. Egymást követő órák reziduális korrelációja

folyamatos_660 <- rez_adat_660 |>
  filter(
    folyamatos,
    is.finite(reziduum),
    is.finite(elozo_rez)
  )

rho_660 <- cor(
  folyamatos_660$reziduum,
  folyamatos_660$elozo_rez
)

cat("\n--- REZIDUÁLIS AUTOKORRELÁCIÓ ---\n")

cat(
  "Ténylegesen egymást követő órák párjai:",
  nrow(folyamatos_660),
  "\n"
)

cat(
  "Összes lehetséges szomszédos pár:",
  nrow(rez_adat_660) -
    n_distinct(rez_adat_660$homeid),
  "\n"
)

cat(
  "Összesített lag-1 korreláció:",
  round(rho_660, 4),
  "\n"
)

# 4. Korreláció háztartásonként

rho_haz_660 <- folyamatos_660 |>
  group_by(homeid) |>
  summarise(
    parok = n(),
    rho = if (n() >= 30 &&
              sd(reziduum) > 0 &&
              sd(elozo_rez) > 0) {
      cor(reziduum, elozo_rez)
    } else {
      NA_real_
    },
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LAG-1 KORRELÁCIÓK ---\n")

print(summary(rho_haz_660$rho))

cat(
  "Medián háztartási korreláció:",
  round(median(rho_haz_660$rho, na.rm = TRUE), 4),
  "\n"
)

# 5. Idősoros megszakítások előkészítése
# AR(1) esetén itt kezdődhet új független szakasz

AR_start_660 <- !rez_adat_660$folyamatos

cat("\n--- AR(1) SZAKASZOK ---\n")

cat(
  "Új idősorszakaszok száma:",
  sum(AR_start_660),
  "\n"
)

cat(
  "Megszakítás nélküli órák aránya:",
  round(
    100 * mean(rez_adat_660$folyamatos),
    2
  ),
  "%\n"
)

# 6. Simítófüggvények bázisdimenziójának vizsgálata

cat("\n--- K-DIAGNOSZTIKA ---\n")

set.seed(660)

k_660 <- mgcv::k.check(
  gamm_alap_659,
  subsample = 5000,
  n.rep = 100
)

print(k_660)

# 7. Reziduumok eloszlása

cat("\n--- REZIDUUMOK ELOSZLÁSA ---\n")

print(summary(rez_660))

cat(
  "Reziduális szórás:",
  round(sd(rez_660), 4),
  "\n"
)

# 8. Mentés
# A teljes reziduumvektort nem mentjük újra,
# mert az alapmodell már archiválva van.

saveRDS(
  list(
    rho_osszesitett = rho_660,
    rho_haztartasonkent = rho_haz_660,
    k_diagnosztika = k_660,
    AR_szakaszok_szama = sum(AR_start_660),
    rezidualis_szoras = sd(rez_660)
  ),
  "IDEAL_GAMM_diagnosztika_660.rds"
)

cat("\nA 660. R-lépés befejeződött.\n")







# 661. R-lépés
# GAMM: AR(1)-hibaszerkezet és rugalmasabb simítások

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_adat_659"),
  exists("gamm_alap_659")
)

# 1. Modelladatok és idősorszakaszok

gamm_adat_661 <- gamm_adat_659 |>
  arrange(homeid, datetime) |>
  group_by(homeid) |>
  mutate(
    ora_elteres = as.numeric(
      difftime(
        datetime,
        lag(datetime),
        units = "hours"
      )
    ),
    
    AR_start = is.na(ora_elteres) |
      abs(ora_elteres - 1) > 0.001
  ) |>
  ungroup()

stopifnot(
  !anyNA(gamm_adat_661$AR_start),
  nrow(gamm_adat_661) == nrow(gamm_adat_659)
)

cat("\n--- AR(1)-SZAKASZOK ---\n")

cat(
  "Összes megfigyelés:",
  nrow(gamm_adat_661), "\n"
)

cat(
  "Idősorszakaszok:",
  sum(gamm_adat_661$AR_start), "\n"
)

cat(
  "Háztartások:",
  n_distinct(gamm_adat_661$homeid), "\n"
)

# 2. AR(1)-paraméter
# Az előző modell reziduumai alapján

rho_661 <- 0.96

# 3. Korrigált GAMM

cat("\n--- AR(1)-GAMM ILLESZTÉSE ---\n")

kezdes_661 <- Sys.time()

gamm_ar1_661 <- bam(
  temperature_C ~
    
    s(outdoor_temp_C, k = 20) +
    
    s(ora, bs = "cc", k = 16) +
    
    s(evnap, bs = "cc", k = 24) +
    
    s(homeid, bs = "re"),
  
  data = gamm_adat_661,
  
  family = gaussian(),
  
  method = "fREML",
  
  discrete = TRUE,
  
  nthreads = 2,
  
  rho = rho_661,
  
  AR.start = gamm_adat_661$AR_start,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

ido_661 <- as.numeric(
  difftime(
    Sys.time(),
    kezdes_661,
    units = "mins"
  )
)

cat(
  "\nIllesztési idő (perc):",
  round(ido_661, 2),
  "\n"
)

# 4. Korrigált modell összefoglalása

cat("\n--- AR(1)-GAMM EREDMÉNYEI ---\n")

print(summary(gamm_ar1_661))

cat("\n--- MODELLMUTATÓK ---\n")

cat(
  "Megfigyelések:",
  nobs(gamm_ar1_661), "\n"
)

cat(
  "Magyarázott deviancia (%):",
  round(
    100 * summary(gamm_ar1_661)$dev.expl,
    2
  ),
  "\n"
)

cat(
  "AR(1) rho:",
  rho_661, "\n"
)

# 5. Standardizált reziduumok

std_rez_661 <- as.numeric(
  gamm_ar1_661$std.rsd
)

stopifnot(
  length(std_rez_661) == nrow(gamm_adat_661)
)

# 6. Korrigált lag-1 autokorreláció
# Csak ténylegesen egymást követő órák

rez_adat_661 <- gamm_adat_661 |>
  select(
    homeid,
    datetime,
    AR_start
  ) |>
  mutate(
    std_rez = std_rez_661
  ) |>
  group_by(homeid) |>
  arrange(datetime, .by_group = TRUE) |>
  mutate(
    elozo_rez = lag(std_rez)
  ) |>
  ungroup() |>
  filter(
    !AR_start,
    is.finite(std_rez),
    is.finite(elozo_rez)
  )

rho_maradek_661 <- cor(
  rez_adat_661$std_rez,
  rez_adat_661$elozo_rez
)

cat("\n--- AUTOKORRELÁCIÓ ÖSSZEHASONLÍTÁSA ---\n")

cat(
  "Korábbi lag-1 korreláció:",
  0.9624, "\n"
)

cat(
  "AR(1) után, standardizált reziduumok:",
  round(rho_maradek_661, 4),
  "\n"
)

# 7. Háztartásonkénti maradék korreláció

rho_haz_661 <- rez_adat_661 |>
  group_by(homeid) |>
  summarise(
    parok = n(),
    
    rho = if (
      n() >= 30 &&
      sd(std_rez) > 0 &&
      sd(elozo_rez) > 0
    ) {
      cor(std_rez, elozo_rez)
    } else {
      NA_real_
    },
    
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI KORRELÁCIÓK ---\n")

print(summary(rho_haz_661$rho))

cat(
  "Medián korrigált korreláció:",
  round(
    median(rho_haz_661$rho, na.rm = TRUE),
    4
  ),
  "\n"
)

# 8. Eredmények mentése

saveRDS(
  list(
    modell = gamm_ar1_661,
    rho_beallitott = rho_661,
    rho_maradek = rho_maradek_661,
    rho_haztartasonkent = rho_haz_661,
    AR_szakaszok = sum(gamm_adat_661$AR_start),
    illesztesi_ido_perc = ido_661
  ),
  "IDEAL_GAMM_AR1_alapmodell_661.rds"
)

cat("\nA 661. R-lépés befejeződött.\n")








# 662. R-lépés
# Az AR(1)-paraméter érzékenységvizsgálata

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_ar1_661"),
  exists("gamm_adat_661")
)

# 1. Csak valóban egymást követő órák
# használhatók a lag-1 korrelációhoz.

idx_662 <- which(!gamm_adat_661$AR_start)

stopifnot(
  length(idx_662) > 0,
  all(idx_662 > 1)
)

# 2. Standardizált reziduumok
# autokorrelációjának számítása

korrelacio_662 <- function(modell) {
  
  r <- as.numeric(modell$std.rsd)
  
  stopifnot(
    length(r) == nrow(gamm_adat_661)
  )
  
  cor(
    r[idx_662],
    r[idx_662 - 1],
    use = "complete.obs"
  )
}

# 3. Paraméterek kipróbálása

rho_ertekek_662 <- c(
  0.96, 0.975, 0.985, 0.995
)

eredmenyek_662 <- list()

legjobb_modell_662 <- gamm_ar1_661
legjobb_rho_662 <- 0.96

legjobb_kor_662 <- korrelacio_662(
  gamm_ar1_661
)

for (rho_j in rho_ertekek_662) {
  
  cat("\n---------------------------\n")
  cat("AR(1) rho:", rho_j, "\n")
  
  if (rho_j == 0.96) {
    
    mod_j <- gamm_ar1_661
    
  } else {
    
    mod_j <- bam(
      formula(gamm_ar1_661),
      
      data = gamm_adat_661,
      family = gaussian(),
      
      method = "fREML",
      discrete = TRUE,
      nthreads = 2,
      
      rho = rho_j,
      
      AR.start = gamm_adat_661$AR_start,
      
      knots = list(
        ora = c(-0.5, 23.5),
        evnap = c(0.5, 366.5)
      )
    )
  }
  
  kor_j <- korrelacio_662(mod_j)
  
  cat(
    "Standardizált lag-1 korreláció:",
    round(kor_j, 4),
    "\n"
  )
  
  eredmenyek_662[[length(eredmenyek_662) + 1]] <-
    data.frame(
      rho_beallitott = rho_j,
      lag1_maradek = kor_j,
      abs_lag1 = abs(kor_j),
      deviance_magyarazott =
        summary(mod_j)$dev.expl,
      n = nobs(mod_j)
    )
  
  if (
    is.finite(kor_j) &&
    abs(kor_j) < abs(legjobb_kor_662)
  ) {
    
    legjobb_modell_662 <- mod_j
    legjobb_rho_662 <- rho_j
    legjobb_kor_662 <- kor_j
  }
}

# 4. Összehasonlító táblázat

tabla_662 <- bind_rows(
  eredmenyek_662
) |>
  arrange(abs_lag1)

cat("\n--- RHO-ÉRZÉKENYSÉGVIZSGÁLAT ---\n")

print(
  as.data.frame(tabla_662),
  row.names = FALSE
)

cat("\n--- LEGKISEBB LAG-1 KORRELÁCIÓ ---\n")

cat(
  "Rho:",
  legjobb_rho_662,
  "\n"
)

cat(
  "Standardizált lag-1:",
  round(legjobb_kor_662, 4),
  "\n"
)

# 5. A kiválasztott modell összefoglalása

cat("\n--- KIVÁLASZTOTT MODELL ---\n")

print(
  summary(legjobb_modell_662)
)

# 6. Mentés

saveRDS(
  list(
    modellek_osszehasonlitasa = tabla_662,
    legkisebb_lag1_modell = legjobb_modell_662,
    legkisebb_lag1_rho = legjobb_rho_662,
    legkisebb_lag1_korrelacio = legjobb_kor_662
  ),
  "IDEAL_GAMM_AR1_rho_ellenorzes_662.rds"
)

cat("\nA 662. R-lépés befejeződött.\n")





# 663. R-lépés
# Reziduális autokorreláció több késleltetésnél

library(dplyr)

stopifnot(
  exists("gamm_alap_659"),
  exists("gamm_ar1_661"),
  exists("legjobb_modell_662"),
  exists("gamm_adat_661")
)

# 1. Reziduumok

reziduumok_663 <- list(
  alapmodell = as.numeric(
    residuals(gamm_alap_659, type = "response")
  ),
  
  AR1_096 = as.numeric(
    gamm_ar1_661$std.rsd
  ),
  
  AR1_0995 = as.numeric(
    legjobb_modell_662$std.rsd
  )
)

# 2. Időpontok és háztartások

adat_663 <- gamm_adat_661 |>
  select(homeid, datetime) |>
  arrange(homeid, datetime)

idopont_663 <- as.numeric(adat_663$datetime)
haz_663 <- as.character(adat_663$homeid)

n_663 <- nrow(adat_663)

stopifnot(
  all(vapply(
    reziduumok_663,
    length,
    integer(1)
  ) == n_663)
)

# 3. Vizsgált késleltetések (órában)

kesleltetesek_663 <- c(
  1, 2, 3, 6, 12, 24, 48
)

# 4. Korreláció kizárólag akkor,
# ha ugyanazon háztartás pontosan
# a megfelelő számú órával korábbi
# megfigyeléséhez viszonyítunk.
#
# Így a hiányzó órákon nem hidalunk át.

eredmenyek_663 <- lapply(
  kesleltetesek_663,
  function(k) {
    
    aktualis <- seq.int(k + 1L, n_663)
    korabbi <- aktualis - k
    
    megfelelo <- (
      haz_663[aktualis] == haz_663[korabbi]
    ) & (
      abs(
        idopont_663[aktualis] -
          idopont_663[korabbi] -
          k * 3600
      ) < 1
    )
    
    i <- aktualis[megfelelo]
    j <- korabbi[megfelelo]
    
    data.frame(
      lag_ora = k,
      parok = length(i),
      
      alapmodell = cor(
        reziduumok_663$alapmodell[i],
        reziduumok_663$alapmodell[j],
        use = "complete.obs"
      ),
      
      AR1_096 = cor(
        reziduumok_663$AR1_096[i],
        reziduumok_663$AR1_096[j],
        use = "complete.obs"
      ),
      
      AR1_0995 = cor(
        reziduumok_663$AR1_0995[i],
        reziduumok_663$AR1_0995[j],
        use = "complete.obs"
      )
    )
  }
)

tabla_663 <- bind_rows(eredmenyek_663)

cat("\n--- TÖBB KÉSLELTETÉSES AUTOKORRELÁCIÓ ---\n")

print(
  as.data.frame(tabla_663),
  row.names = FALSE,
  digits = 4
)

# 5. Ábra

matplot(
  tabla_663$lag_ora,
  as.matrix(
    tabla_663[, c(
      "alapmodell",
      "AR1_096",
      "AR1_0995"
    )]
  ),
  type = "b",
  pch = c(16, 17, 15),
  lty = c(1, 2, 3),
  xlab = "Késleltetés (óra)",
  ylab = "Reziduális korreláció",
  main = "GAMM: reziduális autokorreláció"
)

abline(h = 0, lty = 3)

legend(
  "topright",
  legend = c(
    "AR(1) nélkül",
    "AR(1), rho = 0.960",
    "AR(1), rho = 0.995"
  ),
  pch = c(16, 17, 15),
  lty = c(1, 2, 3),
  bty = "n"
)

# 6. Mentés

saveRDS(
  list(
    autokorrelacios_tabla = tabla_663,
    vizsgalt_kesleltetesek = kesleltetesek_663
  ),
  "IDEAL_GAMM_tobblag_diagnosztika_663.rds"
)

cat("\nA 663. R-lépés befejeződött.\n")








# 664. R-lépés
# GAMM: napszaki és szezonális interakció

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_adat_661"),
  exists("gamm_ar1_661"),
  exists("tabla_663")
)

# 1. Modell illesztése
# Ugyanaz a minta és AR(1)-paraméter,
# új elem: napszak × évnap interakció

kezdes_664 <- Sys.time()

gamm_interakcio_664 <- bam(
  temperature_C ~
    
    s(outdoor_temp_C, k = 20) +
    
    s(ora, bs = "cc", k = 16) +
    
    s(evnap, bs = "cc", k = 24) +
    
    ti(
      ora, evnap,
      bs = c("cc", "cc"),
      k = c(8, 8)
    ) +
    
    s(homeid, bs = "re"),
  
  data = gamm_adat_661,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_adat_661$AR_start,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

cat("\n--- ILLESZTÉSI IDŐ (PERC) ---\n")

print(round(
  as.numeric(difftime(
    Sys.time(),
    kezdes_664,
    units = "mins"
  )),
  2
))

# 2. Modell összefoglalása

cat("\n--- INTERAKCIÓS GAMM ---\n")

print(summary(gamm_interakcio_664))

# 3. Standardizált reziduumok

rez_664 <- as.numeric(
  gamm_interakcio_664$std.rsd
)

stopifnot(
  length(rez_664) == nrow(gamm_adat_661)
)

# 4. Több késleltetéses korreláció
# Csak azonos háztartásban, pontosan
# k órával eltérő megfigyeléseket párosítunk.

adat_664 <- gamm_adat_661 |>
  arrange(homeid, datetime)

haz_664 <- as.character(adat_664$homeid)
ido_664 <- as.numeric(adat_664$datetime)
n_664 <- nrow(adat_664)

lagok_664 <- c(1, 2, 3, 6, 12, 24, 48)

eredmenyek_664 <- lapply(
  lagok_664,
  function(k) {
    
    i <- seq.int(k + 1L, n_664)
    j <- i - k
    
    jo <- (
      haz_664[i] == haz_664[j]
    ) & (
      abs(
        ido_664[i] - ido_664[j] -
          k * 3600
      ) < 1
    )
    
    i <- i[jo]
    j <- j[jo]
    
    data.frame(
      lag_ora = k,
      parok = length(i),
      uj_korrelacio = cor(
        rez_664[i],
        rez_664[j],
        use = "complete.obs"
      )
    )
  }
)

uj_lag_664 <- bind_rows(eredmenyek_664)

# 5. Összehasonlítás a korábbi AR(1)-modellel

osszehasonlitas_664 <- tabla_663 |>
  select(
    lag_ora,
    AR1_096
  ) |>
  left_join(
    uj_lag_664,
    by = "lag_ora"
  ) |>
  mutate(
    abszolut_valtozas =
      abs(AR1_096) - abs(uj_korrelacio)
  )

cat("\n--- AUTOKORRELÁCIÓ ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(osszehasonlitas_664),
  row.names = FALSE,
  digits = 4
)

# 6. Magyarázott deviancia

cat("\n--- MODELLMUTATÓK ---\n")

cat(
  "Korábbi magyarázott deviancia (%):",
  round(
    100 * summary(gamm_ar1_661)$dev.expl,
    2
  ),
  "\n"
)

cat(
  "Új magyarázott deviancia (%):",
  round(
    100 * summary(gamm_interakcio_664)$dev.expl,
    2
  ),
  "\n"
)

# 7. Archiválás

saveRDS(
  list(
    modell = gamm_interakcio_664,
    autokorrelacio = osszehasonlitas_664,
    rho = 0.96
  ),
  "IDEAL_GAMM_napszaki_szezonalis_interakcio_664.rds"
)

cat("\nA 664. R-lépés befejeződött.\n")













# 665. R-lépés
# Anyagi helyzet és épülettípus bevonása
# Közös mintán összehasonlított GAMM-ek

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_adat_661"),
  exists("gamm_interakcio_664")
)

# 1. Anyagi indexszel rendelkező háztartások

gamm_adat_665 <- gamm_adat_661 |>
  filter(
    is.finite(anyagi_index),
    !is.na(epulettipus),
    epulettipus != ""
  ) |>
  mutate(
    homeid = droplevels(factor(homeid)),
    epulettipus = factor(epulettipus)
  ) |>
  arrange(homeid, datetime)

# 2. Az index középértéke háztartási szinten
# Egy háztartás egyszer számít a középértékben

index_atlag_665 <- gamm_adat_665 |>
  distinct(homeid, anyagi_index) |>
  summarise(
    atlag = mean(anyagi_index)
  ) |>
  pull(atlag)

gamm_adat_665 <- gamm_adat_665 |>
  mutate(
    anyagi_center = anyagi_index - index_atlag_665
  )

# 3. AR(1)-szakaszok újraszámítása
# A szűrt mintára

gamm_adat_665 <- gamm_adat_665 |>
  group_by(homeid) |>
  mutate(
    ora_elteres_665 = as.numeric(
      difftime(
        datetime,
        lag(datetime),
        units = "hours"
      )
    ),
    AR_start_665 = is.na(ora_elteres_665) |
      abs(ora_elteres_665 - 1) > 0.001
  ) |>
  ungroup()

cat("\n--- KÖZÖS MODELLMINTA ---\n")

cat("Megfigyelések:", nrow(gamm_adat_665), "\n")

cat(
  "Háztartások:",
  n_distinct(gamm_adat_665$homeid),
  "\n"
)

cat("AR(1)-szakaszok:", sum(gamm_adat_665$AR_start_665), "\n")

cat("\nAnyagi index háztartási eloszlása:\n")

print(summary(
  gamm_adat_665 |>
    distinct(homeid, anyagi_index) |>
    pull(anyagi_index)
))

cat("\nÉpülettípusok háztartásonként:\n")

print(
  gamm_adat_665 |>
    distinct(homeid, epulettipus) |>
    count(epulettipus)
)

stopifnot(
  nlevels(gamm_adat_665$epulettipus) >= 2,
  !anyNA(gamm_adat_665$AR_start_665)
)

# 4. Közös mintás alapmodell

alap_665 <- bam(
  temperature_C ~
    
    s(outdoor_temp_C, k = 20) +
    s(ora, bs = "cc", k = 16) +
    s(evnap, bs = "cc", k = 24) +
    
    ti(
      ora, evnap,
      bs = c("cc", "cc"),
      k = c(8, 8)
    ) +
    
    s(homeid, bs = "re"),
  
  data = gamm_adat_665,
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_adat_665$AR_start_665,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

# 5. Anyagi és lakhatási változókkal bővített modell

bovitett_665 <- bam(
  temperature_C ~
    
    anyagi_center +
    epulettipus +
    
    s(outdoor_temp_C, k = 20) +
    s(ora, bs = "cc", k = 16) +
    s(evnap, bs = "cc", k = 24) +
    
    ti(
      ora, evnap,
      bs = c("cc", "cc"),
      k = c(8, 8)
    ) +
    
    s(homeid, bs = "re"),
  
  data = gamm_adat_665,
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_adat_665$AR_start_665,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

# 6. Kibővített modell összefoglalása

cat("\n--- ANYAGI ÉS LAKHATÁSI GAMM ---\n")

print(summary(bovitett_665))

# 7. A két modell összehasonlítása
# Ugyanaz a minta, ugyanaz az AR(1)-paraméter

tabla_665 <- data.frame(
  modell = c(
    "Közös mintás alapmodell",
    "Anyagi + épülettípus"
  ),
  
  megfigyelesek = c(
    nobs(alap_665),
    nobs(bovitett_665)
  ),
  
  magyarazott_deviancia = 100 * c(
    summary(alap_665)$dev.expl,
    summary(bovitett_665)$dev.expl
  ),
  
  korrigalt_R2 = c(
    summary(alap_665)$r.sq,
    summary(bovitett_665)$r.sq
  )
)

cat("\n--- MODELLÖSSZEHASONLÍTÁS ---\n")

print(
  tabla_665,
  row.names = FALSE,
  digits = 5
)

# 8. Anyagi index becsült együtthatója

cat("\n--- ANYAGI INDEX EGYÜTTHATÓJA ---\n")

print(
  summary(bovitett_665)$p.table[
    "anyagi_center",
    ,
    drop = FALSE
  ]
)

# 9. Archiválás

saveRDS(
  list(
    alapmodell = alap_665,
    bovitett_modell = bovitett_665,
    osszehasonlitas = tabla_665,
    index_atlag = index_atlag_665,
    minta_haztartasok = levels(gamm_adat_665$homeid),
    AR_szakaszok = sum(gamm_adat_665$AR_start_665)
  ),
  "IDEAL_GAMM_anyagi_lakhatasi_665.rds"
)

cat("\nA 665. R-lépés befejeződött.\n")








# 666. R-lépés
# Anyagi index × kültéri hőmérséklet
# interakciójának vizsgálata

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_adat_665"),
  exists("bovitett_665")
)

# 1. Kültéri hőmérséklet központosítása

gamm_adat_666 <- gamm_adat_665 |>
  mutate(
    outdoor_center = outdoor_temp_C - 5
  )

# 2. Interakciós GAMM

gamm_anyagi_inter_666 <- bam(
  temperature_C ~
    
    anyagi_center +
    epulettipus +
    
    # Anyagi helyzet és kültéri hőmérséklet
    # közötti interakció
    anyagi_center:outdoor_center +
    
    # Nemlineáris kültéri hőmérsékleti hatás
    s(outdoor_temp_C, k = 20) +
    
    # Napi és éves ciklus
    s(ora, bs = "cc", k = 16) +
    s(evnap, bs = "cc", k = 24) +
    
    ti(
      ora, evnap,
      bs = c("cc", "cc"),
      k = c(8, 8)
    ) +
    
    # Háztartási véletlen intercept
    s(homeid, bs = "re"),
  
  data = gamm_adat_666,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_adat_666$AR_start_665,
  
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

# 3. Modellösszefoglaló

cat("\n--- ANYAGI × KÜLTÉRI INTERAKCIÓ ---\n")

print(summary(gamm_anyagi_inter_666))

# 4. Interakciós együttható

cat("\n--- INTERAKCIÓS EGYÜTTHATÓ ---\n")

egyutthatok_666 <- summary(
  gamm_anyagi_inter_666
)$p.table

inter_nev_666 <- grep(
  "anyagi_center:outdoor_center|outdoor_center:anyagi_center",
  rownames(egyutthatok_666),
  value = TRUE
)

stopifnot(length(inter_nev_666) == 1)

print(
  egyutthatok_666[
    c("anyagi_center", inter_nev_666),
    ,
    drop = FALSE
  ]
)

# 5. Modellösszehasonlítás közös mintán

tabla_666 <- data.frame(
  modell = c(
    "Anyagi + épülettípus",
    "Anyagi × kültéri interakció"
  ),
  megfigyelesek = c(
    nobs(bovitett_665),
    nobs(gamm_anyagi_inter_666)
  ),
  magyarazott_deviancia = 100 * c(
    summary(bovitett_665)$dev.expl,
    summary(gamm_anyagi_inter_666)$dev.expl
  ),
  korrigalt_R2 = c(
    summary(bovitett_665)$r.sq,
    summary(gamm_anyagi_inter_666)$r.sq
  )
)

cat("\n--- MODELLÖSSZEHASONLÍTÁS ---\n")

print(
  tabla_666,
  row.names = FALSE,
  digits = 6
)

# 6. Két anyagiindex-szint összehasonlítása
# Háztartásonként egyetlen indexértékkel

indexek_666 <- gamm_adat_666 |>
  distinct(homeid, anyagi_index) |>
  pull(anyagi_index)

q_666 <- quantile(
  indexek_666,
  c(0.25, 0.75),
  na.rm = TRUE
)

index_kulonbseg_666 <- unname(
  q_666[2] - q_666[1]
)

# A modell alapján számított különbség
# az index felső és alsó kvartilise között

b_666 <- coef(gamm_anyagi_inter_666)

V_666 <- vcov(gamm_anyagi_inter_666)

nev_666 <- c(
  "anyagi_center",
  inter_nev_666
)

homersekletek_666 <- c(
  -2, 0, 5, 10, 15
)

kontraszt_666 <- bind_rows(
  lapply(homersekletek_666, function(t) {
    
    suly_666 <- index_kulonbseg_666 *
      c(1, t - 5)
    
    becsles_666 <- sum(
      suly_666 * b_666[nev_666]
    )
    
    szoras_666 <- sqrt(
      as.numeric(
        t(suly_666) %*%
          V_666[nev_666, nev_666] %*%
          suly_666
      )
    )
    
    data.frame(
      kulteri_C = t,
      becsult_kulonbseg_C = becsles_666,
      also_95 = becsles_666 - 1.96 * szoras_666,
      felso_95 = becsles_666 + 1.96 * szoras_666
    )
  })
)

cat("\n--- ANYAGI INDEX KVARTILISEI ---\n")
print(q_666)

cat("\n--- BECSÜLT HŐMÉRSÉKLETI KÜLÖNBSÉGEK ---\n")

print(
  as.data.frame(kontraszt_666),
  row.names = FALSE,
  digits = 4
)

# 7. Mentés

saveRDS(
  list(
    modell = gamm_anyagi_inter_666,
    osszehasonlitas = tabla_666,
    anyagi_kvartilisek = q_666,
    homersekleti_kontrasztok = kontraszt_666
  ),
  "IDEAL_GAMM_anyagi_homerseklet_interakcio_666.rds"
)

cat("\nA 666. R-lépés befejeződött.\n")







# 667. R-lépés
# Anyagi index × kültéri hőmérséklet:
# háztartásszintű érzékenységvizsgálat

library(dplyr)

stopifnot(exists("gamm_adat_665"))

# 1. Fűtési időszak, napi aggregálás
# Legalább 18 megfigyelt óra / nap

napi_667 <- gamm_adat_665 |>
  filter(futesi_szezon) |>
  group_by(
    homeid, datum, anyagi_index, epulettipus
  ) |>
  summarise(
    meresi_orak = n(),
    belteri_napi_C = mean(temperature_C),
    kulteri_napi_C = mean(outdoor_temp_C),
    honap = as.integer(
      format(first(datetime), "%m", tz = "UTC")
    ),
    .groups = "drop"
  ) |>
  filter(meresi_orak >= 18)

cat("\n--- FŰTÉSI IDŐSZAK, NAPI ADATOK ---\n")

cat("Háztartásnapok:", nrow(napi_667), "\n")
cat(
  "Háztartások:",
  n_distinct(napi_667$homeid), "\n"
)

# 2. Háztartásonkénti meredekség
# Az adott hónap hatását is kontrolláljuk.

becsul_667 <- function(adat) {
  
  if (
    nrow(adat) < 30 ||
    sd(adat$kulteri_napi_C) < 1.5
  ) return(NULL)
  
  modell <- tryCatch(
    lm(
      belteri_napi_C ~
        kulteri_napi_C + factor(honap),
      data = adat
    ),
    error = function(e) NULL
  )
  
  if (is.null(modell)) return(NULL)
  
  b <- coef(modell)["kulteri_napi_C"]
  
  if (!is.finite(b)) return(NULL)
  
  data.frame(
    homeid = as.character(adat$homeid[1]),
    anyagi_index = adat$anyagi_index[1],
    epulettipus = as.character(adat$epulettipus[1]),
    napok = nrow(adat),
    kulteri_meredekseg = unname(b)
  )
}

haztartasi_lista_667 <- split(
  napi_667,
  napi_667$homeid,
  drop = TRUE
)

meredeksegek_667 <- bind_rows(
  lapply(haztartasi_lista_667, becsul_667)
)

cat("\n--- HÁZTARTÁSI MERED EKSÉGEK ---\n")

cat(
  "Elemezhető háztartások:",
  nrow(meredeksegek_667),
  "\n"
)

print(summary(
  meredeksegek_667$kulteri_meredekseg
))

print(summary(meredeksegek_667$napok))

# 3. Háztartások közötti regresszió
# Minden háztartás egy megfigyelés

stopifnot(nrow(meredeksegek_667) > 20)

meredeksegek_667$epulettipus <- factor(
  meredeksegek_667$epulettipus
)

modell_667 <- lm(
  kulteri_meredekseg ~
    anyagi_index + epulettipus,
  data = meredeksegek_667
)

cat("\n--- HÁZTARTÁSSZINTŰ REGRESSZIÓ ---\n")

print(summary(modell_667))

# 4. HC3 heteroszkedaszticitás-robusztus
# standard hibák külső csomag nélkül

X_667 <- model.matrix(modell_667)
u_667 <- residuals(modell_667)
h_667 <- hatvalues(modell_667)

Xinv_667 <- solve(crossprod(X_667))

V_667 <- Xinv_667 %*%
  crossprod(
    X_667,
    X_667 * (u_667 / (1 - h_667))^2
  ) %*%
  Xinv_667

se_667 <- sqrt(diag(V_667))

df_667 <- df.residual(modell_667)

robusztus_667 <- data.frame(
  valtozo = names(coef(modell_667)),
  becsles = unname(coef(modell_667)),
  HC3_SE = unname(se_667),
  p_ertek = unname(
    2 * pt(
      abs(coef(modell_667) / se_667),
      df = df_667,
      lower.tail = FALSE
    )
  )
)

cat("\n--- HC3-ROBUSZTUS EREDMÉNYEK ---\n")

print(
  robusztus_667,
  row.names = FALSE,
  digits = 5
)

# 5. A GAMM interakciójának előjele
# és a háztartásszintű becslés összevetése

cat("\n--- ANYAGI INDEX: ÖSSZEVETÉS ---\n")

if (exists("gamm_anyagi_inter_666")) {
  
  cat(
    "GAMM interakciós együttható:",
    coef(gamm_anyagi_inter_666)[
      "anyagi_center:outdoor_center"
    ],
    "\n"
  )
}

cat(
  "Háztartásszintű meredekség-együttható:",
  coef(modell_667)["anyagi_index"],
  "\n"
)

# 6. Mentés

saveRDS(
  list(
    napi_adat = napi_667,
    haztartasi_meredeksegek = meredeksegek_667,
    regresszio = modell_667,
    robusztus_eredmeny = robusztus_667
  ),
  "IDEAL_GAMM_anyagi_robusztussag_667.rds"
)

cat("\nA 667. R-lépés befejeződött.\n")












# 668. R-lépés
# Energiaindex bevonása a GAMM-be
# Három modell, azonos mintán

library(dplyr)
library(mgcv)

stopifnot(exists("gamm_adat_661"))

# 1. Közös elemzési minta

gamm_adat_668 <- gamm_adat_661 |>
  filter(
    is.finite(energia_index),
    !is.na(epulettipus),
    epulettipus != ""
  ) |>
  mutate(
    homeid = droplevels(factor(homeid)),
    epulettipus = factor(epulettipus)
  ) |>
  arrange(homeid, datetime)

# 2. Energiaindex háztartási eloszlása

haz_index_668 <- gamm_adat_668 |>
  distinct(homeid, energia_index)

energia_atlag_668 <- mean(
  haz_index_668$energia_index
)

gamm_adat_668 <- gamm_adat_668 |>
  mutate(
    energia_center = energia_index - energia_atlag_668,
    outdoor_center = outdoor_temp_C - 5
  )

cat("\n--- ENERGIAINDEX LEFEDETTSÉGE ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_adat_668$homeid), "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_adat_668), "\n"
)

print(summary(haz_index_668$energia_index))

cat(
  "Pontosan nulla indexű háztartások:",
  sum(haz_index_668$energia_index == 0),
  "\n"
)

cat(
  "Pozitív indexű háztartások:",
  sum(haz_index_668$energia_index > 0),
  "\n"
)

cat("\nÉpülettípusok:\n")

print(
  gamm_adat_668 |>
    distinct(homeid, epulettipus) |>
    count(epulettipus)
)

# 3. AR(1)-szakaszok újraszámítása

gamm_adat_668 <- gamm_adat_668 |>
  group_by(homeid) |>
  mutate(
    ora_elteres = as.numeric(
      difftime(
        datetime, lag(datetime),
        units = "hours"
      )
    ),
    AR_start_668 = is.na(ora_elteres) |
      abs(ora_elteres - 1) > 0.001
  ) |>
  ungroup()

stopifnot(
  !anyNA(gamm_adat_668$AR_start_668),
  n_distinct(gamm_adat_668$homeid) > 20
)

cat(
  "\nAR(1)-szakaszok:",
  sum(gamm_adat_668$AR_start_668),
  "\n"
)

# 4. Közös modellillesztési beállítások

kozos_668 <- list(
  data = gamm_adat_668,
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  rho = 0.96,
  AR.start = gamm_adat_668$AR_start_668,
  knots = list(
    ora = c(-0.5, 23.5),
    evnap = c(0.5, 366.5)
  )
)

# 5. Alapmodell azonos mintán

formula_alap_668 <- temperature_C ~
  epulettipus +
  s(outdoor_temp_C, k = 20) +
  s(ora, bs = "cc", k = 16) +
  s(evnap, bs = "cc", k = 24) +
  ti(
    ora, evnap,
    bs = c("cc", "cc"),
    k = c(8, 8)
  ) +
  s(homeid, bs = "re")

alap_668 <- do.call(
  bam,
  c(
    list(formula = formula_alap_668),
    kozos_668
  )
)

# 6. Energiaindex főhatása

formula_energia_668 <- update(
  formula_alap_668,
  . ~ . + energia_center
)

energia_668 <- do.call(
  bam,
  c(
    list(formula = formula_energia_668),
    kozos_668
  )
)

# 7. Energiaindex és kültéri hőmérséklet
# lineáris interakciója

formula_inter_668 <- update(
  formula_energia_668,
  . ~ . + energia_center:outdoor_center
)

inter_668 <- do.call(
  bam,
  c(
    list(formula = formula_inter_668),
    kozos_668
  )
)

# 8. Modelleredmények

cat("\n--- ENERGIAINDEX FŐHATÁSOS MODELL ---\n")
print(summary(energia_668)$p.table)

cat("\n--- INTERAKCIÓS MODELL ---\n")
print(summary(inter_668)$p.table)

# 9. Modellösszehasonlítás

modellek_668 <- list(
  Alapmodell = alap_668,
  Energiaindex = energia_668,
  Energia_interakcio = inter_668
)

tabla_668 <- bind_rows(
  lapply(names(modellek_668), function(nm) {
    
    m <- modellek_668[[nm]]
    s <- summary(m)
    
    data.frame(
      modell = nm,
      haztartasok =
        n_distinct(gamm_adat_668$homeid),
      megfigyelesek = nobs(m),
      magyarazott_deviancia =
        100 * s$dev.expl,
      korrigalt_R2 = s$r.sq
    )
  })
)

cat("\n--- MODELLÖSSZEHASONLÍTÁS ---\n")

print(
  as.data.frame(tabla_668),
  row.names = FALSE,
  digits = 6
)

cat("\n--- TELJES INTERAKCIÓS GAMM ---\n")
print(summary(inter_668))

# 10. Archiválás

saveRDS(
  list(
    alapmodell = alap_668,
    energia_modell = energia_668,
    interakcios_modell = inter_668,
    osszehasonlitas = tabla_668,
    energiaindex_haztartasonkent = haz_index_668,
    energiaindex_atlag = energia_atlag_668,
    haztartasok = levels(gamm_adat_668$homeid),
    AR_szakaszok = sum(gamm_adat_668$AR_start_668)
  ),
  "IDEAL_GAMM_energiaindex_modellek_668.rds"
)

cat("\nA 668. R-lépés befejeződött.\n")





# 669. R-lépés
# Energiaindex: háztartásszintű érzékenységvizsgálat

library(dplyr)

stopifnot(
  exists("gamm_adat_668"),
  exists("inter_668")
)

# 1. Napi adatok előállítása
# Csak fűtési hónapok, legalább 18 mért óra

napi_669 <- gamm_adat_668 |>
  filter(futesi_szezon) |>
  group_by(
    homeid, datum, energia_index, epulettipus
  ) |>
  summarise(
    meresi_orak = n(),
    belteri_napi_C = mean(temperature_C),
    kulteri_napi_C = mean(outdoor_temp_C),
    honap = as.integer(
      format(first(datetime), "%m", tz = "UTC")
    ),
    .groups = "drop"
  ) |>
  filter(meresi_orak >= 18)

cat("\n--- NAPI FŰTÉSI ADATOK ---\n")

cat("Háztartásnapok:", nrow(napi_669), "\n")
cat(
  "Háztartások:",
  n_distinct(napi_669$homeid), "\n"
)

# 2. Háztartási meredekségek becslése

becsul_669 <- function(adat) {
  
  if (
    nrow(adat) < 30 ||
    !is.finite(sd(adat$kulteri_napi_C)) ||
    sd(adat$kulteri_napi_C) < 1.5
  ) return(NULL)
  
  m <- tryCatch(
    lm(
      belteri_napi_C ~
        kulteri_napi_C + factor(honap),
      data = adat
    ),
    error = function(e) NULL
  )
  
  if (is.null(m)) return(NULL)
  
  b <- coef(m)["kulteri_napi_C"]
  
  if (length(b) != 1 || !is.finite(b)) {
    return(NULL)
  }
  
  data.frame(
    homeid = as.character(adat$homeid[1]),
    energia_index = adat$energia_index[1],
    epulettipus = as.character(adat$epulettipus[1]),
    napok = nrow(adat),
    kulteri_meredekseg = unname(b)
  )
}

haztartasi_669 <- bind_rows(
  lapply(
    split(napi_669, napi_669$homeid, drop = TRUE),
    becsul_669
  )
)

haztartasi_669 <- haztartasi_669 |>
  mutate(
    epulettipus = factor(epulettipus),
    energia_pozitiv = factor(
      if_else(energia_index > 0, "pozitiv", "nulla"),
      levels = c("nulla", "pozitiv")
    )
  )

cat("\n--- ELEMEZHETŐ HÁZTARTÁSOK ---\n")

cat("Összesen:", nrow(haztartasi_669), "\n")

print(table(haztartasi_669$energia_pozitiv))
print(summary(haztartasi_669$napok))
print(summary(haztartasi_669$kulteri_meredekseg))

stopifnot(
  nrow(haztartasi_669) > 20,
  nlevels(droplevels(haztartasi_669$epulettipus)) == 2,
  all(table(haztartasi_669$energia_pozitiv) > 0)
)

# 3. Két háztartásszintű modell
# Minden háztartás egy megfigyelés

modell_folytonos_669 <- lm(
  kulteri_meredekseg ~
    energia_index + epulettipus,
  data = haztartasi_669
)

modell_binary_669 <- lm(
  kulteri_meredekseg ~
    energia_pozitiv + epulettipus,
  data = haztartasi_669
)

# 4. HC3 standard hibák számítása

hc3_669 <- function(modell) {
  
  X <- model.matrix(modell)
  u <- residuals(modell)
  h <- hatvalues(modell)
  
  XtX_inv <- solve(crossprod(X))
  
  V <- XtX_inv %*%
    crossprod(
      X,
      X * (u / (1 - h))^2
    ) %*%
    XtX_inv
  
  b <- coef(modell)
  se <- sqrt(diag(V))
  df <- df.residual(modell)
  
  data.frame(
    valtozo = names(b),
    becsles = unname(b),
    HC3_SE = unname(se),
    p_ertek = unname(
      2 * pt(
        abs(b / se),
        df = df,
        lower.tail = FALSE
      )
    ),
    also_95 = unname(b - qt(0.975, df) * se),
    felso_95 = unname(b + qt(0.975, df) * se)
  )
}

rob_folytonos_669 <- hc3_669(
  modell_folytonos_669
)

rob_binary_669 <- hc3_669(
  modell_binary_669
)

# 5. Eredmények

cat("\n--- FOLYTONOS ENERGIAINDEX ---\n")

print(
  rob_folytonos_669,
  row.names = FALSE,
  digits = 5
)

cat("\n--- NULLA VS. POZITÍV ENERGIAINDEX ---\n")

print(
  rob_binary_669,
  row.names = FALSE,
  digits = 5
)

cat("\n--- MODELLMAGYARÁZÓERŐ ---\n")

cat(
  "Folytonos modell R2:",
  round(summary(modell_folytonos_669)$r.squared, 4),
  "\n"
)

cat(
  "Nulla/pozitív modell R2:",
  round(summary(modell_binary_669)$r.squared, 4),
  "\n"
)

# 6. Összehasonlítás a GAMM eredményével

cat("\n--- GAMM-INTERAKCIÓ ---\n")

print(
  summary(inter_668)$p.table[
    "energia_center:outdoor_center",
    ,
    drop = FALSE
  ]
)

cat("\n--- HÁZTARTÁSSZINTŰ BECSLÉS ---\n")

print(
  rob_folytonos_669 |>
    filter(valtozo == "energia_index")
)

# 7. Archiválás

saveRDS(
  list(
    napi_adat = napi_669,
    haztartasi_meredeksegek = haztartasi_669,
    folytonos_modell = modell_folytonos_669,
    binary_modell = modell_binary_669,
    folytonos_HC3 = rob_folytonos_669,
    binary_HC3 = rob_binary_669
  ),
  "IDEAL_GAMM_energiaindex_robusztussag_669.rds"
)

cat("\nA 669. R-lépés befejeződött.\n")











# 670. R-lépés
# A végleges GAMM közös mintájának ellenőrzése

library(dplyr)

stopifnot(exists("gamm_adat_661"))

# 1. Csak a fűtési időszak és mindkét index

gamm_adat_670 <- gamm_adat_661 |>
  filter(
    futesi_szezon,
    is.finite(anyagi_index),
    is.finite(energia_index)
  ) |>
  arrange(homeid, datetime)

cat("\n--- KÖZÖS ELEMZÉSI MINTA ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_adat_670$homeid), "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_adat_670), "\n"
)

# 2. Háztartásonkénti adatlap
# Minden háztartás csak egyszer szerepel

haz_670 <- gamm_adat_670 |>
  group_by(homeid) |>
  summarise(
    anyagi_index = first(anyagi_index),
    energia_index = first(energia_index),
    
    epulettipus = as.character(
      first(epulettipus)
    ),
    
    epitesi_idoszak = as.character(
      first(epitesi_idoszak)
    ),
    
    letszam = first(letszam),
    
    meresi_orak = n(),
    
    meresi_napok = n_distinct(
      as.Date(datetime, tz = "UTC")
    ),
    
    belteri_atlag_C = mean(temperature_C),
    
    hideg_orak_aranya = mean(
      temperature_C < 18
    ),
    
    kulteri_atlag_C = mean(outdoor_temp_C),
    
    .groups = "drop"
  )

# 3. Kérdőíves indexek

cat("\n--- KÉRDŐÍVES INDEXEK ---\n")

print(summary(haz_670$anyagi_index))
print(summary(haz_670$energia_index))

cat("\nSpearman-korreláció:\n")

print(
  cor.test(
    haz_670$anyagi_index,
    haz_670$energia_index,
    method = "spearman",
    exact = FALSE
  )
)

# 4. Épületjellemzők

cat("\n--- ÉPÜLETTÍPUS ---\n")

print(
  table(
    haz_670$epulettipus,
    useNA = "ifany"
  )
)

cat("\n--- ÉPÍTÉSI IDŐSZAK ---\n")

print(
  table(
    haz_670$epitesi_idoszak,
    useNA = "ifany"
  )
)

cat("\n--- HÁZTARTÁSLÉTSZÁM ---\n")

print(summary(haz_670$letszam))

cat(
  "Hiányzó létszám:",
  sum(is.na(haz_670$letszam)),
  "\n"
)

# 5. A mérési időszakok hossza

cat("\n--- MEGFIGYELÉSI IDŐTARTAM ---\n")

print(summary(haz_670$meresi_napok))

print(summary(haz_670$meresi_orak))

cat(
  "Legalább 30 mérési nap:",
  sum(haz_670$meresi_napok >= 30),
  "\n"
)

cat(
  "Legalább 60 mérési nap:",
  sum(haz_670$meresi_napok >= 60),
  "\n"
)

# 6. Két fűtési szezon lefedettsége
# November-december az adott évhez,
# január-március az előző évhez tartozik.

szezon_670 <- gamm_adat_670 |>
  mutate(
    ev = as.integer(
      format(datetime, "%Y", tz = "UTC")
    ),
    
    honap = as.integer(
      format(datetime, "%m", tz = "UTC")
    ),
    
    szezon_kezdete = if_else(
      honap >= 11,
      ev,
      ev - 1L
    )
  ) |>
  group_by(szezon_kezdete) |>
  summarise(
    haztartasok = n_distinct(homeid),
    orak = n(),
    .groups = "drop"
  )

cat("\n--- FŰTÉSI SZEZONOK ---\n")

print(szezon_670)

# 7. Beltéri hőmérséklet és hideg órák

cat("\n--- BELTÉRI HŐMÉRSÉKLET ---\n")

print(summary(haz_670$belteri_atlag_C))

cat("\n--- 18 C ALATTI ÓRÁK HÁZTARTÁSI ARÁNYA ---\n")

print(summary(
  100 * haz_670$hideg_orak_aranya
))

# 8. Archiválás

saveRDS(
  list(
    kozos_oras_adat = gamm_adat_670,
    haztartasi_adat = haz_670,
    szezon_lefedettseg = szezon_670
  ),
  "IDEAL_GAMM_vegleges_minta_670.rds"
)

cat("\nA 670. R-lépés befejeződött.\n")









# 671. R-lépés
# Fő GAMM: 2017/2018-as fűtési szezon

library(dplyr)
library(mgcv)

stopifnot(exists("gamm_adat_670"))

# 1. Csak a 2017/2018-as fűtési szezon

gamm_671 <- gamm_adat_670 |>
  filter(
    datetime >= as.POSIXct("2017-11-01", tz = "UTC"),
    datetime <  as.POSIXct("2018-04-01", tz = "UTC")
  ) |>
  mutate(
    datum_671 = as.Date(datetime, tz = "UTC")
  )

# 2. Legalább 18 mért óra egy napon

jo_napok_671 <- gamm_671 |>
  count(homeid, datum_671, name = "meresi_orak") |>
  filter(meresi_orak >= 18)

# 3. Legalább 30 megfelelő mérési nap háztartásonként

jo_hazak_671 <- jo_napok_671 |>
  count(homeid, name = "jo_napok") |>
  filter(jo_napok >= 30)

gamm_671 <- gamm_671 |>
  semi_join(
    jo_napok_671,
    by = c("homeid", "datum_671")
  ) |>
  semi_join(
    jo_hazak_671,
    by = "homeid"
  )

cat("\n--- ADATMINŐSÉGI SZŰRÉS ---\n")

cat(
  "Legalább 30 megfelelő napos háztartások:",
  n_distinct(gamm_671$homeid), "\n"
)

cat(
  "Megmaradt órás megfigyelések:",
  nrow(gamm_671), "\n"
)

# 4. Háztartáslétszám ellenőrzése

haz_letszam_671 <- gamm_671 |>
  distinct(homeid, letszam)

cat(
  "Nulla létszámú háztartások:",
  sum(haz_letszam_671$letszam == 0, na.rm = TRUE),
  "\n"
)

cat(
  "Hiányzó létszámú háztartások:",
  sum(is.na(haz_letszam_671$letszam)),
  "\n"
)

gamm_671 <- gamm_671 |>
  filter(
    is.finite(letszam),
    letszam > 0
  )

# 5. Építési időszak összevonása

gamm_671 <- gamm_671 |>
  mutate(
    epites_kat = case_when(
      epitesi_idoszak %in% c(
        "Before 1850", "1850-1899", "1900-1918"
      ) ~ "1919_elott",
      
      epitesi_idoszak %in% c(
        "1919-1930", "1931-1944"
      ) ~ "1919_1944",
      
      epitesi_idoszak %in% c(
        "1945-1964", "1965-1980"
      ) ~ "1945_1980",
      
      epitesi_idoszak %in% c(
        "1981-1990", "1991-1995",
        "1996-2001", "2002 or later"
      ) ~ "1981_utan",
      
      TRUE ~ NA_character_
    ),
    
    epites_kat = factor(
      epites_kat,
      levels = c(
        "1919_elott",
        "1919_1944",
        "1945_1980",
        "1981_utan"
      )
    ),
    
    epulettipus = factor(epulettipus),
    homeid = droplevels(factor(homeid))
  )

cat("\n--- ÉPÍTÉSI KATEGÓRIÁK ---\n")

print(
  gamm_671 |>
    distinct(homeid, epites_kat) |>
    count(epites_kat)
)

stopifnot(
  !anyNA(gamm_671$epites_kat),
  nlevels(gamm_671$epulettipus) == 2
)

# 6. Indexek központosítása
# Háztartásonként egyetlen érték alapján

haz_index_671 <- gamm_671 |>
  distinct(
    homeid, anyagi_index,
    energia_index, letszam
  )

anyagi_atlag_671 <- mean(haz_index_671$anyagi_index)
energia_atlag_671 <- mean(haz_index_671$energia_index)
letszam_atlag_671 <- mean(haz_index_671$letszam)

gamm_671 <- gamm_671 |>
  mutate(
    anyagi_center = anyagi_index - anyagi_atlag_671,
    energia_center = energia_index - energia_atlag_671,
    letszam_center = letszam - letszam_atlag_671,
    
    outdoor_center = outdoor_temp_C - 5,
    
    # Házak és lakások eltérő kültéri meredeksége
    haz_kulteri = as.numeric(
      epulettipus == "house_or_bungalow"
    ) * outdoor_center,
    
    # A szezonon belüli nap sorszáma
    nap_szezon = as.numeric(
      datum_671 - as.Date("2017-11-01")
    ) + 1
  ) |>
  arrange(homeid, datetime)

# 7. AR(1)-szakaszok újraszámítása

gamm_671 <- gamm_671 |>
  group_by(homeid) |>
  mutate(
    ora_elteres = as.numeric(
      difftime(
        datetime, lag(datetime),
        units = "hours"
      )
    ),
    
    AR_start_671 = is.na(ora_elteres) |
      abs(ora_elteres - 1) > 0.001
  ) |>
  ungroup()

stopifnot(
  !anyNA(gamm_671$AR_start_671),
  !anyNA(gamm_671$anyagi_center),
  !anyNA(gamm_671$energia_center),
  !anyNA(gamm_671$letszam_center)
)

cat("\n--- FŐMODELL MINTÁJA ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_671$homeid), "\n"
)

cat(
  "Megfigyelések:",
  nrow(gamm_671), "\n"
)

cat(
  "AR(1)-szakaszok:",
  sum(gamm_671$AR_start_671), "\n"
)

# 8. Társadalmi-lakhatási GAMM
# A szezonon belüli időt nem ciklikusan kezeljük.

gamm_fo_671 <- bam(
  temperature_C ~
    
    anyagi_center +
    energia_center +
    epulettipus +
    epites_kat +
    letszam_center +
    
    # Kültéri hőmérséklettel való
    # eltérő kapcsolatok
    anyagi_center:outdoor_center +
    energia_center:outdoor_center +
    haz_kulteri +
    
    # Kültéri hőmérséklet nemlineáris hatása
    s(outdoor_temp_C, k = 20) +
    
    # Napi és szezonon belüli mintázatok
    s(ora, bs = "cc", k = 16) +
    s(nap_szezon, k = 20) +
    
    ti(
      ora, nap_szezon,
      bs = c("cc", "cr"),
      k = c(8, 8)
    ) +
    
    # Háztartási véletlen intercept
    s(homeid, bs = "re"),
  
  data = gamm_671,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_671$AR_start_671,
  
  knots = list(
    ora = c(-0.5, 23.5)
  )
)

# 9. Eredmények

cat("\n--- TÁRSADALMI-LAKHATÁSI GAMM ---\n")

print(summary(gamm_fo_671))

cat("\n--- TÁRSADALMI ÉS LAKHATÁSI EGYÜTTHATÓK ---\n")

print(
  summary(gamm_fo_671)$p.table,
  digits = 5
)

# 10. Reziduális autokorreláció:
# standardizált reziduumokkal, 1 és 24 óránál

r_671 <- as.numeric(gamm_fo_671$std.rsd)

kor_lag_671 <- function(k) {
  
  i <- seq.int(k + 1L, nrow(gamm_671))
  j <- i - k
  
  megfelelo <- (
    as.character(gamm_671$homeid[i]) ==
      as.character(gamm_671$homeid[j])
  ) & (
    abs(
      as.numeric(gamm_671$datetime[i]) -
        as.numeric(gamm_671$datetime[j]) -
        k * 3600
    ) < 1
  )
  
  cor(
    r_671[i[megfelelo]],
    r_671[j[megfelelo]],
    use = "complete.obs"
  )
}

cat("\n--- REZIDUÁLIS AUTOKORRELÁCIÓ ---\n")

cat(
  "Lag-1:",
  round(kor_lag_671(1), 4),
  "\n"
)

cat(
  "Lag-24:",
  round(kor_lag_671(24), 4),
  "\n"
)

# 11. Archiválás

saveRDS(
  list(
    modell = gamm_fo_671,
    modelladat = gamm_671,
    haztartasi_indexek = haz_index_671,
    AR_rho = 0.96,
    AR_szakaszok = sum(gamm_671$AR_start_671),
    lag1 = kor_lag_671(1),
    lag24 = kor_lag_671(24)
  ),
  "IDEAL_GAMM_futesi_fomodell_671.rds"
)

cat("\nA 671. R-lépés befejeződött.\n")




# 672. R-lépés
# Hétköznapi és hétvégi beltéri hőmérsékleti mintázatok

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_671"),
  exists("gamm_fo_671")
)

# 1. Hétvége azonosítása
# ISO hétköznap: hétfő = 1, vasárnap = 7

gamm_672 <- gamm_671 |>
  mutate(
    het_napja = as.integer(
      format(datum_671, "%u")
    ),
    
    hetvege = factor(
      if_else(
        het_napja >= 6,
        "hetvege",
        "hetkoznap"
      ),
      levels = c("hetkoznap", "hetvege")
    ),
    
    # Rendezett faktor:
    # a simítófüggvény a hétvégék
    # hétköznaphoz képesti eltérését becsüli
    hetvege_rend = ordered(
      as.character(hetvege),
      levels = c("hetkoznap", "hetvege")
    )
  )

cat("\n--- HÉTKÖZNAPOK ÉS HÉTVÉGÉK ---\n")

print(
  gamm_672 |>
    distinct(homeid, datum_671, hetvege) |>
    count(hetvege, name = "haztartasnapok")
)

cat("\nÓrás megfigyelések:\n")
print(table(gamm_672$hetvege))

stopifnot(
  !anyNA(gamm_672$hetvege),
  nrow(gamm_672) == nrow(gamm_671)
)

# 2. A korábbi modell bővítése
# Hétvégi főhatás + eltérő napi görbe

formula_672 <- update(
  formula(gamm_fo_671),
  
  . ~ . +
    hetvege +
    s(
      ora,
      by = hetvege_rend,
      bs = "cc",
      k = 10
    )
)

gamm_hetvege_672 <- bam(
  formula_672,
  
  data = gamm_672,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_672$AR_start_671,
  
  knots = list(
    ora = c(-0.5, 23.5)
  )
)

# 3. Modellösszefoglalás

cat("\n--- HÉTVÉGI GAMM ---\n")

print(summary(gamm_hetvege_672))

# 4. Modellmutatók összehasonlítása

tabla_672 <- data.frame(
  modell = c(
    "671. főmodell",
    "672. hétvégi modell"
  ),
  
  megfigyelesek = c(
    nobs(gamm_fo_671),
    nobs(gamm_hetvege_672)
  ),
  
  magyarazott_deviancia = 100 * c(
    summary(gamm_fo_671)$dev.expl,
    summary(gamm_hetvege_672)$dev.expl
  ),
  
  korrigalt_R2 = c(
    summary(gamm_fo_671)$r.sq,
    summary(gamm_hetvege_672)$r.sq
  )
)

cat("\n--- MODELLÖSSZEHASONLÍTÁS ---\n")

print(
  tabla_672,
  row.names = FALSE,
  digits = 5
)

# 5. Modellalapú hétvége-hétköznap
# különbség óránként
#
# Az összes többi változót változatlanul
# tartjuk ugyanannál a referenciaháztartásnál.

uj_adat_672 <- gamm_672[
  rep(1, 48),
  ,
  drop = FALSE
]

uj_adat_672$ora <- rep(0:23, 2)

uj_adat_672$hetvege <- factor(
  rep(
    c("hetkoznap", "hetvege"),
    each = 24
  ),
  levels = c("hetkoznap", "hetvege")
)

uj_adat_672$hetvege_rend <- ordered(
  as.character(uj_adat_672$hetvege),
  levels = c("hetkoznap", "hetvege")
)

# Predikciós mátrix:
# a két napi görbe különbsége

X_672 <- predict(
  gamm_hetvege_672,
  newdata = uj_adat_672,
  type = "lpmatrix"
)

D_672 <- X_672[25:48, , drop = FALSE] -
  X_672[1:24, , drop = FALSE]

b_672 <- coef(gamm_hetvege_672)
V_672 <- vcov(gamm_hetvege_672)

becsles_672 <- as.numeric(
  D_672 %*% b_672
)

# Modellfeltételeken alapuló,
# előzetes standard hibák

se_672 <- sqrt(
  rowSums(
    (D_672 %*% V_672) * D_672
  )
)

napi_kulonbseg_672 <- data.frame(
  ora = 0:23,
  
  hetvege_minusz_hetkoznap_C =
    becsles_672,
  
  also_95 = becsles_672 - 1.96 * se_672,
  
  felso_95 = becsles_672 + 1.96 * se_672
)

cat("\n--- HÉTVÉGI KÜLÖNBSÉGEK ÓRÁNKÉNT ---\n")

print(
  napi_kulonbseg_672,
  row.names = FALSE,
  digits = 4
)

cat("\n--- NAPI KÜLÖNBSÉGEK ÖSSZEFOGLALÁSA ---\n")

print(summary(
  napi_kulonbseg_672$
    hetvege_minusz_hetkoznap_C
))

# 6. Ábra: hétvége mínusz hétköznap

plot(
  napi_kulonbseg_672$ora,
  napi_kulonbseg_672$
    hetvege_minusz_hetkoznap_C,
  
  type = "l",
  lwd = 2,
  
  xlab = "Napszak (óra)",
  ylab = "Hétvége mínusz hétköznap (°C)",
  
  main = "Beltéri hőmérséklet: hétvégi eltérés"
)

abline(h = 0, lty = 2)

# 7. Reziduális autokorreláció ellenőrzése

rez_672 <- as.numeric(
  gamm_hetvege_672$std.rsd
)

lag_kor_672 <- function(k) {
  
  i <- seq.int(
    k + 1L,
    nrow(gamm_672)
  )
  
  j <- i - k
  
  jo <- (
    as.character(gamm_672$homeid[i]) ==
      as.character(gamm_672$homeid[j])
  ) & (
    abs(
      as.numeric(gamm_672$datetime[i]) -
        as.numeric(gamm_672$datetime[j]) -
        k * 3600
    ) < 1
  )
  
  cor(
    rez_672[i[jo]],
    rez_672[j[jo]],
    use = "complete.obs"
  )
}

cat("\n--- REZIDUÁLIS AUTOKORRELÁCIÓ ---\n")

cat(
  "Korábbi lag-1:", round(kor_lag_671(1), 4),
  "\nÚj lag-1:", round(lag_kor_672(1), 4),
  "\n"
)

cat(
  "Korábbi lag-24:", round(kor_lag_671(24), 4),
  "\nÚj lag-24:", round(lag_kor_672(24), 4),
  "\n"
)

# 8. Archiválás

saveRDS(
  list(
    modell = gamm_hetvege_672,
    modellosszehasonlitas = tabla_672,
    orankenti_kulonbseg = napi_kulonbseg_672,
    lag1 = lag_kor_672(1),
    lag24 = lag_kor_672(24)
  ),
  
  "IDEAL_GAMM_hetvegi_mintazatok_672.rds"
)

cat("\nA 672. R-lépés befejeződött.\n")




# 673. R-lépés
# Gázfogyasztási adatok feltérképezése
# a napi GAMM előtt

library(dplyr)

stopifnot(exists("gamm_672"))

# 1. Korábbi gázadat-objektumok

gaz_objektumok_673 <- c(
  "gas_teljes",
  "gas_teljes_lefedettseg",
  "gaz_havi_fogyasztas_351",
  "winter_propagation",
  "winter_monthly_coverage"
)

cat("\n--- GÁZADAT-OBJEKTUMOK ---\n")

for (nev in gaz_objektumok_673) {
  
  cat("\n============================\n")
  cat("Objektum:", nev, "\n")
  
  if (!exists(nev, inherits = TRUE)) {
    cat("Nem található.\n")
    next
  }
  
  x <- get(nev)
  
  cat("Osztály:", paste(class(x), collapse = ", "), "\n")
  
  if (is.data.frame(x)) {
    
    cat("Sorok:", nrow(x), "\n")
    cat("Oszlopok:", ncol(x), "\n")
    
    cat("Oszlopnevek:\n")
    print(names(x))
    
    cat("Első 3 sor:\n")
    print(head(x, 3))
    
  } else {
    
    cat("Objektum mérete:\n")
    print(dim(x))
  }
}

# 2. A hőmérsékleti főminta háztartásai

fo_hazak_673 <- unique(
  as.character(gamm_672$homeid)
)

cat("\n--- HŐMÉRSÉKLETI FŐMINTA ---\n")

cat(
  "Háztartások száma:",
  length(fo_hazak_673),
  "\n"
)

# 3. Átfedés a gázadatokkal
# Csak akkor számoljuk ki,
# ha van homeid nevű változó.

cat("\n--- GÁZADATOK HÁZTARTÁSI ÁTFEDÉSE ---\n")

for (nev in gaz_objektumok_673) {
  
  if (!exists(nev, inherits = TRUE)) next
  
  x <- get(nev)
  
  if (!is.data.frame(x)) next
  
  if (!"homeid" %in% names(x)) {
    cat(nev, ": nincs homeid oszlop\n")
    next
  }
  
  gaz_hazak <- unique(
    as.character(x$homeid)
  )
  
  kozos_hazak <- intersect(
    fo_hazak_673,
    gaz_hazak
  )
  
  cat(
    nev, ":",
    length(gaz_hazak), "gázháztartás,",
    length(kozos_hazak),
    "közös a főmintával\n"
  )
}

# 4. A gas_teljes idő- és értékváltozói

if (exists("gas_teljes")) {
  
  cat("\n--- GAS_TELJES ADATTÍPUSOK ---\n")
  
  print(
    vapply(
      gas_teljes,
      function(x) paste(class(x), collapse = "/"),
      character(1)
    )
  )
  
  cat("\nHiányzó értékek oszloponként:\n")
  
  print(
    colSums(is.na(gas_teljes))
  )
}

cat("\nA 673. R-lépés befejeződött.\n")










# 674. R-lépés
# Gázfogyasztás és beltéri hőmérséklet:
# közös órák, napi lefedettség és adatminőség

library(dplyr)

stopifnot(
  exists("gas_teljes"),
  exists("gamm_672")
)

# 1. A főminta háztartásai

hazak_674 <- unique(
  as.character(gamm_672$homeid)
)

kezdet_674 <- as.POSIXct(
  "2017-11-01 00:00:00",
  tz = "UTC"
)

veg_674 <- as.POSIXct(
  "2018-04-01 00:00:00",
  tz = "UTC"
)

# 2. Gázadatok szűrése

gaz_674 <- gas_teljes |>
  filter(
    homeid %in% hazak_674,
    datetime >= kezdet_674,
    datetime < veg_674
  ) |>
  arrange(homeid, datetime) |>
  mutate(
    datum = as.Date(datetime, tz = "UTC")
  )

cat("\n--- GÁZADATOK A FŐIDŐSZAKBAN ---\n")

cat("Gázrekordok:", nrow(gaz_674), "\n")

cat(
  "Háztartások:",
  n_distinct(gaz_674$homeid),
  "\n"
)

# 3. Ellenőrzés: egyedi háztartás-óra kulcs

duplikatum_674 <- gaz_674 |>
  count(homeid, datetime) |>
  filter(n > 1)

cat("\nDuplikált háztartás-időpontok:\n")
print(nrow(duplikatum_674))

# 4. Gázfogyasztási értékek

cat("\n--- GÁZFOGYASZTÁSI ÉRTÉKEK ---\n")

print(summary(gaz_674$gas_Wh))

cat(
  "Nulla fogyasztási rekordok:",
  sum(gaz_674$gas_Wh == 0),
  "\n"
)

cat(
  "Negatív fogyasztási rekordok:",
  sum(gaz_674$gas_Wh < 0),
  "\n"
)

cat("\nFogyasztási percentilisek (Wh):\n")

print(
  quantile(
    gaz_674$gas_Wh,
    probs = c(
      0, 0.25, 0.5, 0.75,
      0.9, 0.99, 0.999, 1
    ),
    na.rm = TRUE
  )
)

# 5. Mérési megszakítások

cat("\n--- MÉRÉSI MEGSZAKÍTÁSOK ---\n")

print(summary(
  gaz_674$hours_since_previous
))

cat(
  "Egymást követő órás rekordok:",
  sum(
    gaz_674$hours_since_previous == 1,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Egy óránál nagyobb megszakítás után:",
  sum(
    gaz_674$hours_since_previous > 1,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Hiányzó előző mérési időköz:",
  sum(is.na(gaz_674$hours_since_previous)),
  "\n"
)

# 6. Beltéri hőmérsékleti órák

hom_674 <- gamm_672 |>
  transmute(
    homeid = as.character(homeid),
    datetime,
    datum = as.Date(datetime, tz = "UTC"),
    temperature_C,
    outdoor_temp_C
  )

# 7. Közös órák meghatározása

stopifnot(
  nrow(duplikatum_674) == 0,
  !anyDuplicated(
    hom_674[c("homeid", "datetime")]
  )
)

kozos_orak_674 <- hom_674 |>
  inner_join(
    gaz_674 |>
      select(
        homeid,
        datetime,
        gas_Wh,
        hours_since_previous
      ),
    by = c("homeid", "datetime")
  )

cat("\n--- KÖZÖS ÓRÁS ADATOK ---\n")

cat(
  "Közös órák száma:",
  nrow(kozos_orak_674),
  "\n"
)

cat(
  "Közös háztartások:",
  n_distinct(kozos_orak_674$homeid),
  "\n"
)

cat(
  "Hőmérsékleti órákból párosítható (%):",
  round(
    100 * nrow(kozos_orak_674) /
      nrow(hom_674),
    2
  ),
  "\n"
)

# 8. Napi közös lefedettség
# UTC napokat használunk, tehát
# egy napon 24 elvárt órával számolunk.

napi_674 <- kozos_orak_674 |>
  group_by(homeid, datum) |>
  summarise(
    kozos_orak = n(),
    
    # Előzetes összeg, még nem a
    # végleges napi fogyasztás.
    gaz_Wh_megfigyelt = sum(gas_Wh),
    
    nulla_gaz_orak = sum(gas_Wh == 0),
    
    megszakitas_utan = sum(
      hours_since_previous > 1,
      na.rm = TRUE
    ),
    
    belteri_atlag_C = mean(temperature_C),
    kulteri_atlag_C = mean(outdoor_temp_C),
    
    .groups = "drop"
  ) |>
  mutate(
    lefedettseg = kozos_orak / 24,
    
    honap = format(datum, "%Y-%m"),
    
    hetvege = as.integer(
      format(datum, "%u")
    ) >= 6
  )

cat("\n--- NAPI LEFEDETTSÉG ---\n")

print(summary(napi_674$kozos_orak))

cat(
  "Legalább 18 közös órás nap:",
  sum(napi_674$kozos_orak >= 18),
  "\n"
)

cat(
  "Legalább 20 közös órás nap:",
  sum(napi_674$kozos_orak >= 20),
  "\n"
)

cat(
  "Mind a 24 órában közös mérés:",
  sum(napi_674$kozos_orak == 24),
  "\n"
)

# 9. Háztartások lefedettsége
# a különböző napi küszöböknél

haz_lefedettseg_674 <- napi_674 |>
  group_by(homeid) |>
  summarise(
    napok_18 = sum(kozos_orak >= 18),
    napok_20 = sum(kozos_orak >= 20),
    napok_24 = sum(kozos_orak == 24),
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LEFEDETTSÉG ---\n")

print(summary(haz_lefedettseg_674))

cat(
  "Legalább 30 nap, napi >=18 órával:",
  sum(haz_lefedettseg_674$napok_18 >= 30),
  "\n"
)

cat(
  "Legalább 30 nap, napi >=20 órával:",
  sum(haz_lefedettseg_674$napok_20 >= 30),
  "\n"
)

cat(
  "Legalább 30 teljes, 24 órás nap:",
  sum(haz_lefedettseg_674$napok_24 >= 30),
  "\n"
)

# 10. Havi lefedettség

havi_674 <- napi_674 |>
  group_by(honap) |>
  summarise(
    haztartasok = n_distinct(homeid),
    napok_18 = sum(kozos_orak >= 18),
    napok_20 = sum(kozos_orak >= 20),
    napok_24 = sum(kozos_orak == 24),
    .groups = "drop"
  )

cat("\n--- HAVI LEFEDETTSÉG ---\n")

print(havi_674)

# 11. Az előzetes napi fogyasztási
# értékek szélsőségeinek ellenőrzése

cat("\n--- TELJES, 24 ÓRÁS NAPOK ---\n")

teljes_napok_674 <- napi_674 |>
  filter(kozos_orak == 24)

print(
  summary(
    teljes_napok_674$gaz_Wh_megfigyelt / 1000
  )
)

cat("\nNapi megfigyelt fogyasztás (kWh), percentilisek:\n")

if (nrow(teljes_napok_674) > 0) {
  
  print(
    quantile(
      teljes_napok_674$gaz_Wh_megfigyelt / 1000,
      probs = c(0, 0.5, 0.9, 0.99, 1),
      na.rm = TRUE
    )
  )
}

# 12. Mentés

saveRDS(
  list(
    kozos_orak = kozos_orak_674,
    napi_ellenorzes = napi_674,
    haztartasi_lefedettseg = haz_lefedettseg_674,
    havi_lefedettseg = havi_674
  ),
  "IDEAL_GAMM_gaz_napi_lefedettseg_674.rds"
)

cat("\nA 674. R-lépés befejeződött.\n")


# 675. R-lépés
# Gázadatok és propagation összekapcsolása
# 2017. december – 2018. február

library(dplyr)

stopifnot(
  exists("gas_teljes"),
  exists("winter_propagation"),
  exists("gamm_672")
)

# 1. A hőmérsékleti főminta háztartásai

fo_hazak_675 <- unique(
  as.character(gamm_672$homeid)
)

# 2. Propagation időpontok órára igazítása
# A forrásban például 00:59:58 szerepel,
# amit a 00:00-kor kezdődő órához rendelünk.

prop_675 <- winter_propagation |>
  filter(homeid %in% fo_hazak_675) |>
  mutate(
    datetime = as.POSIXct(
      floor(as.numeric(time) / 3600) * 3600,
      origin = "1970-01-01",
      tz = "UTC"
    )
  ) |>
  filter(
    datetime >= as.POSIXct(
      "2017-12-01", tz = "UTC"
    ),
    datetime < as.POSIXct(
      "2018-03-01", tz = "UTC"
    )
  ) |>
  select(
    homeid,
    datetime,
    propagation_pct
  ) |>
  arrange(homeid, datetime)

cat("\n--- PROPAGATION ADATOK ---\n")

cat("Órás rekordok:", nrow(prop_675), "\n")

cat(
  "Háztartások:",
  n_distinct(prop_675$homeid),
  "\n"
)

cat(
  "Duplikált háztartás-óra:",
  sum(duplicated(prop_675[c("homeid", "datetime")])),
  "\n"
)

print(summary(prop_675$propagation_pct))

stopifnot(
  !anyDuplicated(
    prop_675[c("homeid", "datetime")]
  )
)

# 3. Gázadatok a három téli hónapban

gaz_675 <- gas_teljes |>
  filter(
    homeid %in% prop_675$homeid,
    datetime >= as.POSIXct(
      "2017-12-01", tz = "UTC"
    ),
    datetime < as.POSIXct(
      "2018-03-01", tz = "UTC"
    )
  ) |>
  select(
    homeid,
    datetime,
    gas_Wh,
    hours_since_previous
  )

stopifnot(
  !anyDuplicated(
    gaz_675[c("homeid", "datetime")]
  )
)

# 4. Beltéri hőmérsékleti mérési órák

hom_675 <- gamm_672 |>
  transmute(
    homeid = as.character(homeid),
    datetime,
    van_homerseklet = TRUE
  ) |>
  filter(
    datetime >= as.POSIXct(
      "2017-12-01", tz = "UTC"
    ),
    datetime < as.POSIXct(
      "2018-03-01", tz = "UTC"
    )
  )

# 5. Órás adatbázis összeállítása
# A propagation adatok adják az órás alapot.

oras_675 <- prop_675 |>
  left_join(
    gaz_675,
    by = c("homeid", "datetime")
  ) |>
  left_join(
    hom_675,
    by = c("homeid", "datetime")
  ) |>
  mutate(
    van_gazrekord = !is.na(gas_Wh),
    
    van_homerseklet = if_else(
      is.na(van_homerseklet),
      FALSE,
      van_homerseklet
    ),
    
    jo_propagation = !is.na(propagation_pct) &
      propagation_pct >= 80,
    
    # Ezek LEHETSÉGES nulla fogyasztású órák,
    # nem bizonyított nullák.
    lehetseges_nulla = !van_gazrekord &
      jo_propagation,
    
    prop_kategoria = case_when(
      is.na(propagation_pct) ~ "Hianyzo",
      propagation_pct == 0 ~ "0%",
      propagation_pct < 50 ~ "1-49%",
      propagation_pct < 80 ~ "50-79%",
      TRUE ~ "80-100%"
    )
  )

stopifnot(
  nrow(oras_675) == nrow(prop_675)
)

# 6. Gázrekordok előfordulása
# propagation kategóriák szerint

prop_tabla_675 <- oras_675 |>
  group_by(prop_kategoria) |>
  summarise(
    osszes_ora = n(),
    gazrekordos_ora = sum(van_gazrekord),
    
    gaz_nelkuli_ora = sum(!van_gazrekord),
    
    gazrekord_arany = 100 * mean(van_gazrekord),
    
    .groups = "drop"
  ) |>
  arrange(prop_kategoria)

cat("\n--- GÁZREKORD ÉS PROPAGATION ---\n")

print(
  as.data.frame(prop_tabla_675),
  row.names = FALSE
)

cat(
  "\nJó propagation mellett gázrekord nélküli órák:",
  sum(oras_675$lehetseges_nulla),
  "\n"
)

# 7. Gázrekordok vizsgálata
# az előző rekord óta eltelt idő szerint

gaz_reszlet_675 <- gaz_675 |>
  mutate(
    szunet_kategoria = case_when(
      is.na(hours_since_previous) ~ "Ismeretlen",
      hours_since_previous == 1 ~ "1 ora",
      hours_since_previous == 2 ~ "2 ora",
      hours_since_previous <= 6 ~ "3-6 ora",
      hours_since_previous <= 24 ~ "7-24 ora",
      TRUE ~ "24 ora felett"
    ),
    
    szunet_kategoria = factor(
      szunet_kategoria,
      levels = c(
        "1 ora",
        "2 ora",
        "3-6 ora",
        "7-24 ora",
        "24 ora felett",
        "Ismeretlen"
      )
    )
  )

szunet_tabla_675 <- gaz_reszlet_675 |>
  group_by(szunet_kategoria) |>
  summarise(
    rekordok = n(),
    
    median_Wh = median(gas_Wh),
    
    p99_Wh = unname(
      quantile(gas_Wh, 0.99)
    ),
    
    maximum_Wh = max(gas_Wh),
    
    teljes_Wh = sum(gas_Wh),
    
    .groups = "drop"
  ) |>
  mutate(
    energia_reszesedes_pct =
      100 * teljes_Wh / sum(teljes_Wh)
  )

cat("\n--- FOGYASZTÁS A MÉRÉSI IDŐKÖZ SZERINT ---\n")

print(
  as.data.frame(szunet_tabla_675),
  row.names = FALSE
)

# 8. A legnagyobb gázrekordok
# és az előző mérés óta eltelt idő

szelsosegek_675 <- gaz_675 |>
  left_join(
    prop_675,
    by = c("homeid", "datetime")
  ) |>
  arrange(desc(gas_Wh)) |>
  slice_head(n = 15)

cat("\n--- 15 LEGNAGYOBB GÁZREKORD ---\n")

print(
  as.data.frame(szelsosegek_675),
  row.names = FALSE
)

# 9. Napi lefedettség
# Propagation és beltéri hőmérséklet alapján

napi_675 <- oras_675 |>
  mutate(
    datum = as.Date(datetime, tz = "UTC")
  ) |>
  group_by(homeid, datum) |>
  summarise(
    propagation_jo_orak = sum(jo_propagation),
    
    homersekleti_orak = sum(van_homerseklet),
    
    gazrekordos_orak = sum(van_gazrekord),
    
    lehetseges_nulla_orak =
      sum(lehetseges_nulla),
    
    .groups = "drop"
  ) |>
  mutate(
    # Diagnosztikai minőségi feltétel,
    # nem a végleges fogyasztási szűrés.
    elozetesen_jo_nap =
      propagation_jo_orak >= 20 &
      homersekleti_orak >= 18
  )

cat("\n--- NAPI LEFEDETTSÉG ---\n")

print(summary(
  napi_675$propagation_jo_orak
))

print(summary(
  napi_675$gazrekordos_orak
))

cat(
  "Előzetesen jó napok:",
  sum(napi_675$elozetesen_jo_nap),
  "\n"
)

# 10. Háztartásszintű lefedettség

haz_675 <- napi_675 |>
  group_by(homeid) |>
  summarise(
    jo_napok = sum(elozetesen_jo_nap),
    propagation_jo_orak =
      sum(propagation_jo_orak),
    gazrekordos_orak =
      sum(gazrekordos_orak),
    lehetseges_nulla_orak =
      sum(lehetseges_nulla_orak),
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LEFEDETTSÉG ---\n")

print(summary(haz_675$jo_napok))

cat(
  "Legalább 30 előzetesen jó nappal:",
  sum(haz_675$jo_napok >= 30),
  "\n"
)

cat(
  "Legalább 60 előzetesen jó nappal:",
  sum(haz_675$jo_napok >= 60),
  "\n"
)

# 11. Mentés

saveRDS(
  list(
    oras_adat = oras_675,
    propagation_osszehasonlitas = prop_tabla_675,
    szunet_osszehasonlitas = szunet_tabla_675,
    legnagyobb_gazrekordok = szelsosegek_675,
    napi_lefedettseg = napi_675,
    haztartasi_lefedettseg = haz_675
  ),
  "IDEAL_GAMM_gaz_propagation_675.rds"
)

cat("\nA 675. R-lépés befejeződött.\n")




# 676. R-lépés
# Napi gázfogyasztás: hosszú megszakítások
# és naphatáron átnyúló fogyasztási rekordok

library(dplyr)

stopifnot(
  exists("napi_675"),
  exists("gaz_675"),
  exists("haz_675"),
  exists("gas_teljes")
)

# 1. Előzetes napi és háztartási minőség

jo_hazak_676 <- haz_675 |>
  filter(jo_napok >= 30) |>
  pull(homeid)

napok_676 <- napi_675 |>
  filter(
    homeid %in% jo_hazak_676,
    elozetesen_jo_nap
  )

cat("\n--- ELŐZETES MINTA ---\n")
cat("Háztartások:", n_distinct(napok_676$homeid), "\n")
cat("Háztartásnapok:", nrow(napok_676), "\n")

# 2. Gázrekordok időközének osztályozása

gaz_vizsg_676 <- gaz_675 |>
  filter(homeid %in% jo_hazak_676) |>
  mutate(
    datum = as.Date(datetime, tz = "UTC"),
    
    ora_koz = hours_since_previous,
    
    # A rekordhoz tartozó időköz
    # lehetséges legkorábbi órája
    elso_ora = datetime -
      (ora_koz - 1) * 3600,
    
    # Az energiát több naptári napra
    # is érintheti a rekord.
    napot_atlep = !is.na(ora_koz) &
      ora_koz > 1 &
      as.Date(elso_ora, tz = "UTC") < datum,
    
    kategoria = case_when(
      is.na(ora_koz) ~ "Ismeretlen",
      ora_koz == 1 ~ "1 ora",
      ora_koz <= 6 ~ "2-6 ora",
      ora_koz <= 24 ~ "7-24 ora",
      TRUE ~ "24 ora felett"
    )
  )

# 3. A megfelelő napokon végződő rekordok

rekord_nap_676 <- gaz_vizsg_676 |>
  semi_join(
    napok_676,
    by = c("homeid", "datum")
  ) |>
  group_by(homeid, datum) |>
  summarise(
    gazrekordok = n(),
    
    atnyulo_rekordok = sum(
      napot_atlep, na.rm = TRUE
    ),
    
    atnyulo_Wh = sum(
      gas_Wh[napot_atlep],
      na.rm = TRUE
    ),
    
    atnyulo_24felett = sum(
      ora_koz > 24,
      na.rm = TRUE
    ),
    
    maximum_rekord_Wh = max(gas_Wh),
    
    .groups = "drop"
  )

napok_676 <- napok_676 |>
  left_join(
    rekord_nap_676,
    by = c("homeid", "datum")
  ) |>
  mutate(
    gazrekordok = coalesce(gazrekordok, 0L),
    
    atnyulo_rekordok =
      coalesce(atnyulo_rekordok, 0L),
    
    atnyulo_Wh =
      coalesce(atnyulo_Wh, 0),
    
    atnyulo_24felett =
      coalesce(atnyulo_24felett, 0L)
  )

# 4. Hosszú, 24 óránál nagyobb szünetek
# a teljes forrásból, márciusi végződésű
# rekordokkal együtt.
#
# A szünet több napot is érinthet;
# nem csupán a lezáró napot jelöljük.

hosszu_676 <- gas_teljes |>
  filter(
    homeid %in% jo_hazak_676,
    is.finite(hours_since_previous),
    hours_since_previous > 24,
    
    datetime >= as.POSIXct(
      "2017-12-01", tz = "UTC"
    ),
    
    datetime < as.POSIXct(
      "2018-04-01", tz = "UTC"
    )
  ) |>
  mutate(
    szakasz_kezdete =
      datetime - hours_since_previous * 3600,
    
    szakasz_elso_oraja =
      szakasz_kezdete + 3600
  ) |>
  filter(
    szakasz_elso_oraja <
      as.POSIXct("2018-03-01", tz = "UTC")
  )

# 5. Érintett naptári napok kijelölése

hosszu_napok_676 <- bind_rows(
  lapply(seq_len(nrow(hosszu_676)), function(i) {
    
    x <- hosszu_676[i, ]
    
    elso_nap <- max(
      as.Date(x$szakasz_elso_oraja, tz = "UTC"),
      as.Date("2017-12-01")
    )
    
    utolso_nap <- min(
      as.Date(x$datetime, tz = "UTC"),
      as.Date("2018-02-28")
    )
    
    if (elso_nap > utolso_nap) {
      return(NULL)
    }
    
    data.frame(
      homeid = x$homeid,
      datum = seq.Date(
        elso_nap,
        utolso_nap,
        by = "day"
      )
    )
  })
) |>
  distinct(homeid, datum)

# 6. Napi bizonytalansági jelzők

napok_676 <- napok_676 |>
  mutate(
    hosszu_szunet_erinti = FALSE
  ) |>
  left_join(
    hosszu_napok_676 |>
      mutate(hosszu_jelzo = TRUE),
    by = c("homeid", "datum")
  ) |>
  mutate(
    hosszu_szunet_erinti =
      coalesce(hosszu_jelzo, FALSE)
  ) |>
  select(-hosszu_jelzo)

cat("\n--- NAPI ADATMINŐSÉGI JELZŐK ---\n")

cat(
  "Legalább egy éjfélen átnyúló rekord:",
  sum(napok_676$atnyulo_rekordok > 0),
  "\n"
)

cat(
  "24 óránál hosszabb szünettel érintett nap:",
  sum(napok_676$hosszu_szunet_erinti),
  "\n"
)

cat(
  "Gázrekord nélküli, de előzetesen jó nap:",
  sum(napok_676$gazrekordok == 0),
  "\n"
)

# 7. Hosszú szünettel nem érintett napok

napok_elfogadhato_676 <- napok_676 |>
  filter(!hosszu_szunet_erinti)

hazak_676 <- napok_elfogadhato_676 |>
  count(homeid, name = "napok")

cat("\n--- HOSSZÚ SZÜNETEK UTÁN MEGMARADÓ MINTA ---\n")

cat(
  "Napok:",
  nrow(napok_elfogadhato_676),
  "\n"
)

cat(
  "Háztartások legalább 30 nappal:",
  sum(hazak_676$napok >= 30),
  "\n"
)

cat(
  "Háztartások legalább 45 nappal:",
  sum(hazak_676$napok >= 45),
  "\n"
)

# 8. Rekordok energiamegoszlása a
# mérési időköz kategóriái szerint

ossz_676 <- gaz_vizsg_676 |>
  semi_join(
    napok_676,
    by = c("homeid", "datum")
  ) |>
  group_by(kategoria) |>
  summarise(
    rekordok = n(),
    teljes_kWh = sum(gas_Wh) / 1000,
    median_kWh = median(gas_Wh) / 1000,
    atnyulo_rekordok = sum(
      napot_atlep, na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  mutate(
    reszesedes_pct =
      100 * teljes_kWh / sum(teljes_kWh)
  )

cat("\n--- REKORDOK ENERGIAMEGOSZLÁSA ---\n")

print(
  as.data.frame(ossz_676),
  row.names = FALSE
)

cat("\n--- MEGMARADÓ NAPOK HÁZTARTÁSONKÉNT ---\n")

print(summary(hazak_676$napok))

# 9. Mentés

saveRDS(
  list(
    napok_diagnosztika = napok_676,
    napok_hosszu_szunet_nelkul =
      napok_elfogadhato_676,
    haztartasi_napok = hazak_676,
    energia_megoszlas = ossz_676,
    hosszu_szunettel_erintett_napok =
      hosszu_napok_676
  ),
  "IDEAL_GAMM_gaz_napi_bizonytalansag_676.rds"
)

cat("\nA 676. R-lépés befejeződött.\n")





# 678. R-lépés
# A hőmérsékleti GAMM mintájának kibővítése
# társadalmi indexek megkövetelése nélkül

library(dplyr)

stopifnot(
  exists("gamm_adat_659"),
  exists("gamm_672")
)

# 1. Kiinduló hőmérsékleti adatbázis

cat("\n--- TELJES HŐMÉRSÉKLETI ADATBÁZIS ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_adat_659$homeid),
  "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_adat_659),
  "\n"
)

# 2. A 2017/2018-as fűtési szezon

alap_678 <- gamm_adat_659 |>
  filter(
    datetime >= as.POSIXct(
      "2017-11-01", tz = "UTC"
    ),
    datetime < as.POSIXct(
      "2018-04-01", tz = "UTC"
    ),
    
    is.finite(temperature_C),
    is.finite(outdoor_temp_C),
    
    temperature_C != 0
  ) |>
  mutate(
    homeid = as.character(homeid),
    
    datum_678 = as.Date(
      datetime, tz = "UTC"
    )
  )

cat("\n--- FŰTÉSI SZEZON ---\n")

cat(
  "Háztartások:",
  n_distinct(alap_678$homeid),
  "\n"
)

cat(
  "Megfigyelések:",
  nrow(alap_678),
  "\n"
)

# 3. Duplikált órák ellenőrzése

duplikalt_678 <- sum(
  duplicated(
    alap_678[c("homeid", "datetime")]
  )
)

cat(
  "Duplikált háztartás-órák:",
  duplikalt_678,
  "\n"
)

# Egy háztartás-időpont csak egyszer
# szerepeljen a további számításokban.

alap_678 <- alap_678 |>
  distinct(
    homeid,
    datetime,
    .keep_all = TRUE
  )

# 4. Legalább 18 érvényes óra naponta

jo_napok_678 <- alap_678 |>
  count(
    homeid,
    datum_678,
    name = "meresi_orak"
  ) |>
  filter(meresi_orak >= 18)

cat("\n--- NAPI ADATMINŐSÉGI SZŰRÉS ---\n")

cat(
  "Legalább 18 órás háztartásnapok:",
  nrow(jo_napok_678),
  "\n"
)

cat(
  "Érintett háztartások:",
  n_distinct(jo_napok_678$homeid),
  "\n"
)

# 5. Legalább 30 megfelelő nap
# háztartásonként

jo_hazak_678 <- jo_napok_678 |>
  count(
    homeid,
    name = "jo_napok"
  ) |>
  filter(jo_napok >= 30)

# 6. Kibővített modellminta

gamm_max_678 <- alap_678 |>
  semi_join(
    jo_napok_678,
    by = c("homeid", "datum_678")
  ) |>
  semi_join(
    jo_hazak_678,
    by = "homeid"
  ) |>
  arrange(homeid, datetime)

cat("\n--- KIBŐVÍTETT GAMM-MINTA ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_max_678$homeid),
  "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_max_678),
  "\n"
)

# 7. Összehasonlítás a korábbi
# 148 háztartásos főmodellel

regi_hazak_678 <- unique(
  as.character(gamm_672$homeid)
)

max_hazak_678 <- unique(
  gamm_max_678$homeid
)

uj_hazak_678 <- setdiff(
  max_hazak_678,
  regi_hazak_678
)

cat("\n--- ÖSSZEHASONLÍTÁS ---\n")

cat(
  "Korábbi GAMM háztartásai:",
  length(regi_hazak_678),
  "\n"
)

cat(
  "Közös háztartások:",
  length(intersect(
    regi_hazak_678,
    max_hazak_678
  )),
  "\n"
)

cat(
  "Újonnan bevonható háztartások:",
  length(uj_hazak_678),
  "\n"
)

cat(
  "A korábbi modellből hiányzó háztartások:",
  length(setdiff(
    regi_hazak_678,
    max_hazak_678
  )),
  "\n"
)

# 8. Hőmérsékleti és lefedettségi
# különbségek a két csoport között

haz_osszefoglalo_678 <- gamm_max_678 |>
  group_by(homeid) |>
  summarise(
    napok = n_distinct(datum_678),
    
    belteri_atlag_C =
      mean(temperature_C),
    
    kulteri_atlag_C =
      mean(outdoor_temp_C),
    
    .groups = "drop"
  ) |>
  mutate(
    csoport = if_else(
      homeid %in% regi_hazak_678,
      
      "Korabbi 148-as minta",
      "Ujonnan bevonhato"
    )
  )

osszehasonlitas_678 <- haz_osszefoglalo_678 |>
  group_by(csoport) |>
  summarise(
    haztartasok = n(),
    
    median_meresi_nap = median(napok),
    
    atlag_belteri_C =
      mean(belteri_atlag_C),
    
    atlag_kulteri_C =
      mean(kulteri_atlag_C),
    
    .groups = "drop"
  )

cat("\n--- CSOPORTOK ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(osszehasonlitas_678),
  row.names = FALSE,
  digits = 5
)

# 9. Háztartásonkénti mérési napok

cat("\n--- MÉRÉSI NAPOK ELOSZLÁSA ---\n")

print(summary(
  haz_osszefoglalo_678$napok
))

# 10. Archiválás

saveRDS(
  list(
    modelladat = gamm_max_678,
    megfelelo_napok = jo_napok_678,
    megfelelo_haztartasok = jo_hazak_678,
    haztartasi_osszefoglalo =
      haz_osszefoglalo_678,
    osszehasonlitas =
      osszehasonlitas_678,
    uj_haztartasok = uj_hazak_678
  ),
  "IDEAL_GAMM_kibovitett_minta_678.rds"
)

cat("\nA 678. R-lépés befejeződött.\n")





# 679. R-lépés
# Kibővített hőmérsékleti GAMM
# 215 háztartás, 2017/2018-as fűtési szezon

library(dplyr)
library(mgcv)

stopifnot(exists("gamm_max_678"))

# 1. Modelladat előkészítése

gamm_679 <- gamm_max_678 |>
  mutate(
    homeid = factor(homeid),
    
    # Helyi napszak
    ora = as.integer(
      format(datetime, "%H", tz = "Europe/London")
    ),
    
    # Szezonon belüli nap
    nap_szezon = as.numeric(
      datum_678 - as.Date("2017-11-01")
    ) + 1,
    
    # Hétköznap / hétvége
    het_napja = as.integer(
      format(datum_678, "%u")
    ),
    
    hetvege = factor(
      if_else(
        het_napja >= 6,
        "hetvege",
        "hetkoznap"
      ),
      levels = c("hetkoznap", "hetvege")
    ),
    
    hetvege_rend = ordered(
      as.character(hetvege),
      levels = c("hetkoznap", "hetvege")
    )
  ) |>
  arrange(homeid, datetime)

# 2. AR(1)-szakaszok
# A mérési megszakításoknál
# új korrelációs sorozat kezdődik.

gamm_679 <- gamm_679 |>
  group_by(homeid) |>
  mutate(
    ora_elteres = as.numeric(
      difftime(
        datetime,
        lag(datetime),
        units = "hours"
      )
    ),
    
    AR_start_679 =
      is.na(ora_elteres) |
      abs(ora_elteres - 1) > 0.001
  ) |>
  ungroup()

stopifnot(
  !anyNA(gamm_679$ora),
  !anyNA(gamm_679$nap_szezon),
  !anyNA(gamm_679$AR_start_679),
  !anyDuplicated(
    gamm_679[c("homeid", "datetime")]
  )
)

cat("\n--- KIBŐVÍTETT MODELL MINTÁJA ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_679$homeid), "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_679), "\n"
)

cat(
  "AR(1)-szakaszok:",
  sum(gamm_679$AR_start_679), "\n"
)

# 3. GAMM illesztése
#
# A társadalmi indexeket most
# szándékosan nem vonjuk be.

gamm_nagy_679 <- bam(
  temperature_C ~
    
    # Kültéri hőmérséklet
    s(outdoor_temp_C, k = 20) +
    
    # Napi ciklus
    s(ora, bs = "cc", k = 16) +
    
    # Szezonon belüli változás
    s(nap_szezon, k = 20) +
    
    # A napi ciklus szezonális változása
    ti(
      ora, nap_szezon,
      bs = c("cc", "cr"),
      k = c(8, 8)
    ) +
    
    # Hétvégi átlagos különbség
    hetvege +
    
    # Hétvégi napi ciklus eltérése
    s(
      ora,
      by = hetvege_rend,
      bs = "cc",
      k = 10
    ) +
    
    # Háztartási véletlen hatás
    s(homeid, bs = "re"),
  
  data = gamm_679,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = gamm_679$AR_start_679,
  
  knots = list(
    ora = c(-0.5, 23.5)
  )
)

# 4. Modell eredményei

cat("\n--- 215 HÁZTARTÁSOS GAMM ---\n")

print(summary(gamm_nagy_679))

# 5. A nemlineáris összetevők

cat("\n--- SIMÍTÓFÜGGVÉNYEK ---\n")

print(
  summary(gamm_nagy_679)$s.table,
  digits = 5
)

# 6. A hétvégi főhatás

cat("\n--- HÉTVÉGI FŐHATÁS ---\n")

print(
  summary(gamm_nagy_679)$p.table,
  digits = 5
)

# 7. Illeszkedési mutatók

cat("\n--- MODELLILLESZKEDÉS ---\n")

cat(
  "Magyarázott deviancia (%):",
  round(
    summary(gamm_nagy_679)$dev.expl * 100,
    3
  ), "\n"
)

cat(
  "Korrigált R2:",
  round(
    summary(gamm_nagy_679)$r.sq,
    4
  ), "\n"
)

# 8. Reziduális autokorreláció

rez_679 <- as.numeric(
  gamm_nagy_679$std.rsd
)

lag_kor_679 <- function(k) {
  
  i <- seq.int(
    k + 1L,
    nrow(gamm_679)
  )
  
  j <- i - k
  
  jo <- (
    as.character(gamm_679$homeid[i]) ==
      as.character(gamm_679$homeid[j])
  ) & (
    abs(
      as.numeric(gamm_679$datetime[i]) -
        as.numeric(gamm_679$datetime[j]) -
        k * 3600
    ) < 1
  )
  
  cor(
    rez_679[i[jo]],
    rez_679[j[jo]],
    use = "complete.obs"
  )
}

cat("\n--- REZIDUÁLIS AUTOKORRELÁCIÓ ---\n")

cat(
  "Lag-1:",
  round(lag_kor_679(1), 4), "\n"
)

cat(
  "Lag-24:",
  round(lag_kor_679(24), 4), "\n"
)

# 9. Archiválás

saveRDS(
  list(
    modell = gamm_nagy_679,
    modelladat = gamm_679,
    AR_rho = 0.96,
    lag1 = lag_kor_679(1),
    lag24 = lag_kor_679(24)
  ),
  "IDEAL_GAMM_kibovitett_215_679.rds"
)

cat("\nA 679. R-lépés befejeződött.\n")




# 680. R-lépés
# Azonos GAMM-specifikáció két mintán
# 148 és 215 háztartás összehasonlítása

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_679"),
  exists("gamm_672"),
  exists("gamm_nagy_679")
)

# 1. A korábbi 148 háztartás kiválasztása

regi_hazak_680 <- unique(
  as.character(gamm_672$homeid)
)

adat_680 <- gamm_679 |>
  filter(
    as.character(homeid) %in% regi_hazak_680
  ) |>
  mutate(
    homeid = droplevels(homeid)
  ) |>
  arrange(homeid, datetime)

cat("\n--- AZONOS MINTA ELLENŐRZÉSE ---\n")

cat(
  "Háztartások:",
  n_distinct(adat_680$homeid), "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(adat_680), "\n"
)

cat(
  "Korábbi 672. modell megfigyelései:",
  nrow(gamm_672), "\n"
)

stopifnot(
  n_distinct(adat_680$homeid) == 148,
  nrow(adat_680) == nrow(gamm_672)
)

# 2. Ugyanaz a GAMM-formula, mint a 679-ben

gamm_azonos_680 <- bam(
  formula(gamm_nagy_679),
  
  data = adat_680,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = adat_680$AR_start_679,
  
  knots = list(
    ora = c(-0.5, 23.5)
  )
)

# 3. Illeszkedési mutatók

osszehasonlitas_680 <- data.frame(
  modell = c(
    "148 haztartas",
    "215 haztartas"
  ),
  
  n_haztartas = c(148, 215),
  
  n_megfigyeles = c(
    nobs(gamm_azonos_680),
    nobs(gamm_nagy_679)
  ),
  
  deviance_pct = 100 * c(
    summary(gamm_azonos_680)$dev.expl,
    summary(gamm_nagy_679)$dev.expl
  ),
  
  R2 = c(
    summary(gamm_azonos_680)$r.sq,
    summary(gamm_nagy_679)$r.sq
  ),
  
  hetvege_hatasa_C = c(
    coef(gamm_azonos_680)["hetvegehetvege"],
    coef(gamm_nagy_679)["hetvegehetvege"]
  )
)

cat("\n--- AZONOS MODELL KÉT MINTÁN ---\n")

print(
  osszehasonlitas_680,
  row.names = FALSE,
  digits = 5
)

# 4. Hétvégi napszaki különbség
# becslése mindkét modellen

hetvegi_gorbe_680 <- function(modell, adat) {
  
  uj <- adat[
    rep(1, 48),
    ,
    drop = FALSE
  ]
  
  uj$ora <- rep(0:23, 2)
  
  uj$hetvege <- factor(
    rep(
      c("hetkoznap", "hetvege"),
      each = 24
    ),
    levels = c("hetkoznap", "hetvege")
  )
  
  uj$hetvege_rend <- ordered(
    as.character(uj$hetvege),
    levels = c("hetkoznap", "hetvege")
  )
  
  X <- predict(
    modell,
    newdata = uj,
    type = "lpmatrix"
  )
  
  D <- X[25:48, , drop = FALSE] -
    X[1:24, , drop = FALSE]
  
  as.numeric(D %*% coef(modell))
}

hetvege_148_680 <- hetvegi_gorbe_680(
  gamm_azonos_680,
  adat_680
)

hetvege_215_680 <- hetvegi_gorbe_680(
  gamm_nagy_679,
  gamm_679
)

hetvege_tabla_680 <- data.frame(
  ora = 0:23,
  kulonbseg_148_C = hetvege_148_680,
  kulonbseg_215_C = hetvege_215_680
) |>
  mutate(
    elteres_C =
      kulonbseg_215_C - kulonbseg_148_C
  )

cat("\n--- HÉTVÉGI GÖRBÉK ÖSSZEHASONLÍTÁSA ---\n")

print(
  hetvege_tabla_680,
  row.names = FALSE,
  digits = 4
)

cat(
  "\nLegnagyobb abszolút görbeeltérés (°C):",
  round(
    max(abs(hetvege_tabla_680$elteres_C)),
    4
  ),
  "\n"
)

# 5. Kültéri hőmérsékleti görbék
# A 5 °C-hoz viszonyított becsült
# hőmérsékleti változást ábrázoljuk.

also_680 <- max(
  quantile(
    adat_680$outdoor_temp_C,
    0.01,
    na.rm = TRUE
  ),
  quantile(
    gamm_679$outdoor_temp_C,
    0.01,
    na.rm = TRUE
  )
)

felso_680 <- min(
  quantile(
    adat_680$outdoor_temp_C,
    0.99,
    na.rm = TRUE
  ),
  quantile(
    gamm_679$outdoor_temp_C,
    0.99,
    na.rm = TRUE
  )
)

homerseklet_grid_680 <- seq(
  as.numeric(also_680),
  as.numeric(felso_680),
  length.out = 101
)

kulteri_gorbe_680 <- function(
    modell, adat, homersekletek
) {
  
  uj <- adat[
    rep(1, length(homersekletek)),
    ,
    drop = FALSE
  ]
  
  uj$outdoor_temp_C <- homersekletek
  
  pred <- as.numeric(
    predict(
      modell,
      newdata = uj,
      type = "terms",
      terms = "s(outdoor_temp_C)"
    )[, 1]
  )
  
  referencia <- adat[1, , drop = FALSE]
  referencia$outdoor_temp_C <- 5
  
  pred_ref <- as.numeric(
    predict(
      modell,
      newdata = referencia,
      type = "terms",
      terms = "s(outdoor_temp_C)"
    )[, 1]
  )
  
  pred - pred_ref
}

kulteri_148_680 <- kulteri_gorbe_680(
  gamm_azonos_680,
  adat_680,
  homerseklet_grid_680
)

kulteri_215_680 <- kulteri_gorbe_680(
  gamm_nagy_679,
  gamm_679,
  homerseklet_grid_680
)

kulteri_tabla_680 <- data.frame(
  kulteri_C = homerseklet_grid_680,
  valtozas_148_C = kulteri_148_680,
  valtozas_215_C = kulteri_215_680
) |>
  mutate(
    elteres_C =
      valtozas_215_C - valtozas_148_C
  )

cat("\n--- KÜLTÉRI GÖRBÉK ELTÉRÉSE ---\n")

cat(
  "Maximális abszolút eltérés (°C):",
  round(
    max(abs(kulteri_tabla_680$elteres_C)),
    4
  ),
  "\n"
)

print(
  kulteri_tabla_680 |>
    slice(seq(1, n(), by = 10)),
  n = Inf
)

# 6. Ábrák

par(mfrow = c(1, 2))

plot(
  0:23,
  hetvege_148_680,
  type = "l",
  col = "steelblue",
  lwd = 2,
  ylim = range(
    hetvege_148_680,
    hetvege_215_680
  ),
  xlab = "Napszak (óra)",
  ylab = "Hétvége mínusz hétköznap (°C)",
  main = "Hétvégi mintázat"
)

lines(
  0:23,
  hetvege_215_680,
  col = "firebrick",
  lwd = 2,
  lty = 2
)

abline(h = 0, lty = 3)

legend(
  "topright",
  legend = c("148 háztartás", "215 háztartás"),
  col = c("steelblue", "firebrick"),
  lty = c(1, 2),
  bty = "n"
)

plot(
  homerseklet_grid_680,
  kulteri_148_680,
  type = "l",
  col = "steelblue",
  lwd = 2,
  ylim = range(
    kulteri_148_680,
    kulteri_215_680
  ),
  xlab = "Kültéri hőmérséklet (°C)",
  ylab = "Beltéri változás 5 °C-hoz képest",
  main = "Kültéri kapcsolat"
)

lines(
  homerseklet_grid_680,
  kulteri_215_680,
  col = "firebrick",
  lwd = 2,
  lty = 2
)

abline(h = 0, lty = 3)
abline(v = 5, lty = 3)

legend(
  "topleft",
  legend = c("148 háztartás", "215 háztartás"),
  col = c("steelblue", "firebrick"),
  lty = c(1, 2),
  bty = "n"
)

par(mfrow = c(1, 1))

# 7. Archiválás

saveRDS(
  list(
    modell_148 = gamm_azonos_680,
    modell_215 = gamm_nagy_679,
    osszehasonlitas = osszehasonlitas_680,
    hetvegi_gorbek = hetvege_tabla_680,
    kulteri_gorbek = kulteri_tabla_680
  ),
  "IDEAL_GAMM_mintaosszehasonlitas_680.rds"
)

cat("\nA 680. R-lépés befejeződött.\n")




# 681. R-lépés
# A 680. lépés hibájának javítása
# és az összehasonlító ábrák mentése

library(dplyr)

stopifnot(
  exists("kulteri_tabla_680"),
  exists("hetvege_tabla_680"),
  exists("osszehasonlitas_680")
)

# 1. Táblázat helyes megjelenítése

cat("\n--- KÜLTÉRI GÖRBÉK ÖSSZEHASONLÍTÁSA ---\n")

print(
  tibble::as_tibble(kulteri_tabla_680) |>
    slice(seq(1, n(), by = 10)),
  n = Inf
)

# 2. Ellenőrző összefoglalás

cat("\n--- MAXIMÁLIS GÖRBEELTÉRÉSEK ---\n")

cat(
  "Hétvégi görbe:",
  round(
    max(abs(hetvege_tabla_680$elteres_C)),
    4
  ),
  "°C\n"
)

cat(
  "Kültéri görbe:",
  round(
    max(abs(kulteri_tabla_680$elteres_C)),
    4
  ),
  "°C\n"
)

# 3. Ábrázoló függvény

rajz_681 <- function() {
  
  regi_par <- par(
    mfrow = c(1, 2),
    mar = c(4.5, 4.5, 3, 1.2)
  )
  
  on.exit(par(regi_par))
  
  # Hétvégi görbék
  
  plot(
    hetvege_tabla_680$ora,
    hetvege_tabla_680$kulonbseg_148_C,
    
    type = "l",
    lwd = 2,
    col = "steelblue",
    
    ylim = range(
      hetvege_tabla_680$kulonbseg_148_C,
      hetvege_tabla_680$kulonbseg_215_C
    ),
    
    xlab = "Napszak (óra)",
    ylab = "Hétvége - hétköznap (°C)",
    main = "Hétvégi hőmérsékleti mintázat"
  )
  
  lines(
    hetvege_tabla_680$ora,
    hetvege_tabla_680$kulonbseg_215_C,
    
    col = "firebrick",
    lwd = 2,
    lty = 2
  )
  
  abline(h = 0, lty = 3)
  
  legend(
    "topright",
    legend = c(
      "148 háztartás",
      "215 háztartás"
    ),
    col = c("steelblue", "firebrick"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
  
  # Kültéri hőmérsékleti görbék
  
  plot(
    kulteri_tabla_680$kulteri_C,
    kulteri_tabla_680$valtozas_148_C,
    
    type = "l",
    lwd = 2,
    col = "steelblue",
    
    ylim = range(
      kulteri_tabla_680$valtozas_148_C,
      kulteri_tabla_680$valtozas_215_C
    ),
    
    xlab = "Kültéri hőmérséklet (°C)",
    ylab = "Eltérés az 5 °C-os értékhez képest",
    main = "Kültéri hőmérsékleti kapcsolat"
  )
  
  lines(
    kulteri_tabla_680$kulteri_C,
    kulteri_tabla_680$valtozas_215_C,
    
    col = "firebrick",
    lwd = 2,
    lty = 2
  )
  
  abline(h = 0, lty = 3)
  abline(v = 5, lty = 3)
  
  legend(
    "topleft",
    legend = c(
      "148 háztartás",
      "215 háztartás"
    ),
    col = c("steelblue", "firebrick"),
    lty = c(1, 2),
    bty = "n",
    cex = 0.8
  )
}

# 4. Ábra megjelenítése

rajz_681()

# 5. Nagy felbontású ábra mentése

png(
  "IDEAL_GAMM_mintaosszehasonlitas_681.png",
  width = 2200,
  height = 1000,
  res = 180
)

rajz_681()

dev.off()

# 6. Teljes eredmény archiválása

saveRDS(
  list(
    modell_148 = gamm_azonos_680,
    modell_215 = gamm_nagy_679,
    osszehasonlitas = osszehasonlitas_680,
    hetvegi_gorbek = hetvege_tabla_680,
    kulteri_gorbek = kulteri_tabla_680
  ),
  "IDEAL_GAMM_mintaosszehasonlitas_681.rds"
)

cat("\nA 681. R-lépés befejeződött.\n")



# 682. R-lépés
# Simítófüggvények bázisdimenziójának ellenőrzése

library(mgcv)

stopifnot(
  exists("gamm_azonos_680"),
  exists("gamm_nagy_679")
)

set.seed(682)

# 1. 148 háztartásos modell

cat("\n--- 148 HÁZTARTÁS: K-ELLENŐRZÉS ---\n")

k_148_682 <- mgcv::k.check(
  gamm_azonos_680,
  subsample = 5000,
  n.rep = 150
)

print(k_148_682)

# 2. 215 háztartásos modell

cat("\n--- 215 HÁZTARTÁS: K-ELLENŐRZÉS ---\n")

k_215_682 <- mgcv::k.check(
  gamm_nagy_679,
  subsample = 5000,
  n.rep = 150
)

print(k_215_682)

# 3. Simítófüggvények EDF-értékei

cat("\n--- 148 HÁZTARTÁS: SIMÍTÓK ---\n")

print(
  summary(gamm_azonos_680)$s.table,
  digits = 4
)

cat("\n--- 215 HÁZTARTÁS: SIMÍTÓK ---\n")

print(
  summary(gamm_nagy_679)$s.table,
  digits = 4
)

# 4. Archiválás

saveRDS(
  list(
    k_148 = k_148_682,
    k_215 = k_215_682,
    simitok_148 =
      summary(gamm_azonos_680)$s.table,
    simitok_215 =
      summary(gamm_nagy_679)$s.table
  ),
  "IDEAL_GAMM_k_diagnosztika_682.rds"
)

cat("\nA 682. R-lépés befejeződött.\n")







# 683. R-lépés
# Szezonális simítófüggvények érzékenységvizsgálata

library(dplyr)
library(mgcv)

stopifnot(
  exists("adat_680"),
  exists("gamm_azonos_680")
)

# 1. Nagyobb rugalmasságú modell
# Minden más változatlan marad

gamm_kbovitett_683 <- bam(
  temperature_C ~
    
    s(outdoor_temp_C, k = 20) +
    
    s(ora, bs = "cc", k = 16) +
    
    # Korábban k = 20
    s(nap_szezon, k = 35) +
    
    # Korábban k = c(8, 8)
    ti(
      ora, nap_szezon,
      bs = c("cc", "cr"),
      k = c(10, 12)
    ) +
    
    hetvege +
    
    s(
      ora,
      by = hetvege_rend,
      bs = "cc",
      k = 10
    ) +
    
    s(homeid, bs = "re"),
  
  data = adat_680,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = 0.96,
  AR.start = adat_680$AR_start_679,
  
  knots = list(
    ora = c(-0.5, 23.5)
  )
)

# 2. Simítófüggvények EDF-értékei

regi_s_683 <- summary(gamm_azonos_680)$s.table
uj_s_683 <- summary(gamm_kbovitett_683)$s.table

edf_683 <- data.frame(
  simito = rownames(regi_s_683),
  
  edf_regi = regi_s_683[, "edf"],
  
  edf_uj = uj_s_683[
    rownames(regi_s_683), "edf"
  ]
) |>
  mutate(
    edf_valtozas = edf_uj - edf_regi
  )

cat("\n--- EDF ÖSSZEHASONLÍTÁS ---\n")

print(
  edf_683,
  row.names = FALSE,
  digits = 5
)

# 3. Modellilleszkedés

tabla_683 <- data.frame(
  modell = c(
    "Eredeti k",
    "Nagyobb k"
  ),
  
  magyarazott_deviancia = 100 * c(
    summary(gamm_azonos_680)$dev.expl,
    summary(gamm_kbovitett_683)$dev.expl
  ),
  
  korrigalt_R2 = c(
    summary(gamm_azonos_680)$r.sq,
    summary(gamm_kbovitett_683)$r.sq
  )
)

cat("\n--- MODELLILLESZKEDÉS ---\n")

print(
  tabla_683,
  row.names = FALSE,
  digits = 5
)

# 4. Reggeli és délutáni szezonális görbék
# Azonos háztartás és 5 °C-os
# kültéri hőmérséklet mellett

pred_szezon_683 <- function(modell, ora_ertek) {
  
  uj <- adat_680[
    rep(1, 151),
    ,
    drop = FALSE
  ]
  
  uj$nap_szezon <- 1:151
  uj$ora <- ora_ertek
  uj$outdoor_temp_C <- 5
  
  uj$hetvege <- factor(
    rep("hetkoznap", 151),
    levels = levels(adat_680$hetvege)
  )
  
  uj$hetvege_rend <- ordered(
    rep("hetkoznap", 151),
    levels = levels(adat_680$hetvege_rend)
  )
  
  as.numeric(
    predict(
      modell,
      newdata = uj,
      type = "response"
    )
  )
}

gorbek_683 <- bind_rows(
  lapply(c(7, 16), function(h) {
    
    regi <- pred_szezon_683(
      gamm_azonos_680, h
    )
    
    uj <- pred_szezon_683(
      gamm_kbovitett_683, h
    )
    
    data.frame(
      ora = h,
      nap_szezon = 1:151,
      eredeti_C = regi,
      bovitett_C = uj,
      elteres_C = uj - regi
    )
  })
)

# 5. A becsült görbék eltérése

gorbe_ossz_683 <- gorbek_683 |>
  group_by(ora) |>
  summarise(
    max_abs_elteres_C =
      max(abs(elteres_C)),
    
    atlag_abs_elteres_C =
      mean(abs(elteres_C)),
    
    .groups = "drop"
  )

cat("\n--- SZEZONÁLIS GÖRBÉK STABILITÁSA ---\n")

print(gorbe_ossz_683)

# 6. Ábra

regi_par_683 <- par(
  mfrow = c(1, 2)
)

for (h in c(7, 16)) {
  
  x <- gorbek_683 |>
    filter(ora == h)
  
  plot(
    x$nap_szezon,
    x$eredeti_C,
    
    type = "l",
    lwd = 2,
    
    ylim = range(
      x$eredeti_C,
      x$bovitett_C
    ),
    
    xlab = "Fűtési szezon napja",
    ylab = "Becsült beltéri hőmérséklet (°C)",
    
    main = paste0(h, ":00 óra")
  )
  
  lines(
    x$nap_szezon,
    x$bovitett_C,
    lty = 2,
    lwd = 2
  )
  
  legend(
    "topleft",
    legend = c("Eredeti k", "Nagyobb k"),
    lty = c(1, 2),
    bty = "n"
  )
}

par(regi_par_683)

# 7. Új k-diagnosztika

set.seed(683)

k_683 <- mgcv::k.check(
  gamm_kbovitett_683,
  subsample = 5000,
  n.rep = 150
)

cat("\n--- ÚJ K-DIAGNOSZTIKA ---\n")

print(k_683)

# 8. Archiválás

saveRDS(
  list(
    modell = gamm_kbovitett_683,
    edf_osszehasonlitas = edf_683,
    modellosszehasonlitas = tabla_683,
    szezonalis_gorbek = gorbek_683,
    gorbek_stabilitasa = gorbe_ossz_683,
    k_diagnosztika = k_683
  ),
  "IDEAL_GAMM_k_erzekenyseg_683.rds"
)

cat("\nA 683. R-lépés befejeződött.\n")



# 684. R-lépés
# Háztartásszintű robusztussági vizsgálat

library(dplyr)

stopifnot(exists("gamm_672"))

# 1. Napi átlagos hőmérsékletek

napi_684 <- gamm_672 |>
  mutate(
    homeid = as.character(homeid),
    datum = as.Date(datetime, tz = "UTC")
  ) |>
  group_by(homeid, datum) |>
  summarise(
    belteri_C = mean(temperature_C),
    kulteri_C = mean(outdoor_temp_C),
    meresi_orak = n(),
    .groups = "drop"
  ) |>
  filter(meresi_orak >= 18) |>
  mutate(
    honap = format(datum, "%Y-%m")
  )

# 2. Háztartási jellemzők

jellemzok_684 <- gamm_672 |>
  mutate(homeid = as.character(homeid)) |>
  distinct(
    homeid,
    anyagi_index,
    energia_index,
    epulettipus,
    epites_kat,
    letszam
  )

stopifnot(
  nrow(jellemzok_684) ==
    n_distinct(jellemzok_684$homeid)
)

# 3. Háztartásonként időjárási meredekség
# A hónapot kontrollváltozóként használjuk.

napi_lista_684 <- split(
  napi_684,
  napi_684$homeid
)

lejtok_684 <- bind_rows(
  lapply(names(napi_lista_684), function(id) {
    
    d <- napi_lista_684[[id]]
    d$honap <- factor(d$honap)
    
    # Hónapon belüli kültéri szórás
    kulteri_maradek <- d$kulteri_C -
      ave(
        d$kulteri_C,
        d$honap,
        FUN = mean
      )
    
    sd_belso <- sd(kulteri_maradek)
    
    if (
      nrow(d) < 30 ||
      !is.finite(sd_belso) ||
      sd_belso < 1
    ) {
      return(data.frame(
        homeid = id,
        napok = nrow(d),
        kulteri_meredekseg = NA_real_
      ))
    }
    
    # Ha csak egy hónap áll rendelkezésre,
    # hónaphatást nem lehet becsülni.
    if (nlevels(d$honap) >= 2) {
      
      m <- lm(
        belteri_C ~ kulteri_C + honap,
        data = d
      )
      
    } else {
      
      m <- lm(
        belteri_C ~ kulteri_C,
        data = d
      )
    }
    
    data.frame(
      homeid = id,
      napok = nrow(d),
      kulteri_meredekseg =
        unname(coef(m)["kulteri_C"])
    )
  })
)

# 4. Háztartásszintű elemzési adatbázis

haz_684 <- lejtok_684 |>
  left_join(
    jellemzok_684,
    by = "homeid"
  ) |>
  filter(
    is.finite(kulteri_meredekseg),
    is.finite(anyagi_index),
    is.finite(energia_index),
    is.finite(letszam),
    !is.na(epulettipus),
    !is.na(epites_kat)
  ) |>
  mutate(
    epulettipus = droplevels(epulettipus),
    epites_kat = droplevels(epites_kat)
  )

cat("\n--- HÁZTARTÁSSZINTŰ MINTA ---\n")

cat(
  "Háztartások:",
  nrow(haz_684), "\n"
)

print(summary(
  haz_684$kulteri_meredekseg
))

cat("\nÉpítési korszakok:\n")
print(table(haz_684$epites_kat))

# 5. Társadalmi-lakhatási regresszió

rob_modell_684 <- lm(
  kulteri_meredekseg ~
    anyagi_index +
    energia_index +
    epulettipus +
    epites_kat +
    letszam,
  
  data = haz_684
)

# 6. HC3-robusztus standard hibák
# Külön csomag nélkül.

X_684 <- model.matrix(rob_modell_684)

e_684 <- residuals(rob_modell_684)

h_684 <- hatvalues(rob_modell_684)

stopifnot(
  all(h_684 < 1),
  qr(X_684)$rank == ncol(X_684)
)

B_684 <- solve(crossprod(X_684))

w_684 <- as.numeric(
  (e_684 / (1 - h_684))^2
)

V_HC3_684 <- B_684 %*%
  crossprod(
    X_684,
    X_684 * w_684
  ) %*%
  B_684

becsles_684 <- coef(rob_modell_684)

se_HC3_684 <- sqrt(
  diag(V_HC3_684)
)

df_684 <- df.residual(rob_modell_684)

t_684 <- becsles_684 / se_HC3_684

p_684 <- 2 * pt(
  abs(t_684),
  df = df_684,
  lower.tail = FALSE
)

kritikus_684 <- qt(
  0.975,
  df = df_684
)

eredmenyek_684 <- data.frame(
  valtozo = names(becsles_684),
  
  egyutthato = unname(becsles_684),
  
  HC3_SE = unname(se_HC3_684),
  
  p_ertek = unname(p_684),
  
  CI_also = unname(
    becsles_684 -
      kritikus_684 * se_HC3_684
  ),
  
  CI_felso = unname(
    becsles_684 +
      kritikus_684 * se_HC3_684
  )
)

cat("\n--- HC3-ROBUSZTUS EREDMÉNYEK ---\n")

print(
  eredmenyek_684,
  row.names = FALSE,
  digits = 5
)

cat("\n--- MODELL ÖSSZEFOGLALÁSA ---\n")

cat(
  "Háztartások:",
  nobs(rob_modell_684),
  "\n"
)

cat(
  "R2:",
  round(summary(rob_modell_684)$r.squared, 4),
  "\n"
)

# 7. Indexek interkvartilis különbségéhez
# tartozó becsült meredekségkülönbség

kv_684 <- haz_684 |>
  summarise(
    anyagi_IQR =
      IQR(anyagi_index),
    
    energia_IQR =
      IQR(energia_index)
  )

cat("\n--- INDEXEK IQR-HATÁSA ---\n")

cat(
  "Anyagi index IQR szerinti meredekségkülönbsége:",
  round(
    coef(rob_modell_684)["anyagi_index"] *
      kv_684$anyagi_IQR,
    5
  ),
  "°C/°C\n"
)

cat(
  "Energiaindex IQR szerinti meredekségkülönbsége:",
  round(
    coef(rob_modell_684)["energia_index"] *
      kv_684$energia_IQR,
    5
  ),
  "°C/°C\n"
)

# 8. Archiválás

saveRDS(
  list(
    napi_adatok = napi_684,
    haztartasi_meredeksegek = haz_684,
    regresszio = rob_modell_684,
    HC3_eredmenyek = eredmenyek_684
  ),
  
  "IDEAL_GAMM_haztartasi_robusztussag_684.rds"
)

cat("\nA 684. R-lépés befejeződött.\n")




# 685. R-lépés
# Háztartásszintű hőmérsékleti különbségek
# időjárási és időbeli kiigazítással

library(dplyr)

stopifnot(
  exists("gamm_679"),
  exists("gamm_672"),
  exists("gamm_nagy_679"),
  exists("jellemzok_684")
)

# 1. A társadalmi-lakhatási modell 148 háztartása

hazazonositok_685 <- unique(
  as.character(gamm_672$homeid)
)

adat_685 <- gamm_679 |>
  filter(
    as.character(homeid) %in% hazazonositok_685
  )

stopifnot(
  n_distinct(adat_685$homeid) == 148,
  nrow(adat_685) == nrow(gamm_672)
)

# 2. Kiigazított hőmérsékleti előrejelzés
#
# A háztartási véletlen hatást kizárjuk.
# Így csak a közös időjárási és időbeli
# összefüggéseket vesszük figyelembe.

pred_685 <- as.numeric(
  predict(
    gamm_nagy_679,
    newdata = adat_685,
    type = "response",
    exclude = "s(homeid)",
    block.size = 10000
  )
)

stopifnot(
  length(pred_685) == nrow(adat_685),
  all(is.finite(pred_685))
)

# 3. Háztartási hőmérsékleti eltérések

haz_szint_685 <- data.frame(
  homeid = as.character(adat_685$homeid),
  datum = adat_685$datum_678,
  
  tenyleges_C = adat_685$temperature_C,
  vart_C = pred_685
) |>
  mutate(
    korrigalt_elteres_C =
      tenyleges_C - vart_C
  ) |>
  group_by(homeid) |>
  summarise(
    meresi_orak = n(),
    meresi_napok = n_distinct(datum),
    
    atlagos_belteri_C = mean(tenyleges_C),
    
    korrigalt_elteres_C =
      mean(korrigalt_elteres_C),
    
    .groups = "drop"
  )

# 4. Társadalmi és lakhatási jellemzők

haz_685 <- haz_szint_685 |>
  left_join(
    jellemzok_684,
    by = "homeid"
  ) |>
  filter(
    is.finite(anyagi_index),
    is.finite(energia_index),
    is.finite(letszam),
    !is.na(epulettipus),
    !is.na(epites_kat)
  ) |>
  mutate(
    epulettipus = droplevels(epulettipus),
    epites_kat = droplevels(epites_kat)
  )

cat("\n--- HÁZTARTÁSI MINTA ---\n")

cat("Háztartások:", nrow(haz_685), "\n")

print(summary(
  haz_685$korrigalt_elteres_C
))

# 5. Háztartásszintű regresszió
# Függő változó: időjárásra és időre
# kiigazított beltéri hőmérsékleti eltérés

modell_685 <- lm(
  korrigalt_elteres_C ~
    anyagi_index +
    energia_index +
    epulettipus +
    epites_kat +
    letszam,
  
  data = haz_685
)

# 6. HC3-robusztus standard hibák

X_685 <- model.matrix(modell_685)

e_685 <- residuals(modell_685)

h_685 <- hatvalues(modell_685)

stopifnot(
  nrow(haz_685) == 148,
  all(h_685 < 1),
  qr(X_685)$rank == ncol(X_685)
)

B_685 <- solve(crossprod(X_685))

w_685 <- as.numeric(
  (e_685 / (1 - h_685))^2
)

V_HC3_685 <- B_685 %*%
  crossprod(
    X_685,
    X_685 * w_685
  ) %*%
  B_685

becsles_685 <- coef(modell_685)

se_685 <- sqrt(
  diag(V_HC3_685)
)

df_685 <- df.residual(modell_685)

p_685 <- 2 * pt(
  abs(becsles_685 / se_685),
  df = df_685,
  lower.tail = FALSE
)

kritikus_685 <- qt(0.975, df_685)

eredmenyek_685 <- data.frame(
  valtozo = names(becsles_685),
  
  egyutthato_C = unname(becsles_685),
  
  HC3_SE = unname(se_685),
  
  p_ertek = unname(p_685),
  
  CI_also = unname(
    becsles_685 - kritikus_685 * se_685
  ),
  
  CI_felso = unname(
    becsles_685 + kritikus_685 * se_685
  )
)

cat("\n--- ROBUSZTUS HŐMÉRSÉKLETI EREDMÉNYEK ---\n")

print(
  eredmenyek_685,
  row.names = FALSE,
  digits = 5
)

cat("\n--- MODELL ÖSSZEFOGLALÁSA ---\n")

cat(
  "Háztartások:",
  nobs(modell_685),
  "\n"
)

cat(
  "R2:",
  round(summary(modell_685)$r.squared, 4),
  "\n"
)

# 7. Archiválás

saveRDS(
  list(
    haztartasi_adat = haz_685,
    regresszio = modell_685,
    HC3_eredmenyek = eredmenyek_685
  ),
  "IDEAL_GAMM_homersekleti_szint_robusztussag_685.rds"
)

cat("\nA 685. R-lépés befejeződött.\n")






# 686. R-lépés
# Az építésikorszak-hatás robusztussága

library(dplyr)

stopifnot(
  exists("haz_685"),
  exists("modell_685")
)

valtozo_686 <- "epites_kat1981_utan"

# 1. Építési korszakok leíró összehasonlítása

cat("\n--- ÉPÍTÉSI KORSZAKOK ---\n")

leiro_686 <- haz_685 |>
  group_by(epites_kat) |>
  summarise(
    haztartasok = n(),
    atlagos_elteres_C =
      mean(korrigalt_elteres_C),
    median_elteres_C =
      median(korrigalt_elteres_C),
    minimum_C =
      min(korrigalt_elteres_C),
    maximum_C =
      max(korrigalt_elteres_C),
    median_meresi_nap =
      median(meresi_napok),
    .groups = "drop"
  )

print(leiro_686)

# 2. HC3 eredményeket számoló függvény

hc3_686 <- function(d) {
  
  m <- lm(
    formula(modell_685),
    data = d
  )
  
  X <- model.matrix(m)
  e <- residuals(m)
  h <- hatvalues(m)
  
  if (
    qr(X)$rank < ncol(X) ||
    any(h >= 1)
  ) {
    stop("Nem becsülhető teljes rangú modell.")
  }
  
  B <- solve(crossprod(X))
  
  V <- B %*%
    crossprod(
      X,
      X * as.numeric((e / (1 - h))^2)
    ) %*%
    B
  
  beta <- unname(coef(m)[valtozo_686])
  se <- sqrt(V[valtozo_686, valtozo_686])
  
  df <- df.residual(m)
  krit <- qt(0.975, df)
  
  data.frame(
    haztartasok = nrow(d),
    becsles_C = beta,
    HC3_SE = se,
    CI_also = beta - krit * se,
    CI_felso = beta + krit * se,
    p_ertek = 2 * pt(
      abs(beta / se),
      df = df,
      lower.tail = FALSE
    )
  )
}

# 3. Teljes és legalább 60 napos minta

eredmeny_teljes_686 <- hc3_686(haz_685)

haz_60_686 <- haz_685 |>
  filter(meresi_napok >= 60) |>
  mutate(
    epites_kat = droplevels(epites_kat),
    epulettipus = droplevels(epulettipus)
  )

cat("\n--- TELJES MINTA ---\n")
print(eredmeny_teljes_686)

cat("\n--- LEGALÁBB 60 MÉRÉSI NAP ---\n")

if (
  nrow(haz_60_686) >= 40 &&
  n_distinct(haz_60_686$epites_kat) == 4 &&
  n_distinct(haz_60_686$epulettipus) == 2
) {
  eredmeny_60_686 <- hc3_686(haz_60_686)
  print(eredmeny_60_686)
} else {
  eredmeny_60_686 <- NULL
  cat("Az alminta túl kicsi a teljes modellhez.\n")
}

# 4. Egyenként kihagyott háztartások
# Leave-one-out érzékenységvizsgálat

loo_686 <- bind_rows(
  lapply(seq_len(nrow(haz_685)), function(i) {
    
    d <- haz_685[-i, , drop = FALSE]
    
    ered <- hc3_686(d)
    
    data.frame(
      kihagyott_homeid = haz_685$homeid[i],
      kihagyott_korszak =
        as.character(haz_685$epites_kat[i]),
      becsles_C = ered$becsles_C,
      p_ertek = ered$p_ertek
    )
  })
)

cat("\n--- HÁZTARTÁSONKÉNTI KIHAGYÁS ---\n")

print(summary(loo_686$becsles_C))

cat(
  "Legkisebb becslés:",
  round(min(loo_686$becsles_C), 4),
  "°C\n"
)

cat(
  "Legnagyobb becslés:",
  round(max(loo_686$becsles_C), 4),
  "°C\n"
)

cat(
  "p < 0,05 aránya:",
  round(mean(loo_686$p_ertek < 0.05), 3),
  "\n"
)

# 5. Háztartásszintű bootstrap
# Az építési korszakokon belül mintázunk,
# hogy minden korszak képviselve maradjon.

set.seed(686)

csoportok_686 <- split(
  seq_len(nrow(haz_685)),
  haz_685$epites_kat
)

bootstrap_686 <- replicate(500, {
  
  indexek <- unlist(
    lapply(csoportok_686, function(ind) {
      sample(
        ind,
        size = length(ind),
        replace = TRUE
      )
    }),
    use.names = FALSE
  )
  
  d <- haz_685[indexek, , drop = FALSE]
  
  m <- lm(
    formula(modell_685),
    data = d
  )
  
  unname(coef(m)[valtozo_686])
})

bootstrap_686 <- bootstrap_686[
  is.finite(bootstrap_686)
]

cat("\n--- BOOTSTRAP EREDMÉNYEK ---\n")

cat(
  "Sikeres ismétlések:",
  length(bootstrap_686),
  "\n"
)

print(
  quantile(
    bootstrap_686,
    probs = c(0.025, 0.5, 0.975)
  )
)

cat(
  "Pozitív becslések aránya:",
  round(mean(bootstrap_686 > 0), 3),
  "\n"
)

# 6. Archiválás

saveRDS(
  list(
    leiro = leiro_686,
    teljes_minta = eredmeny_teljes_686,
    legalabb_60_nap = eredmeny_60_686,
    leave_one_out = loo_686,
    bootstrap = bootstrap_686
  ),
  "IDEAL_GAMM_epitesi_korszak_stabilitas_686.rds"
)

cat("\nA 686. R-lépés befejeződött.\n")





# 687. R-lépés
# Végleges hőmérsékleti GAMM eredménycsomag

library(dplyr)
library(mgcv)

stopifnot(
  exists("gamm_nagy_679"),
  exists("gamm_hetvege_672"),
  exists("gamm_679"),
  exists("gamm_672"),
  exists("hetvege_tabla_680"),
  exists("kulteri_tabla_680"),
  exists("eredmenyek_684"),
  exists("eredmenyek_685"),
  exists("eredmeny_teljes_686"),
  exists("eredmeny_60_686"),
  exists("loo_686"),
  exists("bootstrap_686")
)

# 1. Eredménymappa

mappa_687 <- "IDEAL_GAMM_eredmenyek_687"

dir.create(
  mappa_687,
  showWarnings = FALSE
)

ment_csv_687 <- function(adat, nev) {
  write.csv2(
    adat,
    file = file.path(mappa_687, nev),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# 2. Főmodellek összehasonlító táblázata

modelltabla_687 <- data.frame(
  modell = c(
    "215 haztartasos homersekleti GAMM",
    "148 haztartasos tarsadalmi GAMM"
  ),
  
  haztartasok = c(
    n_distinct(gamm_679$homeid),
    n_distinct(gamm_672$homeid)
  ),
  
  oras_megfigyelesek = c(
    nobs(gamm_nagy_679),
    nobs(gamm_hetvege_672)
  ),
  
  magyarazott_deviancia_pct = 100 * c(
    summary(gamm_nagy_679)$dev.expl,
    summary(gamm_hetvege_672)$dev.expl
  ),
  
  korrigalt_R2 = c(
    summary(gamm_nagy_679)$r.sq,
    summary(gamm_hetvege_672)$r.sq
  )
)

ment_csv_687(
  modelltabla_687,
  "01_fomodellek.csv"
)

# 3. A 215 háztartásos GAMM simítófüggvényei

s_687 <- summary(gamm_nagy_679)$s.table

simitok_687 <- data.frame(
  osszetevo = rownames(s_687),
  s_687,
  row.names = NULL,
  check.names = FALSE
)

ment_csv_687(
  simitok_687,
  "02_nemlinearis_osszetevok.csv"
)

# 4. Háztartásszintű ellenőrzések

ment_csv_687(
  eredmenyek_684,
  "03_idojarasi_erzekenyseg_HC3.csv"
)

ment_csv_687(
  eredmenyek_685,
  "04_homersekleti_szint_HC3.csv"
)

# 5. Az építési korszak stabilitása

epites_stabilitas_687 <- data.frame(
  vizsgalat = c(
    "Teljes minta",
    "Legalabb 60 meresi nap",
    "Leave-one-out minimum",
    "Leave-one-out maximum",
    "Bootstrap 2.5%",
    "Bootstrap 97.5%"
  ),
  
  becsult_kulonbseg_C = c(
    eredmeny_teljes_686$becsles_C,
    eredmeny_60_686$becsles_C,
    min(loo_686$becsles_C),
    max(loo_686$becsles_C),
    unname(quantile(bootstrap_686, 0.025)),
    unname(quantile(bootstrap_686, 0.975))
  )
)

ment_csv_687(
  epites_stabilitas_687,
  "05_epitesi_korszak_stabilitasa.csv"
)

# 6. A hétvégi és kültéri görbék adatai

ment_csv_687(
  hetvege_tabla_680,
  "06_hetvegi_gorbek.csv"
)

ment_csv_687(
  kulteri_tabla_680,
  "07_kulteri_gorbek.csv"
)

# 7. Hétvégi hőmérsékleti görbe
# A nagyobb, 215 háztartásos mintán

png(
  file.path(mappa_687, "01_hetvegi_mintazat.png"),
  width = 1600,
  height = 950,
  res = 180
)

plot(
  hetvege_tabla_680$ora,
  hetvege_tabla_680$kulonbseg_215_C,
  type = "l",
  lwd = 3,
  col = "steelblue",
  
  xlab = "Napszak (óra)",
  ylab = "Hétvége mínusz hétköznap (°C)",
  
  main = "Hétvégi beltéri hőmérsékleti eltérés",
  xaxt = "n"
)

axis(1, at = seq(0, 23, 2))
abline(h = 0, lty = 2, col = "gray50")
box()

dev.off()

# 8. Kültéri-beltéri nemlineáris kapcsolat
# 5 °C-hoz viszonyított változás

png(
  file.path(mappa_687, "02_kulteri_kapcsolat.png"),
  width = 1600,
  height = 950,
  res = 180
)

plot(
  kulteri_tabla_680$kulteri_C,
  kulteri_tabla_680$valtozas_215_C,
  
  type = "l",
  lwd = 3,
  col = "steelblue",
  
  xlab = "Kültéri hőmérséklet (°C)",
  ylab = "Becsült beltéri eltérés az 5 °C-os értékhez képest (°C)",
  
  main = "Kültéri és beltéri hőmérséklet kapcsolata"
)

abline(h = 0, lty = 2, col = "gray50")
abline(v = 5, lty = 3, col = "gray50")

dev.off()

# 9. Építési korszakok HC3-becslései

epites_abra_687 <- eredmenyek_685 |>
  filter(
    grepl("^epites_kat", valtozo)
  )

png(
  file.path(mappa_687, "03_epitesi_korszakok.png"),
  width = 1600,
  height = 950,
  res = 180
)

x_687 <- seq_len(nrow(epites_abra_687))

plot(
  x_687,
  epites_abra_687$egyutthato_C,
  
  type = "n",
  
  xlim = c(0.5, 3.5),
  
  ylim = range(
    0,
    epites_abra_687$CI_also,
    epites_abra_687$CI_felso
  ),
  
  xaxt = "n",
  
  xlab = "Építési időszak",
  ylab = "Becsült különbség az 1919 előtt épültekhez képest (°C)",
  
  main = "Építési korszak és beltéri hőmérséklet"
)

axis(
  1,
  at = x_687,
  labels = c(
    "1919–1944",
    "1945–1980",
    "1981 után"
  )
)

abline(h = 0, lty = 2, col = "gray50")

arrows(
  x0 = x_687,
  y0 = epites_abra_687$CI_also,
  
  x1 = x_687,
  y1 = epites_abra_687$CI_felso,
  
  angle = 90,
  code = 3,
  length = 0.08,
  lwd = 2,
  col = "steelblue"
)

points(
  x_687,
  epites_abra_687$egyutthato_C,
  pch = 19,
  cex = 1.6,
  col = "steelblue"
)

mtext(
  "Háztartásszintű becslések, 95%-os HC3-intervallumok",
  side = 3,
  line = 0.3,
  cex = 0.8
)

dev.off()

# 10. Összefoglalás

cat("\n--- VÉGLEGES EREDMÉNYCSOMAG ---\n")

print(
  modelltabla_687,
  row.names = FALSE,
  digits = 5
)

cat("\nElkészült fájlok:\n")

print(
  list.files(
    mappa_687,
    full.names = TRUE
  )
)

cat("\nA 687. R-lépés befejeződött.\n")





# 688. R-lépés
# A 148 háztartásos GAMM együtthatóinak
# és simítófüggvényeinek archiválása

library(dplyr)

stopifnot(
  exists("gamm_hetvege_672"),
  exists("gamm_672"),
  exists("eredmenyek_684"),
  exists("eredmenyek_685")
)

# 1. Eredménymappa

mappa_688 <- "IDEAL_GAMM_eredmenyek_687"

dir.create(
  mappa_688,
  showWarnings = FALSE
)

# 2. Parametrikus együtthatók

ossz_688 <- summary(gamm_hetvege_672)

egyutthatok_688 <- as.data.frame(
  ossz_688$p.table
)

egyutthatok_688$valtozo <- rownames(
  egyutthatok_688
)

egyutthatok_688 <- egyutthatok_688 |>
  select(
    valtozo,
    everything()
  )

names(egyutthatok_688) <- c(
  "valtozo",
  "becsles",
  "standard_hiba",
  "t_ertek",
  "p_ertek"
)

cat("\n--- TÁRSADALMI-LAKHATÁSI GAMM ---\n")

print(
  tibble::as_tibble(egyutthatok_688),
  n = Inf
)

# 3. Simítófüggvények

simitok_688 <- as.data.frame(
  ossz_688$s.table
)

simitok_688$osszetevo <- rownames(
  simitok_688
)

simitok_688 <- simitok_688 |>
  select(
    osszetevo,
    everything()
  )

cat("\n--- NEMLINEÁRIS ÖSSZETEVŐK ---\n")

print(
  tibble::as_tibble(simitok_688),
  n = Inf
)

# 4. Mintajellemzők

minta_688 <- data.frame(
  mutato = c(
    "Háztartások",
    "Órás megfigyelések",
    "Magyarázott deviancia (%)",
    "Korrigált R2"
  ),
  ertek = c(
    n_distinct(gamm_672$homeid),
    nobs(gamm_hetvege_672),
    100 * ossz_688$dev.expl,
    ossz_688$r.sq
  )
)

# 5. Táblázatok mentése

write.csv2(
  egyutthatok_688,
  file.path(
    mappa_688,
    "08_tarsadalmi_GAMM_egyutthatok.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv2(
  simitok_688,
  file.path(
    mappa_688,
    "09_tarsadalmi_GAMM_simitok.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv2(
  minta_688,
  file.path(
    mappa_688,
    "10_tarsadalmi_GAMM_mintajellemzok.csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 6. Modell és táblázatok közös mentése

saveRDS(
  list(
    modell = gamm_hetvege_672,
    egyutthatok = egyutthatok_688,
    simitok = simitok_688,
    minta = minta_688,
    meredekseg_HC3 = eredmenyek_684,
    homersekleti_szint_HC3 = eredmenyek_685
  ),
  file.path(
    mappa_688,
    "tarsadalmi_GAMM_teljes_688.rds"
  )
)

cat("\nA 688. R-lépés befejeződött.\n")



# 689. R-lépés
# Napi gázfogyasztási adatok előzetes rekonstrukciója

library(dplyr)

stopifnot(
  exists("gas_teljes"),
  exists("napok_elfogadhato_676")
)

# 1. Legalább 30 megfelelő nappal rendelkező háztartások

hazak_689 <- napok_elfogadhato_676 |>
  count(homeid, name = "napok") |>
  filter(napok >= 30) |>
  pull(homeid)

celnapok_689 <- napok_elfogadhato_676 |>
  filter(homeid %in% hazak_689)

cat("\n--- KIINDULÓ MINTA ---\n")
cat("Háztartások:", length(hazak_689), "\n")
cat("Háztartásnapok:", nrow(celnapok_689), "\n")

# 2. A gázrekordok időközének ellenőrzése

gaz_ellenorzes_689 <- gas_teljes |>
  filter(homeid %in% hazak_689) |>
  arrange(homeid, datetime) |>
  group_by(homeid) |>
  mutate(
    tenyleges_idokoz = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  ) |>
  ungroup()

elteresek_689 <- gaz_ellenorzes_689 |>
  filter(
    is.finite(tenyleges_idokoz),
    is.finite(hours_since_previous),
    abs(tenyleges_idokoz - hours_since_previous) > 0.01
  )

cat(
  "\nEltérő időközű rekordok:",
  nrow(elteresek_689), "\n"
)

# Ha a tárolt időköz nem egyezik a ténylegessel,
# nem szabad automatikusan rekonstruálni.

stopifnot(nrow(elteresek_689) == 0)

# 3. Legfeljebb 24 órás mérési időközök
# Március eleji rekordokat is figyelembe veszünk,
# mert azok visszanyúlhatnak februárra.

gaz_689 <- gaz_ellenorzes_689 |>
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-02", tz = "UTC"),
    is.finite(hours_since_previous),
    hours_since_previous >= 1,
    hours_since_previous <= 24,
    abs(hours_since_previous -
          round(hours_since_previous)) < 0.001,
    is.finite(gas_Wh),
    gas_Wh >= 0
  ) |>
  mutate(
    k = as.integer(round(hours_since_previous))
  )

stopifnot(nrow(gaz_689) > 0)

# 4. A regisztrált időközök órákra bontása

id_689 <- rep(
  seq_len(nrow(gaz_689)),
  times = gaz_689$k
)

sorszam_689 <- sequence(gaz_689$k)

oras_689 <- data.frame(
  rekord_id = id_689,
  homeid = gaz_689$homeid[id_689],
  
  datetime = gaz_689$datetime[id_689] -
    (gaz_689$k[id_689] - sorszam_689) * 3600,
  
  k = gaz_689$k[id_689],
  gas_Wh = gaz_689$gas_Wh[id_689]
) |>
  mutate(
    datum = as.Date(datetime, tz = "UTC"),
    becsult_Wh = gas_Wh / k
  )

# Átfedő időközök kizáró ellenőrzése

dupla_689 <- sum(
  duplicated(oras_689[c("homeid", "datetime")])
)

cat("Átfedő rekonstruált órák:", dupla_689, "\n")
stopifnot(dupla_689 == 0)

# 5. Az időközök naptári napokra eső részei

reszek_689 <- oras_689 |>
  filter(
    datum >= as.Date("2017-12-01"),
    datum <= as.Date("2018-02-28")
  ) |>
  group_by(rekord_id, homeid, datum) |>
  summarise(
    orak_napon = n(),
    k = first(k),
    gas_Wh = first(gas_Wh),
    .groups = "drop"
  ) |>
  mutate(
    egyenletes_Wh = gas_Wh * orak_napon / k,
    
    # Csak a teljes egészében adott napra
    # eső időközök energiája
    also_Wh = if_else(orak_napon == k, gas_Wh, 0),
    
    # Az érintkező időközök teljes energiája
    felso_Wh = gas_Wh,
    
    atnyulo = orak_napon < k
  )

# 6. Napi előzetes fogyasztási becslések

napi_becsles_689 <- reszek_689 |>
  group_by(homeid, datum) |>
  summarise(
    lefedett_orak = sum(orak_napon),
    
    becsult_kWh = sum(egyenletes_Wh) / 1000,
    
    also_kWh = sum(also_Wh) / 1000,
    felso_kWh = sum(felso_Wh) / 1000,
    
    atnyulo_idokozok = sum(atnyulo),
    
    .groups = "drop"
  )

# 7. Visszakapcsolás a megfelelő napokhoz

napi_689 <- celnapok_689 |>
  select(
    homeid,
    datum,
    propagation_jo_orak,
    homersekleti_orak,
    gazrekordos_orak
  ) |>
  left_join(
    napi_becsles_689,
    by = c("homeid", "datum")
  ) |>
  mutate(
    lefedett_orak = coalesce(lefedett_orak, 0L),
    
    bizonytalansag_kWh = felso_kWh - also_kWh,
    
    teljes_nap = lefedett_orak == 24,
    
    # A hiányos nap fogyasztása továbbra
    # sem tekinthető teljes napi értéknek.
    felhasznalhato_kWh = if_else(
      teljes_nap,
      becsult_kWh,
      NA_real_
    )
  )

stopifnot(
  all(napi_689$lefedett_orak <= 24),
  all(
    is.na(napi_689$becsult_kWh) |
      (
        napi_689$also_kWh <= napi_689$becsult_kWh &
          napi_689$becsult_kWh <= napi_689$felso_kWh
      )
  )
)

# 8. Napi lefedettség

cat("\n--- REKONSTRUÁLT NAPI LEFEDETTSÉG ---\n")

print(summary(napi_689$lefedett_orak))

cat(
  "24 órás napok:",
  sum(napi_689$lefedett_orak == 24),
  "\n"
)

cat(
  "Legalább 20 órás napok:",
  sum(napi_689$lefedett_orak >= 20),
  "\n"
)

cat(
  "Egyetlen rekonstruált óra nélküli napok:",
  sum(napi_689$lefedett_orak == 0),
  "\n"
)

# 9. Háztartásonként hány teljes nap marad?

haz_lefedettseg_689 <- napi_689 |>
  group_by(homeid) |>
  summarise(
    napok_24 = sum(lefedett_orak == 24),
    napok_20 = sum(lefedett_orak >= 20),
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI LEFEDETTSÉG ---\n")

print(summary(haz_lefedettseg_689))

cat(
  "Legalább 30 teljes nappal rendelkező háztartások:",
  sum(haz_lefedettseg_689$napok_24 >= 30),
  "\n"
)

cat(
  "Legalább 30, minimum 20 órás nappal rendelkező háztartások:",
  sum(haz_lefedettseg_689$napok_20 >= 30),
  "\n"
)

# 10. Teljes napok fogyasztása és bizonytalansága

teljes_689 <- napi_689 |>
  filter(teljes_nap)

cat("\n--- TELJES NAPOK FOGYASZTÁSA (kWh) ---\n")

print(summary(teljes_689$felhasznalhato_kWh))

cat("\n--- NAPI HOZZÁRENDELÉSI BIZONYTALANSÁG (kWh) ---\n")

print(summary(teljes_689$bizonytalansag_kWh))

cat(
  "Éjfélen átnyúló időközzel érintett teljes napok:",
  sum(teljes_689$atnyulo_idokozok > 0),
  "\n"
)

# 11. Archiválás

saveRDS(
  list(
    napi_becsles = napi_689,
    haztartasi_lefedettseg = haz_lefedettseg_689,
    teljes_napok = teljes_689
  ),
  "IDEAL_GAMM_napi_gazrekonstrukcio_689.rds"
)

cat("\nA 689. R-lépés befejeződött.\n")





# 690. R-lépés
# A gázfogyasztás időbeli hozzárendelésének ellenőrzése

library(dplyr)

stopifnot(
  exists("gaz_689"),
  exists("oras_689"),
  exists("teljes_689")
)

# 1. A gázrekordok időközeinek megoszlása

idokozok_690 <- gaz_689 |>
  mutate(
    kategoria = case_when(
      k == 1 ~ "1 ora",
      k <= 6 ~ "2-6 ora",
      TRUE ~ "7-24 ora"
    )
  ) |>
  group_by(kategoria) |>
  summarise(
    rekordok = n(),
    energia_kWh = sum(gas_Wh) / 1000,
    .groups = "drop"
  ) |>
  mutate(
    energia_arany_pct =
      100 * energia_kWh / sum(energia_kWh)
  )

cat("\n--- GÁZREKORDOK IDŐKÖZEI ---\n")
print(idokozok_690)

# 2. Napi gázfogyasztás az eredeti
# rekordok időbélyege alapján
# Csak a legfeljebb 24 órás intervallumokkal.

idobelyeg_690 <- gaz_689 |>
  mutate(
    datum = as.Date(datetime, tz = "UTC")
  ) |>
  filter(
    datum >= as.Date("2017-12-01"),
    datum <= as.Date("2018-02-28")
  ) |>
  group_by(homeid, datum) |>
  summarise(
    idobelyeg_kWh = sum(gas_Wh) / 1000,
    gazrekordok = n(),
    .groups = "drop"
  )

# 3. A rekonstrukcióhoz felhasznált
# 1 órás és többórás időközök elkülönítése

oras_minoseg_690 <- oras_689 |>
  filter(
    datum >= as.Date("2017-12-01"),
    datum <= as.Date("2018-02-28")
  ) |>
  group_by(homeid, datum) |>
  summarise(
    orak_1 = sum(k == 1),
    orak_2_6 = sum(k >= 2 & k <= 6),
    orak_7_24 = sum(k >= 7 & k <= 24),
    
    energia_1_kWh =
      sum(becsult_Wh[k == 1]) / 1000,
    
    .groups = "drop"
  )

# 4. A két napi fogyasztási becslés
# összehasonlítása

osszevetes_690 <- teljes_689 |>
  left_join(
    idobelyeg_690,
    by = c("homeid", "datum")
  ) |>
  left_join(
    oras_minoseg_690,
    by = c("homeid", "datum")
  ) |>
  mutate(
    idobelyeg_kWh =
      coalesce(idobelyeg_kWh, 0),
    
    elteres_abs_kWh =
      abs(becsult_kWh - idobelyeg_kWh),
    
    elteres_rel_pct =
      100 * elteres_abs_kWh / becsult_kWh,
    
    bizonytalansag_rel_pct =
      100 * bizonytalansag_kWh / becsult_kWh,
    
    energia_1_arany_pct =
      100 * energia_1_kWh / becsult_kWh
  )

stopifnot(
  nrow(osszevetes_690) == 3062,
  all(is.finite(osszevetes_690$elteres_rel_pct))
)

# 5. A napi különbségek eloszlása

cat("\n--- NAPI ELTÉRÉS (kWh) ---\n")

print(summary(
  osszevetes_690$elteres_abs_kWh
))

cat("\n--- RELATÍV NAPI ELTÉRÉS (%) ---\n")

print(quantile(
  osszevetes_690$elteres_rel_pct,
  probs = c(0, 0.25, 0.5, 0.75, 0.9, 0.95, 1)
))

cat("\n--- NAPI HOZZÁRENDELÉSI TARTOMÁNY (%) ---\n")

print(quantile(
  osszevetes_690$bizonytalansag_rel_pct,
  probs = c(0, 0.25, 0.5, 0.75, 0.9, 0.95, 1)
))

# 6. Hány nap tartozik az eltérő
# érzékenységi kategóriákba?

minoseg_690 <- data.frame(
  feltetel = c(
    "Idobelyeg-elteres legfeljebb 10%",
    "Idobelyeg-elteres legfeljebb 25%",
    "Idobelyeg-elteres legfeljebb 50%",
    "Hozzarendelesi tartomany legfeljebb 25%",
    "Energia legalabb 80%-a egyoras idokozbol"
  ),
  
  napok = c(
    sum(osszevetes_690$elteres_rel_pct <= 10),
    sum(osszevetes_690$elteres_rel_pct <= 25),
    sum(osszevetes_690$elteres_rel_pct <= 50),
    sum(osszevetes_690$bizonytalansag_rel_pct <= 25),
    sum(osszevetes_690$energia_1_arany_pct >= 80)
  )
) |>
  mutate(
    arany_pct = 100 * napok / nrow(osszevetes_690)
  )

cat("\n--- ÉRZÉKENYSÉGI KATEGÓRIÁK ---\n")

print(minoseg_690)

# 7. Háztartási szinten mennyi adat maradna?
# A 25%-os határ itt még csak diagnosztikai
# példa, nem végleges kizárási feltétel.

haz_minoseg_690 <- osszevetes_690 |>
  group_by(homeid) |>
  summarise(
    teljes_napok = n(),
    
    napok_kis_elteressel =
      sum(elteres_rel_pct <= 25),
    
    napok_kis_tartomannyal =
      sum(bizonytalansag_rel_pct <= 25),
    
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI ÉRZÉKENYSÉG ---\n")

print(summary(haz_minoseg_690))

cat(
  "\nLegalább 30 nap, <=25% időbélyeg-eltéréssel:",
  sum(haz_minoseg_690$napok_kis_elteressel >= 30),
  "\n"
)

cat(
  "Legalább 30 nap, <=25% hozzárendelési tartománnyal:",
  sum(haz_minoseg_690$napok_kis_tartomannyal >= 30),
  "\n"
)

# 8. A legnagyobb napi eltérések

cat("\n--- 10 LEGNAGYOBB ELTÉRÉS ---\n")

print(
  osszevetes_690 |>
    arrange(desc(elteres_abs_kWh)) |>
    select(
      homeid,
      datum,
      becsult_kWh,
      idobelyeg_kWh,
      elteres_abs_kWh,
      bizonytalansag_kWh,
      orak_1,
      orak_7_24
    ) |>
    slice_head(n = 10)
)

# 9. Archiválás

saveRDS(
  list(
    idokozok = idokozok_690,
    napi_osszevetes = osszevetes_690,
    minosegi_osszefoglalo = minoseg_690,
    haztartasi_minoseg = haz_minoseg_690
  ),
  "IDEAL_GAMM_gaz_hozzarendeles_690.rds"
)

cat("\nA 690. R-lépés befejeződött.\n")






# 691. R-lépés
# A napi gázfogyasztási elemzési minta előkészítése

library(dplyr)

stopifnot(
  exists("osszevetes_690"),
  exists("napi_684")
)

# 1. Minőségi küszöb: legfeljebb 25%-os
# napi hozzárendelési tartomány

napok_jok_691 <- osszevetes_690 |>
  filter(
    is.finite(bizonytalansag_rel_pct),
    bizonytalansag_rel_pct <= 25,
    is.finite(becsult_kWh),
    becsult_kWh > 0
  )

hazak_691 <- napok_jok_691 |>
  count(homeid, name = "megfelelo_napok") |>
  filter(megfelelo_napok >= 30) |>
  pull(homeid)

cat("\n--- SZIGORÚBB GÁZFOGYASZTÁSI MINTA ---\n")

cat(
  "Legalább 30 megfelelő nappal rendelkező háztartások:",
  length(hazak_691), "\n"
)

# 2. Napi beltéri és kültéri hőmérsékletek

homerseklet_691 <- napi_684 |>
  select(
    homeid,
    datum,
    belteri_C,
    kulteri_C,
    meresi_orak
  ) |>
  mutate(
    homeid = as.character(homeid)
  )

stopifnot(
  !anyDuplicated(
    homerseklet_691[c("homeid", "datum")]
  )
)

# 3. Elemzési adatbázis

adat_691 <- napok_jok_691 |>
  filter(homeid %in% hazak_691) |>
  left_join(
    homerseklet_691,
    by = c("homeid", "datum")
  ) |>
  mutate(
    honap = format(datum, "%Y-%m")
  )

cat("\n--- HŐMÉRSÉKLETI ÖSSZEKAPCSOLÁS ---\n")

cat(
  "Háztartásnapok az összekapcsolás előtt:",
  nrow(adat_691), "\n"
)

cat(
  "Hiányzó kültéri hőmérsékletű napok:",
  sum(!is.finite(adat_691$kulteri_C)), "\n"
)

cat(
  "Hiányzó beltéri hőmérsékletű napok:",
  sum(!is.finite(adat_691$belteri_C)), "\n"
)

adat_691 <- adat_691 |>
  filter(
    is.finite(kulteri_C),
    is.finite(belteri_C)
  )

# 4. Végleges, legalább 30 napos háztartások

hazak_vegleges_691 <- adat_691 |>
  count(homeid, name = "napok") |>
  filter(napok >= 30) |>
  pull(homeid)

adat_691 <- adat_691 |>
  filter(homeid %in% hazak_vegleges_691) |>
  arrange(homeid, datum)

stopifnot(
  !anyDuplicated(
    adat_691[c("homeid", "datum")]
  )
)

cat("\n--- VÉGLEGES ELEMZÉSI MINTA ---\n")

cat(
  "Háztartások:",
  n_distinct(adat_691$homeid), "\n"
)

cat(
  "Háztartásnapok:",
  nrow(adat_691), "\n"
)

# 5. Fogyasztás és hőmérséklet eloszlása

cat("\n--- NAPI GÁZFOGYASZTÁS (kWh) ---\n")

print(
  summary(adat_691$becsult_kWh)
)

cat("\n--- NAPI KÜLTÉRI HŐMÉRSÉKLET (°C) ---\n")

print(
  summary(adat_691$kulteri_C)
)

cat("\n--- NAPI BELTÉRI HŐMÉRSÉKLET (°C) ---\n")

print(
  summary(adat_691$belteri_C)
)

# 6. Téli hónapok lefedettsége

havi_691 <- adat_691 |>
  group_by(honap) |>
  summarise(
    haztartasok = n_distinct(homeid),
    haztartasnapok = n(),
    median_gaz_kWh = median(becsult_kWh),
    median_kulteri_C = median(kulteri_C),
    .groups = "drop"
  )

cat("\n--- HÓNAPONKÉNTI LEFEDETTSÉG ---\n")

print(havi_691)

# 7. Háztartásonkénti összefoglalás

haz_ossz_691 <- adat_691 |>
  group_by(homeid) |>
  summarise(
    napok = n(),
    honapok = n_distinct(honap),
    
    atlag_gaz_kWh = mean(becsult_kWh),
    median_gaz_kWh = median(becsult_kWh),
    
    kulteri_szoras_C = sd(kulteri_C),
    
    atlag_hozzarendelesi_tartomany_pct =
      mean(bizonytalansag_rel_pct),
    
    .groups = "drop"
  )

cat("\n--- HÁZTARTÁSI ÖSSZEFOGLALÁS ---\n")

print(summary(haz_ossz_691))

cat(
  "\nMindhárom téli hónapban megfigyelt háztartások:",
  sum(haz_ossz_691$honapok == 3),
  "\n"
)

# 8. A minőségi küszöb érzékenysége
# 10%, 25% és 50% mellett

kuszobok_691 <- bind_rows(
  lapply(c(10, 25, 50), function(kuszob) {
    
    d <- osszevetes_690 |>
      filter(
        is.finite(bizonytalansag_rel_pct),
        bizonytalansag_rel_pct <= kuszob
      )
    
    h <- d |>
      count(homeid) |>
      filter(n >= 30)
    
    data.frame(
      kuszob_pct = kuszob,
      megfelelo_napok = nrow(d),
      haztartasok_30_nappal = nrow(h)
    )
  })
)

cat("\n--- KÜSZÖBÉRZÉKENYSÉG ---\n")

print(kuszobok_691)

# 9. Szélsőséges napi fogyasztási értékek

cat("\n--- 10 LEGNAGYOBB NAPI FOGYASZTÁS ---\n")

print(
  adat_691 |>
    arrange(desc(becsult_kWh)) |>
    select(
      homeid,
      datum,
      becsult_kWh,
      kulteri_C,
      belteri_C,
      bizonytalansag_rel_pct,
      orak_1,
      orak_7_24
    ) |>
    slice_head(n = 10)
)

cat(
  "\n200 kWh feletti napok:",
  sum(adat_691$becsult_kWh > 200),
  "\n"
)

cat(
  "300 kWh feletti napok:",
  sum(adat_691$becsult_kWh > 300),
  "\n"
)

# 10. Archiválás

saveRDS(
  list(
    elemzesi_adat = adat_691,
    haztartasi_osszefoglalo = haz_ossz_691,
    havi_lefedettseg = havi_691,
    kuszoberzekenyseg = kuszobok_691
  ),
  "IDEAL_GAMM_napi_gaz_elemzesi_minta_691.rds"
)

cat("\nA 691. R-lépés befejeződött.\n")








# 692. R-lépés
# Feltáró napi gázfogyasztási GAMM
# 48 háztartás, 2017/18-as tél

library(dplyr)
library(mgcv)

stopifnot(exists("adat_691"))

# 1. Modelladat

gaz_modell_692 <- adat_691 |>
  mutate(
    homeid = factor(homeid),
    
    nap_szezon = as.integer(
      datum - as.Date("2017-12-01")
    ) + 1L,
    
    hetvege = factor(
      if_else(
        as.integer(format(datum, "%u")) >= 6,
        "hetvege",
        "hetkoznap"
      ),
      levels = c("hetkoznap", "hetvege")
    ),
    
    log_gaz_kWh = log(becsult_kWh)
  ) |>
  arrange(homeid, datum)

stopifnot(
  n_distinct(gaz_modell_692$homeid) == 48,
  nrow(gaz_modell_692) == 2198,
  all(is.finite(gaz_modell_692$log_gaz_kWh)),
  !anyDuplicated(
    gaz_modell_692[c("homeid", "datum")]
  )
)

# 2. Napi gázfogyasztási GAMM
# Háztartási véletlen hatással

gamm_gaz_692 <- mgcv::gam(
  log_gaz_kWh ~
    
    # Kültéri hőmérséklet
    s(kulteri_C, k = 8) +
    
    # Szezonon belüli változás
    s(nap_szezon, k = 10) +
    
    # Hétvége
    hetvege +
    
    # Háztartási véletlen hatás
    s(homeid, bs = "re"),
  
  data = gaz_modell_692,
  
  family = gaussian(),
  method = "REML"
)

# 3. Modelleredmények

cat("\n--- NAPI GÁZFOGYASZTÁSI GAMM ---\n")

print(summary(gamm_gaz_692))

cat("\n--- MODELLILLESZKEDÉS ---\n")

cat(
  "Magyarázott deviancia (%):",
  round(
    summary(gamm_gaz_692)$dev.expl * 100,
    3
  ),
  "\n"
)

cat(
  "Korrigált R2:",
  round(
    summary(gamm_gaz_692)$r.sq,
    4
  ),
  "\n"
)

# 4. Kültéri hőmérsékleti görbe
# Az 5 °C-os értékhez viszonyítva

grid_692 <- seq(
  quantile(gaz_modell_692$kulteri_C, 0.02),
  quantile(gaz_modell_692$kulteri_C, 0.98),
  length.out = 101
)

uj_692 <- gaz_modell_692[
  rep(1, length(grid_692)),
  ,
  drop = FALSE
]

uj_692$kulteri_C <- grid_692

pred_692 <- as.numeric(
  predict(
    gamm_gaz_692,
    newdata = uj_692,
    type = "terms",
    terms = "s(kulteri_C)"
  )[, 1]
)

ref_692 <- gaz_modell_692[1, , drop = FALSE]
ref_692$kulteri_C <- 5

ref_ertek_692 <- as.numeric(
  predict(
    gamm_gaz_692,
    newdata = ref_692,
    type = "terms",
    terms = "s(kulteri_C)"
  )[, 1]
)

gorbe_692 <- data.frame(
  kulteri_C = grid_692,
  log_elteres = pred_692 - ref_ertek_692
) |>
  mutate(
    fogyasztas_elteres_pct =
      100 * (exp(log_elteres) - 1)
  )

# 5. Értelmezhető hőmérsékleti pontok

pontok_692 <- gaz_modell_692[
  rep(1, 3),
  ,
  drop = FALSE
]

pontok_692$kulteri_C <- c(0, 5, 10)

pred_pontok_692 <- as.numeric(
  predict(
    gamm_gaz_692,
    newdata = pontok_692,
    type = "terms",
    terms = "s(kulteri_C)"
  )[, 1]
)

ponttabla_692 <- data.frame(
  kulteri_C = c(0, 5, 10),
  fogyasztas_elteres_pct =
    100 * (
      exp(pred_pontok_692 - pred_pontok_692[2]) -
        1
    )
)

cat("\n--- FOGYASZTÁSI ELTÉRÉSEK 5 °C-HOZ KÉPEST ---\n")

print(
  ponttabla_692,
  row.names = FALSE,
  digits = 5
)

# 6. Ábra

plot(
  gorbe_692$kulteri_C,
  gorbe_692$fogyasztas_elteres_pct,
  
  type = "l",
  lwd = 2,
  col = "steelblue",
  
  xlab = "Napi átlagos kültéri hőmérséklet (°C)",
  
  ylab = "Becsült fogyasztási eltérés 5 °C-hoz képest (%)",
  
  main = "Napi gázfogyasztás és kültéri hőmérséklet"
)

abline(h = 0, lty = 2)
abline(v = 5, lty = 3)

# 7. Egymást követő napok reziduumai

rez_692 <- as.numeric(
  residuals(
    gamm_gaz_692,
    type = "pearson"
  )
)

i_692 <- seq.int(
  2L,
  nrow(gaz_modell_692)
)

j_692 <- i_692 - 1L

jo_692 <- (
  as.character(gaz_modell_692$homeid[i_692]) ==
    as.character(gaz_modell_692$homeid[j_692])
) & (
  as.integer(
    gaz_modell_692$datum[i_692] -
      gaz_modell_692$datum[j_692]
  ) == 1L
)

lag1_692 <- cor(
  rez_692[i_692[jo_692]],
  rez_692[j_692[jo_692]],
  use = "complete.obs"
)

cat("\n--- REZIDUÁLIS AUTOKORRELÁCIÓ ---\n")

cat(
  "Egymást követő napok párosításai:",
  sum(jo_692),
  "\n"
)

cat(
  "Lag-1 reziduális korreláció:",
  round(lag1_692, 4),
  "\n"
)

# 8. Bázisdimenziós diagnosztika

set.seed(692)

k_692 <- mgcv::k.check(
  gamm_gaz_692,
  n.rep = 150
)

cat("\n--- K-DIAGNOSZTIKA ---\n")

print(k_692)

# 9. Archiválás

saveRDS(
  list(
    modell = gamm_gaz_692,
    modelladat = gaz_modell_692,
    kulteri_gorbe = gorbe_692,
    homersekleti_pontok = ponttabla_692,
    rezidualis_lag1 = lag1_692,
    k_diagnosztika = k_692
  ),
  "IDEAL_GAMM_napi_gaz_feltaro_692.rds"
)

cat("\nA 692. R-lépés befejeződött.\n")







# 693. R-lépés
# Napi gázfogyasztási GAMM AR(1)-korrekcióval

library(dplyr)
library(mgcv)

stopifnot(
  exists("gaz_modell_692"),
  exists("gamm_gaz_692"),
  exists("lag1_692")
)

# 1. Időben rendezett modelladat

gaz_693 <- gaz_modell_692 |>
  arrange(homeid, datum) |>
  group_by(homeid) |>
  mutate(
    nap_elteres_693 = as.integer(
      datum - lag(datum)
    ),
    AR_start_693 =
      is.na(nap_elteres_693) |
      nap_elteres_693 != 1L
  ) |>
  ungroup()

stopifnot(
  nrow(gaz_693) == 2198,
  n_distinct(gaz_693$homeid) == 48,
  !anyNA(gaz_693$AR_start_693)
)

cat("\n--- AR(1)-SZAKASZOK ---\n")

cat(
  "Önálló korrelációs szakaszok:",
  sum(gaz_693$AR_start_693), "\n"
)

# 2. AR(1)-paraméter

rho_693 <- as.numeric(lag1_692)

stopifnot(
  is.finite(rho_693),
  rho_693 >= 0,
  rho_693 < 1
)

cat(
  "Alkalmazott rho:",
  round(rho_693, 4), "\n"
)

# 3. GAMM AR(1)-korrekcióval

gamm_gaz_ar1_693 <- mgcv::bam(
  log_gaz_kWh ~
    s(kulteri_C, k = 8) +
    s(nap_szezon, k = 10) +
    hetvege +
    s(homeid, bs = "re"),
  
  data = gaz_693,
  
  family = gaussian(),
  method = "fREML",
  discrete = TRUE,
  nthreads = 2,
  
  rho = rho_693,
  AR.start = gaz_693$AR_start_693
)

cat("\n--- AR(1)-KORRIGÁLT GAMM ---\n")

print(summary(gamm_gaz_ar1_693))

# 4. Modellösszefoglaló

osszehasonlitas_693 <- data.frame(
  modell = c(
    "AR(1) nelkul",
    "AR(1) korrekcioval"
  ),
  
  magyarazott_deviancia_pct = 100 * c(
    summary(gamm_gaz_692)$dev.expl,
    summary(gamm_gaz_ar1_693)$dev.expl
  ),
  
  korrigalt_R2 = c(
    summary(gamm_gaz_692)$r.sq,
    summary(gamm_gaz_ar1_693)$r.sq
  ),
  
  kulteri_edf = c(
    summary(gamm_gaz_692)$s.table[
      "s(kulteri_C)", "edf"
    ],
    summary(gamm_gaz_ar1_693)$s.table[
      "s(kulteri_C)", "edf"
    ]
  ),
  
  hetvege_log_egyutthato = c(
    coef(gamm_gaz_692)["hetvegehetvege"],
    coef(gamm_gaz_ar1_693)["hetvegehetvege"]
  )
) |>
  mutate(
    hetvege_pct =
      100 * (exp(hetvege_log_egyutthato) - 1)
  )

cat("\n--- MODELLEK ÖSSZEHASONLÍTÁSA ---\n")

print(
  osszehasonlitas_693,
  row.names = FALSE,
  digits = 5
)

# 5. Kültéri hőmérsékleti összefüggés
# mindkét modell alapján

pontbecsles_693 <- function(modell) {
  
  uj <- gaz_693[
    rep(1, 3),
    ,
    drop = FALSE
  ]
  
  uj$kulteri_C <- c(0, 5, 10)
  
  pred <- as.numeric(
    predict(
      modell,
      newdata = uj,
      type = "terms",
      terms = "s(kulteri_C)"
    )[, 1]
  )
  
  100 * (exp(pred - pred[2]) - 1)
}

ponttabla_693 <- data.frame(
  kulteri_C = c(0, 5, 10),
  
  eredeti_pct =
    pontbecsles_693(gamm_gaz_692),
  
  AR1_pct =
    pontbecsles_693(gamm_gaz_ar1_693)
) |>
  mutate(
    elteres_szazalekpont =
      AR1_pct - eredeti_pct
  )

cat("\n--- KÜLTÉRI HŐMÉRSÉKLETI HATÁS ---\n")

print(
  ponttabla_693,
  row.names = FALSE,
  digits = 5
)

# 6. Standardizált reziduumok
# Az AR(1)-korrekció után

rez_693 <- as.numeric(
  gamm_gaz_ar1_693$std.rsd
)

stopifnot(
  length(rez_693) == nrow(gaz_693),
  all(is.finite(rez_693))
)

i_693 <- seq.int(
  2L,
  nrow(gaz_693)
)

j_693 <- i_693 - 1L

jo_693 <- (
  as.character(gaz_693$homeid[i_693]) ==
    as.character(gaz_693$homeid[j_693])
) & (
  as.integer(
    gaz_693$datum[i_693] -
      gaz_693$datum[j_693]
  ) == 1L
)

lag1_693 <- cor(
  rez_693[i_693[jo_693]],
  rez_693[j_693[jo_693]],
  use = "complete.obs"
)

cat("\n--- REZIDUÁLIS KORRELÁCIÓ ---\n")

cat(
  "Korrekció előtt:",
  round(lag1_692, 4), "\n"
)

cat(
  "Korrekció után:",
  round(lag1_693, 4), "\n"
)

cat(
  "Vizsgált szomszédos nappárok:",
  sum(jo_693), "\n"
)

# 7. Archiválás

saveRDS(
  list(
    modell = gamm_gaz_ar1_693,
    modelladat = gaz_693,
    AR_rho = rho_693,
    modellosszehasonlitas = osszehasonlitas_693,
    homersekleti_pontok = ponttabla_693,
    rezidualis_lag1 = lag1_693
  ),
  "IDEAL_GAMM_napi_gaz_AR1_693.rds"
)

cat("\nA 693. R-lépés befejeződött.\n")







# 694. R-lépés
# Napi gázfogyasztási GAMM érzékenységvizsgálata

library(dplyr)
library(mgcv)

stopifnot(
  exists("osszevetes_690"),
  exists("napi_684"),
  exists("gaz_693"),
  exists("gamm_gaz_ar1_693"),
  exists("rho_693")
)

# 1. Napi hőmérsékleti adatok

homerseklet_694 <- napi_684 |>
  mutate(
    homeid = as.character(homeid)
  ) |>
  select(
    homeid,
    datum,
    belteri_C,
    kulteri_C
  )

stopifnot(
  !anyDuplicated(
    homerseklet_694[c("homeid", "datum")]
  )
)

# 2. Elemzési adat előállítása
# különböző minőségi feltételekkel

minta_694 <- function(kuszob, max_kWh = Inf) {
  
  d <- osszevetes_690 |>
    mutate(
      homeid = as.character(homeid)
    ) |>
    filter(
      is.finite(bizonytalansag_rel_pct),
      bizonytalansag_rel_pct <= kuszob,
      is.finite(becsult_kWh),
      becsult_kWh > 0,
      becsult_kWh <= max_kWh
    ) |>
    left_join(
      homerseklet_694,
      by = c("homeid", "datum")
    ) |>
    filter(
      is.finite(kulteri_C),
      is.finite(belteri_C)
    )
  
  hazak <- d |>
    count(homeid, name = "napok") |>
    filter(napok >= 30) |>
    pull(homeid)
  
  d |>
    filter(homeid %in% hazak) |>
    mutate(
      homeid = factor(homeid),
      
      nap_szezon = as.integer(
        datum - as.Date("2017-12-01")
      ) + 1L,
      
      hetvege = factor(
        if_else(
          as.integer(format(datum, "%u")) >= 6,
          "hetvege",
          "hetkoznap"
        ),
        levels = c("hetkoznap", "hetvege")
      ),
      
      log_gaz_kWh = log(becsult_kWh)
    ) |>
    arrange(homeid, datum) |>
    group_by(homeid) |>
    mutate(
      nap_elteres = as.integer(
        datum - lag(datum)
      ),
      
      AR_start =
        is.na(nap_elteres) |
        nap_elteres != 1L
    ) |>
    ungroup()
}

# 3. Négy elemzési minta

adatok_694 <- list(
  szigoru_10 = minta_694(10),
  
  alap_25 = minta_694(25),
  
  engedekeny_50 = minta_694(50),
  
  alap_25_max300 = minta_694(
    25,
    max_kWh = 300
  )
)

# Az alapminta azonosságának ellenőrzése

kulcs_694 <- function(d) {
  paste(
    as.character(d$homeid),
    as.character(d$datum)
  )
}

stopifnot(
  nrow(adatok_694$alap_25) == 2198,
  
  setequal(
    kulcs_694(adatok_694$alap_25),
    kulcs_694(gaz_693)
  )
)

cat("\n--- ELEMZÉSI MINTÁK ---\n")

mintak_694 <- bind_rows(
  lapply(names(adatok_694), function(nev) {
    
    d <- adatok_694[[nev]]
    
    data.frame(
      modell = nev,
      haztartasok = n_distinct(d$homeid),
      haztartasnapok = nrow(d),
      AR_szakaszok = sum(d$AR_start),
      median_fogyasztas_kWh =
        median(d$becsult_kWh)
    )
  })
)

print(mintak_694)

# 4. Azonos specifikációjú modellek
# A rho értékét változatlanul tartjuk.

illeszt_694 <- function(d) {
  
  mgcv::bam(
    log_gaz_kWh ~
      s(kulteri_C, k = 8) +
      s(nap_szezon, k = 10) +
      hetvege +
      s(homeid, bs = "re"),
    
    data = d,
    
    family = gaussian(),
    method = "fREML",
    discrete = TRUE,
    nthreads = 2,
    
    rho = rho_693,
    AR.start = d$AR_start
  )
}

modellek_694 <- list(
  szigoru_10 = illeszt_694(
    adatok_694$szigoru_10
  ),
  
  # Az alapmodell már rendelkezésre áll.
  alap_25 = gamm_gaz_ar1_693,
  
  engedekeny_50 = illeszt_694(
    adatok_694$engedekeny_50
  ),
  
  alap_25_max300 = illeszt_694(
    adatok_694$alap_25_max300
  )
)

# 5. Kültéri hőmérsékleti különbség
# 0 és 10 °C mellett, 5 °C-hoz viszonyítva

pontok_694 <- function(modell, adat) {
  
  uj <- adat[
    rep(1, 3),
    ,
    drop = FALSE
  ]
  
  uj$kulteri_C <- c(0, 5, 10)
  
  becsles <- as.numeric(
    predict(
      modell,
      newdata = uj,
      type = "terms",
      terms = "s(kulteri_C)"
    )[, 1]
  )
  
  100 * (exp(becsles - becsles[2]) - 1)
}

# 6. Eredmények összehasonlítása

eredmeny_694 <- bind_rows(
  lapply(names(modellek_694), function(nev) {
    
    modell <- modellek_694[[nev]]
    adat <- adatok_694[[nev]]
    
    ossz <- summary(modell)
    
    pont <- pontok_694(
      modell,
      adat
    )
    
    hetvege_log <- unname(
      coef(modell)["hetvegehetvege"]
    )
    
    data.frame(
      modell = nev,
      
      haztartasok =
        n_distinct(adat$homeid),
      
      megfigyelesek =
        nrow(adat),
      
      deviance_pct =
        100 * ossz$dev.expl,
      
      kulteri_edf =
        ossz$s.table[
          "s(kulteri_C)", "edf"
        ],
      
      hideg_0C_pct = pont[1],
      
      meleg_10C_pct = pont[3],
      
      hetvege_pct =
        100 * (exp(hetvege_log) - 1),
      
      hetvege_p =
        ossz$p.table[
          "hetvegehetvege",
          "Pr(>|t|)"
        ]
    )
  })
)

cat("\n--- ÉRZÉKENYSÉGVIZSGÁLAT ---\n")

print(
  eredmeny_694,
  row.names = FALSE,
  digits = 5
)

# 7. Az alapmodellhez képesti eltérések

alap_694 <- eredmeny_694 |>
  filter(modell == "alap_25")

elteres_694 <- eredmeny_694 |>
  mutate(
    kulonbseg_0C_szazalekpont =
      hideg_0C_pct -
      alap_694$hideg_0C_pct,
    
    kulonbseg_10C_szazalekpont =
      meleg_10C_pct -
      alap_694$meleg_10C_pct
  ) |>
  select(
    modell,
    haztartasok,
    kulonbseg_0C_szazalekpont,
    kulonbseg_10C_szazalekpont
  )

cat("\n--- ELTÉRÉS A 25%-OS ALAPMODELLTŐL ---\n")

print(
  elteres_694,
  row.names = FALSE,
  digits = 5
)

# 8. Archiválás

saveRDS(
  list(
    mintak = mintak_694,
    eredmenyek = eredmeny_694,
    elteresek = elteres_694,
    modellek = modellek_694
  ),
  "IDEAL_GAMM_gaz_erzekenyseg_694.rds"
)

write.csv2(
  eredmeny_694,
  "IDEAL_GAMM_gaz_erzekenyseg_694.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\nA 694. R-lépés befejeződött.\n")













# 695. R-lépés
# A kültéri hőmérséklet és gázfogyasztás
# kapcsolatának háztartásszintű ellenőrzése

library(dplyr)

stopifnot(
  exists("gaz_693"),
  exists("ponttabla_693")
)

# 1. Háztartásonkénti adatok

haz_listak_695 <- split(
  gaz_693,
  as.character(gaz_693$homeid)
)

# 2. Külön regresszió minden háztartásra

haz_meredeksegek_695 <- bind_rows(
  lapply(names(haz_listak_695), function(id) {
    
    d <- haz_listak_695[[id]]
    
    d$honap <- factor(d$honap)
    d$hetvege <- droplevels(d$hetvege)
    
    # Hónap és hétvége kontrollálása
    if (nlevels(d$hetvege) >= 2) {
      
      m <- lm(
        log_gaz_kWh ~
          kulteri_C + honap + hetvege,
        data = d
      )
      
    } else {
      
      m <- lm(
        log_gaz_kWh ~
          kulteri_C + honap,
        data = d
      )
    }
    
    b <- unname(
      coef(m)["kulteri_C"]
    )
    
    data.frame(
      homeid = id,
      napok = nrow(d),
      
      atlag_gaz_kWh =
        mean(d$becsult_kWh),
      
      median_gaz_kWh =
        median(d$becsult_kWh),
      
      min_kulteri_C =
        min(d$kulteri_C),
      
      max_kulteri_C =
        max(d$kulteri_C),
      
      kulteri_meredekseg = b,
      
      # 0 °C a 5 °C-hoz képest
      hideg_0C_pct =
        100 * (exp(-5 * b) - 1),
      
      # 10 °C az 5 °C-hoz képest
      meleg_10C_pct =
        100 * (exp(5 * b) - 1)
    )
  })
)

stopifnot(
  nrow(haz_meredeksegek_695) == 48,
  all(is.finite(
    haz_meredeksegek_695$kulteri_meredekseg
  ))
)

# 3. A meredekségek eloszlása

cat("\n--- HÁZTARTÁSI MERED EKSÉGEK ---\n")

print(summary(
  haz_meredeksegek_695$kulteri_meredekseg
))

cat(
  "\nNegatív meredekségű háztartások:",
  sum(
    haz_meredeksegek_695$kulteri_meredekseg < 0
  ),
  "/ 48\n"
)

cat(
  "Negatív meredekségek aránya (%):",
  round(
    100 * mean(
      haz_meredeksegek_695$kulteri_meredekseg < 0
    ),
    2
  ),
  "\n"
)

# 4. Az 5 °C-hoz viszonyított eltérések

cat("\n--- HÁZTARTÁSSZINTŰ FOGYASZTÁSI ELTÉRÉSEK ---\n")

print(summary(
  haz_meredeksegek_695$hideg_0C_pct
))

print(summary(
  haz_meredeksegek_695$meleg_10C_pct
))

# 5. Van-e megfelelő kültéri hőmérsékleti
# tartomány az egyes háztartásokban?

cat("\n--- MEGFIGYELT HŐMÉRSÉKLETI TARTOMÁNY ---\n")

cat(
  "0 °C-ot tartalmazó tartományú háztartások:",
  sum(
    haz_meredeksegek_695$min_kulteri_C <= 0 &
      haz_meredeksegek_695$max_kulteri_C >= 0
  ),
  "\n"
)

cat(
  "5 °C-ot tartalmazó tartományú háztartások:",
  sum(
    haz_meredeksegek_695$min_kulteri_C <= 5 &
      haz_meredeksegek_695$max_kulteri_C >= 5
  ),
  "\n"
)

cat(
  "10 °C-ot tartalmazó tartományú háztartások:",
  sum(
    haz_meredeksegek_695$min_kulteri_C <= 10 &
      haz_meredeksegek_695$max_kulteri_C >= 10
  ),
  "\n"
)

# 6. Kisebb és nagyobb fogyasztók
# közötti összehasonlítás

hatar_695 <- quantile(
  haz_meredeksegek_695$atlag_gaz_kWh,
  0.75
)

fogyasztasi_csoport_695 <- haz_meredeksegek_695 |>
  mutate(
    csoport = if_else(
      atlag_gaz_kWh >= hatar_695,
      "Felso fogyasztasi kvartilis",
      "Also harom kvartilis"
    )
  ) |>
  group_by(csoport) |>
  summarise(
    haztartasok = n(),
    
    negativ_meredeksegek = sum(
      kulteri_meredekseg < 0
    ),
    
    median_meredekseg =
      median(kulteri_meredekseg),
    
    median_0C_pct =
      median(hideg_0C_pct),
    
    .groups = "drop"
  )

cat("\n--- FOGYASZTÁSI CSOPORTOK ---\n")

print(fogyasztasi_csoport_695)

# 7. Legszélsőségesebb háztartási meredekségek

cat("\n--- LEGERŐSEBB NEGATÍV KAPCSOLATOK ---\n")

print(
  haz_meredeksegek_695 |>
    arrange(kulteri_meredekseg) |>
    slice_head(n = 8)
)

cat("\n--- LEGGYENGÉBB / POZITÍV KAPCSOLATOK ---\n")

print(
  haz_meredeksegek_695 |>
    arrange(desc(kulteri_meredekseg)) |>
    slice_head(n = 8)
)

# 8. Összehasonlítás a közös GAMM-mel
# A GAMM 0–5 °C közötti átlagos
# logaritmikus meredeksége

gamm_meredekseg_695 <- -log(
  1 + ponttabla_693$AR1_pct[
    ponttabla_693$kulteri_C == 0
  ] / 100
) / 5

cat("\n--- KÖZÖS GAMM ÖSSZEHASONLÍTÁS ---\n")

cat(
  "Közös GAMM közelítő meredeksége:",
  round(gamm_meredekseg_695, 5),
  "\n"
)

cat(
  "Háztartási meredekségek mediánja:",
  round(
    median(
      haz_meredeksegek_695$kulteri_meredekseg
    ),
    5
  ),
  "\n"
)

# 9. Ábra

plot(
  haz_meredeksegek_695$atlag_gaz_kWh,
  haz_meredeksegek_695$kulteri_meredekseg,
  
  pch = 19,
  col = "steelblue",
  
  xlab = "Átlagos napi gázfogyasztás (kWh)",
  ylab = "Háztartási kültéri meredekség",
  
  main = "Gázfogyasztási meredekségek háztartásonként"
)

abline(
  h = 0,
  lty = 2,
  col = "gray50"
)

abline(
  h = gamm_meredekseg_695,
  lty = 3,
  col = "firebrick",
  lwd = 2
)

legend(
  "topright",
  legend = c(
    "Nulla meredekség",
    "Közös GAMM, 0–5 °C"
  ),
  col = c("gray50", "firebrick"),
  lty = c(2, 3),
  bty = "n"
)

# 10. Archiválás

saveRDS(
  list(
    haztartasi_meredeksegek =
      haz_meredeksegek_695,
    
    fogyasztasi_csoportok =
      fogyasztasi_csoport_695,
    
    kozos_GAMM_meredekseg =
      gamm_meredekseg_695
  ),
  "IDEAL_GAMM_gaz_haztartasi_meredeksegek_695.rds"
)

cat("\nA 695. R-lépés befejeződött.\n")







# 696. R-lépés
# A gázfogyasztási elemzés eredménycsomagja

library(dplyr)

stopifnot(
  exists("gaz_693"),
  exists("gamm_gaz_ar1_693"),
  exists("ponttabla_693"),
  exists("eredmeny_694"),
  exists("haz_meredeksegek_695"),
  exists("gamm_meredekseg_695")
)

# 1. Eredménymappa

mappa_696 <- "IDEAL_GAMM_gaz_eredmenyek_696"

dir.create(
  mappa_696,
  showWarnings = FALSE
)

ment_696 <- function(adat, fajl) {
  write.csv2(
    adat,
    file.path(mappa_696, fajl),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# 2. A végleges AR(1)-modell
# kültéri hőmérsékleti görbéje

grid_696 <- seq(
  as.numeric(quantile(gaz_693$kulteri_C, 0.02)),
  as.numeric(quantile(gaz_693$kulteri_C, 0.98)),
  length.out = 101
)

uj_696 <- gaz_693[
  rep(1, length(grid_696)),
  ,
  drop = FALSE
]

uj_696$kulteri_C <- grid_696

pred_696 <- as.numeric(
  predict(
    gamm_gaz_ar1_693,
    newdata = uj_696,
    type = "terms",
    terms = "s(kulteri_C)"
  )[, 1]
)

ref_696 <- gaz_693[1, , drop = FALSE]
ref_696$kulteri_C <- 5

pred_ref_696 <- as.numeric(
  predict(
    gamm_gaz_ar1_693,
    newdata = ref_696,
    type = "terms",
    terms = "s(kulteri_C)"
  )[, 1]
)

gorbe_696 <- data.frame(
  kulteri_C = grid_696,
  fogyasztas_elteres_pct =
    100 * (exp(pred_696 - pred_ref_696) - 1)
)

# 3. Fő eredmények táblázata

osszefoglalo_696 <- data.frame(
  mutato = c(
    "Haztartasok",
    "Haztartasnapok",
    "Magyarazott deviancia (%)",
    "Korrigalt R2",
    "Rezidualis lag1",
    "Negativ haztartasi meredeksegek",
    "Negativ meredeksegek aranya (%)",
    "Haztartasi meredeksegek medianja",
    "Kozos GAMM kozelito meredeksege",
    "Hetvegi fogyasztastobblet (%)"
  ),
  
  ertek = c(
    n_distinct(gaz_693$homeid),
    nrow(gaz_693),
    100 * summary(gamm_gaz_ar1_693)$dev.expl,
    summary(gamm_gaz_ar1_693)$r.sq,
    lag1_693,
    sum(haz_meredeksegek_695$kulteri_meredekseg < 0),
    100 * mean(
      haz_meredeksegek_695$kulteri_meredekseg < 0
    ),
    median(
      haz_meredeksegek_695$kulteri_meredekseg
    ),
    gamm_meredekseg_695,
    100 * (
      exp(
        coef(gamm_gaz_ar1_693)["hetvegehetvege"]
      ) - 1
    )
  )
)

# 4. Táblázatok mentése

ment_696(
  osszefoglalo_696,
  "01_gaz_fomutatoi.csv"
)

ment_696(
  ponttabla_693,
  "02_homersekleti_pontbecslesek.csv"
)

ment_696(
  eredmeny_694,
  "03_adatminosegi_erzekenyseg.csv"
)

ment_696(
  haz_meredeksegek_695,
  "04_haztartasi_meredeksegek.csv"
)

ment_696(
  gorbe_696,
  "05_kulteri_homersekleti_gorbe.csv"
)

# 5. Első ábra:
# Kültéri hőmérséklet és gázfogyasztás

png(
  file.path(
    mappa_696,
    "01_gazfogyasztas_kulteri_homerseklet.png"
  ),
  width = 1700,
  height = 1000,
  res = 180
)

par(mar = c(5, 5.2, 4, 2))

plot(
  gorbe_696$kulteri_C,
  gorbe_696$fogyasztas_elteres_pct,
  
  type = "l",
  lwd = 3,
  col = "steelblue",
  
  xlab = "Napi átlagos kültéri hőmérséklet (°C)",
  ylab = "Becsült fogyasztási eltérés 5 °C-hoz képest (%)",
  
  main = "Napi gázfogyasztás és kültéri hőmérséklet"
)

abline(h = 0, lty = 2, col = "gray50")
abline(v = 5, lty = 3, col = "gray50")

pontok_696 <- ponttabla_693 |>
  filter(kulteri_C %in% c(0, 5, 10))

points(
  pontok_696$kulteri_C,
  pontok_696$AR1_pct,
  pch = 19,
  cex = 1.3,
  col = "steelblue"
)

dev.off()

# 6. Második ábra:
# Háztartásonkénti meredekségek

sorrend_696 <- haz_meredeksegek_695 |>
  arrange(kulteri_meredekseg) |>
  mutate(sorszam = row_number())

png(
  file.path(
    mappa_696,
    "02_haztartasi_gazmeredeksegek.png"
  ),
  width = 1700,
  height = 1000,
  res = 180
)

par(mar = c(5, 5.2, 4, 2))

plot(
  sorrend_696$sorszam,
  sorrend_696$kulteri_meredekseg,
  
  pch = 19,
  cex = 1.1,
  col = "steelblue",
  
  xlab = "Háztartások a meredekség szerint rendezve",
  ylab = "Logaritmikus fogyasztás / 1 °C",
  
  main = "A gázfogyasztás időjárási érzékenysége"
)

abline(h = 0, lty = 2, col = "gray50")

abline(
  h = gamm_meredekseg_695,
  col = "firebrick",
  lwd = 2,
  lty = 3
)

legend(
  "topleft",
  legend = c(
    "Nulla meredekség",
    "Közös GAMM közelítő meredeksége"
  ),
  col = c("gray50", "firebrick"),
  lty = c(2, 3),
  bty = "n"
)

dev.off()

# 7. Teljes eredménycsomag archiválása

saveRDS(
  list(
    modell = gamm_gaz_ar1_693,
    fomutatok = osszefoglalo_696,
    homersekleti_gorbe = gorbe_696,
    homersekleti_pontok = ponttabla_693,
    erzekenyseg = eredmeny_694,
    haztartasi_meredeksegek =
      haz_meredeksegek_695
  ),
  file.path(
    mappa_696,
    "gazfogyasztasi_eredmenyek_696.rds"
  )
)

# 8. Ellenőrzés

cat("\n--- GÁZFOGYASZTÁSI EREDMÉNYEK ---\n")

print(osszefoglalo_696, row.names = FALSE)

cat("\n--- ELKÉSZÜLT FÁJLOK ---\n")

print(
  list.files(
    mappa_696,
    full.names = TRUE
  )
)

cat("\nA 696. R-lépés befejeződött.\n")






# 697. R-lépés
# Alacsony beltéri hőmérséklet,
# anyagi helyzet, épületjellemzők és gázfogyasztás

library(dplyr)

stopifnot(
  exists("gamm_679"),
  exists("gamm_672"),
  exists("jellemzok_684"),
  exists("adat_691")
)

# 1. Hőmérsékleti kitettség háztartásonként
# 215 háztartásos minta

hideg_697 <- gamm_679 |>
  mutate(
    homeid = as.character(homeid)
  ) |>
  group_by(homeid) |>
  summarise(
    meresi_orak = n(),
    meresi_napok = n_distinct(datum_678),
    
    atlag_belteri_C = mean(temperature_C),
    
    hideg_orak_18 = sum(temperature_C < 18),
    
    hideg_arany_pct =
      100 * mean(temperature_C < 18),
    
    .groups = "drop"
  )

cat("\n--- 18 °C ALATTI KITETTSÉG: 215 HÁZTARTÁS ---\n")

print(summary(hideg_697$hideg_arany_pct))

cat(
  "Háztartások:",
  nrow(hideg_697), "\n"
)

# 2. Társadalmi-lakhatási változók
# Egy háztartás csak egyszer szerepelhet.

jellemzok_697 <- jellemzok_684 |>
  mutate(homeid = as.character(homeid))

stopifnot(
  !anyDuplicated(jellemzok_697$homeid)
)

haz_697 <- hideg_697 |>
  inner_join(
    jellemzok_697,
    by = "homeid"
  )

stopifnot(
  nrow(haz_697) == 148
)

cat("\n--- TÁRSADALMI-LAKHATÁSI MINTA ---\n")

cat("Háztartások:", nrow(haz_697), "\n")

print(summary(haz_697$hideg_arany_pct))

# 3. Építési korszak szerinti összehasonlítás

epites_697 <- haz_697 |>
  group_by(epites_kat) |>
  summarise(
    haztartasok = n(),
    
    median_hideg_pct =
      median(hideg_arany_pct),
    
    atlag_hideg_pct =
      mean(hideg_arany_pct),
    
    median_belteri_C =
      median(atlag_belteri_C),
    
    median_anyagi_index =
      median(anyagi_index),
    
    median_energia_index =
      median(energia_index),
    
    .groups = "drop"
  )

cat("\n--- ÉPÍTÉSI KORSZAKOK ---\n")

print(epites_697)

# 4. Épülettípus szerinti összehasonlítás

epulettipus_697 <- haz_697 |>
  group_by(epulettipus) |>
  summarise(
    haztartasok = n(),
    
    median_hideg_pct =
      median(hideg_arany_pct),
    
    median_belteri_C =
      median(atlag_belteri_C),
    
    median_anyagi_index =
      median(anyagi_index),
    
    median_energia_index =
      median(energia_index),
    
    .groups = "drop"
  )

cat("\n--- ÉPÜLETTÍPUSOK ---\n")

print(epulettipus_697)

cat("\n--- ÉPÍTÉSI KORSZAK ÉS ÉPÜLETTÍPUS ---\n")

print(table(
  haz_697$epites_kat,
  haz_697$epulettipus
))

# 5. A hideg kitettség és az indexek kapcsolata

cat("\n--- ANYAGI INDEX ÉS HIDEG KITETTSÉG ---\n")

kor_anyagi_697 <- cor.test(
  haz_697$anyagi_index,
  haz_697$hideg_arany_pct,
  method = "spearman",
  exact = FALSE
)

print(kor_anyagi_697)

cat("\n--- ENERGIAINDEX ÉS HIDEG KITETTSÉG ---\n")

kor_energia_697 <- cor.test(
  haz_697$energia_index,
  haz_697$hideg_arany_pct,
  method = "spearman",
  exact = FALSE
)

print(kor_energia_697)

# 6. Az építési korszak és az anyagi index

cat("\n--- ÉPÍTÉSI KORSZAK ÉS ANYAGI INDEX ---\n")

print(
  kruskal.test(
    anyagi_index ~ epites_kat,
    data = haz_697
  )
)

# 7. Gázfogyasztás háztartásszinten
# A korábban elkészült, 48 háztartásos minta

gaz_haz_697 <- adat_691 |>
  mutate(
    homeid = as.character(homeid)
  ) |>
  group_by(homeid) |>
  summarise(
    gaz_napok = n(),
    
    atlag_gaz_kWh =
      mean(becsult_kWh),
    
    median_gaz_kWh =
      median(becsult_kWh),
    
    atlag_kulteri_C =
      mean(kulteri_C),
    
    .groups = "drop"
  ) |>
  inner_join(
    haz_697,
    by = "homeid"
  )

cat("\n--- GÁZ ÉS TÁRSADALMI ADATOK KÖZÖS MINTÁJA ---\n")

cat(
  "Összekapcsolható háztartások:",
  nrow(gaz_haz_697), "\n"
)

# 8. Gázfogyasztás és anyagi helyzet

if (nrow(gaz_haz_697) >= 20) {
  
  cat("\n--- GÁZFOGYASZTÁS ÉS ANYAGI INDEX ---\n")
  
  print(
    cor.test(
      gaz_haz_697$atlag_gaz_kWh,
      gaz_haz_697$anyagi_index,
      method = "spearman",
      exact = FALSE
    )
  )
  
  cat("\n--- GÁZFOGYASZTÁS ÉS HIDEG KITETTSÉG ---\n")
  
  print(
    cor.test(
      gaz_haz_697$atlag_gaz_kWh,
      gaz_haz_697$hideg_arany_pct,
      method = "spearman",
      exact = FALSE
    )
  )
  
}

# 9. Gázfogyasztás építési korszakonként

gaz_epites_697 <- gaz_haz_697 |>
  group_by(epites_kat) |>
  summarise(
    haztartasok = n(),
    
    median_gaz_kWh =
      median(atlag_gaz_kWh),
    
    median_hideg_pct =
      median(hideg_arany_pct),
    
    median_anyagi_index =
      median(anyagi_index),
    
    .groups = "drop"
  )

cat("\n--- ÉPÍTÉSI KORSZAK ÉS GÁZFOGYASZTÁS ---\n")

print(gaz_epites_697)

# 10. Közvetlen anyagi kérdések keresése
# a már létrehozott modelladatban

cat("\n--- KÖZVETLEN PÉNZÜGYI SURVEY-VÁLTOZÓK ---\n")

print(
  grep(
    "income|financ|depriv|afford",
    names(gamm_672),
    value = TRUE,
    ignore.case = TRUE
  )
)

# 11. Archiválás

saveRDS(
  list(
    hideg_215 = hideg_697,
    haztartasi_adat_148 = haz_697,
    epitesi_korszak = epites_697,
    epulettipus = epulettipus_697,
    anyagi_hideg_korrelacio = kor_anyagi_697,
    energia_hideg_korrelacio = kor_energia_697,
    gaz_tarsadalmi_adat = gaz_haz_697,
    gaz_epitesi_korszak = gaz_epites_697
  ),
  "IDEAL_hideg_kitettseg_anyagi_helyzet_697.rds"
)

cat("\nA 697. R-lépés befejeződött.\n")




# 698. R-lépés
# Építési korszak, anyagi helyzet és
# 18 °C alatti hőmérsékleti kitettség

library(dplyr)

stopifnot(
  exists("haz_697"),
  exists("gamm_679")
)

# 1. Háztartásonkénti kültéri hőmérséklet
# és a téli hónapok mérési részaránya

idojaras_698 <- gamm_679 |>
  mutate(
    homeid = as.character(homeid),
    honap = as.integer(format(datum_678, "%m"))
  ) |>
  group_by(homeid) |>
  summarise(
    atlag_kulteri_C = mean(outdoor_temp_C),
    
    dec_feb_arany_pct = 100 * mean(
      honap %in% c(12, 1, 2)
    ),
    
    .groups = "drop"
  )

adat_698 <- haz_697 |>
  left_join(
    idojaras_698,
    by = "homeid"
  ) |>
  mutate(
    epites_kat = relevel(
      factor(epites_kat),
      ref = "1919_elott"
    ),
    epulettipus = relevel(
      factor(epulettipus),
      ref = "flat"
    )
  )

stopifnot(
  nrow(adat_698) == 148,
  !anyDuplicated(adat_698$homeid),
  all(is.finite(adat_698$atlag_kulteri_C)),
  all(is.finite(adat_698$dec_feb_arany_pct))
)

# 2. HC3-robusztus regressziós függvény

hc3_698 <- function(modell) {
  
  X <- model.matrix(modell)
  e <- residuals(modell)
  h <- hatvalues(modell)
  
  stopifnot(
    qr(X)$rank == ncol(X),
    all(h < 1)
  )
  
  B <- solve(crossprod(X))
  w <- (e / (1 - h))^2
  
  V <- B %*%
    crossprod(X, X * as.numeric(w)) %*%
    B
  
  beta <- coef(modell)
  se <- sqrt(diag(V))
  df <- df.residual(modell)
  krit <- qt(0.975, df)
  
  tabla <- data.frame(
    valtozo = names(beta),
    becsles = unname(beta),
    HC3_SE = unname(se),
    p_ertek = unname(
      2 * pt(
        abs(beta / se),
        df = df,
        lower.tail = FALSE
      )
    ),
    CI_also = unname(beta - krit * se),
    CI_felso = unname(beta + krit * se)
  )
  
  list(
    tabla = tabla,
    kovariancia = V
  )
}

# 3. Modell A
# Összefügg-e az építési korszak
# az anyagi indexszel?

modell_anyagi_698 <- lm(
  anyagi_index ~
    epites_kat +
    epulettipus +
    letszam,
  data = adat_698
)

eredmeny_anyagi_698 <- hc3_698(
  modell_anyagi_698
)

cat("\n--- A: ÉPÜLETKOR ÉS ANYAGI INDEX ---\n")

print(
  eredmeny_anyagi_698$tabla,
  row.names = FALSE,
  digits = 5
)

cat(
  "R2:",
  round(
    summary(modell_anyagi_698)$r.squared,
    4
  ),
  "\n"
)

# 4. Modell B
# Összefügg-e a hideg kitettség
# az épületjellemzőkkel és az anyagi indexszel?

modell_hideg_698 <- lm(
  hideg_arany_pct ~
    epites_kat +
    epulettipus +
    anyagi_index +
    letszam +
    atlag_kulteri_C +
    dec_feb_arany_pct,
  data = adat_698
)

eredmeny_hideg_698 <- hc3_698(
  modell_hideg_698
)

cat("\n--- B: 18 °C ALATTI KITETTSÉG ---\n")

print(
  eredmeny_hideg_698$tabla,
  row.names = FALSE,
  digits = 5
)

cat(
  "R2:",
  round(
    summary(modell_hideg_698)$r.squared,
    4
  ),
  "\n"
)

# 5. Építési korszak együttes ellenőrzése
# HC3-robusztus Wald-féle F-próbával

wald_epites_698 <- function(modell, eredmeny) {
  
  beta <- coef(modell)
  
  idx <- grep(
    "^epites_kat",
    names(beta)
  )
  
  b <- beta[idx]
  
  V <- eredmeny$kovariancia[
    idx, idx,
    drop = FALSE
  ]
  
  q <- length(idx)
  
  F_ertek <- as.numeric(
    crossprod(b, solve(V, b))
  ) / q
  
  p_ertek <- pf(
    F_ertek,
    df1 = q,
    df2 = df.residual(modell),
    lower.tail = FALSE
  )
  
  data.frame(
    F_ertek = F_ertek,
    df1 = q,
    df2 = df.residual(modell),
    p_ertek = p_ertek
  )
}

cat("\n--- ÉPÍTÉSI KORSZAK: EGYÜTTES TESZTEK ---\n")

cat("\nA modell: anyagi index\n")

wald_anyagi_698 <- wald_epites_698(
  modell_anyagi_698,
  eredmeny_anyagi_698
)

print(wald_anyagi_698)

cat("\nB modell: hideg kitettség\n")

wald_hideg_698 <- wald_epites_698(
  modell_hideg_698,
  eredmeny_hideg_698
)

print(wald_hideg_698)

# 6. Az anyagi index skálájának bemutatása

cat("\n--- ANYAGI INDEX ELOSZLÁSA ---\n")

print(summary(adat_698$anyagi_index))

cat(
  "0 értékű háztartások:",
  sum(adat_698$anyagi_index == 0),
  "\n"
)

# 7. Archiválás

saveRDS(
  list(
    adat = adat_698,
    modell_anyagi = modell_anyagi_698,
    eredmeny_anyagi = eredmeny_anyagi_698,
    modell_hideg = modell_hideg_698,
    eredmeny_hideg = eredmeny_hideg_698,
    wald_anyagi = wald_anyagi_698,
    wald_hideg = wald_hideg_698
  ),
  "IDEAL_epuletkor_anyagi_hideg_698.rds"
)

cat("\nA 698. R-lépés befejeződött.\n")





# 699. R-lépés
# Hideg kitettség: 16, 18 és 20 °C
# Építési korszak és anyagi index érzékenysége

library(dplyr)

stopifnot(
  exists("gamm_679"),
  exists("adat_698"),
  exists("hc3_698"),
  exists("wald_epites_698")
)

# 1. Háztartásszintű kitettségi mutatók

kitetts_699 <- gamm_679 |>
  mutate(homeid = as.character(homeid)) |>
  group_by(homeid) |>
  summarise(
    hideg_16_pct = 100 * mean(temperature_C < 16),
    hideg_18_pct = 100 * mean(temperature_C < 18),
    hideg_20_pct = 100 * mean(temperature_C < 20),
    .groups = "drop"
  )

adat_699 <- adat_698 |>
  left_join(kitetts_699, by = "homeid")

stopifnot(
  nrow(adat_699) == 148,
  !anyDuplicated(adat_699$homeid),
  max(abs(
    adat_699$hideg_18_pct -
      adat_699$hideg_arany_pct
  )) < 1e-8
)

# 2. Azonos modell mindhárom küszöbre

kuszobok_699 <- c(16, 18, 20)

eredmenyek_699 <- bind_rows(
  lapply(kuszobok_699, function(k) {
    
    fuggo <- paste0("hideg_", k, "_pct")
    
    formula_699 <- reformulate(
      c(
        "epites_kat",
        "epulettipus",
        "anyagi_index",
        "letszam",
        "atlag_kulteri_C",
        "dec_feb_arany_pct"
      ),
      response = fuggo
    )
    
    m <- lm(formula_699, data = adat_699)
    
    e <- hc3_698(m)
    w <- wald_epites_698(m, e)
    
    epites <- e$tabla |>
      filter(valtozo == "epites_kat1981_utan")
    
    anyagi <- e$tabla |>
      filter(valtozo == "anyagi_index")
    
    data.frame(
      kuszob_C = k,
      
      epites_becsles_pp = epites$becsles,
      epites_CI_also = epites$CI_also,
      epites_CI_felso = epites$CI_felso,
      epites_p = epites$p_ertek,
      
      epites_egyuttes_p = w$p_ertek,
      
      anyagi_becsles = anyagi$becsles,
      anyagi_p = anyagi$p_ertek,
      
      R2 = summary(m)$r.squared
    )
  })
)

cat("\n--- KÜSZÖBÉRZÉKENYSÉG ---\n")

print(
  eredmenyek_699,
  row.names = FALSE,
  digits = 5
)

# 3. Leíró különbségek építési korszak szerint

leiro_699 <- adat_699 |>
  group_by(epites_kat) |>
  summarise(
    haztartasok = n(),
    median_16_pct = median(hideg_16_pct),
    median_18_pct = median(hideg_18_pct),
    median_20_pct = median(hideg_20_pct),
    .groups = "drop"
  )

cat("\n--- KITETTSÉG ÉPÍTÉSI KORSZAKONKÉNT ---\n")

print(leiro_699, n = Inf)

# 4. Az index eredetének ellenőrzése
# A korábbi indexképző objektum, ha még megvan

cat("\n--- INDEXKÉPZÉSHEZ KAPCSOLÓDÓ OBJEKTUMOK ---\n")

print(
  ls(
    pattern = "indexek_612|anyagi|income|financ|depriv",
    ignore.case = TRUE
  )
)

if (exists("indexek_612")) {
  cat("\nAz indexek_612 változói:\n")
  print(names(indexek_612))
}

# 5. Mentés

saveRDS(
  list(
    adatok = adat_699,
    kuszoberzekenyseg = eredmenyek_699,
    leiro = leiro_699
  ),
  "IDEAL_hideg_kuszoberzekenyseg_699.rds"
)

cat("\nA 699. R-lépés befejeződött.\n")





# 699. R-lépés javítása
# Objektumkeresés és eredmények archiválása

stopifnot(
  exists("adat_699"),
  exists("eredmenyek_699"),
  exists("leiro_699")
)

# 1. Indexképzéshez kapcsolódó objektumok keresése

cat("\n--- INDEXKÉPZÉSHEZ KAPCSOLÓDÓ OBJEKTUMOK ---\n")

index_objektumok_699 <- grep(
  "indexek_612|anyagi|income|financ|depriv",
  ls(all.names = TRUE),
  ignore.case = TRUE,
  value = TRUE
)

print(index_objektumok_699)

# 2. Az eredeti indexképző adatbázis ellenőrzése

if (exists("indexek_612")) {
  
  cat("\n--- INDEXEK_612 VÁLTOZÓI ---\n")
  
  print(names(indexek_612))
  
} else {
  
  cat("\nAz indexek_612 objektum nem található.\n")
}

# 3. Eredmények mentése

saveRDS(
  list(
    adatok = adat_699,
    kuszoberzekenyseg = eredmenyek_699,
    leiro = leiro_699
  ),
  "IDEAL_hideg_kuszoberzekenyseg_699.rds"
)

# 4. Mentés ellenőrzése

cat("\n--- MENTÉS ELLENŐRZÉSE ---\n")

print(
  file.exists(
    "IDEAL_hideg_kuszoberzekenyseg_699.rds"
  )
)

cat("\nA 699. R-lépés befejeződött.\n")





# 700. R-lépés
# Anyagi index összetevői és hideg kitettség

library(dplyr)

stopifnot(
  exists("indexek_612"),
  exists("adat_699")
)

# 1. Az index összetevőinek összekapcsolása
# a 148 háztartásos mintával

osszetevok_700 <- indexek_612 |>
  mutate(homeid = as.character(homeid)) |>
  select(
    homeid,
    jovedelem_sav_pont,
    penzugy_pont,
    anyagi_alternativ
  )

stopifnot(
  !anyDuplicated(osszetevok_700$homeid)
)

adat_700 <- adat_699 |>
  mutate(homeid = as.character(homeid)) |>
  left_join(
    osszetevok_700,
    by = "homeid"
  )

cat("\n--- MINTA ---\n")

print(nrow(adat_700))

# 2. Az indexek és összetevők eloszlása

valtozok_700 <- c(
  "anyagi_index",
  "jovedelem_sav_pont",
  "penzugy_pont",
  "anyagi_alternativ"
)

cat("\n--- ÖSSZETEVŐK ELOSZLÁSA ---\n")

for (v in valtozok_700) {
  
  cat("\n", v, "\n")
  
  print(summary(adat_700[[v]]))
  
  cat(
    "Érvényes értékek:",
    sum(!is.na(adat_700[[v]])),
    "\n"
  )
  
  print(
    sort(table(
      adat_700[[v]],
      useNA = "ifany"
    ))
  )
}

# 3. Kapcsolat a 18 °C alatti kitettséggel

cat("\n--- KORRELÁCIÓK: HIDEG KITETTSÉG ---\n")

for (v in valtozok_700) {
  
  x <- adat_700[[v]]
  y <- adat_700$hideg_18_pct
  
  ervenyes <- is.finite(x) & is.finite(y)
  
  cat("\nVáltozó:", v, "\n")
  cat("Háztartások:", sum(ervenyes), "\n")
  
  if (
    sum(ervenyes) >= 10 &&
    length(unique(x[ervenyes])) > 1
  ) {
    
    print(
      cor.test(
        x[ervenyes],
        y[ervenyes],
        method = "spearman",
        exact = FALSE
      )
    )
  }
}

# 4. Építési korszakonkénti összefoglalás

cat("\n--- ÉPÍTÉSI KORSZAKOK ---\n")

epites_700 <- adat_700 |>
  group_by(epites_kat) |>
  summarise(
    haztartasok = n(),
    
    jovedelem_ervenyes =
      sum(!is.na(jovedelem_sav_pont)),
    
    jovedelem_median =
      median(jovedelem_sav_pont, na.rm = TRUE),
    
    penzugy_ervenyes =
      sum(!is.na(penzugy_pont)),
    
    penzugy_median =
      median(penzugy_pont, na.rm = TRUE),
    
    anyagi_median =
      median(anyagi_index, na.rm = TRUE),
    
    hideg_18_median =
      median(hideg_18_pct, na.rm = TRUE),
    
    .groups = "drop"
  )

print(epites_700, n = Inf, width = Inf)

# 5. A korábbi indexképzés objektumainak
# szerkezete és néhány első sora

cat("\n--- KORÁBBI INDEXKÉPZŐ OBJEKTUMOK ---\n")

for (nev in c(
  "anyagi_kerdes_590",
  "anyagi_607",
  "anyagi_index_609"
)) {
  
  if (exists(nev)) {
    
    obj <- get(nev)
    
    cat("\nObjektum:", nev, "\n")
    cat("Osztály:", class(obj), "\n")
    
    if (is.data.frame(obj)) {
      
      cat("Változók:\n")
      print(names(obj))
      
      cat("Első 3 sor:\n")
      print(head(obj, 3))
      
    } else {
      
      str(obj, max.level = 1)
    }
  }
}

# 6. Mentés

saveRDS(
  list(
    adat = adat_700,
    epites = epites_700
  ),
  "IDEAL_anyagi_osszetevok_700.rds"
)

cat("\nA 700. R-lépés befejeződött.\n")




# 701. R-lépés
# Az anyagi index pontozásának ellenőrzése

library(dplyr)

stopifnot(
  exists("adat_700"),
  exists("anyagi_607"),
  exists("anyagi_index_609")
)

# 1. Eredeti kérdőíves és indexképző adatok

eredeti_701 <- anyagi_607 |>
  transmute(
    homeid = as.character(homeid),
    income_band,
    equivalised_income,
    penzugyi_fok,
    penzugyi_valaszado
  )

pontozas_701 <- anyagi_index_609 |>
  transmute(
    homeid = as.character(homeid),
    jovedelem_sorrend,
    penzugyi_sorrend,
    jovedelem_pont_609 = jovedelem_pont,
    penzugy_pont_609 = penzugy_pont,
    anyagi_index_609 = anyagi_index
  )

stopifnot(
  !anyDuplicated(eredeti_701$homeid),
  !anyDuplicated(pontozas_701$homeid)
)

adat_701 <- adat_700 |>
  mutate(homeid = as.character(homeid)) |>
  left_join(eredeti_701, by = "homeid") |>
  left_join(pontozas_701, by = "homeid")

stopifnot(
  nrow(adat_701) == 148,
  !anyDuplicated(adat_701$homeid)
)

# 2. Jövedelmi helyzet és pontszám

cat("\n--- EKVIVALIZÁLT JÖVEDELMI KATEGÓRIÁK ---\n")

print(
  adat_701 |>
    group_by(equivalised_income) |>
    summarise(
      haztartasok = n(),
      jovedelem_pont_median =
        median(jovedelem_sav_pont),
      jovedelem_pont_min =
        min(jovedelem_sav_pont),
      jovedelem_pont_max =
        max(jovedelem_sav_pont),
      anyagi_index_median =
        median(anyagi_index),
      .groups = "drop"
    ),
  n = Inf
)

# 3. Eredeti jövedelmi sávok

cat("\n--- JÖVEDELMI SÁVOK ÉS PONTSZÁMOK ---\n")

print(
  adat_701 |>
    group_by(income_band) |>
    summarise(
      haztartasok = n(),
      pont_median =
        median(jovedelem_sav_pont),
      pont_min = min(jovedelem_sav_pont),
      pont_max = max(jovedelem_sav_pont),
      .groups = "drop"
    ) |>
    arrange(pont_median),
  n = Inf
)

# 4. Pénzügyi válaszok és pontszámok

cat("\n--- PÉNZÜGYI FOKOZAT ÉS PONTSZÁM ---\n")

print(
  adat_701 |>
    group_by(
      penzugyi_fok,
      penzugyi_sorrend,
      penzugy_pont
    ) |>
    summarise(
      haztartasok = n(),
      .groups = "drop"
    ) |>
    arrange(penzugyi_fok, penzugyi_sorrend),
  n = Inf
)

# 5. Korábbi és jelenlegi indexek egyezése

cat("\n--- INDEXEK EGYEZÉSÉNEK ELLENŐRZÉSE ---\n")

print(
  summary(
    adat_701$anyagi_index -
      adat_701$anyagi_index_609
  )
)

# 6. Az összetett index és a két összetevő
# közötti matematikai kapcsolat

index_forma_701 <- lm(
  anyagi_index ~
    jovedelem_sav_pont +
    penzugy_pont,
  data = adat_701
)

cat("\n--- AZ INDEX ÖSSZETÉTELÉNEK ELLENŐRZÉSE ---\n")

print(coef(index_forma_701))

cat(
  "R2:",
  summary(index_forma_701)$r.squared,
  "\n"
)

cat(
  "Legnagyobb abszolút maradék:",
  max(abs(residuals(index_forma_701))),
  "\n"
)

# 7. Mentés

saveRDS(
  adat_701,
  "IDEAL_anyagi_index_pontozas_701.rds"
)

cat("\nA 701. R-lépés befejeződött.\n")



# 702. R-lépés
# Az anyagi index eredetének és
# két változatának összehasonlítása

library(dplyr)

stopifnot(
  exists("adat_701"),
  exists("indexek_612"),
  exists("anyagi_index_609")
)

# 1. A 612. lépés indexei

index_612_702 <- indexek_612 |>
  transmute(
    homeid = as.character(homeid),
    index_612 = anyagi_index,
    jovedelem_612 = jovedelem_sav_pont,
    penzugy_612 = penzugy_pont
  )

# 2. A 609. lépés indexei

index_609_702 <- anyagi_index_609 |>
  transmute(
    homeid = as.character(homeid),
    index_609 = anyagi_index,
    jovedelem_609 = jovedelem_pont,
    penzugy_609 = penzugy_pont
  )

# 3. Az összekapcsolt adatbázis

audit_702 <- adat_701 |>
  select(
    homeid,
    anyagi_index,
    jovedelem_sav_pont,
    penzugy_pont,
    hideg_18_pct,
    epites_kat
  ) |>
  left_join(index_612_702, by = "homeid") |>
  left_join(index_609_702, by = "homeid")

stopifnot(
  nrow(audit_702) == 148,
  !anyDuplicated(audit_702$homeid)
)

# 4. A jelenlegi index eredete

cat("\n--- JELENLEGI INDEX ÉS 612. LÉPÉS ---\n")

print(summary(
  audit_702$anyagi_index -
    audit_702$index_612
))

cat("\n--- JELENLEGI INDEX ÉS 609. LÉPÉS ---\n")

print(summary(
  audit_702$anyagi_index -
    audit_702$index_609
))

# 5. A jövedelmi és pénzügyi összetevők eltérései

cat("\n--- JÖVEDELMI PONTOK ELTÉRÉSE ---\n")

print(summary(
  audit_702$jovedelem_612 -
    audit_702$jovedelem_609
))

cat("\n--- PÉNZÜGYI PONTOK ELTÉRÉSE ---\n")

print(summary(
  audit_702$penzugy_612 -
    audit_702$penzugy_609
))

# 6. A két index mennyire azonos sorrendbe
# rendezi a háztartásokat?

cat("\n--- INDEXVÁLTOZATOK KORRELÁCIÓJA ---\n")

print(
  cor.test(
    audit_702$index_612,
    audit_702$index_609,
    method = "spearman",
    exact = FALSE,
    use = "complete.obs"
  )
)

# 7. A két index változatának kapcsolata
# a 18 °C alatti kitettséggel

cat("\n--- 612-ES INDEX ÉS HIDEG KITETTSÉG ---\n")

print(
  cor.test(
    audit_702$index_612,
    audit_702$hideg_18_pct,
    method = "spearman",
    exact = FALSE
  )
)

cat("\n--- 609-ES INDEX ÉS HIDEG KITETTSÉG ---\n")

ervenyes_702 <- complete.cases(
  audit_702$index_609,
  audit_702$hideg_18_pct
)

print(
  cor.test(
    audit_702$index_609[ervenyes_702],
    audit_702$hideg_18_pct[ervenyes_702],
    method = "spearman",
    exact = FALSE
  )
)

# 8. A két index legnagyobb eltérései

cat("\n--- LEGNAGYOBB ELTÉRÉSEK ---\n")

print(
  audit_702 |>
    mutate(
      elteres = index_612 - index_609
    ) |>
    arrange(desc(abs(elteres))) |>
    select(
      homeid,
      index_612,
      index_609,
      jovedelem_612,
      jovedelem_609,
      penzugy_612,
      penzugy_609,
      elteres
    ) |>
    head(10),
  width = Inf
)

# 9. Archiválás

saveRDS(
  audit_702,
  "IDEAL_anyagi_index_audit_702.rds"
)

cat("\nA 702. R-lépés befejeződött.\n")




# 703. R-lépés
# Anyagi helyzet és hideg kitettség:
# három mérési megközelítés összehasonlítása

library(dplyr)

stopifnot(
  exists("adat_701"),
  exists("hc3_698"),
  exists("wald_epites_698")
)

# 1. Elemzési adatbázis

adat_703 <- adat_701 |>
  mutate(
    jovedelem_median_alatt = as.integer(
      equivalised_income == "below_median"
    ),
    penzugyi_nehezseg = as.integer(
      penzugyi_fok >= 1
    )
  )

stopifnot(
  nrow(adat_703) == 148,
  !anyDuplicated(adat_703$homeid),
  all(complete.cases(
    adat_703[, c(
      "hideg_18_pct",
      "anyagi_index",
      "anyagi_index_609",
      "jovedelem_median_alatt",
      "penzugyi_nehezseg",
      "epites_kat",
      "epulettipus",
      "letszam",
      "atlag_kulteri_C",
      "dec_feb_arany_pct"
    )]
  ))
)

cat("\n--- JÖVEDELMI HELYZET ---\n")

print(table(adat_703$equivalised_income))

cat("\n--- PÉNZÜGYI NEHÉZSÉG ---\n")

print(table(adat_703$penzugyi_nehezseg))

# 2. Modell A: végleges anyagi index (612)

modell_A_703 <- lm(
  hideg_18_pct ~
    epites_kat +
    epulettipus +
    anyagi_index +
    letszam +
    atlag_kulteri_C +
    dec_feb_arany_pct,
  data = adat_703
)

# 3. Modell B: ekvivalizált jövedelemre
# épülő korábbi index (609)

modell_B_703 <- lm(
  hideg_18_pct ~
    epites_kat +
    epulettipus +
    anyagi_index_609 +
    letszam +
    atlag_kulteri_C +
    dec_feb_arany_pct,
  data = adat_703
)

# 4. Modell C: külön jövedelmi és
# szubjektív pénzügyi mutatók

modell_C_703 <- lm(
  hideg_18_pct ~
    epites_kat +
    epulettipus +
    jovedelem_median_alatt +
    penzugyi_nehezseg +
    letszam +
    atlag_kulteri_C +
    dec_feb_arany_pct,
  data = adat_703
)

# 5. HC3-robusztus eredmények

modellek_703 <- list(
  "A_612_index" = modell_A_703,
  "B_609_index" = modell_B_703,
  "C_kulon_mutatok" = modell_C_703
)

eredmenyek_703 <- lapply(
  modellek_703,
  hc3_698
)

cat("\n--- TELJES REGRESSZIÓS EREDMÉNYEK ---\n")

for (nev in names(modellek_703)) {
  
  cat("\nMODELL:", nev, "\n")
  
  print(
    eredmenyek_703[[nev]]$tabla,
    row.names = FALSE,
    digits = 5
  )
  
  cat(
    "R2:",
    round(
      summary(modellek_703[[nev]])$r.squared,
      4
    ),
    "\n"
  )
}

# 6. A legfontosabb építésikorszak-
# együttható összehasonlítása

osszehasonlitas_703 <- bind_rows(
  lapply(names(modellek_703), function(nev) {
    
    m <- modellek_703[[nev]]
    e <- eredmenyek_703[[nev]]
    
    epites <- e$tabla |>
      filter(valtozo == "epites_kat1981_utan")
    
    wald <- wald_epites_698(m, e)
    
    data.frame(
      modell = nev,
      epites_becsles_pp = epites$becsles,
      CI_also = epites$CI_also,
      CI_felso = epites$CI_felso,
      epites_p = epites$p_ertek,
      epites_egyuttes_p = wald$p_ertek,
      R2 = summary(m)$r.squared
    )
  })
)

cat("\n--- ÉPÍTÉSI KORSZAK: MODELLÖSSZEHASONLÍTÁS ---\n")

print(
  osszehasonlitas_703,
  row.names = FALSE,
  digits = 5
)

# 7. A jövedelmi helyzet és az építési
# korszak kapcsolatának leírása

cat("\n--- EKVIVALIZÁLT JÖVEDELEM ÉPÍTÉSI KORSZAKONKÉNT ---\n")

print(
  table(
    adat_703$epites_kat,
    adat_703$equivalised_income
  )
)

cat("\n--- MEDIÁN ALATTI JÖVEDELEM ARÁNYA (%) ---\n")

print(
  round(
    100 * prop.table(
      table(
        adat_703$epites_kat,
        adat_703$equivalised_income
      ),
      margin = 1
    ),
    1
  )
)

# 8. Eredmények mentése

saveRDS(
  list(
    adat = adat_703,
    modellek = modellek_703,
    HC3 = eredmenyek_703,
    osszehasonlitas = osszehasonlitas_703
  ),
  "IDEAL_anyagi_erzekenyseg_703.rds"
)

cat("\nA 703. R-lépés befejeződött.\n")



# 704. R-lépés
# Régi épületek, alacsony jövedelem
# és 18 °C alatti hőmérsékleti kitettség

library(dplyr)

stopifnot(
  exists("adat_703"),
  exists("hc3_698")
)

# 1. Elemzési adatbázis

adat_704 <- adat_703 |>
  mutate(
    regi_1919 = as.integer(
      epites_kat == "1919_elott"
    ),
    jovedelmi_csoport = if_else(
      jovedelem_median_alatt == 1,
      "Median_alatt",
      "Median_felett"
    )
  )

stopifnot(
  nrow(adat_704) == 148,
  !anyDuplicated(adat_704$homeid)
)

# 2. Épületkor és jövedelmi helyzet
# szerinti csoportlétszámok

cat("\n--- CSOPORTLÉTSZÁMOK ---\n")

print(
  table(
    adat_704$regi_1919,
    adat_704$jovedelmi_csoport
  )
)

# 3. A hideg kitettség összehasonlítása

leiro_704 <- adat_704 |>
  group_by(
    regi_1919,
    jovedelmi_csoport
  ) |>
  summarise(
    haztartasok = n(),
    
    atlag_hideg_18_pct =
      mean(hideg_18_pct),
    
    median_hideg_18_pct =
      median(hideg_18_pct),
    
    median_hideg_16_pct =
      median(hideg_16_pct),
    
    legalabb_fele_hideg_pct =
      100 * mean(hideg_18_pct >= 50),
    
    .groups = "drop"
  )

cat("\n--- ÉPÜLETKOR ÉS JÖVEDELEM SZERINT ---\n")

print(leiro_704, n = Inf, width = Inf)

# 4. Interakciós regresszió:
# másképp kapcsolódik-e az alacsony
# jövedelem a hideg kitettséghez
# az 1919 előtti épületekben?

modell_704 <- lm(
  hideg_18_pct ~
    regi_1919 * jovedelem_median_alatt +
    epulettipus +
    penzugyi_nehezseg +
    letszam +
    atlag_kulteri_C +
    dec_feb_arany_pct,
  data = adat_704
)

eredmeny_704 <- hc3_698(modell_704)

cat("\n--- HC3-ROBUSZTUS INTERAKCIÓS MODELL ---\n")

print(
  eredmeny_704$tabla,
  row.names = FALSE,
  digits = 5
)

cat("\nModell R2:\n")

print(
  summary(modell_704)$r.squared
)

# 5. Az interakció külön kiemelése

cat("\n--- FŐ KUTATÁSI KÉRDÉS: INTERAKCIÓ ---\n")

print(
  eredmeny_704$tabla |>
    filter(
      grepl(":", valtozo)
    ),
  row.names = FALSE,
  digits = 5
)

# 6. Eredmények mentése

saveRDS(
  list(
    adat = adat_704,
    leiro = leiro_704,
    modell = modell_704,
    HC3 = eredmeny_704
  ),
  "IDEAL_regi_epulet_jovedelem_interakcio_704.rds"
)

cat("\nA 704. R-lépés befejeződött.\n")




# 705. R-lépés
# A 154 -> 148 -> 145 mintaszűkítés ellenőrzése

library(dplyr)

stopifnot(
  exists("winter_main_homes"),
  exists("gaz_tel_modellek_561"),
  exists("kozos_adat_570")
)

# Háztartásazonosítók kinyerése

azonosito_705 <- function(x) {
  if (is.data.frame(x)) {
    return(as.character(x$homeid))
  }
  as.character(x)
}

minta_154 <- unique(
  azonosito_705(winter_main_homes)
)

minta_148 <- unique(
  as.character(gaz_tel_modellek_561$homeid)
)

minta_145 <- unique(
  as.character(kozos_adat_570$homeid)
)

cat("\n--- MINTAMÉRETEK ---\n")

print(c(
  eredeti = length(minta_154),
  gazmodell = length(minta_148),
  klaszterezes = length(minta_145)
))

cat("\n--- 154 -> 148: KIESŐ HÁZTARTÁSOK ---\n")

print(setdiff(minta_154, minta_148))

cat("\n--- 148 -> 145: KIESŐ HÁZTARTÁSOK ---\n")

kiesok_705 <- setdiff(minta_148, minta_145)

print(kiesok_705)

# A kiesők gázmutatói

cat("\n--- A HÁROM HÁZTARTÁS GÁZMUTATÓI ---\n")

print(
  gaz_tel_modellek_561 |>
    filter(
      as.character(homeid) %in% kiesok_705
    ),
  row.names = FALSE
)

# Közös mintában szereplő gázváltozók

cat("\n--- A 145-ÖS MINTA GÁZMUTATÓI ---\n")

print(
  kozos_adat_570 |>
    select(
      homeid,
      gaz_5C_kWh,
      gaz_hofok_erzekenyseg,
      gaz_hetvegi_kulonbseg_arany,
      napok_tel
    ) |>
    summarise(
      haztartasok = n(),
      across(
        -homeid,
        ~ sum(is.na(.x)),
        .names = "hianyzo_{.col}"
      )
    )
)

cat("\nA 705. ellenőrzés befejeződött.\n")







# 706. R-lépés
# A gázmodellből kieső háztartások
# és a 30 napos feltétel ellenőrzése

library(dplyr)

stopifnot(
  exists("gaz_modell_adat_554"),
  exists("gaz_tel_modellek_561"),
  exists("kozos_adat_570"),
  exists("minta_154")
)

# 1. A 154 -> 148 átmenet kiesői

kiesok_706 <- setdiff(
  minta_154,
  as.character(gaz_tel_modellek_561$homeid)
)

# 2. Eredeti modelladatok ellenőrzése

adat_706 <- gaz_modell_adat_554 |>
  mutate(
    homeid = as.character(homeid),
    ervenyes = (
      !is.na(hosszu_rekordok) &
        hosszu_rekordok == 0 &
        is.finite(napi_kWh) &
        napi_kWh >= 0 &
        is.finite(outdoor_temp_C)
    )
  ) |>
  filter(homeid %in% kiesok_706)

diagnosztika_706 <- adat_706 |>
  group_by(homeid) |>
  summarise(
    osszes_rekordnap = n(),
    
    ervenyes_nap = n_distinct(
      datum[ervenyes]
    ),
    
    homerseklet_tartomany_C =
      if (sum(ervenyes) >= 2) {
        diff(range(
          outdoor_temp_C[ervenyes]
        ))
      } else {
        NA_real_
      },
    
    .groups = "drop"
  )

eredmeny_706 <- tibble(
  homeid = kiesok_706
) |>
  left_join(
    diagnosztika_706,
    by = "homeid"
  ) |>
  mutate(
    osszes_rekordnap =
      coalesce(osszes_rekordnap, 0L),
    
    ervenyes_nap =
      coalesce(ervenyes_nap, 0L),
    
    legalabb_30_nap = ervenyes_nap >= 30,
    
    legalabb_5C_tartomany =
      homerseklet_tartomany_C >= 5
  )

cat("\n--- 154 -> 148: KIZÁRÁS OKAI ---\n")

print(
  eredmeny_706,
  n = Inf,
  width = Inf
)

# 3. A 148 -> 145 átmenet ellenőrzése

cat("\n--- TÉLI GÁZMODELL SIKERESSÉGE ---\n")

sikeresseg_706 <- gaz_tel_modellek_561 |>
  mutate(
    sikeres = is.finite(gaz_5C_tel) &
      is.finite(hofok_tel) &
      is.finite(hetvege_tel_pct)
  ) |>
  group_by(sikeres) |>
  summarise(
    haztartasok = n(),
    min_nap = min(napok_tel),
    max_nap = max(napok_tel),
    .groups = "drop"
  )

print(sikeresseg_706)

cat("\n--- 145-ÖS VÉGSŐ MINTA ---\n")

print(
  kozos_adat_570 |>
    summarise(
      haztartasok = n(),
      minimum_gaznap = min(napok_tel),
      maximum_gaznap = max(napok_tel),
      harminc_nap_alatt = sum(napok_tel < 30)
    )
)

cat("\nA 706. R-lépés befejeződött.\n")







# 707. R-lépés
# Az A3 klaszterek és a fő GAMM összekapcsolása

library(dplyr)

# 1. Szükséges objektumok ellenőrzése

stopifnot(
  exists("klaszterek_582"),
  exists("gamm_679"),
  exists("gamm_nagy_679")
)

# 2. Az A3 klaszterbesorolás előkészítése

klaszter_707 <- klaszterek_582 |>
  transmute(
    homeid = as.character(homeid),
    klaszter_A3 = factor(A3)
  )

stopifnot(
  !anyDuplicated(klaszter_707$homeid),
  !anyNA(klaszter_707$klaszter_A3)
)

cat("\n--- EREDETI A3 KLASZTEREK ---\n")

print(
  klaszter_707 |>
    count(klaszter_A3)
)

# 3. A fő GAMM adatbázisának ellenőrzése

cat("\n--- EREDETI GAMM ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_679$homeid),
  "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_679),
  "\n"
)

cat("\nA GAMM változói:\n")

print(names(gamm_679))

cat("\nA korábbi GAMM képlete:\n")

print(formula(gamm_nagy_679))

# 4. A két adatbázis összekapcsolása

gamm_707 <- gamm_679 |>
  mutate(
    homeid = as.character(homeid)
  ) |>
  inner_join(
    klaszter_707,
    by = "homeid"
  )

# 5. A megmaradó minta ellenőrzése

cat("\n--- ÚJ GAMM ELEMZÉSI MINTA ---\n")

cat(
  "Háztartások:",
  n_distinct(gamm_707$homeid),
  "\n"
)

cat(
  "Órás megfigyelések:",
  nrow(gamm_707),
  "\n"
)

cat("\n--- MEGFIGYELÉSEK KLASZTERENKÉNT ---\n")

print(
  gamm_707 |>
    group_by(klaszter_A3) |>
    summarise(
      haztartasok = n_distinct(homeid),
      oras_megfigyelesek = n(),
      .groups = "drop"
    )
)

# 6. Nem összekapcsolható háztartások

cat("\n--- KLASZTEREZETT, DE GAMM-BŐL HIÁNYZÓ HÁZTARTÁSOK ---\n")

print(
  setdiff(
    klaszter_707$homeid,
    unique(as.character(gamm_679$homeid))
  )
)

cat("\nA 707. R-lépés befejeződött.\n")




# 708. R-lépés
# A klaszteres GAMM adatminőségi és modelltechnikai ellenőrzése

library(dplyr)

stopifnot(
  exists("gamm_707"),
  exists("gamm_nagy_679")
)

# 1. Építési korszakok háztartásszintű eloszlása

haztartasok_708 <- gamm_707 |>
  distinct(
    homeid,
    klaszter_A3,
    epitesi_idoszak
  )

cat("\n--- ÉPÍTÉSI KORSZAKOK KLASZTERENKÉNT ---\n")

print(
  haztartasok_708 |>
    count(
      klaszter_A3,
      epitesi_idoszak,
      name = "haztartasok"
    ),
  n = Inf
)

# 2. Hiányzó építési korszakok

cat("\n--- ÉPÍTÉSI KORSZAK ADATLEFEDETTSÉGE ---\n")

print(
  haztartasok_708 |>
    group_by(klaszter_A3) |>
    summarise(
      haztartasok = n_distinct(homeid),
      ismert_epitesi_idoszak = n_distinct(
        homeid[!is.na(epitesi_idoszak)]
      ),
      .groups = "drop"
    )
)

# 3. A fő modell változóinak hiányzó értékei

cat("\n--- MODELLVÁLTOZÓK HIÁNYZÓ ÉRTÉKEI ---\n")

vizsgalt_valtozok_708 <- c(
  "temperature_C",
  "outdoor_temp_C",
  "ora",
  "nap_szezon",
  "hetvege",
  "hetvege_rend",
  "homeid",
  "klaszter_A3"
)

print(
  sapply(
    gamm_707[vizsgalt_valtozok_708],
    function(x) sum(is.na(x))
  )
)

# 4. AR(1) korrekció ellenőrzése

cat("\n--- AR(1) INFORMÁCIÓK ---\n")

cat(
  "Korábbi AR(1) rho:\n"
)

print(gamm_nagy_679$AR1.rho)

cat(
  "\nAR-sorozatkezdések száma:\n"
)

print(
  table(
    gamm_707$AR_start_679,
    useNA = "ifany"
  )
)

# 5. Időszak ellenőrzése

cat("\n--- MEGFIGYELÉSI IDŐSZAK ---\n")

print(
  gamm_707 |>
    summarise(
      kezdet = min(datetime, na.rm = TRUE),
      veg = max(datetime, na.rm = TRUE),
      haztartasok = n_distinct(homeid),
      megfigyelesek = n()
    )
)

cat("\nA 708. R-lépés befejeződött.\n")




# 708. R-lépés
# A klaszteres GAMM adatminőségi és modelltechnikai ellenőrzése

library(dplyr)

stopifnot(
  exists("gamm_707"),
  exists("gamm_nagy_679")
)

# 1. Építési korszakok háztartásszintű eloszlása

haztartasok_708 <- gamm_707 |>
  distinct(
    homeid,
    klaszter_A3,
    epitesi_idoszak
  )

cat("\n--- ÉPÍTÉSI KORSZAKOK KLASZTERENKÉNT ---\n")

print(
  haztartasok_708 |>
    count(
      klaszter_A3,
      epitesi_idoszak,
      name = "haztartasok"
    ),
  n = Inf
)

# 2. Hiányzó építési korszakok

cat("\n--- ÉPÍTÉSI KORSZAK ADATLEFEDETTSÉGE ---\n")

print(
  haztartasok_708 |>
    group_by(klaszter_A3) |>
    summarise(
      haztartasok = n_distinct(homeid),
      ismert_epitesi_idoszak = n_distinct(
        homeid[!is.na(epitesi_idoszak)]
      ),
      .groups = "drop"
    )
)

# 3. A fő modell változóinak hiányzó értékei

cat("\n--- MODELLVÁLTOZÓK HIÁNYZÓ ÉRTÉKEI ---\n")

vizsgalt_valtozok_708 <- c(
  "temperature_C",
  "outdoor_temp_C",
  "ora",
  "nap_szezon",
  "hetvege",
  "hetvege_rend",
  "homeid",
  "klaszter_A3"
)

print(
  sapply(
    gamm_707[vizsgalt_valtozok_708],
    function(x) sum(is.na(x))
  )
)

# 4. AR(1) korrekció ellenőrzése

cat("\n--- AR(1) INFORMÁCIÓK ---\n")

cat(
  "Korábbi AR(1) rho:\n"
)

print(gamm_nagy_679$AR1.rho)

cat(
  "\nAR-sorozatkezdések száma:\n"
)

print(
  table(
    gamm_707$AR_start_679,
    useNA = "ifany"
  )
)

# 5. Időszak ellenőrzése

cat("\n--- MEGFIGYELÉSI IDŐSZAK ---\n")

print(
  gamm_707 |>
    summarise(
      kezdet = min(datetime, na.rm = TRUE),
      veg = max(datetime, na.rm = TRUE),
      haztartasok = n_distinct(homeid),
      megfigyelesek = n()
    )
)

cat("\nA 708. R-lépés befejeződött.\n")





# 709. R-lépés
# AR(1) idősorok és építési korszakok ellenőrzése

library(dplyr)

stopifnot(
  exists("gamm_707"),
  exists("gamm_nagy_679")
)

# 1. A korábbi AR-sorozatkezdések ellenőrzése
# Az eredeti sorsorrendet egyelőre megtartjuk.

ar_709 <- gamm_707 |>
  mutate(
    elozo_home = lag(homeid),
    elozo_room = lag(as.character(roomid)),
    elozo_idopont = lag(datetime),
    
    idokulonbseg_ora = as.numeric(
      difftime(
        datetime,
        elozo_idopont,
        units = "hours"
      )
    ),
    
    elvart_uj_szakasz =
      is.na(elozo_home) |
      homeid != elozo_home |
      as.character(roomid) != elozo_room |
      is.na(idokulonbseg_ora) |
      abs(idokulonbseg_ora - 1) > 0.000001
  )

cat("\n--- AR(1) ELLENŐRZÉS ---\n")

print(
  ar_709 |>
    summarise(
      megfigyelesek = n(),
      
      eredeti_AR_kezdések =
        sum(AR_start_679, na.rm = TRUE),
      
      elvart_AR_kezdések =
        sum(elvart_uj_szakasz, na.rm = TRUE),
      
      hianyzo_szakaszkezdes =
        sum(
          elvart_uj_szakasz &
            !AR_start_679,
          na.rm = TRUE
        ),
      
      felesleges_szakaszkezdes =
        sum(
          !elvart_uj_szakasz &
            AR_start_679,
          na.rm = TRUE
        ),
      
      nem_egyoras_atmenet =
        sum(
          !is.na(idokulonbseg_ora) &
            abs(idokulonbseg_ora - 1) > 0.000001
        )
    )
)

# 2. Több helyiségből származó mérések

cat("\n--- MÉRÉSI HELYISÉGEK ---\n")

print(
  gamm_707 |>
    distinct(homeid, roomid) |>
    count(homeid, name = "helyisegek") |>
    summarise(
      haztartasok = n(),
      egy_helyiseg = sum(helyisegek == 1),
      tobb_helyiseg = sum(helyisegek > 1),
      maximum_helyiseg = max(helyisegek)
    )
)

# 3. Háztartás-óra szintű ismétlődések

cat("\n--- AZONOS ÓRÁHOZ TARTOZÓ TÖBB MÉRÉS ---\n")

print(
  gamm_707 |>
    count(homeid, datetime) |>
    summarise(
      egyedi_haztartas_orak = n(),
      tobbszoros_haztartas_orak = sum(n > 1),
      maximum_meres_orankent = max(n)
    )
)

# 4. Építési korszakok összevonása

gamm_709 <- gamm_707 |>
  mutate(
    epitesi_3 = case_when(
      epitesi_idoszak %in% c(
        "Before 1850",
        "1850-1899",
        "1900-1918"
      ) ~ "1919 előtt",
      
      epitesi_idoszak %in% c(
        "1919-1930",
        "1931-1944",
        "1945-1964",
        "1965-1980"
      ) ~ "1919–1980",
      
      epitesi_idoszak %in% c(
        "1981-1990",
        "1991-1995",
        "1996-2001",
        "2002 or later"
      ) ~ "1981 után",
      
      TRUE ~ NA_character_
    ),
    
    epitesi_3 = factor(
      epitesi_3,
      levels = c(
        "1919 előtt",
        "1919–1980",
        "1981 után"
      )
    )
  )

cat("\n--- ÉPÍTÉSI KORSZAKOK KLASZTERENKÉNT ---\n")

print(
  gamm_709 |>
    distinct(
      homeid,
      klaszter_A3,
      epitesi_3
    ) |>
    count(
      klaszter_A3,
      epitesi_3,
      name = "haztartasok"
    ),
  n = Inf
)

cat("\n--- HIÁNYZÓ ÉPÍTÉSI BESOROLÁSOK ---\n")

print(
  gamm_709 |>
    distinct(homeid, epitesi_3) |>
    summarise(
      haztartasok = n(),
      hianyzo = sum(is.na(epitesi_3))
    )
)

cat("\nA 709. R-lépés befejeződött.\n")
