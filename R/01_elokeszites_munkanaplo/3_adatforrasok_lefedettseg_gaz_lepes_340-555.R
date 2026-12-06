# Az eredeti munkanapló (harmadik ideal3.R) 3. része, 19979–29314. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").

# 340. lépés – Survey-változók hiányzó értékeinek ellenőrzése
# Cél: megvizsgálni, hány háztartásnál állnak rendelkezésre
# a társadalmi sérülékenység és hőkomfort kulcsváltozói.
# Az eredeti adatállományokat nem módosítjuk.

library(dplyr)

# 1. A 154 háztartás háttéradatainak és survey-válaszainak összekapcsolása
survey_ellenorzes_340 <- winter_sample_75 %>%
  select(homeid) %>%
  left_join(
    home_metadata %>%
      select(homeid, residents, income_band,
             equivalised_income, hometype, build_era),
    by = "homeid"
  ) %>%
  left_join(
    survey_129 %>%
      select(homeid, finances_managing_1d_initial),
    by = "homeid"
  ) %>%
  left_join(
    survey_household %>%
      select(homeid, affordability, comfort),
    by = "homeid"
  )

# 2. A változók kitöltöttségének összesítése
data.frame(
  valtozo = names(survey_ellenorzes_340)[-1],
  kitoltott = sapply(
    survey_ellenorzes_340[-1],
    function(x) sum(!is.na(x) & trimws(as.character(x)) != "")
  ),
  hianyzik = sapply(
    survey_ellenorzes_340[-1],
    function(x) sum(is.na(x) | trimws(as.character(x)) == "")
  ),
  row.names = NULL
) %>%
  print()

# 3. Hány háztartásnál teljes mind a nyolc kiválasztott változó?
cat(
  "\nMind a 8 változó kitöltött:",
  sum(
    complete.cases(
      survey_ellenorzes_340[-1]
    )
  ),
  "háztartás\n"
)


# 341. lépés – A kérdőíves komfort- és megfizethetőségi változók vizsgálata
# Cél: a hiányzások egybeesésének és a válaszkategóriáknak az ellenőrzése.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. A két változó hiányzásának kereszttáblája
cat("\n--- Hiányzások egybeesése ---\n")

with(
  survey_ellenorzes_340,
  table(
    affordability_hianyzik = is.na(affordability),
    comfort_hianyzik = is.na(comfort)
  )
)

# 2. Az affordability válaszkategóriái
cat("\n--- Affordability válaszok ---\n")

survey_ellenorzes_340 %>%
  count(affordability, sort = TRUE) %>%
  print(n = Inf)

# 3. A comfort válaszkategóriái
cat("\n--- Comfort válaszok ---\n")

survey_ellenorzes_340 %>%
  count(comfort, sort = TRUE) %>%
  print(n = Inf)




# 342. lépés – Az affordability és comfort mutatók eredetének vizsgálata
# Cél: megkeresni az R-környezetben azokat a kérdőíves
# változókat és kérdésszövegeket, amelyekből a két mutató származhat.
# Az eredeti adatokat nem módosítjuk.

# 1. A kérdőíves változók és kérdésszövegek összegyűjtése
kerdesek_342 <- c(
  names(survey_responses),
  names(survey_questions),
  as.character(question_columns_325),
  as.character(question_text_325)
)

# 2. Releváns kifejezések keresése
talalatok_342 <- unique(
  kerdesek_342[
    grepl(
      "afford|comfort|warm|heat|cold|energy|fuel|bill|cost",
      kerdesek_342,
      ignore.case = TRUE
    )
  ]
)

# 3. Találatok megjelenítése
cat("Találatok száma:", length(talalatok_342), "\n")
print(talalatok_342)




# 343. lépés – Eredeti energiaszegénységi survey-változók ellenőrzése
# Cél: a releváns kérdések elérhetőségének és azonosítóinak vizsgálata.
# Az eredeti adatokat nem módosítjuk.

# 1. A kutatási szempontból fontos változók
valtozok_343 <- c(
  "affordable_energy_4b_end",
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end",
  "extra_clothes_choice_2g_end",
  "finances_energy_1d_end"
)

# 2. Megnézzük, melyik változó szerepel az eredeti adatállományban
cat("--- Változók elérhetősége ---\n")

print(data.frame(
  valtozo = valtozok_343,
  megtalalhato = valtozok_343 %in% names(survey_responses)
), row.names = FALSE)

# 3. Az azonosító- és időpontváltozók keresése
cat("\n--- Azonosító- és időpontváltozók ---\n")

print(grep(
  "home|id$|date|time|survey",
  names(survey_responses),
  value = TRUE,
  ignore.case = TRUE
))

# 4. Az adatállomány mérete
cat("\nSorok:", nrow(survey_responses),
    "| Oszlopok:", ncol(survey_responses), "\n")




# 344. lépés – Eredeti survey-válaszok lefedettsége
# Cél: ellenőrizni a háztartási kapcsolhatóságot,
# a többszörös rekordokat és az öt kulcskérdés hiányzását.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Alapvető azonosító-ellenőrzés
cat("--- Azonosítók ---\n")

cat("Survey-sorok:", nrow(survey_responses), "\n")
cat("Egyedi survey-homeid:",
    n_distinct(survey_responses$homeid, na.rm = TRUE), "\n")

cat("Téli mintával közös homeid:",
    length(intersect(
      as.character(winter_sample_75$homeid),
      as.character(survey_responses$homeid)
    )), "\n")

cat("Több sorral szereplő háztartások:",
    survey_responses %>%
      count(homeid) %>%
      filter(n > 1) %>%
      nrow(), "\n")

# 2. A téli háztartásokhoz tartozó eredeti rekordok
survey_teli_344 <- survey_responses %>%
  filter(
    as.character(homeid) %in%
      as.character(winter_sample_75$homeid)
  )

# 3. Az öt kérdés kitöltöttsége
cat("\n--- Az öt kérdés lefedettsége ---\n")

eredmeny_344 <- data.frame(
  valtozo = valtozok_343,
  kitoltott_sorok = sapply(
    survey_teli_344[valtozok_343],
    function(x) sum(!is.na(x) &
                      trimws(as.character(x)) != "")
  ),
  kitoltott_haztartasok = sapply(
    valtozok_343,
    function(v) {
      x <- survey_teli_344[[v]]
      ervenyes <- !is.na(x) &
        trimws(as.character(x)) != ""
      
      n_distinct(
        survey_teli_344$homeid[ervenyes],
        na.rm = TRUE
      )
    }
  ),
  row.names = NULL
)

print(eredmeny_344)

# 4. Összesen hány téli háztartás szerepel a kapcsolt adatokban?
cat("\nKapcsolt survey-sorok:", nrow(survey_teli_344), "\n")




# 345. lépés – A survey és a téli minta homeid-formátumának összehasonlítása
# Cél: megállapítani, miért nincs egyezés a két adatállomány között.
# Az eredeti adatokat nem módosítjuk.

# 1. Az azonosítók típusa
cat("--- Azonosítók típusa ---\n")

print(data.frame(
  adatallomany = c(
    "winter_sample_75",
    "survey_responses",
    "survey_127",
    "survey_129"
  ),
  tipus = c(
    class(winter_sample_75$homeid)[1],
    class(survey_responses$homeid)[1],
    class(survey_127$homeid)[1],
    class(survey_129$homeid)[1]
  )
))

# 2. Példák az azonosítókra
cat("\n--- Első 10 azonosító ---\n")

print(list(
  teli_minta = head(winter_sample_75$homeid, 10),
  eredeti_survey = head(survey_responses$homeid, 10),
  survey_127 = head(survey_127$homeid, 10),
  survey_129 = head(survey_129$homeid, 10)
))

# 3. Ellenőrizzük, hogy a home előtag okozza-e az eltérést
azonositok_345 <- sub(
  "^home",
  "",
  as.character(winter_sample_75$homeid),
  ignore.case = TRUE
)

cat("\n--- Átfedés a home előtag eltávolítása után ---\n")

cat(
  "Eredeti survey:",
  length(intersect(
    azonositok_345,
    as.character(survey_responses$homeid)
  )),
  "\n"
)

cat(
  "survey_127:",
  length(intersect(
    azonositok_345,
    as.character(survey_127$homeid)
  )),
  "\n"
)



# 346. lépés – Az eredeti kérdőíves válaszok lefedettsége
# Cél: megállapítani, hány téli háztartásnál érhetők el
# az energiaszegénységhez kapcsolódó eredeti válaszok.
# Az eredeti adatállományokat nem módosítjuk.

library(dplyr)

# 1. Azonosítók egységesítése
survey_teli_346 <- survey_responses %>%
  mutate(
    homeid = paste0("home", as.character(homeid))
  ) %>%
  filter(homeid %in% winter_sample_75$homeid)

# 2. A kitöltött válaszok ellenőrzése
eredmeny_346 <- lapply(valtozok_343, function(v) {
  
  ervenyes <- !is.na(survey_teli_346[[v]]) &
    trimws(as.character(survey_teli_346[[v]])) != ""
  
  data.frame(
    valtozo = v,
    kitoltott_rekordok = sum(ervenyes),
    kitoltott_haztartasok = n_distinct(
      survey_teli_346$homeid[ervenyes]
    )
  )
}) %>%
  bind_rows()

print(eredmeny_346)

# 3. Többszörös válaszokkal rendelkező háztartások
cat("\n--- Háztartási rekordok ---\n")

survey_teli_346 %>%
  count(homeid) %>%
  count(n, name = "haztartasok") %>%
  print()

# 4. Összes kapcsolt háztartás
cat(
  "\nKapcsolt háztartások:",
  n_distinct(survey_teli_346$homeid),
  "/ 154\n"
)




# 347. lépés – A teljes kérdőíves adatállomány áttekintése
# Cél: azonosítani az összes kérdőíves változót,
# azok kitöltöttségét és a háztartási lefedettséget.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Azonosítóoszlopok elkülönítése
azonosito_oszlopok_347 <- c("homeid", "personid")

kerdesek_347 <- setdiff(
  names(survey_responses),
  azonosito_oszlopok_347
)

# 2. Egységes háztartásazonosítók
survey_attekintes_347 <- survey_responses %>%
  mutate(homeid = paste0("home", as.character(homeid)))

# 3. Kitöltöttség minden kérdésre
lefedettseg_347 <- lapply(kerdesek_347, function(v) {
  
  x <- survey_attekintes_347[[v]]
  
  ervenyes <- !is.na(x) &
    trimws(as.character(x)) != ""
  
  data.frame(
    valtozo = v,
    kitoltott_rekordok = sum(ervenyes),
    kitoltott_haztartasok = n_distinct(
      survey_attekintes_347$homeid[ervenyes],
      na.rm = TRUE
    ),
    teli_haztartasok = n_distinct(
      survey_attekintes_347$homeid[
        ervenyes &
          survey_attekintes_347$homeid %in%
          winter_sample_75$homeid
      ],
      na.rm = TRUE
    )
  )
}) %>%
  bind_rows() %>%
  arrange(desc(teli_haztartasok))

# 4. Összefoglaló
cat("--- Teljes kérdőíves adatállomány ---\n")

cat("Különböző háztartások:",
    n_distinct(survey_attekintes_347$homeid), "\n")

cat("Különböző személyek:",
    n_distinct(survey_attekintes_347$personid,
               na.rm = TRUE), "\n")

cat("Vizsgált kérdőíves oszlopok:",
    length(kerdesek_347), "\n")

cat("Legalább egy kitöltött választ tartalmazó oszlopok:",
    sum(lefedettseg_347$kitoltott_rekordok > 0), "\n")

cat("\n--- Lefedettség összefoglalása ---\n")

summary(lefedettseg_347$teli_haztartasok)

cat("\n--- A 20 legjobban lefedett változó ---\n")

print(head(lefedettseg_347, 20), row.names = FALSE)

cat("\n--- A 20 legkevésbé lefedett változó ---\n")

print(tail(lefedettseg_347, 20), row.names = FALSE)





# 348. lépés – A fogyasztási és hőmérsékleti idősorok forrásainak feltárása
# Cél: megtalálni azokat az adatállományokat, amelyekből
# a háztartások teljes mérési időszaka rekonstruálható.
# Az eredeti adatokat nem módosítjuk.

# 1. Lehetséges fogyasztási és hőmérsékleti adatállományok
objektumok_348 <- ls(
  pattern = "electric|power|consum|temp|sensor|reading|hourly",
  ignore.case = TRUE
)

# 2. Csak az adatkeret típusú objektumokat vizsgáljuk
objektumok_348 <- objektumok_348[
  sapply(objektumok_348, function(x) {
    is.data.frame(get(x))
  })
]

# 3. Az adatállományok mérete és releváns oszlopai
attekintes_348 <- lapply(objektumok_348, function(x) {
  
  adat <- get(x)
  
  relevans <- grep(
    "home|date|time|timestamp|month|year|hour",
    names(adat),
    value = TRUE,
    ignore.case = TRUE
  )
  
  data.frame(
    objektum = x,
    sorok = nrow(adat),
    oszlopok = ncol(adat),
    ido_azonosito_oszlopok = paste(relevans, collapse = ", ")
  )
})

attekintes_348 <- do.call(rbind, attekintes_348)

cat("--- Lehetséges mérési adatállományok ---\n")

print(
  attekintes_348[
    order(-attekintes_348$sorok),
  ],
  row.names = FALSE,
  right = FALSE
)



# 348. lépés – A mérési adatállományok feltárása (javítva)
# Cél: azonosítani a teljes fogyasztási és
# hőmérsékleti idősorok lehetséges forrásait.

# 1. Lehetséges adatállományok keresése
objektumok_348 <- grep(
  "electric|power|consum|temp|sensor|reading|hourly",
  ls(),
  value = TRUE,
  ignore.case = TRUE
)

# 2. Csak az adatkeretek megtartása
objektumok_348 <- objektumok_348[
  sapply(objektumok_348, function(x) {
    is.data.frame(get(x))
  })
]

# 3. Méretek és időazonosító oszlopok
attekintes_348 <- lapply(objektumok_348, function(x) {
  
  adat <- get(x)
  
  relevans <- grep(
    "home|date|time|timestamp|month|year|hour",
    names(adat),
    value = TRUE,
    ignore.case = TRUE
  )
  
  data.frame(
    objektum = x,
    sorok = nrow(adat),
    oszlopok = ncol(adat),
    ido_azonosito_oszlopok = paste(relevans, collapse = ", ")
  )
})

attekintes_348 <- do.call(rbind, attekintes_348)

cat("--- Lehetséges mérési adatállományok ---\n")

print(
  attekintes_348[
    order(-attekintes_348$sorok),
  ],
  row.names = FALSE,
  right = FALSE
)



# 349. lépés – Mérési metaadatok és kérdőíves lefedettség
# Az eredeti adatállományokat nem módosítjuk.

library(dplyr)

# 1. A két metaadat-állomány szerkezete
cat("--- electricity_file_info ---\n")
print(names(electricity_file_info))
print(head(electricity_file_info, 5))

cat("\n--- meterreading_metadata ---\n")
print(names(meterreading_metadata))
print(head(meterreading_metadata, 5))

# 2. Azonosítók egységesítése ideiglenes vektorokban
normalizal_349 <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- sub("^home", "", x, ignore.case = TRUE)
  paste0("home", x)
}

survey_id_349 <- unique(
  normalizal_349(survey_responses$homeid)
)

file_id_349 <- unique(
  normalizal_349(electricity_file_info$homeid)
)

meter_id_349 <- unique(
  normalizal_349(meterreading_metadata$homeid)
)

# 3. Kérdőíves és mérési adatok átfedése
cat("\n--- Háztartási átfedések ---\n")

cat("Kérdőíves háztartások:",
    length(survey_id_349), "\n")

cat("Villamosenergia-fájllal rendelkező háztartások:",
    length(file_id_349), "\n")

cat("Kérdőív + villamosenergia-fájl:",
    length(intersect(survey_id_349, file_id_349)), "\n")

cat("Kérdőív + mérési metaadat:",
    length(intersect(survey_id_349, meter_id_349)), "\n")

cat("Kérdőív + mindkét mérési forrás:",
    length(Reduce(intersect, list(
      survey_id_349, file_id_349, meter_id_349
    ))), "\n")

# 4. Mérési időszakok nyers dátumtartományai
cat("\n--- Mérési időszakok ---\n")

for (v in c("starttime", "starttime_enhanced", "endtime")) {
  if (v %in% names(meterreading_metadata)) {
    x <- meterreading_metadata[[v]]
    cat("\n", v, "\n", sep = "")
    cat("Típus:", class(x)[1], "\n")
    cat("Első 5 érték:\n")
    print(head(x, 5))
    cat("Minimum:", as.character(min(x, na.rm = TRUE)), "\n")
    cat("Maximum:", as.character(max(x, na.rm = TRUE)), "\n")
  }
}




# 350. lépés – A teljes villamosenergia-mérési időszak feltárása
# Cél: megállapítani a tényleges mérési időszakot
# és a kérdőíves háztartásokkal való átfedést.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. A nagy mérési adatállomány szerkezete
cat("--- test_electricity ---\n")
print(names(test_electricity))
print(sapply(test_electricity, class))
print(head(test_electricity, 3))

# 2. A teljes mérési időszak
cat("\n--- Teljes mérési időszak ---\n")

print(
  test_electricity %>%
    summarise(
      elso_meres = min(datetime, na.rm = TRUE),
      utolso_meres = max(datetime, na.rm = TRUE),
      meresi_rekordok = n()
    )
)

# 3. Háztartási azonosítók ellenőrzése
cat("\n--- Háztartási azonosítók ---\n")

cat(
  "Tartalmaz homeid oszlopot:",
  "homeid" %in% names(test_electricity),
  "\n"
)

if ("homeid" %in% names(test_electricity)) {
  
  meresi_id_350 <- unique(
    normalizal_349(test_electricity$homeid)
  )
  
  cat(
    "Mért háztartások:",
    length(meresi_id_350),
    "\n"
  )
  
  cat(
    "Kérdőíves és mért háztartások:",
    length(intersect(survey_id_349, meresi_id_350)),
    "\n"
  )
}



# 350. lépés – Javított ellenőrzés
# Cél: a test_electricity időtartamának és
# a teljes mérési fájllista szerkezetének vizsgálata.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. A tényleges időbélyegoszlop kiválasztása
ido_350 <- test_electricity[[1]]

cat("--- test_electricity időtartama ---\n")

cat("Első mérés:",
    as.character(min(ido_350, na.rm = TRUE)), "\n")

cat("Utolsó mérés:",
    as.character(max(ido_350, na.rm = TRUE)), "\n")

cat("Rekordok száma:",
    length(ido_350), "\n")

# 2. A fájllista első és utolsó néhány eleme
cat("\n--- Villamosenergia-fájlok ---\n")

print(
  electricity_file_info %>%
    select(homeid, filename) %>%
    slice(c(1:5, (n() - 4):n())),
  n = 10,
  width = Inf
)

# 3. A mérési fájlok számának ellenőrzése
cat("\nEgyedi háztartások:",
    n_distinct(electricity_file_info$homeid), "\n")

cat("Összes felsorolt fájl:",
    nrow(electricity_file_info), "\n")



# 351. lépés – Mérési fájlok időhatárainak ellenőrzése
# Cél: a 254 háztartás első és utolsó mérési dátumának
# feltárása a teljes idősorok memóriába töltése nélkül.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Ellenőrizzük, hogy a fájlok elérhetők-e
cat("--- Fájlok elérhetősége ---\n")

print(table(
  file.exists(electricity_file_info$file)
))

# 2. Egy fájl szerkezetének ellenőrzése
elso_fajl_351 <- electricity_file_info$file[1]

cat("\n--- Első fájl ---\n")
cat("Háztartás:", electricity_file_info$homeid[1], "\n")

if (file.exists(elso_fajl_351)) {
  
  kapcsolat_351 <- gzfile(elso_fajl_351, open = "rt")
  
  elso_sorok_351 <- readLines(
    kapcsolat_351,
    n = 5,
    warn = FALSE
  )
  
  close(kapcsolat_351)
  
  cat("\nA fájl első öt sora:\n")
  print(elso_sorok_351)
  
} else {
  
  cat("A fájl nem érhető el a megadott útvonalon.\n")
  
}

# 3. A fájlok méretének áttekintése
cat("\n--- Tömörített fájlméretek ---\n")

meretek_351 <- file.info(
  electricity_file_info$file
)$size

print(summary(meretek_351 / 1024^2))

cat("\nÖsszes méret (GB):",
    round(sum(meretek_351, na.rm = TRUE) / 1024^3, 2),
    "\n")



# 352. lépés – A 254 villamosenergia-fájl időhatárainak meghatározása
# Cél: háztartásonként az első és az utolsó mérési időpont.
# A fájlokat nem módosítjuk, és nem töltjük be teljesen a memóriába.

library(dplyr)

ido_hatar_352 <- function(fajl, homeid) {
  
  kapcsolat <- gzfile(fajl, open = "rt")
  on.exit(close(kapcsolat))
  
  elso_sor <- NA_character_
  utolso_sor <- NA_character_
  sorok_szama <- 0
  
  repeat {
    
    blokk <- readLines(
      kapcsolat,
      n = 100000,
      warn = FALSE
    )
    
    if (length(blokk) == 0) break
    
    blokk <- blokk[nzchar(trimws(blokk))]
    
    if (length(blokk) == 0) next
    
    if (is.na(elso_sor)) {
      elso_sor <- blokk[1]
    }
    
    utolso_sor <- tail(blokk, 1)
    
    sorok_szama <- sorok_szama + length(blokk)
  }
  
  data.frame(
    homeid = homeid,
    elso_meres = substr(elso_sor, 1, 19),
    utolso_meres = substr(utolso_sor, 1, 19),
    rekordok = sorok_szama
  )
}

# Fájlok feldolgozása egyenként
eredmenyek_352 <- vector(
  "list",
  nrow(electricity_file_info)
)

for (i in seq_len(nrow(electricity_file_info))) {
  
  eredmenyek_352[[i]] <- ido_hatar_352(
    electricity_file_info$file[i],
    electricity_file_info$homeid[i]
  )
  
  if (i %% 25 == 0) {
    cat("Feldolgozva:", i, "/ 254\n")
  }
}

meresi_idoszakok_352 <- bind_rows(eredmenyek_352) %>%
  mutate(
    elso_meres = as.POSIXct(elso_meres, tz = "UTC"),
    utolso_meres = as.POSIXct(utolso_meres, tz = "UTC"),
    napok = as.numeric(
      difftime(utolso_meres, elso_meres, units = "days")
    )
  )

cat("\n--- Mérési időszakok összefoglalása ---\n")

print(
  meresi_idoszakok_352 %>%
    summarise(
      haztartasok = n(),
      legkorabbi_meres = min(elso_meres, na.rm = TRUE),
      legkesobbi_meres = max(utolso_meres, na.rm = TRUE),
      median_meresi_idotartam_nap = median(napok, na.rm = TRUE)
    )
)

cat("\n--- Első 10 háztartás ---\n")

print(
  head(meresi_idoszakok_352, 10),
  width = Inf
)



# 352/A. lépés – A korábbi feldolgozás állapotának ellenőrzése
# Nem olvasunk újra egyetlen mérési fájlt sem.

cat("Eredménylista létezik:",
    exists("eredmenyek_352"), "\n")

if (exists("eredmenyek_352")) {
  
  kesz_352 <- which(
    !vapply(eredmenyek_352, is.null, logical(1))
  )
  
  cat("Feldolgozott fájlok száma:",
      length(kesz_352), "/ 254\n")
  
  cat("Utolsó feldolgozott fájl sorszáma:",
      if (length(kesz_352) > 0) max(kesz_352) else 0,
      "\n")
  
  if (length(kesz_352) > 0) {
    cat("\nAz utolsó feldolgozott háztartás:\n")
    print(eredmenyek_352[[max(kesz_352)]])
  }
}

cat("\nÖsszesített adatállomány létezik:",
    exists("meresi_idoszakok_352"), "\n")



# 353. lépés – A szenzormetaadatok időbeli információinak ellenőrzése
# Cél: elkerülni a 254 nagy mérési fájl újbóli végigolvasását.
# Az eredeti adatokat nem módosítjuk.

cat("--- main_sensor_coverage ---\n")
print(names(main_sensor_coverage))
print(head(main_sensor_coverage, 5), width = Inf)

cat("\n--- electricity_inventory_214 ---\n")
print(names(electricity_inventory_214))
print(head(electricity_inventory_214, 5), width = Inf)

cat("\n--- temperature_inventory ---\n")
print(names(temperature_inventory))
print(head(temperature_inventory, 5), width = Inf)

cat("\n--- A már feldolgozott 17 fájl ---\n")

library(dplyr)

reszleges_352 <- bind_rows(
  eredmenyek_352[
    !vapply(eredmenyek_352, is.null, logical(1))
  ]
)

print(
  reszleges_352 %>%
    select(homeid, elso_meres, utolso_meres, rekordok),
  n = Inf
)




# 353/A. lépés – A megszakadt ellenőrzés folytatása
# Nem olvasunk be új mérési fájlokat.

library(dplyr)

cat("--- electricity_inventory_214 ---\n")
print(head(electricity_inventory_214, 5))

cat("\n--- temperature_inventory ---\n")
print(names(temperature_inventory))
print(head(temperature_inventory, 5))

cat("\n--- temperature_coverage ---\n")
print(names(temperature_coverage))
print(head(temperature_coverage, 5))

cat("\n--- A már feldolgozott 17 villamosenergia-fájl ---\n")

reszleges_352 <- bind_rows(
  eredmenyek_352[
    !vapply(eredmenyek_352, is.null, logical(1))
  ]
)

print(
  reszleges_352 %>%
    select(homeid, elso_meres, utolso_meres, rekordok),
  n = 17
)




# 354. lépés – Hőmérsékleti lefedettség háztartásonként
# Cél: a kérdőíves és hőmérsékleti adatok összekapcsolhatósága.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Háztartási összesítés
homerseklet_haztartas_354 <- temperature_coverage %>%
  group_by(homeid) %>%
  summarise(
    szobak_szama = n_distinct(roomid),
    elso_meres = min(first_datetime, na.rm = TRUE),
    utolso_meres = max(last_datetime, na.rm = TRUE),
    max_megfigyelt_nap = max(n_observed_days, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Kérdőíves háztartások azonosítói
kerdoiv_id_354 <- paste0(
  "home",
  unique(survey_responses$homeid)
)

# 3. Átfedések
cat("--- Háztartások száma ---\n")

cat("Kérdőíves háztartások:",
    length(kerdoiv_id_354), "\n")

cat("Hőmérsékleti adatokkal rendelkező háztartások:",
    nrow(homerseklet_haztartas_354), "\n")

cat("Kérdőíves + hőmérsékleti adatok:",
    sum(homerseklet_haztartas_354$homeid %in% kerdoiv_id_354),
    "\n")

# 4. Mérési időszakok
cat("\n--- Mérési időszakok ---\n")

print(
  homerseklet_haztartas_354 %>%
    summarise(
      legkorabbi_meres = min(elso_meres),
      legkesobbi_meres = max(utolso_meres),
      median_megfigyelt_nap = median(max_megfigyelt_nap),
      median_szobaszam = median(szobak_szama)
    )
)

# 5. Néhány háztartás példaként
cat("\n--- Első 10 háztartás ---\n")

print(as.data.frame(head(homerseklet_haztartas_354, 10)))




# 355. lépés – Hőmérsékleti mérési időszakok havi áttekintése
# Cél: megállapítani, hány kérdőíves háztartás mérési
# időintervalluma érinti az egyes hónapokat.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)
library(tidyr)
library(lubridate)

# 1. Vizsgált hónapok
honapok_355 <- seq(
  as.Date("2016-08-01"),
  as.Date("2018-06-01"),
  by = "month"
)

# 2. Háztartások és hónapok összekapcsolása
homerseklet_havi_355 <- expand_grid(
  homeid = homerseklet_haztartas_354$homeid,
  honap = honapok_355
) %>%
  left_join(
    homerseklet_haztartas_354,
    by = "homeid"
  ) %>%
  mutate(
    honap_vege = honap %m+% months(1),
    erinti_a_honapot =
      elso_meres < as.POSIXct(honap_vege, tz = "UTC") &
      utolso_meres >= as.POSIXct(honap, tz = "UTC")
  )

# 3. Havi háztartásszám
havi_osszefoglalo_355 <- homerseklet_havi_355 %>%
  group_by(honap) %>%
  summarise(
    haztartasok = sum(erinti_a_honapot, na.rm = TRUE),
    .groups = "drop"
  )

cat("--- Hőmérsékleti mérési időszakok havi eloszlása ---\n")

print(as.data.frame(havi_osszefoglalo_355), row.names = FALSE)

# 4. Kiemelt időszakok
cat("\n--- Kiemelt időszakok ---\n")

print(
  as.data.frame(
    havi_osszefoglalo_355 %>%
      filter(
        honap >= as.Date("2017-09-01")
      )
  ),
  row.names = FALSE
)



# 356. lépés – Meglévő hőmérsékleti idősorok feltérképezése
# Cél: megtalálni a tényleges havi lefedettség
# kiszámításához felhasználható adatállományokat.
# Nem módosítunk és nem olvasunk újra nyers fájlokat.

# 1. Hőmérséklethez és időbeli lefedettséghez
# kapcsolódó objektumok keresése

jeloltek_356 <- grep(
  "temp|homersek|coverage|hourly|spring|winter",
  ls(),
  value = TRUE,
  ignore.case = TRUE
)

# 2. Csak adatkeretek kiválasztása

jeloltek_356 <- jeloltek_356[
  vapply(
    jeloltek_356,
    function(x) is.data.frame(get(x)),
    logical(1)
  )
]

# 3. Méretük és oszlopaik áttekintése

attekintes_356 <- data.frame(
  objektum = jeloltek_356,
  sorok = vapply(
    jeloltek_356,
    function(x) nrow(get(x)),
    numeric(1)
  ),
  oszlopok = vapply(
    jeloltek_356,
    function(x) paste(names(get(x)), collapse = ", "),
    character(1)
  )
)

cat("--- Meglévő hőmérsékleti adatállományok ---\n")

print(
  attekintes_356,
  row.names = FALSE,
  right = FALSE
)




# 357. lépés – Évszakos hőmérsékleti lefedettség
# Cél: megállapítani, hogy hány háztartás rendelkezik
# ténylegesen megfelelő nappali hőmérsékleti adatokkal.
# Nem módosítjuk az eredeti adatokat.

library(dplyr)

cat("--- Az adatállomány szerkezete ---\n")

print(names(livingroom_season_coverage))

cat("\n--- Első 10 megfigyelés ---\n")

print(as.data.frame(
  head(livingroom_season_coverage, 10)
))

cat("\n--- Évszakok ---\n")

print(
  livingroom_season_coverage %>%
    count(season_year, season)
)

cat("\n--- Lefedettség évszakonként ---\n")

eredmeny_357 <- livingroom_season_coverage %>%
  group_by(season_year, season) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    legalabb_50 = n_distinct(homeid[coverage_ratio >= 0.50]),
    legalabb_75 = n_distinct(homeid[coverage_ratio >= 0.75]),
    legalabb_90 = n_distinct(homeid[coverage_ratio >= 0.90]),
    median_lefedettseg = median(
      coverage_ratio,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(as.data.frame(eredmeny_357))





# 357/A. lépés – Évszakos hőmérsékleti lefedettség javítása
# Az eredeti adatállományt nem módosítjuk.

library(dplyr)
library(lubridate)

# 1. Az évszakok feltételezett időtartama
lefedettseg_357a <- livingroom_season_coverage %>%
  mutate(
    kezdet = case_when(
      season == "spring" ~ as.Date(paste0(season_year, "-03-01")),
      season == "summer" ~ as.Date(paste0(season_year, "-06-01")),
      season == "autumn" ~ as.Date(paste0(season_year, "-09-01")),
      season == "winter" ~ as.Date(paste0(season_year - 1, "-12-01"))
    ),
    vege = case_when(
      season == "spring" ~ as.Date(paste0(season_year, "-06-01")),
      season == "summer" ~ as.Date(paste0(season_year, "-09-01")),
      season == "autumn" ~ as.Date(paste0(season_year, "-12-01")),
      season == "winter" ~ as.Date(paste0(season_year, "-03-01"))
    ),
    lehetseges_orak = as.numeric(vege - kezdet) * 24,
    coverage_ratio = pmin(n_hours / lehetseges_orak, 1)
  )

# 2. Háztartásonként a legjobban lefedett szenzor
haztartasi_357a <- lefedettseg_357a %>%
  group_by(homeid, season_year, season) %>%
  summarise(
    coverage_ratio = max(coverage_ratio, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Lefedettségi kategóriák
eredmeny_357a <- haztartasi_357a %>%
  group_by(season_year, season) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    legalabb_50 = sum(coverage_ratio >= 0.50, na.rm = TRUE),
    legalabb_75 = sum(coverage_ratio >= 0.75, na.rm = TRUE),
    legalabb_90 = sum(coverage_ratio >= 0.90, na.rm = TRUE),
    median_lefedettseg = round(
      median(coverage_ratio, na.rm = TRUE), 3
    ),
    .groups = "drop"
  )

cat("--- Évszakos hőmérsékleti lefedettség ---\n")
print(as.data.frame(eredmeny_357a), row.names = FALSE)



# 358. lépés – Téli és tavaszi hőmérsékleti minták átfedése
# Cél: azonosítani azokat a háztartásokat, amelyek
# mindkét évszakban legalább 75%-os lefedettségűek.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Megfelelő lefedettségű téli háztartások
tel_358 <- haztartasi_357a %>%
  filter(
    season_year == 2018,
    season == "winter",
    coverage_ratio >= 0.75
  ) %>%
  pull(homeid)

# 2. Megfelelő lefedettségű tavaszi háztartások
tavasz_358 <- haztartasi_357a %>%
  filter(
    season_year == 2018,
    season == "spring",
    coverage_ratio >= 0.75
  ) %>%
  pull(homeid)

# 3. Közös háztartások
kozos_358 <- intersect(tel_358, tavasz_358)

cat("--- Téli és tavaszi hőmérsékleti minták ---\n")

cat("Téli háztartások:", length(tel_358), "\n")
cat("Tavaszi háztartások:", length(tavasz_358), "\n")
cat("Mindkét időszakban megfelelő:",
    length(kozos_358), "\n")

cat("\n--- Kapcsolat a korábbi téli mintával ---\n")

cat("Korábbi 154 háztartásból mindkét időszakban megfelelő:",
    length(intersect(
      kozos_358,
      winter_sample_75$homeid
    )),
    "\n")

cat("\nKorábbi téli mintán kívüli, mindkét időszakban megfelelő:",
    length(setdiff(
      kozos_358,
      winter_sample_75$homeid
    )),
    "\n")



# 359. lépés – Azonos szenzor télen és tavasszal
# Cél: azonos helyiségből származó, mindkét évszakban
# megfelelő lefedettségű hőmérsékleti mérések azonosítása.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)
library(tidyr)

# 1. A két vizsgált évszak kiválasztása
szenzorok_359 <- lefedettseg_357a %>%
  filter(
    season_year == 2018,
    season %in% c("winter", "spring")
  ) %>%
  group_by(homeid, roomid, season) %>%
  summarise(
    coverage_ratio = max(coverage_ratio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = season,
    values_from = coverage_ratio
  )

# 2. Mindkét évszakban legalább 75%-os lefedettség
megfelelo_szenzorok_359 <- szenzorok_359 %>%
  filter(
    !is.na(winter),
    !is.na(spring),
    winter >= 0.75,
    spring >= 0.75
  )

# 3. Háztartások száma
cat("--- Azonos szenzorral vizsgálható háztartások ---\n")

cat(
  "Mindkét évszakban megfelelő szenzorok:",
  nrow(megfelelo_szenzorok_359), "\n"
)

cat(
  "Egyedi háztartások:",
  n_distinct(megfelelo_szenzorok_359$homeid), "\n"
)

cat(
  "Korábbi téli mintában is szerepel:",
  sum(unique(megfelelo_szenzorok_359$homeid) %in%
        winter_sample_75$homeid), "\n"
)

# 4. Szenzorok száma háztartásonként
cat("\n--- Megfelelő szenzorok háztartásonként ---\n")

print(
  megfelelo_szenzorok_359 %>%
    count(homeid, name = "szenzorok_szama") %>%
    count(szenzorok_szama, name = "haztartasok")
)




# 360. lépés – A megfelelő szenzorok helyiségtípusának ellenőrzése
# Cél: megvizsgálni, hogy a téli–tavaszi összehasonlításban
# szereplő szenzorok milyen helyiségekhez tartoznak.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Szenzorok összekapcsolása a helyiségtípusokkal
helyisegek_360 <- megfelelo_szenzorok_359 %>%
  left_join(
    temperature_inventory %>%
      distinct(homeid, roomid, room_type),
    by = c("homeid", "roomid")
  )

# 2. Helyiségtípusok gyakorisága
cat("--- Megfelelő szenzorok helyiségtípusai ---\n")

print(
  helyisegek_360 %>%
    count(room_type, sort = TRUE)
)

# 3. Háztartások száma helyiségtípusonként
cat("\n--- Egyedi háztartások helyiségtípusonként ---\n")

print(
  helyisegek_360 %>%
    group_by(room_type) %>%
    summarise(
      haztartasok = n_distinct(homeid),
      .groups = "drop"
    ) %>%
    arrange(desc(haztartasok))
)

# 4. Hiányzó helyiségtípusok
cat("\n--- Hiányzó helyiségtípusok ---\n")

cat(
  "Hiányzó room_type értékű szenzorok:",
  sum(is.na(helyisegek_360$room_type)),
  "\n"
)

# 5. Első 10 megfigyelés
cat("\n--- Példák ---\n")

print(as.data.frame(head(helyisegek_360, 10)))


# 361. lépés – A téli és tavaszi adatok időhatárainak ellenőrzése
# Cél: ellenőrizni, hogy a korábbi lefedettségszámításban
# használt évszakhatárok megfelelnek-e az adatoknak.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Téli hőmérsékleti adatok
cat("--- Téli hőmérsékleti adatok ---\n")

print(
  winter_temperature_hourly %>%
    summarise(
      elso_meres = min(datetime, na.rm = TRUE),
      utolso_meres = max(datetime, na.rm = TRUE),
      haztartasok = n_distinct(homeid),
      megfigyelesek = n()
    )
)

# 2. Tavaszi hőmérsékleti adatok
cat("\n--- Tavaszi hőmérsékleti adatok ---\n")

print(
  spring_temperature_349 %>%
    summarise(
      elso_meres = min(datetime, na.rm = TRUE),
      utolso_meres = max(datetime, na.rm = TRUE),
      haztartasok = n_distinct(homeid),
      megfigyelesek = n()
    )
)

# 3. A livingroom_season_coverage téli és tavaszi óraszámai
cat("\n--- Évszakos óraszámok ellenőrzése ---\n")

print(
  livingroom_season_coverage %>%
    filter(
      season_year == 2018,
      season %in% c("winter", "spring")
    ) %>%
    group_by(season) %>%
    summarise(
      minimum_ora = min(n_hours),
      median_ora = median(n_hours),
      maximum_ora = max(n_hours),
      .groups = "drop"
    )
)





# 362. lépés – A közös hőmérsékleti minta ellenőrzése
# Cél: összevetni a 133 háztartást a már feldolgozott
# téli és tavaszi óránkénti idősorokkal.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. A 133 háztartás azonosítói
kozos_hazak_362 <- unique(megfelelo_szenzorok_359$homeid)

# 2. Feldolgozott téli és tavaszi háztartások
tel_hazak_362 <- unique(winter_temperature_hourly$homeid)
tavasz_hazak_362 <- unique(spring_temperature_349$homeid)

# 3. Átfedések
cat("--- A 133 háztartás elérhetősége ---\n")

cat(
  "Mindkét évszakban megfelelő lefedettség:",
  length(kozos_hazak_362), "\n"
)

cat(
  "Szerepel a feldolgozott téli idősorban:",
  sum(kozos_hazak_362 %in% tel_hazak_362), "\n"
)

cat(
  "Szerepel a feldolgozott tavaszi idősorban:",
  sum(kozos_hazak_362 %in% tavasz_hazak_362), "\n"
)

cat(
  "Mindkét feldolgozott idősorban szerepel:",
  sum(
    kozos_hazak_362 %in% tel_hazak_362 &
      kozos_hazak_362 %in% tavasz_hazak_362
  ), "\n"
)

# 4. A feldolgozott idősorokból hiányzó háztartások
cat("\n--- Hiányzó háztartások ---\n")

cat(
  "Téli idősorból hiányzik:",
  sum(!kozos_hazak_362 %in% tel_hazak_362), "\n"
)

cat(
  "Tavaszi idősorból hiányzik:",
  sum(!kozos_hazak_362 %in% tavasz_hazak_362), "\n"
)




# 363. lépés – A hiányzó háztartások azonosítása
# Cél: megvizsgálni a 133 potenciálisan megfelelő
# háztartás közül azokat, amelyek nem szerepelnek
# mindkét feldolgozott hőmérsékleti idősorban.
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Hiányzó háztartások listája
hianyzo_363 <- data.frame(
  homeid = kozos_hazak_362
) %>%
  mutate(
    van_teli_idosor = homeid %in% tel_hazak_362,
    van_tavaszi_idosor = homeid %in% tavasz_hazak_362
  ) %>%
  filter(
    !van_teli_idosor | !van_tavaszi_idosor
  )

# 2. Hozzákapcsoljuk a korábban számított lefedettséget
lefedettseg_363 <- haztartasi_357a %>%
  filter(
    season_year == 2018,
    season %in% c("winter", "spring")
  ) %>%
  select(homeid, season, coverage_ratio) %>%
  tidyr::pivot_wider(
    names_from = season,
    values_from = coverage_ratio,
    names_prefix = "lefedettseg_"
  )

hianyzo_363 <- hianyzo_363 %>%
  left_join(lefedettseg_363, by = "homeid") %>%
  arrange(homeid)

cat("--- Hiányzó háztartások és lefedettségük ---\n")

print(as.data.frame(hianyzo_363), row.names = FALSE)

cat("\n--- Hiányzások típusa ---\n")

print(
  hianyzo_363 %>%
    count(van_teli_idosor, van_tavaszi_idosor)
)



# 364. lépés – A hiányzó háztartások keresése
# a korábban feldolgozott hőmérsékleti állományokban
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

# 1. Meglévő hőmérsékleti állományok ellenőrzése
allomanyok_364 <- c(
  "winter_temperature",
  "winter_temperature_hourly",
  "spring_temperature_349",
  "spring_temperature_home_349",
  "temperature_coverage",
  "livingroom_season_coverage"
)

cat("--- Meglévő állományok ---\n")

print(
  data.frame(
    allomany = allomanyok_364,
    letezik = sapply(
      allomanyok_364,
      exists,
      inherits = TRUE
    )
  ),
  row.names = FALSE
)

# 2. A hiányzó háztartások előfordulása
elerhetoseg_364 <- hianyzo_363 %>%
  select(
    homeid,
    van_teli_idosor,
    van_tavaszi_idosor
  )

for (nev in allomanyok_364) {
  
  if (exists(nev, inherits = TRUE)) {
    
    adat <- get(nev)
    
    if ("homeid" %in% names(adat)) {
      
      elerhetoseg_364[[nev]] <-
        elerhetoseg_364$homeid %in% adat$homeid
      
    }
  }
}

cat("\n--- A 11 háztartás elérhetősége ---\n")

print(
  as.data.frame(elerhetoseg_364),
  row.names = FALSE
)



# 365. lépés – További hőmérsékleti állományok keresése
# Cél: megtalálni, hogy a hiányzó 11 háztartás
# tényleges hőmérsékleti értékei elérhetők-e
# más, korábban feldolgozott R-objektumokban.

library(dplyr)

# 1. Az összes adatkeret jellegű objektum neve
objektumok_365 <- ls(envir = .GlobalEnv)

# 2. Csak a hőmérsékleti értéket és háztartásazonosítót
# tartalmazó, adatkeret jellegű objektumokat vizsgáljuk
eredmeny_365 <- lapply(objektumok_365, function(nev) {
  
  adat <- get(nev, envir = .GlobalEnv)
  
  if (!is.data.frame(adat)) return(NULL)
  
  if (!"homeid" %in% names(adat)) return(NULL)
  
  homerseklet_oszlopok <- grep(
    "temp|temperature|homer",
    names(adat),
    ignore.case = TRUE,
    value = TRUE
  )
  
  if (length(homerseklet_oszlopok) == 0) return(NULL)
  
  data.frame(
    objektum = nev,
    sorok = nrow(adat),
    haztartasok = n_distinct(adat$homeid),
    hianyzo_11_bol = sum(
      hianyzo_363$homeid %in% adat$homeid
    ),
    homerseklet_valtozok = paste(
      homerseklet_oszlopok,
      collapse = ", "
    )
  )
})

eredmeny_365 <- bind_rows(eredmeny_365) %>%
  arrange(desc(hianyzo_11_bol), desc(sorok))

cat("--- Lehetséges hőmérsékleti adatállományok ---\n")

print(
  as.data.frame(eredmeny_365),
  row.names = FALSE
)


# 366. lépés – Korábban mentett hőmérsékleti fájlok keresése
# Cél: megállapítani, hogy léteznek-e olyan feldolgozott
# fájlok, amelyekből a hiányzó idősorok visszanyerhetők.
# Nem módosítunk és nem olvasunk be adatfájlokat.

# 1. Aktuális munkakönyvtár
cat("--- Munkakönyvtár ---\n")
print(getwd())

# 2. Feldolgozott fájlok keresése
fajlok_366 <- list.files(
  path = getwd(),
  pattern = "\\.(rds|rdata|rda|csv|parquet|fst)$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# 3. Hőmérséklethez vagy IDEAL-adatokhoz kapcsolódó fájlok
relevans_366 <- fajlok_366[
  grepl(
    "temp|temperature|living|spring|winter|ideal|sensor",
    fajlok_366,
    ignore.case = TRUE
  )
]

cat("\n--- Lehetséges feldolgozott adatfájlok ---\n")

if (length(relevans_366) == 0) {
  
  cat("Nem találtunk ilyen nevű feldolgozott fájlt.\n")
  
} else {
  
  info_366 <- file.info(relevans_366)
  
  eredmeny_366 <- data.frame(
    fajl = relevans_366,
    meret_MB = round(info_366$size / 1024^2, 2)
  )
  
  print(
    eredmeny_366[order(-eredmeny_366$meret_MB), ],
    row.names = FALSE
  )
}


# 367. lépés – A közös minta tényleges óránkénti lefedettsége
# Az eredeti adatokat nem módosítjuk.

library(dplyr)
library(tidyr)

# 1. Mindkét feldolgozott idősorban szereplő háztartások
hazak_367 <- intersect(
  kozos_hazak_362,
  intersect(tel_hazak_362, tavasz_hazak_362)
)

# 2. Téli lefedettség (90 nap = 2160 óra)
tel_367 <- winter_temperature_hourly %>%
  filter(homeid %in% hazak_367) %>%
  group_by(homeid) %>%
  summarise(
    teli_orak = n_distinct(datetime[!is.na(temperature_C)]),
    .groups = "drop"
  ) %>%
  mutate(teli_lefedettseg = teli_orak / 2160)

# 3. Tavaszi lefedettség (92 nap = 2208 óra)
tavasz_367 <- spring_temperature_349 %>%
  filter(homeid %in% hazak_367) %>%
  group_by(homeid) %>%
  summarise(
    tavaszi_orak = n_distinct(datetime[!is.na(temperature_C)]),
    .groups = "drop"
  ) %>%
  mutate(tavaszi_lefedettseg = tavaszi_orak / 2208)

# 4. Háztartások összekapcsolása
lefedettseg_367 <- tel_367 %>%
  inner_join(tavasz_367, by = "homeid")

cat("--- Tényleges lefedettség ---\n")

cat("Közös háztartások:", nrow(lefedettseg_367), "\n")

cat(
  "Mindkét évszakban legalább 75%:",
  sum(
    lefedettseg_367$teli_lefedettseg >= 0.75 &
      lefedettseg_367$tavaszi_lefedettseg >= 0.75
  ),
  "\n"
)

cat("\n--- Lefedettségi mutatók ---\n")

print(
  lefedettseg_367 %>%
    summarise(
      min_tel = min(teli_lefedettseg),
      median_tel = median(teli_lefedettseg),
      min_tavasz = min(tavaszi_lefedettseg),
      median_tavasz = median(tavaszi_lefedettseg)
    )
)

cat("\n--- Nem megfelelő lefedettségű háztartások ---\n")

print(
  lefedettseg_367 %>%
    filter(
      teli_lefedettseg < 0.75 |
        tavaszi_lefedettseg < 0.75
    )
)



# 368. lépés – Szenzorazonosság ellenőrzése
# Az eredeti adatokat nem módosítjuk.

library(dplyr)

cat("--- Feldolgozott idősorok oszlopai ---\n")

cat("\nTéli adatok:\n")
print(names(winter_temperature))

cat("\nTavaszi adatok:\n")
print(names(spring_temperature_349))

# A 122 háztartás megfelelő nappali szenzorai
kivalasztott_368 <- megfelelo_szenzorok_359 %>%
  filter(homeid %in% hazak_367) %>%
  distinct(homeid, roomid)

# A téli feldolgozott állomány szenzorai
teli_szenzorok_368 <- winter_temperature %>%
  filter(homeid %in% hazak_367) %>%
  distinct(homeid, roomid)

# Ellenőrzés
cat("\n--- Téli szenzorok egyezése ---\n")

cat(
  "Kiválasztott megfelelő szenzorok:",
  nrow(kivalasztott_368), "\n"
)

cat(
  "Téli idősorban szereplő szenzorok:",
  nrow(teli_szenzorok_368), "\n"
)

cat(
  "Mindkét állományban szereplő szenzorok:",
  nrow(inner_join(
    kivalasztott_368,
    teli_szenzorok_368,
    by = c("homeid", "roomid")
  )), "\n"
)

cat("\n--- Eltérő vagy további téli szenzorok ---\n")

print(
  anti_join(
    teli_szenzorok_368,
    kivalasztott_368,
    by = c("homeid", "roomid")
  ) %>%
    head(20)
)



# 369. lépés – Teljes survey-alapú téli adatleltár
library(dplyr)
library(tidyr)

# A teljes kérdőíves háztartásállomány
survey_hazak_369 <- survey_responses %>%
  distinct(homeid)

# Téli nappali / konyha-nappali hőmérsékleti lefedettség
teli_homerseklet_369 <- livingroom_season_coverage %>%
  filter(
    season_year == 2018,
    season == "winter"
  ) %>%
  group_by(homeid) %>%
  summarise(
    teli_szenzorok = n_distinct(roomid),
    legtobb_teli_ora = max(n_hours, na.rm = TRUE),
    .groups = "drop"
  )

# Korábban feldolgozott téli villamosenergia-adatok
# FIGYELEM: ez nem a teljes nyers szenzorállomány!
teli_aram_369 <- winter_electricity %>%
  group_by(homeid) %>%
  summarise(
    teli_aram_orak = n_distinct(
      datetime[!is.na(electricity_W)]
    ),
    .groups = "drop"
  )

# A 255 háztartásos leltár
leltar_369 <- survey_hazak_369 %>%
  left_join(teli_homerseklet_369, by = "homeid") %>%
  left_join(teli_aram_369, by = "homeid") %>%
  mutate(
    van_teli_homerseklet = !is.na(legtobb_teli_ora),
    van_feldolgozott_teli_aram = !is.na(teli_aram_orak)
  )

cat("--- Teljes survey-alapú téli adatleltár ---\n")

cat("Kérdőíves háztartások:",
    nrow(leltar_369), "\n")

cat("Téli nappali-hőmérsékleti adat:",
    sum(leltar_369$van_teli_homerseklet), "\n")

cat("Feldolgozott téli villamosenergia-adat:",
    sum(leltar_369$van_feldolgozott_teli_aram), "\n")

cat("Mindkettő rendelkezésre áll:",
    sum(leltar_369$van_teli_homerseklet &
          leltar_369$van_feldolgozott_teli_aram), "\n")

cat("\n--- Adatelérhetőségi csoportok ---\n")

print(
  leltar_369 %>%
    count(
      van_teli_homerseklet,
      van_feldolgozott_teli_aram
    )
)

cat("\n--- Téli hőmérsékleti óraszámok ---\n")

print(summary(leltar_369$legtobb_teli_ora))

cat("\n--- Feldolgozott téli áramórák ---\n")

print(summary(leltar_369$teli_aram_orak))



# 369/A. lépés – HomeID formátum javítása

library(dplyr)

# A kérdőíves azonosítók átalakítása
survey_hazak_369 <- survey_responses %>%
  transmute(
    homeid = paste0("home", as.integer(homeid))
  ) %>%
  distinct()

# A teljes téli adatleltár újbóli elkészítése
leltar_369 <- survey_hazak_369 %>%
  left_join(teli_homerseklet_369, by = "homeid") %>%
  left_join(teli_aram_369, by = "homeid") %>%
  mutate(
    van_teli_homerseklet = !is.na(legtobb_teli_ora),
    van_feldolgozott_teli_aram = !is.na(teli_aram_orak)
  )

cat("--- Teljes survey-alapú téli adatleltár ---\n")

cat("Kérdőíves háztartások:",
    nrow(leltar_369), "\n")

cat("Téli nappali-hőmérsékleti adat:",
    sum(leltar_369$van_teli_homerseklet), "\n")

cat("Feldolgozott téli villamosenergia-adat:",
    sum(leltar_369$van_feldolgozott_teli_aram), "\n")

cat("Mindkét típusú adat rendelkezésre áll:",
    sum(
      leltar_369$van_teli_homerseklet &
        leltar_369$van_feldolgozott_teli_aram
    ), "\n")

cat("\n--- Adatelérhetőségi csoportok ---\n")

print(
  leltar_369 %>%
    count(
      van_teli_homerseklet,
      van_feldolgozott_teli_aram
    )
)

cat("\n--- Téli hőmérsékleti óraszámok ---\n")
print(summary(leltar_369$legtobb_teli_ora))

cat("\n--- Feldolgozott téli áramórák ---\n")
print(summary(leltar_369$teli_aram_orak))




# 370. lépés – Teljes survey-változóleltár
library(dplyr)
library(tidyr)

# Azonosító egységesítése, az eredeti adatok módosítása nélkül
survey_370 <- survey_responses %>%
  mutate(homeid = paste0("home", as.integer(homeid)))

# Változónként: hány különböző háztartásban van válasz?
kitoltottseg_370 <- survey_370 %>%
  select(-homeid) %>%
  summarise(
    across(
      everything(),
      ~ n_distinct(survey_370$homeid[!is.na(.x)])
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "valtozo",
    values_to = "haztartasok"
  ) %>%
  mutate(
    arany_szazalek = round(
      100 * haztartasok / n_distinct(survey_370$homeid), 1
    )
  ) %>%
  arrange(desc(haztartasok), valtozo)

cat("--- Kérdőíves állomány ---\n")
cat("Válaszrekordok:", nrow(survey_370), "\n")
cat("Egyedi háztartások:", n_distinct(survey_370$homeid), "\n")
cat("Vizsgált változók:", nrow(kitoltottseg_370), "\n")

cat("\n--- Kitöltöttség megoszlása ---\n")
print(
  kitoltottseg_370 %>%
    mutate(
      lefedettseg = case_when(
        haztartasok >= 200 ~ "200–255",
        haztartasok >= 150 ~ "150–199",
        haztartasok >= 100 ~ "100–149",
        haztartasok >= 50  ~ "50–99",
        TRUE ~ "0–49"
      )
    ) %>%
    count(lefedettseg)
)

cat("\n--- A 60 legjobban kitöltött változó ---\n")
print(head(kitoltottseg_370, 60), n = 60)

cat("\n--- További változók száma ---\n")
cat(max(0, nrow(kitoltottseg_370) - 60), "\n")




# 371. lépés – Teljes kérdőíves változóleltár
library(dplyr)

valtozok_371 <- kitoltottseg_370 %>%
  mutate(
    tema = case_when(
      grepl(
        "income|finance|money|afford|depriv|benefit|employment",
        valtozo, ignore.case = TRUE
      ) ~ "1. Jövedelem és anyagi helyzet",
      
      grepl(
        "home|house|housing|room|heat|warm|cold|insul|boiler|rent|tenure",
        valtozo, ignore.case = TRUE
      ) ~ "2. Lakhatás és fűtés",
      
      grepl(
        "comfort|temp|humid|satisf|wellbeing",
        valtozo, ignore.case = TRUE
      ) ~ "3. Komfort és jóllét",
      
      grepl(
        "energy|electric|gas|appliance|save|spend",
        valtozo, ignore.case = TRUE
      ) ~ "4. Energiahasználat",
      
      TRUE ~ "5. Egyéb kérdőíves változók"
    )
  ) %>%
  arrange(tema, desc(haztartasok))

cat("--- Változók száma témacsoportonként ---\n")
print(valtozok_371 %>% count(tema))

cat("\n--- TELJES VÁLTOZÓLISTA ---\n")
print(
  valtozok_371 %>%
    select(tema, valtozo, haztartasok, arany_szazalek),
  n = Inf,
  width = Inf
)



# 372. lépés – Háztartási háttéradatok forrásainak keresése

library(dplyr)

objektumok_372 <- ls(envir = .GlobalEnv)

adatkeretek_372 <- objektumok_372[
  vapply(
    objektumok_372,
    function(x) is.data.frame(get(x, envir = .GlobalEnv)),
    logical(1)
  )
]

kulcsszavak_372 <- paste(
  c(
    "income", "finance", "salary", "benefit",
    "house", "home", "dwelling", "property",
    "building", "bedroom", "floor", "insul",
    "heating", "boiler", "fuel", "tenure",
    "resident", "occupant", "household",
    "age", "gender", "education", "employment"
  ),
  collapse = "|"
)

forrasok_372 <- lapply(adatkeretek_372, function(objnev) {
  
  adat <- get(objnev, envir = .GlobalEnv)
  
  talalat <- names(adat)[
    grepl(kulcsszavak_372, names(adat), ignore.case = TRUE)
  ]
  
  if (length(talalat) == 0) return(NULL)
  
  data.frame(
    objektum = objnev,
    sorok = nrow(adat),
    oszlopok = ncol(adat),
    talalatok_szama = length(talalat),
    relevans_oszlopok = paste(talalat, collapse = ", ")
  )
})

forrasok_372 <- bind_rows(forrasok_372) %>%
  arrange(desc(talalatok_szama), objektum)

cat("--- Lehetséges háztartási háttéradat-források ---\n")

print(
  forrasok_372,
  n = Inf,
  width = Inf
)



# 373. lépés – Háztartási háttéradatok forrásainak azonosítása

cat("--- A legtöbb releváns változót tartalmazó objektumok ---\n")

print(
  as.data.frame(
    head(forrasok_372, 15)
  ),
  row.names = FALSE,
  max = 15
)

cat("\n--- IDEAL dokumentáció szerinti adattáblák ---\n")

for (nev in c(
  "home", "person", "room",
  "survey_responses", "survey_responses_numeric"
)) {
  cat(
    nev, ": ",
    if (exists(nev, envir = .GlobalEnv))
      "BETÖLTVE"
    else
      "NINCS ilyen nevű R-objektum",
    "\n",
    sep = ""
  )
}



# 374. lépés – A person tábla szerkezete és releváns változói

cat("--- A person adattábla mérete ---\n")
print(dim(person))

cat("\n--- Azonosító változók ---\n")
print(
  names(person)[
    grepl("id|home", names(person), ignore.case = TRUE)
  ]
)

cat("\n--- Társadalmi-demográfiai változók ---\n")

relevans_374 <- names(person)[
  grepl(
    "age|sex|gender|educ|employ|work|job|income|occupation|retire",
    names(person),
    ignore.case = TRUE
  )
]

print(relevans_374)

cat("\n--- Az első három megfigyelés releváns adatai ---\n")

print(
  as.data.frame(
    head(person[, relevans_374, drop = FALSE], 3)
  ),
  row.names = FALSE
)



# 375. lépés – Személy- és háztartási adattáblák keresése

library(dplyr)

adatkeretek_375 <- ls(envir = .GlobalEnv)

adatkeretek_375 <- adatkeretek_375[
  vapply(
    adatkeretek_375,
    function(x) {
      is.data.frame(get(x, envir = .GlobalEnv))
    },
    logical(1)
  )
]

# Lehetséges személy- és háztartási adattáblák
jeloltek_375 <- adatkeretek_375[
  grepl(
    "person|people|individual|demog|socio|household|housing|building|metadata|survey|home_info",
    adatkeretek_375,
    ignore.case = TRUE
  )
]

eredmeny_375 <- data.frame(
  objektum = jeloltek_375,
  sorok = vapply(
    jeloltek_375,
    function(x) nrow(get(x, envir = .GlobalEnv)),
    integer(1)
  ),
  oszlopok = vapply(
    jeloltek_375,
    function(x) ncol(get(x, envir = .GlobalEnv)),
    integer(1)
  )
)

cat("--- Lehetséges személy- és háztartási adattáblák ---\n")

print(
  eredmeny_375[order(-eredmeny_375$oszlopok), ],
  row.names = FALSE
)

cat("\n--- A person objektum típusa ---\n")
print(typeof(person))

# 376. lépés – A home_metadata tartalmának ellenőrzése

library(dplyr)

cat("--- A home_metadata mérete ---\n")
print(dim(home_metadata))

cat("\n--- Változók neve és típusa ---\n")
print(
  data.frame(
    valtozo = names(home_metadata),
    tipus = vapply(home_metadata, function(x) class(x)[1], character(1)),
    nem_hianyzo = vapply(home_metadata, function(x) sum(!is.na(x)), integer(1))
  ),
  row.names = FALSE
)

cat("\n--- Az első három háztartás ---\n")
print(
  as.data.frame(head(home_metadata, 3)),
  row.names = FALSE
)

cat("\n--- Háztartásazonosítók ellenőrzése ---\n")
if ("homeid" %in% names(home_metadata)) {
  cat("Egyedi homeid-k:",
      n_distinct(home_metadata$homeid), "\n")
  cat("Hiányzó homeid-k:",
      sum(is.na(home_metadata$homeid)), "\n")
  print(head(home_metadata$homeid, 10))
}



# 377. lépés – A téli időszakkal átfedő háztartások

library(dplyr)

teli_idoszak_377 <- home_metadata %>%
  mutate(
    meres_kezdete = as.POSIXct(
      starttime,
      format = "%d/%m/%Y %H:%M",
      tz = "UTC"
    ),
    meres_vege = as.POSIXct(
      endtime,
      format = "%d/%m/%Y %H:%M",
      tz = "UTC"
    ),
    tel_kezdete = as.POSIXct("2017-12-01 00:00", tz = "UTC"),
    tel_vege = as.POSIXct("2018-03-01 00:00", tz = "UTC"),
    atfedes_kezdete = pmax(meres_kezdete, tel_kezdete),
    atfedes_vege = pmin(meres_vege, tel_vege),
    teli_atfedes_orak = pmax(
      0,
      as.numeric(difftime(
        atfedes_vege, atfedes_kezdete, units = "hours"
      ))
    ),
    van_teli_idoszaki_atfedes = teli_atfedes_orak > 0
  )

cat("--- Dátumok feldolgozhatósága ---\n")
cat("Hiányzó kezdődátum:",
    sum(is.na(teli_idoszak_377$meres_kezdete)), "\n")
cat("Hiányzó záródátum:",
    sum(is.na(teli_idoszak_377$meres_vege)), "\n")

cat("\n--- Téli mérési időszak ---\n")
print(
  teli_idoszak_377 %>%
    count(van_teli_idoszaki_atfedes)
)

cat("\n--- Lehetséges téli mérési órák ---\n")
print(summary(teli_idoszak_377$teli_atfedes_orak))

cat("\n--- Összevetés a tényleges hőmérsékleti adatokkal ---\n")
print(
  teli_idoszak_377 %>%
    select(homeid, van_teli_idoszaki_atfedes) %>%
    left_join(
      leltar_369 %>%
        select(homeid, van_teli_homerseklet),
      by = "homeid"
    ) %>%
    count(van_teli_idoszaki_atfedes, van_teli_homerseklet)
)


# 378. lépés – Téli nappalihőmérséklet-lefedettség

library(dplyr)

homerseklet_378 <- livingroom_season_coverage %>%
  filter(
    season == "winter",
    season_year == 2018
  ) %>%
  group_by(homeid) %>%
  summarise(
    mert_orak = max(n_hours, na.rm = TRUE),
    .groups = "drop"
  )

lefedettseg_378 <- teli_idoszak_377 %>%
  select(homeid, teli_atfedes_orak) %>%
  left_join(homerseklet_378, by = "homeid") %>%
  mutate(
    mert_orak = coalesce(mert_orak, 0),
    lefedettseg = if_else(
      teli_atfedes_orak > 0,
      100 * mert_orak / teli_atfedes_orak,
      NA_real_
    )
  )

cat("--- Tényleges mérési órák, ahol van adat ---\n")
print(summary(
  lefedettseg_378$mert_orak[lefedettseg_378$mert_orak > 0]
))

cat("\n--- Lefedettség a téli részvételi időszakhoz képest ---\n")
print(summary(
  lefedettseg_378$lefedettseg[
    lefedettseg_378$mert_orak > 0
  ]
))

cat("\n--- Lefedettségi kategóriák ---\n")
print(
  lefedettseg_378 %>%
    filter(mert_orak > 0) %>%
    mutate(
      kategoria = cut(
        lefedettseg,
        breaks = c(-Inf, 25, 50, 75, 90, 100, Inf),
        labels = c(
          "0–25%", "25–50%", "50–75%",
          "75–90%", "90–100%", "100% felett"
        )
      )
    ) %>%
    count(kategoria, .drop = FALSE)
)

cat("\n--- Ellenőrzés: 100% feletti lefedettség ---\n")
print(
  lefedettseg_378 %>%
    filter(lefedettseg > 100) %>%
    select(homeid, mert_orak, teli_atfedes_orak, lefedettseg)
)






# 379. lépés – Téli részvételi időtartam és lefedettség

library(dplyr)

idoszak_379 <- lefedettseg_378 %>%
  filter(mert_orak > 0) %>%
  mutate(
    reszveteli_napok = teli_atfedes_orak / 24,
    mert_napok = mert_orak / 24,
    idotartam_kategoria = case_when(
      reszveteli_napok < 30 ~ "30 nap alatt",
      reszveteli_napok < 60 ~ "30–59 nap",
      reszveteli_napok < 90 ~ "60–89 nap",
      TRUE ~ "Teljes 90 nap"
    )
  )

cat("--- Téli részvételi időtartam ---\n")
print(summary(idoszak_379$reszveteli_napok))

cat("\n--- Háztartások részvételi időtartam szerint ---\n")
print(
  idoszak_379 %>%
    count(idotartam_kategoria)
)

cat("\n--- Részvételi időtartam és adatlefedettség ---\n")
print(
  idoszak_379 %>%
    group_by(idotartam_kategoria) %>%
    summarise(
      haztartasok = n(),
      median_lefedettseg = round(median(lefedettseg), 1),
      median_mert_nap = round(median(mert_napok), 1),
      .groups = "drop"
    )
)

cat("\n--- 30 napnál rövidebb részvételű háztartások ---\n")
print(
  idoszak_379 %>%
    filter(reszveteli_napok < 30) %>%
    select(
      homeid, reszveteli_napok,
      mert_napok, lefedettseg
    ) %>%
    arrange(reszveteli_napok)
)




# 380. lépés – Téli időtartam és lefedettség kereszttáblája

library(dplyr)

minta_380 <- idoszak_379 %>%
  mutate(
    teljes_tel = if_else(
      reszveteli_napok >= 90,
      "Teljes 90 nap",
      "Részleges tél"
    ),
    lefedettseg_kategoria = case_when(
      lefedettseg < 50 ~ "50% alatt",
      lefedettseg < 75 ~ "50–75%",
      lefedettseg < 90 ~ "75–90%",
      TRUE ~ "Legalább 90%"
    )
  )

cat("--- Részvételi idő és lefedettség kereszttáblája ---\n")

print(
  minta_380 %>%
    count(teljes_tel, lefedettseg_kategoria) %>%
    tidyr::pivot_wider(
      names_from = lefedettseg_kategoria,
      values_from = n,
      values_fill = 0
    )
)

cat("\n--- Lehetséges mintaméretek ---\n")

print(
  minta_380 %>%
    group_by(teljes_tel) %>%
    summarise(
      osszes = n(),
      legalabb_75_szazalek = sum(lefedettseg >= 75),
      legalabb_90_szazalek = sum(lefedettseg >= 90),
      .groups = "drop"
    )
)

cat("\n--- Teljes téli részvételű háztartások tényleges mért napjai ---\n")

print(
  summary(
    minta_380$mert_napok[
      minta_380$teljes_tel == "Teljes 90 nap"
    ]
  )
)




# 381. lépés – A téli hőmérsékleti óraszámok felső határa

library(dplyr)

orak_381 <- livingroom_season_coverage %>%
  filter(
    season == "winter",
    season_year == 2018
  )

cat("--- A téli lefedettségi tábla oszlopai ---\n")
print(names(orak_381))

cat("\n--- Legnagyobb mért óraszámok gyakorisága ---\n")
print(
  orak_381 %>%
    count(n_hours, name = "rekordok") %>%
    arrange(desc(n_hours)) %>%
    head(20)
)

cat("\n--- Hány háztartás közelíti meg a maximumot? ---\n")
print(
  homerseklet_378 %>%
    summarise(
      legalabb_2000_ora = sum(mert_orak >= 2000),
      legalabb_2020_ora = sum(mert_orak >= 2020),
      pontosan_2023_ora = sum(mert_orak == 2023)
    )
)

cat("\n--- A 2023 órás háztartások ---\n")
print(
  homerseklet_378 %>%
    filter(mert_orak == 2023) %>%
    head(15)
)



# 382. lépés – Az órás hőmérsékleti adatok időbeli lefedettsége

library(dplyr)

datumok_382 <- winter_temperature_hourly %>%
  mutate(
    datum = as.Date(datetime, tz = "UTC")
  )

cat("--- Az órás állomány időhatárai ---\n")
print(range(datumok_382$datetime, na.rm = TRUE))

cat("\n--- Naponta hány háztartásnál van mérés? ---\n")

napi_382 <- datumok_382 %>%
  filter(!is.na(temperature_C)) %>%
  group_by(datum) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    meresi_rekordok = n(),
    .groups = "drop"
  ) %>%
  arrange(datum)

print(head(napi_382, 12))
print(tail(napi_382, 12))

cat("\n--- A méréssel rendelkező napok száma ---\n")
cat(n_distinct(napi_382$datum), "nap\n")

cat("\n--- Háztartások száma a fontos időpontokban ---\n")
print(
  napi_382 %>%
    filter(
      datum %in% as.Date(c(
        "2017-12-01", "2017-12-07",
        "2018-01-01", "2018-02-01",
        "2018-02-28"
      ))
    )
)




# 383. lépés – A két hőmérsékleti állomány összevetése

library(dplyr)

hazak_383 <- c("home114", "home157", "home163", "home206")

osszevetes_383 <- winter_temperature_hourly %>%
  filter(homeid %in% hazak_383) %>%
  group_by(homeid) %>%
  summarise(
    orak_feldolgozott = n_distinct(
      datetime[!is.na(temperature_C)]
    ),
    elso_meres = min(
      datetime[!is.na(temperature_C)],
      na.rm = TRUE
    ),
    utolso_meres = max(
      datetime[!is.na(temperature_C)],
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  full_join(
    homerseklet_378 %>%
      filter(homeid %in% hazak_383) %>%
      rename(orak_lefedettsegi_tabla = mert_orak),
    by = "homeid"
  ) %>%
  mutate(
    oraszam_kulonbseg =
      orak_feldolgozott - orak_lefedettsegi_tabla
  )

print(osszevetes_383, width = Inf)



# 384. lépés – A hiányzó órák időbeli egybeesése

library(dplyr)
library(tidyr)

teljes_orak_384 <- seq(
  from = as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
  to   = as.POSIXct("2018-02-28 23:00:00", tz = "UTC"),
  by = "hour"
)

meresek_384 <- winter_temperature_hourly %>%
  filter(
    homeid %in% hazak_383,
    !is.na(temperature_C)
  ) %>%
  distinct(homeid, datetime) %>%
  mutate(van_meres = TRUE)

hianyok_384 <- expand_grid(
  homeid = hazak_383,
  datetime = teljes_orak_384
) %>%
  left_join(
    meresek_384,
    by = c("homeid", "datetime")
  ) %>%
  mutate(van_meres = coalesce(van_meres, FALSE)) %>%
  group_by(datetime) %>%
  summarise(
    hianyzo_haztartasok = sum(!van_meres),
    .groups = "drop"
  )

cat("--- Hány háztartásnál hiányzik ugyanaz az óra? ---\n")
print(
  hianyok_384 %>%
    count(hianyzo_haztartasok)
)

cat("\n--- Mind a négy háztartásnál hiányzó órák száma ---\n")
cat(sum(hianyok_384$hianyzo_haztartasok == 4), "\n")

cat("\n--- Közösen hiányzó órák első 15 időpontja ---\n")
print(
  hianyok_384 %>%
    filter(hianyzo_haztartasok == 4) %>%
    head(15)
)



# 385. lépés – Közös hiányzó órák napszakos eloszlása

library(dplyr)

napszak_385 <- hianyok_384 %>%
  mutate(
    ora = as.integer(format(datetime, "%H", tz = "UTC")),
    kozos_hiany = hianyzo_haztartasok == 4
  ) %>%
  group_by(ora) %>%
  summarise(
    lehetseges_orak = n(),
    kozos_hianyzo_orak = sum(kozos_hiany),
    hiany_arany_szazalek =
      round(100 * kozos_hianyzo_orak / lehetseges_orak, 1),
    .groups = "drop"
  )

cat("--- Közös hiányok óránként ---\n")
print(napszak_385, n = 24)

cat("\n--- Összes közös hiányzó óra ---\n")
cat(sum(napszak_385$kozos_hianyzo_orak), "\n")

cat("\n--- A legtöbb közös hiánnyal érintett órák ---\n")
print(
  napszak_385 %>%
    arrange(desc(kozos_hianyzo_orak)) %>%
    head(10)
)



# 386. lépés – Napszakos hőmérsékleti profil

library(dplyr)

homerseklet_386 <- winter_temperature_hourly %>%
  filter(
    homeid %in% hazak_383,
    !is.na(temperature_C)
  ) %>%
  mutate(
    ora = as.integer(format(datetime, "%H", tz = "UTC"))
  ) %>%
  group_by(homeid, ora) %>%
  summarise(
    atlag_homerseklet = mean(temperature_C),
    mert_orak = n_distinct(datetime),
    .groups = "drop"
  )

cat("--- Óránkénti hőmérséklet és mérési gyakoriság ---\n")

print(
  homerseklet_386 %>%
    group_by(ora) %>%
    summarise(
      atlag_homerseklet = round(
        mean(atlag_homerseklet), 2
      ),
      atlagos_mert_orak = round(
        mean(mert_orak), 1
      ),
      .groups = "drop"
    ),
  n = 24
)

cat("\n--- Napszakos hőmérséklet-különbség háztartásonként ---\n")

print(
  homerseklet_386 %>%
    group_by(homeid) %>%
    summarise(
      ejszakai_atlag = round(
        mean(atlag_homerseklet[ora %in% 0:8]), 2
      ),
      nappali_atlag = round(
        mean(atlag_homerseklet[ora %in% 9:23]), 2
      ),
      kulonbseg = round(
        nappali_atlag - ejszakai_atlag, 2
      ),
      .groups = "drop"
    )
)


# 387. lépés – A téli mérési napok lefedettsége

library(dplyr)

napok_387 <- livingroom_season_coverage %>%
  filter(
    season == "winter",
    season_year == 2018
  ) %>%
  group_by(homeid) %>%
  summarise(
    mert_napok = max(n_days, na.rm = TRUE),
    mert_orak = max(n_hours, na.rm = TRUE),
    .groups = "drop"
  )

cat("--- A mért napok számának eloszlása ---\n")

print(
  napok_387 %>%
    summarise(
      haztartasok = n(),
      minimum = min(mert_napok),
      also_kvartilis = quantile(mert_napok, 0.25),
      median = median(mert_napok),
      felso_kvartilis = quantile(mert_napok, 0.75),
      maximum = max(mert_napok)
    )
)

cat("\n--- Háztartások a mérési napok száma szerint ---\n")

print(
  napok_387 %>%
    summarise(
      mind_a_90_napon = sum(mert_napok == 90),
      legalabb_80_napon = sum(mert_napok >= 80),
      legalabb_60_napon = sum(mert_napok >= 60),
      kevesebb_mint_60_napon = sum(mert_napok < 60)
    )
)

cat("\n--- A mérési napok gyakorisága ---\n")

print(
  napok_387 %>%
    count(mert_napok, name = "haztartasok") %>%
    arrange(desc(mert_napok)),
  n = Inf
)



# 388. lépés – A teljesebb villamosenergia-állomány feltérképezése

library(dplyr)

cat("--- Az állomány mérete ---\n")
print(dim(electricity_hourly_246))

cat("\n--- Az oszlopok nevei és típusai ---\n")
str(electricity_hourly_246)

cat("\n--- Háztartások száma ---\n")
print(n_distinct(electricity_hourly_246$homeid))

cat("\n--- Az első 5 rekord ---\n")
print(head(electricity_hourly_246, 5))



# 389. lépés – A két villamosenergia-állomány háztartásainak összevetése

library(dplyr)

hazak_389_a <- unique(electricity_hourly_246$homeid)
hazak_389_b <- unique(winter_electricity$homeid)

cat("--- Háztartások száma állományonként ---\n")
cat("electricity_hourly_246:", length(hazak_389_a), "\n")
cat("winter_electricity:", length(hazak_389_b), "\n")

cat("\n--- A két állomány átfedése ---\n")
cat("Mindkettőben szerepel:",
    length(intersect(hazak_389_a, hazak_389_b)), "\n")
cat("Csak electricity_hourly_246:",
    length(setdiff(hazak_389_a, hazak_389_b)), "\n")
cat("Csak winter_electricity:",
    length(setdiff(hazak_389_b, hazak_389_a)), "\n")

cat("\n--- Összes különböző háztartás ---\n")
cat(length(union(hazak_389_a, hazak_389_b)), "\n")

cat("\n--- Csak az egyik állományban szereplő háztartások ---\n")
print(list(
  csak_246 = sort(setdiff(hazak_389_a, hazak_389_b)),
  csak_winter = sort(setdiff(hazak_389_b, hazak_389_a))
))



# 390. lépés – Az eredeti villamosenergia-fájlok leltára

library(dplyr)

cat("--- A leltár mérete ---\n")
print(dim(main_sensor_coverage))

cat("\n--- Oszlopnevek és adattípusok ---\n")
str(main_sensor_coverage)

cat("\n--- Az első 10 rekord ---\n")
print(head(main_sensor_coverage, 10))



# 391. lépés – Nyers villamosenergia-fájlok elérhetősége

library(dplyr)

leltar_391 <- main_sensor_coverage %>%
  mutate(
    feldolgozott_teli_adat = homeid %in% winter_electricity$homeid
  )

cat("--- Villamosenergia-fájlok megléte ---\n")
print(
  leltar_391 %>%
    count(electricity, name = "haztartasok")
)

cat("\n--- Nyers fájl és feldolgozott téli adat összevetése ---\n")
print(
  leltar_391 %>%
    count(
      electricity,
      feldolgozott_teli_adat,
      name = "haztartasok"
    )
)

cat("\n--- Nyers fájllal rendelkező, de a 154-es mintából hiányzó háztartások ---\n")
print(
  leltar_391 %>%
    filter(
      electricity %in% TRUE,
      !feldolgozott_teli_adat
    ) %>%
    summarise(haztartasok = n())
)



# 392. lépés – Az eredeti villamosenergia-fájlok helye

cat("--- Aktuális munkakönyvtár ---\n")
print(getwd())

cat("\n--- Villamosenergia-fájlok keresése ---\n")

fajlok_392 <- list.files(
  path = getwd(),
  pattern = "electricity",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

cat("Talált fájlok száma:", length(fajlok_392), "\n")

cat("\n--- Első 20 találat ---\n")
print(head(fajlok_392, 20))

cat("\n--- Utolsó 10 találat ---\n")
print(tail(fajlok_392, 10))



# 393. lépés – Eredeti villamosenergia-fájl helyének azonosítása

kivalasztott_fajl_393 <- file.choose()

cat("--- Kiválasztott fájl ---\n")
print(kivalasztott_fajl_393)

cat("\n--- A fájl mappája ---\n")
print(dirname(kivalasztott_fajl_393))

cat("\n--- A mappában található fájlok száma ---\n")
print(length(list.files(dirname(kivalasztott_fajl_393))))




# 394. lépés – A fontos objektumok ellenőrzése

fontos_objektumok_394 <- c(
  "home_metadata",
  "survey_responses",
  "main_sensor_coverage",
  "winter_electricity",
  "electricity_hourly_246",
  "electricity_file_info",
  "electricity_home_hour_coverage",
  "leltar_391",
  "electricity_test_file"
)

print(
  data.frame(
    objektum = fontos_objektumok_394,
    elerheto = vapply(
      fontos_objektumok_394,
      exists,
      logical(1),
      envir = .GlobalEnv,
      inherits = FALSE
    )
  )
)



# 395. lépés – A meglévő villamosenergia-lefedettségi adatok

cat("--- Az állomány mérete ---\n")
print(dim(electricity_home_hour_coverage))

cat("\n--- Oszlopnevek és adattípusok ---\n")
str(electricity_home_hour_coverage)

cat("\n--- Első 10 rekord ---\n")
print(head(electricity_home_hour_coverage, 10))

cat("\n--- Háztartások száma ---\n")
print(length(unique(electricity_home_hour_coverage$homeid)))




# 396. lépés – Az eredeti villamosenergia-fájlok nyilvántartása

cat("--- Az állomány mérete ---\n")
print(dim(electricity_file_info))

cat("\n--- Oszlopnevek és adattípusok ---\n")
str(electricity_file_info)

cat("\n--- Első 10 rekord ---\n")
print(head(electricity_file_info, 10))

cat("\n--- A korábban azonosított fájl útvonala ---\n")
print(electricity_test_file)

cat("\n--- A fájl létezik? ---\n")
print(file.exists(electricity_test_file))



# 397. lépés – A nyers villamosenergia-fájlok ellenőrzése

library(dplyr)

fajlok_397 <- electricity_file_info %>%
  mutate(
    fajl_letezik = file.exists(file)
  )

cat("--- Eredeti villamosenergia-fájlok elérhetősége ---\n")

print(
  fajlok_397 %>%
    count(fajl_letezik, name = "haztartasok")
)

cat("\n--- Hiányzó fájlok, ha vannak ---\n")

print(
  fajlok_397 %>%
    filter(!fajl_letezik) %>%
    select(homeid, filename)
)


# 398. lépés – Egy eredeti villamosenergia-fájl ellenőrzése

cat("--- Vizsgált háztartás ---\n")
print(electricity_file_info$homeid[1])

cat("\n--- Fájl mérete MB-ban ---\n")
print(round(file.info(electricity_file_info$file[1])$size / 1024^2, 2))

cat("\n--- CSV fejléc és első négy adatsor ---\n")

kapcsolat_398 <- gzfile(
  electricity_file_info$file[1],
  open = "rt"
)

elso_sorok_398 <- readLines(
  kapcsolat_398,
  n = 5,
  warn = FALSE
)

close(kapcsolat_398)

print(elso_sorok_398)



# 399. lépés – Az órás villamosenergia-fájlok leltára

library(dplyr)

oras_mappa_399 <- dirname(electricity_test_file)

oras_fajlok_399 <- list.files(
  path = oras_mappa_399,
  pattern = "electric-mains.*\\.csv\\.gz$",
  full.names = TRUE,
  ignore.case = TRUE
)

oras_leltar_399 <- tibble(
  file = oras_fajlok_399,
  filename = basename(oras_fajlok_399),
  homeid = sub("_.*", "", basename(oras_fajlok_399))
)

cat("--- Az órás adatok mappája ---\n")
print(oras_mappa_399)

cat("\n--- Villamosenergia-fájlok száma ---\n")
print(nrow(oras_leltar_399))

cat("\n--- Különböző háztartások száma ---\n")
print(n_distinct(oras_leltar_399$homeid))

cat("\n--- Eredeti és órás fájlok összevetése ---\n")
print(
  tibble(
    mutato = c(
      "Eredeti villamosenergia-fájllal",
      "Órás villamosenergia-fájllal",
      "Eredeti fájllal, de órás fájl nélkül"
    ),
    haztartasok = c(
      n_distinct(electricity_file_info$homeid),
      n_distinct(oras_leltar_399$homeid),
      length(setdiff(
        electricity_file_info$homeid,
        oras_leltar_399$homeid
      ))
    )
  )
)

cat("\n--- Első 5 órás fájl ---\n")
print(head(oras_leltar_399 %>% select(homeid, filename), 5))


# 400. lépés – Az órás villamosenergia-adatok formátuma

cat("--- Vizsgált háztartás ---\n")
print(oras_leltar_399$homeid[1])

cat("\n--- Órás fájl mérete MB-ban ---\n")
print(round(file.info(oras_leltar_399$file[1])$size / 1024^2, 3))

cat("\n--- Első 10 sor ---\n")

kapcsolat_400 <- gzfile(
  oras_leltar_399$file[1],
  open = "rt"
)

elso_sorok_400 <- readLines(
  kapcsolat_400,
  n = 10,
  warn = FALSE
)

close(kapcsolat_400)

print(elso_sorok_400)




# 401. lépés – Téli mérési lefedettség mind a 254 háztartásra

library(dplyr)

tel_kezdete_401 <- as.Date("2017-12-01")
tel_vege_401 <- as.Date("2018-02-28")

lefedettseg_401 <- lapply(seq_len(nrow(oras_leltar_399)), function(i) {
  
  adat <- read.csv(
    gzfile(oras_leltar_399$file[i]),
    header = FALSE,
    col.names = c("idopont", "ertek"),
    colClasses = c("character", "numeric")
  )
  
  nap <- as.Date(substr(adat$idopont, 1, 10))
  
  ervenyes <- !is.na(nap) &
    nap >= tel_kezdete_401 &
    nap <= tel_vege_401 &
    is.finite(adat$ertek)
  
  teli_idopontok <- unique(adat$idopont[ervenyes])
  
  data.frame(
    homeid = oras_leltar_399$homeid[i],
    mert_napok = length(unique(substr(teli_idopontok, 1, 10))),
    mert_orak = length(teli_idopontok)
  )
}) %>%
  bind_rows() %>%
  mutate(
    napi_lefedettseg = mert_napok / 90,
    oras_lefedettseg = mert_orak / 2160
  )

cat("--- Háztartások száma ---\n")
print(nrow(lefedettseg_401))

cat("\n--- Téli mérési lefedettség ---\n")
print(
  lefedettseg_401 %>%
    summarise(
      legalabb_1_nap = sum(mert_napok >= 1),
      legalabb_60_nap = sum(mert_napok >= 60),
      legalabb_80_nap = sum(mert_napok >= 80),
      mind_90_nap = sum(mert_napok == 90),
      legalabb_90_szazalek_ora = sum(oras_lefedettseg >= 0.90),
      teljes_2160_ora = sum(mert_orak == 2160)
    )
)

cat("\n--- Mérési napok eloszlása ---\n")
print(summary(lefedettseg_401$mert_napok))

cat("\n--- Mérési órák eloszlása ---\n")
print(summary(lefedettseg_401$mert_orak))



# 402. lépés – Lefedettségi küszöbök összehasonlítása

library(dplyr)

kuszobok_402 <- c(0, 25, 50, 60, 70, 75, 80, 85, 90)

eredmeny_402 <- data.frame(
  minimum_oras_lefedettseg = kuszobok_402,
  haztartasok = sapply(kuszobok_402, function(k) {
    sum(lefedettseg_401$oras_lefedettseg >= k / 100 &
          lefedettseg_401$mert_orak > 0)
  })
)

cat("--- Órás lefedettségi küszöbök ---\n")
print(eredmeny_402)

cat("\n--- Háztartások órás lefedettségi kategóriák szerint ---\n")

print(
  lefedettseg_401 %>%
    mutate(
      kategoria = cut(
        oras_lefedettseg * 100,
        breaks = c(-Inf, 0, 25, 50, 75, 85, 90, 95, Inf),
        labels = c(
          "0%",
          "0–25%",
          "25–50%",
          "50–75%",
          "75–85%",
          "85–90%",
          "90–95%",
          "95% felett"
        )
      )
    ) %>%
    count(kategoria, name = "haztartasok")
)



# 403. lépés – Közös hiányzó órák vizsgálata

library(dplyr)

jo_hazak_403 <- lefedettseg_401 %>%
  filter(oras_lefedettseg >= 0.90) %>%
  pull(homeid)

teli_orak_403 <- seq(
  as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
  as.POSIXct("2018-02-28 23:00:00", tz = "UTC"),
  by = "hour"
)

orak_szoveg_403 <- format(
  teli_orak_403,
  "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

orankenti_hazak_403 <- integer(length(orak_szoveg_403))

for (i in which(oras_leltar_399$homeid %in% jo_hazak_403)) {
  
  adat <- read.csv(
    gzfile(oras_leltar_399$file[i]),
    header = FALSE,
    col.names = c("idopont", "ertek"),
    colClasses = c("character", "numeric")
  )
  
  idopontok <- unique(
    adat$idopont[is.finite(adat$ertek)]
  )
  
  orankenti_hazak_403 <- orankenti_hazak_403 +
    as.integer(orak_szoveg_403 %in% idopontok)
}

kozos_hianyok_403 <- data.frame(
  idopont = orak_szoveg_403,
  mert_haztartasok = orankenti_hazak_403
)

cat("--- Vizsgált háztartások ---\n")
print(length(jo_hazak_403))

cat("\n--- Órák száma lefedettség szerint ---\n")
print(
  kozos_hianyok_403 %>%
    summarise(
      egy_haznal_sincs_meres = sum(mert_haztartasok == 0),
      minden_haznal_van_meres =
        sum(mert_haztartasok == length(jo_hazak_403)),
      reszlegesen_lefedett_orak =
        sum(mert_haztartasok > 0 &
              mert_haztartasok < length(jo_hazak_403))
    )
)

cat("\n--- A legkevésbé lefedett 15 óra ---\n")
print(
  kozos_hianyok_403 %>%
    arrange(mert_haztartasok) %>%
    head(15)
)



# 404. lépés – Korrigált lefedettségi küszöbök

library(dplyr)

kuszobok_404 <- c(50, 60, 65, 70, 75, 80, 85, 90)

eredmeny_404 <- data.frame(
  minimum_lefedettseg = kuszobok_404,
  eredeti_2160_ora = sapply(kuszobok_404, function(k) {
    sum(lefedettseg_401$mert_orak / 2160 >= k / 100)
  }),
  korrigalt_2031_ora = sapply(kuszobok_404, function(k) {
    sum(lefedettseg_401$mert_orak / 2031 >= k / 100)
  })
)

eredmeny_404 <- eredmeny_404 %>%
  mutate(
    tobblet_haztartas = korrigalt_2031_ora - eredeti_2160_ora
  )

print(eredmeny_404)


# 405. lépés – Havi villamosenergia-lefedettség

library(dplyr)

havi_lefedettseg_405 <- bind_rows(
  lapply(seq_len(nrow(oras_leltar_399)), function(i) {
    
    adat <- read.csv(
      gzfile(oras_leltar_399$file[i]),
      header = FALSE,
      col.names = c("idopont", "ertek"),
      colClasses = c("character", "numeric")
    )
    
    adat <- adat[
      is.finite(adat$ertek) &
        substr(adat$idopont, 1, 7) %in%
        c("2017-12", "2018-01", "2018-02"),
    ]
    
    honap <- substr(unique(adat$idopont), 1, 7)
    
    data.frame(
      homeid = oras_leltar_399$homeid[i],
      december = sum(honap == "2017-12"),
      januar = sum(honap == "2018-01"),
      februar = sum(honap == "2018-02")
    )
  })
) %>%
  mutate(
    december_arany = december / 744,
    januar_arany = januar / 744,
    februar_arany = februar / 672
  ) %>%
  left_join(
    lefedettseg_401 %>%
      select(homeid, oras_lefedettseg),
    by = "homeid"
  )

cat("--- Havi lefedettség a legalább 70%-os mintában ---\n")

print(
  havi_lefedettseg_405 %>%
    filter(oras_lefedettseg >= 0.70) %>%
    summarise(
      haztartasok = n(),
      mindharom_honapban_van_meres =
        sum(december > 0 & januar > 0 & februar > 0),
      mindharom_honap_legalabb_50_szazalek =
        sum(december_arany >= 0.50 &
              januar_arany >= 0.50 &
              februar_arany >= 0.50),
      mindharom_honap_legalabb_70_szazalek =
        sum(december_arany >= 0.70 &
              januar_arany >= 0.70 &
              februar_arany >= 0.70)
    )
)

cat("\n--- Havi lefedettség eloszlása ---\n")

print(
  havi_lefedettseg_405 %>%
    filter(oras_lefedettseg >= 0.70) %>%
    select(december_arany, januar_arany, februar_arany) %>%
    summary()
)


# 406. lépés – Téli kezdő- és végpont ellenőrzése

library(dplyr)

vegpontok_406 <- bind_rows(
  lapply(seq_len(nrow(oras_leltar_399)), function(i) {
    
    adat <- read.csv(
      gzfile(oras_leltar_399$file[i]),
      header = FALSE,
      col.names = c("idopont", "ertek"),
      colClasses = c("character", "numeric")
    )
    
    ervenyes_idopontok <- adat$idopont[
      is.finite(adat$ertek)
    ]
    
    data.frame(
      homeid = oras_leltar_399$homeid[i],
      kezdeti_meres = any(
        substr(ervenyes_idopontok, 1, 10) == "2017-12-01"
      ),
      vegso_meres = any(
        substr(ervenyes_idopontok, 1, 10) == "2018-02-28"
      )
    )
  })
) %>%
  left_join(
    lefedettseg_401 %>%
      select(homeid, mert_napok, mert_orak),
    by = "homeid"
  )

cat("--- Kezdő- és végpont szerinti háztartások ---\n")

print(
  vegpontok_406 %>%
    count(kezdeti_meres, vegso_meres, name = "haztartasok")
)

cat("\n--- Mindkét végponton mérő háztartások ---\n")

print(
  vegpontok_406 %>%
    filter(kezdeti_meres, vegso_meres) %>%
    summarise(
      haztartasok = n(),
      minimum_mert_nap = min(mert_napok),
      median_mert_nap = median(mert_napok),
      maximum_mert_nap = max(mert_napok)
    )
)



# 407. lépés – A 155 háztartás hiányzó téli napjai

library(dplyr)

hianyok_407 <- vegpontok_406 %>%
  filter(kezdeti_meres, vegso_meres) %>%
  mutate(
    hianyzo_napok = 90 - mert_napok,
    hianykategoria = case_when(
      hianyzo_napok == 0 ~ "0 nap",
      hianyzo_napok <= 2 ~ "1–2 nap",
      hianyzo_napok <= 5 ~ "3–5 nap",
      hianyzo_napok <= 10 ~ "6–10 nap",
      hianyzo_napok <= 20 ~ "11–20 nap",
      TRUE ~ "20 nap felett"
    )
  )

cat("--- Hiányzó napok szerinti megoszlás ---\n")

print(
  hianyok_407 %>%
    count(hianykategoria, name = "haztartasok")
)

cat("\n--- Összesített adatok ---\n")

print(
  hianyok_407 %>%
    summarise(
      haztartasok = n(),
      teljes_90_napos = sum(hianyzo_napok == 0),
      legfeljebb_2_nap_hianyzik = sum(hianyzo_napok <= 2),
      legfeljebb_5_nap_hianyzik = sum(hianyzo_napok <= 5),
      legfeljebb_10_nap_hianyzik = sum(hianyzo_napok <= 10)
    )
)




# 408. lépés – Az eredeti 154 háztartás visszakeresése

cat("--- Objektum létezik? ---\n")
print(exists("winter_electricity"))

if (exists("winter_electricity")) {
  
  cat("\n--- Objektum mérete ---\n")
  print(dim(winter_electricity))
  
  cat("\n--- Változónevek ---\n")
  print(names(winter_electricity))
  
  cat("\n--- Egyedi háztartások száma ---\n")
  if ("homeid" %in% names(winter_electricity)) {
    print(length(unique(winter_electricity$homeid)))
  }
  
  cat("\n--- Első három sor ---\n")
  print(head(winter_electricity, 3))
}




# 409. lépés – Az eredeti minta rögzítése és gyors ellenőrzése

library(dplyr)

eredeti_hazak_409 <- sort(unique(winter_electricity$homeid))

teli_adatok_409 <- winter_electricity %>%
  filter(
    datetime >= as.POSIXct("2017-12-01 00:00:00",
                           tz = attr(datetime, "tzone")),
    datetime < as.POSIXct("2018-03-01 00:00:00",
                          tz = attr(datetime, "tzone"))
  )

cat("--- Rögzített háztartások ---\n")
print(length(eredeti_hazak_409))

cat("\n--- Téli adatok ellenőrzése ---\n")
print(
  teli_adatok_409 %>%
    summarise(
      sorok = n(),
      haztartasok = n_distinct(homeid),
      elso_idopont = min(datetime),
      utolso_idopont = max(datetime),
      hianyzo_fogyasztas = sum(!is.finite(electricity_W)),
      duplikalt_haztartas_orak =
        n() - n_distinct(homeid, datetime)
    )
)

cat("\n--- Háztartásonkénti óraszám ---\n")
print(
  teli_adatok_409 %>%
    count(homeid, name = "oraszam") %>%
    summarise(
      minimum = min(oraszam),
      median = median(oraszam),
      maximum = max(oraszam)
    )
)





# 410. lépés – Fogyasztási alapmutatók, 154 háztartás

library(dplyr)

fogyasztasi_mutatok_410 <- teli_adatok_409 %>%
  group_by(homeid, datetime) %>%
  summarise(
    electricity_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  group_by(homeid) %>%
  summarise(
    mert_orak = n(),
    atlag_W = mean(electricity_W),
    alapfogyasztas_W = as.numeric(
      quantile(electricity_W, 0.10)
    ),
    csucsfogyasztas_W = as.numeric(
      quantile(electricity_W, 0.95)
    ),
    ingadozas_W = sd(electricity_W),
    .groups = "drop"
  )

cat("--- Háztartások száma ---\n")
print(nrow(fogyasztasi_mutatok_410))

cat("\n--- Fogyasztási mutatók összefoglalása ---\n")
print(summary(
  fogyasztasi_mutatok_410 %>%
    select(-homeid)
))

cat("\n--- Első 6 háztartás ---\n")
print(head(fogyasztasi_mutatok_410))




# 411. lépés – Reggeli és esti fogyasztási mintázatok

library(dplyr)

napszakos_mutatok_411 <- teli_adatok_409 %>%
  group_by(homeid, datetime) %>%
  summarise(
    electricity_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  mutate(
    ora = as.integer(format(datetime, "%H")),
    napszak = case_when(
      ora >= 6 & ora <= 9 ~ "reggel",
      ora >= 18 & ora <= 21 ~ "este",
      TRUE ~ "egyeb"
    )
  ) %>%
  group_by(homeid) %>%
  summarise(
    reggeli_atlag_W = mean(
      electricity_W[napszak == "reggel"]
    ),
    esti_atlag_W = mean(
      electricity_W[napszak == "este"]
    ),
    .groups = "drop"
  ) %>%
  left_join(
    fogyasztasi_mutatok_410 %>%
      select(homeid, atlag_W),
    by = "homeid"
  ) %>%
  mutate(
    reggeli_arany = reggeli_atlag_W / atlag_W,
    esti_arany = esti_atlag_W / atlag_W,
    esti_reggeli_kulonbseg =
      esti_arany - reggeli_arany
  )

cat("--- Háztartások száma ---\n")
print(nrow(napszakos_mutatok_411))

cat("\n--- Reggeli és esti fogyasztási mutatók ---\n")
print(
  summary(
    napszakos_mutatok_411 %>%
      select(
        reggeli_atlag_W,
        esti_atlag_W,
        reggeli_arany,
        esti_arany,
        esti_reggeli_kulonbseg
      )
  )
)

cat("\n--- Első hat háztartás ---\n")
print(head(napszakos_mutatok_411))



# 412. lépés – Hétvégi és hétköznapi fogyasztás

library(dplyr)

hetvegi_mutatok_412 <- teli_adatok_409 %>%
  group_by(homeid, datetime) %>%
  summarise(
    electricity_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  mutate(
    het_napja = as.POSIXlt(datetime)$wday,
    hetvege = het_napja %in% c(0, 6)
  ) %>%
  group_by(homeid) %>%
  summarise(
    hetkoznap_atlag_W = mean(electricity_W[!hetvege]),
    hetvege_atlag_W = mean(electricity_W[hetvege]),
    hetkoznap_orak = sum(!hetvege),
    hetvege_orak = sum(hetvege),
    .groups = "drop"
  ) %>%
  mutate(
    hetvegi_kulonbseg_W =
      hetvege_atlag_W - hetkoznap_atlag_W,
    hetvegi_kulonbseg_arany =
      hetvege_atlag_W / hetkoznap_atlag_W - 1
  )

cat("--- Háztartások száma ---\n")
print(nrow(hetvegi_mutatok_412))

cat("\n--- Hétvégi és hétköznapi fogyasztás ---\n")
print(
  summary(
    hetvegi_mutatok_412 %>%
      select(
        hetkoznap_atlag_W,
        hetvege_atlag_W,
        hetvegi_kulonbseg_W,
        hetvegi_kulonbseg_arany
      )
  )
)

cat("\n--- Hétvégén többet és kevesebbet fogyasztók ---\n")
print(
  hetvegi_mutatok_412 %>%
    summarise(
      hetvegen_tobb = sum(hetvegi_kulonbseg_W > 0),
      hetvegen_kevesebb = sum(hetvegi_kulonbseg_W < 0),
      azonos = sum(hetvegi_kulonbseg_W == 0)
    )
)



# 413. lépés – Hétvégi–hétköznapi napszakos eltolódás

library(dplyr)
library(tidyr)

napszakos_eltolodas_413 <- teli_adatok_409 %>%
  group_by(homeid, datetime) %>%
  summarise(
    electricity_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  mutate(
    ora = as.integer(format(datetime, "%H")),
    hetvege = as.POSIXlt(datetime)$wday %in% c(0, 6),
    napszak = case_when(
      ora >= 6 & ora <= 9 ~ "reggel",
      ora >= 18 & ora <= 21 ~ "este",
      TRUE ~ "egyeb"
    )
  ) %>%
  filter(napszak != "egyeb") %>%
  group_by(homeid, hetvege, napszak) %>%
  summarise(
    atlag_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  mutate(
    tipus = paste0(
      ifelse(hetvege, "hetvege_", "hetkoznap_"),
      napszak
    )
  ) %>%
  select(homeid, tipus, atlag_W) %>%
  pivot_wider(
    names_from = tipus,
    values_from = atlag_W
  ) %>%
  left_join(
    fogyasztasi_mutatok_410 %>%
      select(homeid, teli_atlag_W = atlag_W),
    by = "homeid"
  ) %>%
  mutate(
    reggeli_valtozas_arany =
      (hetvege_reggel - hetkoznap_reggel) / teli_atlag_W,
    esti_valtozas_arany =
      (hetvege_este - hetkoznap_este) / teli_atlag_W,
    napszakos_eltolodas =
      esti_valtozas_arany - reggeli_valtozas_arany
  )

cat("--- Háztartások száma ---\n")
print(nrow(napszakos_eltolodas_413))

cat("\n--- Napszakos változások összefoglalása ---\n")
print(
  summary(
    napszakos_eltolodas_413 %>%
      select(
        reggeli_valtozas_arany,
        esti_valtozas_arany,
        napszakos_eltolodas
      )
  )
)

cat("\n--- Eltolódás iránya ---\n")
print(
  napszakos_eltolodas_413 %>%
    summarise(
      esti_iranyba = sum(napszakos_eltolodas > 0, na.rm = TRUE),
      reggeli_iranyba = sum(napszakos_eltolodas < 0, na.rm = TRUE),
      hianyzo = sum(is.na(napszakos_eltolodas))
    )
)





# 414. lépés – Korábban létrehozott objektumok keresése

objektumok_414 <- ls(envir = .GlobalEnv)

jeloltek_414 <- grep(
  "profil|hour|ora|base|alap|percent|peak|csucs|kiugr|spike",
  objektumok_414,
  value = TRUE,
  ignore.case = TRUE
)

cat("--- Lehetséges korábbi objektumok ---\n")
print(jeloltek_414)

cat("\n--- Objektumok mérete és típusa ---\n")
print(
  data.frame(
    objektum = jeloltek_414,
    osztaly = sapply(
      jeloltek_414,
      function(x) paste(class(get(x)), collapse = ", ")
    ),
    sorok = sapply(
      jeloltek_414,
      function(x) {
        obj <- get(x)
        if (is.data.frame(obj)) nrow(obj) else NA_integer_
      }
    )
  ),
  row.names = FALSE
)




# 415. lépés – Korábbi 24 órás profilok ellenőrzése

cat("--- Eredeti órás profil ---\n")
print(names(winter_hourly_profiles))
print(head(winter_hourly_profiles, 4))
print(dim(winter_hourly_profiles))

cat("\n--- Normalizált órás profil ---\n")
print(names(winter_profiles_normalized))
print(head(winter_profiles_normalized, 4))
print(dim(winter_profiles_normalized))

cat("\n--- Standardizált profilmátrix ---\n")
print(dim(profile_scaled))
print(head(profile_scaled[, 1:min(5, ncol(profile_scaled))]))

cat("\n--- Háztartások ellenőrzése ---\n")
print(
  length(unique(winter_hourly_profiles$homeid))
)
print(
  setequal(
    unique(winter_hourly_profiles$homeid),
    eredeti_hazak_409
  )
)

# 416. lépés – Korábbi fogyasztási mutatók keresése

library(dplyr)

tablak_416 <- mget(
  ls(envir = .GlobalEnv),
  envir = .GlobalEnv
)

tablak_416 <- tablak_416[
  vapply(tablak_416, is.data.frame, logical(1))
]

talalatok_416 <- lapply(names(tablak_416), function(nev) {
  oszlopok <- names(tablak_416[[nev]])
  
  keresett <- grep(
    "base|alap|percent|quant|peak|csucs|spike|kiugr|load|volatil|weekday|weekend|hetkoz|hetveg",
    oszlopok,
    value = TRUE,
    ignore.case = TRUE
  )
  
  if (length(keresett) == 0) return(NULL)
  
  data.frame(
    objektum = nev,
    sorok = nrow(tablak_416[[nev]]),
    talalt_oszlopok = paste(keresett, collapse = ", ")
  )
})

talalatok_416 <- bind_rows(talalatok_416)

print(talalatok_416, row.names = FALSE, width = Inf)


# 417. lépés – A 416. lépés eredményének megjelenítése

cat("--- Találatok száma ---\n")
print(nrow(talalatok_416))

cat("\n--- Megtalált objektumok és változók ---\n")
print(
  as.data.frame(talalatok_416),
  row.names = FALSE,
  right = FALSE
)




# 418. lépés – A korábbi klaszterezési adattábla áttekintése

cat("--- Korábbi klaszterezési változók ---\n")
print(names(winter_cluster_features))

cat("\n--- Adattábla mérete ---\n")
print(dim(winter_cluster_features))

cat("\n--- Első hat háztartás ---\n")
print(
  as.data.frame(head(winter_cluster_features)),
  row.names = FALSE
)

cat("\n--- Egyezés az eredeti 154 háztartással ---\n")
print(
  setequal(
    winter_cluster_features$homeid,
    eredeti_hazak_409
  )
)





# 419. lépés – Hétköznapi alapfogyasztás és magas terhelésű órák

library(dplyr)

kiegeszito_mutatok_419 <- teli_adatok_409 %>%
  group_by(homeid, datetime) %>%
  summarise(
    electricity_W = mean(electricity_W),
    .groups = "drop"
  ) %>%
  mutate(
    hetvege = as.POSIXlt(datetime)$wday %in% c(0, 6)
  ) %>%
  left_join(
    fogyasztasi_mutatok_410 %>%
      select(homeid, csucsfogyasztas_W),
    by = "homeid"
  ) %>%
  group_by(homeid) %>%
  summarise(
    hetkoznapi_alap_W = as.numeric(
      quantile(electricity_W[!hetvege], 0.10)
    ),
    magas_terhelesu_orak = sum(
      electricity_W > csucsfogyasztas_W
    ),
    magas_terhelesu_orak_aranya = mean(
      electricity_W > csucsfogyasztas_W
    ),
    .groups = "drop"
  )

cat("--- Háztartások száma ---\n")
print(nrow(kiegeszito_mutatok_419))

cat("\n--- Kiegészítő mutatók ---\n")
print(summary(kiegeszito_mutatok_419 %>% select(-homeid)))

cat("\n--- Hiányzó értékek ---\n")
print(colSums(is.na(kiegeszito_mutatok_419)))




# 420. lépés – Klaszterezési jelöltváltozók

library(dplyr)

klaszter_jeloltek_420 <- fogyasztasi_mutatok_410 %>%
  select(
    homeid,
    atlag_W,
    csucsfogyasztas_W,
    ingadozas_W
  ) %>%
  left_join(
    kiegeszito_mutatok_419 %>%
      select(homeid, hetkoznapi_alap_W),
    by = "homeid"
  ) %>%
  left_join(
    winter_cluster_features %>%
      select(homeid, cv_W),
    by = "homeid"
  ) %>%
  left_join(
    napszakos_mutatok_411 %>%
      select(homeid, esti_reggeli_kulonbseg),
    by = "homeid"
  ) %>%
  left_join(
    hetvegi_mutatok_412 %>%
      select(homeid, hetvegi_kulonbseg_arany),
    by = "homeid"
  ) %>%
  left_join(
    napszakos_eltolodas_413 %>%
      select(homeid, napszakos_eltolodas),
    by = "homeid"
  )

cat("--- Méret és háztartások ---\n")
print(dim(klaszter_jeloltek_420))
print(n_distinct(klaszter_jeloltek_420$homeid))

cat("\n--- Hiányzó vagy nem véges értékek ---\n")
print(
  sapply(
    klaszter_jeloltek_420 %>% select(-homeid),
    function(x) sum(!is.finite(x))
  )
)

cat("\n--- Korrelációs mátrix ---\n")
print(
  round(
    cor(
      klaszter_jeloltek_420 %>% select(-homeid),
      use = "pairwise.complete.obs"
    ),
    2
  )
)




# 420. lépés – Klaszterezési jelöltváltozók

library(dplyr)

klaszter_jeloltek_420 <- fogyasztasi_mutatok_410 %>%
  select(
    homeid,
    atlag_W,
    csucsfogyasztas_W,
    ingadozas_W
  ) %>%
  left_join(
    kiegeszito_mutatok_419 %>%
      select(homeid, hetkoznapi_alap_W),
    by = "homeid"
  ) %>%
  left_join(
    winter_cluster_features %>%
      select(homeid, cv_W),
    by = "homeid"
  ) %>%
  left_join(
    napszakos_mutatok_411 %>%
      select(homeid, esti_reggeli_kulonbseg),
    by = "homeid"
  ) %>%
  left_join(
    hetvegi_mutatok_412 %>%
      select(homeid, hetvegi_kulonbseg_arany),
    by = "homeid"
  ) %>%
  left_join(
    napszakos_eltolodas_413 %>%
      select(homeid, napszakos_eltolodas),
    by = "homeid"
  )

cat("--- Méret és háztartások ---\n")
print(dim(klaszter_jeloltek_420))
print(n_distinct(klaszter_jeloltek_420$homeid))

cat("\n--- Hiányzó vagy nem véges értékek ---\n")
print(
  sapply(
    klaszter_jeloltek_420 %>% select(-homeid),
    function(x) sum(!is.finite(x))
  )
)

cat("\n--- Korrelációs mátrix ---\n")
print(
  round(
    cor(
      klaszter_jeloltek_420 %>% select(-homeid),
      use = "pairwise.complete.obs"
    ),
    2
  )
)







# 421. lépés – Ward-klaszterezés és sziluettértékek

library(dplyr)
library(cluster)

# Hat klaszterképző változó
klaszter_valtozok_421 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas"
)

# Standardizálás
klaszter_matrix_421 <- scale(
  as.matrix(
    klaszter_jeloltek_420[, klaszter_valtozok_421]
  )
)

rownames(klaszter_matrix_421) <-
  klaszter_jeloltek_420$homeid

# Euklideszi távolság és Ward-módszer
tavolsag_421 <- dist(
  klaszter_matrix_421,
  method = "euclidean"
)

ward_421 <- hclust(
  tavolsag_421,
  method = "ward.D2"
)

# Átlagos sziluettértékek
sziluett_421 <- data.frame(
  klaszterek = 2:10,
  atlagos_sziluett = sapply(2:10, function(k) {
    besorolas <- cutree(ward_421, k = k)
    mean(silhouette(besorolas, tavolsag_421)[, 3])
  })
)

cat("--- Sziluettértékek ---\n")
print(sziluett_421)

cat("\n--- Legmagasabb sziluettérték ---\n")
print(
  sziluett_421[
    which.max(sziluett_421$atlagos_sziluett),
  ]
)

# Sziluettértékek ábrázolása
plot(
  sziluett_421$klaszterek,
  sziluett_421$atlagos_sziluett,
  type = "b",
  pch = 19,
  xlab = "Klaszterek száma",
  ylab = "Átlagos sziluettérték",
  main = "Ward-klaszterezés – klaszterszám kiválasztása"
)

# Dendrogram
plot(
  ward_421,
  labels = FALSE,
  hang = -1,
  main = "Ward-féle hierarchikus klaszterezés",
  xlab = "154 háztartás",
  sub = ""
)





# 422. lépés – Klaszterméretek és sziluettminőség

library(cluster)

for (k in c(2, 3, 6)) {
  
  besorolas <- cutree(ward_421, k = k)
  
  sziluett <- silhouette(
    besorolas,
    tavolsag_421
  )
  
  cat("\n========================\n")
  cat("KLASZTEREK SZÁMA:", k, "\n")
  cat("========================\n")
  
  cat("\nKlaszterméretek:\n")
  print(table(besorolas))
  
  cat("\nÁtlagos sziluett klaszterenként:\n")
  print(
    round(
      tapply(
        sziluett[, "sil_width"],
        besorolas,
        mean
      ),
      3
    )
  )
  
  cat("\nNegatív sziluettértékű háztartások:\n")
  print(sum(sziluett[, "sil_width"] < 0))
}



# 423. lépés – Klaszterprofilok összehasonlítása

library(dplyr)

for (k in c(2, 3, 6)) {
  
  besorolas <- cutree(ward_421, k = k)
  
  profilok <- klaszter_jeloltek_420 %>%
    mutate(
      klaszter = as.integer(
        besorolas[match(homeid, names(besorolas))]
      )
    ) %>%
    group_by(klaszter) %>%
    summarise(
      n = n(),
      atlag_W = mean(atlag_W),
      alap_W = mean(hetkoznapi_alap_W),
      csucs_W = mean(csucsfogyasztas_W),
      cv = mean(cv_W),
      esti_reggeli = mean(esti_reggeli_kulonbseg),
      hetvegi_tobblet = mean(hetvegi_kulonbseg_arany),
      napszakos_eltolodas = mean(napszakos_eltolodas),
      .groups = "drop"
    ) %>%
    mutate(
      across(where(is.numeric), ~ round(.x, 2))
    )
  
  cat("\n========================\n")
  cat(k, "KLASZTERES MEGOLDÁS\n")
  cat("========================\n")
  
  print(as.data.frame(profilok), row.names = FALSE)
}







# 424. lépés – Szomszédos klaszterszámok összehasonlítása

library(dplyr)
library(cluster)

for (k in 5:7) {
  
  besorolas <- cutree(ward_421, k = k)
  
  profil <- klaszter_jeloltek_420 %>%
    mutate(
      klaszter = as.integer(
        besorolas[match(homeid, names(besorolas))]
      )
    ) %>%
    group_by(klaszter) %>%
    summarise(
      n = n(),
      atlag_W = mean(atlag_W),
      alap_W = mean(hetkoznapi_alap_W),
      cv = mean(cv_W),
      esti_reggeli = mean(esti_reggeli_kulonbseg),
      hetvegi_tobblet = mean(hetvegi_kulonbseg_arany),
      napszakos_eltolodas = mean(napszakos_eltolodas),
      .groups = "drop"
    ) %>%
    mutate(across(where(is.numeric), ~ round(.x, 2)))
  
  cat("\n========================\n")
  cat(k, "KLASZTERES MEGOLDÁS\n")
  cat("========================\n")
  
  print(as.data.frame(profil), row.names = FALSE)
  
  cat("\nÁtlagos sziluett:",
      round(mean(silhouette(besorolas, tavolsag_421)[, 3]), 3),
      "\n")
}


# 425. lépés – Végleges besorolás és napi fogyasztási görbék

library(dplyr)
library(ggplot2)

# Hatklaszteres besorolás rögzítése
klaszter_besorolas_425 <- data.frame(
  homeid = names(cutree(ward_421, k = 6)),
  klaszter = factor(cutree(ward_421, k = 6))
)

# Korábbi órás profilok összekapcsolása
klaszter_oras_profil_425 <- winter_hourly_profiles %>%
  inner_join(klaszter_besorolas_425, by = "homeid") %>%
  group_by(klaszter, hour) %>%
  summarise(
    atlag_W = mean(mean_W),
    .groups = "drop"
  )

cat("--- Klaszterméretek ---\n")
print(table(klaszter_besorolas_425$klaszter))

cat("\n--- Klaszterenkénti órás profilok száma ---\n")
print(table(klaszter_oras_profil_425$klaszter))

# Hat klaszter átlagos napi görbéje
ggplot(
  klaszter_oras_profil_425,
  aes(x = hour, y = atlag_W, color = klaszter)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "Hat fogyasztási klaszter átlagos napi profilja",
    subtitle = "2017. december – 2018. február, 154 háztartás",
    x = "Napszak (óra)",
    y = "Átlagos villamos teljesítmény (W)",
    color = "Klaszter"
  ) +
  theme_minimal()



# 426. lépés – Társadalmi-lakhatási adattáblák keresése

objektumok_426 <- mget(
  ls(envir = .GlobalEnv),
  envir = .GlobalEnv
)

tablak_426 <- objektumok_426[
  vapply(objektumok_426, is.data.frame, logical(1))
]

jeloltek_426 <- lapply(names(tablak_426), function(nev) {
  
  tabla <- tablak_426[[nev]]
  oszlopok <- names(tabla)
  
  talalat <- grep(
    "income|tenure|occup|household|hhsize|person|resident|building|property|dwelling|bedroom|room|floor|age|educ|employ|social|demograph|survey|epc|insulat|vulnerab",
    oszlopok,
    value = TRUE,
    ignore.case = TRUE
  )
  
  if (length(talalat) == 0) return(NULL)
  
  data.frame(
    objektum = nev,
    sorok = nrow(tabla),
    oszlopok_szama = ncol(tabla),
    relevans_oszlopok = paste(
      head(talalat, 15),
      collapse = ", "
    )
  )
})

jeloltek_426 <- dplyr::bind_rows(jeloltek_426)

print(
  as.data.frame(jeloltek_426),
  row.names = FALSE
)




# 427. lépés – IDEAL metaadatok és kérdőíves fájlok keresése

cat("--- Aktuális munkakönyvtár ---\n")
print(getwd())

fajlok_427 <- list.files(
  path = getwd(),
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

talalatok_427 <- fajlok_427[
  grepl(
    "survey|metadata|meta_data|household|home|building|dwelling|property|occupant|demograph|questionnaire|income|ideal",
    basename(fajlok_427),
    ignore.case = TRUE
  ) &
    grepl(
      "\\.(csv|xlsx|xls|rds|rdata|sav|dta|parquet)$",
      fajlok_427,
      ignore.case = TRUE
    )
]

cat("\n--- Lehetséges adatfájlok ---\n")
print(head(talalatok_427, 60))

cat("\n--- Találatok száma ---\n")
print(length(talalatok_427))




# 428. lépés – Korábbi survey-adatfájl megvizsgálása

fajl_428 <- "C_modell_survey_lefedettseg_320.csv"

survey_428 <- read.csv(
  fajl_428,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("--- Adattábla mérete ---\n")
print(dim(survey_428))

cat("\n--- Oszlopnevek ---\n")
print(names(survey_428))

cat("\n--- Első hat sor ---\n")
print(head(survey_428))

cat("\n--- Adattípusok ---\n")
str(survey_428)




# 429. lépés – Korábbi társadalmi-lakhatási adatok ellenőrzése

adatbazisok_429 <- c(
  "survey_household",
  "survey_responses",
  "home_metadata"
)

for (nev in adatbazisok_429) {
  
  cat("\n============================\n")
  cat("ADATBÁZIS:", nev, "\n")
  
  if (!exists(nev, envir = .GlobalEnv)) {
    cat("Nincs betöltve az R-környezetben.\n")
    next
  }
  
  adat <- get(nev, envir = .GlobalEnv)
  
  cat("Méret:\n")
  print(dim(adat))
  
  cat("\nOszlopnevek:\n")
  print(names(adat))
  
  if (is.data.frame(adat) && "homeid" %in% names(adat)) {
    cat("\nEgyező háztartások a jelenlegi 154-ből:\n")
    print(sum(eredeti_hazak_409 %in% unique(adat$homeid)))
  }
}



# 430. lépés – IDEAL társadalmi-lakhatási fájlok keresése

mappak_430 <- unique(c(
  file.path(Sys.getenv("USERPROFILE"), "Downloads"),
  file.path(Sys.getenv("USERPROFILE"), "Desktop"),
  file.path(Sys.getenv("USERPROFILE"), "OneDrive", "Desktop"),
  file.path(Sys.getenv("USERPROFILE"), "OneDrive", "Letöltések")
))

mappak_430 <- mappak_430[dir.exists(mappak_430)]

cat("--- Átvizsgált mappák ---\n")
print(mappak_430)

fajlok_430 <- unlist(lapply(mappak_430, function(mappa) {
  list.files(
    mappa,
    recursive = TRUE,
    full.names = TRUE
  )
}), use.names = FALSE)

talalatok_430 <- fajlok_430[
  grepl(
    "ideal|survey|metadata|household|home|building|dwelling|questionnaire|occupant",
    basename(fajlok_430),
    ignore.case = TRUE
  ) &
    grepl(
      "\\.(csv|xlsx|xls|rds|rdata|sav|dta|parquet|zip)$",
      fajlok_430,
      ignore.case = TRUE
    )
]

cat("\n--- Talált adatfájlok ---\n")
print(head(talalatok_430, 80))

cat("\n--- Találatok száma ---\n")
print(length(talalatok_430))




# 431. lépés – Az eredeti IDEAL metaadatok azonosítása

zip_431 <- file.path(
  Sys.getenv("USERPROFILE"),
  "Downloads",
  "metadata_and_surveys.zip"
)

cat("--- ZIP-fájl létezik ---\n")
print(file.exists(zip_431))

cat("\n--- ZIP tartalma ---\n")

tartalom_431 <- unzip(
  zip_431,
  list = TRUE
)

print(
  tartalom_431[, c("Name", "Length")],
  row.names = FALSE
)











# 432. lépés – IDEAL metaadatok és survey fájlok beolvasása

fajlok_432 <- c(
  "metadata/home.csv",
  "metadata/person.csv",
  "surveys/survey_responses.csv",
  "surveys/survey_responses_numeric.csv",
  "surveys/survey_question_wordings.csv",
  "surveys/table_of_income_bands.csv"
)

adatok_432 <- lapply(fajlok_432, function(fajl) {
  kapcsolat <- unz(zip_431, fajl, open = "r")
  on.exit(close(kapcsolat))
  read.csv(kapcsolat, stringsAsFactors = FALSE)
})

names(adatok_432) <- fajlok_432

for (nev in names(adatok_432)) {
  cat("\n---------------------------\n")
  cat("FÁJL:", nev, "\n")
  cat("Méret:", nrow(adatok_432[[nev]]),
      "sor,", ncol(adatok_432[[nev]]), "oszlop\n")
  cat("Oszlopnevek:\n")
  print(names(adatok_432[[nev]]))
}



# 433. lépés – Meglévő IDEAL-kicsomagolások ellenőrzése

mappa_433 <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "Suli",
  "Szakdolgozat",
  "Adatbázisok",
  "Új mappa"
)

# Mivel a mappa az asztalon van, szükség esetén
# a OneDrive-os asztalt is ellenőrizzük.

if (!dir.exists(mappa_433)) {
  mappa_433 <- file.path(
    Sys.getenv("USERPROFILE"),
    "OneDrive",
    "Desktop",
    "Suli",
    "Szakdolgozat",
    "Adatbázisok",
    "Új mappa"
  )
}

cat("--- Mappa létezik ---\n")
print(dir.exists(mappa_433))

if (dir.exists(mappa_433)) {
  
  fajlok_433 <- list.files(
    mappa_433,
    recursive = TRUE,
    full.names = TRUE
  )
  
  talalatok_433 <- fajlok_433[
    grepl(
      "home\\.csv$|person\\.csv$|survey_responses.*\\.csv$|survey_question_wordings\\.csv$",
      fajlok_433,
      ignore.case = TRUE
    )
  ]
  
  cat("\n--- Megtalált társadalmi-lakhatási fájlok ---\n")
  print(talalatok_433)
}



# 434. lépés – A korábbi IDEAL-adatkönyvtár ellenőrzése

metadata_extract_path <- paste0(
  file.path(Sys.getenv("USERPROFILE"), "OneDrive", "Asztali gép"),
  "Suli/Szakdolgozat/Adatbázisok/",
  "Új mappa/metadata_and_surveys_extracted"
)

fajlok_434 <- c(
  "metadata/home.csv",
  "metadata/person.csv",
  "surveys/survey_responses.csv",
  "surveys/survey_responses_numeric.csv",
  "surveys/survey_question_wordings.csv"
)

data.frame(
  fajl = fajlok_434,
  letezik = file.exists(
    file.path(metadata_extract_path, fajlok_434)
  )
)




# 435. lépés – A korábbi IDEAL-táblák visszatöltése

home_data <- read.csv(
  file.path(metadata_extract_path, "metadata/home.csv"),
  stringsAsFactors = FALSE
)

person_data <- read.csv(
  file.path(metadata_extract_path, "metadata/person.csv"),
  stringsAsFactors = FALSE
)

survey_responses <- read.csv(
  file.path(metadata_extract_path, "surveys/survey_responses.csv"),
  stringsAsFactors = FALSE
)

survey_numeric <- read.csv(
  file.path(metadata_extract_path, "surveys/survey_responses_numeric.csv"),
  stringsAsFactors = FALSE
)

survey_questions <- read.csv(
  file.path(metadata_extract_path, "surveys/survey_question_wordings.csv"),
  stringsAsFactors = FALSE
)

# Ellenőrizzük a betöltött táblák méretét és azonosítóit

for (nev in c(
  "home_data", "person_data", "survey_responses",
  "survey_numeric", "survey_questions"
)) {
  adat <- get(nev)
  cat("\n", nev, ":", nrow(adat), "sor,",
      ncol(adat), "oszlop\n")
  cat("Azonosítók:",
      paste(grep("homeid|home_id|personid",
                 names(adat), value = TRUE),
            collapse = ", "),
      "\n")
}





# 436. lépés – Háztartási azonosítók és adatlefedettség

# Azonosítók egységesítése (home100 formátum)
egyseges_id <- function(x) {
  paste0("home", sub("^home", "", as.character(x)))
}

# A végleges klaszterek háztartásai
klaszter_436 <- klaszter_besorolas_425
klaszter_436$homeid <- egyseges_id(klaszter_436$homeid)

# Adatforrások egyedi háztartásai
forrasok_436 <- list(
  home_data = unique(egyseges_id(home_data$homeid)),
  person_data = unique(egyseges_id(person_data$homeid)),
  survey_responses = unique(egyseges_id(survey_responses$homeid)),
  survey_numeric = unique(egyseges_id(survey_numeric$homeid))
)

# Teljes illeszkedés
cat("Végleges klaszterminta:",
    nrow(klaszter_436), "háztartás\n\n")

for (nev in names(forrasok_436)) {
  cat(
    nev, ":",
    length(forrasok_436[[nev]]), "egyedi háztartás,",
    sum(klaszter_436$homeid %in% forrasok_436[[nev]]),
    "illeszkedik a 154-ből\n"
  )
}

# Klaszterenkénti kérdőíves lefedettség
klaszter_436$van_survey <-
  klaszter_436$homeid %in% forrasok_436$survey_responses

cat("\nKlaszterenkénti survey-lefedettség:\n")

print(
  aggregate(
    van_survey ~ klaszter,
    data = klaszter_436,
    FUN = function(x) c(
      haztartas = length(x),
      survey_van = sum(x),
      arany = round(mean(x) * 100, 1)
    )
  )
)





# 437. lépés – Lakhatási és energianehézségi változók

cat("HÁZTARTÁSI METAADATOK VÁLTOZÓI:\n")
print(names(home_data))

cat("\nSZEMÉLYI METAADATOK VÁLTOZÓI:\n")
print(names(person_data))

# Korábbi elemzésből azonosított kérdések
kerdesek_437 <- c(
  "affordable_energy_4b_end",
  "comfortable_temp_1e_end",
  "finances_energy_1d_end",
  "central_heating_thermostat_mid",
  "elec_heater_mid"
)

cat("\nKÉRDŐÍVES VÁLTOZÓK ELÉRHETŐSÉGE:\n")

print(data.frame(
  valtozo = kerdesek_437,
  elerheto = kerdesek_437 %in% names(survey_responses)
))

cat("\nÉRVÉNYES VÁLASZOK A 154 HÁZTARTÁSBAN:\n")

survey_437 <- survey_responses[
  egyseges_id(survey_responses$homeid) %in%
    klaszter_436$homeid,
]

for (v in kerdesek_437) {
  if (v %in% names(survey_437)) {
    ervenyes <- !is.na(survey_437[[v]]) &
      trimws(as.character(survey_437[[v]])) != ""
    
    cat(
      v, ":",
      sum(ervenyes), "személy,",
      length(unique(
        egyseges_id(survey_437$homeid[ervenyes])
      )),
      "háztartás\n"
    )
  }
}




# 438. lépés – Háztartási metaadatok összekapcsolása
# a végleges hat klaszterrel

library(dplyr)

home_438 <- home_data %>%
  mutate(
    homeid = egyseges_id(homeid)
  ) %>%
  select(
    homeid,
    residents,
    income_band,
    equivalised_income,
    hometype,
    occupancy,
    build_era,
    urban_rural_class
  )

klaszter_lakhatas_438 <- klaszter_besorolas_425 %>%
  mutate(
    homeid = egyseges_id(homeid)
  ) %>%
  left_join(home_438, by = "homeid")

# Ellenőrzés: a minta továbbra is 154 háztartás
cat("Háztartások száma:",
    nrow(klaszter_lakhatas_438), "\n")

cat("Egyedi háztartások:",
    n_distinct(klaszter_lakhatas_438$homeid), "\n")

# Változónkénti hiányzás a végleges mintában
cat("\nHiányzó értékek:\n")

print(
  sapply(
    klaszter_lakhatas_438[
      c(
        "residents", "income_band",
        "equivalised_income", "hometype",
        "occupancy", "build_era",
        "urban_rural_class"
      )
    ],
    function(x) sum(is.na(x) | trimws(as.character(x)) == "")
  )
)

# Első klaszterenkénti áttekintés
cat("\nHáztartások száma klaszterenként:\n")

print(
  klaszter_lakhatas_438 %>%
    count(klaszter)
)

cat("\nJövedelmi és lakhatási kategóriák:\n")

for (v in c(
  "income_band", "hometype",
  "occupancy", "build_era"
)) {
  cat("\n---", v, "---\n")
  print(table(
    klaszter_lakhatas_438[[v]],
    useNA = "ifany"
  ))
}




# 439. lépés – Klaszterenkénti társadalmi-lakhatási profil

library(dplyr)

profil_439 <- klaszter_lakhatas_438 %>%
  mutate(
    residents_num = suppressWarnings(as.numeric(residents)),
    income_num = suppressWarnings(as.numeric(equivalised_income)),
    
    regi_epulet = build_era %in% c(
      "Before 1850",
      "1850-1899",
      "1900-1918",
      "1919-1930",
      "1931-1944"
    ),
    
    lakas = hometype == "flat",
    egyedul_elo = occupancy == "single"
  ) %>%
  group_by(klaszter) %>%
  summarise(
    n = n(),
    
    atlagos_haztartasmeret =
      round(mean(residents_num, na.rm = TRUE), 2),
    
    lakas_arany_szazalek =
      round(mean(lakas) * 100, 1),
    
    regi_epulet_arany_szazalek =
      round(mean(regi_epulet) * 100, 1),
    
    egyedul_elo_arany_szazalek =
      round(
        mean(egyedul_elo[occupancy != "missing"]) * 100,
        1
      ),
    
    median_ekvivalizalt_jovedelem =
      round(median(income_num, na.rm = TRUE), 2),
    
    jovedelem_ervenyes_n =
      sum(!is.na(income_num)),
    
    .groups = "drop"
  )

print(profil_439, width = Inf)




# 440. lépés – Jövedelmi változók ellenőrzése

cat("Ekvivalizált jövedelem adattípusa:\n")
str(klaszter_lakhatas_438$equivalised_income)

cat("\nEkvivalizált jövedelem gyakoriságai:\n")
print(table(
  klaszter_lakhatas_438$equivalised_income,
  useNA = "ifany"
))

cat("\nEkvivalizált jövedelem és jövedelmi sávok – első 20 sor:\n")
print(
  head(
    klaszter_lakhatas_438[
      c("equivalised_income", "income_band")
    ],
    20
  )
)

cat("\nJövedelmi sávok klaszterenként:\n")
print(
  table(
    klaszter_lakhatas_438$klaszter,
    klaszter_lakhatas_438$income_band
  )
)


# 441. lépés – Medián alatti és feletti jövedelműek
# összehasonlítása a hat klaszterben

library(dplyr)

jovedelem_441 <- klaszter_lakhatas_438 %>%
  mutate(
    jovedelem = ifelse(
      equivalised_income == "missing",
      NA_character_,
      equivalised_income
    )
  )

# Klaszterenkénti megoszlás
profil_441 <- jovedelem_441 %>%
  group_by(klaszter) %>%
  summarise(
    osszes_haztartas = n(),
    ervenyes_jovedelem = sum(!is.na(jovedelem)),
    hianyzo = sum(is.na(jovedelem)),
    median_alatt = sum(jovedelem == "below_median", na.rm = TRUE),
    median_felett = sum(jovedelem == "above_median", na.rm = TRUE),
    median_alatti_arany = round(
      100 * median_alatt / ervenyes_jovedelem, 1
    ),
    .groups = "drop"
  )

print(profil_441, width = Inf)

# Érvényes jövedelmi kategóriák kereszttáblája
tabla_441 <- table(
  jovedelem_441$klaszter,
  jovedelem_441$jovedelem
)

cat("\nJövedelmi kereszttábla:\n")
print(tabla_441)

# Klaszter és jövedelmi helyzet összefüggése
teszt_441 <- suppressWarnings(
  chisq.test(tabla_441)
)

cat("\nKhi-négyzet próba:\n")
print(teszt_441)

cat("\n5 alatti várható cellagyakoriságok száma:\n")
print(sum(teszt_441$expected < 5))

# Kis várható gyakoriságok esetén is használható
# Monte Carlo-szimulációs p-érték
set.seed(441)

cat("\nMonte Carlo-szimulációs p-érték:\n")
print(
  chisq.test(
    tabla_441,
    simulate.p.value = TRUE,
    B = 10000
  )
)



# 442. lépés – Háztartásméret és épülettípus
# különbségei a hat klaszter között

library(dplyr)

adat_442 <- klaszter_lakhatas_438 %>%
  mutate(
    residents_num = as.numeric(as.character(residents)),
    klaszter = factor(klaszter),
    hometype = factor(hometype)
  )

# 1. Háztartásméret: leíró statisztikák
cat("HÁZTARTÁSMÉRET KLASZTERENKÉNT:\n")

print(
  adat_442 %>%
    group_by(klaszter) %>%
    summarise(
      n = n(),
      atlag = round(mean(residents_num), 2),
      median = median(residents_num),
      szoras = round(sd(residents_num), 2),
      .groups = "drop"
    )
)

# 2. Kruskal–Wallis-próba a háztartásméretre
cat("\nKRUSKAL–WALLIS-PRÓBA:\n")

print(
  kruskal.test(
    residents_num ~ klaszter,
    data = adat_442
  )
)

# 3. Épülettípus megoszlása
cat("\nÉPÜLETTÍPUS KLASZTERENKÉNT:\n")

tabla_442 <- table(
  adat_442$klaszter,
  adat_442$hometype
)

print(tabla_442)

cat("\nSORONKÉNTI SZÁZALÉKOK:\n")
print(round(prop.table(tabla_442, 1) * 100, 1))

# 4. Khi-négyzet-próba épülettípusra
teszt_442 <- suppressWarnings(chisq.test(tabla_442))

cat("\nÉPÜLETTÍPUS – KHI-NÉGYZET-PRÓBA:\n")
print(teszt_442)

cat("\n5 alatti várható gyakoriságok száma:\n")
print(sum(teszt_442$expected < 5))




# 443. lépés – Háztartásméret páronkénti összehasonlítása

# Páronkénti Wilcoxon-próbák Holm-korrekcióval
teszt_443 <- pairwise.wilcox.test(
  x = adat_442$residents_num,
  g = adat_442$klaszter,
  p.adjust.method = "holm",
  exact = FALSE
)

cat("KORRIGÁLT P-ÉRTÉKEK:\n")
print(teszt_443)

# A szignifikáns klaszterpárok kigyűjtése
p_matrix_443 <- teszt_443$p.value

szignifikans_443 <- which(
  p_matrix_443 < 0.05,
  arr.ind = TRUE
)

cat("\nSZIGNIFIKÁNS KLASZTERPÁROK (p < 0,05):\n")

if (nrow(szignifikans_443) == 0) {
  cat("Nincs szignifikáns klaszterpár.\n")
} else {
  print(data.frame(
    klaszter_1 = rownames(p_matrix_443)[szignifikans_443[, 1]],
    klaszter_2 = colnames(p_matrix_443)[szignifikans_443[, 2]],
    korrigalt_p = round(
      p_matrix_443[szignifikans_443], 5
    )
  ))
}




# 444. lépés – Hétköznapi és hétvégi fogyasztási profilok

library(dplyr)
library(ggplot2)
library(lubridate)

# 1. Hétköznap / hétvége és órák azonosítása
oras_444 <- teli_adatok_409 %>%
  mutate(
    homeid = egyseges_id(homeid),
    datum_ido = as.POSIXct(datetime),
    ora = hour(datum_ido),
    naptipus = if_else(
      wday(datum_ido, week_start = 1) >= 6,
      "Hétvége", "Hétköznap"
    )
  ) %>%
  inner_join(
    klaszter_besorolas_425 %>%
      mutate(homeid = egyseges_id(homeid)),
    by = "homeid"
  )

# 2. Háztartásonkénti, napszakonkénti átlag
haztartasi_profil_444 <- oras_444 %>%
  group_by(klaszter, homeid, naptipus, ora) %>%
  summarise(
    atlag_W = mean(electricity_W, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Klaszterenkénti átlag – minden háztartás egyenlő súllyal
klaszter_profil_444 <- haztartasi_profil_444 %>%
  group_by(klaszter, naptipus, ora) %>%
  summarise(
    atlag_W = mean(atlag_W, na.rm = TRUE),
    haztartasok = n(),
    .groups = "drop"
  )

# 4. Ábrázolás
grafikon_444 <- ggplot(
  klaszter_profil_444,
  aes(
    x = ora,
    y = atlag_W,
    color = naptipus,
    linetype = naptipus
  )
) +
  geom_line(linewidth = 1) +
  facet_wrap(~ klaszter, ncol = 3) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  scale_color_manual(
    values = c("Hétköznap" = "#2878B5",
               "Hétvége" = "#D95F02")
  ) +
  labs(
    title = "Hétköznapi és hétvégi villamosenergia-fogyasztási profilok",
    subtitle = "IDEAL, 2017. december – 2018. február; 154 háztartás",
    x = "Óra",
    y = "Átlagos fogyasztás (W)",
    color = "Naptípus",
    linetype = "Naptípus"
  ) +
  theme_minimal(base_size = 12)

print(grafikon_444)



# 445. lépés – Alapfogyasztás és ingadozás eloszlása

library(dplyr)

mutatok_445 <- klaszter_besorolas_425 %>%
  mutate(homeid = egyseges_id(homeid)) %>%
  left_join(
    klaszter_valtozok_421 %>%
      mutate(homeid = egyseges_id(homeid)) %>%
      select(homeid, hetkoznapi_alap_W, cv_W),
    by = "homeid"
  ) %>%
  left_join(
    fogyasztasi_mutatok_410 %>%
      mutate(homeid = egyseges_id(homeid)) %>%
      select(homeid, atlag_W, ingadozas_W),
    by = "homeid"
  )

profil_445 <- mutatok_445 %>%
  group_by(klaszter) %>%
  summarise(
    n = n(),
    
    alap_atlag_W = round(mean(hetkoznapi_alap_W), 1),
    alap_median_W = round(median(hetkoznapi_alap_W), 1),
    alap_Q1_W = round(quantile(hetkoznapi_alap_W, 0.25), 1),
    alap_Q3_W = round(quantile(hetkoznapi_alap_W, 0.75), 1),
    
    szoras_atlag_W = round(mean(ingadozas_W), 1),
    szoras_median_W = round(median(ingadozas_W), 1),
    
    CV_atlag = round(mean(cv_W), 2),
    CV_median = round(median(cv_W), 2),
    
    .groups = "drop"
  )

print(profil_445, width = Inf)

cat("\nHiányzó értékek:\n")
print(colSums(is.na(mutatok_445)))




# 445/A. lépés – Objektumok ellenőrzése

objektumok <- c(
  "klaszter_besorolas_425",
  "klaszter_valtozok_421",
  "fogyasztasi_mutatok_410",
  "egyseges_id"
)

for (nev in objektumok) {
  cat("\nOBJEKTUM:", nev, "\n")
  
  if (exists(nev)) {
    obj <- get(nev)
    cat("Típus:", paste(class(obj), collapse = ", "), "\n")
    cat("Méret:", paste(dim(obj), collapse = " × "), "\n")
    
    if (is.data.frame(obj)) {
      cat("Oszlopok:", paste(names(obj), collapse = ", "), "\n")
    }
  } else {
    cat("NEM TALÁLHATÓ\n")
  }
}





# 445/B. lépés – Fogyasztási mutatók klaszterenként

library(dplyr)

mutatok_445 <- klaszter_besorolas_425 %>%
  mutate(homeid = egyseges_id(homeid)) %>%
  left_join(
    fogyasztasi_mutatok_410 %>%
      mutate(homeid = egyseges_id(homeid)) %>%
      select(homeid, atlag_W, ingadozas_W),
    by = "homeid"
  ) %>%
  left_join(
    klaszter_jeloltek_420 %>%
      mutate(homeid = egyseges_id(homeid)) %>%
      select(homeid, hetkoznapi_alap_W, cv_W),
    by = "homeid"
  )

# Ellenőrzés
cat("Háztartások száma:", nrow(mutatok_445), "\n")
cat("Egyedi háztartások:", n_distinct(mutatok_445$homeid), "\n")

cat("\nHiányzó értékek:\n")
print(colSums(is.na(mutatok_445)))

# Klaszterenkénti fogyasztási mutatók
profil_445 <- mutatok_445 %>%
  group_by(klaszter) %>%
  summarise(
    n = n(),
    
    atlagfogyasztas_W = round(mean(atlag_W), 1),
    
    alap_atlag_W = round(mean(hetkoznapi_alap_W), 1),
    alap_median_W = round(median(hetkoznapi_alap_W), 1),
    alap_Q1_W = round(
      quantile(hetkoznapi_alap_W, 0.25), 1
    ),
    alap_Q3_W = round(
      quantile(hetkoznapi_alap_W, 0.75), 1
    ),
    
    szoras_atlag_W = round(mean(ingadozas_W), 1),
    szoras_median_W = round(median(ingadozas_W), 1),
    
    CV_atlag = round(mean(cv_W), 2),
    CV_median = round(median(cv_W), 2),
    
    .groups = "drop"
  )

print(profil_445, width = Inf)




# 446. lépés – 3, 4 és 6 klaszter összehasonlítása

library(dplyr)

# Ugyanannak a dendrogramnak a háromféle felosztása
besorolas_446 <- data.frame(
  homeid = egyseges_id(rownames(klaszter_matrix_421)),
  k3 = factor(cutree(ward_421, k = 3)),
  k4 = factor(cutree(ward_421, k = 4)),
  k6 = factor(cutree(ward_421, k = 6))
)

# Mintanagyság ellenőrzése
cat("Háztartások:", nrow(besorolas_446), "\n")
cat("Egyedi háztartások:", n_distinct(besorolas_446$homeid), "\n")

# Klaszterméretek
cat("\n3 KLASZTER:\n")
print(table(besorolas_446$k3))

cat("\n4 KLASZTER:\n")
print(table(besorolas_446$k4))

cat("\n6 KLASZTER:\n")
print(table(besorolas_446$k6))

# Mely hatklaszteres csoportok egyesülnek?
cat("\n3 ÉS 6 KLASZTER KERESZTTÁBLÁJA:\n")
print(table(besorolas_446$k6, besorolas_446$k3))

cat("\n4 ÉS 6 KLASZTER KERESZTTÁBLÁJA:\n")
print(table(besorolas_446$k6, besorolas_446$k4))

# Egyezik-e a jelenlegi hatklaszteres besorolással?
ellenorzes_446 <- besorolas_446 %>%
  left_join(
    klaszter_besorolas_425 %>%
      mutate(homeid = egyseges_id(homeid)),
    by = "homeid"
  )

cat("\nA 6 KLASZTERES BESOROLÁS EGYEZÉSE:\n")
print(table(
  uj = ellenorzes_446$k6,
  korabbi = ellenorzes_446$klaszter
))




# 447. lépés – Fogyasztási mutatók összehasonlítása
# 3, 4 és 6 klaszter esetén

library(dplyr)
library(tidyr)

adat_447 <- besorolas_446 %>%
  left_join(
    mutatok_445 %>%
      select(
        homeid, atlag_W, hetkoznapi_alap_W,
        ingadozas_W, cv_W
      ),
    by = "homeid"
  )

# Azonos mutatók mindhárom klaszterfelosztásra
profil_447 <- adat_447 %>%
  pivot_longer(
    cols = c(k3, k4, k6),
    names_to = "megoldas",
    values_to = "klaszter"
  ) %>%
  group_by(megoldas, klaszter) %>%
  summarise(
    n = n(),
    atlag_W = round(mean(atlag_W), 1),
    alap_median_W = round(median(hetkoznapi_alap_W), 1),
    szoras_median_W = round(median(ingadozas_W), 1),
    CV_median = round(median(cv_W), 2),
    .groups = "drop"
  ) %>%
  arrange(
    factor(megoldas, levels = c("k3", "k4", "k6")),
    klaszter
  )

cat("FOGYASZTÁSI PROFILOK:\n")
print(profil_447, n = Inf, width = Inf)

cat("\nELLENŐRZÉS – háztartások száma megoldásonként:\n")
print(
  profil_447 %>%
    group_by(megoldas) %>%
    summarise(osszesen = sum(n), .groups = "drop")
)





# 449. lépés – Az adatbázis alapvető szerkezete

library(dplyr)

adatbazis_attekintes_449 <- tibble(
  adatallomany = c(
    "Háztartási metaadatok",
    "Személyi metaadatok",
    "Kérdőíves válaszok",
    "Numerikusan kódolt kérdőíves válaszok"
  ),
  sorok = c(
    nrow(home_data),
    nrow(person_data),
    nrow(survey_responses),
    nrow(survey_numeric)
  ),
  valtozok = c(
    ncol(home_data),
    ncol(person_data),
    ncol(survey_responses),
    ncol(survey_numeric)
  ),
  egyedi_haztartasok = c(
    n_distinct(egyseges_id(home_data$homeid)),
    n_distinct(egyseges_id(person_data$homeid)),
    n_distinct(egyseges_id(survey_responses$homeid)),
    n_distinct(egyseges_id(survey_numeric$homeid))
  )
)

print(adatbazis_attekintes_449, width = Inf)

cat("\nHÁZTARTÁSI METAADATOK VÁLTOZÓI:\n")
print(names(home_data))

cat("\nSZEMÉLYI METAADATOK VÁLTOZÓI:\n")
print(names(person_data))

cat("\nKÉRDŐÍVES VÁLTOZÓK SZÁMA:\n")
print(ncol(survey_responses))

cat("\nA KLASZTERELEMZÉS TÉLI MINTÁJA:\n")
cat("Háztartások:", n_distinct(teli_adatok_409$homeid), "\n")
cat("Órás fogyasztási megfigyelések:", nrow(teli_adatok_409), "\n")




# 450. lépés – Szenzorfájlok elérhetősége a teljes mintában

library(dplyr)

szenzor_leltar_450 <- main_sensor_coverage %>%
  summarise(
    haztartasok = n_distinct(homeid),
    villamosenergia = sum(electricity %in% TRUE),
    gaz = sum(gas %in% TRUE),
    belteri_homerseklet = sum(room_temperature %in% TRUE),
    paratartalom = sum(room_humidity %in% TRUE),
    gaz_es_villamosenergia =
      sum(gas %in% TRUE & electricity %in% TRUE),
    gaz_es_homerseklet =
      sum(gas %in% TRUE & room_temperature %in% TRUE),
    mindharom =
      sum(gas %in% TRUE &
          electricity %in% TRUE &
          room_temperature %in% TRUE)
  )

print(szenzor_leltar_450, width = Inf)



# 451. lépés – A gázadatokhoz kapcsolódó fájlok és objektumok

cat("A szenzorleltár változói:\n")
print(names(main_sensor_coverage))

cat("\nA gázhoz kapcsolódó R-objektumok:\n")
print(ls(pattern = "gas|gaz", ignore.case = TRUE))

cat("\nAz első hat leltárrekord:\n")
print(head(main_sensor_coverage), width = Inf)



# 451. lépés – Javított objektumkeresés

cat("Gázhoz kapcsolódó R-objektumok:\n")
print(
  ls()[grepl("gas|gaz", ls(), ignore.case = TRUE)]
)

cat("\nA szenzorleltár első hat sora:\n")
print(head(main_sensor_coverage), width = Inf)



# 452. lépés

gaz_objektumok <- ls()[
  grepl("gas|gaz", ls(), ignore.case = TRUE)
]

print(gaz_objektumok)



# 453. lépés – Korábbi gázadat-objektumok áttekintése

gaz_attekintes_453 <- do.call(
  rbind,
  lapply(gaz_objektumok, function(nev) {
    x <- get(nev)
    
    data.frame(
      objektum = nev,
      tipus = paste(class(x), collapse = ", "),
      sorok = if (is.data.frame(x)) nrow(x) else length(x),
      valtozok = paste(
        head(names(x), 20),
        collapse = ", "
      ),
      stringsAsFactors = FALSE
    )
  })
)

print(gaz_attekintes_453, row.names = FALSE, right = FALSE)



# 454. lépés – Gázadatok minőségének összefoglalása

library(dplyr)

gas_quality_check %>%
  summarise(
    haztartasok = n_distinct(homeid),
    atlagos_lefedettseg = mean(mean_propagation, na.rm = TRUE),
    median_lefedettseg = median(mean_propagation, na.rm = TRUE),
    atlagos_nullas_arany = mean(share_zero, na.rm = TRUE),
    median_nullas_arany = median(share_zero, na.rm = TRUE),
    median_meresi_orak = median(n_hours, na.rm = TRUE),
    median_gaz_kWh = median(total_gas_kWh, na.rm = TRUE),
    maximalis_oras_gaz_Wh = max(max_hourly_Wh, na.rm = TRUE)
  ) %>%
  print(width = Inf)

cat("\nA gázadatminőségi mutatók részletes eloszlása:\n")

summary(
  gas_quality_check[
    c(
      "mean_propagation",
      "share_zero",
      "n_hours",
      "total_gas_kWh",
      "max_hourly_Wh"
    )
  ]
)




# 455. lépés – A legnagyobb gázértékek vizsgálata

library(dplyr)

gas_intervals %>%
  arrange(desc(gas_Wh)) %>%
  select(
    homeid,
    datetime,
    gas_Wh,
    hours_since_previous
  ) %>%
  slice_head(n = 20) %>%
  print(n = 20, width = Inf)




# 456. lépés – Gázenergia és mérési időköz kapcsolata

library(dplyr)

gas_intervals %>%
  filter(
    !is.na(hours_since_previous),
    hours_since_previous > 1,
    !is.na(gas_Wh)
  ) %>%
  mutate(
    atlagos_teljesitmeny_kW =
      gas_Wh / hours_since_previous / 1000
  ) %>%
  arrange(desc(gas_Wh)) %>%
  select(
    homeid,
    datetime,
    gas_Wh,
    hours_since_previous,
    atlagos_teljesitmeny_kW
  ) %>%
  slice_head(n = 20) %>%
  print(n = 20, width = Inf)




# 457. lépés – A korábban beolvasott gázfájl ellenőrzése

cat("A gas_test objektum szerkezete:\n")
str(gas_test)

cat("\nA gas_test teljes tartalma:\n")
print(gas_test, n = 10, width = Inf)

cat("\nAz objektumhoz tartozó attribútumok:\n")
print(attributes(gas_test))




# 458. lépés – Szélsőséges gázértékek előfordulása

library(dplyr)

gas_intervals %>%
  summarise(
    osszes_rekord = n(),
    haztartasok = n_distinct(homeid),
    rekord_50kWh_felett = sum(gas_Wh > 50000, na.rm = TRUE),
    rekord_100kWh_felett = sum(gas_Wh > 100000, na.rm = TRUE),
    erintett_haztartasok_50kWh =
      n_distinct(homeid[!is.na(gas_Wh) & gas_Wh > 50000]),
    erintett_haztartasok_100kWh =
      n_distinct(homeid[!is.na(gas_Wh) & gas_Wh > 100000]),
    rekord_24oran_tuli_szunettel =
      sum(hours_since_previous > 24, na.rm = TRUE)
  ) %>%
  print(width = Inf)




# 459. lépés – IDEAL metaadat- és kérdőíves objektumok

objektum_nevek <- ls()

keresett_objektumok <- objektum_nevek[
  grepl(
    "home|person|survey|room|tariff|meter|heating|boiler",
    objektum_nevek,
    ignore.case = TRUE
  )
]

print(keresett_objektumok)




# 460. lépés – Háztartási és személyi metaadatok

cat("HOME_DATA\n")
cat("Megfigyelések:", nrow(home_data), "\n")
print(names(home_data))

cat("\nPERSON_DATA\n")
cat("Megfigyelések:", nrow(person_data), "\n")
print(names(person_data))



# 461. lépés – Lakásbirtoklás és okos rendszerek

library(dplyr)

for (valtozo in c(
  "occupancy",
  "smart_monitors",
  "smart_automation"
)) {
  cat("\nVÁLTOZÓ:", valtozo, "\n")
  
  print(
    home_data %>%
      count(.data[[valtozo]], name = "haztartasok") %>%
      arrange(desc(haztartasok)),
    n = Inf
  )
}



# 461. lépés – Lakásbirtoklás és okos rendszerek (javítva)

library(dplyr)

for (valtozo in c(
  "occupancy",
  "smart_monitors",
  "smart_automation"
)) {
  cat("\nVÁLTOZÓ:", valtozo, "\n")
  
  eredmeny <- home_data %>%
    count(.data[[valtozo]], name = "haztartasok") %>%
    arrange(desc(haztartasok))
  
  print(as.data.frame(eredmeny))
}



# 462. lépés – Kérdőíves objektumok szerkezete

cat("SURVEY_QUESTIONS\n")
cat("Sorok száma:", nrow(survey_questions), "\n")
print(names(survey_questions))

cat("\nSURVEY_RESPONSES\n")
cat("Sorok száma:", nrow(survey_responses), "\n")
print(names(survey_responses))




# 463. lépés – Fűtési kérdések feltérképezése

library(dplyr)
library(tidyr)

futesi_kerdesek <- survey_questions %>%
  filter(
    if_any(
      matches("question_wording|superquestion_wording"),
      ~ grepl(
        "heat|heating|boiler|thermostat|radiator|electric heater|warm|temperature|fireplace|stove|fuel",
        as.character(.x),
        ignore.case = TRUE
      )
    )
  ) %>%
  select(
    questionid,
    matches("question_wording"),
    matches("superquestion_wording")
  )

print(
  as.data.frame(futesi_kerdesek),
  row.names = FALSE
)




# 464. lépés – Fűtési változók és válaszok lefedettsége

library(dplyr)

keresett <- c(
  "electric_heater",
  "gas_heater",
  "boiler",
  "central_heating_thermostat",
  "elec_heater",
  "smart_automation"
)

talalatok <- names(survey_responses)[
  grepl(
    paste(keresett, collapse = "|"),
    names(survey_responses),
    ignore.case = TRUE
  )
]

data.frame(
  valtozo = talalatok,
  ervenyes_valaszok = sapply(
    survey_responses[talalatok],
    function(x) sum(!is.na(x) & trimws(as.character(x)) != "")
  ),
  kulonbozo_ertekek = sapply(
    survey_responses[talalatok],
    function(x) length(unique(x[!is.na(x) &
                                  trimws(as.character(x)) != ""]))
  )
) %>%
  print(row.names = FALSE)



# 465. lépés – Fűtési változók keresése az R-adatkeretekben

mintazat <- paste(
  c("heater", "heating", "boiler", "thermostat",
    "radiator", "fuel", "fireplace", "stove"),
  collapse = "|"
)

talalatok <- lapply(ls(), function(obj_nev) {
  
  obj <- get(obj_nev)
  
  if (!is.data.frame(obj)) return(NULL)
  
  oszlopok <- names(obj)[
    grepl(mintazat, names(obj), ignore.case = TRUE)
  ]
  
  if (length(oszlopok) == 0) return(NULL)
  
  data.frame(
    objektum = obj_nev,
    sorok = nrow(obj),
    valtozo = oszlopok
  )
})

talalatok <- do.call(rbind, talalatok)

print(talalatok, row.names = FALSE)




# 466. lépés – Eredeti IDEAL-fájlok keresése

kiindulo_utvonal <- dirname(gas_files[1])

cat("Kiinduló könyvtár:\n")
print(kiindulo_utvonal)

keresesi_konyvtar <- dirname(kiindulo_utvonal)

cat("\nKeresési könyvtár:\n")
print(keresesi_konyvtar)

fajlok <- list.files(
  keresesi_konyvtar,
  recursive = TRUE,
  full.names = TRUE
)

talalatok <- fajlok[
  grepl(
    "appliance|heater|heating|survey|documentation|equipment",
    fajlok,
    ignore.case = TRUE
  )
]

cat("\nReleváns fájlok:\n")
print(talalatok)


# 467. lépés – A dokumentációs és kérdőíves fájlok keresése

relevans_fajlok <- fajlok[
  grepl(
    "survey|question|documentation|appliance|equipment|heating",
    fajlok,
    ignore.case = TRUE
  ) &
    !grepl(
      "temprobe|sensor|\\.csv\\.gz$",
      fajlok,
      ignore.case = TRUE
    )
]

cat("Talált fájlok száma:", length(relevans_fajlok), "\n")

print(
  data.frame(fajl = relevans_fajlok),
  row.names = FALSE,
  max = 100
)



# 468. lépés – Kérdőíves és metaadatfájlok listázása

alapmappa <- ideal_mappa

survey_mappa <- file.path(
  alapmappa,
  "metadata_and_surveys_extracted"
)

cat("A mappa létezik:",
    dir.exists(survey_mappa), "\n")

survey_fajlok <- list.files(
  survey_mappa,
  recursive = TRUE,
  full.names = TRUE
)

cat("Fájlok száma:", length(survey_fajlok), "\n")

print(survey_fajlok)


# 469. lépés – Berendezésadatok beolvasása

library(dplyr)

appliance_data <- read.csv(
  file.path(
    survey_mappa,
    "metadata",
    "appliance.csv"
  ),
  stringsAsFactors = FALSE
)

other_appliance_data <- read.csv(
  file.path(
    survey_mappa,
    "metadata",
    "other_appliance.csv"
  ),
  stringsAsFactors = FALSE
)

cat("APPLIANCE ADATOK\n")
cat("Sorok száma:", nrow(appliance_data), "\n")
print(names(appliance_data))
print(head(appliance_data, 5))

cat("\nOTHER_APPLIANCE ADATOK\n")
cat("Sorok száma:", nrow(other_appliance_data), "\n")
print(names(other_appliance_data))
print(head(other_appliance_data, 5))





# 470. lépés – Fűtési berendezések típusai

library(dplyr)

futesi_mintazat <- paste(
  c("heat", "radiator", "boiler", "fire",
    "stove", "warm", "storage"),
  collapse = "|"
)

cat("APPLIANCE – FŰTÉSI BERENDEZÉSEK\n")

appliance_data %>%
  filter(
    if_any(
      c(applianceclass, appliancetype, appliancesubtype),
      ~ grepl(futesi_mintazat, .x, ignore.case = TRUE)
    )
  ) %>%
  group_by(
    applianceclass, powertype,
    appliancetype, appliancesubtype
  ) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    rekordok = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(haztartasok)) %>%
  print(n = Inf)

cat("\nOTHER_APPLIANCE – FŰTÉSI BERENDEZÉSEK\n")

other_appliance_data %>%
  filter(
    grepl(futesi_mintazat, appliance_name, ignore.case = TRUE)
  ) %>%
  group_by(appliance_name) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    rekordok = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(haztartasok)) %>%
  print(n = Inf)




# 472. lépés – A téli minta azonosítóinak ellenőrzése

cat("ADAT oszlopai:\n")
print(names(adat))

cat("\nADAT sorainak száma:\n")
print(nrow(adat))

cat("\nTÉLI MINTA LEHETSÉGES OBJEKTUMAI:\n")

for (obj_nev in c(
  "adat",
  "winter_main_homes",
  "winter_gas_coverage",
  "winter_electricity_home_stats"
)) {
  if (exists(obj_nev)) {
    obj <- get(obj_nev)
    
    cat("\n", obj_nev, "\n")
    cat("Sorok:", nrow(obj), "\n")
    print(names(obj))
  }
}
 


# 473. lépés – Kiegészítő fűtés a 154 téli háztartásban

library(dplyr)
library(tidyr)

futes_teli <- winter_main_homes %>%
  distinct(homeid) %>%
  left_join(
    futes_osszes %>%
      mutate(jelen = TRUE) %>%
      pivot_wider(
        names_from = futes_tipus,
        values_from = jelen,
        values_fill = FALSE
      ),
    by = "homeid"
  ) %>%
  mutate(
    across(
      -homeid,
      ~ replace_na(.x, FALSE)
    )
  )

cat("Téli háztartások száma:", nrow(futes_teli), "\n")

futes_teli %>%
  summarise(
    elektromos = sum(elektromos),
    gaz = sum(gaz),
    egyeb_tuzeloanyag = sum(egyeb_tuzeloanyag),
    barmilyen_kiegeszito = sum(
      elektromos | gaz | egyeb_tuzeloanyag
    ),
    elektromos_es_gaz = sum(elektromos & gaz),
    nincs_nyilvantartott_kiegeszito = sum(
      !elektromos & !gaz & !egyeb_tuzeloanyag
    )
  ) %>%
  print()




# 474. lépés – Azonosítók javítása és fűtési adatok összekapcsolása

library(dplyr)
library(tidyr)

futes_teli <- winter_main_homes %>%
  mutate(homeid = as.character(homeid)) %>%
  distinct(homeid) %>%
  left_join(
    futes_osszes %>%
      mutate(
        homeid = as.character(homeid),
        jelen = TRUE
      ) %>%
      pivot_wider(
        names_from = futes_tipus,
        values_from = jelen,
        values_fill = FALSE
      ),
    by = "homeid"
  ) %>%
  mutate(
    across(
      -homeid,
      ~ replace_na(.x, FALSE)
    )
  )

cat("Téli háztartások száma:", nrow(futes_teli), "\n")

futes_teli %>%
  summarise(
    elektromos = sum(elektromos),
    gaz = sum(gaz),
    egyeb_tuzeloanyag = sum(egyeb_tuzeloanyag),
    barmilyen_kiegeszito = sum(
      elektromos | gaz | egyeb_tuzeloanyag
    ),
    elektromos_es_gaz = sum(elektromos & gaz),
    nincs_nyilvantartott_kiegeszito = sum(
      !elektromos & !gaz & !egyeb_tuzeloanyag
    )
  ) %>%
  print()



# 475. lépés – A fűtési adatok összekapcsolásának ellenőrzése

library(dplyr)

cat("TÉLI HÁZTARTÁSOK AZONOSÍTÓI:\n")
print(head(winter_main_homes$homeid, 15))

cat("\nFŰTÉSI ADATOK AZONOSÍTÓI:\n")
print(head(futes_osszes$homeid, 15))

cat("\nAZONOSÍTÓK EGYEZÉSE:\n")

cat(
  "Egyező háztartások:",
  length(intersect(
    as.character(winter_main_homes$homeid),
    as.character(futes_osszes$homeid)
  )),
  "\n"
)

cat("\nFUTES_TELI SZERKEZETE:\n")
str(futes_teli)

cat("\nFUTES_TELI ELSŐ 10 SORA:\n")
print(head(futes_teli, 10))

cat("\nFUTES_TELI OSZLOPAINAK ÉRTÉKEI:\n")

for (nev in setdiff(names(futes_teli), "homeid")) {
  cat("\n", nev, ":\n")
  print(table(futes_teli[[nev]], useNA = "ifany"))
}



# 476. lépés – Azonosítók egységesítése és helyes összesítés

library(dplyr)
library(tidyr)

futes_teli <- winter_main_homes %>%
  mutate(
    homeid = as.integer(sub("^home", "", homeid))
  ) %>%
  distinct(homeid) %>%
  left_join(
    futes_osszes %>%
      mutate(
        homeid = as.integer(homeid),
        jelen = TRUE
      ) %>%
      pivot_wider(
        names_from = futes_tipus,
        values_from = jelen,
        values_fill = FALSE
      ),
    by = "homeid"
  ) %>%
  mutate(
    across(
      -homeid,
      ~ replace_na(.x, FALSE)
    )
  )

cat("Téli háztartások száma:", nrow(futes_teli), "\n")

cat(
  "Legalább egy nyilvántartott fűtőberendezéssel rendelkező háztartások:",
  sum(
    futes_teli$elektromos |
      futes_teli$gaz |
      futes_teli$egyeb_tuzeloanyag
  ),
  "\n\n"
)

eredmeny_476 <- futes_teli %>%
  summarise(
    elektromos = sum(elektromos),
    gaz = sum(gaz),
    egyeb_tuzeloanyag = sum(egyeb_tuzeloanyag),
    barmilyen_kiegeszito = sum(
      elektromos | gaz | egyeb_tuzeloanyag
    ),
    elektromos_es_gaz = sum(elektromos & gaz),
    nincs_nyilvantartott_kiegeszito = sum(
      !(elektromos | gaz | egyeb_tuzeloanyag)
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "kategoria",
    values_to = "haztartasok"
  ) %>%
  mutate(
    arany_szazalek = round(
      100 * haztartasok / nrow(futes_teli), 1
    )
  )

print(eredmeny_476, n = Inf)




# 477. lépés – Kiegészítő fűtési kategóriák helyes összesítése

library(dplyr)

eredmeny_477 <- data.frame(
  kategoria = c(
    "Elektromos fűtés",
    "Gázüzemű kiegészítő fűtés",
    "Egyéb tüzelőanyag",
    "Bármilyen nyilvántartott kiegészítő fűtés",
    "Elektromos és gázüzemű fűtés együtt",
    "Elektromos és egyéb tüzelőanyag együtt",
    "Gázüzemű és egyéb tüzelőanyag együtt",
    "Mindhárom fűtési kategória",
    "Nincs nyilvántartott kiegészítő fűtés"
  ),
  haztartasok = c(
    sum(futes_teli$elektromos),
    sum(futes_teli$gaz),
    sum(futes_teli$egyeb_tuzeloanyag),
    sum(futes_teli$elektromos |
          futes_teli$gaz |
          futes_teli$egyeb_tuzeloanyag),
    sum(futes_teli$elektromos & futes_teli$gaz),
    sum(futes_teli$elektromos & futes_teli$egyeb_tuzeloanyag),
    sum(futes_teli$gaz & futes_teli$egyeb_tuzeloanyag),
    sum(futes_teli$elektromos &
          futes_teli$gaz &
          futes_teli$egyeb_tuzeloanyag),
    sum(!(futes_teli$elektromos |
            futes_teli$gaz |
            futes_teli$egyeb_tuzeloanyag))
  )
)

eredmeny_477 <- eredmeny_477 %>%
  mutate(
    arany_szazalek = round(
      100 * haztartasok / nrow(futes_teli), 1
    )
  )

print(eredmeny_477, row.names = FALSE)




# 478. lépés – Nagy gázfogyasztási értékek
# és hosszú mérési szünetek kapcsolata

library(dplyr)

gas_intervals %>%
  filter(!is.na(gas_Wh)) %>%
  mutate(
    nagy_ertek = gas_Wh > 50000,
    hosszu_szunet = !is.na(hours_since_previous) &
      hours_since_previous > 24
  ) %>%
  count(nagy_ertek, hosszu_szunet) %>%
  group_by(nagy_ertek) %>%
  mutate(
    csoporton_beluli_arany = round(
      100 * n / sum(n), 2
    )
  ) %>%
  ungroup() %>%
  print()





# 479. lépés – Kiugró gázértékek időközeinek vizsgálata

library(dplyr)

gas_intervals %>%
  filter(!is.na(gas_Wh), gas_Wh > 50000) %>%
  mutate(
    szunet_kategoria = case_when(
      is.na(hours_since_previous) ~ "Ismeretlen",
      hours_since_previous <= 1 ~ "Legfeljebb 1 óra",
      hours_since_previous <= 6 ~ "1–6 óra",
      hours_since_previous <= 12 ~ "6–12 óra",
      hours_since_previous <= 24 ~ "12–24 óra",
      hours_since_previous <= 72 ~ "24–72 óra",
      TRUE ~ "72 óránál több"
    ),
    szunet_kategoria = factor(
      szunet_kategoria,
      levels = c(
        "Legfeljebb 1 óra",
        "1–6 óra",
        "6–12 óra",
        "12–24 óra",
        "24–72 óra",
        "72 óránál több",
        "Ismeretlen"
      )
    )
  ) %>%
  group_by(szunet_kategoria) %>%
  summarise(
    meresek_szama = n(),
    haztartasok_szama = n_distinct(homeid),
    median_gaz_kWh = round(median(gas_Wh) / 1000, 2),
    maximum_gaz_kWh = round(max(gas_Wh) / 1000, 2),
    .groups = "drop"
  ) %>%
  mutate(
    arany_szazalek = round(
      100 * meresek_szama / sum(meresek_szama), 1
    )
  ) %>%
  print(n = Inf)




# 480. lépés – Rövid időközű kiugró gázértékek háztartásonként

library(dplyr)

gas_intervals %>%
  filter(
    !is.na(gas_Wh),
    gas_Wh > 50000,
    !is.na(hours_since_previous),
    hours_since_previous <= 1
  ) %>%
  group_by(homeid) %>%
  summarise(
    kiugro_meresek = n(),
    median_gaz_kWh = round(median(gas_Wh) / 1000, 2),
    maximum_gaz_kWh = round(max(gas_Wh) / 1000, 2),
    median_idokoz_perc = round(
      median(hours_since_previous) * 60, 1
    ),
    minimum_idokoz_perc = round(
      min(hours_since_previous) * 60, 1
    ),
    elso_meres = min(datetime),
    utolso_meres = max(datetime),
    .groups = "drop"
  ) %>%
  arrange(desc(kiugro_meresek)) %>%
  print(n = Inf)





# 481. lépés – A teljes minta gázmérési fájljainak ellenőrzése

library(dplyr)

cat("Gázfájlok száma:", length(gas_files), "\n")

gas_fajl_ellenorzes <- data.frame(
  fajl = basename(gas_files),
  stringsAsFactors = FALSE
) %>%
  mutate(
    homeid = sub(".*(home[0-9]+).*", "\\1", fajl),
    ervenyes_homeid = grepl("^home[0-9]+$", homeid)
  )

cat(
  "Azonosítható háztartások száma:",
  n_distinct(
    gas_fajl_ellenorzes$homeid[
      gas_fajl_ellenorzes$ervenyes_homeid
    ]
  ),
  "\n"
)

cat(
  "Azonosító nélküli fájlok:",
  sum(!gas_fajl_ellenorzes$ervenyes_homeid),
  "\n"
)

cat("\nElső 15 gázfájl:\n")
print(head(gas_fajl_ellenorzes, 15))

cat("\nFájlok száma háztartásonként:\n")
gas_fajl_ellenorzes %>%
  filter(ervenyes_homeid) %>%
  count(homeid, name = "fajlok_szama") %>%
  summarise(
    haztartasok = n(),
    minimum_fajl = min(fajlok_szama),
    median_fajl = median(fajlok_szama),
    maximum_fajl = max(fajlok_szama)
  ) %>%
  print()




# 482. lépés – Az eredeti gázmérési fájl szerkezete

library(dplyr)

gas_pelda <- read.csv(
  gzfile(gas_files[1]),
  nrows = 10
)

cat("Vizsgált fájl:\n")
print(basename(gas_files[1]))

cat("\nOszlopnevek:\n")
print(names(gas_pelda))

cat("\nAdattípusok:\n")
str(gas_pelda)

cat("\nElső 10 megfigyelés:\n")
print(gas_pelda, row.names = FALSE)




# 483. lépés – Gázmérési fájl helyes beolvasása

library(dplyr)

gas_pelda_helyes <- read.csv(
  gzfile(gas_files[1]),
  header = FALSE,
  col.names = c("datetime", "gas_Wh"),
  stringsAsFactors = FALSE
)

cat("Megfigyelések száma:",
    nrow(gas_pelda_helyes), "\n")

cat("\nElső 10 mérés:\n")
print(head(gas_pelda_helyes, 10))

cat("\nUtolsó 5 mérés:\n")
print(tail(gas_pelda_helyes, 5))

cat("\nHiányzó értékek:\n")
print(colSums(is.na(gas_pelda_helyes)))

cat("\nGázfogyasztási értékek összefoglalása:\n")
print(summary(gas_pelda_helyes$gas_Wh))




# 484. lépés – Teljes IDEAL-minta gázadatainak beolvasása

library(dplyr)
library(purrr)
library(lubridate)

gas_teljes <- map2_dfr(
  gas_files,
  seq_along(gas_files),
  function(fajl, i) {
    
    adat <- read.csv(
      gzfile(fajl),
      header = FALSE,
      col.names = c("datetime", "gas_Wh")
    )
    
    adat %>%
      mutate(
        homeid = sub(
          ".*(home[0-9]+).*",
          "\\1",
          basename(fajl)
        ),
        datetime = ymd_hms(datetime, quiet = TRUE)
      ) %>%
      select(homeid, datetime, gas_Wh)
  }
)

gas_teljes <- gas_teljes %>%
  arrange(homeid, datetime) %>%
  group_by(homeid) %>%
  mutate(
    hours_since_previous = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  ) %>%
  ungroup()

gas_teljes_lefedettseg <- gas_teljes %>%
  group_by(homeid) %>%
  summarise(
    rekordok = n(),
    elso_meres = min(datetime, na.rm = TRUE),
    utolso_meres = max(datetime, na.rm = TRUE),
    megfigyelt_napok = as.numeric(
      difftime(utolso_meres, elso_meres, units = "days")
    ),
    szunetek_24ora_felett = sum(
      hours_since_previous > 24,
      na.rm = TRUE
    ),
    legnagyobb_szunet_ora = max(
      hours_since_previous,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("Háztartások száma:",
    n_distinct(gas_teljes$homeid), "\n")

cat("Összes mérési rekord:",
    nrow(gas_teljes), "\n")

cat("Hiányzó időbélyegek:",
    sum(is.na(gas_teljes$datetime)), "\n")

cat("\nHáztartási lefedettség összefoglalása:\n")

gas_teljes_lefedettseg %>%
  select(
    rekordok,
    megfigyelt_napok,
    szunetek_24ora_felett,
    legnagyobb_szunet_ora
  ) %>%
  summary() %>%
  print()


# 485. lépés – Kiugró gázértékek és hosszú időközök
# Teljes IDEAL-minta: 255 háztartás

library(dplyr)

gas_teljes %>%
  filter(!is.na(gas_Wh)) %>%
  mutate(
    nagy_ertek = gas_Wh > 50000,
    
    idokoz_kategoria = case_when(
      is.na(hours_since_previous) ~ "Ismeretlen",
      hours_since_previous <= 1 ~ "Legfeljebb 1 óra",
      hours_since_previous <= 6 ~ "1–6 óra",
      hours_since_previous <= 12 ~ "6–12 óra",
      hours_since_previous <= 24 ~ "12–24 óra",
      hours_since_previous <= 72 ~ "24–72 óra",
      TRUE ~ "72 óránál több"
    ),
    
    idokoz_kategoria = factor(
      idokoz_kategoria,
      levels = c(
        "Legfeljebb 1 óra",
        "1–6 óra",
        "6–12 óra",
        "12–24 óra",
        "24–72 óra",
        "72 óránál több",
        "Ismeretlen"
      )
    )
  ) %>%
  group_by(nagy_ertek, idokoz_kategoria) %>%
  summarise(
    meresek = n(),
    haztartasok = n_distinct(homeid),
    median_gaz_kWh = round(median(gas_Wh) / 1000, 2),
    maximum_gaz_kWh = round(max(gas_Wh) / 1000, 2),
    .groups = "drop"
  ) %>%
  group_by(nagy_ertek) %>%
  mutate(
    arany_szazalek = round(
      100 * meresek / sum(meresek), 2
    )
  ) %>%
  ungroup() %>%
  arrange(desc(nagy_ertek), idokoz_kategoria) %>%
  print(n = Inf)


# 486. lépés – Kiugró értékek energiahozzájárulása

library(dplyr)

gas_teljes %>%
  filter(!is.na(gas_Wh)) %>%
  mutate(
    kategoria = case_when(
      gas_Wh <= 50000 ~ "Legfeljebb 50 kWh",
      hours_since_previous > 24 ~
        "50 kWh felett, 24 órán túli időköz",
      TRUE ~ "50 kWh felett, legfeljebb 24 óra"
    )
  ) %>%
  group_by(kategoria) %>%
  summarise(
    meresek = n(),
    haztartasok = n_distinct(homeid),
    osszes_gaz_kWh = sum(gas_Wh) / 1000,
    .groups = "drop"
  ) %>%
  mutate(
    meresek_aranya = round(
      100 * meresek / sum(meresek), 3
    ),
    energia_aranya = round(
      100 * osszes_gaz_kWh / sum(osszes_gaz_kWh), 2
    ),
    osszes_gaz_kWh = round(osszes_gaz_kWh, 1)
  ) %>%
  print(n = Inf)



# 487. lépés – A 20 legnagyobb nyers gázérték

library(dplyr)

gas_teljes %>%
  arrange(desc(gas_Wh)) %>%
  slice_head(n = 20) %>%
  mutate(
    gas_kWh = round(gas_Wh / 1000, 2),
    impulzusok_szama = gas_Wh / 316
  ) %>%
  select(
    homeid,
    datetime,
    gas_kWh,
    hours_since_previous,
    impulzusok_szama
  ) %>%
  print(n = 20, width = Inf)



# 488. lépés – home202 kiugró értékének környezete

library(dplyr)

gas_teljes %>%
  filter(
    homeid == "home202",
    datetime >= as.POSIXct("2018-04-15 22:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2018-04-17 22:00:00", tz = "UTC")
  ) %>%
  mutate(
    gas_kWh = round(gas_Wh / 1000, 3)
  ) %>%
  select(
    datetime,
    gas_kWh,
    hours_since_previous
  ) %>%
  print(n = Inf)





# 489. lépés – home202 eredeti gázadatainak ellenőrzése

library(dplyr)

home202_fajl <- gas_files[
  grepl("home202_", basename(gas_files))
]

home202_nyers <- read.csv(
  gzfile(home202_fajl),
  header = FALSE,
  col.names = c("datetime", "gas_Wh")
)

home202_nyers %>%
  filter(
    datetime >= "2018-04-16 19:00:00",
    datetime <= "2018-04-17 01:00:00"
  ) %>%
  mutate(
    gas_kWh = gas_Wh / 1000,
    oszthato_316_tal = gas_Wh %% 316 == 0
  ) %>%
  print(n = Inf, width = Inf)




# 489. lépés – Javított megjelenítés

library(dplyr)

home202_nyers %>%
  filter(
    datetime >= "2018-04-16 19:00:00",
    datetime <= "2018-04-17 01:00:00"
  ) %>%
  mutate(
    gas_kWh = gas_Wh / 1000,
    oszthato_316_tal = gas_Wh %% 316 == 0
  ) %>%
  tibble::as_tibble() %>%
  print(n = Inf, width = Inf)



# 490. lépés – home202 gázadatainak felbontása

library(dplyr)

home202_nyers %>%
  summarise(
    rekordok = n(),
    oszthato_316_tal_db = sum(gas_Wh %% 316 == 0, na.rm = TRUE),
    oszthato_316_tal_szazalek = round(
      100 * mean(gas_Wh %% 316 == 0, na.rm = TRUE), 2
    ),
    kulonbozo_ertekek = n_distinct(gas_Wh),
    legkisebb_pozitiv_Wh = min(gas_Wh[gas_Wh > 0], na.rm = TRUE)
  ) %>%
  print()

home202_nyers %>%
  count(gas_Wh, sort = TRUE) %>%
  slice_head(n = 15) %>%
  tibble::as_tibble() %>%
  print(n = Inf)




# 491. lépés – Gázértékek oszthatósága háztartásonként

library(dplyr)

gas_teljes %>%
  filter(!is.na(gas_Wh), gas_Wh > 0) %>%
  group_by(homeid) %>%
  summarise(
    rekordok = n(),
    oszthato_316_szazalek =
      round(100 * mean(gas_Wh %% 316 == 0), 2),
    oszthato_112_szazalek =
      round(100 * mean(gas_Wh %% 112 == 0), 2),
    .groups = "drop"
  ) %>%
  summarise(
    haztartasok = n(),
    tobbseg_316 = sum(oszthato_316_szazalek > 50),
    tobbseg_112 = sum(oszthato_112_szazalek > 50),
    egyik_sem = sum(
      oszthato_316_szazalek <= 50 &
        oszthato_112_szazalek <= 50
    ),
    median_316_szazalek = median(oszthato_316_szazalek),
    median_112_szazalek = median(oszthato_112_szazalek)
  ) %>%
  print()



# 492. lépés – Téli gázlefedettség ellenőrzése

library(dplyr)

data.frame(
  adatforras = c(
    "Teljes gázadatbázis",
    "2017–2018-as tél, összes háztartás",
    "Korábbi téli gas_intervals"
  ),
  haztartasok = c(
    n_distinct(gas_teljes$homeid),
    gas_teljes %>%
      filter(
        datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
        datetime < as.POSIXct("2018-03-01", tz = "UTC")
      ) %>%
      summarise(n = n_distinct(homeid)) %>%
      pull(n),
    n_distinct(gas_intervals$homeid)
  )
)



# 493. lépés – Téli főminta és gázadatok egyeztetése

library(dplyr)

fo_minta_id <- winter_main_homes %>%
  as.character() %>%
  sub("^home", "", x = _) %>%
  unique()

teli_gaz_id <- gas_teljes %>%
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  ) %>%
  pull(homeid) %>%
  sub("^home", "", x = _) %>%
  unique()

data.frame(
  mutato = c(
    "Téli főminta",
    "Főmintából téli gázadattal",
    "Főmintából téli gázadat nélkül"
  ),
  haztartasok = c(
    length(fo_minta_id),
    length(intersect(fo_minta_id, teli_gaz_id)),
    length(setdiff(fo_minta_id, teli_gaz_id))
  )
) %>%
  print(row.names = FALSE)

cat(
  "\nTéli gázadat nélküli háztartások:",
  paste(setdiff(fo_minta_id, teli_gaz_id), collapse = ", "),
  "\n"
)



# 493. lépés – Téli főminta és gázadatok egyeztetése

library(dplyr)

fo_minta_id <- unique(
  sub("^home", "", as.character(winter_main_homes))
)

teli_gaz_id <- gas_teljes %>%
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  ) %>%
  pull(homeid)

teli_gaz_id <- unique(
  sub("^home", "", as.character(teli_gaz_id))
)

data.frame(
  mutato = c(
    "Téli főminta",
    "Főmintából téli gázadattal",
    "Főmintából téli gázadat nélkül"
  ),
  haztartasok = c(
    length(fo_minta_id),
    length(intersect(fo_minta_id, teli_gaz_id)),
    length(setdiff(fo_minta_id, teli_gaz_id))
  )
) %>%
  print(row.names = FALSE)

cat(
  "\nTéli gázadat nélküli háztartások:",
  paste(setdiff(fo_minta_id, teli_gaz_id), collapse = ", "),
  "\n"
)



# 493. lépés – A téli főminta szerkezetének ellenőrzése

class(winter_main_homes)
dim(winter_main_homes)
names(winter_main_homes)
head(winter_main_homes)



# 493. lépés – Téli főminta és nyers gázadatok egyeztetése

library(dplyr)

fo_minta_id <- unique(winter_main_homes$homeid)

teli_gaz_id <- gas_teljes %>%
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  ) %>%
  pull(homeid) %>%
  unique()

data.frame(
  mutato = c(
    "Téli főminta",
    "Főmintából téli gázadattal",
    "Főmintából téli gázadat nélkül"
  ),
  haztartasok = c(
    length(fo_minta_id),
    length(intersect(fo_minta_id, teli_gaz_id)),
    length(setdiff(fo_minta_id, teli_gaz_id))
  )
) %>%
  print(row.names = FALSE)

cat(
  "\nTéli gázadat nélküli háztartások:",
  paste(setdiff(fo_minta_id, teli_gaz_id), collapse = ", "),
  "\n"
)




# 494. lépés – Téli gázrekordok időbeli sűrűsége

library(dplyr)
library(lubridate)

teli_gaz_suruseg <- gas_teljes %>%
  filter(
    homeid %in% winter_main_homes$homeid,
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  ) %>%
  mutate(ora = floor_date(datetime, unit = "hour")) %>%
  group_by(homeid) %>%
  summarise(
    rekordok = n(),
    rogzitett_orak = n_distinct(ora),
    orak_aranya_szazalek = round(
      100 * rogzitett_orak / 2160, 1
    ),
    .groups = "drop"
  )

teli_gaz_suruseg %>%
  summarise(
    haztartasok = n(),
    median_rogzitett_orak = median(rogzitett_orak),
    median_oraarany = median(orak_aranya_szazalek),
    minimum_oraarany = min(orak_aranya_szazalek),
    maximum_oraarany = max(orak_aranya_szazalek),
    legalabb_75_szazalek = sum(orak_aranya_szazalek >= 75),
    legalabb_50_szazalek = sum(orak_aranya_szazalek >= 50),
    kevesebb_mint_25_szazalek = sum(orak_aranya_szazalek < 25)
  ) %>%
  print()




# 495. lépés – Téli gázrekordok sűrűségi kategóriái

library(dplyr)

teli_gaz_suruseg %>%
  summarise(
    haztartasok = n(),
    legalabb_75_szazalek = sum(orak_aranya_szazalek >= 75),
    legalabb_50_szazalek = sum(orak_aranya_szazalek >= 50),
    kevesebb_mint_25_szazalek = sum(orak_aranya_szazalek < 25)
  ) %>%
  tibble::as_tibble() %>%
  print(width = Inf)




# 496. lépés – A két tél gázrekordjainak összehasonlítása

library(dplyr)
library(lubridate)

ket_tel_gaz <- gas_teljes %>%
  mutate(
    tel = case_when(
      datetime >= as.POSIXct("2016-12-01", tz = "UTC") &
        datetime < as.POSIXct("2017-03-01", tz = "UTC") ~ "2016–2017",
      
      datetime >= as.POSIXct("2017-12-01", tz = "UTC") &
        datetime < as.POSIXct("2018-03-01", tz = "UTC") ~ "2017–2018",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(tel)) %>%
  mutate(ora = floor_date(datetime, "hour")) %>%
  group_by(tel, homeid) %>%
  summarise(
    rogzitett_orak = n_distinct(ora),
    oraarany = 100 * rogzitett_orak / 2160,
    .groups = "drop"
  )

ket_tel_gaz %>%
  group_by(tel) %>%
  summarise(
    haztartasok = n(),
    median_oraarany = round(median(oraarany), 1),
    atlag_oraarany = round(mean(oraarany), 1),
    legalabb_75 = sum(oraarany >= 75),
    legalabb_50 = sum(oraarany >= 50),
    kevesebb_25 = sum(oraarany < 25),
    .groups = "drop"
  ) %>%
  print(width = Inf)




# 497. lépés – Gázrekordok száma óránként

library(dplyr)
library(lubridate)

gas_teljes %>%
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  ) %>%
  mutate(ora = floor_date(datetime, "hour")) %>%
  count(homeid, ora, name = "rekord_db") %>%
  summarise(
    haztartasok = n_distinct(homeid),
    rogzitett_haztartas_orak = n(),
    egy_rekordos_orak = sum(rekord_db == 1),
    tobb_rekordos_orak = sum(rekord_db > 1),
    maximum_rekord_orankent = max(rekord_db),
    .groups = "drop"
  ) %>%
  print(width = Inf)



# 498. lépés – Teljes gázadatállomány szerkezete

cat("Változónevek:\n")
print(names(gas_teljes))

cat("\nVáltozók típusa:\n")
str(gas_teljes)

cat("\nElső 10 rekord:\n")
print(head(gas_teljes, 10), width = Inf)





# 499. lépés – A gázfogyasztási értékek ellenőrzése
# Teljes minta, teljes időszak

library(dplyr)

gas_teljes %>%
  summarise(
    osszes_rekord = n(),
    haztartasok = n_distinct(homeid),
    nulla_ertek = sum(gas_Wh == 0, na.rm = TRUE),
    negativ_ertek = sum(gas_Wh < 0, na.rm = TRUE),
    hianyzo_ertek = sum(is.na(gas_Wh)),
    pozitiv_ertek = sum(gas_Wh > 0, na.rm = TRUE),
    nullas_haztartasok = n_distinct(homeid[!is.na(gas_Wh) & gas_Wh == 0]),
    .groups = "drop"
  ) %>%
  print(width = Inf)



# 500. lépés – Nulla és negatív gázértékek környezete

library(dplyr)

gas_teljes %>%
  group_by(homeid) %>%
  arrange(datetime, .by_group = TRUE) %>%
  mutate(
    elozo_gaz_Wh = lag(gas_Wh),
    kovetkezo_gaz_Wh = lead(gas_Wh),
    elozo_idopont = lag(datetime),
    kovetkezo_idopont = lead(datetime)
  ) %>%
  ungroup() %>%
  filter(gas_Wh <= 0) %>%
  select(
    homeid, datetime, gas_Wh,
    hours_since_previous,
    elozo_idopont, elozo_gaz_Wh,
    kovetkezo_idopont, kovetkezo_gaz_Wh
  ) %>%
  print(width = Inf)




# 501. lépés – Időközök és gázfogyasztás kapcsolata
# Teljes minta, teljes időszak

library(dplyr)

gas_teljes %>%
  filter(
    !is.na(hours_since_previous),
    hours_since_previous > 0,
    gas_Wh > 0
  ) %>%
  mutate(
    idokoz = case_when(
      hours_since_previous <= 1 ~ "1. Legfeljebb 1 óra",
      hours_since_previous <= 6 ~ "2. 1–6 óra",
      hours_since_previous <= 12 ~ "3. 6–12 óra",
      hours_since_previous <= 24 ~ "4. 12–24 óra",
      hours_since_previous <= 72 ~ "5. 24–72 óra",
      TRUE ~ "6. Több mint 72 óra"
    )
  ) %>%
  group_by(idokoz) %>%
  summarise(
    rekordok = n(),
    haztartasok = n_distinct(homeid),
    median_gaz_Wh = median(gas_Wh),
    atlag_gaz_Wh = round(mean(gas_Wh), 1),
    p90_gaz_Wh = round(
      as.numeric(quantile(gas_Wh, 0.90)), 1
    ),
    kiugro_50k_felett = sum(gas_Wh > 50000),
    .groups = "drop"
  ) %>%
  print(width = Inf)



# 502. lépés – Kiugró gázértékek időközre vetítve
# Teljes minta, teljes időszak

library(dplyr)

gas_teljes %>%
  filter(
    !is.na(hours_since_previous),
    hours_since_previous > 0,
    gas_Wh > 50000
  ) %>%
  mutate(
    idokoz_csoport = case_when(
      hours_since_previous <= 1 ~ "1. Legfeljebb 1 óra",
      hours_since_previous <= 24 ~ "2. 1–24 óra",
      hours_since_previous <= 72 ~ "3. 24–72 óra",
      TRUE ~ "4. Több mint 72 óra"
    ),
    atlag_Wh_orankent = gas_Wh / hours_since_previous
  ) %>%
  group_by(idokoz_csoport) %>%
  summarise(
    rekordok = n(),
    median_eredeti_Wh = round(median(gas_Wh)),
    median_atlag_Wh_orankent = round(median(atlag_Wh_orankent)),
    p90_atlag_Wh_orankent = round(
      as.numeric(quantile(atlag_Wh_orankent, 0.90))
    ),
    maximum_atlag_Wh_orankent = round(max(atlag_Wh_orankent)),
    .groups = "drop"
  ) %>%
  print(width = Inf)





# 503. lépés – Kiugró gázértékek szomszédos rekordjai
# Teljes minta, teljes időszak

library(dplyr)

gas_teljes %>%
  group_by(homeid) %>%
  arrange(datetime, .by_group = TRUE) %>%
  mutate(
    elozo_Wh = lag(gas_Wh),
    kovetkezo_Wh = lead(gas_Wh),
    kovetkezo_idokoz = as.numeric(
      difftime(lead(datetime), datetime, units = "hours")
    )
  ) %>%
  ungroup() %>%
  filter(
    gas_Wh > 50000,
    !is.na(hours_since_previous),
    hours_since_previous > 0
  ) %>%
  mutate(
    idokoz_csoport = case_when(
      hours_since_previous <= 1 ~ "1. Legfeljebb 1 óra",
      hours_since_previous <= 24 ~ "2. 1–24 óra",
      hours_since_previous <= 72 ~ "3. 24–72 óra",
      TRUE ~ "4. Több mint 72 óra"
    ),
    szomszed_median = if_else(
      !is.na(elozo_Wh) & !is.na(kovetkezo_Wh) &
        elozo_Wh > 0 & kovetkezo_Wh > 0,
      (elozo_Wh + kovetkezo_Wh) / 2,
      NA_real_
    ),
    kiugras_aranya = gas_Wh / szomszed_median
  ) %>%
  group_by(idokoz_csoport) %>%
  summarise(
    rekordok = n(),
    osszehasonlithato = sum(!is.na(kiugras_aranya)),
    median_kiugras_arany = round(
      median(kiugras_aranya, na.rm = TRUE), 1
    ),
    legalabb_10_szeres = sum(
      kiugras_aranya >= 10, na.rm = TRUE
    ),
    kovetkezo_rekord_1_oran_belul = sum(
      kovetkezo_idokoz <= 1, na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  print(width = Inf)




# 504. lépés – Hosszú szünetek utáni kiugrások esetei
# Teljes minta, teljes időszak

library(dplyr)

gas_teljes %>%
  group_by(homeid) %>%
  arrange(datetime, .by_group = TRUE) %>%
  mutate(
    elozo_Wh = lag(gas_Wh),
    kovetkezo_Wh = lead(gas_Wh),
    kovetkezo_idokoz = as.numeric(
      difftime(lead(datetime), datetime, units = "hours")
    )
  ) %>%
  ungroup() %>%
  filter(
    hours_since_previous > 24,
    gas_Wh > 50000
  ) %>%
  mutate(
    atlag_kWh_orankent = round(
      gas_Wh / hours_since_previous / 1000, 2
    )
  ) %>%
  arrange(desc(gas_Wh)) %>%
  select(
    homeid, datetime, gas_Wh,
    hours_since_previous,
    atlag_kWh_orankent,
    elozo_Wh, kovetkezo_Wh,
    kovetkezo_idokoz
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)




# 505. lépés – Hosszú szünetek utáni nagy értékek súlya
# Teljes minta, teljes időszak

library(dplyr)

gaz_hatas <- gas_teljes %>%
  filter(gas_Wh > 0) %>%
  mutate(
    gyanus_osszevont = !is.na(hours_since_previous) &
      hours_since_previous > 24 &
      gas_Wh > 50000
  )

gaz_hatas %>%
  summarise(
    osszes_rekord = n(),
    erintett_rekord = sum(gyanus_osszevont),
    erintett_haztartas = n_distinct(homeid[gyanus_osszevont]),
    osszes_kWh = round(sum(gas_Wh) / 1000),
    erintett_kWh = round(sum(gas_Wh[gyanus_osszevont]) / 1000),
    erintett_energia_szazalek = round(
      100 * sum(gas_Wh[gyanus_osszevont]) / sum(gas_Wh), 2
    )
  ) %>%
  print(width = Inf)

gaz_hatas %>%
  filter(gyanus_osszevont) %>%
  group_by(homeid) %>%
  summarise(
    rekordok = n(),
    osszes_kWh = round(sum(gas_Wh) / 1000),
    .groups = "drop"
  ) %>%
  arrange(desc(osszes_kWh)) %>%
  slice_head(n = 10) %>%
  print(width = Inf)




# 506. lépés – Hosszú szünetek utáni nagy értékek
# súlya a fő téli mintában

library(dplyr)

gaz_tel_fo <- gas_teljes %>%
  filter(
    homeid %in% winter_main_homes$homeid,
    datetime >= as.POSIXct("2017-12-01"),
    datetime < as.POSIXct("2018-03-01"),
    gas_Wh > 0
  ) %>%
  mutate(
    gyanus_osszevont =
      !is.na(hours_since_previous) &
      hours_since_previous > 24 &
      gas_Wh > 50000
  )

gaz_tel_fo %>%
  summarise(
    haztartasok = n_distinct(homeid),
    osszes_rekord = n(),
    megjelolt_rekord = sum(gyanus_osszevont),
    erintett_haztartas = n_distinct(
      homeid[gyanus_osszevont]
    ),
    osszes_kWh = round(sum(gas_Wh) / 1000),
    megjelolt_kWh = round(
      sum(gas_Wh[gyanus_osszevont]) / 1000
    ),
    megjelolt_szazalek = round(
      100 * sum(gas_Wh[gyanus_osszevont]) /
        sum(gas_Wh), 2
    )
  ) %>%
  print(width = Inf)

gaz_tel_fo %>%
  group_by(homeid) %>%
  summarise(
    osszes_kWh = sum(gas_Wh) / 1000,
    megjelolt_kWh = sum(
      gas_Wh[gyanus_osszevont]
    ) / 1000,
    megjelolt_szazalek = round(
      100 * megjelolt_kWh / osszes_kWh, 1
    ),
    .groups = "drop"
  ) %>%
  filter(megjelolt_kWh > 0) %>%
  arrange(desc(megjelolt_szazalek)) %>%
  slice_head(n = 10) %>%
  print(width = Inf)


# 507. lépés – A home100 nyers gázfájljának azonosítása

cat("Aktuális munkakönyvtár:\n")
print(getwd())

fajlok <- list.files(
  path = ".",
  pattern = "home100",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

cat("\nHome100-hoz tartozó fájlok:\n")
print(fajlok)




# Nyers gázadatok – fájl kiválasztása

nyers_gaz_fajl <- file.choose()

cat("Kiválasztott fájl:\n")
print(nyers_gaz_fajl)


# IDEAL-adatbázis mappájának megadása

ideal_gyoker <- readline(
  "Illeszd be az IDEAL-mappa elérési útját: "
)

cat("Megadott útvonal:\n")
print(ideal_gyoker)

cat("Létezik a mappa?\n")
print(dir.exists(ideal_gyoker))


# IDEAL – órás gázadatok fájljainak keresése

gaz_mappa <- file.path(ideal_mappa, "kibontás/auxiliarydata/hourly_readings")

cat("Mappa létezik:", dir.exists(gaz_mappa), "\n")

gaz_fajlok <- list.files(
  path = gaz_mappa,
  pattern = "gas-pulse_gas\\.csv$",
  full.names = TRUE
)

cat("Talált gázfájlok száma:", length(gaz_fajlok), "\n")

cat("\nAz első 10 gázfájl:\n")
print(head(basename(gaz_fajlok), 10))

cat("\nA home100 fájlja:\n")
print(grep("^home100_", gaz_fajlok, value = TRUE,
           ignore.case = TRUE))




# 512. lépés – Gázfájlok keresése javított módszerrel

osszes_fajl <- list.files(
  gaz_mappa,
  full.names = TRUE
)

gaz_fajlok <- osszes_fajl[
  grepl(
    "gas-pulse_gas.csv",
    basename(osszes_fajl),
    fixed = TRUE
  )
]

cat("Összes fájl:", length(osszes_fajl), "\n")
cat("Gázfájlok:", length(gaz_fajlok), "\n")

cat("\nElső 5 gázfájl:\n")
print(head(basename(gaz_fajlok), 5))

cat("\nHome100 gázfájlja:\n")
print(
  gaz_fajlok[
    grepl("home100_", basename(gaz_fajlok), fixed = TRUE)
  ]
)




# 513. lépés – A home100 eredeti gázadatainak megtekintése

home100_fajl <- gaz_fajlok[
  grepl("home100_", basename(gaz_fajlok), fixed = TRUE)
]

kapcsolat <- gzfile(home100_fajl, open = "rt")

elso_sorok <- readLines(kapcsolat, n = 10)

close(kapcsolat)

cat("A home100 gázfájljának első 10 sora:\n")
print(elso_sorok)




# 514. lépés – A gas_teljes teljességének ellenőrzése

eredeti_sorok <- vapply(
  gaz_fajlok,
  function(fajl) {
    kapcsolat <- gzfile(fajl, open = "rt")
    sorok <- length(readLines(kapcsolat, warn = FALSE))
    close(kapcsolat)
    sorok
  },
  integer(1)
)

cat("Eredeti gázfájlok száma:", length(gaz_fajlok), "\n")
cat("Eredeti rekordok összesen:", sum(eredeti_sorok), "\n")
cat("gas_teljes rekordjai:", nrow(gas_teljes), "\n")
cat("Egyezik a rekordszám:",
    sum(eredeti_sorok) == nrow(gas_teljes), "\n")


# 515. lépés – IDEAL dokumentációs fájlok keresése

ideal_gyoker <- dirname(dirname(dirname(gaz_mappa)))

dokumentumok <- list.files(
  ideal_gyoker,
  recursive = TRUE,
  full.names = TRUE
)

dokumentumok <- dokumentumok[
  grepl(
    "readme|documentation|description|metadata|dictionary",
    basename(dokumentumok),
    ignore.case = TRUE
  )
]

cat("Talált dokumentációs fájlok:", length(dokumentumok), "\n")
print(dokumentumok)






# 516. lépés – Az IDEAL README tartalmának megtekintése

readme_fajl <- dokumentumok[
  basename(dokumentumok) == "00README.txt"
]

readme_sorok <- readLines(
  readme_fajl,
  warn = FALSE
)

cat("README sorainak száma:", length(readme_sorok), "\n")

cat("\nA README teljes tartalma:\n")
cat(paste(readme_sorok, collapse = "\n"))




# 518. lépés – Hourly propagation adatok keresése

aux_mappa <- dirname(gaz_mappa)

cat("Auxiliary mappa:\n")
print(aux_mappa)

cat("\nAlmappák és fájlok:\n")
print(list.files(aux_mappa))

cat("\nPropagation nevű fájlok vagy mappák:\n")
print(
  list.files(
    aux_mappa,
    pattern = "propagation",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  ) |> head(20)
)



# 519. lépés – A propagation_per_home.csv megvizsgálása

prop_fajl <- file.path(
  aux_mappa,
  "propagation",
  "propagation_per_home.csv"
)

cat("Fájl létezik:", file.exists(prop_fajl), "\n")

prop_elso_sorok <- readLines(
  prop_fajl,
  n = 10,
  warn = FALSE
)

cat("\nA fájl első 10 sora:\n")
print(prop_elso_sorok)




# 520. lépés – Home100 adatátviteli arányai

prop_home100 <- read.csv(
  prop_fajl,
  check.names = FALSE
)[, c("time", "100")]

names(prop_home100) <- c("time", "propagation")

cat("Rekordok száma:", nrow(prop_home100), "\n")

cat("\nAz első 10 pozitív adatátviteli érték:\n")
print(
  head(
    prop_home100[prop_home100$propagation > 0, ],
    10
  )
)

cat("\nAdatátviteli arányok összefoglalása:\n")
print(summary(prop_home100$propagation))

cat("\nNulla adatátviteli arányú órák száma:\n")
print(sum(prop_home100$propagation == 0, na.rm = TRUE))






# 521. lépés – Home100 propagation a gázmérési időszakban

home100_gaz <- gas_teljes[
  gas_teljes$homeid == "home100",
]

gaz_idok <- as.POSIXct(
  home100_gaz$datetime,
  tz = "UTC"
)

prop_idok <- as.POSIXct(
  prop_home100$time,
  tz = "UTC"
)

kezdet <- min(gaz_idok, na.rm = TRUE)
veg <- max(gaz_idok, na.rm = TRUE)

prop_aktiv <- prop_home100[
  prop_idok >= kezdet &
    prop_idok < veg + 3600,
]

cat("Gázmérés kezdete:", format(kezdet), "\n")
cat("Gázmérés vége:", format(veg), "\n")

cat("\nVizsgált propagation órák:",
    nrow(prop_aktiv), "\n")

cat("Nulla adatátviteli arányú órák:",
    sum(prop_aktiv$propagation == 0, na.rm = TRUE), "\n")

cat("Pozitív adatátviteli arányú órák:",
    sum(prop_aktiv$propagation > 0, na.rm = TRUE), "\n")

cat("\nAdatátviteli arányok összefoglalása:\n")
print(summary(prop_aktiv$propagation))





# 522. lépés – Home100 gázrekordok és propagation összevetése

prop_aktiv$ora <- as.POSIXct(
  format(
    as.POSIXct(prop_aktiv$time, tz = "UTC"),
    "%Y-%m-%d %H:00:00"
  ),
  tz = "UTC"
)

gaz_orak <- unique(
  as.POSIXct(
    format(gaz_idok, "%Y-%m-%d %H:00:00"),
    tz = "UTC"
  )
)

prop_aktiv$van_gazrekord <- prop_aktiv$ora %in% gaz_orak

cat("Vizsgált órák:", nrow(prop_aktiv), "\n")

cat("Gázrekorddal rendelkező órák:",
    sum(prop_aktiv$van_gazrekord), "\n")

cat("Gázrekord nélküli órák:",
    sum(!prop_aktiv$van_gazrekord), "\n")

cat("\nGázrekord nélküli órák megoszlása:\n")

print(
  table(
    gazrekord = prop_aktiv$van_gazrekord,
    adatvitel = ifelse(
      prop_aktiv$propagation > 0,
      "Pozitív",
      "Nulla"
    )
  )
)



# 523. lépés – Propagation mappa teljes tartalma

prop_mappa <- file.path(aux_mappa, "propagation")

prop_fajlok <- list.files(
  prop_mappa,
  full.names = TRUE,
  recursive = TRUE
)

cat("Propagation fájlok száma:",
    length(prop_fajlok), "\n")

cat("\nA fájlok nevei:\n")
print(basename(prop_fajlok))

cat("\nAz első 10 teljes elérési út:\n")
print(head(prop_fajlok, 10))


# 524. lépés – Home100 gázszenzor propagation adatainak vizsgálata

prop_gaz_fajl <- prop_fajlok[
  grepl(
    "^home100_.*gas-pulse_gas\\.csv\\.gz$",
    basename(prop_fajlok)
  )
]

cat("Talált fájlok száma:",
    length(prop_gaz_fajl), "\n")

cat("\nFájl:\n")
print(prop_gaz_fajl)

if (length(prop_gaz_fajl) == 1) {
  
  cat("\nElső 10 sor:\n")
  
  print(
    readLines(
      gzfile(prop_gaz_fajl, open = "rt"),
      n = 10,
      warn = FALSE
    )
  )
}





# 525. lépés – Home100 gázszenzor adatátviteli adatainak összefoglalása

prop_gaz100 <- read.csv(
  gzfile(prop_gaz_fajl, open = "rt"),
  header = FALSE,
  col.names = c("time", "propagation")
)

cat("Rekordok száma:", nrow(prop_gaz100), "\n")

cat("\nElső és utolsó időpont:\n")
print(head(prop_gaz100$time, 1))
print(tail(prop_gaz100$time, 1))

cat("\nGázszenzor adatátviteli arányának összefoglalása:\n")
print(summary(prop_gaz100$propagation))

cat("\nNulla adatátviteli arányú órák:",
    sum(prop_gaz100$propagation == 0, na.rm = TRUE), "\n")

cat("Pozitív adatátviteli arányú órák:",
    sum(prop_gaz100$propagation > 0, na.rm = TRUE), "\n")

cat("\nHiányzó értékek:",
    sum(is.na(prop_gaz100$propagation)), "\n")

cat("\nDuplikált időpontok:",
    sum(duplicated(prop_gaz100$time)), "\n")






# 526. lépés – Gázrekordok és gázszenzor-propagation összevetése

prop_gaz100$ora <- as.POSIXct(
  substr(prop_gaz100$time, 1, 19),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

prop_gaz100$ora <- as.POSIXct(
  format(prop_gaz100$ora, "%Y-%m-%d %H:00:00", tz = "UTC"),
  tz = "UTC"
)

# A korábban létrehozott órás táblához kapcsoljuk
osszevetes <- merge(
  prop_aktiv[, c("ora", "van_gazrekord")],
  prop_gaz100[, c("ora", "propagation")],
  by = "ora",
  all.x = TRUE
)

osszevetes$adatviteli_allapot <- ifelse(
  is.na(osszevetes$propagation),
  "Hiányzó rekord",
  ifelse(
    osszevetes$propagation == 0,
    "Nulla",
    "Pozitív"
  )
)

cat("Gázrekordok és gázszenzor adatátvitel:\n")

print(
  table(
    gazrekord = osszevetes$van_gazrekord,
    adatvitel = osszevetes$adatviteli_allapot
  )
)

cat("\nÖsszes vizsgált óra:",
    nrow(osszevetes), "\n")

cat("\nGázrekord nélküli órák száma:",
    sum(!osszevetes$van_gazrekord), "\n")






# 527. lépés – Adatátviteli arány a gázrekord nélküli órákban

nincs_gaz_pozitiv <- osszevetes[
  !osszevetes$van_gazrekord &
    !is.na(osszevetes$propagation) &
    osszevetes$propagation > 0,
]

cat("Vizsgált órák száma:",
    nrow(nincs_gaz_pozitiv), "\n")

cat("\nAdatátviteli arány összefoglalása:\n")
print(summary(nincs_gaz_pozitiv$propagation))

cat("\nAdatátviteli arány szerinti megoszlás:\n")

print(
  table(
    cut(
      nincs_gaz_pozitiv$propagation,
      breaks = c(0, 25, 50, 75, 90, 100),
      include.lowest = TRUE,
      right = TRUE
    )
  )
)

cat("\nLegalább 90%-os adatátvitelű órák:",
    sum(nincs_gaz_pozitiv$propagation >= 90),
    "\n")





# 528. lépés – Home100 gázrekordok közötti időközök

home100_gaz <- home100_gaz[
  order(as.POSIXct(home100_gaz$datetime, tz = "UTC")),
]

home100_gaz$ido <- as.POSIXct(
  home100_gaz$datetime,
  tz = "UTC"
)

home100_gaz$eltelt_ora <- c(
  NA_real_,
  as.numeric(diff(home100_gaz$ido), units = "hours")
)

cat("Időközök összefoglalása:\n")
print(summary(home100_gaz$eltelt_ora))

cat("\nRekordok száma az időköz szerint:\n")
print(table(
  cut(
    home100_gaz$eltelt_ora,
    breaks = c(0, 1, 2, 6, 12, 24, 72, Inf),
    include.lowest = TRUE
  )
))

cat("\nA 10 leghosszabb időköz és az utánuk következő gázérték:\n")

hosszu <- home100_gaz[
  order(home100_gaz$eltelt_ora, decreasing = TRUE),
  c("datetime", "eltelt_ora", "gas_Wh")
]

print(head(hosszu, 10))




# 529. lépés – A home100 nyers gázadatainak megkeresése

nyers_mappa <- dirname(aux_mappa)

cat("A kibontott adatbázis főmappája:\n")
print(nyers_mappa)

cat("\nGas-pulse fájlok keresése a főmappában:\n")

nyers_gaz_fajlok <- list.files(
  nyers_mappa,
  pattern = "home100_.*gas-pulse_gas\\.csv\\.gz$",
  recursive = TRUE,
  full.names = TRUE
)

cat("Talált fájlok száma:",
    length(nyers_gaz_fajlok), "\n")

print(nyers_gaz_fajlok)




# 530. lépés – A kibontott adatbázis mappaszerkezete

cat("A főmappa közvetlen almappái és fájljai:\n")

print(
  list.files(
    nyers_mappa,
    full.names = FALSE,
    recursive = FALSE,
    all.files = FALSE
  )
)

cat("\nAz auxiliarydata mappán kívüli elemek:\n")

print(
  list.files(
    nyers_mappa,
    full.names = FALSE,
    recursive = FALSE
  )[
    list.files(
      nyers_mappa,
      full.names = FALSE,
      recursive = FALSE
    ) != "auxiliarydata"
  ]
)




# 531. lépés – A kibontás mappája melletti fájlok vizsgálata

adatbazis_mappa <- dirname(nyers_mappa)

cat("Az adatbázisokat tartalmazó mappa:\n")
print(adatbazis_mappa)

cat("\nA mappában található fájlok és almappák:\n")

print(
  list.files(
    adatbazis_mappa,
    full.names = FALSE,
    recursive = FALSE
  )
)




# 532. lépés – Home100 nyers gázadatainak keresése

sensordata_mappa <- file.path(
  adatbazis_mappa,
  "sensordata"
)

cat("Létezik a sensordata mappa?\n")
print(dir.exists(sensordata_mappa))

cat("\nA sensordata mappa közvetlen tartalma:\n")
print(
  head(
    list.files(sensordata_mappa),
    30
  )
)

cat("\nHome100 gázmérőjéhez kapcsolódó fájlok:\n")

home100_nyers_fajlok <- list.files(
  sensordata_mappa,
  pattern = "home100_.*gas",
  recursive = TRUE,
  full.names = TRUE
)

cat("Talált fájlok száma:",
    length(home100_nyers_fajlok), "\n")

print(head(home100_nyers_fajlok, 20))



# 533. lépés – Home100 nyers gázadatainak első sorai

nyers_gaz100_fajl <- home100_nyers_fajlok[1]

kapcsolat <- gzfile(nyers_gaz100_fajl, open = "rt")

elso_sorok <- readLines(
  kapcsolat,
  n = 15,
  warn = FALSE
)

close(kapcsolat)

cat("A nyers gázadatfájl első 15 sora:\n")
print(elso_sorok)

cat("\nA fájl mérete bájtban:\n")
print(file.info(nyers_gaz100_fajl)$size)




# 534. lépés – Az első óra nyers és összesített gázadatai

nyers_gaz100 <- read.csv(
  gzfile(nyers_gaz100_fajl, open = "rt"),
  header = FALSE,
  col.names = c("datetime", "gas_Wh")
)

nyers_gaz100$ido <- as.POSIXct(
  nyers_gaz100$datetime,
  tz = "UTC"
)

# A 2017. március 7-i 14:00–14:59 közötti mérések
elso_ora <- nyers_gaz100[
  nyers_gaz100$ido >= as.POSIXct("2017-03-07 14:00:00", tz = "UTC") &
    nyers_gaz100$ido < as.POSIXct("2017-03-07 15:00:00", tz = "UTC"),
]

cat("Nyers rekordok száma az első órában:",
    nrow(elso_ora), "\n")

cat("\nNyers értékek összegzése:\n")
print(sum(elso_ora$gas_Wh, na.rm = TRUE))

cat("\nNyers értékek átlaga:\n")
print(mean(elso_ora$gas_Wh, na.rm = TRUE))

cat("\nAz órás összesítőben szereplő érték:\n")

print(
  home100_gaz[
    home100_gaz$ido ==
      as.POSIXct("2017-03-07 14:00:00", tz = "UTC"),
    c("datetime", "gas_Wh")
  ]
)




# 535. lépés – A nyers és órás gázadatok teljes összevetése

# Nyers adatok órához rendelése
nyers_gaz100$ora <- as.POSIXct(
  format(nyers_gaz100$ido, "%Y-%m-%d %H:00:00", tz = "UTC"),
  tz = "UTC"
)

# Nyers értékek óránkénti összege
nyers_oras <- aggregate(
  gas_Wh ~ ora,
  data = nyers_gaz100,
  FUN = sum
)

names(nyers_oras)[2] <- "nyers_osszeg"

# Összevetés az órás összesítővel
oras_osszevetes <- merge(
  data.frame(
    ora = home100_gaz$ido,
    oras_gas_Wh = home100_gaz$gas_Wh
  ),
  nyers_oras,
  by = "ora",
  all = TRUE
)

# Eltérés kiszámítása
oras_osszevetes$elteres <-
  oras_osszevetes$oras_gas_Wh -
  oras_osszevetes$nyers_osszeg

cat("Összehasonlított órák száma:",
    nrow(oras_osszevetes), "\n")

cat("\nPontosan egyező órák:",
    sum(oras_osszevetes$elteres == 0, na.rm = TRUE),
    "\n")

cat("\nEltérő órák:",
    sum(oras_osszevetes$elteres != 0, na.rm = TRUE),
    "\n")

cat("\nCsak az egyik adatforrásban szereplő órák:",
    sum(is.na(oras_osszevetes$elteres)),
    "\n")

cat("\nEltérések összefoglalása:\n")
print(summary(oras_osszevetes$elteres))

cat("\nAz első 10 eltérő óra:\n")
print(
  head(
    oras_osszevetes[
      !is.na(oras_osszevetes$elteres) &
        oras_osszevetes$elteres != 0,
    ],
    10
  )
)





# 536. lépés – Home100 rendellenes gázméréseinek vizsgálata

anom_gaz100_fajl <- nyers_gaz_fajlok[
  grepl("anomalous_readings", nyers_gaz_fajlok)
]

cat("Rendellenes mérések fájlja:\n")
print(anom_gaz100_fajl)

cat("\nFájlok száma:\n")
print(length(anom_gaz100_fajl))

if (length(anom_gaz100_fajl) == 1) {
  
  kapcsolat <- gzfile(anom_gaz100_fajl, open = "rt")
  
  elso_anom_sorok <- readLines(
    kapcsolat,
    n = 15,
    warn = FALSE
  )
  
  close(kapcsolat)
  
  cat("\nA fájl első 15 sora:\n")
  print(elso_anom_sorok)
  
  cat("\nFájlméret bájtban:\n")
  print(file.info(anom_gaz100_fajl)$size)
}




# 537. lépés – Az órás gázadatok eltéréseinek vizsgálata

eltero_orak <- oras_osszevetes[
  !is.na(oras_osszevetes$elteres) &
    oras_osszevetes$elteres != 0,
]

cat("Eltérő órák száma:\n")
print(nrow(eltero_orak))

cat("\nAz eltérések gyakorisága:\n")
print(
  sort(
    table(eltero_orak$elteres),
    decreasing = TRUE
  )
)

cat("\n316 Wh egész számú többszöröse az eltérés?\n")
print(
  table(eltero_orak$elteres %% 316 == 0)
)

cat("\nA teljes eltérés az egyező időpontokban (Wh):\n")
print(sum(eltero_orak$elteres))

cat("\nA nyers és az órás értékek összege az egyező időpontokban:\n")

kozos_orak <- oras_osszevetes[
  !is.na(oras_osszevetes$oras_gas_Wh) &
    !is.na(oras_osszevetes$nyers_osszeg),
]

print(
  c(
    nyers_Wh = sum(kozos_orak$nyers_osszeg),
    oras_Wh = sum(kozos_orak$oras_gas_Wh)
  )
)

cat("\nRelatív eltérés (%):\n")
print(
  100 *
    (sum(kozos_orak$oras_gas_Wh) -
       sum(kozos_orak$nyers_osszeg)) /
    sum(kozos_orak$nyers_osszeg)
)




# 538. lépés – Csak az egyik adatforrásban szereplő órák

csak_nyers <- oras_osszevetes[
  is.na(oras_osszevetes$oras_gas_Wh) &
    !is.na(oras_osszevetes$nyers_osszeg),
]

csak_oras <- oras_osszevetes[
  !is.na(oras_osszevetes$oras_gas_Wh) &
    is.na(oras_osszevetes$nyers_osszeg),
]

cat("Csak a nyers adatokban szereplő órák:",
    nrow(csak_nyers), "\n")

cat("Csak az órás összesítőben szereplő órák:",
    nrow(csak_oras), "\n")

cat("\nCsak a nyers adatokban szereplő fogyasztás (Wh):\n")
print(sum(csak_nyers$nyers_osszeg))

cat("\nCsak az órás összesítőben szereplő fogyasztás (Wh):\n")
print(sum(csak_oras$oras_gas_Wh))

cat("\nElső 10, csak nyers adatokban szereplő óra:\n")
print(head(csak_nyers, 10))

cat("\nElső 10, csak órás összesítőben szereplő óra:\n")
print(head(csak_oras, 10))

cat("\nTeljes nyers és órás fogyasztás (kWh):\n")
print(
  c(
    nyers_kWh = sum(nyers_oras$nyers_osszeg) / 1000,
    oras_kWh = sum(home100_gaz$gas_Wh) / 1000
  )
)




# 539. lépés – Csak az órás összesítőben szereplő órák időbeli vizsgálata

csak_oras$datum <- as.Date(
  csak_oras$ora,
  tz = "UTC"
)

cat("Érintett napok és órák száma:\n")

print(
  sort(
    table(csak_oras$datum),
    decreasing = TRUE
  )
)

cat("\nAz érintett órák teljes listája:\n")

print(
  csak_oras[
    order(csak_oras$ora),
    c("ora", "oras_gas_Wh")
  ],
  row.names = FALSE
)

cat("\nAz érintett napok fogyasztási összege (Wh):\n")

print(
  aggregate(
    oras_gas_Wh ~ datum,
    data = csak_oras,
    FUN = sum
  )
)




# 540. lépés – Gázrekordok lefedettsége háztartásonként

library(dplyr)

gaz_lefedettseg <- gas_teljes %>%
  group_by(homeid) %>%
  summarise(
    elso_meres = min(datetime, na.rm = TRUE),
    utolso_meres = max(datetime, na.rm = TRUE),
    rekordos_orak = n_distinct(datetime),
    .groups = "drop"
  ) %>%
  mutate(
    idoszak_orai = as.numeric(
      difftime(utolso_meres, elso_meres, units = "hours")
    ) + 1,
    rekord_arany = 100 * rekordos_orak / idoszak_orai
  )

cat("Gázadatokkal rendelkező háztartások:\n")
print(nrow(gaz_lefedettseg))

cat("\nRekordarány összefoglalása (%):\n")
print(summary(gaz_lefedettseg$rekord_arany))

cat("\nHáztartások száma rekordarány szerint:\n")
print(table(
  cut(
    gaz_lefedettseg$rekord_arany,
    breaks = c(0, 25, 50, 75, 90, 100),
    include.lowest = TRUE
  )
))

cat("\nMérési időszak hossza napokban:\n")
print(summary(gaz_lefedettseg$idoszak_orai / 24))







# 541. lépés – Gázadatok a 2017/2018-as télen

library(dplyr)

gaz_tel_1718 <- gas_teljes %>%
  filter(
    datetime >= as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01 00:00:00", tz = "UTC")
  )

gaz_tel_osszefoglalo <- gaz_tel_1718 %>%
  group_by(homeid) %>%
  summarise(
    rekordos_orak = n_distinct(datetime),
    elso_rekord = min(datetime),
    utolso_rekord = max(datetime),
    fogyasztas_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    .groups = "drop"
  )

cat("Gázrekorddal rendelkező háztartások száma:\n")
print(nrow(gaz_tel_osszefoglalo))

cat("\nRekordos órák száma háztartásonként:\n")
print(summary(gaz_tel_osszefoglalo$rekordos_orak))

cat("\nHáztartások száma a rekordos órák szerint:\n")
print(table(
  cut(
    gaz_tel_osszefoglalo$rekordos_orak,
    breaks = c(0, 100, 300, 600, 1000, 1500, Inf),
    include.lowest = TRUE
  )
))

cat("\nA téli fogyasztási összegek leíró statisztikái (kWh):\n")
print(summary(gaz_tel_osszefoglalo$fogyasztas_kWh))



# 542. lépés – Téli hónapok szerinti megfigyelés

library(dplyr)

gaz_teli_honapok <- gaz_tel_1718 %>%
  mutate(
    honap = format(datetime, "%Y-%m")
  ) %>%
  group_by(homeid) %>%
  summarise(
    megfigyelt_honapok = n_distinct(honap),
    december = any(honap == "2017-12"),
    januar = any(honap == "2018-01"),
    februar = any(honap == "2018-02"),
    .groups = "drop"
  )

cat("Háztartások száma a megfigyelt hónapok szerint:\n")
print(table(gaz_teli_honapok$megfigyelt_honapok))

cat("\nMindhárom téli hónapban gázrekorddal rendelkezők:\n")
print(sum(
  gaz_teli_honapok$december &
    gaz_teli_honapok$januar &
    gaz_teli_honapok$februar
))

cat("\nHáztartások száma hónaponként:\n")
print(colSums(
  gaz_teli_honapok[, c("december", "januar", "februar")]
))





# 543. lépés – Havi gázrekordok a teljes télen jelen lévő háztartásoknál

library(dplyr)
library(tidyr)

gaz_havi_rekordok <- gaz_tel_1718 %>%
  mutate(honap = format(datetime, "%Y-%m")) %>%
  group_by(homeid, honap) %>%
  summarise(
    rekordos_orak = n_distinct(datetime),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = honap,
    values_from = rekordos_orak,
    values_fill = 0
  )

gaz_harom_honap <- gaz_havi_rekordok %>%
  filter(
    `2017-12` > 0,
    `2018-01` > 0,
    `2018-02` > 0
  ) %>%
  mutate(
    minimum_havi_rekord = pmin(
      `2017-12`, `2018-01`, `2018-02`
    )
  )

cat("Mindhárom hónapban szereplő háztartások:\n")
print(nrow(gaz_harom_honap))

cat("\nHavi rekordos órák eloszlása:\n")
print(summary(
  gaz_harom_honap[
    c("2017-12", "2018-01", "2018-02")
  ]
))

cat("\nLegkevesebb rekorddal rendelkező hónap háztartásonként:\n")
print(summary(gaz_harom_honap$minimum_havi_rekord))

cat("\nHáztartások száma minimális havi rekordszám szerint:\n")
print(c(
  legalabb_24 = sum(gaz_harom_honap$minimum_havi_rekord >= 24),
  legalabb_72 = sum(gaz_harom_honap$minimum_havi_rekord >= 72),
  legalabb_168 = sum(gaz_harom_honap$minimum_havi_rekord >= 168)
))




# 544. lépés – Háztartási szenzorműködési adatok szerkezete

prop_home_fajl <- file.path(
  aux_mappa,
  "propagation",
  "propagation_per_home.csv"
)

cat("Létezik a fájl?\n")
print(file.exists(prop_home_fajl))

if (file.exists(prop_home_fajl)) {
  
  prop_home_adat <- read.csv(
    prop_home_fajl,
    check.names = FALSE
  )
  
  cat("\nAdatbázis mérete:\n")
  print(dim(prop_home_adat))
  
  cat("\nVáltozónevek:\n")
  print(names(prop_home_adat))
  
  cat("\nElső 5 sor:\n")
  print(head(prop_home_adat, 5))
}








# 545. lépés – Háztartási propagation a téli almintában

library(dplyr)
library(tidyr)

prop_tel <- prop_home_adat %>%
  mutate(
    ido = as.POSIXct(time, tz = "UTC")
  ) %>%
  filter(
    ido >= as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
    ido < as.POSIXct("2018-03-01 00:00:00", tz = "UTC")
  ) %>%
  select(-time) %>%
  pivot_longer(
    cols = -ido,
    names_to = "homeid",
    values_to = "propagation"
  ) %>%
  mutate(homeid = as.character(homeid))

# Csak a 176 háztartás megtartása
prop_tel_176 <- prop_tel %>%
  filter(
    homeid %in% as.character(gaz_harom_honap$homeid)
  )

# Háztartásonkénti összefoglalás
prop_tel_osszefoglalo <- prop_tel_176 %>%
  group_by(homeid) %>%
  summarise(
    atlagos_prop = mean(propagation, na.rm = TRUE),
    pozitiv_orak = sum(propagation > 0, na.rm = TRUE),
    magas_prop_orak = sum(propagation >= 90, na.rm = TRUE),
    .groups = "drop"
  )

cat("Háztartások száma:\n")
print(nrow(prop_tel_osszefoglalo))

cat("\nÁtlagos propagation (%):\n")
print(summary(prop_tel_osszefoglalo$atlagos_prop))

cat("\nPozitív propagation értékű órák:\n")
print(summary(prop_tel_osszefoglalo$pozitiv_orak))

cat("\nLegalább 90%-os propagation értékű órák:\n")
print(summary(prop_tel_osszefoglalo$magas_prop_orak))

cat("\nHáztartások száma átlagos propagation szerint:\n")
print(table(
  cut(
    prop_tel_osszefoglalo$atlagos_prop,
    breaks = c(0, 25, 50, 75, 90, 100),
    include.lowest = TRUE
  )
))



# 546. lépés – Azonosítók egyeztetése

cat("Gázadatok azonosítói:\n")
print(head(gaz_harom_honap$homeid, 10))

cat("\nPropagation azonosítói:\n")
print(head(unique(prop_tel$homeid), 10))

cat("\nEgyező azonosítók száma:\n")
print(length(intersect(
  as.character(gaz_harom_honap$homeid),
  unique(prop_tel$homeid)
)))

cat("\nPropagation téli sorainak száma:\n")
print(nrow(prop_tel))




# 547. lépés – Azonosítók egységesítése

prop_tel <- prop_tel %>%
  mutate(
    homeid = paste0("home", homeid)
  )

# A korábbi 176 háztartás összekapcsolása
prop_tel_176 <- prop_tel %>%
  filter(homeid %in% gaz_harom_honap$homeid)

cat("Egyező háztartások száma:\n")
print(n_distinct(prop_tel_176$homeid))

cat("\nÖsszekapcsolt rekordok száma:\n")
print(nrow(prop_tel_176))

cat("\nPropagation értékek összefoglalása:\n")
print(summary(prop_tel_176$propagation))




# 548. lépés – A teljes órás gázadatbázis szerkezete

library(dplyr)

gaz_idosor_ellenorzes <- gas_teljes %>%
  mutate(
    ido = as.POSIXct(datetime, tz = "UTC")
  ) %>%
  group_by(homeid) %>%
  summarise(
    rekordok = n(),
    egyedi_orak = n_distinct(ido),
    duplikalt_orak = rekordok - egyedi_orak,
    nem_egesz_orak = sum(
      format(ido, "%M:%S", tz = "UTC") != "00:00",
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("Háztartások száma:\n")
print(nrow(gaz_idosor_ellenorzes))

cat("\nDuplikált órák összesen:\n")
print(sum(gaz_idosor_ellenorzes$duplikalt_orak))

cat("\nNem egész órára eső rekordok:\n")
print(sum(gaz_idosor_ellenorzes$nem_egesz_orak))

cat("\nRekordok száma háztartásonként:\n")
print(summary(gaz_idosor_ellenorzes$rekordok))





# 549. lépés – Órás gázfogyasztási görbe, home100

library(dplyr)
library(ggplot2)

gaz_100 <- gas_teljes %>%
  filter(homeid == "home100") %>%
  arrange(datetime)

# Az első rekordtól számított 7 nap
kezdet <- min(gaz_100$datetime, na.rm = TRUE)

gaz_100_het <- gaz_100 %>%
  filter(
    datetime >= kezdet,
    datetime < kezdet + 7 * 24 * 3600
  )

ggplot(gaz_100_het, aes(x = datetime, y = gas_Wh / 1000)) +
  geom_point(size = 0.9, alpha = 0.7) +
  geom_line(alpha = 0.5) +
  labs(
    title = "Home100 – órás gázfogyasztás",
    subtitle = "Az első rendelkezésre álló hét",
    x = "Időpont",
    y = "Gázfogyasztás (kWh/óra)"
  ) +
  theme_minimal()

cat("A hét óráinak száma: 168\n")
cat("Gázrekorddal rendelkező órák:",
    nrow(gaz_100_het), "\n")




# 550. lépés – A 176 háztartás téli gázrekordjai

library(dplyr)

gaz_176_osszefoglalo <- gaz_tel_1718 %>%
  filter(homeid %in% gaz_harom_honap$homeid) %>%
  count(homeid, name = "rekordos_orak") %>%
  mutate(
    rekord_arany = 100 * rekordos_orak / 2160
  )

cat("Háztartások száma:\n")
print(nrow(gaz_176_osszefoglalo))

cat("\nRekordos órák háztartásonként:\n")
print(summary(gaz_176_osszefoglalo$rekordos_orak))

cat("\nRekordos órák aránya a 2160 téli órából (%):\n")
print(summary(gaz_176_osszefoglalo$rekord_arany))

cat("\nHáztartások száma rekordarány szerint:\n")
print(gaz_176_osszefoglalo %>%
        summarise(
          legalabb_25 = sum(rekord_arany >= 25),
          legalabb_50 = sum(rekord_arany >= 50),
          legalabb_75 = sum(rekord_arany >= 75),
          legalabb_90 = sum(rekord_arany >= 90)
        ))




# 551. lépés – Gázrekordok és adatátvitel összevetése

library(dplyr)
library(ggplot2)

prop_176_osszefoglalo <- prop_tel_176 %>%
  group_by(homeid) %>%
  summarise(
    atlagos_prop = mean(propagation, na.rm = TRUE),
    .groups = "drop"
  )

gaz_prop_176 <- gaz_176_osszefoglalo %>%
  left_join(prop_176_osszefoglalo, by = "homeid")

cat("Összekapcsolt háztartások:\n")
print(sum(!is.na(gaz_prop_176$atlagos_prop)))

cat("\nKorreláció:\n")
print(cor(
  gaz_prop_176$rekord_arany,
  gaz_prop_176$atlagos_prop,
  use = "complete.obs"
))

ggplot(gaz_prop_176,
       aes(x = atlagos_prop, y = rekord_arany)) +
  geom_point(alpha = 0.65) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Gázrekordok gyakorisága és háztartási adatátvitel",
    x = "Átlagos háztartási propagation (%)",
    y = "Gázrekorddal rendelkező téli órák aránya (%)"
  ) +
  theme_minimal()




# 552. lépés – Órás gázfogyasztási profilok

library(dplyr)

gaz_176_profil <- gaz_tel_1718 %>%
  filter(homeid %in% gaz_harom_honap$homeid) %>%
  group_by(homeid) %>%
  summarise(
    rekordos_orak = n(),
    median_kWh = median(gas_Wh / 1000, na.rm = TRUE),
    atlag_kWh = mean(gas_Wh / 1000, na.rm = TRUE),
    p10_kWh = quantile(gas_Wh / 1000, 0.10, na.rm = TRUE),
    p95_kWh = quantile(gas_Wh / 1000, 0.95, na.rm = TRUE),
    iqr_kWh = IQR(gas_Wh / 1000, na.rm = TRUE),
    .groups = "drop"
  )

cat("Háztartások száma:\n")
print(nrow(gaz_176_profil))

cat("\nÓrás fogyasztási mutatók eloszlása:\n")
print(summary(
  gaz_176_profil %>%
    select(median_kWh, atlag_kWh, p10_kWh, p95_kWh, iqr_kWh)
))



# 553. lépés – Szélsőséges fogyasztási profilok

library(dplyr)

gaz_176_profil %>%
  arrange(desc(p95_kWh)) %>%
  select(
    homeid,
    rekordos_orak,
    median_kWh,
    atlag_kWh,
    p10_kWh,
    p95_kWh,
    iqr_kWh
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)



# 554. lépés – Kiugró gázértékek ellenőrzése

library(dplyr)

gas_teljes %>%
  filter(homeid %in% c("home236", "home163", "home149")) %>%
  arrange(desc(gas_Wh)) %>%
  select(
    homeid,
    datetime,
    gas_Wh,
    hours_since_previous
  ) %>%
  slice_head(n = 20) %>%
  print(width = Inf)



# 555. lépés – Gázfogyasztás és mérési időköz

library(dplyr)

gaz_idokoz_vizsgalat <- gaz_tel_1718 %>%
  filter(
    homeid %in% gaz_harom_honap$homeid,
    !is.na(hours_since_previous),
    hours_since_previous > 0,
    !is.na(gas_Wh),
    gas_Wh >= 0
  ) %>%
  mutate(
    idokoz_kategoria = case_when(
      hours_since_previous == 1 ~ "1 óra",
      hours_since_previous <= 6 ~ "2–6 óra",
      hours_since_previous <= 24 ~ "7–24 óra",
      TRUE ~ "24 óránál több"
    )
  ) %>%
  group_by(idokoz_kategoria) %>%
  summarise(
    rekordok = n(),
    median_idokoz = median(hours_since_previous),
    median_gaz_kWh = median(gas_Wh / 1000),
    median_idokoz_atlag_kWh = median(
      gas_Wh / 1000 / hours_since_previous
    ),
    .groups = "drop"
  )

print(gaz_idokoz_vizsgalat, width = Inf)





# 556. lépés – Szélsőséges gázrekordok és időközök

library(dplyr)

gaz_tel_1718 %>%
  filter(
    homeid %in% gaz_harom_honap$homeid,
    !is.na(gas_Wh),
    !is.na(hours_since_previous),
    hours_since_previous > 0
  ) %>%
  mutate(
    magas_ertek = gas_Wh > 50000,
    hosszu_idokoz = hours_since_previous > 1
  ) %>%
  group_by(magas_ertek) %>%
  summarise(
    rekordok = n(),
    hosszu_idokoz_db = sum(hosszu_idokoz),
    hosszu_idokoz_arany = round(
      100 * mean(hosszu_idokoz), 1
    ),
    median_idokoz = median(hours_since_previous),
    .groups = "drop"
  ) %>%
  print(width = Inf)



# 557. lépés – Gázmennyiség megoszlása rekordköz szerint

library(dplyr)

gaz_tel_1718 %>%
  filter(
    homeid %in% gaz_harom_honap$homeid,
    !is.na(gas_Wh),
    gas_Wh >= 0,
    !is.na(hours_since_previous),
    hours_since_previous > 0
  ) %>%
  mutate(
    idokoz = if_else(
      hours_since_previous == 1,
      "1 órás rekordköz",
      "1 óránál hosszabb rekordköz"
    )
  ) %>%
  group_by(idokoz) %>%
  summarise(
    rekordok = n(),
    gaz_kWh = sum(gas_Wh) / 1000,
    .groups = "drop"
  ) %>%
  mutate(
    rekord_arany = round(100 * rekordok / sum(rekordok), 1),
    gazmennyiseg_arany = round(
      100 * gaz_kWh / sum(gaz_kWh), 1
    )
  ) %>%
  print(width = Inf)



# 558. lépés – Órás és napi gázfogyasztási görbe

library(dplyr)
library(ggplot2)

gaz_100_napi <- gaz_100_het %>%
  mutate(nap = as.Date(datetime)) %>%
  group_by(nap) %>%
  summarise(
    gaz_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    rekordos_orak = n(),
    .groups = "drop"
  )

p1 <- ggplot(gaz_100_het,
             aes(x = datetime, y = gas_Wh / 1000)) +
  geom_point(size = 0.8) +
  labs(
    title = "Órás gázfogyasztás",
    x = "Időpont",
    y = "Rögzített gázmennyiség (kWh)"
  ) +
  theme_minimal()

p2 <- ggplot(gaz_100_napi,
             aes(x = nap, y = gaz_kWh)) +
  geom_col() +
  labs(
    title = "Napi rögzített gázmennyiség",
    x = "Nap",
    y = "Gázmennyiség (kWh)"
  ) +
  theme_minimal()

print(p1)
print(p2)

print(gaz_100_napi)



# 559. lépés – Téli heti gázrekordok vizsgálata

library(dplyr)

gaz_heti_lefedettseg <- gaz_tel_1718 %>%
  filter(homeid %in% gaz_harom_honap$homeid) %>%
  mutate(
    het = as.integer(
      difftime(
        datetime,
        as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
        units = "days"
      ) / 7
    )
  ) %>%
  filter(het >= 0, het < 12) %>%
  group_by(homeid, het) %>%
  summarise(
    rekordos_orak = n_distinct(datetime),
    .groups = "drop"
  )

gaz_heti_osszefoglalo <- gaz_heti_lefedettseg %>%
  group_by(homeid) %>%
  summarise(
    legjobb_het = max(rekordos_orak),
    .groups = "drop"
  )

cat("Háztartások száma a vizsgálatban:\n")
print(nrow(gaz_heti_osszefoglalo))

cat("\nA legtöbb rekordot tartalmazó hét eloszlása:\n")
print(summary(gaz_heti_osszefoglalo$legjobb_het))

cat("\nHáztartások száma a legjobb hét alapján:\n")
print(gaz_heti_osszefoglalo %>%
        summarise(
          legalabb_84_ora = sum(legjobb_het >= 84),
          legalabb_126_ora = sum(legjobb_het >= 126),
          legalabb_151_ora = sum(legjobb_het >= 151)
        ))



# 560. lépés – Háztartások egyidejű jelenléte a téli hetekben

library(dplyr)

gaz_kozos_hetek <- gaz_heti_lefedettseg %>%
  group_by(het) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    legalabb_84_rekord = sum(rekordos_orak >= 84),
    legalabb_126_rekord = sum(rekordos_orak >= 126),
    median_rekordos_ora = median(rekordos_orak),
    .groups = "drop"
  ) %>%
  mutate(
    het_kezdete = as.Date("2017-12-01") + het * 7
  ) %>%
  arrange(desc(legalabb_126_rekord))

print(gaz_kozos_hetek, n = Inf, width = Inf)



# 560. lépés – Háztartások egyidejű jelenléte a téli hetekben

library(dplyr)

gaz_kozos_hetek <- gaz_heti_lefedettseg %>%
  group_by(het) %>%
  summarise(
    haztartasok = n_distinct(homeid),
    legalabb_84_rekord = sum(rekordos_orak >= 84),
    legalabb_126_rekord = sum(rekordos_orak >= 126),
    median_rekordos_ora = median(rekordos_orak),
    .groups = "drop"
  ) %>%
  mutate(
    het_kezdete = as.Date("2017-12-01") + het * 7
  ) %>%
  arrange(desc(legalabb_126_rekord))

print(gaz_kozos_hetek, n = Inf, width = Inf)




# 561. lépés – Három háztartás órás gázfogyasztási görbéje

library(dplyr)
library(ggplot2)

kivalasztott_haztartasok <- gaz_heti_lefedettseg %>%
  filter(het == 6) %>%
  arrange(desc(rekordos_orak)) %>%
  slice_head(n = 3) %>%
  pull(homeid)

gaz_kozos_het_abra <- gaz_tel_1718 %>%
  filter(
    homeid %in% kivalasztott_haztartasok,
    datetime >= as.POSIXct("2018-01-12 00:00:00", tz = "UTC"),
    datetime < as.POSIXct("2018-01-19 00:00:00", tz = "UTC")
  ) %>%
  mutate(
    gaz_kWh = gas_Wh / 1000
  )

ggplot(gaz_kozos_het_abra,
       aes(x = datetime, y = gaz_kWh)) +
  geom_point(size = 0.8, alpha = 0.7) +
  facet_wrap(~ homeid, ncol = 1, scales = "free_y") +
  labs(
    title = "Három háztartás téli gázfogyasztása",
    subtitle = "2018. január 12–18. – rögzített órás értékek",
    x = "Időpont",
    y = "Rögzített gázmennyiség (kWh)"
  ) +
  theme_minimal()

cat("Kiválasztott háztartások és rekordos órák:\n")

gaz_heti_lefedettseg %>%
  filter(
    het == 6,
    homeid %in% kivalasztott_haztartasok
  ) %>%
  print()




ls()




sapply(
  c(
    "klaszter_profil_444",
    "klaszter_lakhatas_438",
    "klaszter_besorolas_425",
    "gaz_tel_1718",
    "gaz_tel_fo",
    "winter_cluster_data",
    "silhouette_results"
  ),
  function(x) {
    obj <- get(x)
    paste(
      class(obj)[1],
      paste(dim(obj), collapse = " x "),
      sep = " | "
    )
  }
)





list(
  gaz_tel_1718 = names(gaz_tel_1718),
  gaz_tel_fo = names(gaz_tel_fo),
  winter_cluster_data = names(winter_cluster_data),
  klaszter_besorolas = names(klaszter_besorolas_425)
)



library(dplyr)

bind_rows(
  gaz_tel_1718 %>%
    summarise(
      adat = "gaz_tel_1718",
      haztartasok = n_distinct(homeid),
      kezdet = min(datetime, na.rm = TRUE),
      veg = max(datetime, na.rm = TRUE),
      megfigyelesek = n()
    ),
  gaz_tel_fo %>%
    summarise(
      adat = "gaz_tel_fo",
      haztartasok = n_distinct(homeid),
      kezdet = min(datetime, na.rm = TRUE),
      veg = max(datetime, na.rm = TRUE),
      megfigyelesek = n()
    )
)



list(
  gaz_tel_fo_haztartasok = dplyr::n_distinct(gaz_tel_fo$homeid),
  
  kozos_haztartasok = length(intersect(
    unique(gaz_tel_fo$homeid),
    klaszter_besorolas_425$homeid
  )),
  
  csak_gaz_adatban = length(setdiff(
    unique(gaz_tel_fo$homeid),
    klaszter_besorolas_425$homeid
  )),
  
  csak_korabbi_klaszterben = length(setdiff(
    klaszter_besorolas_425$homeid,
    unique(gaz_tel_fo$homeid)
  )),
  
  gyanus_osszevont_ertekek = table(
    gaz_tel_fo$gyanus_osszevont,
    useNA = "ifany"
  )
)



# 338. R-lépés – Gyanús gázmérések összefoglalása

gaz_tel_fo %>%
  group_by(gyanus_osszevont) %>%
  summarise(
    meresek = n(),
    haztartasok = n_distinct(homeid),
    atlag_Wh = mean(gas_Wh, na.rm = TRUE),
    median_Wh = median(gas_Wh, na.rm = TRUE),
    maximum_Wh = max(gas_Wh, na.rm = TRUE),
    atlag_idokoz_ora = mean(hours_since_previous, na.rm = TRUE),
    .groups = "drop"
  )
