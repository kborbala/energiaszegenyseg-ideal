# Az eredeti munkanapló (harmadik ideal3.R) 1. része, 1–14333. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").



# ============================================================
# 01_data_audit.R
# IDEAL Household Energy Dataset
# Adatstruktúra és villamosenergia-adatok lefedettségének vizsgálata
# ============================================================

# Környezet tisztítása
rm(list = ls())

# Szükséges csomagok
library(tidyverse)
library(lubridate)


# ------------------------------------------------------------
# 1. Adatok elérési útja
# ------------------------------------------------------------

sensor_path <- file.path(ideal_mappa, "sensordata")

# ------------------------------------------------------------
# 2. Whole-home electricity fájlok megkeresése
# ------------------------------------------------------------

electricity_files <- list.files(
  path = sensor_path,
  pattern = "electric-mains.*\\.csv\\.gz$",
  full.names = TRUE
)

# Talált fájlok száma
length(electricity_files)





sensor_path <- file.path(ideal_mappa, "sensordata/sensordata")

electricity_files <- list.files(
  path = sensor_path,
  pattern = "electric-mains.*\\.csv\\.gz$",
  full.names = TRUE
)

length(electricity_files)



# ------------------------------------------------------------
# 3. Egy electricity fájl szerkezetének ellenőrzése
# ------------------------------------------------------------

test_electricity <- read_csv(electricity_files[1])

glimpse(test_electricity)



# ------------------------------------------------------------
# 4. Electricity fájlok – háztartásazonosítók
# ------------------------------------------------------------

electricity_file_info <- tibble(
  file = electricity_files,
  filename = basename(electricity_files)
) %>%
  mutate(
    homeid = str_extract(filename, "home\\d+")
  )

electricity_file_info %>%
  select(filename, homeid) %>%
  head(10)


library(tidyverse)
library(lubridate)


packageVersion("dplyr")


electricity_file_info <- tibble(
  file = electricity_files,
  filename = basename(electricity_files)
) %>%
  mutate(
    homeid = str_extract(filename, "home\\d+")
  )

electricity_file_info %>%
  select(filename, homeid) %>%
  head(10)


n_distinct(electricity_file_info$homeid)

test <- read_csv(
  electricity_files[1],
  n_max = 5,
  show_col_types = FALSE
)

test


names(test)


test <- read_csv(
  electricity_files[1],
  col_names = c("datetime", "value"),
  n_max = 10,
  show_col_types = FALSE
)

test


hourly_path <- file.path(ideal_mappa, "kibontás/auxiliarydata/hourly_readings")
hourly_files <- list.files(
  path = hourly_path,
  full.names = TRUE
)

length(hourly_files)


hourly_names <- basename(hourly_files)

tibble(filename = hourly_names) %>%
  mutate(
    sensor_type = case_when(
      str_detect(filename, "electric-mains") ~ "electricity",
      str_detect(filename, "gas-pulse") ~ "gas",
      str_detect(filename, "room_temp") ~ "room_temperature",
      str_detect(filename, "room_humi") ~ "room_humidity",
      str_detect(filename, "room_light") ~ "room_light",
      str_detect(filename, "temppr") ~ "temperature_probe",
      TRUE ~ "other"
    )
  ) %>%
  count(sensor_type, sort = TRUE)





sensor_inventory <- tibble(filename = hourly_names) %>%
  mutate(
    homeid = str_extract(filename, "home\\d+"),
    
    sensor_type = case_when(
      str_detect(filename, "electric-mains") ~ "electricity",
      str_detect(filename, "gas-pulse") ~ "gas",
      str_detect(filename, "room_temp") ~ "room_temperature",
      str_detect(filename, "room_humi") ~ "room_humidity",
      str_detect(filename, "room_light") ~ "room_light",
      str_detect(filename, "temppr") ~ "temperature_probe",
      TRUE ~ "other"
    )
  )

sensor_inventory %>%
  filter(sensor_type %in% c(
    "electricity",
    "gas",
    "room_temperature",
    "room_humidity"
  )) %>%
  distinct(homeid, sensor_type) %>%
  count(sensor_type, sort = TRUE)

main_sensor_coverage <- sensor_inventory %>%
  filter(sensor_type %in% c(
    "electricity",
    "gas",
    "room_temperature",
    "room_humidity"
  )) %>%
  distinct(homeid, sensor_type) %>%
  mutate(has_sensor = TRUE) %>%
  pivot_wider(
    names_from = sensor_type,
    values_from = has_sensor,
    values_fill = FALSE
  )

main_sensor_coverage %>%
  summarise(
    n_homes = n(),
    electricity = sum(electricity),
    gas = sum(gas),
    temperature = sum(room_temperature),
    humidity = sum(room_humidity),
    all_four = sum(
      electricity &
        gas &
        room_temperature &
        room_humidity
    )
  )


# ------------------------------------------------------------
# 5. Fő szenzortípusok háztartásszintű elérhetősége
# ------------------------------------------------------------

# A fájlnevek alapján megvizsgáljuk, hogy az egyes háztartásokhoz
# rendelkezésre áll-e legalább egy electricity-, gas-,
# room temperature- és room humidity-fájl.
#
# FONTOS:
# A fájl megléte önmagában még nem jelenti azt, hogy az adott
# szenzor teljes megfigyelési időszakban megfelelő lefedettségű.
# Ebben a lépésben kizárólag az adatforrás elérhetőségét vizsgáljuk.

main_sensor_coverage <- sensor_inventory %>%
  filter(sensor_type %in% c(
    "electricity",
    "gas",
    "room_temperature",
    "room_humidity"
  )) %>%
  distinct(homeid, sensor_type) %>%
  mutate(has_sensor = TRUE) %>%
  pivot_wider(
    names_from = sensor_type,
    values_from = has_sensor,
    values_fill = FALSE
  )

# Az egyes szenzortípusokkal rendelkező háztartások száma
colSums(
  main_sensor_coverage %>%
    select(
      electricity,
      gas,
      room_temperature,
      room_humidity
    )
)
main_sensor_coverage %>%
  filter(!electricity)

main_sensor_coverage %>%
  mutate(
    all_four = electricity &
      gas &
      room_temperature &
      room_humidity
  ) %>%
  count(all_four)




# ------------------------------------------------------------
# 6. Órás gázadatok szerkezetének ellenőrzése
# ------------------------------------------------------------

# Kiválasztjuk az hourly_readings mappából a gázfogyasztáshoz
# tartozó fájlokat.
#
# Ebben a lépésben még nem vizsgáljuk a fogyasztási értékeket
# vagy az időbeli lefedettséget. Először az adatstruktúrát
# ellenőrizzük.

gas_files <- hourly_files[
  str_detect(basename(hourly_files), "gas-pulse")
]

# Fájlok száma
length(gas_files)

# Egy gas fájl első 10 sorának beolvasása.
# A col_names = FALSE azért fontos, mert az IDEAL szenzorfájlok
# nem feltétlenül tartalmaznak fejlécsort.

gas_test <- read_csv(
  gas_files[1],
  col_names = FALSE,
  n_max = 10,
  show_col_types = FALSE
)

gas_test

# ------------------------------------------------------------
# 6.2. Órás gázadat oszlopainak elnevezése
# ------------------------------------------------------------

# Az első oszlop az óra kezdő időpontját,
# a második az adott órához tartozó gázenergia-felhasználást
# tartalmazza. A kiadott gas-pulse adatok mértékegysége Wh.

names(gas_test) <- c("datetime", "gas_Wh")

gas_test
# ------------------------------------------------------------
# 7. Órás szobahőmérséklet-adatok szerkezetének ellenőrzése
# ------------------------------------------------------------

# Kiválasztjuk az összes room temperature fájlt.
# Egy háztartáshoz több ilyen fájl is tartozhat,
# mivel a mérések helyiségenként történtek.

temp_files <- hourly_files[
  str_detect(basename(hourly_files), "room_temp")
]

length(temp_files)
# Egyetlen szobahőmérséklet-fájlból csak 10 sort olvasunk be.

temp_test <- read_csv(
  temp_files[1],
  col_names = FALSE,
  n_max = 10,
  show_col_types = FALSE
)

basename(temp_files[1])
temp_test




# ------------------------------------------------------------
# 8. Órás relatív páratartalom-adatok szerkezetének ellenőrzése
# ------------------------------------------------------------

# Kiválasztjuk az összes room humidity fájlt.
# Egy háztartáshoz több fájl tartozhat, mert a páratartalmat
# több helyiségben is mérték.

humidity_files <- hourly_files[
  str_detect(basename(hourly_files), "room_humi")
]

# A korábbi fájlleltár alapján 1958 fájlt várunk.
length(humidity_files)

# Egyetlen fájl első 10 sorának ellenőrzése.
humidity_test <- read_csv(
  humidity_files[1],
  col_names = FALSE,
  n_max = 10,
  show_col_types = FALSE
)

basename(humidity_files[1])
humidity_test





# ------------------------------------------------------------
# 8.1. Órás páratartalom-adat oszlopainak elnevezése
# ------------------------------------------------------------

# Az első oszlop az óra kezdő időpontja.
# A második oszlop a szobai relatív páratartalom tárolt értéke.
# A pontos skálázást az IDEAL dokumentáció alapján még
# ellenőrizni kell, ezért egyelőre nem nevezzük el százaléknak.

names(humidity_test) <- c("datetime", "humidity_value")

humidity_test
# ------------------------------------------------------------
# 7.1. Órás szobahőmérséklet-adat oszlopainak elnevezése
# ------------------------------------------------------------

# A pontos skálázást az IDEAL dokumentáció alapján még
# ellenőrizni kell, ezért egyelőre nem nevezzük el °C-nak.

names(temp_test) <- c("datetime", "temperature_value")

temp_test






# ------------------------------------------------------------
# 10. Gázadatok időbeli lefedettsége háztartásonként
# ------------------------------------------------------------

# Cél:
# háztartásonként meghatározni
# - az első és utolsó elérhető órás gázadat időpontját,
# - az órás sorok számát,
# - valamint az adatot tartalmazó különböző napok számát.
#
# FONTOS:
# Ez még nem adatminőségi szűrés.
# A sorok száma nem azonos a propagation-alapú szenzorlefedettséggel.
# Ebben a lépésben csak az hourly_readings időbeli jelenlétét
# térképezzük fel.

gas_coverage <- map_dfr(gas_files, function(file) {
  
  # Az adott fájlhoz tartozó háztartás azonosítója
  homeid <- str_extract(basename(file), "home\\d+")
  
  # Az órás gas fájl beolvasása
  x <- read_csv(
    file,
    col_names = c("datetime", "gas_Wh"),
    show_col_types = FALSE
  )
  
  # Háztartásszintű időbeli összefoglaló
  tibble(
    homeid = homeid,
    first_datetime = min(x$datetime, na.rm = TRUE),
    last_datetime = max(x$datetime, na.rm = TRUE),
    n_hourly_rows = nrow(x),
    n_observed_days = n_distinct(as.Date(x$datetime))
  )
})
# Ellenőrzés: 255 háztartást várunk
nrow(gas_coverage)

# Az első néhány háztartás
head(gas_coverage, 10)

# A lefedettségi mutatók összefoglalása
gas_coverage %>%
  summarise(
    min_hours = min(n_hourly_rows),
    q1_hours = quantile(n_hourly_rows, 0.25),
    median_hours = median(n_hourly_rows),
    mean_hours = mean(n_hourly_rows),
    q3_hours = quantile(n_hourly_rows, 0.75),
    max_hours = max(n_hourly_rows),
    
    min_days = min(n_observed_days),
    median_days = median(n_observed_days),
    mean_days = mean(n_observed_days),
    max_days = max(n_observed_days)
  )

max(gas_coverage$n_observed_days)






# ============================================================
# 11. Beltéri hőmérséklet – helyiségek feltérképezése
# ============================================================

# Cél:
# Megvizsgálni, hogy az IDEAL háztartásaiban
# hány és milyen típusú helyiséghez tartozik
# órás hőmérsékleti adat.
#
# Egyelőre csak a fájlneveket dolgozzuk fel,
# így nem szükséges beolvasni a mérési adatokat.

temperature_inventory <- tibble(
  file = temp_files,
  filename = basename(temp_files)
) %>%
  mutate(
    # Háztartás azonosítója
    homeid = str_extract(filename, "home\\d+"),
    
    roomid = str_match(
      filename,
      "^home\\d+_[a-z]+(\\d+)_sensor"
    )[, 2],
    # Helyiségtípus kinyerése a fájlnévből
    room_type = str_match(
      filename,
      "^home\\d+_([a-z]+)\\d+_sensor"
    )[, 2]
  )




# Ellenőrizzük a fájlnevek feldolgozását
head(
  temperature_inventory %>%
    select(homeid, roomid, room_type),
  10
)

# Hány különböző háztartás és helyiség szerepel?
temperature_inventory %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rooms = n_distinct(roomid),
    n_files = n()
  )

# Milyen helyiségtípusok vannak?
temperature_inventory %>%
  count(room_type, sort = TRUE)





# ============================================================
# 12. Hőmérsékletméréssel rendelkező helyiségek háztartásonként
# ============================================================

temperature_rooms_by_home <- temperature_inventory %>%
  group_by(homeid) %>%
  summarise(
    n_rooms = n_distinct(roomid),
    
    # Van-e nappali vagy amerikai konyhás nappali?
    has_livingroom = any(
      room_type %in% c("livingroom", "kitchenliving")
    ),
    
    # Van-e hálószoba?
    has_bedroom = any(room_type == "bedroom"),
    
    .groups = "drop"
  )

# A helyiségek számának eloszlása
temperature_rooms_by_home %>%
  count(n_rooms, sort = FALSE)

# Összefoglaló mutatók
temperature_rooms_by_home %>%
  summarise(
    min_rooms = min(n_rooms),
    median_rooms = median(n_rooms),
    mean_rooms = mean(n_rooms),
    max_rooms = max(n_rooms),
    homes_with_livingroom = sum(has_livingroom),
    homes_with_bedroom = sum(has_bedroom),
    homes_with_both = sum(has_livingroom & has_bedroom)
  )







# ============================================================
# 13. Hőmérsékleti idősorok időbeli lefedettsége
# ============================================================

# Cél:
# Helyiségenként meghatározni az első és utolsó mérés
# időpontját, az órás bejegyzések és a megfigyelt napok számát.
#
# Ez az hourly fájlok sorlefedettségét vizsgálja.
# Nem helyettesíti a korábban elvégzett propagation-auditot.

temperature_coverage <- purrr::map_dfr(
  seq_len(nrow(temperature_inventory)),
  function(i) {
    
    file <- temperature_inventory$file[i]
    
    x <- readr::read_csv(
      file,
      col_names = c("datetime", "temperature_raw"),
      show_col_types = FALSE
    )
    
    tibble(
      homeid = temperature_inventory$homeid[i],
      roomid = temperature_inventory$roomid[i],
      room_type = temperature_inventory$room_type[i],
      
      first_datetime = min(x$datetime, na.rm = TRUE),
      last_datetime = max(x$datetime, na.rm = TRUE),
      
      n_hourly_rows = nrow(x),
      n_observed_days = n_distinct(as.Date(x$datetime))
    )
  }
)



# Ellenőrzés
nrow(temperature_coverage)

# Helyiségenkénti órás bejegyzések eloszlása
temperature_coverage %>%
  summarise(
    min_hours = min(n_hourly_rows),
    median_hours = median(n_hourly_rows),
    mean_hours = mean(n_hourly_rows),
    max_hours = max(n_hourly_rows),
    
    min_days = min(n_observed_days),
    median_days = median(n_observed_days),
    max_days = max(n_observed_days)
  )

# Nappalik és hálószobák összehasonlítása
temperature_coverage %>%
  filter(room_type %in% c(
    "livingroom", "kitchenliving", "bedroom"
  )) %>%
  group_by(room_type) %>%
  summarise(
    n_rooms = n(),
    n_homes = n_distinct(homeid),
    median_hours = median(n_hourly_rows),
    median_days = median(n_observed_days),
    .groups = "drop"
  )





# ============================================================
# 14. Nappali hőmérsékleti adatok előkészítése
# ============================================================

livingroom_coverage <- temperature_coverage %>%
  filter(
    room_type %in% c("livingroom", "kitchenliving")
  )

# Hány helyiség és háztartás tartozik ide?
livingroom_coverage %>%
  summarise(
    n_rooms = n(),
    n_homes = n_distinct(homeid),
    first_measurement = min(first_datetime),
    last_measurement = max(last_datetime)
  )
livingroom_coverage %>%
  mutate(
    first_year = lubridate::year(first_datetime),
    last_year = lubridate::year(last_datetime)
  ) %>%
  count(first_year, last_year, sort = TRUE)



livingroom_coverage %>%
  mutate(
    first_year = lubridate::year(first_datetime),
    last_year = lubridate::year(last_datetime)
  ) %>%
  count(first_year, last_year, sort = TRUE)







# ============================================================
# 15. Nappali hőmérséklet – évszakos lefedettség
# ============================================================

livingroom_season_coverage <- purrr::map_dfr(
  seq_len(nrow(livingroom_coverage)),
  function(i) {
    
    file <- temperature_inventory$file[
      match(
        paste(livingroom_coverage$homeid[i],
              livingroom_coverage$roomid[i]),
        paste(temperature_inventory$homeid,
              temperature_inventory$roomid)
      )
    ]
    
    x <- readr::read_csv(
      file,
      col_names = c("datetime", "temperature_raw"),
      col_types = readr::cols(
        datetime = readr::col_datetime(),
        temperature_raw = readr::col_skip()
      ),
      show_col_types = FALSE
    )
    
    x %>%
      mutate(
        month = lubridate::month(datetime),
        year = lubridate::year(datetime),
        
        season = case_when(
          month %in% c(12, 1, 2) ~ "winter",
          month %in% 3:5 ~ "spring",
          month %in% 6:8 ~ "summer",
          TRUE ~ "autumn"
        ),
        
        # December a következő év teléhez tartozik
        season_year = if_else(
          month == 12,
          year + 1L,
          year
        )
      ) %>%
      group_by(season_year, season) %>%
      summarise(
        n_hours = n_distinct(datetime),
        n_days = n_distinct(as.Date(datetime)),
        .groups = "drop"
      ) %>%
      mutate(
        homeid = livingroom_coverage$homeid[i],
        roomid = livingroom_coverage$roomid[i],
        .before = 1
      )
  }
)



livingroom_season_summary <- livingroom_season_coverage %>%
  group_by(season_year, season) %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rooms = n(),
    median_hours = median(n_hours),
    median_days = median(n_days),
    .groups = "drop"
  ) %>%
  arrange(season_year, season)

print(livingroom_season_summary, n = Inf)







# ============================================================
# 16. A 2017/18-as téli nappali adatok eloszlása
# ============================================================

winter_2018 <- livingroom_season_coverage %>%
  filter(
    season_year == 2018,
    season == "winter"
  ) %>%
  mutate(
    # 2017. december – 2018. február: 90 nap = 2160 óra
    coverage_ratio = n_hours / 2160
  )

winter_2018 %>%
  summarise(
    n_rooms = n(),
    n_homes = n_distinct(homeid),
    
    min_hours = min(n_hours),
    q1_hours = quantile(n_hours, 0.25),
    median_hours = median(n_hours),
    q3_hours = quantile(n_hours, 0.75),
    max_hours = max(n_hours),
    
    median_coverage = median(coverage_ratio)
  )



# ============================================================
# 17. Electricity és nappali hőmérséklet:
#     közös háztartások a 2017/18-as télen
# ============================================================

# A téli nappali hőmérsékleti adatokkal rendelkező
# háztartások egyedi listája
winter_temperature_homes <- winter_2018 %>%
  distinct(homeid)

# Az electricity fájlokkal rendelkező háztartások
electricity_homes <- electricity_file_info %>%
  distinct(homeid)

# Közös háztartások
common_winter_homes <- winter_temperature_homes %>%
  inner_join(
    electricity_homes,
    by = "homeid"
  )

# Összefoglaló
tibble(
  temperature_homes = nrow(winter_temperature_homes),
  electricity_homes = nrow(electricity_homes),
  common_homes = nrow(common_winter_homes)
)


# ============================================================
# 18. Electricity és nappali hőmérséklet órás illesztése
#     Teszt egy háztartáson
# ============================================================

# Első közös háztartás kiválasztása
test_home <- common_winter_homes$homeid[1]

# Electricity fájl megkeresése
electricity_test_file <- hourly_files[
  str_detect(
    basename(hourly_files),
    paste0("^", test_home, "_electric-mains")
  )
]

# Nappali hőmérsékleti fájl megkeresése
temperature_test_file <- temperature_inventory %>%
  filter(
    homeid == test_home,
    room_type %in% c("livingroom", "kitchenliving")
  ) %>%
  pull(file)

# Ellenőrizzük, hány fájlt találtunk
tibble(
  homeid = test_home,
  electricity_files = length(electricity_test_file),
  temperature_files = length(temperature_test_file)
)









# ============================================================
# 18/A. Electricity fájl keresésének javítása
# ============================================================

# A háztartás azonosítóját a fájlnév elején keressük.
# Az electric-mains kifejezés bárhol szerepelhet utána.

electricity_test_file <- hourly_files[
  str_detect(
    basename(hourly_files),
    paste0("^", test_home, "_")
  ) &
    str_detect(
      basename(hourly_files),
      "electric-mains"
    )
]

# Ellenőrzés
basename(electricity_test_file)

length(electricity_test_file)

# ============================================================
# 18/B. Electricity – 2017/18-as tél, home100
# ============================================================

electricity_test <- readr::read_csv(
  electricity_test_file,
  col_names = c("datetime", "electricity_W"),
  show_col_types = FALSE
) %>%
  filter(
    datetime >= as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
    datetime <  as.POSIXct("2018-03-01 00:00:00", tz = "UTC")
  )

# Ellenőrzés
nrow(electricity_test)
head(electricity_test)




# ============================================================
# 18/C. Nappali hőmérséklet – 2017/18-as tél, home100
# ============================================================

temperature_test <- purrr::map_dfr(
  temperature_test_file,
  function(file) {
    
    roomid <- stringr::str_match(
      basename(file),
      "^home\\d+_[a-z]+(\\d+)_sensor"
    )[, 2]
    
    readr::read_csv(
      file,
      col_names = c("datetime", "temperature_raw"),
      show_col_types = FALSE
    ) %>%
      filter(
        datetime >= as.POSIXct("2017-12-01 00:00:00", tz = "UTC"),
        datetime <  as.POSIXct("2018-03-01 00:00:00", tz = "UTC")
      ) %>%
      mutate(
        roomid = roomid,
        temperature_C = temperature_raw / 10
      )
  }
)

# Ellenőrzés helyiségenként
temperature_test %>%
  group_by(roomid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_temperature = mean(temperature_C, na.rm = TRUE),
    min_temperature = min(temperature_C, na.rm = TRUE),
    max_temperature = max(temperature_C, na.rm = TRUE),
    .groups = "drop"
  )




# ============================================================
# 18/D. Közös időbélyegek ellenőrzése
# ============================================================

electricity_hours <- electricity_test %>%
  distinct(datetime)

temperature_hours <- temperature_test %>%
  distinct(datetime)

common_hours <- inner_join(
  electricity_hours,
  temperature_hours,
  by = "datetime"
)

tibble(
  electricity_hours = nrow(electricity_hours),
  temperature_hours = nrow(temperature_hours),
  common_hours = nrow(common_hours),
  overlap_electricity = nrow(common_hours) /
    nrow(electricity_hours)
)




# ============================================================
# 18/E. Az electricity és temperature időbélyegek ellenőrzése
# ============================================================

# Az első néhány időbélyeg összehasonlítása
head(electricity_hours$datetime, 5)
head(temperature_hours$datetime, 5)

# Időbélyegek típusa és időzónája
class(electricity_hours$datetime)
class(temperature_hours$datetime)

attr(electricity_hours$datetime, "tzone")
attr(temperature_hours$datetime, "tzone")

# A két adatsor időtartománya
range(electricity_hours$datetime)
range(temperature_hours$datetime)

# Hány pontosan egyező időbélyeg van?
nrow(common_hours)





# Az órás átfedés összefoglalása – home100

overlap_test_summary <- tibble(
  homeid = test_home,
  n_electricity_hours = nrow(electricity_hours),
  n_temperature_hours = nrow(temperature_hours),
  n_common_hours = nrow(common_hours),
  overlap_ratio = nrow(common_hours) / nrow(electricity_hours)
)

print(overlap_test_summary)





# ============================================================
# 19. Electricity és nappali hőmérséklet összekapcsolása
#     home100 – 2017/18-as tél
# ============================================================

# A két nappali hőmérséklete külön oszlopba kerül
temperature_wide <- temperature_test %>%
  select(datetime, roomid, temperature_C) %>%
  pivot_wider(
    names_from = roomid,
    values_from = temperature_C,
    names_prefix = "temp_room_"
  )

# Az electricity adatokhoz illesztjük a hőmérsékleteket
home100_winter_combined <- electricity_test %>%
  inner_join(
    temperature_wide,
    by = "datetime"
  )

# Első ellenőrzés
head(home100_winter_combined)

# Sorok száma
nrow(home100_winter_combined)

# Hiányzó értékek száma oszloponként
colSums(is.na(home100_winter_combined))






# ============================================================
# 20. Electricity–temperature órás átfedés
#     Teljes közös téli minta: 2017/18
# ============================================================

winter_start <- as.POSIXct("2017-12-01", tz = "UTC")
winter_end   <- as.POSIXct("2018-03-01", tz = "UTC")

# Az egyes háztartások téli átfedésének kiszámítása
winter_overlap_all <- purrr::map_dfr(
  common_winter_homes$homeid,
  function(h) {
    
    # Electricity fájl
    e_file <- hourly_files[
      str_detect(basename(hourly_files), paste0("^", h, "_")) &
        str_detect(basename(hourly_files), "electric-mains")
    ]
    
    # Nappali hőmérsékleti fájlok
    t_files <- temperature_inventory %>%
      filter(
        homeid == h,
        room_type %in% c("livingroom", "kitchenliving")
      ) %>%
      pull(file)
    
    # Electricity időbélyegek
    e_hours <- readr::read_csv(
      e_file,
      col_names = c("datetime", "value"),
      col_types = readr::cols(
        datetime = readr::col_datetime(),
        value = readr::col_skip()
      )
    ) %>%
      filter(datetime >= winter_start, datetime < winter_end) %>%
      distinct(datetime)
    
    # Temperature időbélyegek – több nappali esetén is egyediek
    t_hours <- purrr::map_dfr(t_files, function(f) {
      readr::read_csv(
        f,
        col_names = c("datetime", "value"),
        col_types = readr::cols(
          datetime = readr::col_datetime(),
          value = readr::col_skip()
        )
      ) %>%
        filter(datetime >= winter_start, datetime < winter_end) %>%
        select(datetime)
    }) %>%
      distinct(datetime)
    
    # Közös órák száma
    n_common <- nrow(inner_join(e_hours, t_hours, by = "datetime"))
    
    tibble(
      homeid = h,
      n_electricity_hours = nrow(e_hours),
      n_temperature_hours = nrow(t_hours),
      n_common_hours = n_common,
      overlap_ratio = if (nrow(e_hours) > 0) {
        n_common / nrow(e_hours)
      } else {
        NA_real_
      }
    )
  }
)




# Háztartások száma
nrow(winter_overlap_all)

# Átfedés összefoglalása
winter_overlap_all %>%
  summarise(
    homes_with_common_hours = sum(n_common_hours > 0),
    min_common_hours = min(n_common_hours),
    median_common_hours = median(n_common_hours),
    mean_common_hours = mean(n_common_hours),
    max_common_hours = max(n_common_hours),
    median_overlap = median(overlap_ratio, na.rm = TRUE)
  )

# A legkevesebb közös órával rendelkező háztartások
winter_overlap_all %>%
  arrange(n_common_hours) %>%
  head(10) 


# ============================================================
# 21. A közös téli órák lefedettsége
# ============================================================

winter_overlap_all <- winter_overlap_all %>%
  mutate(
    winter_coverage_ratio = n_common_hours / 2160
  )

winter_overlap_all %>%
  summarise(
    n_homes = n(),
    at_least_50 = sum(winter_coverage_ratio >= 0.50),
    at_least_75 = sum(winter_coverage_ratio >= 0.75),
    at_least_90 = sum(winter_coverage_ratio >= 0.90),
    median_coverage = median(winter_coverage_ratio),
    median_overlap = median(overlap_ratio, na.rm = TRUE)
  )




# ============================================================
# 22. Lehetséges fő téli minta – 75%-os lefedettség
# ============================================================

winter_sample_75 <- winter_overlap_all %>%
  filter(winter_coverage_ratio >= 0.75) %>%
  select(
    homeid,
    n_common_hours,
    winter_coverage_ratio
  )

# Ellenőrzés
nrow(winter_sample_75)

summary(winter_sample_75$winter_coverage_ratio)

# ============================================================
# 23. Havi electricity–temperature lefedettség
#     A 154 háztartásban
# ============================================================

winter_monthly_coverage <- purrr::map_dfr(
  winter_sample_75$homeid,
  function(h) {
    
    # Electricity fájl
    e_file <- hourly_files[
      str_detect(basename(hourly_files), paste0("^", h, "_")) &
        str_detect(basename(hourly_files), "electric-mains")
    ]
    
    # Nappali hőmérsékleti fájlok
    t_files <- temperature_inventory %>%
      filter(
        homeid == h,
        room_type %in% c("livingroom", "kitchenliving")
      ) %>%
      pull(file)
    
    # Electricity időbélyegek
    e_hours <- readr::read_csv(
      e_file,
      col_names = c("datetime", "value"),
      col_types = readr::cols(
        datetime = readr::col_datetime(),
        value = readr::col_skip()
      )
    ) %>%
      filter(datetime >= winter_start, datetime < winter_end) %>%
      distinct(datetime)
    
    # Nappali hőmérsékleti időbélyegek
    t_hours <- purrr::map_dfr(t_files, function(f) {
      readr::read_csv(
        f,
        col_names = c("datetime", "value"),
        col_types = readr::cols(
          datetime = readr::col_datetime(),
          value = readr::col_skip()
        )
      ) %>%
        filter(datetime >= winter_start, datetime < winter_end) %>%
        select(datetime)
    }) %>%
      distinct(datetime)
    
    # Csak a közös órák
    inner_join(e_hours, t_hours, by = "datetime") %>%
      mutate(
        homeid = h,
        month = lubridate::month(datetime)
      ) %>%
      count(homeid, month, name = "n_common_hours")
  }
)

# Teljes hónapokhoz viszonyított lefedettség
winter_monthly_coverage <- winter_monthly_coverage %>%
  mutate(
    possible_hours = case_when(
      month == 12 ~ 744,
      month == 1  ~ 744,
      month == 2  ~ 672
    ),
    monthly_coverage = n_common_hours / possible_hours
  )

winter_monthly_coverage %>%
  group_by(month) %>%
  summarise(
    n_homes = n_distinct(homeid),
    median_coverage = median(monthly_coverage),
    min_coverage = min(monthly_coverage),
    .groups = "drop"
  ) %>%
  arrange(match(month, c(12, 1, 2)))
winter_monthly_coverage %>%
  group_by(month) %>%
  summarise(
    n_homes = n_distinct(homeid),
    median_coverage = median(monthly_coverage),
    min_coverage = min(monthly_coverage),
    .groups = "drop"
  ) %>%
  arrange(match(month, c(12, 1, 2)))




# ============================================================
# 24. Havi lefedettség ellenőrzése háztartásonként
# ============================================================

monthly_sample_check <- winter_monthly_coverage %>%
  group_by(homeid) %>%
  summarise(
    min_monthly_coverage = min(monthly_coverage),
    all_months_75 = all(monthly_coverage >= 0.75),
    .groups = "drop"
  )

monthly_sample_check %>%
  summarise(
    total_homes = n(),
    homes_all_months_75 = sum(all_months_75),
    homes_below_75_in_any_month = sum(!all_months_75)
  )



# ============================================================
# 25. A fő téli minta háztartásainak rögzítése
# ============================================================

winter_main_homes <- winter_sample_75 %>%
  select(homeid)

winter_monthly_75_homes <- monthly_sample_check %>%
  filter(all_months_75) %>%
  select(homeid)

winter_90_homes <- winter_overlap_all %>%
  filter(winter_coverage_ratio >= 0.90) %>%
  select(homeid)

# Ellenőrzés
tibble(
  sample = c("Fő minta", "Havi 75%-os", "Téli 90%-os"),
  n_homes = c(
    nrow(winter_main_homes),
    nrow(winter_monthly_75_homes),
    nrow(winter_90_homes)
  )
)




# ============================================================
# 26. A fő téli minta electricity-adatainak beolvasása
# ============================================================

winter_electricity <- purrr::map_dfr(
  winter_main_homes$homeid,
  function(h) {
    
    # A háztartáshoz tartozó electricity-fájl
    e_file <- hourly_files[
      str_detect(basename(hourly_files), paste0("^", h, "_")) &
        str_detect(basename(hourly_files), "electric-mains")
    ]
    
    # Órás fogyasztási adatok beolvasása
    readr::read_csv(
      e_file,
      col_names = c("datetime", "electricity_W"),
      show_col_types = FALSE
    ) %>%
      filter(
        datetime >= winter_start,
        datetime < winter_end
      ) %>%
      mutate(homeid = h) %>%
      select(homeid, datetime, electricity_W)
  }
)

# Ellenőrzés
winter_electricity %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rows = n(),
    missing_values = sum(is.na(electricity_W)),
    min_W = min(electricity_W, na.rm = TRUE),
    median_W = median(electricity_W, na.rm = TRUE),
    max_W = max(electricity_W, na.rm = TRUE)
  )



# ============================================================
# 27. Háztartásszintű villamosenergia-mutatók
#     2017/18-as tél – 154 háztartás
# ============================================================

winter_electricity_home_stats <- winter_electricity %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n(),
    mean_W = mean(electricity_W),
    median_W = median(electricity_W),
    sd_W = sd(electricity_W),
    p95_W = quantile(electricity_W, 0.95),
    max_W = max(electricity_W),
    .groups = "drop"
  )

# A háztartások közötti különbségek összefoglalása
winter_electricity_home_stats %>%
  summarise(
    n_homes = n(),
    min_mean_W = min(mean_W),
    median_mean_W = median(mean_W),
    max_mean_W = max(mean_W),
    median_sd_W = median(sd_W),
    median_p95_W = median(p95_W)
  )





# ============================================================
# 28. Átlagos napi villamosenergia-profil
#     154 háztartás – 2017/18-as tél
# ============================================================

winter_hourly_profiles <- winter_electricity %>%
  mutate(
    hour = lubridate::hour(datetime)
  ) %>%
  group_by(homeid, hour) %>%
  summarise(
    mean_W = mean(electricity_W),
    n_observations = n(),
    .groups = "drop"
  )

# A teljes minta átlagos napi profilja
winter_average_daily_profile <- winter_hourly_profiles %>%
  group_by(hour) %>%
  summarise(
    mean_W = mean(mean_W),
    median_W = median(mean_W),
    n_homes = n_distinct(homeid),
    .groups = "drop"
  )

print(winter_average_daily_profile, n = 24)





# ============================================================
# 29. Napi profil aggregálásának ellenőrzése
# ============================================================

winter_hourly_profiles %>%
  filter(hour %in% c(3, 8, 18)) %>%
  group_by(hour) %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rows = n(),
    mean_W_check = mean(mean_W),
    median_W_check = median(mean_W),
    min_W = min(mean_W),
    max_W = max(mean_W),
    .groups = "drop"
  )


# ============================================================
# 30. A napi profil átlagának és mediánjának helyes számítása
# ============================================================

winter_average_daily_profile <- winter_hourly_profiles %>%
  group_by(hour) %>%
  summarise(
    average_W = mean(mean_W),
    median_W = median(mean_W),
    n_homes = n_distinct(homeid),
    .groups = "drop"
  )

print(winter_average_daily_profile, n = 24)
# ============================================================
# 31. Átlagos és medián napi fogyasztási profil
# ============================================================

winter_average_daily_profile %>%
  pivot_longer(
    cols = c(average_W, median_W),
    names_to = "statistic",
    values_to = "power_W"
  ) %>%
  ggplot(aes(x = hour, y = power_W, color = statistic)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.5) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "A háztartások átlagos napi villamosenergia-profilja",
    subtitle = "2017/2018-as tél, 154 skóciai háztartás",
    x = "Óra",
    y = "Átlagos teljesítmény (W)",
    color = "Mutató"
  ) +
  theme_minimal()





# ============================================================
# 32. Háztartási napi profilok normalizálása
# ============================================================

winter_profiles_normalized <- winter_hourly_profiles %>%
  group_by(homeid) %>%
  mutate(
    home_daily_mean_W = mean(mean_W),
    normalized_W = mean_W / home_daily_mean_W
  ) %>%
  ungroup()

# Ellenőrzés
winter_profiles_normalized %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n(),
    mean_normalized = mean(normalized_W),
    .groups = "drop"
  ) %>%
  summarise(
    n_homes = n(),
    min_hours = min(n_hours),
    max_hours = max(n_hours),
    min_mean_normalized = min(mean_normalized),
    max_mean_normalized = max(mean_normalized)
  )




# ============================================================
# 33. Normalizált napi fogyasztási profilok ábrázolása
# ============================================================

ggplot(
  winter_profiles_normalized,
  aes(x = hour, y = normalized_W, group = homeid)
) +
  geom_line(
    color = "grey60",
    alpha = 0.15,
    linewidth = 0.4
  ) +
  stat_summary(
    aes(group = 1),
    fun = mean,
    geom = "line",
    color = "red",
    linewidth = 1.3
  ) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Háztartások normalizált napi villamosenergia-profiljai",
    subtitle = "2017/2018-as tél – 154 háztartás",
    x = "Óra",
    y = "Relatív villamos teljesítmény"
  ) +
  theme_minimal()






# ============================================================
# 34. Klaszterezési adatmátrix létrehozása
# ============================================================

winter_cluster_data <- winter_profiles_normalized %>%
  select(homeid, hour, normalized_W) %>%
  pivot_wider(
    names_from = hour,
    values_from = normalized_W,
    names_prefix = "hour_"
  )

# Ellenőrzés
winter_cluster_data %>%
  summarise(
    n_homes = n(),
    n_variables = ncol(winter_cluster_data) - 1,
    missing_values = sum(is.na(as.matrix(
      select(winter_cluster_data, -homeid)
    )))
  )







# ============================================================
# 35. Klaszterszám vizsgálata – könyökmódszer
# ============================================================

# Csak a 24 normalizált órás változót használjuk
cluster_matrix <- winter_cluster_data %>%
  select(-homeid) %>%
  as.matrix()

# Reprodukálhatóság
set.seed(123)

# K-means modellek 2–8 klaszterrel
elbow_results <- purrr::map_dfr(2:8, function(k) {
  
  model <- kmeans(
    cluster_matrix,
    centers = k,
    nstart = 50
  )
  
  tibble(
    k = k,
    total_withinss = model$tot.withinss
  )
})

# Eredmények ábrázolása
ggplot(elbow_results, aes(x = k, y = total_withinss)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = 2:8) +
  labs(
    title = "Optimális klaszterszám vizsgálata",
    subtitle = "Könyökmódszer – 154 háztartás",
    x = "Klaszterek száma",
    y = "Klasztereken belüli négyzetösszeg"
  ) +
  theme_minimal()






# ============================================================
# 36. Hétköznapi és hétvégi villamosenergia-fogyasztás
# ============================================================

winter_weekday_weekend <- winter_electricity %>%
  mutate(
    day_type = if_else(
      lubridate::wday(datetime, week_start = 1) <= 5,
      "weekday",
      "weekend"
    )
  ) %>%
  group_by(homeid, day_type) %>%
  summarise(
    mean_W = mean(electricity_W),
    n_hours = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = day_type,
    values_from = c(mean_W, n_hours)
  ) %>%
  mutate(
    weekend_weekday_ratio = mean_W_weekend / mean_W_weekday
  )

# A hétvégi és hétköznapi különbségek összefoglalása

winter_weekday_weekend %>%
  summarise(
    n_homes = n(),
    median_weekday_W = median(mean_W_weekday, na.rm = TRUE),
    median_weekend_W = median(mean_W_weekend, na.rm = TRUE),
    median_ratio = median(weekend_weekday_ratio, na.rm = TRUE),
    min_ratio = min(weekend_weekday_ratio, na.rm = TRUE),
    max_ratio = max(weekend_weekday_ratio, na.rm = TRUE)
  )



# ============================================================
# 37. Hétköznapi és hétvégi megfigyelések lefedettsége
# ============================================================

winter_weekday_weekend %>%
  summarise(
    min_weekday_hours = min(n_hours_weekday),
    median_weekday_hours = median(n_hours_weekday),
    min_weekend_hours = min(n_hours_weekend),
    median_weekend_hours = median(n_hours_weekend),
    homes_under_100_weekend_hours =
      sum(n_hours_weekend < 100, na.rm = TRUE)
  )


# ============================================================
# 38. Fogyasztási ingadozás – variációs együttható
# ============================================================

winter_electricity_home_stats <- winter_electricity_home_stats %>%
  mutate(
    cv_W = sd_W / mean_W
  )

# A háztartások közötti különbségek

winter_electricity_home_stats %>%
  summarise(
    n_homes = n(),
    min_cv = min(cv_W),
    median_cv = median(cv_W),
    mean_cv = mean(cv_W),
    max_cv = max(cv_W)
  )




# ============================================================
# 39. Reggeli és esti fogyasztási csúcsok összehasonlítása
# ============================================================

winter_morning_evening <- winter_hourly_profiles %>%
  mutate(
    period = case_when(
      hour >= 6 & hour <= 9 ~ "morning",
      hour >= 17 & hour <= 20 ~ "evening",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(period)) %>%
  group_by(homeid, period) %>%
  summarise(
    period_mean_W = mean(mean_W),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = period_mean_W
  ) %>%
  mutate(
    evening_morning_ratio = evening / morning
  )

# Eredmények összefoglalása
winter_morning_evening %>%
  summarise(
    n_homes = n(),
    median_ratio = median(evening_morning_ratio),
    min_ratio = min(evening_morning_ratio),
    max_ratio = max(evening_morning_ratio),
    homes_evening_higher = sum(evening_morning_ratio > 1),
    homes_morning_higher = sum(evening_morning_ratio < 1)
  )




# ============================================================
# 40. Kibővített háztartási fogyasztási adatállomány
# ============================================================

winter_cluster_features <- winter_cluster_data %>%
  left_join(
    winter_electricity_home_stats %>%
      select(homeid, mean_W, cv_W),
    by = "homeid"
  ) %>%
  left_join(
    winter_weekday_weekend %>%
      select(homeid, weekend_weekday_ratio),
    by = "homeid"
  ) %>%
  left_join(
    winter_morning_evening %>%
      select(homeid, evening_morning_ratio),
    by = "homeid"
  )

# Ellenőrzés
winter_cluster_features %>%
  summarise(
    n_homes = n(),
    n_variables = ncol(winter_cluster_features) - 1,
    missing_values = sum(is.na(winter_cluster_features))
  )


# ============================================================
# 41. Klaszterezési bemeneti mátrixok
# ============================================================

# A modell: 24 normalizált órás profil
cluster_A <- winter_cluster_features %>%
  select(starts_with("hour_")) %>%
  as.matrix()

# B modell: 24 órás profil + 3 kiegészítő változó
# A profilváltozókat egységesen standardizáljuk.
profile_scaled <- winter_cluster_features %>%
  select(starts_with("hour_")) %>%
  scale()

# A három további változó standardizálása
extra_scaled <- winter_cluster_features %>%
  transmute(
    log_mean_W = log(mean_W),
    cv_W = cv_W,
    weekend_weekday_ratio = weekend_weekday_ratio
  ) %>%
  scale()

# A két változócsoport egyenlő összsúlya
cluster_B <- cbind(
  profile_scaled / sqrt(24),
  extra_scaled / sqrt(3)
)

# Ellenőrzés
tibble(
  model = c("A – napi ritmus", "B – kibővített"),
  n_homes = c(nrow(cluster_A), nrow(cluster_B)),
  n_variables = c(ncol(cluster_A), ncol(cluster_B)),
  missing_values = c(sum(is.na(cluster_A)), sum(is.na(cluster_B)))
)





# ============================================================
# 42. Sziluettmutató számítása – A és B modell
# ============================================================

library(cluster)

# Függvény a különböző klaszterszámok értékelésére
calculate_silhouette <- function(data, model_name) {
  
  distances <- dist(data)
  
  purrr::map_dfr(2:8, function(k) {
    
    set.seed(123)
    
    km <- kmeans(
      data,
      centers = k,
      nstart = 50
    )
    
    sil <- silhouette(km$cluster, distances)
    
    tibble(
      model = model_name,
      k = k,
      avg_silhouette = mean(sil[, "sil_width"]),
      min_cluster_size = min(table(km$cluster))
    )
  })
}

# Mindkét modell értékelése
silhouette_results <- bind_rows(
  calculate_silhouette(cluster_A, "A – napi ritmus"),
  calculate_silhouette(cluster_B, "B – kibővített")
)

# Eredmények
print(silhouette_results, n = 14)



# ============================================================
# 44. Villamosenergia-lefedettség napszak szerint
# ============================================================

electricity_hour_coverage <- winter_electricity %>%
  mutate(hour = lubridate::hour(datetime)) %>%
  count(homeid, hour, name = "observed_hours") %>%
  mutate(coverage_ratio = observed_hours / 90) %>%
  group_by(hour) %>%
  summarise(
    mean_coverage = mean(coverage_ratio),
    min_coverage = min(coverage_ratio),
    .groups = "drop"
  )

print(electricity_hour_coverage, n = 24)




# ============================================================
# 45. Napszaki lefedettség háztartásonként
# ============================================================

electricity_home_hour_coverage <- winter_electricity %>%
  mutate(hour = lubridate::hour(datetime)) %>%
  count(homeid, hour, name = "observed_hours") %>%
  mutate(coverage_ratio = observed_hours / 90)

electricity_home_hour_coverage %>%
  filter(hour %in% c(2, 5, 8, 18)) %>%
  group_by(hour) %>%
  summarise(
    n_homes = n(),
    median_coverage = median(coverage_ratio),
    homes_below_75 = sum(coverage_ratio < 0.75),
    homes_below_90 = sum(coverage_ratio < 0.90),
    .groups = "drop"
  )


# ============================================================
# 46. A 02:00-s mérések hiánya naptári napok szerint
# ============================================================

missing_2am_by_day <- winter_electricity %>%
  filter(lubridate::hour(datetime) == 2) %>%
  mutate(date = as.Date(datetime, tz = "UTC")) %>%
  count(date, name = "n_homes_observed") %>%
  right_join(
    tibble(
      date = seq(
        as.Date("2017-12-01"),
        as.Date("2018-02-28"),
        by = "day"
      )
    ),
    by = "date"
  ) %>%
  mutate(
    n_homes_observed = replace_na(n_homes_observed, 0L),
    n_homes_missing = 154 - n_homes_observed
  )

missing_2am_by_day %>%
  summarise(
    n_days = n(),
    days_all_missing = sum(n_homes_observed == 0),
    days_all_observed = sum(n_homes_observed == 154),
    median_homes_missing = median(n_homes_missing),
    max_homes_missing = max(n_homes_missing)
  )



# ============================================================
# 47. Téli nappalihőmérséklet-adatok beolvasása
# ============================================================

winter_temperature <- temperature_inventory %>%
  semi_join(winter_main_homes, by = "homeid") %>%
  filter(room_type %in% c("livingroom", "kitchenliving")) %>%
  mutate(
    data = purrr::map(file, function(f) {
      readr::read_csv(
        f,
        col_names = c("datetime", "temperature_raw"),
        show_col_types = FALSE
      ) %>%
        filter(
          datetime >= winter_start,
          datetime < winter_end
        ) %>%
        mutate(
          temperature_C = temperature_raw / 10
        ) %>%
        select(datetime, temperature_C)
    })
  ) %>%
  select(homeid, roomid, room_type, data) %>%
  tidyr::unnest(data)

# Első ellenőrzés
winter_temperature %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rooms = n_distinct(paste(homeid, roomid)),
    n_observations = n(),
    min_temperature = min(temperature_C, na.rm = TRUE),
    median_temperature = median(temperature_C, na.rm = TRUE),
    max_temperature = max(temperature_C, na.rm = TRUE)
  )


# ============================================================
# 48. Több nappalival rendelkező háztartások
# ============================================================

winter_temperature %>%
  distinct(homeid, roomid, room_type) %>%
  count(homeid, name = "n_rooms") %>%
  filter(n_rooms > 1) %>%
  arrange(desc(n_rooms))




# ============================================================
# 49. Két nappalival rendelkező háztartások vizsgálata
# ============================================================

multi_room_homes <- winter_temperature %>%
  distinct(homeid, roomid) %>%
  count(homeid, name = "n_rooms") %>%
  filter(n_rooms > 1) %>%
  select(homeid)

multi_room_comparison <- winter_temperature %>%
  semi_join(multi_room_homes, by = "homeid") %>%
  group_by(homeid, roomid, room_type) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_temp_C = mean(temperature_C, na.rm = TRUE),
    median_temp_C = median(temperature_C, na.rm = TRUE),
    min_temp_C = min(temperature_C, na.rm = TRUE),
    max_temp_C = max(temperature_C, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(homeid, roomid)

print(multi_room_comparison, n = 12)



# ============================================================
# 50. Háztartásszintű órás nappalihőmérséklet
# ============================================================

winter_temperature_hourly <- winter_temperature %>%
  group_by(homeid, datetime) %>%
  summarise(
    temperature_C = mean(temperature_C, na.rm = TRUE),
    n_rooms_measured = n_distinct(roomid),
    .groups = "drop"
  )

# Ellenőrzés
winter_temperature_hourly %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_observations = n(),
    duplicated_home_hours = n() - n_distinct(homeid, datetime),
    min_temperature = min(temperature_C),
    median_temperature = median(temperature_C),
    max_temperature = max(temperature_C)
  )


# ============================================================
# 51. Háztartásszintű téli hőmérsékleti mutatók
# ============================================================

winter_temperature_home_stats <- winter_temperature_hourly %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n(),
    mean_temp_C = mean(temperature_C),
    median_temp_C = median(temperature_C),
    sd_temp_C = sd(temperature_C),
    share_below_18 = mean(temperature_C < 18),
    .groups = "drop"
  )

# A 154 háztartás mutatóinak összefoglalása
winter_temperature_home_stats %>%
  summarise(
    n_homes = n(),
    min_mean_temp = min(mean_temp_C),
    median_mean_temp = median(mean_temp_C),
    max_mean_temp = max(mean_temp_C),
    median_sd_temp = median(sd_temp_C),
    median_share_below_18 = median(share_below_18)
  )



# ============================================================
# 52. Szélsőséges téli átlaghőmérsékletek ellenőrzése
# ============================================================

winter_temperature_home_stats %>%
  filter(
    mean_temp_C < 15 |
      mean_temp_C > 24
  ) %>%
  arrange(mean_temp_C) %>%
  select(
    homeid,
    n_hours,
    mean_temp_C,
    median_temp_C,
    sd_temp_C,
    share_below_18
  )


# ============================================================
# 53. Páratartalomfájlok azonosítása
# ============================================================

humidity_files <- hourly_files[
  grepl("humidity", basename(hourly_files), ignore.case = TRUE)
]

# Fájlok száma és néhány példa
length(humidity_files)
head(basename(humidity_files), 10)



# Az első 10 páratartalomfájl neve
head(basename(humidity_files), 10)



# ============================================================
# 55. Nappali páratartalomfájlok azonosítása
# ============================================================

humidity_inventory <- tibble(
  file = humidity_files,
  filename = basename(humidity_files)
) %>%
  mutate(
    homeid = stringr::str_extract(filename, "^home[0-9]+"),
    roomid = stringr::str_match(
      filename,
      "_[a-z]+([0-9]+)_sensor"
    )[, 2]
  ) %>%
  semi_join(
    winter_temperature %>% distinct(homeid, roomid),
    by = c("homeid", "roomid")
  )

# Ellenőrzés
humidity_inventory %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_rooms = n_distinct(paste(homeid, roomid)),
    n_files = n()
  )



# ============================================================
# 56. Téli páratartalomadatok beolvasása
# ============================================================

winter_humidity <- humidity_inventory %>%
  mutate(
    data = purrr::map(file, function(f) {
      readr::read_csv(
        f,
        col_names = c("datetime", "humidity_raw"),
        show_col_types = FALSE
      ) %>%
        filter(
          datetime >= winter_start,
          datetime < winter_end
        ) %>%
        mutate(humidity_pct = humidity_raw / 10) %>%
        select(datetime, humidity_pct)
    })
  ) %>%
  select(homeid, roomid, filename, data) %>%
  tidyr::unnest(data)

# Első ellenőrzés
winter_humidity %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_observations = n(),
    min_humidity = min(humidity_pct, na.rm = TRUE),
    median_humidity = median(humidity_pct, na.rm = TRUE),
    max_humidity = max(humidity_pct, na.rm = TRUE)
  )






# ============================================================
# 57. Háztartásszintű órás páratartalom
# ============================================================

winter_humidity_hourly <- winter_humidity %>%
  group_by(homeid, roomid, datetime) %>%
  summarise(
    room_humidity_pct = mean(humidity_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(homeid, datetime) %>%
  summarise(
    humidity_pct = mean(room_humidity_pct, na.rm = TRUE),
    .groups = "drop"
  )

# Ellenőrzés
winter_humidity_hourly %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_observations = n(),
    duplicated_home_hours = n() - n_distinct(homeid, datetime),
    median_humidity = median(humidity_pct, na.rm = TRUE)
  )



# ============================================================
# 58. Háztartásszintű téli páratartalmi mutatók
# ============================================================

winter_humidity_home_stats <- winter_humidity_hourly %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n(),
    mean_humidity_pct = mean(humidity_pct, na.rm = TRUE),
    median_humidity_pct = median(humidity_pct, na.rm = TRUE),
    sd_humidity_pct = sd(humidity_pct, na.rm = TRUE),
    share_above_60 = mean(humidity_pct > 60, na.rm = TRUE),
    .groups = "drop"
  )

# A háztartási mutatók összefoglalása
winter_humidity_home_stats %>%
  summarise(
    n_homes = n(),
    min_mean_humidity = min(mean_humidity_pct),
    median_mean_humidity = median(mean_humidity_pct),
    max_mean_humidity = max(mean_humidity_pct),
    median_sd_humidity = median(sd_humidity_pct),
    median_share_above_60 = median(share_above_60)
  )



# ============================================================
# 59. Gázfogyasztási fájlok azonosítása
# ============================================================

gas_files <- hourly_files[
  grepl("_gas\\.csv\\.gz$", basename(hourly_files))
]

# Fájlok száma és elnevezése
length(gas_files)
head(basename(gas_files), 10)


# ============================================================
# 60. Gázfájlok kiválasztása a 154 háztartáshoz
# ============================================================

gas_inventory <- tibble(
  file = gas_files,
  filename = basename(gas_files)
) %>%
  mutate(
    homeid = stringr::str_extract(filename, "^home[0-9]+")
  ) %>%
  semi_join(winter_main_homes, by = "homeid")

# Ellenőrzés
gas_inventory %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_files = n()
  )


# ============================================================
# 61. Téli gázfogyasztási adatok beolvasása
# ============================================================

winter_gas <- gas_inventory %>%
  mutate(
    data = purrr::map(file, function(f) {
      readr::read_csv(
        f,
        col_names = c("datetime", "gas_Wh"),
        show_col_types = FALSE
      ) %>%
        filter(
          datetime >= winter_start,
          datetime < winter_end
        ) %>%
        select(datetime, gas_Wh)
    })
  ) %>%
  select(homeid, data) %>%
  tidyr::unnest(data)

# Első ellenőrzés
winter_gas %>%
  summarise(
    n_homes = n_distinct(homeid),
    n_observations = n(),
    min_gas = min(gas_Wh, na.rm = TRUE),
    median_gas = median(gas_Wh, na.rm = TRUE),
    max_gas = max(gas_Wh, na.rm = TRUE),
    share_zero = mean(gas_Wh == 0, na.rm = TRUE)
  )



# ============================================================
# 62. Téli gázmérések időbeli lefedettsége
# ============================================================

winter_gas_coverage <- winter_gas %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    total_gas_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    max_hourly_Wh = max(gas_Wh, na.rm = TRUE),
    .groups = "drop"
  )

winter_gas_coverage %>%
  summarise(
    n_homes = n(),
    min_hours = min(n_hours),
    median_hours = median(n_hours),
    max_hours = max(n_hours),
    median_total_kWh = median(total_gas_kWh),
    max_hourly_Wh = max(max_hourly_Wh)
  )


# ============================================================
# 63. Legnagyobb gázfogyasztási értékek
# ============================================================

winter_gas %>%
  arrange(desc(gas_Wh)) %>%
  select(homeid, datetime, gas_Wh) %>%
  slice_head(n = 10)



# ============================================================
# 64. Gázértékek eloszlása és kiugró értékek gyakorisága
# ============================================================

winter_gas %>%
  summarise(
    median_Wh = median(gas_Wh, na.rm = TRUE),
    p95_Wh = quantile(gas_Wh, 0.95, na.rm = TRUE),
    p99_Wh = quantile(gas_Wh, 0.99, na.rm = TRUE),
    p999_Wh = quantile(gas_Wh, 0.999, na.rm = TRUE),
    n_above_50000 = sum(gas_Wh > 50000, na.rm = TRUE),
    n_above_100000 = sum(gas_Wh > 100000, na.rm = TRUE),
    n_above_500000 = sum(gas_Wh > 500000, na.rm = TRUE)
  )




# ============================================================
# 65. Kiugró gázérték környezete
# ============================================================

winter_gas %>%
  filter(
    homeid == "home86",
    datetime >= as.POSIXct("2018-02-21", tz = "UTC"),
    datetime < as.POSIXct("2018-02-25", tz = "UTC")
  ) %>%
  arrange(datetime) %>%
  select(datetime, gas_Wh) %>%
  print(n = 100)




# ============================================================
# 66. Kiugró gázmérés előtti és utáni időpontok
# ============================================================

winter_gas %>%
  filter(homeid == "home86") %>%
  arrange(datetime) %>%
  mutate(
    previous_datetime = lag(datetime),
    hours_since_previous = as.numeric(
      difftime(datetime, previous_datetime, units = "hours")
    ),
    next_datetime = lead(datetime)
  ) %>%
  filter(gas_Wh > 100000) %>%
  select(
    datetime,
    gas_Wh,
    previous_datetime,
    hours_since_previous,
    next_datetime
  )



# ============================================================
# 67. Gázmennyiség és mérési időköz kapcsolata
# ============================================================

gas_intervals <- winter_gas %>%
  arrange(homeid, datetime) %>%
  group_by(homeid) %>%
  mutate(
    hours_since_previous = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  ) %>%
  ungroup()

gas_intervals %>%
  filter(!is.na(hours_since_previous)) %>%
  summarise(
    correlation = cor(
      log1p(hours_since_previous),
      log1p(gas_Wh),
      use = "complete.obs"
    ),
    median_gap_hours = median(hours_since_previous),
    p95_gap_hours = quantile(hours_since_previous, 0.95),
    max_gap_hours = max(hours_since_previous)
  )


# ============================================================
# 68. Sensor propagation fájlok keresése
# ============================================================

auxiliary_path <- dirname(hourly_path)

propagation_files <- list.files(
  auxiliary_path,
  pattern = "propagation",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

length(propagation_files)
head(propagation_files, 10)



# ============================================================
# 69. Propagation adatok szerkezetének vizsgálata
# ============================================================

propagation_data <- readr::read_csv(
  propagation_files[1],
  show_col_types = FALSE
)

# Méret, oszlopnevek és első sorok
dim(propagation_data)
names(propagation_data)
head(propagation_data, 5)

# ============================================================
# 70. Háztartásszintű propagation a téli mintában
# ============================================================

winter_propagation <- propagation_data %>%
  filter(time >= winter_start, time < winter_end) %>%
  pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) %>%
  mutate(homeid = as.integer(homeid)) %>%
  semi_join(winter_main_homes, by = "homeid")

winter_propagation_stats <- winter_propagation %>%
  group_by(homeid) %>%
  summarise(
    mean_propagation = mean(propagation_pct, na.rm = TRUE),
    share_zero = mean(propagation_pct == 0, na.rm = TRUE),
    .groups = "drop"
  )

summary(winter_propagation_stats$mean_propagation)
summary(winter_propagation_stats$share_zero)



# Háztartásazonosítók egységesítése és téli adatok szűrése

winter_propagation <- propagation_data %>%
  filter(time >= winter_start, time < winter_end) %>%
  pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) %>%
  mutate(homeid = as.character(homeid)) %>%
  semi_join(winter_main_homes, by = "homeid")

# Háztartásonkénti adatminőség

winter_propagation_stats <- winter_propagation %>%
  group_by(homeid) %>%
  summarise(
    mean_propagation = mean(propagation_pct, na.rm = TRUE),
    share_zero = mean(propagation_pct == 0, na.rm = TRUE),
    .groups = "drop"
  )

# Eredmények
n_distinct(winter_propagation$homeid)
summary(winter_propagation_stats$mean_propagation)
summary(winter_propagation_stats$share_zero)





# 70. lépés – Javított összekapcsolás

winter_propagation <- propagation_data %>%
  filter(time >= winter_start, time < winter_end) %>%
  pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) %>%
  mutate(homeid = as.character(homeid)) %>%
  semi_join(winter_main_homes, by = "homeid")

# Ellenőrizzük, megvan-e mind a 154 háztartás
n_distinct(winter_propagation$homeid)




winter_main_homes$homeid <- as.integer(winter_main_homes$homeid)








# Háztartásazonosítók egységesítése és téli adatok szűrése

winter_propagation <- propagation_data %>%
  filter(time >= winter_start, time < winter_end) %>%
  pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) %>%
  mutate(homeid = as.character(homeid)) %>%
  semi_join(winter_main_homes, by = "homeid")

# Háztartásonkénti adatminőség

winter_propagation_stats <- winter_propagation %>%
  group_by(homeid) %>%
  summarise(
    mean_propagation = mean(propagation_pct, na.rm = TRUE),
    share_zero = mean(propagation_pct == 0, na.rm = TRUE),
    .groups = "drop"
  )

# Eredmények
n_distinct(winter_propagation$homeid)
summary(winter_propagation_stats$mean_propagation)
summary(winter_propagation_stats$share_zero)




# Az eredeti háztartásazonosítók megtekintése
head(winter_electricity$homeid, 10)

# A téli mintában szereplő azonosítók megtekintése
head(winter_main_homes$homeid, 10)

# Ellenőrizzük, hány azonosító vált hiányzóvá
sum(is.na(winter_main_homes$homeid))






# A 154 háztartás azonosítóinak visszaállítása
# az eredeti villamosenergia-adatokból

winter_main_homes <- winter_electricity %>%
  distinct(homeid)

# Ellenőrzés
nrow(winter_main_homes)
head(winter_main_homes$homeid)
sum(is.na(winter_main_homes$homeid))




# A propagation adatok átalakítása
winter_propagation <- propagation_data %>%
  filter(time >= winter_start, time < winter_end) %>%
  pivot_longer(
    cols = -time,
    names_to = "homeid",
    values_to = "propagation_pct"
  ) %>%
  mutate(homeid = paste0("home", homeid)) %>%
  semi_join(winter_main_homes, by = "homeid")

# Ellenőrzés
n_distinct(winter_propagation$homeid)
nrow(winter_propagation)






# 71. Háztartásonkénti adatminőségi mutatók

winter_propagation_stats <- winter_propagation %>%
  group_by(homeid) %>%
  summarise(
    mean_propagation = mean(propagation_pct, na.rm = TRUE),
    share_zero = mean(propagation_pct == 0, na.rm = TRUE),
    .groups = "drop"
  )

# Eredmények
summary(winter_propagation_stats$mean_propagation)
summary(winter_propagation_stats$share_zero)



summary(winter_propagation_stats$share_zero)



# 72. Propagation és gázadatok összekapcsolása

gas_quality_check <- winter_main_homes %>%
  left_join(winter_propagation_stats, by = "homeid") %>%
  left_join(winter_gas_coverage, by = "homeid")

# Összefüggések vizsgálata
gas_quality_check %>%
  summarise(
    cor_zero_gas_hours = cor(
      share_zero, n_hours,
      use = "complete.obs"
    ),
    cor_zero_gas_total = cor(
      share_zero, total_gas_kWh,
      use = "complete.obs"
    ),
    homes_without_gas = sum(is.na(n_hours))
  )


# 73. Nagy gázértékek előtti mérési szünetek

gas_intervals %>%
  filter(
    gas_Wh > 100000,
    !is.na(hours_since_previous)
  ) %>%
  summarise(
    n_large_values = n(),
    median_gap = median(hours_since_previous),
    share_gap_over_24h = mean(hours_since_previous > 24),
    share_gap_over_72h = mean(hours_since_previous > 72)
  )


# Ellenőrizzük, megvannak-e a korábbi objektumok
sapply(
  c(
    "hourly_path",
    "winter_main_homes",
    "winter_gas",
    "gas_intervals",
    "winter_propagation",
    "winter_temperature_home_stats"
  ),
  exists
)




# 74. A teljes kibontott adatbázisban keresünk
data_root <- dirname(dirname(hourly_path))

gas_raw_files <- list.files(
  data_root,
  pattern = "_gas\\.csv(\\.gz)?$",
  recursive = TRUE,
  full.names = TRUE
)

# Találatok száma és első 10 fájl
length(gas_raw_files)
head(gas_raw_files, 10)



# Gázfájlok száma mappánként
sort(table(dirname(gas_raw_files)), decreasing = TRUE)




# A propagation mappában található gázfájlok
gas_propagation_files <- gas_raw_files[
  grepl("/propagation/", gas_raw_files)
]

# Első három fájlnév
head(basename(gas_propagation_files), 3)

# Egy fájl első sorai
readr::read_csv(
  gas_propagation_files[1],
  show_col_types = FALSE,
  n_max = 5
)






# 76.A propagation mappában található gázfájlok
gas_propagation_files <- gas_raw_files[
  grepl("/propagation/", gas_raw_files)
]

# Első három fájlnév
head(basename(gas_propagation_files), 3)

# Egy fájl első sorai
readr::read_csv(
  gas_propagation_files[1],
  show_col_types = FALSE,
  n_max = 5
)






# 77. Gázérzékelő propagation adatainak beolvasása

gas_prop_example <- readr::read_csv(
  gas_propagation_files[1],
  col_names = c("datetime", "propagation_pct"),
  show_col_types = FALSE
)

# Első sorok és az értékek összefoglalása
head(gas_prop_example, 5)
summary(gas_prop_example$propagation_pct)

library(tidyverse)


# 78. Téli gázérzékelő-adatminőség háztartásonként

gas_propagation_stats <- purrr::map_dfr(
  gas_propagation_files,
  function(f) {
    home <- stringr::str_extract(basename(f), "^home[0-9]+")
    
    readr::read_csv(
      f,
      col_names = c("datetime", "propagation_pct"),
      show_col_types = FALSE
    ) %>%
      filter(datetime >= winter_start,
             datetime < winter_end) %>%
      summarise(
        homeid = home,
        n_hours = n(),
        mean_propagation = mean(propagation_pct, na.rm = TRUE),
        share_zero = mean(propagation_pct == 0, na.rm = TRUE)
      )
  }
) %>%
  semi_join(winter_main_homes, by = "homeid")

# Háztartások száma és adatminőségi összefoglaló
nrow(gas_propagation_stats)

summary(gas_propagation_stats %>%
          select(n_hours, mean_propagation, share_zero))




# A mai elemzéshez szükséges csomag
library(tidyverse)

# Ellenőrizzük, mely korábbi eredményeink érhetők el
objects_needed <- c(
  "winter_main_homes",
  "winter_electricity_home_stats",
  "winter_average_daily_profile",
  "winter_temperature_home_stats",
  "winter_humidity_home_stats",
  "winter_cluster_features",
  "cluster_B"
)

data.frame(
  object = objects_needed,
  available = sapply(objects_needed, exists)
)



# 80. Átlagos téli napi villamosenergia-profil

electricity_daily_plot <- ggplot(
  winter_average_daily_profile,
  aes(x = hour, y = mean_W)
) +
  geom_line(linewidth = 1, colour = "#246A73") +
  geom_point(size = 1.8, colour = "#246A73") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "A villamosenergia-felhasználás átlagos napi profilja",
    subtitle = "154 háztartás, 2017. december – 2018. február",
    x = "A nap órája",
    y = "Átlagos villamos teljesítmény (W)"
  ) +
  theme_minimal(base_size = 12)

electricity_daily_plot




# Megnézzük az ábrához szükséges adatok oszlopneveit
names(winter_average_daily_profile)

# És az első néhány sort
head(winter_average_daily_profile)





# 80. A téli villamosenergia-felhasználás napi profilja

electricity_daily_plot <- ggplot(
  winter_average_daily_profile,
  aes(x = hour)
) +
  geom_line(
    aes(y = average_W, colour = "Átlag"),
    linewidth = 1
  ) +
  geom_line(
    aes(y = median_W, colour = "Medián"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  scale_colour_manual(
    values = c("Átlag" = "#246A73",
               "Medián" = "#D17A22")
  ) +
  labs(
    title = "A villamosenergia-felhasználás napi mintázata",
    subtitle = "154 háztartás, 2017. december – 2018. február",
    x = "A nap órája",
    y = "Villamos teljesítmény (W)",
    colour = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom"
  )

electricity_daily_plot




# 81. Az első eredményábra mentése

ggsave(
  filename = "01_villamosenergia_napi_profil.png",
  plot = electricity_daily_plot,
  width = 10,
  height = 5.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "01_villamosenergia_napi_profil.pdf",
  plot = electricity_daily_plot,
  width = 10,
  height = 5.5,
  bg = "white"
)

# Ellenőrizzük, hová mentette az R
getwd()


# 82. Háztartási átlaghőmérsékletek eloszlása

temperature_distribution_plot <- ggplot(
  winter_temperature_home_stats,
  aes(x = mean_temp_C)
) +
  geom_histogram(
    binwidth = 0.5,
    fill = "#246A73",
    colour = "white"
  ) +
  geom_vline(
    xintercept = 18,
    linetype = "dashed",
    colour = "#C65D3B",
    linewidth = 0.9
  ) +
  scale_x_continuous(breaks = seq(10, 28, 2)) +
  labs(
    title = "A háztartások átlagos téli lakáshőmérséklete",
    subtitle = "154 háztartás, 2017. december – 2018. február",
    x = "Átlagos nappali-hőmérséklet (°C)",
    y = "Háztartások száma",
    caption = "A szaggatott vonal a 18 °C-os referenciaértéket jelöli."
  ) +
  theme_minimal(base_size = 12)

temperature_distribution_plot



# 83. Háztartások megoszlása átlagos téli hőmérséklet szerint

winter_temperature_home_stats %>%
  summarise(
    n_homes = n(),
    below_18 = sum(mean_temp_C < 18),
    share_below_18_pct = round(mean(mean_temp_C < 18) * 100, 1),
    median_temperature = round(median(mean_temp_C), 1),
    min_temperature = round(min(mean_temp_C), 1),
    max_temperature = round(max(mean_temp_C), 1)
  )


# A hőmérsékleti eloszlás mentése
ggsave(
  "02_teli_lakashomerseklet_eloszlas.png",
  plot = temperature_distribution_plot,
  width = 10,
  height = 5.5,
  dpi = 300,
  bg = "white"
)



# 85. Háztartási mutatók egyesítése

winter_household_summary <- winter_main_homes %>%
  left_join(
    winter_electricity_home_stats %>%
      select(homeid, mean_W, cv_W),
    by = "homeid"
  ) %>%
  left_join(
    winter_temperature_home_stats %>%
      select(homeid, mean_temp_C, share_below_18),
    by = "homeid"
  ) %>%
  left_join(
    winter_humidity_home_stats %>%
      select(homeid, mean_humidity_pct),
    by = "homeid"
  )

# Ellenőrzés
dim(winter_household_summary)
summary(winter_household_summary)


# A háztartási mutatók leíró statisztikái
winter_descriptive_table <- winter_household_summary %>%
  select(-homeid) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    n = sum(!is.na(value)),
    mean = round(mean(value, na.rm = TRUE), 2),
    sd = round(sd(value, na.rm = TRUE), 2),
    median = round(median(value, na.rm = TRUE), 2),
    min = round(min(value, na.rm = TRUE), 2),
    max = round(max(value, na.rm = TRUE), 2),
    .groups = "drop"
  )

winter_descriptive_table


# 87. Háztartási mutatók közötti Pearson-korrelációk

winter_correlations <- winter_household_summary %>%
  select(
    mean_W,
    cv_W,
    mean_temp_C,
    mean_humidity_pct,
    share_below_18
  ) %>%
  cor(use = "pairwise.complete.obs") %>%
  round(3)

winter_correlations





# 89. A klaszterezéshez szükséges változók összeállítása

winter_multidomain_features <- winter_cluster_data %>%
  left_join(
    winter_household_summary %>%
      select(
        homeid,
        mean_W,
        mean_temp_C,
        mean_humidity_pct
      ),
    by = "homeid"
  )

# Ellenőrizzük a méretet és a hiányzó értékeket
dim(winter_multidomain_features)

colSums(is.na(winter_multidomain_features))




# 90. Többdimenziós klaszterezési mátrix előállítása

# Napi profil: 24 standardizált változó, együtt egy blokk
profile_matrix <- winter_multidomain_features %>%
  select(starts_with("hour_")) %>%
  scale()

# A további három jellemző külön-külön egy blokk
electricity_level <- scale(
  log(winter_multidomain_features$mean_W)
)

temperature_level <- scale(
  winter_multidomain_features$mean_temp_C
)

humidity_level <- scale(
  winter_multidomain_features$mean_humidity_pct
)

# A négy blokk egyenlő súlyt kap
cluster_multidomain <- cbind(
  profile_matrix / sqrt(24),
  electricity_level,
  temperature_level,
  humidity_level
)

# Ellenőrzés
dim(cluster_multidomain)
anyNA(cluster_multidomain)



# 91. Klaszterszámok összehasonlítása (k = 2–8)

set.seed(123)

multidomain_silhouette <- purrr::map_dfr(2:8, function(k) {
  
  model <- kmeans(
    cluster_multidomain,
    centers = k,
    nstart = 50
  )
  
  sil <- cluster::silhouette(
    model$cluster,
    dist(cluster_multidomain)
  )
  
  tibble(
    k = k,
    silhouette = mean(sil[, "sil_width"]),
    min_cluster_size = min(table(model$cluster)),
    max_cluster_size = max(table(model$cluster))
  )
})

multidomain_silhouette



# 92. A kétklaszteres C modell illesztése

set.seed(123)

cluster_C2 <- kmeans(
  cluster_multidomain,
  centers = 2,
  nstart = 50
)

# A klaszterek jellemzése
cluster_C2_summary <- winter_household_summary %>%
  mutate(
    cluster = factor(cluster_C2$cluster)
  ) %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    mean_temp_C = round(mean(mean_temp_C), 1),
    mean_humidity_pct = round(mean(mean_humidity_pct), 1),
    share_below_18_pct = round(mean(share_below_18) * 100, 1),
    .groups = "drop"
  )

cluster_C2_summary





# 93. Három- és négyklaszteres modellek

set.seed(123)

cluster_C3 <- kmeans(cluster_multidomain, centers = 3, nstart = 50)
cluster_C4 <- kmeans(cluster_multidomain, centers = 4, nstart = 50)

# Háztartásazonosító szerinti összekapcsolás
cluster_comparison <- winter_multidomain_features %>%
  select(homeid) %>%
  mutate(
    cluster_3 = factor(cluster_C3$cluster),
    cluster_4 = factor(cluster_C4$cluster)
  ) %>%
  left_join(winter_household_summary, by = "homeid")

# A 3 klaszteres modell jellemzői
cluster_comparison %>%
  group_by(cluster_3) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    mean_temp_C = round(mean(mean_temp_C), 1),
    humidity = round(mean(mean_humidity_pct), 1),
    below_18_pct = round(mean(share_below_18) * 100, 1),
    .groups = "drop"
  )

# A 4 klaszteres modell jellemzői
cluster_comparison %>%
  group_by(cluster_4) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    mean_temp_C = round(mean(mean_temp_C), 1),
    humidity = round(mean(mean_humidity_pct), 1),
    below_18_pct = round(mean(share_below_18) * 100, 1),
    .groups = "drop"
  )





# 94. A klaszterek átlagos óránkénti villamosenergia-profilja

cluster_C4_profiles <- winter_hourly_profiles %>%
  left_join(
    cluster_comparison %>%
      select(homeid, cluster_4),
    by = "homeid"
  ) %>%
  group_by(cluster_4, hour) %>%
  summarise(
    mean_W = mean(mean_W, na.rm = TRUE),
    .groups = "drop"
  )

# A négy klaszter profiljának ábrázolása
ggplot(
  cluster_C4_profiles,
  aes(x = hour, y = mean_W, color = cluster_4)
) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "A négy háztartásklaszter napi villamosenergia-profilja",
    subtitle = "2017. december – 2018. február",
    x = "Óra",
    y = "Átlagos villamos teljesítmény (W)",
    color = "Klaszter"
  ) +
  theme_minimal(base_size = 13)





# 95. Klaszterenként normalizált napi profilok

cluster_C4_normalized_profiles <- cluster_C4_profiles %>%
  group_by(cluster_4) %>%
  mutate(
    normalized_W = mean_W / mean(mean_W)
  ) %>%
  ungroup()

ggplot(
  cluster_C4_normalized_profiles,
  aes(x = hour, y = normalized_W, color = cluster_4)
) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "A négy klaszter normalizált napi fogyasztási profilja",
    subtitle = "2017. december – 2018. február",
    x = "Óra",
    y = "A klaszter napi átlagához viszonyított fogyasztás",
    color = "Klaszter"
  ) +
  theme_minimal(base_size = 13)


# 96. Megkeressük a háttéradatokat tartalmazó objektumokat

ls(pattern = "home|house|survey|metadata|socio|occup|income",
   ignore.case = TRUE)





# Háztartási és társadalmi-gazdasági adatokat tartalmazó objektumok keresése

grep(
  "home|house|survey|metadata|socio|occup|income",
  ls(),
  value = TRUE,
  ignore.case = TRUE
)


# Az összes jelenleg betöltött objektum neve
ls()





# 98. Az IDEAL adatbázis főmappájának tartalma

data_root

list.files(data_root)



# Az auxiliarydata mappa közvetlen tartalma

list.files(file.path(data_root, "auxiliarydata"))




# A kibontott adatcsomag szülőmappájának tartalma

list.files(dirname(data_root))



# A kibontott metaadatok és kérdőíves adatok fájljai

metadata_path <- file.path(
  dirname(data_root),
  "metadata_and_surveys_extracted"
)

list.files(metadata_path, recursive = TRUE)



# 102. Háztartási metaadatok betöltése

home_metadata <- readr::read_csv(
  file.path(metadata_path, "metadata", "home.csv"),
  show_col_types = FALSE
)

# Az adatállomány mérete és változónevei
dim(home_metadata)
names(home_metadata)




# 103. A négyklaszteres modell összekapcsolása a metaadatokkal

cluster_C4_metadata <- cluster_comparison %>%
  select(homeid, cluster_4) %>%
  left_join(home_metadata, by = "homeid")

# Ellenőrzés: hány háztartásunk van?
dim(cluster_C4_metadata)

# Hány háztartáshoz nem találunk metaadatot?
sum(is.na(cluster_C4_metadata$install_type))

# A legfontosabb háttérváltozók hiányzó értékei
cluster_C4_metadata %>%
  summarise(
    across(
      c(residents, income_band, equivalised_income,
        hometype, build_era, occupancy),
      ~ sum(is.na(.))
    )
  )






# A klaszterbesorolások és a háztartási metaadatok összekapcsolása

cluster_C4_metadata <- cluster_comparison %>%
  select(homeid, cluster_4) %>%
  left_join(home_metadata, by = "homeid")

# Az eredmény ellenőrzése
dim(cluster_C4_metadata)



# A numerikus azonosítókat "home100" formátumra alakítjuk

home_metadata <- home_metadata %>%
  mutate(homeid = paste0("home", homeid))

# Összekapcsoljuk a klasztereket a háttéradatokkal

cluster_C4_metadata <- cluster_comparison %>%
  select(homeid, cluster_4) %>%
  left_join(home_metadata, by = "homeid")

# Ellenőrizzük az eredményt
dim(cluster_C4_metadata)

# Megnézzük, hány háztartáshoz nem találtunk metaadatot
sum(is.na(cluster_C4_metadata$install_type))




# 104. A legfontosabb háttérváltozók hiányzó értékei

cluster_C4_metadata %>%
  summarise(
    across(
      c(
        residents,
        income_band,
        equivalised_income,
        hometype,
        build_era,
        occupancy,
        urban_rural_class
      ),
      ~ sum(is.na(.))
    )
  )



# 105. A háttérváltozók típusainak és kódolásának ellenőrzése

cluster_C4_metadata %>%
  select(
    residents, income_band, equivalised_income,
    hometype, build_era, occupancy, urban_rural_class
  ) %>%
  glimpse()



# 106. Ekvivalizált jövedelmi kategóriák megoszlása klaszterenként

cluster_C4_metadata %>%
  count(cluster_4, equivalised_income) %>%
  group_by(cluster_4) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1)
  ) %>%
  ungroup()




# 107. Jövedelmi helyzet és klasztertagság kapcsolata

income_table <- cluster_C4_metadata %>%
  filter(equivalised_income != "missing") %>%
  count(cluster_4, equivalised_income) %>%
  tidyr::pivot_wider(
    names_from = equivalised_income,
    values_from = n,
    values_fill = 0
  )

# Kereszttábla
income_matrix <- as.matrix(
  income_table %>% select(-cluster_4)
)

rownames(income_matrix) <- income_table$cluster_4

income_matrix

# Fisher-féle egzakt próba
fisher.test(income_matrix)





# 108. Lakástípusok megoszlása klaszterenként

cluster_C4_metadata %>%
  count(cluster_4, hometype) %>%
  group_by(cluster_4) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1)
  ) %>%
  ungroup()



# 108. Lakástípusok megoszlása klaszterenként

cluster_C4_metadata %>%
  count(cluster_4, hometype) %>%
  group_by(cluster_4) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1)
  ) %>%
  ungroup()



# 109. Lakástípus és klasztertagság kapcsolata

# Kereszttábla létrehozása
hometype_table <- table(
  cluster_C4_metadata$cluster_4,
  cluster_C4_metadata$hometype
)

# Khi-négyzet próba
hometype_test <- chisq.test(hometype_table)

# Eredmény és elvárt gyakoriságok
hometype_test
hometype_test$expected


# 110. Kapcsolat erőssége: Cramér-féle V

n <- sum(hometype_table)

cramers_v <- sqrt(
  as.numeric(hometype_test$statistic) /
    (n * (min(dim(hometype_table)) - 1))
)

round(cramers_v, 3)




# 111. Építési korszakok gyakorisága

cluster_C4_metadata %>%
  count(build_era, sort = TRUE)






# 112. Épületkori kategóriák kialakítása

cluster_C4_metadata <- cluster_C4_metadata %>%
  mutate(
    build_era_group = case_when(
      build_era %in% c(
        "Before 1850", "1850-1899", "1900-1918",
        "1919-1930", "1931-1944"
      ) ~ "1945 előtt",
      
      build_era %in% c(
        "1945-1964", "1965-1980"
      ) ~ "1945–1980",
      
      TRUE ~ "1981-től"
    )
  )

# Épületkor megoszlása klaszterenként
cluster_C4_metadata %>%
  count(cluster_4, build_era_group) %>%
  group_by(cluster_4) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  ungroup()



# 113. Épületkor és klasztertagság kapcsolata

build_table <- table(
  cluster_C4_metadata$cluster_4,
  cluster_C4_metadata$build_era_group
)

# Fisher-próba Monte Carlo-becsléssel
set.seed(123)

fisher.test(
  build_table,
  simulate.p.value = TRUE,
  B = 100000
)


# 114. Háztartásméret összehasonlítása klaszterenként

cluster_C4_metadata %>%
  group_by(cluster_4) %>%
  summarise(
    n = n(),
    mean_residents = round(mean(residents), 2),
    median_residents = median(residents),
    min_residents = min(residents),
    max_residents = max(residents),
    .groups = "drop"
  )



# 115. A residents változó értékeinek gyakorisága

cluster_C4_metadata %>%
  count(residents, sort = FALSE)


# 116. Nulla lakószámú háztartások ellenőrzése

cluster_C4_metadata %>%
  filter(residents == 0) %>%
  select(
    homeid,
    cluster_4,
    residents,
    occupancy,
    hometype,
    equivalised_income,
    build_era
  )



# 117. Háztartásméret tisztítása és statisztikai vizsgálata

cluster_C4_metadata <- cluster_C4_metadata %>%
  mutate(
    residents_clean = na_if(residents, 0)
  )

# Kruskal–Wallis-próba
kruskal.test(
  residents_clean ~ cluster_4,
  data = cluster_C4_metadata
)




# 118. Háztartásméret páronkénti összehasonlítása

pairwise.wilcox.test(
  x = cluster_C4_metadata$residents_clean,
  g = cluster_C4_metadata$cluster_4,
  p.adjust.method = "holm",
  exact = FALSE
)



# 119. Fűtési módra vonatkozó kérdések keresése

survey_questions <- readr::read_csv(
  file.path(
    metadata_path,
    "surveys",
    "survey_question_wordings.csv"
  ),
  show_col_types = FALSE
)

# Először megnézzük az oszlopneveket
names(survey_questions)



# 120. Fűtéssel és energiahordozókkal kapcsolatos kérdések

survey_questions %>%
  filter(
    if_any(
      contains("wording"),
      ~ str_detect(
        str_to_lower(.x),
        "heat|heating|gas|electric|boiler|radiator|fuel"
      )
    )
  ) %>%
  select(
    questionid,
    starts_with("question_wording")
  ) %>%
  print(n = 100, width = Inf)



# 121. A kérdőíves válaszadatok betöltése

survey_responses <- readr::read_csv(
  file.path(
    metadata_path,
    "surveys",
    "survey_responses.csv"
  ),
  show_col_types = FALSE
)

# Oszlopnevek és adatbázisméret
names(survey_responses)
dim(survey_responses)






# 122. Fűtési változók értékeinek ellenőrzése

survey_responses %>%
  select(
    boiler_mid,
    elec_heater_mid,
    central_heating_thermostat_mid
  ) %>%
  summarise(
    across(
      everything(),
      ~ paste(unique(.x), collapse = " | ")
    )
  ) %>%
  print(width = Inf)



# 123. Fűtésre és energiahordozóra utaló oszlopnevek

names(home_metadata)[
  str_detect(
    names(home_metadata),
    regex("heat|gas|fuel|boiler|electric|energy", ignore_case = TRUE)
  )
]


# 124. A metaadatmappában található CSV-fájlok

list.files(
  path = metadata_path,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = FALSE
)



# 125. A háztartási berendezések adatainak betöltése

appliance_metadata <- readr::read_csv(
  file.path(metadata_path, "metadata", "appliance.csv"),
  show_col_types = FALSE
)

# Adatbázisméret és oszlopnevek
dim(appliance_metadata)
names(appliance_metadata)


# 126. A berendezésadatok szerkezetének megismerése

names(appliance_metadata)

head(appliance_metadata, 10)


# 127. Berendezéskategóriák és típusok áttekintése

appliance_metadata %>%
  count(
    applianceclass,
    appliancetype,
    powertype,
    sort = TRUE
  ) %>%
  print(n = Inf)



# 128. Fűtőberendezések a klaszterezett háztartásokban

appliance_metadata %>%
  filter(applianceclass == "heating") %>%
  mutate(homeid = paste0("home", homeid)) %>%
  semi_join(
    cluster_C4_metadata,
    by = "homeid"
  ) %>%
  group_by(appliancetype, powertype) %>%
  summarise(
    households = n_distinct(homeid),
    .groups = "drop"
  )



# 129. Fűtőberendezések előfordulása klaszterenként

heating_by_home <- appliance_metadata %>%
  filter(applianceclass == "heating") %>%
  mutate(homeid = paste0("home", homeid)) %>%
  distinct(homeid, appliancetype) %>%
  mutate(present = 1L) %>%
  tidyr::pivot_wider(
    names_from = appliancetype,
    values_from = present,
    values_fill = 0
  )

cluster_C4_metadata %>%
  select(homeid, cluster_4) %>%
  left_join(heating_by_home, by = "homeid") %>%
  mutate(
    across(
      c(electricheater, gasfire, woodburningstove),
      ~ tidyr::replace_na(.x, 0L)
    )
  ) %>%
  group_by(cluster_4) %>%
  summarise(
    n = n(),
    electric_pct = round(mean(electricheater) * 100, 1),
    gas_pct = round(mean(gasfire) * 100, 1),
    wood_pct = round(mean(woodburningstove) * 100, 1),
    .groups = "drop"
  )


# Hány háztartásban szerepel legalább egy fűtőberendezés?

heating_homes <- appliance_metadata %>%
  filter(applianceclass == "heating") %>%
  mutate(homeid = paste0("home", homeid)) %>%
  semi_join(cluster_C4_metadata, by = "homeid") %>%
  distinct(homeid)

cat("Legalább egy rögzített fűtőberendezés:",
    nrow(heating_homes), "\n")

cat("Nincs rögzített fűtőberendezés:",
    nrow(cluster_C4_metadata) - nrow(heating_homes), "\n")


# 131. A mérőóra-adatok szerkezetének ellenőrzése

meterreading_metadata <- readr::read_csv(
  file.path(metadata_path, "metadata", "meterreading.csv"),
  show_col_types = FALSE
)

dim(meterreading_metadata)
names(meterreading_metadata)
head(meterreading_metadata, 5)



# 132. Mérőóra-adatok lefedettsége a 154 háztartásban

meterreading_metadata %>%
  mutate(homeid = paste0("home", homeid)) %>%
  semi_join(cluster_C4_metadata, by = "homeid") %>%
  group_by(energytype) %>%
  summarise(
    households = n_distinct(homeid),
    readings = n(),
    .groups = "drop"
  )



# 133. Gázóra-leolvasás megléte klaszterenként

gas_homes <- meterreading_metadata %>%
  filter(energytype == "gas") %>%
  mutate(homeid = paste0("home", homeid)) %>%
  distinct(homeid) %>%
  mutate(has_gas_reading = 1L)

cluster_C4_metadata %>%
  select(homeid, cluster_4) %>%
  left_join(gas_homes, by = "homeid") %>%
  mutate(
    has_gas_reading = replace_na(has_gas_reading, 0L)
  ) %>%
  group_by(cluster_4) %>%
  summarise(
    n = n(),
    gas_reading_n = sum(has_gas_reading),
    gas_reading_pct = round(mean(has_gas_reading) * 100, 1),
    .groups = "drop"
  )



# 134. Tisztított háztartásméret klaszterenként

cluster_C4_metadata %>%
  group_by(cluster_4) %>%
  summarise(
    n_valid = sum(!is.na(residents_clean)),
    mean_residents = round(mean(residents_clean, na.rm = TRUE), 2),
    median_residents = median(residents_clean, na.rm = TRUE),
    .groups = "drop"
  )




# 135. Háztartásméret és villamosenergia-fogyasztás kapcsolata

consumption_residents <- cluster_C4_metadata %>%
  select(homeid, residents_clean) %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_W),
    by = "homeid"
  )

cor.test(
  consumption_residents$residents_clean,
  consumption_residents$mean_W,
  method = "spearman",
  exact = FALSE,
  use = "complete.obs"
)


# 136. Villamosenergia-felhasználás és háztartásméret
# Lineáris regresszió klaszterenkénti kontrollal

model_136 <- lm(
  mean_W ~ residents_clean + cluster_4,
  data = cluster_C4_metadata %>%
    left_join(
      winter_household_summary %>%
        select(homeid, mean_W),
      by = "homeid"
    )
)

summary(model_136)




# 137. Többváltozós lineáris regresszió
# Magyarázó változók: háztartásméret, lakástípus, építési korszak

model_137 <- lm(
  mean_W ~ residents_clean + hometype + build_era_group,
  data = cluster_C4_metadata %>%
    left_join(
      winter_household_summary %>%
        select(homeid, mean_W),
      by = "homeid"
    )
)

# A regresszió eredménye
summary(model_137)






# 138. A regressziós modell diagnosztikája
# Reziduumok ábrázolása a becsült értékek függvényében

plot(
  fitted(model_137),
  resid(model_137),
  xlab = "Becsült átlagos villamos teljesítmény (W)",
  ylab = "Reziduum (W)",
  main = "Regressziós modell diagnosztikája",
  pch = 19,
  col = "steelblue"
)

# Nulla referencia-vonal
abline(h = 0, col = "red", lty = 2)






# 139. Breusch–Pagan-teszt
# A regressziós hibák varianciájának vizsgálata

# Szükséges csomag telepítése, ha még nincs telepítve
if (!requireNamespace("lmtest", quietly = TRUE)) {
  install.packages("lmtest")
}

# Heteroszkedaszticitás tesztelése
lmtest::bptest(model_137)



# 140. Befolyásos megfigyelések ellenőrzése
# Cook-távolság számítása

cook <- cooks.distance(model_137)

# A 10 legnagyobb Cook-távolság
sort(cook, decreasing = TRUE)[1:10]

# Gyakran használt tájékozódási küszöb
4 / length(cook)

# Küszöb feletti megfigyelések száma
sum(cook > 4 / length(cook))




# 141. Érzékenységvizsgálat
# A 4 leginkább befolyásos megfigyelés ideiglenes kihagyása

threshold <- 4 / length(cook)

model_141 <- lm(
  formula(model_137),
  data = model.frame(model_137)[cook <= threshold, ]
)

# Az új modell eredménye
summary(model_141)



# 142. Logaritmikus regressziós modell
# Függő változó: a téli átlagos villamos teljesítmény logaritmusa
# Magyarázó változók: háztartásméret, lakástípus, építési korszak

model_142 <- lm(
  log(mean_W) ~ residents_clean + hometype + build_era_group,
  data = cluster_C4_metadata %>%
    left_join(
      winter_household_summary %>%
        select(homeid, mean_W),
      by = "homeid"
    )
)

# A modell eredménye
summary(model_142)



# 143. Logaritmikus modell reziduumainak ellenőrzése

plot(
  fitted(model_142),
  resid(model_142),
  xlab = "Becsült logaritmikus fogyasztás",
  ylab = "Reziduum",
  main = "Logaritmikus modell diagnosztikája",
  pch = 19,
  col = "steelblue"
)

abline(h = 0, col = "red", lty = 2)




# 144. Heteroszkedaszticitás ellenőrzése
# a logaritmikus regressziós modellben

lmtest::bptest(model_142)



# 145. A 18 °C alatti idő aránya jövedelmi kategóriánként

cluster_C4_metadata %>%
  left_join(
    winter_household_summary %>%
      select(homeid, share_below_18),
    by = "homeid"
  ) %>%
  filter(equivalised_income != "missing") %>%
  group_by(equivalised_income) %>%
  summarise(
    n = n(),
    mean_below_18 = round(mean(share_below_18) * 100, 1),
    median_below_18 = round(median(share_below_18) * 100, 1),
    .groups = "drop"
  )





# 146. Jövedelmi csoportok összehasonlítása
# Wilcoxon-rangösszegpróba

income_temp_data <- cluster_C4_metadata %>%
  left_join(
    winter_household_summary %>%
      select(homeid, share_below_18),
    by = "homeid"
  ) %>%
  filter(equivalised_income != "missing")

wilcox.test(
  share_below_18 ~ equivalised_income,
  data = income_temp_data,
  exact = FALSE
)



# 147. A 18 °C alatti idő aránya lakástípusonként

cluster_C4_metadata %>%
  left_join(
    winter_household_summary %>%
      select(homeid, share_below_18),
    by = "homeid"
  ) %>%
  group_by(hometype) %>%
  summarise(
    n = n(),
    mean_below_18 = round(mean(share_below_18) * 100, 1),
    median_below_18 = round(median(share_below_18) * 100, 1),
    .groups = "drop"
  )

# 148. Lakástípus és 18 °C alatti idő
# Wilcoxon-rangösszegpróba

hometype_temp_data <- cluster_C4_metadata %>%
  left_join(
    winter_household_summary %>%
      select(homeid, share_below_18),
    by = "homeid"
  )

wilcox.test(
  share_below_18 ~ hometype,
  data = hometype_temp_data,
  exact = FALSE
)


# 149. Fractional logit modell
# Függő változó: a 18 °C alatti idő aránya

model_149 <- glm(
  share_below_18 ~ equivalised_income +
    hometype + build_era_group + residents_clean,
  family = quasibinomial(link = "logit"),
  data = cluster_C4_metadata %>%
    left_join(
      winter_household_summary %>%
        select(homeid, share_below_18),
      by = "homeid"
    ) %>%
    filter(equivalised_income != "missing")
)

summary(model_149)

# 150. Az energiaszegénységhez kapcsolódó
# kérdőíves válaszok és hiányzó értékek

survey_responses %>%
  select(
    affordable_energy_4b_end,
    finances_energy_1d_end,
    comfortable_temp_1e_end
  ) %>%
  lapply(function(x) table(x, useNA = "ifany"))



# 151. A három kérdés pontos megfogalmazása

survey_question_wordings %>%
  filter(
    grepl(
      "affordable_energy_4b|finances_energy_1d|comfortable_temp_1e",
      questionid
    )
  ) %>%
  select(
    questionid,
    question_wording_initial,
    question_wording_mid,
    question_wording_end
  ) %>%
  print(width = Inf)


# 151. Kérdőív kérdésszövegeinek betöltése

survey_question_wordings <- read.csv(
  file.path(
    metadata_path,
    "surveys",
    "survey_question_wordings.csv"
  )
)

# A három kérdés megkeresése
survey_question_wordings %>%
  filter(
    grepl(
      "affordable_energy_4b|finances_energy_1d|comfortable_temp_1e",
      questionid
    )
  ) %>%
  select(
    questionid,
    question_wording_initial,
    question_wording_mid,
    question_wording_end
  ) %>%
  print(width = Inf)




# 151. A három kérdés pontos szövegének megjelenítése

survey_question_wordings %>%
  filter(
    grepl(
      "affordable_energy_4b|finances_energy_1d|comfortable_temp_1e",
      questionid
    )
  ) %>%
  select(
    questionid,
    question_wording_initial,
    question_wording_mid,
    question_wording_end
  ) %>%
  as.data.frame() %>%
  print(row.names = FALSE)



# 152. Kérdőíves lefedettség a 154 háztartásban

survey_responses %>%
  mutate(homeid = paste0("home", homeid)) %>%
  filter(homeid %in% cluster_C4_metadata$homeid) %>%
  summarise(
    respondents = n(),
    households = n_distinct(homeid),
    households_with_affordability =
      n_distinct(homeid[!is.na(affordable_energy_4b_end)]),
    households_with_comfort =
      n_distinct(homeid[!is.na(comfortable_temp_1e_end)]),
    households_with_both =
      n_distinct(homeid[
        !is.na(affordable_energy_4b_end) &
          !is.na(comfortable_temp_1e_end)
      ])
  )


# 153. Érvényes kérdőíves válaszadók száma
# háztartásonként

survey_responses %>%
  mutate(homeid = paste0("home", homeid)) %>%
  filter(
    homeid %in% cluster_C4_metadata$homeid,
    !is.na(affordable_energy_4b_end),
    !is.na(comfortable_temp_1e_end)
  ) %>%
  count(homeid, name = "n_respondents") %>%
  count(n_respondents, name = "n_households")


# 154. A több válaszadóval rendelkező háztartások
# kérdőíves válaszainak összehasonlítása

survey_responses %>%
  mutate(homeid = paste0("home", homeid)) %>%
  filter(
    homeid %in% cluster_C4_metadata$homeid,
    !is.na(affordable_energy_4b_end),
    !is.na(comfortable_temp_1e_end)
  ) %>%
  group_by(homeid) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  select(
    homeid,
    personid,
    affordable_energy_4b_end,
    comfortable_temp_1e_end
  ) %>%
  arrange(homeid, personid) %>%
  print(n = Inf)


# 155. A kérdőíves válaszok háztartásszintű átlagolása
# A skálák első karaktere az 1–7 közötti válaszérték

survey_household <- survey_responses %>%
  mutate(
    homeid = paste0("home", homeid),
    affordability = as.numeric(
      substr(affordable_energy_4b_end, 1, 1)
    ),
    comfort = as.numeric(
      substr(comfortable_temp_1e_end, 1, 1)
    )
  ) %>%
  filter(homeid %in% cluster_C4_metadata$homeid) %>%
  group_by(homeid) %>%
  summarise(
    affordability = if (all(is.na(affordability))) NA_real_
    else mean(affordability, na.rm = TRUE),
    comfort = if (all(is.na(comfort))) NA_real_
    else mean(comfort, na.rm = TRUE),
    .groups = "drop"
  )

# Lefedettség és a két mutató eloszlása
summary(survey_household)





# 156. Szubjektív energianehézségek gyakorisága
# 1–3: kedvezőtlen, 4: semleges, 5–7: kedvező

survey_household %>%
  filter(!is.na(affordability), !is.na(comfort)) %>%
  summarise(
    n = n(),
    affordability_difficulty = sum(affordability < 4),
    comfort_difficulty = sum(comfort < 4),
    both_difficulties = sum(
      affordability < 4 & comfort < 4
    ),
    either_difficulty = sum(
      affordability < 4 | comfort < 4
    )
  )


# 157. Szubjektív nehézségek és objektív hőmérséklet

survey_temperature <- survey_household %>%
  filter(!is.na(affordability), !is.na(comfort)) %>%
  mutate(
    difficulty = if_else(
      affordability < 4 | comfort < 4,
      "Nehézséget jelez",
      "Nem jelez nehézséget"
    )
  ) %>%
  left_join(
    winter_household_summary %>%
      select(homeid, share_below_18, mean_temp_C),
    by = "homeid"
  )

survey_temperature %>%
  group_by(difficulty) %>%
  summarise(
    n = n(),
    mean_temp = round(mean(mean_temp_C), 2),
    mean_below_18 = round(mean(share_below_18) * 100, 1),
    median_below_18 = round(median(share_below_18) * 100, 1),
    .groups = "drop"
  )



# 158. Szubjektív energianehézség és
# a 18 °C alatti idő arányának összehasonlítása

wilcox.test(
  share_below_18 ~ difficulty,
  data = survey_temperature,
  exact = FALSE
)


# 159. Szubjektív energianehézség és
# téli villamosenergia-felhasználás

survey_consumption <- survey_temperature %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_W),
    by = "homeid"
  )

survey_consumption %>%
  group_by(difficulty) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    median_W = round(median(mean_W), 1),
    sd_W = round(sd(mean_W), 1),
    .groups = "drop"
  )




# 160. A fogyasztási adatkeret szerkezetének ellenőrzése

dplyr::glimpse(survey_consumption)

# Egyedi háztartások és hiányzó fogyasztási adatok
survey_consumption %>%
  dplyr::summarise(
    rows = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    missing_W = sum(is.na(mean_W))
  )




# 161. Téli villamosenergia-fogyasztás csoportonként

survey_consumption %>%
  dplyr::group_by(difficulty) %>%
  dplyr::summarise(
    n = dplyr::n(),
    avg_consumption = round(base::mean(mean_W), 1),
    med_consumption = round(stats::median(mean_W), 1),
    sd_consumption = round(stats::sd(mean_W), 1),
    .groups = "drop"
  )

# 162. A villamosenergia-fogyasztás összehasonlítása
# a két kérdőíves csoport között

wilcox.test(
  mean_W ~ difficulty,
  data = survey_consumption,
  exact = FALSE
)



# 163. Háztartásméret a kérdőíves csoportokban

survey_consumption %>%
  left_join(
    cluster_C4_metadata %>%
      select(homeid, residents_clean),
    by = "homeid"
  ) %>%
  group_by(difficulty) %>%
  summarise(
    n = n(),
    valid_n = sum(!is.na(residents_clean)),
    avg_residents = round(mean(residents_clean, na.rm = TRUE), 2),
    median_residents = median(residents_clean, na.rm = TRUE),
    .groups = "drop"
  )




# 164. Kérdőíves nehézség és villamosenergia-fogyasztás
# kontrollváltozók mellett

model_164_data <- survey_consumption %>%
  left_join(
    cluster_C4_metadata %>%
      select(homeid, residents_clean, hometype, build_era_group),
    by = "homeid"
  )

model_164 <- lm(
  log(mean_W) ~ difficulty + residents_clean +
    hometype + build_era_group,
  data = model_164_data
)

summary(model_164)





# 165. A kérdőíves alminta szelekciójának ellenőrzése

winter_household_summary %>%
  left_join(
    survey_household %>%
      mutate(
        has_survey = !is.na(affordability) & !is.na(comfort)
      ) %>%
      select(homeid, has_survey),
    by = "homeid"
  ) %>%
  group_by(has_survey) %>%
  summarise(
    n = n(),
    avg_W = round(mean(mean_W), 1),
    avg_temp = round(mean(mean_temp_C), 2),
    avg_below_18 = round(mean(share_below_18) * 100, 1),
    .groups = "drop"
  )




# 166. Kérdőíves és nem kérdőíves háztartások
# összehasonlítása Wilcoxon-próbával

selection_data <- winter_household_summary %>%
  left_join(
    survey_household %>%
      mutate(has_survey = !is.na(affordability) & !is.na(comfort)) %>%
      select(homeid, has_survey),
    by = "homeid"
  )

sapply(
  c("mean_W", "mean_temp_C", "share_below_18"),
  function(v) {
    wilcox.test(
      reformulate("has_survey", response = v),
      data = selection_data,
      exact = FALSE
    )$p.value
  }
)



# 167. A négyklaszteres megoldás stabilitása
# 100 különböző véletlen inicializálással

set.seed(123)

stability_167 <- replicate(100, {
  kmeans(
    cluster_multidomain,
    centers = 4,
    nstart = 1
  )$tot.withinss
})

summary(stability_167)

# Mekkora az eltérés a legjobb és a legrosszabb megoldás között?
range(stability_167)



# 168. Klasztertagságok egyezése 100 futtatásban
# A legjobb, 50 kezdőpontos megoldáshoz viszonyítva

library(mclust)

set.seed(123)

reference_168 <- kmeans(
  cluster_multidomain,
  centers = 4,
  nstart = 50
)$cluster

ari_168 <- replicate(100, {
  test_cluster <- kmeans(
    cluster_multidomain,
    centers = 4,
    nstart = 1
  )$cluster
  
  adjustedRandIndex(reference_168, test_cluster)
})

summary(ari_168)






# 169. A kétklaszteres megoldás inicializálási stabilitása

set.seed(123)

reference_169 <- kmeans(
  cluster_multidomain,
  centers = 2,
  nstart = 50
)$cluster

ari_169 <- replicate(100, {
  test_cluster <- kmeans(
    cluster_multidomain,
    centers = 2,
    nstart = 1
  )$cluster
  
  mclust::adjustedRandIndex(reference_169, test_cluster)
})

summary(ari_169)



# 170. A kétklaszteres megoldás jellemzése

cluster_2_summary <- winter_household_summary %>%
  mutate(cluster_2 = factor(reference_169)) %>%
  group_by(cluster_2) %>%
  summarise(
    n = n(),
    avg_W = round(mean(mean_W), 1),
    avg_temp = round(mean(mean_temp_C), 2),
    below_18_pct = round(mean(share_below_18) * 100, 1),
    humidity = round(mean(mean_humidity_pct), 1),
    .groups = "drop"
  )

cluster_2_summary




# 171. A klaszterezési és az összesítő adatok
# háztartássorrendjének ellenőrzése

identical(
  as.character(winter_multidomain_features$homeid),
  as.character(winter_household_summary$homeid)
)




# 172. Lakástípusok eloszlása a két klaszterben

cluster_2_metadata <- cluster_C4_metadata %>%
  select(homeid, hometype, equivalised_income,
         build_era_group, residents_clean) %>%
  left_join(
    tibble(
      homeid = winter_household_summary$homeid,
      cluster_2 = factor(reference_169)
    ),
    by = "homeid"
  )

# Darabszámok és klaszteren belüli százalékok
cluster_2_metadata %>%
  count(cluster_2, hometype) %>%
  group_by(cluster_2) %>%
  mutate(percent = round(n / sum(n) * 100, 1))




# 173. Lakástípus és klasztertagság kapcsolata

table_173 <- table(
  cluster_2_metadata$cluster_2,
  cluster_2_metadata$hometype
)

test_173 <- chisq.test(table_173)

test_173

# Cramér-féle V (2 × 2-es táblára)
sqrt(
  unname(test_173$statistic) /
    sum(table_173)
)
# 174. Háztartásméret a két klaszterben

cluster_2_metadata %>%
  group_by(cluster_2) %>%
  summarise(
    n = n(),
    valid_n = sum(!is.na(residents_clean)),
    avg_residents = round(
      mean(residents_clean, na.rm = TRUE), 2
    ),
    median_residents = median(
      residents_clean, na.rm = TRUE
    ),
    .groups = "drop"
  )



# 175. Háztartásméret összehasonlítása Wilcoxon-próbával

wilcox.test(
  residents_clean ~ cluster_2,
  data = cluster_2_metadata,
  exact = FALSE
)




# 176. Épületkor szerinti megoszlás a két klaszterben

cluster_2_metadata %>%
  count(cluster_2, build_era_group) %>%
  group_by(cluster_2) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  )


# 177. Épületkor és klasztertagság kapcsolata

table_177 <- table(
  cluster_2_metadata$cluster_2,
  cluster_2_metadata$build_era_group
)

test_177 <- chisq.test(table_177)

test_177

# Várható cellagyakoriságok
round(test_177$expected, 1)

# Cramér-féle V
sqrt(
  unname(test_177$statistic) /
    (sum(table_177) * (min(dim(table_177)) - 1))
)




# 178. Jövedelmi kategóriák megoszlása klaszterenként

cluster_2_metadata %>%
  count(cluster_2, equivalised_income) %>%
  group_by(cluster_2) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  )




# 179. Jövedelmi helyzet és klasztertagság

table_179 <- cluster_2_metadata %>%
  filter(equivalised_income != "missing") %>%
  with(table(cluster_2, equivalised_income))

fisher.test(table_179)





# 180. Kérdőíves nehézségek megoszlása a két klaszterben

cluster_2_survey <- cluster_2_metadata %>%
  select(homeid, cluster_2) %>%
  left_join(
    survey_temperature %>%
      select(homeid, difficulty),
    by = "homeid"
  )

cluster_2_survey %>%
  filter(!is.na(difficulty)) %>%
  count(cluster_2, difficulty) %>%
  group_by(cluster_2) %>%
  mutate(
    percent = round(n / sum(n) * 100, 1)
  )




# 181. Klasztertagság és kérdőíves nehézségek kapcsolata

table_181 <- cluster_2_survey %>%
  filter(!is.na(difficulty)) %>%
  with(table(cluster_2, difficulty))

fisher.test(table_181)




# 182. A két kérdőíves nehézség külön vizsgálata

cluster_2_questions <- cluster_2_metadata %>%
  select(homeid, cluster_2) %>%
  left_join(
    survey_household %>%
      select(homeid, affordability, comfort),
    by = "homeid"
  ) %>%
  mutate(
    affordability_difficulty = case_when(
      is.na(affordability) ~ NA_character_,
      affordability < 4 ~ "Nehézséget jelez",
      TRUE ~ "Nem jelez nehézséget"
    ),
    comfort_difficulty = case_when(
      is.na(comfort) ~ NA_character_,
      comfort < 4 ~ "Nehézséget jelez",
      TRUE ~ "Nem jelez nehézséget"
    )
  )

cluster_2_questions %>%
  group_by(cluster_2) %>%
  summarise(
    valid_affordability = sum(!is.na(affordability)),
    affordability_pct = round(
      mean(affordability_difficulty == "Nehézséget jelez",
           na.rm = TRUE) * 100, 1
    ),
    valid_comfort = sum(!is.na(comfort)),
    comfort_pct = round(
      mean(comfort_difficulty == "Nehézséget jelez",
           na.rm = TRUE) * 100, 1
    ),
    .groups = "drop"
  )



# 183. A két kérdőíves mutató külön tesztelése

for (question in c("affordability_difficulty",
                   "comfort_difficulty")) {
  
  cat("\n", question, "\n")
  
  tab <- table(
    cluster_2_questions$cluster_2,
    cluster_2_questions[[question]]
  )
  
  print(fisher.test(tab))
}





# 184. Kizárólag villamosenergia-alapú klaszterváltozók

# A 24 órás normalizált fogyasztási profil oszlopai
profile_cols_184 <- grep(
  "^hour_",
  names(winter_multidomain_features),
  value = TRUE
)

# Fogyasztási profilok és átlagos fogyasztási szint
electricity_features_184 <- cbind(
  scale(
    winter_multidomain_features[, profile_cols_184]
  ) / sqrt(length(profile_cols_184)),
  mean_W = as.numeric(
    scale(log(winter_multidomain_features$mean_W))
  )
)

# Ellenőrzés
dim(electricity_features_184)
colnames(electricity_features_184)



# 185. Klaszterszám kiválasztása fogyasztási adatokon

set.seed(123)

silhouette_185 <- sapply(2:6, function(k) {
  
  km <- kmeans(
    electricity_features_184,
    centers = k,
    nstart = 50
  )
  
  sil <- cluster::silhouette(
    km$cluster,
    dist(electricity_features_184)
  )
  
  mean(sil[, "sil_width"])
})

data.frame(
  k = 2:6,
  silhouette = round(silhouette_185, 3)
)





# 185. Klaszterszám kiválasztása fogyasztási adatokon

set.seed(123)

silhouette_185 <- sapply(2:6, function(k) {
  
  km <- kmeans(
    electricity_features_184,
    centers = k,
    nstart = 50
  )
  
  sil <- cluster::silhouette(
    km$cluster,
    dist(electricity_features_184)
  )
  
  mean(sil[, "sil_width"])
})

data.frame(
  k = 2:6,
  silhouette = round(silhouette_185, 3)
)




# 186. Két- és hatklaszteres fogyasztási modellek összehasonlítása

set.seed(123)

for (k in c(2, 6)) {
  
  km <- kmeans(
    electricity_features_184,
    centers = k,
    nstart = 50
  )
  
  cat("\nKlaszterszám:", k, "\n")
  
  print(
    winter_household_summary %>%
      mutate(cluster = factor(km$cluster)) %>%
      group_by(cluster) %>%
      summarise(
        n = n(),
        avg_W = round(mean(mean_W), 1),
        avg_temp = round(mean(mean_temp_C), 2),
        below_18_pct = round(mean(share_below_18) * 100, 1),
        .groups = "drop"
      )
  )
}




# 187. Hat klaszter átlagos napi fogyasztási profilja

set.seed(123)

km6_187 <- kmeans(
  electricity_features_184,
  centers = 6,
  nstart = 50
)

profile_187 <- winter_multidomain_features %>%
  mutate(cluster = factor(km6_187$cluster)) %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(profile_cols_184), mean),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = all_of(profile_cols_184),
    names_to = "hour",
    values_to = "relative_consumption"
  ) %>%
  mutate(hour = as.integer(sub("hour_", "", hour)))

ggplot(profile_187,
       aes(x = hour, y = relative_consumption,
           color = cluster)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(
    title = "A hat fogyasztási klaszter átlagos napi profilja",
    x = "Óra",
    y = "Normalizált villamosenergia-fogyasztás",
    color = "Klaszter"
  ) +
  theme_minimal()



# 188. A fogyasztási klaszterek inicializálási stabilitása

set.seed(123)

stability_188 <- lapply(c(2, 6), function(k) {
  
  reference <- kmeans(
    electricity_features_184,
    centers = k,
    nstart = 50
  )$cluster
  
  ari <- replicate(100, {
    candidate <- kmeans(
      electricity_features_184,
      centers = k,
      nstart = 1
    )$cluster
    
    mclust::adjustedRandIndex(reference, candidate)
  })
  
  data.frame(
    k = k,
    mean_ARI = round(mean(ari), 3),
    median_ARI = round(median(ari), 3),
    min_ARI = round(min(ari), 3),
    max_ARI = round(max(ari), 3)
  )
})

dplyr::bind_rows(stability_188)





# Köztes lépés: a két fogyasztási klaszter napi profilja

set.seed(123)

km2_profile <- kmeans(
  electricity_features_184,
  centers = 2,
  nstart = 50
)

profile_2 <- winter_multidomain_features %>%
  mutate(cluster = factor(km2_profile$cluster)) %>%
  group_by(cluster) %>%
  summarise(
    across(all_of(profile_cols_184), mean),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = all_of(profile_cols_184),
    names_to = "hour",
    values_to = "relative_consumption"
  ) %>%
  mutate(hour = as.integer(sub("hour_", "", hour)))

ggplot(
  profile_2,
  aes(x = hour, y = relative_consumption, color = cluster)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(
    title = "A két fogyasztási klaszter átlagos napi profilja",
    subtitle = "2017–2018 tele, 154 háztartás",
    x = "Óra",
    y = "Normalizált villamosenergia-fogyasztás",
    color = "Klaszter"
  ) +
  theme_minimal()




# 189/A. Klaszterezés kizárólag a napi profilok alapján

profile_only_189 <- scale(
  winter_multidomain_features[, profile_cols_184]
)

set.seed(123)

profile_silhouette_189 <- sapply(2:6, function(k) {
  
  km <- kmeans(
    profile_only_189,
    centers = k,
    nstart = 100
  )
  
  mean(
    cluster::silhouette(
      km$cluster,
      dist(profile_only_189)
    )[, "sil_width"]
  )
})

data.frame(
  k = 2:6,
  silhouette = round(profile_silhouette_189, 3)
)




# 189. Hatklaszteres modell reprodukálhatósága
# 30 futtatás, futtatásonként 100 kezdőpont

set.seed(123)

reference_189 <- kmeans(
  electricity_features_184,
  centers = 6,
  nstart = 100
)

results_189 <- replicate(30, {
  fit <- kmeans(
    electricity_features_184,
    centers = 6,
    nstart = 100
  )
  
  c(
    ARI = mclust::adjustedRandIndex(
      reference_189$cluster,
      fit$cluster
    ),
    withinss = fit$tot.withinss
  )
})

data.frame(
  metric = rownames(results_189),
  minimum = apply(results_189, 1, min),
  median = apply(results_189, 1, median),
  maximum = apply(results_189, 1, max)
)



# 190. Hat fogyasztási klaszter és lakástípus

# A 100 kezdőponttal előállított modell rögzítése
electric_cluster6_190 <- tibble(
  homeid = winter_multidomain_features$homeid,
  cluster_6 = factor(reference_189$cluster)
)

# Lakástípusok hozzárendelése háztartásazonosítóval
cluster6_metadata_190 <- electric_cluster6_190 %>%
  left_join(
    cluster_C4_metadata %>%
      select(homeid, hometype),
    by = "homeid"
  )

# Gyakoriságok és klaszteren belüli arányok
cluster6_metadata_190 %>%
  count(cluster_6, hometype) %>%
  group_by(cluster_6) %>%
  mutate(
    pct = round(100 * n / sum(n), 1)
  ) %>%
  ungroup()




# 191. Lakástípus és hatklaszteres besorolás kapcsolata

tab_191 <- table(
  cluster6_metadata_190$cluster_6,
  cluster6_metadata_190$hometype
)

# Fisher-próba Monte Carlo-becsléssel
set.seed(123)

fisher.test(
  tab_191,
  simulate.p.value = TRUE,
  B = 100000
)

# Kapcsolat erőssége: Cramér-féle V
chi2_191 <- suppressWarnings(
  chisq.test(tab_191, correct = FALSE)
)

cramers_v_191 <- sqrt(
  as.numeric(chi2_191$statistic) /
    (sum(tab_191) * min(dim(tab_191) - 1))
)

round(cramers_v_191, 3)


# 192. A rögzített hat fogyasztási klaszter jellemzése

cluster6_summary_192 <- electric_cluster6_190 %>%
  left_join(
    winter_household_summary,
    by = "homeid"
  ) %>%
  group_by(cluster_6) %>%
  summarise(
    n = n(),
    avg_W = round(mean(mean_W), 1),
    median_W = round(median(mean_W), 1),
    avg_temp_C = round(mean(mean_temp_C), 2),
    below_18_pct = round(mean(share_below_18) * 100, 1),
    avg_humidity = round(mean(mean_humidity_pct), 1),
    .groups = "drop"
  )

print(cluster6_summary_192)


# 193. Beltéri hőmérséklet összehasonlítása hat klaszterben

# Háztartásonként egy téli átlaghőmérséklet
kruskal.test(
  mean_temp_C ~ cluster_6,
  data = electric_cluster6_190 %>%
    left_join(
      winter_household_summary,
      by = "homeid"
    )
)



# 194. Páronkénti hőmérsékleti összehasonlítás
# Holm-korrekció a többszörös tesztelésre

temperature_194 <- electric_cluster6_190 %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_temp_C),
    by = "homeid"
  )

pairwise.wilcox.test(
  x = temperature_194$mean_temp_C,
  g = temperature_194$cluster_6,
  p.adjust.method = "holm",
  exact = FALSE
)



# 195. Háztartásméret a hat fogyasztási klaszterben

residents_195 <- electric_cluster6_190 %>%
  left_join(
    cluster_C4_metadata %>%
      select(homeid, residents_clean),
    by = "homeid"
  )

# Leíró statisztikák klaszterenként
residents_195 %>%
  group_by(cluster_6) %>%
  summarise(
    n_valid = sum(!is.na(residents_clean)),
    mean_residents = round(mean(residents_clean, na.rm = TRUE), 2),
    median_residents = median(residents_clean, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# Összesített különbségvizsgálat
kruskal.test(
  residents_clean ~ cluster_6,
  data = residents_195
)





# 196. Jövedelmi helyzet a hat fogyasztási klaszterben

income_196 <- electric_cluster6_190 %>%
  left_join(
    cluster_C4_metadata %>%
      select(homeid, equivalised_income),
    by = "homeid"
  )

# Jövedelmi kategóriák megoszlása
income_196 %>%
  count(cluster_6, equivalised_income) %>%
  group_by(cluster_6) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  print(n = Inf)

# Fisher-próba, hiányzó jövedelmi adatok nélkül
tab_income_196 <- table(
  income_196$cluster_6,
  income_196$equivalised_income
)

set.seed(123)
fisher.test(
  tab_income_196,
  simulate.p.value = TRUE,
  B = 100000
)



# 197. Jövedelmi kapcsolat vizsgálata hiányzó adatok nélkül

income_valid_197 <- income_196 %>%
  filter(equivalised_income %in% c("above_median", "below_median"))

tab_197 <- table(
  income_valid_197$cluster_6,
  income_valid_197$equivalised_income
)

set.seed(123)

fisher.test(
  tab_197,
  simulate.p.value = TRUE,
  B = 100000
)




# 198. Szubjektív nehézségek a hat fogyasztási klaszterben

survey_cluster6_198 <- electric_cluster6_190 %>%
  left_join(
    survey_household %>%
      select(homeid, affordability, comfort),
    by = "homeid"
  ) %>%
  mutate(
    affordability_difficulty = case_when(
      is.na(affordability) ~ NA_character_,
      affordability < 4 ~ "Nehézséget jelez",
      TRUE ~ "Nem jelez nehézséget"
    ),
    comfort_difficulty = case_when(
      is.na(comfort) ~ NA_character_,
      comfort < 4 ~ "Nehézséget jelez",
      TRUE ~ "Nem jelez nehézséget"
    )
  )

# Klaszterenkénti válaszadási arány és nehézségek
survey_cluster6_198 %>%
  group_by(cluster_6) %>%
  summarise(
    n_total = n(),
    n_survey = sum(!is.na(affordability) & !is.na(comfort)),
    affordability_n = sum(affordability_difficulty == "Nehézséget jelez",
                          na.rm = TRUE),
    affordability_pct = round(
      100 * affordability_n / sum(!is.na(affordability)), 1
    ),
    comfort_n = sum(comfort_difficulty == "Nehézséget jelez",
                    na.rm = TRUE),
    comfort_pct = round(
      100 * comfort_n / sum(!is.na(comfort)), 1
    ),
    .groups = "drop"
  )



# 199. Kérdőíves nehézségek és klasztertagság
# Két külön Fisher-próba, hiányzó válaszok nélkül

set.seed(123)

# Energia-megfizethetőség
tab_afford_199 <- with(
  survey_cluster6_198,
  table(cluster_6, affordability_difficulty)
)

# Hőkomfort
tab_comfort_199 <- with(
  survey_cluster6_198,
  table(cluster_6, comfort_difficulty)
)

# Monte Carlo-alapú Fisher-próbák
p_afford_199 <- fisher.test(
  tab_afford_199,
  simulate.p.value = TRUE,
  B = 100000
)$p.value

p_comfort_199 <- fisher.test(
  tab_comfort_199,
  simulate.p.value = TRUE,
  B = 100000
)$p.value

# Holm-korrekció a két kérdőíves tesztre
data.frame(
  question = c("Megfizethetőség", "Hőkomfort"),
  p_value = c(p_afford_199, p_comfort_199),
  p_holm = p.adjust(
    c(p_afford_199, p_comfort_199),
    method = "holm"
  )
)




# 200. A korábbi és a végleges hatklaszteres modell egyezése

# ARI: 1 = azonos háztartáscsoportok, a klaszterszámoktól függetlenül
mclust::adjustedRandIndex(
  km6_187$cluster,
  reference_189$cluster
)

# Megmutatja, hogyan felelnek meg egymásnak a klaszterszámok
table(
  korabbi = km6_187$cluster,
  vegleges = reference_189$cluster
)



# 201. Társadalmi és lakhatási klaszterezés adatbázisa

reverse_cluster_data_201 <- cluster_C4_metadata %>%
  select(
    homeid,
    hometype,
    residents_clean,
    build_era_group,
    equivalised_income
  ) %>%
  mutate(
    equivalised_income = na_if(equivalised_income, "missing")
  ) %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_W, mean_temp_C, share_below_18),
    by = "homeid"
  )

# Adatminőség és hiányzó értékek ellenőrzése
data.frame(
  variable = names(reverse_cluster_data_201),
  missing_n = sapply(reverse_cluster_data_201, function(x) sum(is.na(x))),
  unique_n = sapply(reverse_cluster_data_201, function(x) n_distinct(x))
)



# 202. Fordított klaszterezés: Gower-távolság
library(cluster)

reverse_complete_202 <- reverse_cluster_data_201 %>%
  filter(
    !is.na(hometype),
    !is.na(residents_clean),
    !is.na(build_era_group),
    !is.na(equivalised_income)
  ) %>%
  mutate(
    across(
      c(hometype, build_era_group, equivalised_income),
      as.factor
    )
  )

# Csak a klaszterképző változók!
reverse_features_202 <- reverse_complete_202 %>%
  select(
    hometype,
    residents_clean,
    build_era_group,
    equivalised_income
  )

gower_202 <- daisy(
  reverse_features_202,
  metric = "gower"
)

cat("Elemzésbe bevont háztartások:", nrow(reverse_features_202), "\n")
cat("Gower-távolság mátrix mérete:", attr(gower_202, "Size"), "\n")
print(summary(as.vector(gower_202)))




# 203. PAM klaszterezés: optimális klaszterszám vizsgálata

library(cluster)

# Különböző klaszterszámok összehasonlítása
pam_results_203 <- lapply(2:6, function(k) {
  model <- pam(
    gower_202,
    k = k,
    diss = TRUE
  )
  
  data.frame(
    k = k,
    silhouette = model$silinfo$avg.width,
    min_cluster_size = min(table(model$clustering)),
    max_cluster_size = max(table(model$clustering))
  )
})

# Eredmények egy táblázatban
pam_comparison_203 <- dplyr::bind_rows(pam_results_203)

print(pam_comparison_203)






# 204. Hat társadalmi-lakhatási klaszter összetétele
pam6_204 <- cluster::pam(gower_202, k = 6, diss = TRUE)

reverse_clusters_204 <- reverse_complete_202 %>%
  mutate(socio_cluster = factor(pam6_204$clustering))

# Klaszterméretek
print(table(reverse_clusters_204$socio_cluster))

# Kategóriás jellemzők klaszterenként
for (v in c("hometype", "build_era_group", "equivalised_income")) {
  cat("\n", v, "\n")
  print(table(reverse_clusters_204$socio_cluster,
              reverse_clusters_204[[v]]))
}

# Háztartásméret klaszterenként
reverse_clusters_204 %>%
  group_by(socio_cluster) %>%
  summarise(
    n = n(),
    mean_residents = round(mean(residents_clean), 2),
    median_residents = median(residents_clean),
    .groups = "drop"
  ) %>%
  print()



# 205. Külső energia- és hőmérsékleti jellemzők
reverse_summary_205 <- reverse_clusters_204 %>%
  group_by(socio_cluster) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    median_W = round(median(mean_W), 1),
    mean_temp = round(mean(mean_temp_C), 1),
    below_18_pct = round(100 * mean(share_below_18), 1),
    .groups = "drop"
  )

print(reverse_summary_205)

# Különbségek vizsgálata a hat csoport között
kruskal.test(mean_W ~ socio_cluster, data = reverse_clusters_204)
kruskal.test(mean_temp_C ~ socio_cluster, data = reverse_clusters_204)
kruskal.test(share_below_18 ~ socio_cluster, data = reverse_clusters_204)







# 206. Helyes átlagok és mediánok, majd páronkénti tesztek

reverse_summary_206 <- reverse_clusters_204 %>%
  group_by(socio_cluster) %>%
  summarise(
    n = n(),
    avg_consumption_W = round(mean(mean_W), 1),
    median_consumption_W = round(median(mean_W), 1),
    avg_temperature_C = round(mean(mean_temp_C), 1),
    below_18_pct = round(100 * mean(share_below_18), 1),
    .groups = "drop"
  )

print(reverse_summary_206)

# Holm-korrekció a klaszterpárok összehasonlításához
pairwise.wilcox.test(
  reverse_clusters_204$mean_W,
  reverse_clusters_204$socio_cluster,
  p.adjust.method = "holm"
)

pairwise.wilcox.test(
  reverse_clusters_204$mean_temp_C,
  reverse_clusters_204$socio_cluster,
  p.adjust.method = "holm"
)





# 207. Szubjektív nehézségek társadalmi-lakhatási klaszterenként

reverse_survey_207 <- reverse_clusters_204 %>%
  select(homeid, socio_cluster) %>%
  left_join(
    survey_household %>% select(homeid, affordability, comfort),
    by = "homeid"
  ) %>%
  mutate(
    affordability_difficulty = affordability < 4,
    comfort_difficulty = comfort < 4
  )

reverse_survey_207 %>%
  group_by(socio_cluster) %>%
  summarise(
    n_total = n(),
    n_valid_affordability = sum(!is.na(affordability_difficulty)),
    affordability_difficulty_pct =
      round(100 * mean(affordability_difficulty, na.rm = TRUE), 1),
    n_valid_comfort = sum(!is.na(comfort_difficulty)),
    comfort_difficulty_pct =
      round(100 * mean(comfort_difficulty, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  print()



# 208. Kérdőíves nehézségek és társadalmi klaszterek

# Hőkomfortproblémák aránya
reverse_survey_207 %>%
  group_by(socio_cluster) %>%
  summarise(
    valid_n = sum(!is.na(comfort_difficulty)),
    difficulty_n = sum(comfort_difficulty, na.rm = TRUE),
    difficulty_pct = round(100 * mean(comfort_difficulty, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  print()

# Fisher-próbák Monte Carlo-közelítéssel
set.seed(123)

p_afford_208 <- fisher.test(
  table(reverse_survey_207$socio_cluster,
        reverse_survey_207$affordability_difficulty),
  simulate.p.value = TRUE,
  B = 100000
)$p.value

p_comfort_208 <- fisher.test(
  table(reverse_survey_207$socio_cluster,
        reverse_survey_207$comfort_difficulty),
  simulate.p.value = TRUE,
  B = 100000
)$p.value

data.frame(
  indicator = c("Megfizethetőség", "Hőkomfort"),
  p_value = c(p_afford_208, p_comfort_208),
  p_holm = p.adjust(c(p_afford_208, p_comfort_208), method = "holm")
)




# 209. Időbélyeget tartalmazó adatkeretek keresése

data_objects_209 <- ls()[sapply(ls(), function(x) {
  is.data.frame(get(x))
})]

time_candidates_209 <- lapply(data_objects_209, function(x) {
  cols <- names(get(x))
  matches <- grep("time|date|timestamp|datetime", cols,
                  ignore.case = TRUE, value = TRUE)
  if (length(matches) > 0) {
    data.frame(object = x,
               n_rows = nrow(get(x)),
               time_columns = paste(matches, collapse = ", "))
  }
})

dplyr::bind_rows(time_candidates_209) %>% print(n = 50)



# 209. Időbélyeges adatkeretek listázása – javítás
time_table_209 <- dplyr::bind_rows(time_candidates_209)

cat("Talált adatkeretek:", nrow(time_table_209), "\n")
print(as.data.frame(time_table_209))




# 210. Időbeli lefedettség és lehetséges nyers adatforrások

for (nm in c("winter_electricity", "electricity_hours",
             "propagation_data", "gas_intervals")) {
  x <- get(nm)
  tc <- intersect(c("datetime", "time"), names(x))
  
  cat("\n", nm, "\n")
  cat("Oszlopok:", paste(names(x), collapse = ", "), "\n")
  
  if (length(tc) > 0) {
    print(range(x[[tc[1]]], na.rm = TRUE))
  }
}

# Az R-környezetben lévő nagyobb objektumok
objs_210 <- ls()
sizes_210 <- sapply(objs_210, function(nm) {
  as.numeric(object.size(get(nm))) / 1024^2
})

print(head(sort(sizes_210, decreasing = TRUE), 20))




# 211. A teljes fogyasztási adatforrás azonosítása

cat("Objektum típusa:\n")
print(class(test_electricity))

cat("\nMérete:\n")
print(dim(test_electricity))

cat("\nOszlopnevek:\n")
print(names(test_electricity))

cat("\nElső három sor:\n")
print(utils::head(test_electricity, 3))



# 212. Eredeti mérési fájlok és időbeli lefedettség

cat("Tesztadat időszaka:\n")
print(range(test_electricity[[1]], na.rm = TRUE))

cat("\nAz hourly_files objektum típusa:\n")
print(class(hourly_files))

cat("\nFájlok száma:\n")
print(length(hourly_files))

cat("\nElső 10 fájl:\n")
print(utils::head(hourly_files, 10))

cat("\nElső fájl létezik-e?\n")
print(file.exists(as.character(hourly_files[1])))




# 213. Villamosenergia-mérési fájlok azonosítása

# Fájltípusok gyakorisága a nevek alapján
file_types_213 <- sort(
  table(sub(".*_sensor[0-9]+_", "", basename(hourly_files))),
  decreasing = TRUE
)

print(head(file_types_213, 25))

# Villamosenergia-fogyasztáshoz kapcsolódó fájlok
electricity_files_213 <- hourly_files[
  grepl("electric|power|mains", basename(hourly_files),
        ignore.case = TRUE)
]

cat("\nLehetséges villamosenergia-fájlok száma:",
    length(electricity_files_213), "\n")

print(head(basename(electricity_files_213), 10))






# 214. Villamosenergia-fájlok ellenőrzése

electricity_inventory_214 <- data.frame(
  homeid = as.integer(
    sub("^home([0-9]+)_.*", "\\1",
        basename(electricity_files_213))
  ),
  filepath = electricity_files_213,
  exists = file.exists(electricity_files_213)
)

cat("Villamosenergia-fájlok:", nrow(electricity_inventory_214), "\n")
cat("Különböző háztartások:",
    dplyr::n_distinct(electricity_inventory_214$homeid), "\n")
cat("Elérhető fájlok:", sum(electricity_inventory_214$exists), "\n")
cat("Duplikált háztartásazonosítók:",
    sum(duplicated(electricity_inventory_214$homeid)), "\n")

print(head(electricity_inventory_214, 5))


# 215. Egy órás villamosenergia-fájl szerkezetének ellenőrzése

sample_file_215 <- electricity_inventory_214$filepath[1]

sample_data_215 <- readr::read_csv(
  sample_file_215,
  n_max = 5,
  show_col_types = FALSE
)

cat("Fájl:", basename(sample_file_215), "\n\n")

cat("Oszlopnevek:\n")
print(names(sample_data_215))

cat("\nElső öt sor:\n")
print(sample_data_215)

cat("\nOszloptípusok:\n")
print(sapply(sample_data_215, class))




# 216. Órás fogyasztási fájl helyes beolvasása

sample_correct_216 <- readr::read_csv(
  electricity_inventory_214$filepath[1],
  col_names = c("datetime", "electricity_W"),
  col_types = readr::cols(
    datetime = readr::col_datetime(),
    electricity_W = readr::col_double()
  ),
  show_col_types = FALSE
)

cat("Sorok száma:", nrow(sample_correct_216), "\n")

cat("\nElső három sor:\n")
print(head(sample_correct_216, 3))

cat("\nIdőszak:\n")
print(range(sample_correct_216$datetime, na.rm = TRUE))

cat("\nHiányzó fogyasztási értékek:",
    sum(is.na(sample_correct_216$electricity_W)), "\n")

cat("\nBeolvasási problémák száma:",
    nrow(readr::problems(sample_correct_216)), "\n")




# 217. Évszakos órás lefedettség 254 háztartásra

seasons_217 <- data.frame(
  season = c("Tavasz", "Nyár", "Ősz", "Tél"),
  start = as.POSIXct(c("2017-03-01", "2017-06-01",
                       "2017-09-01", "2017-12-01"), tz = "UTC"),
  end = as.POSIXct(c("2017-06-01", "2017-09-01",
                     "2017-12-01", "2018-03-01"), tz = "UTC")
)

coverage_217 <- lapply(seq_len(nrow(electricity_inventory_214)), function(i) {
  
  x <- readr::read_csv(
    electricity_inventory_214$filepath[i],
    col_names = c("datetime", "electricity_W"),
    col_types = readr::cols(
      datetime = readr::col_datetime(),
      electricity_W = readr::col_double()
    ),
    show_col_types = FALSE
  )
  
  do.call(rbind, lapply(seq_len(nrow(seasons_217)), function(j) {
    s <- seasons_217[j, ]
    
    valid_hours <- length(unique(x$datetime[
      x$datetime >= s$start &
        x$datetime < s$end &
        !is.na(x$electricity_W)
    ]))
    
    expected_hours <- as.numeric(
      difftime(s$end, s$start, units = "hours")
    )
    
    data.frame(
      homeid = electricity_inventory_214$homeid[i],
      season = s$season,
      valid_hours = valid_hours,
      coverage = valid_hours / expected_hours
    )
  }))
})

coverage_217 <- dplyr::bind_rows(coverage_217)

summary_217 <- coverage_217 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    homes_75pct = sum(coverage >= 0.75),
    homes_90pct = sum(coverage >= 0.90),
    median_coverage = round(median(coverage) * 100, 1),
    .groups = "drop"
  )

print(summary_217)






# 218. Háztartások száma megfelelő lefedettséggel
# mind a négy évszakban, illetve évszakpáronként

season_overlap_218 <- coverage_217 |>
  dplyr::mutate(good_coverage = coverage >= 0.75) |>
  dplyr::select(homeid, season, good_coverage) |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = good_coverage,
    values_fill = FALSE
  )

cat("Mind a négy évszakban legalább 75%:\n")
print(sum(rowSums(season_overlap_218[, -1]) == 4))

cat("\nTél és tavasz:\n")
print(sum(season_overlap_218$Tél & season_overlap_218$Tavasz))

cat("\nTél és nyár:\n")
print(sum(season_overlap_218$Tél & season_overlap_218$Nyár))

cat("\nTél és ősz:\n")
print(sum(season_overlap_218$Tél & season_overlap_218$Ősz))

cat("\nLegalább három évszakban megfelelő lefedettség:\n")
print(sum(rowSums(season_overlap_218[, -1]) >= 3))




# 219. A teljes elérhető időszak évszakos lefedettsége

seasons_219 <- data.frame(
  season = c("Ősz 2016", "Tél 2016/17", "Tavasz 2017",
             "Nyár 2017", "Ősz 2017", "Tél 2017/18",
             "Tavasz 2018", "Nyár 2018"),
  start = as.POSIXct(c(
    "2016-09-01", "2016-12-01", "2017-03-01", "2017-06-01",
    "2017-09-01", "2017-12-01", "2018-03-01", "2018-06-01"
  ), tz = "UTC"),
  end = as.POSIXct(c(
    "2016-12-01", "2017-03-01", "2017-06-01", "2017-09-01",
    "2017-12-01", "2018-03-01", "2018-06-01", "2018-09-01"
  ), tz = "UTC")
)

coverage_219 <- dplyr::bind_rows(lapply(
  seq_len(nrow(electricity_inventory_214)), function(i) {
    
    x <- readr::read_csv(
      electricity_inventory_214$filepath[i],
      col_names = c("datetime", "electricity_W"),
      col_types = "Td",
      show_col_types = FALSE
    )
    
    dplyr::bind_rows(lapply(seq_len(nrow(seasons_219)), function(j) {
      s <- seasons_219[j, ]
      
      valid <- unique(x$datetime[
        !is.na(x$datetime) & !is.na(x$electricity_W) &
          x$datetime >= s$start & x$datetime < s$end
      ])
      
      data.frame(
        homeid = electricity_inventory_214$homeid[i],
        season = s$season,
        coverage = length(valid) /
          as.numeric(difftime(s$end, s$start, units = "hours"))
      )
    }))
  }
))

coverage_219 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    homes_75pct = sum(coverage >= 0.75),
    homes_90pct = sum(coverage >= 0.90),
    median_coverage_pct = round(median(coverage) * 100, 1),
    .groups = "drop"
  ) |>
  print(n = Inf)





# 220. Téli és tavaszi közös háztartások azonosítása

winter_spring_220 <- coverage_219 |>
  dplyr::filter(season %in% c("Tél 2017/18", "Tavasz 2018")) |>
  dplyr::select(homeid, season, coverage) |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = coverage
  ) |>
  dplyr::filter(
    `Tél 2017/18` >= 0.75,
    `Tavasz 2018` >= 0.75
  )

cat("Mindkét évszakban legalább 75%-os lefedettség:",
    nrow(winter_spring_220), "\n")

cat("Ebből a korábbi 154 háztartásos téli mintában:",
    sum(winter_spring_220$homeid %in%
          winter_household_summary$homeid), "\n")

cat("\nA korábbi téli minta hány százaléka marad meg:\n")
print(round(
  100 * sum(winter_spring_220$homeid %in%
              winter_household_summary$homeid) / 154, 1
))




# 221. Háztartásazonosítók eltérésének feltárása

cat("Új tél–tavasz minta azonosítói:\n")
print(head(winter_spring_220$homeid, 10))
print(class(winter_spring_220$homeid))

cat("\nKorábbi téli minta azonosítói:\n")
print(head(winter_household_summary$homeid, 10))
print(class(winter_household_summary$homeid))

cat("\nKorábbi téli adatkeret oszlopai:\n")
print(names(winter_household_summary))





# 223. Háztartásazonosítók egyeztetése

ids_223 <- list(
  raw_files = paste0("home", electricity_inventory_214$homeid),
  winter_electricity = unique(winter_electricity$homeid),
  winter_final = winter_household_summary$homeid,
  metadata = unique(home_metadata$homeid)
)

# Egységes szöveges azonosítók
ids_223 <- lapply(ids_223, as.character)

# Azonosítók száma és duplikációk
print(data.frame(
  source = names(ids_223),
  rows = sapply(ids_223, length),
  unique_ids = sapply(ids_223, function(x) length(unique(x))),
  missing_ids = sapply(ids_223, function(x) sum(is.na(x)))
))

cat("\nFájlokból hiányzó téli azonosítók:\n")
print(setdiff(ids_223$winter_final, ids_223$raw_files))

cat("\nTéli mintából hiányzó metaadat-azonosítók:\n")
print(setdiff(ids_223$winter_final, ids_223$metadata))

cat("\nNyers fájlok és téli végső minta közös háztartásai:\n")
print(length(intersect(ids_223$raw_files, ids_223$winter_final)))

cat("\nPéldaazonosítók a metaadatokból:\n")
print(head(ids_223$metadata, 10))




# 224. Téli lefedettség ellenőrzése háztartásonként

daily_224 <- winter_electricity |>
  dplyr::mutate(date = as.Date(datetime, tz = "UTC")) |>
  dplyr::filter(!is.na(electricity_W)) |>
  dplyr::group_by(homeid, date) |>
  dplyr::summarise(
    measured_hours = dplyr::n_distinct(datetime),
    .groups = "drop"
  )

coverage_check_224 <- daily_224 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    observed_days = dplyr::n(),
    days_18h = sum(measured_hours >= 18),
    total_hours = sum(measured_hours),
    coverage_pct = 100 * total_hours / 2160,
    .groups = "drop"
  )

print(coverage_check_224 |>
        dplyr::summarise(
          households = dplyr::n(),
          mean_observed_days = mean(observed_days),
          median_observed_days = median(observed_days),
          mean_days_18h = mean(days_18h),
          median_days_18h = median(days_18h),
          min_coverage_pct = min(coverage_pct),
          mean_coverage_pct = mean(coverage_pct),
          max_coverage_pct = max(coverage_pct)
        ))

cat("\n75% alatti téli lefedettségű háztartások:",
    sum(coverage_check_224$coverage_pct < 75), "\n")





# 225. Téli adatlefedettség részletes ellenőrzése

coverage_check_224 |>
  dplyr::summarise(
    mean_coverage_pct = round(mean(coverage_pct), 1),
    median_coverage_pct = round(median(coverage_pct), 1),
    min_coverage_pct = round(min(coverage_pct), 1),
    max_coverage_pct = round(max(coverage_pct), 1),
    homes_below_80 = sum(coverage_pct < 80),
    homes_below_90 = sum(coverage_pct < 90),
    homes_above_95 = sum(coverage_pct >= 95),
    min_observed_days = min(observed_days),
    min_days_18h = min(days_18h)
  ) |>
  print(width = Inf)




# 226. Óránkénti lefedettség a 154 háztartás téli mintájában

hourly_coverage_226 <- winter_electricity |>
  dplyr::filter(!is.na(electricity_W)) |>
  dplyr::mutate(hour = as.integer(format(datetime, "%H", tz = "UTC"))) |>
  dplyr::group_by(homeid, hour) |>
  dplyr::summarise(
    measured_days = dplyr::n_distinct(as.Date(datetime, tz = "UTC")),
    .groups = "drop"
  ) |>
  dplyr::group_by(hour) |>
  dplyr::summarise(
    mean_coverage_pct = round(mean(measured_days / 90) * 100, 1),
    min_coverage_pct = round(min(measured_days / 90) * 100, 1),
    .groups = "drop"
  )

print(hourly_coverage_226, n = 24)



# 227. A hajnali órák lefedettsége dátumonként

missing_dates_227 <- winter_electricity |>
  dplyr::filter(!is.na(electricity_W)) |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC"),
    hour = as.integer(format(datetime, "%H", tz = "UTC"))
  ) |>
  dplyr::filter(hour %in% c(2, 5, 18)) |>
  dplyr::group_by(date, hour) |>
  dplyr::summarise(
    households_measured = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    coverage_pct = round(100 * households_measured / 154, 1)
  )

missing_dates_227 |>
  dplyr::group_by(hour) |>
  dplyr::summarise(
    days_below_50pct = sum(coverage_pct < 50),
    days_below_80pct = sum(coverage_pct < 80),
    min_daily_coverage = min(coverage_pct),
    median_daily_coverage = median(coverage_pct),
    .groups = "drop"
  ) |>
  print()







# 228. Hiányzó napok bevonása a hajnali lefedettség ellenőrzésébe

missing_dates_full_228 <- tidyr::expand_grid(
  date = seq(as.Date("2017-12-01"), as.Date("2018-02-28"), by = "day"),
  hour = c(2L, 5L, 18L)
) |>
  dplyr::left_join(
    missing_dates_227,
    by = c("date", "hour")
  ) |>
  dplyr::mutate(
    households_measured = tidyr::replace_na(households_measured, 0L),
    coverage_pct = tidyr::replace_na(coverage_pct, 0)
  )

missing_dates_full_228 |>
  dplyr::group_by(hour) |>
  dplyr::summarise(
    days_no_measurement = sum(households_measured == 0),
    days_below_50pct = sum(coverage_pct < 50),
    mean_daily_coverage = round(mean(coverage_pct), 1),
    median_daily_coverage = median(coverage_pct),
    .groups = "drop"
  ) |>
  print()




# 229. Teljesen hiányzó dátumok és hét napja

missing_all_229 <- missing_dates_full_228 |>
  dplyr::filter(households_measured == 0) |>
  dplyr::mutate(
    weekday = weekdays(date)
  ) |>
  dplyr::arrange(hour, date)

print(missing_all_229, n = Inf)















# 230. Nyers és óránként egyenlően súlyozott téli fogyasztás

hour_balanced_230 <- winter_electricity |>
  dplyr::filter(!is.na(electricity_W)) |>
  dplyr::mutate(
    hour = as.integer(format(datetime, "%H", tz = "UTC"))
  ) |>
  dplyr::group_by(homeid, hour) |>
  dplyr::summarise(
    hourly_mean_W = mean(electricity_W),
    .groups = "drop"
  ) |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    balanced_mean_W = mean(hourly_mean_W),
    hours_present = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    winter_household_summary |>
      dplyr::select(homeid, mean_W),
    by = "homeid"
  ) |>
  dplyr::mutate(
    difference_pct = 100 * (balanced_mean_W - mean_W) / mean_W
  )

hour_balanced_230 |>
  dplyr::summarise(
    households = dplyr::n(),
    min_hours_present = min(hours_present),
    mean_difference_pct = round(mean(difference_pct), 2),
    median_difference_pct = round(median(difference_pct), 2),
    mean_absolute_difference_pct = round(mean(abs(difference_pct)), 2),
    max_absolute_difference_pct = round(max(abs(difference_pct)), 2),
    homes_above_5pct = sum(abs(difference_pct) > 5)
  ) |>
  print(width = Inf)





# 231. A hat téli klaszter átlagfogyasztásának érzékenységvizsgálata

cluster_sensitivity_231 <- hour_balanced_230 |>
  dplyr::left_join(
    electric_cluster6_190,
    by = "homeid"
  ) |>
  dplyr::group_by(cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    original_mean_W = round(mean(mean_W), 1),
    balanced_mean_W = round(mean(balanced_mean_W), 1),
    difference_pct = round(
      100 * (mean(balanced_mean_W) - mean(mean_W)) / mean(mean_W),
      2
    ),
    .groups = "drop"
  )

print(cluster_sensitivity_231, n = Inf)




# 232. Tél–tavasz közös minta és téli klasztertagság

winter_spring_232 <- winter_spring_220 |>
  dplyr::mutate(homeid = paste0("home", homeid)) |>
  dplyr::left_join(
    electric_cluster6_190,
    by = "homeid"
  )

cat("Legalább 75%-os lefedettség mindkét évszakban:",
    nrow(winter_spring_232), "\n")

cat("Ebből a korábbi 154 háztartásos téli mintában:",
    sum(winter_spring_232$homeid %in%
          winter_household_summary$homeid), "\n")

cat("Téli klaszterbesorolással rendelkezik:",
    sum(!is.na(winter_spring_232$cluster_6)), "\n")

cat("\nKlaszterenkénti háztartásszám:\n")
print(table(winter_spring_232$cluster_6, useNA = "ifany"))



# 233. Párosított tél–tavasz fogyasztási adatbázis

selected_233 <- electricity_inventory_214 |>
  dplyr::mutate(homeid = paste0("home", homeid)) |>
  dplyr::filter(homeid %in% winter_spring_232$homeid[
    !is.na(winter_spring_232$cluster_6)
  ])

seasonal_means_233 <- purrr::map2_dfr(
  selected_233$filepath,
  selected_233$homeid,
  function(path, id) {
    x <- readr::read_csv(
      path,
      col_names = c("datetime", "electricity_W"),
      col_types = readr::cols(
        datetime = readr::col_datetime(),
        electricity_W = readr::col_double()
      ),
      show_col_types = FALSE
    )
    
    x |>
      dplyr::filter(
        datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
        datetime < as.POSIXct("2018-06-01", tz = "UTC"),
        !is.na(electricity_W)
      ) |>
      dplyr::mutate(
        season = dplyr::if_else(
          datetime < as.POSIXct("2018-03-01", tz = "UTC"),
          "Tél", "Tavasz"
        )
      ) |>
      dplyr::group_by(season) |>
      dplyr::summarise(
        mean_W = mean(electricity_W),
        measured_hours = dplyr::n_distinct(datetime),
        .groups = "drop"
      ) |>
      dplyr::mutate(homeid = id)
  }
)

seasonal_paired_233 <- seasonal_means_233 |>
  tidyr::pivot_wider(
    id_cols = homeid,
    names_from = season,
    values_from = c(mean_W, measured_hours)
  ) |>
  dplyr::left_join(
    electric_cluster6_190,
    by = "homeid"
  ) |>
  dplyr::mutate(
    change_pct = 100 * (mean_W_Tavasz - mean_W_Tél) / mean_W_Tél
  )

seasonal_paired_233 |>
  dplyr::summarise(
    households = dplyr::n(),
    winter_mean_W = round(mean(mean_W_Tél), 1),
    spring_mean_W = round(mean(mean_W_Tavasz), 1),
    mean_change_pct = round(mean(change_pct), 1),
    median_change_pct = round(median(change_pct), 1),
    homes_decreased = sum(change_pct < 0),
    homes_increased = sum(change_pct > 0)
  ) |>
  print(width = Inf)




# 234. Párosított tél–tavasz összehasonlítás

test_234 <- wilcox.test(
  seasonal_paired_233$mean_W_Tavasz,
  seasonal_paired_233$mean_W_Tél,
  paired = TRUE,
  alternative = "two.sided",
  exact = FALSE,
  conf.int = TRUE
)

print(test_234)

cat("\nÁtlagos abszolút változás (W):",
    round(mean(
      seasonal_paired_233$mean_W_Tavasz -
        seasonal_paired_233$mean_W_Tél
    ), 1), "\n")

cat("Medián abszolút változás (W):",
    round(median(
      seasonal_paired_233$mean_W_Tavasz -
        seasonal_paired_233$mean_W_Tél
    ), 1), "\n")



# 235. Tél–tavasz fogyasztásváltozás klaszterenként

seasonal_clusters_235 <- seasonal_paired_233 |>
  dplyr::group_by(cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    winter_mean_W = round(mean(mean_W_Tél), 1),
    spring_mean_W = round(mean(mean_W_Tavasz), 1),
    mean_change_W = round(mean(mean_W_Tavasz - mean_W_Tél), 1),
    mean_change_pct = round(mean(change_pct), 1),
    median_change_pct = round(median(change_pct), 1),
    homes_decreased = sum(change_pct < 0),
    .groups = "drop"
  )

print(seasonal_clusters_235, n = Inf, width = Inf)




# 236. A százalékos fogyasztásváltozás összehasonlítása
# a hat téli klaszter között

test_236 <- kruskal.test(
  change_pct ~ cluster_6,
  data = seasonal_paired_233
)

print(test_236)

cat("\nKlaszterenkénti medián változás (%):\n")
print(
  tapply(
    seasonal_paired_233$change_pct,
    seasonal_paired_233$cluster_6,
    median
  )
)



# 237. Páronkénti Wilcoxon-próbák Holm-korrekcióval

pairwise_237 <- pairwise.wilcox.test(
  x = seasonal_paired_233$change_pct,
  g = seasonal_paired_233$cluster_6,
  p.adjust.method = "holm",
  exact = FALSE
)

print(pairwise_237)

cat("\nSzignifikáns klaszterpárok száma (p < 0,05):",
    sum(pairwise_237$p.value < 0.05, na.rm = TRUE),
    "\n")



# 238. Párosított téli–tavaszi próba a 3. klaszterben

cluster3_238 <- seasonal_paired_233 |>
  dplyr::filter(as.character(cluster_6) == "3")

test_238 <- wilcox.test(
  cluster3_238$mean_W_Tavasz,
  cluster3_238$mean_W_Tél,
  paired = TRUE,
  exact = FALSE,
  conf.int = TRUE
)

print(test_238)

cat("\nHáztartások száma:", nrow(cluster3_238), "\n")
cat("Csökkenő fogyasztású háztartások:",
    sum(cluster3_238$change_pct < 0), "\n")
cat("Növekvő fogyasztású háztartások:",
    sum(cluster3_238$change_pct > 0), "\n")




# 239. Földrajzi és meteorológiai változók keresése

names(home_metadata)[
  grepl(
    "locat|region|city|postcode|post_code|lat|lon|weather|outdoor|outside|temp",
    names(home_metadata),
    ignore.case = TRUE
  )
]



# 240. A location változó értékeinek vizsgálata

home_metadata |>
  dplyr::count(location, sort = TRUE) |>
  print(n = Inf, width = Inf)




# 241. A téli–tavaszi elemzési minta földrajzi összetétele

seasonal_paired_233 |>
  dplyr::left_join(
    home_metadata |>
      dplyr::select(homeid, location),
    by = "homeid"
  ) |>
  dplyr::count(location, sort = TRUE) |>
  print(n = Inf, width = Inf)







# 242. A vizsgálati időszak és az óraszámok ellenőrzése

seasonal_paired_233 |>
  dplyr::summarise(
    households = dplyr::n(),
    winter_min_hours = min(measured_hours_Tél),
    winter_median_hours = median(measured_hours_Tél),
    spring_min_hours = min(measured_hours_Tavasz),
    spring_median_hours = median(measured_hours_Tavasz)
  ) |>
  print(width = Inf)

cat("\nTéli időszak: 2017-12-01 – 2018-03-01 (UTC)\n")
cat("Tavaszi időszak: 2018-03-01 – 2018-06-01 (UTC)\n")




# 243. A meteorológiai API elérhetőségének ellenőrzése
# Egyelőre nem töltünk le teljes idősorokat.

weather_url_243 <- paste0(
  "https://archive-api.open-meteo.com/v1/archive",
  "?latitude=55.9533",
  "&longitude=-3.1883",
  "&start_date=2018-01-01",
  "&end_date=2018-01-02",
  "&hourly=temperature_2m",
  "&timezone=GMT"
)

weather_test_243 <- tryCatch(
  jsonlite::fromJSON(weather_url_243),
  error = function(e) e
)

if (inherits(weather_test_243, "error")) {
  cat("Kapcsolódási hiba:\n")
  print(conditionMessage(weather_test_243))
} else {
  cat("API-válasz:\n")
  print(weather_test_243$hourly[1:5, ])
}




# 243. javítás – helyes URL és az API-válasz ellenőrzése

weather_url_243 <- paste0(
  "https://archive-api.open-meteo.com/v1/archive",
  "?latitude=55.9533",
  "&longitude=-3.1883",
  "&start_date=2018-01-01",
  "&end_date=2018-01-02",
  "&hourly=temperature_2m",
  "&timezone=GMT"
)

weather_test_243 <- tryCatch(
  jsonlite::fromJSON(weather_url_243),
  error = function(e) e
)

if (inherits(weather_test_243, "error")) {
  cat("Kapcsolódási hiba:\n")
  print(conditionMessage(weather_test_243))
} else if (is.null(weather_test_243$hourly)) {
  cat("Az API válasza:\n")
  print(weather_test_243)
} else {
  cat("Sikeres lekérdezés!\n")
  print(head(weather_test_243$hourly, 5))
}








# 244. Edinburgh órás külső hőmérséklete, 2017–2018

weather_url_244 <- paste0(
  "https://archive-api.open-meteo.com/v1/archive",
  "?latitude=55.9533",
  "&longitude=-3.1883",
  "&start_date=2017-12-01",
  "&end_date=2018-05-31",
  "&hourly=temperature_2m",
  "&timezone=GMT"
)

weather_raw_244 <- jsonlite::fromJSON(weather_url_244)

weather_edinburgh_244 <- tibble::tibble(
  datetime = as.POSIXct(
    weather_raw_244$hourly$time,
    format = "%Y-%m-%dT%H:%M",
    tz = "UTC"
  ),
  outdoor_temp_C = weather_raw_244$hourly$temperature_2m
)

weather_edinburgh_244 |>
  dplyr::summarise(
    measured_hours = dplyr::n(),
    missing_temperatures = sum(is.na(outdoor_temp_C)),
    first_datetime = min(datetime),
    last_datetime = max(datetime),
    mean_temp_C = round(mean(outdoor_temp_C, na.rm = TRUE), 1),
    min_temp_C = min(outdoor_temp_C, na.rm = TRUE),
    max_temp_C = max(outdoor_temp_C, na.rm = TRUE)
  ) |>
  print(width = Inf)


# 245. Térségenkénti órás külső hőmérsékleti adatok

weather_locations_245 <- tibble::tribble(
  ~location,      ~latitude, ~longitude,
  "Edinburgh",       55.9533,   -3.1883,
  "Midlothian",      55.8931,   -3.0681,
  "EastLothian",     55.9560,   -2.7740,
  "WestLothian",     55.8834,   -3.5221,
  "Fife",            56.1967,   -3.1732
)

weather_regions_245 <- purrr::pmap_dfr(
  weather_locations_245,
  function(location, latitude, longitude) {
    
    url <- paste0(
      "https://archive-api.open-meteo.com/v1/archive",
      "?latitude=", latitude,
      "&longitude=", longitude,
      "&start_date=2017-12-01",
      "&end_date=2018-05-31",
      "&hourly=temperature_2m",
      "&timezone=GMT"
    )
    
    result <- jsonlite::fromJSON(url)
    
    tibble::tibble(
      location = location,
      datetime = as.POSIXct(
        result$hourly$time,
        format = "%Y-%m-%dT%H:%M",
        tz = "UTC"
      ),
      outdoor_temp_C = result$hourly$temperature_2m
    )
  }
)

weather_regions_245 |>
  dplyr::group_by(location) |>
  dplyr::summarise(
    hours = dplyr::n(),
    missing = sum(is.na(outdoor_temp_C)),
    mean_temp_C = round(mean(outdoor_temp_C, na.rm = TRUE), 1),
    min_temp_C = min(outdoor_temp_C, na.rm = TRUE),
    max_temp_C = max(outdoor_temp_C, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)







# 246. Órás fogyasztás és külső hőmérséklet összekapcsolása

home_locations_246 <- seasonal_paired_233 |>
  dplyr::select(homeid, cluster_6) |>
  dplyr::left_join(
    home_metadata |>
      dplyr::select(homeid, location),
    by = "homeid"
  )

electricity_hourly_246 <- purrr::map2_dfr(
  selected_233$filepath,
  selected_233$homeid,
  function(path, id) {
    readr::read_csv(
      path,
      col_names = c("datetime", "electricity_W"),
      col_types = readr::cols(
        datetime = readr::col_datetime(),
        electricity_W = readr::col_double()
      ),
      show_col_types = FALSE
    ) |>
      dplyr::filter(
        datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
        datetime < as.POSIXct("2018-06-01", tz = "UTC"),
        !is.na(electricity_W)
      ) |>
      dplyr::mutate(homeid = id)
  }
)

electricity_weather_246 <- electricity_hourly_246 |>
  dplyr::left_join(home_locations_246, by = "homeid") |>
  dplyr::left_join(
    weather_regions_245,
    by = c("location", "datetime")
  )

electricity_weather_246 |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    missing_locations = sum(is.na(location)),
    missing_weather = sum(is.na(outdoor_temp_C)),
    mean_electricity_W = round(mean(electricity_W), 1),
    mean_outdoor_temp_C = round(mean(outdoor_temp_C, na.rm = TRUE), 1)
  ) |>
  print(width = Inf)








# 247. Háztartásonkénti hőmérséklet–fogyasztás korreláció

temperature_correlations_247 <- electricity_weather_246 |>
  dplyr::group_by(homeid, cluster_6) |>
  dplyr::summarise(
    observations = dplyr::n(),
    spearman_rho = cor(
      electricity_W,
      outdoor_temp_C,
      method = "spearman",
      use = "complete.obs"
    ),
    .groups = "drop"
  )

temperature_clusters_247 <- temperature_correlations_247 |>
  dplyr::group_by(cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    mean_rho = round(mean(spearman_rho, na.rm = TRUE), 3),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative_correlations = sum(spearman_rho < 0, na.rm = TRUE),
    positive_correlations = sum(spearman_rho > 0, na.rm = TRUE),
    .groups = "drop"
  )

print(temperature_clusters_247, n = Inf, width = Inf)

cat("\nÖsszes háztartás:\n")
temperature_correlations_247 |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE)
  ) |>
  print(width = Inf)






# 248. Napi átlagok és háztartásonkénti Spearman-korrelációk

daily_weather_248 <- electricity_weather_246 |>
  dplyr::mutate(date = as.Date(datetime, tz = "UTC")) |>
  dplyr::group_by(homeid, cluster_6, date) |>
  dplyr::summarise(
    measured_hours = dplyr::n_distinct(datetime),
    mean_electricity_W = mean(electricity_W),
    mean_outdoor_temp_C = mean(outdoor_temp_C),
    .groups = "drop"
  ) |>
  dplyr::filter(measured_hours >= 18)

daily_correlations_248 <- daily_weather_248 |>
  dplyr::group_by(homeid, cluster_6) |>
  dplyr::summarise(
    days = dplyr::n(),
    spearman_rho = cor(
      mean_electricity_W,
      mean_outdoor_temp_C,
      method = "spearman"
    ),
    .groups = "drop"
  )

daily_correlations_248 |>
  dplyr::group_by(cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    mean_rho = round(mean(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nÖsszesített eredmények:\n")

daily_correlations_248 |>
  dplyr::summarise(
    households = dplyr::n(),
    median_days = median(days),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE)
  ) |>
  print(width = Inf)




# 249. Napi korrelációk külön télen és tavasszal

seasonal_correlations_249 <- daily_weather_248 |>
  dplyr::mutate(
    season = dplyr::if_else(
      date < as.Date("2018-03-01"),
      "Tél",
      "Tavasz"
    )
  ) |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    days = dplyr::n(),
    spearman_rho = cor(
      mean_electricity_W,
      mean_outdoor_temp_C,
      method = "spearman"
    ),
    .groups = "drop"
  )

seasonal_correlations_249 |>
  dplyr::group_by(season, cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nÖsszesítés évszakonként:\n")

seasonal_correlations_249 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_days = median(days),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(width = Inf)






# 250. Téli és tavaszi korrelációk páros összehasonlítása

correlation_comparison_250 <- seasonal_correlations_249 |>
  dplyr::select(homeid, season, spearman_rho) |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = spearman_rho
  ) |>
  dplyr::mutate(
    difference = Tavasz - Tél
  )

correlation_comparison_250 |>
  dplyr::summarise(
    households = dplyr::n(),
    median_winter = round(median(Tél), 3),
    median_spring = round(median(Tavasz), 3),
    median_difference = round(median(difference), 3),
    more_negative_in_spring = sum(difference < 0),
    more_negative_in_winter = sum(difference > 0)
  ) |>
  print(width = Inf)

cat("\nPáros Wilcoxon-próba:\n")

wilcox.test(
  correlation_comparison_250$Tavasz,
  correlation_comparison_250$Tél,
  paired = TRUE,
  alternative = "two.sided",
  exact = FALSE
)





# 251. Napi változások Spearman-korrelációja évszakonként

daily_changes_251 <- daily_weather_248 |>
  dplyr::mutate(
    season = dplyr::if_else(
      date < as.Date("2018-03-01"),
      "Tél",
      "Tavasz"
    )
  ) |>
  dplyr::arrange(homeid, season, date) |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::mutate(
    day_gap = as.integer(date - dplyr::lag(date)),
    delta_electricity_W =
      mean_electricity_W - dplyr::lag(mean_electricity_W),
    delta_outdoor_temp_C =
      mean_outdoor_temp_C - dplyr::lag(mean_outdoor_temp_C)
  ) |>
  dplyr::ungroup() |>
  dplyr::filter(day_gap == 1)

change_correlations_251 <- daily_changes_251 |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    day_pairs = dplyr::n(),
    spearman_rho = if (dplyr::n() >= 20) {
      cor(
        delta_electricity_W,
        delta_outdoor_temp_C,
        method = "spearman"
      )
    } else {
      NA_real_
    },
    .groups = "drop"
  )

change_correlations_251 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = sum(!is.na(spearman_rho)),
    median_day_pairs = median(day_pairs),
    median_rho = round(median(spearman_rho, na.rm = TRUE), 3),
    negative = sum(spearman_rho < 0, na.rm = TRUE),
    positive = sum(spearman_rho > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(width = Inf)












# 252. Első differenciált korrelációk páros összehasonlítása

change_comparison_252 <- change_correlations_251 |>
  dplyr::select(homeid, season, spearman_rho) |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = spearman_rho
  ) |>
  dplyr::filter(!is.na(Tél), !is.na(Tavasz)) |>
  dplyr::mutate(
    difference = Tavasz - Tél
  )

change_comparison_252 |>
  dplyr::summarise(
    households = dplyr::n(),
    median_difference = round(median(difference), 3),
    more_negative_in_spring = sum(difference < 0),
    more_negative_in_winter = sum(difference > 0)
  ) |>
  print(width = Inf)

cat("\nPáros Wilcoxon-próba:\n")

wilcox.test(
  change_comparison_252$Tavasz,
  change_comparison_252$Tél,
  paired = TRUE,
  exact = FALSE
)





# 253. Első differenciált lineáris regressziók háztartásonként

temperature_slopes_253 <- daily_changes_251 |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    day_pairs = dplyr::n(),
    beta_W_per_C = if (dplyr::n() >= 20) {
      unname(coef(lm(
        delta_electricity_W ~ delta_outdoor_temp_C
      ))[2])
    } else {
      NA_real_
    },
    .groups = "drop"
  )

temperature_slopes_253 |>
  dplyr::group_by(season, cluster_6) |>
  dplyr::summarise(
    households = sum(!is.na(beta_W_per_C)),
    median_beta = round(median(beta_W_per_C, na.rm = TRUE), 2),
    mean_beta = round(mean(beta_W_per_C, na.rm = TRUE), 2),
    negative_slopes = sum(beta_W_per_C < 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nÖsszesítés évszakonként:\n")

temperature_slopes_253 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = sum(!is.na(beta_W_per_C)),
    median_beta = round(median(beta_W_per_C, na.rm = TRUE), 2),
    negative_slopes = sum(beta_W_per_C < 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(width = Inf)






# 254. Téli és tavaszi regressziós együtthatók összehasonlítása

slope_comparison_254 <- temperature_slopes_253 |>
  dplyr::select(homeid, season, beta_W_per_C) |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = beta_W_per_C
  ) |>
  dplyr::filter(!is.na(Tél), !is.na(Tavasz)) |>
  dplyr::mutate(
    difference = Tavasz - Tél
  )

slope_comparison_254 |>
  dplyr::summarise(
    households = dplyr::n(),
    median_winter = round(median(Tél), 2),
    median_spring = round(median(Tavasz), 2),
    median_difference = round(median(difference), 2),
    lower_in_spring = sum(difference < 0),
    lower_in_winter = sum(difference > 0)
  ) |>
  print(width = Inf)

cat("\nPáros Wilcoxon-próba:\n")

wilcox.test(
  slope_comparison_254$Tavasz,
  slope_comparison_254$Tél,
  paired = TRUE,
  exact = FALSE
)







# 255. Teljes napi külső hőmérséklet számítása
# A meteorológiai adatokból, a villamosenergia-mérésektől függetlenül

weather_daily_255 <- weather_regions_245 |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC")
  ) |>
  dplyr::group_by(location, date) |>
  dplyr::summarise(
    weather_hours = dplyr::n(),
    mean_outdoor_temp_C = mean(outdoor_temp_C),
    .groups = "drop"
  )

weather_daily_255 |>
  dplyr::group_by(location) |>
  dplyr::summarise(
    days = dplyr::n(),
    min_hours = min(weather_hours),
    max_hours = max(weather_hours),
    mean_temperature_C = round(mean(mean_outdoor_temp_C), 2),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nNem teljes meteorológiai napok száma:\n")
sum(weather_daily_255$weather_hours != 24)




# 256. Napi villamosenergia-adatok és teljes napi időjárás összekapcsolása

daily_weather_256 <- daily_weather_248 |>
  dplyr::rename(
    old_outdoor_temp_C = mean_outdoor_temp_C
  ) |>
  dplyr::left_join(
    home_locations_246 |>
      dplyr::select(homeid, location) |>
      dplyr::distinct(),
    by = "homeid"
  ) |>
  dplyr::left_join(
    weather_daily_255 |>
      dplyr::select(location, date, mean_outdoor_temp_C),
    by = c("location", "date")
  ) |>
  dplyr::mutate(
    temperature_difference_C =
      mean_outdoor_temp_C - old_outdoor_temp_C
  )

daily_weather_256 |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    missing_locations = sum(is.na(location)),
    missing_weather = sum(is.na(mean_outdoor_temp_C)),
    median_absolute_difference_C =
      round(median(abs(temperature_difference_C), na.rm = TRUE), 3),
    max_absolute_difference_C =
      round(max(abs(temperature_difference_C), na.rm = TRUE), 3)
  ) |>
  print(width = Inf)






# 257. Első differenciált korrelációk újraszámítása
# Teljes 24 órás napi külső átlaghőmérséklettel

daily_changes_257 <- daily_weather_256 |>
  dplyr::mutate(
    season = dplyr::if_else(
      date < as.Date("2018-03-01"), "Tél", "Tavasz"
    )
  ) |>
  dplyr::arrange(homeid, season, date) |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::mutate(
    day_gap = as.integer(date - dplyr::lag(date)),
    delta_electricity_W =
      mean_electricity_W - dplyr::lag(mean_electricity_W),
    delta_outdoor_temp_C =
      mean_outdoor_temp_C - dplyr::lag(mean_outdoor_temp_C)
  ) |>
  dplyr::ungroup() |>
  dplyr::filter(day_gap == 1)

correlations_257 <- daily_changes_257 |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    rho = cor(
      delta_electricity_W,
      delta_outdoor_temp_C,
      method = "spearman"
    ),
    .groups = "drop"
  )

correlations_257 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(rho), 3),
    negative = sum(rho < 0),
    positive = sum(rho > 0),
    .groups = "drop"
  ) |>
  print(width = Inf)





# 258. Első differenciált regressziók pontosított időjárási adatokkal

temperature_slopes_258 <- daily_changes_257 |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    day_pairs = dplyr::n(),
    beta_W_per_C = if (dplyr::n() >= 20) {
      unname(coef(lm(
        delta_electricity_W ~ delta_outdoor_temp_C
      ))[2])
    } else {
      NA_real_
    },
    .groups = "drop"
  )

temperature_slopes_258 |>
  dplyr::group_by(season, cluster_6) |>
  dplyr::summarise(
    households = sum(!is.na(beta_W_per_C)),
    median_beta = round(median(beta_W_per_C, na.rm = TRUE), 2),
    negative_slopes = sum(beta_W_per_C < 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nÖsszesítés évszakonként:\n")

temperature_slopes_258 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = sum(!is.na(beta_W_per_C)),
    median_beta = round(median(beta_W_per_C, na.rm = TRUE), 2),
    negative_slopes = sum(beta_W_per_C < 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(width = Inf)





# 259. Panelregresszió háztartási fix hatásokkal
# és évszakonként eltérő hőmérsékleti együtthatóval

if (!requireNamespace("fixest", quietly = TRUE)) {
  install.packages("fixest")
}

panel_model_259 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C * season | homeid,
  data = daily_changes_257,
  vcov = ~ homeid
)

summary(panel_model_259)




# 260. Kétirányú klaszterezett standard hibák
# Háztartás és dátum szerint

panel_model_260 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C * season | homeid,
  data = daily_changes_257,
  vcov = ~ homeid + date
)

summary(panel_model_260)




# 261. Klaszterenként eltérő hőmérsékleti meredekségek

panel_model_261 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C * cluster_6 + season | homeid,
  data = daily_changes_257,
  vcov = ~ homeid + date
)

summary(panel_model_261)




# 262. Klaszterenként eltérő meredekségek együttes Wald-próbája

fixest::wald(
  panel_model_261,
  keep = "delta_outdoor_temp_C:cluster_6",
  vcov = ~ homeid + date
)



# 263. Napi fűtési foknapok (HDD) kiszámítása
# 15,5 °C-os bázishőmérséklettel

weather_hdd_263 <- weather_daily_255 |>
  dplyr::mutate(
    season = ifelse(date < as.Date("2018-03-01"), "Tél", "Tavasz"),
    HDD_15_5 = pmax(0, 15.5 - mean_outdoor_temp_C)
  )

weather_hdd_263 |>
  dplyr::group_by(location, season) |>
  dplyr::summarise(
    days = dplyr::n(),
    mean_temperature_C = round(mean(mean_outdoor_temp_C), 2),
    total_HDD = round(sum(HDD_15_5), 1),
    mean_daily_HDD = round(mean(HDD_15_5), 2),
    .groups = "drop"
  ) |>
  dplyr::arrange(location, season) |>
  print(n = Inf, width = Inf)





# 264. Napi HDD és villamosenergia-fogyasztás korrelációja

daily_hdd_264 <- daily_weather_256 |>
  dplyr::left_join(
    weather_hdd_263 |>
      dplyr::select(location, date, season, HDD_15_5),
    by = c("location", "date")
  )

hdd_correlations_264 <- daily_hdd_264 |>
  dplyr::group_by(homeid, cluster_6, season) |>
  dplyr::summarise(
    days = dplyr::n(),
    rho_HDD = cor(
      mean_electricity_W,
      HDD_15_5,
      method = "spearman",
      use = "complete.obs"
    ),
    .groups = "drop"
  )

hdd_correlations_264 |>
  dplyr::group_by(season, cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(rho_HDD, na.rm = TRUE), 3),
    positive_correlations = sum(rho_HDD > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

cat("\nÖsszesítés évszakonként:\n")

hdd_correlations_264 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = dplyr::n(),
    median_rho = round(median(rho_HDD, na.rm = TRUE), 3),
    positive_correlations = sum(rho_HDD > 0, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print(width = Inf)






# 265. HDD-változás és villamosenergia-fogyasztás
# Első differenciált panelmodell

daily_hdd_changes_265 <- daily_hdd_264 |>
  dplyr::arrange(homeid, season, date) |>
  dplyr::group_by(homeid, season) |>
  dplyr::mutate(
    day_gap = as.integer(date - dplyr::lag(date)),
    delta_electricity_W =
      mean_electricity_W - dplyr::lag(mean_electricity_W),
    delta_HDD =
      HDD_15_5 - dplyr::lag(HDD_15_5)
  ) |>
  dplyr::ungroup() |>
  dplyr::filter(day_gap == 1)

hdd_model_265 <- fixest::feols(
  delta_electricity_W ~ delta_HDD * season | homeid,
  data = daily_hdd_changes_265,
  vcov = ~ homeid + date
)

summary(hdd_model_265)



# 266. Javított, háztartás és dátum szerint illesztett ellenőrzés

daily_hdd_changes_265 |>
  dplyr::left_join(
    daily_changes_257 |>
      dplyr::select(
        homeid, date, delta_outdoor_temp_C
      ),
    by = c("homeid", "date")
  ) |>
  dplyr::summarise(
    observations = dplyr::n(),
    days_above_15_5 = sum(
      mean_outdoor_temp_C > 15.5
    ),
    max_daily_temperature = round(
      max(mean_outdoor_temp_C), 2
    ),
    nonidentical_changes = sum(
      abs(delta_HDD + delta_outdoor_temp_C) > 1e-8,
      na.rm = TRUE
    )
  ) |>
  print(width = Inf)




# 267. Egynapos késleltetett hőmérsékleti kapcsolat

daily_lagged_267 <- daily_changes_257 |>
  dplyr::arrange(homeid, season, date) |>
  dplyr::group_by(homeid, season) |>
  dplyr::mutate(
    previous_day_gap = as.integer(
      date - dplyr::lag(date)
    ),
    lag1_delta_temp_C = dplyr::if_else(
      previous_day_gap == 1L,
      dplyr::lag(delta_outdoor_temp_C),
      NA_real_
    )
  ) |>
  dplyr::ungroup()

lagged_model_267 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C +
    lag1_delta_temp_C +
    season | homeid,
  data = daily_lagged_267,
  vcov = ~ homeid + date
)

summary(lagged_model_267)




# 268. Késleltetés nélküli és késleltetett modell
# összehasonlítása azonos megfigyeléseken

comparison_data_268 <- daily_lagged_267 |>
  dplyr::filter(
    !is.na(lag1_delta_temp_C)
  )

model_simple_268 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C + season | homeid,
  data = comparison_data_268,
  vcov = ~ homeid + date
)

model_lagged_268 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C +
    lag1_delta_temp_C +
    season | homeid,
  data = comparison_data_268,
  vcov = ~ homeid + date
)

fixest::etable(
  model_simple_268,
  model_lagged_268,
  fitstat = ~ n + wr2 + rmse
)




# 269. A mintaválasztás hatásának ellenőrzése

model_full_269 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C + season | homeid,
  data = daily_lagged_267,
  vcov = ~ homeid + date
)

model_restricted_269 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C + season | homeid,
  data = comparison_data_268,
  vcov = ~ homeid + date
)

fixest::etable(
  model_full_269,
  model_restricted_269,
  fitstat = ~ n + wr2 + rmse
)





# 270. A késleltetett modellből kieső megfigyelések vizsgálata

daily_lagged_267 |>
  dplyr::mutate(
    sample_group = ifelse(
      is.na(lag1_delta_temp_C),
      "Kiesett",
      "Megmaradt"
    )
  ) |>
  dplyr::group_by(season, sample_group) |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    mean_delta_electricity_W = round(
      mean(delta_electricity_W, na.rm = TRUE), 2
    ),
    sd_delta_electricity_W = round(
      sd(delta_electricity_W, na.rm = TRUE), 2
    ),
    mean_delta_temp_C = round(
      mean(delta_outdoor_temp_C, na.rm = TRUE), 2
    ),
    sd_delta_temp_C = round(
      sd(delta_outdoor_temp_C, na.rm = TRUE), 2
    ),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)




# 271. Hőmérséklet- és fogyasztásváltozás kapcsolata
# a kieső és megtartott megfigyelésekben

daily_lagged_267 |>
  dplyr::mutate(
    sample_group = ifelse(
      is.na(lag1_delta_temp_C),
      "Kiesett",
      "Megmaradt"
    )
  ) |>
  dplyr::group_by(season, sample_group) |>
  dplyr::summarise(
    observations = dplyr::n(),
    
    pearson_r = round(
      cor(
        delta_outdoor_temp_C,
        delta_electricity_W,
        method = "pearson",
        use = "complete.obs"
      ), 3
    ),
    
    spearman_rho = round(
      cor(
        delta_outdoor_temp_C,
        delta_electricity_W,
        method = "spearman",
        use = "complete.obs"
      ), 3
    ),
    
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)




# 272. A késleltetett modellből való kiesés okai

daily_lagged_267 |>
  dplyr::filter(is.na(lag1_delta_temp_C)) |>
  dplyr::mutate(
    reason = dplyr::case_when(
      is.na(previous_day_gap) ~
        "Első elérhető változáspár",
      previous_day_gap > 1 ~
        "Megszakadt napi adatsor",
      TRUE ~ "Egyéb"
    )
  ) |>
  dplyr::group_by(season, reason) |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::group_by(season) |>
  dplyr::mutate(
    percentage = round(
      100 * observations / sum(observations), 1
    )
  ) |>
  dplyr::ungroup() |>
  print(n = Inf, width = Inf)




# 273. Napi adatsorok megszakadásainak hossza

daily_lagged_267 |>
  dplyr::filter(
    !is.na(previous_day_gap),
    previous_day_gap > 1
  ) |>
  dplyr::mutate(
    missing_days_between = previous_day_gap - 1L,
    gap_category = dplyr::case_when(
      missing_days_between == 1 ~ "1 nap",
      missing_days_between == 2 ~ "2 nap",
      missing_days_between <= 7 ~ "3–7 nap",
      TRUE ~ "8 vagy több nap"
    )
  ) |>
  dplyr::group_by(season, gap_category) |>
  dplyr::summarise(
    interruptions = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::group_by(season) |>
  dplyr::mutate(
    percentage = round(
      100 * interruptions / sum(interruptions), 1
    )
  ) |>
  dplyr::ungroup() |>
  print(n = Inf, width = Inf)




# 274. A változáspárok közötti tényleges dátumtávolságok

daily_lagged_267 |>
  dplyr::filter(
    !is.na(previous_day_gap),
    previous_day_gap > 1
  ) |>
  dplyr::group_by(season, previous_day_gap) |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::arrange(season, previous_day_gap) |>
  print(n = Inf, width = Inf)




# 275. Megszakadások koncentrációja naptári dátum szerint

daily_lagged_267 |>
  dplyr::filter(
    !is.na(previous_day_gap),
    previous_day_gap > 1
  ) |>
  dplyr::group_by(season, date, previous_day_gap) |>
  dplyr::summarise(
    households = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::arrange(
    dplyr::desc(households),
    date
  ) |>
  dplyr::slice_head(n = 20) |>
  print(n = Inf, width = Inf)






# 276. Napi fogyasztási adatok elérhetősége
# a közös megszakadások körül

check_dates_276 <- as.Date(c(
  "2017-12-29",
  "2018-01-02",
  "2018-02-05",
  "2018-03-25",
  "2018-04-15"
))

daily_weather_256 |>
  dplyr::filter(
    vapply(
      date,
      function(d) any(abs(as.integer(d - check_dates_276)) <= 5),
      logical(1)
    )
  ) |>
  dplyr::group_by(date) |>
  dplyr::summarise(
    households_with_valid_day = dplyr::n_distinct(homeid),
    .groups = "drop"
  ) |>
  dplyr::arrange(date) |>
  print(n = Inf, width = Inf)





# 277. Teljesen hiányzó napi megfigyelések

all_dates_277 <- tibble::tibble(
  date = seq(
    as.Date("2017-12-01"),
    as.Date("2018-05-31"),
    by = "day"
  )
)

daily_coverage_277 <- all_dates_277 |>
  dplyr::left_join(
    daily_weather_256 |>
      dplyr::group_by(date) |>
      dplyr::summarise(
        households = dplyr::n_distinct(homeid),
        .groups = "drop"
      ),
    by = "date"
  ) |>
  dplyr::mutate(
    households = tidyr::replace_na(households, 0L),
    season = ifelse(
      date < as.Date("2018-03-01"),
      "Tél",
      "Tavasz"
    )
  )

daily_coverage_277 |>
  dplyr::filter(households == 0) |>
  print(n = Inf, width = Inf)

daily_coverage_277 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    total_days = dplyr::n(),
    completely_missing_days = sum(households == 0),
    days_below_100_households = sum(households < 100),
    .groups = "drop"
  ) |>
  print(width = Inf)





# 278. A rendelkezésre álló fogyasztási adatobjektumok

objects_278 <- ls(envir = .GlobalEnv)

data.frame(
  object = objects_278[
    grepl(
      "electric|hour|daily|consump|panel|power",
      objects_278,
      ignore.case = TRUE
    )
  ]
) |>
  print(row.names = FALSE)




# 279. Az órás és napi adatobjektumok szerkezete

list(
  electricity_hourly_246 = list(
    dimensions = dim(electricity_hourly_246),
    columns = names(electricity_hourly_246)
  ),
  daily_224 = list(
    dimensions = dim(daily_224),
    columns = names(daily_224)
  ),
  hourly_coverage_226 = list(
    dimensions = dim(hourly_coverage_226),
    columns = names(hourly_coverage_226)
  )
)



# 280. A 11 hiányzó nap ellenőrzése az órás adatokban

missing_dates_280 <- daily_coverage_277 |>
  dplyr::filter(households == 0) |>
  dplyr::select(date)

hourly_check_280 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC")
  ) |>
  dplyr::semi_join(
    missing_dates_280,
    by = "date"
  ) |>
  dplyr::group_by(date) |>
  dplyr::summarise(
    households_with_records = dplyr::n_distinct(homeid),
    hourly_records = dplyr::n(),
    households_with_18_hours = sum(
      as.integer(table(homeid)) >= 18
    ),
    .groups = "drop"
  )

missing_dates_280 |>
  dplyr::left_join(
    hourly_check_280,
    by = "date"
  ) |>
  dplyr::mutate(
    dplyr::across(
      -date,
      ~ tidyr::replace_na(.x, 0L)
    )
  ) |>
  print(n = Inf, width = Inf)




# 281. A 11 kieső nap órás lefedettségének vizsgálata

electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC")
  ) |>
  dplyr::semi_join(
    missing_dates_280,
    by = "date"
  ) |>
  dplyr::group_by(date, homeid) |>
  dplyr::summarise(
    measured_hours = dplyr::n_distinct(
      datetime[!is.na(electricity_W)]
    ),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    coverage_group = dplyr::case_when(
      measured_hours <= 5 ~ "0–5 óra",
      measured_hours <= 11 ~ "6–11 óra",
      measured_hours <= 15 ~ "12–15 óra",
      measured_hours <= 17 ~ "16–17 óra",
      TRUE ~ "18 vagy több óra"
    )
  ) |>
  dplyr::group_by(date, coverage_group) |>
  dplyr::summarise(
    households = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::arrange(date, coverage_group) |>
  print(n = Inf, width = Inf)




# 282. Órás lefedettség a 11 hiányzó napon

missing_hourly_282 <- tidyr::expand_grid(
  date = missing_dates_280$date,
  hour = 0:23
) |>
  dplyr::left_join(
    electricity_hourly_246 |>
      dplyr::mutate(
        date = as.Date(datetime, tz = "UTC"),
        hour = as.integer(format(datetime, "%H", tz = "UTC"))
      ) |>
      dplyr::filter(!is.na(electricity_W)) |>
      dplyr::semi_join(missing_dates_280, by = "date") |>
      dplyr::group_by(date, hour) |>
      dplyr::summarise(
        households = dplyr::n_distinct(homeid),
        .groups = "drop"
      ),
    by = c("date", "hour")
  ) |>
  dplyr::mutate(
    households = tidyr::replace_na(households, 0L)
  )

missing_hourly_282 |>
  dplyr::group_by(date) |>
  dplyr::summarise(
    hours_with_100plus_homes = sum(households >= 100),
    hours_with_zero_homes = sum(households == 0),
    missing_hours_UTC = paste(
      hour[households == 0],
      collapse = ", "
    ),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)




# 283. Napi adatlefedettség két küszöbnél

coverage_comparison_283 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC")
  ) |>
  dplyr::group_by(homeid, date) |>
  dplyr::summarise(
    measured_hours = dplyr::n_distinct(
      datetime[!is.na(electricity_W)]
    ),
    .groups = "drop"
  ) |>
  dplyr::filter(
    date >= as.Date("2017-12-01"),
    date <= as.Date("2018-05-31")
  ) |>
  dplyr::summarise(
    households = dplyr::n_distinct(homeid),
    household_days_16h = sum(measured_hours >= 16),
    household_days_18h = sum(measured_hours >= 18),
    additional_household_days = sum(
      measured_hours >= 16 & measured_hours < 18
    )
  )

print(coverage_comparison_283)




# 284. Napi átlagos villamos teljesítmény 16 órás küszöbbel

daily_16h_284 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime, tz = "UTC")
  ) |>
  dplyr::filter(
    date >= as.Date("2017-12-01"),
    date <= as.Date("2018-05-31")
  ) |>
  dplyr::group_by(homeid, date) |>
  dplyr::summarise(
    measured_hours = dplyr::n_distinct(
      datetime[!is.na(electricity_W)]
    ),
    mean_electricity_W = mean(
      electricity_W,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  dplyr::filter(measured_hours >= 16)

daily_16h_284 |>
  dplyr::summarise(
    households = dplyr::n_distinct(homeid),
    household_days = dplyr::n(),
    minimum_hours = min(measured_hours),
    maximum_hours = max(measured_hours),
    mean_electricity_W = mean(mean_electricity_W)
  ) |>
  print()




# 285. A korábbi napi modell adatainak szerkezete

list(
  daily_weather_256 = list(
    dimensions = dim(daily_weather_256),
    columns = names(daily_weather_256)
  ),
  weather_daily_255 = list(
    dimensions = dim(weather_daily_255),
    columns = names(weather_daily_255)
  )
)




# 286. A 16 órás adatok időjárási változókkal való összekapcsolása

home_info_286 <- daily_weather_256 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    cluster_6 = dplyr::first(cluster_6),
    location = dplyr::first(location),
    .groups = "drop"
  )

daily_weather_16h_286 <- daily_16h_284 |>
  dplyr::left_join(
    home_info_286,
    by = "homeid"
  ) |>
  dplyr::left_join(
    weather_daily_255 |>
      dplyr::select(
        location,
        date,
        mean_outdoor_temp_C
      ),
    by = c("location", "date")
  )

daily_weather_16h_286 |>
  dplyr::summarise(
    household_days = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    missing_locations = sum(is.na(location)),
    missing_temperatures = sum(is.na(mean_outdoor_temp_C))
  ) |>
  print()




# 287. Napi változások 16 órás küszöb mellett

daily_changes_16h_287 <- daily_weather_16h_286 |>
  dplyr::mutate(
    season = dplyr::if_else(
      date < as.Date("2018-03-01"),
      "Tél",
      "Tavasz"
    )
  ) |>
  dplyr::arrange(homeid, date) |>
  dplyr::group_by(homeid, season) |>
  dplyr::mutate(
    day_gap = as.integer(date - dplyr::lag(date)),
    delta_electricity_W =
      mean_electricity_W - dplyr::lag(mean_electricity_W),
    delta_outdoor_temp_C =
      mean_outdoor_temp_C - dplyr::lag(mean_outdoor_temp_C)
  ) |>
  dplyr::ungroup() |>
  dplyr::filter(day_gap == 1)

# Azonos modellspecifikáció mindkét mintán

model_16h_287 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C + season | homeid,
  data = daily_changes_16h_287,
  vcov = ~ homeid + date
)

model_18h_287 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C + season | homeid,
  data = daily_changes_257,
  vcov = ~ homeid + date
)

fixest::etable(
  "18 órás küszöb" = model_18h_287,
  "16 órás küszöb" = model_16h_287,
  digits = 3,
  fitstat = ~ n + wr2 + rmse
)




# 288. Késleltetett hőmérsékleti modell 16 órás küszöbbel

daily_lagged_16h_288 <- daily_changes_16h_287 |>
  dplyr::arrange(homeid, season, date) |>
  dplyr::group_by(homeid, season) |>
  dplyr::mutate(
    previous_day_gap = as.integer(
      date - dplyr::lag(date)
    ),
    lag1_delta_temp_C = dplyr::if_else(
      previous_day_gap == 1L,
      dplyr::lag(delta_outdoor_temp_C),
      NA_real_
    )
  ) |>
  dplyr::ungroup()

model_lagged_16h_288 <- fixest::feols(
  delta_electricity_W ~
    delta_outdoor_temp_C +
    lag1_delta_temp_C +
    season | homeid,
  data = daily_lagged_16h_288,
  vcov = ~ homeid + date
)

fixest::etable(
  "18 órás küszöb" = lagged_model_267,
  "16 órás küszöb" = model_lagged_16h_288,
  digits = 3,
  fitstat = ~ n + wr2 + rmse
)




# 289. Hétvégi és hétköznapi napok azonosítása

daily_weekend_289 <- daily_weather_256 |>
  dplyr::mutate(
    weekday_number = as.POSIXlt(date)$wday,
    day_type = dplyr::if_else(
      weekday_number %in% c(0, 6),
      "Hétvége",
      "Hétköznap"
    ),
    season = dplyr::if_else(
      date < as.Date("2018-03-01"),
      "Tél",
      "Tavasz"
    )
  )

daily_weekend_289 |>
  dplyr::group_by(season, day_type) |>
  dplyr::summarise(
    households = dplyr::n_distinct(homeid),
    household_days = dplyr::n(),
    mean_electricity_W = mean(mean_electricity_W),
    sd_electricity_W = sd(mean_electricity_W),
    .groups = "drop"
  ) |>
  print()





# 290. A hétvégi–hétköznapi adatok ellenőrzése

daily_weekend_289 |>
  dplyr::group_by(season, day_type) |>
  dplyr::summarise(
    household_days = dplyr::n(),
    missing_values = sum(is.na(mean_electricity_W)),
    non_finite_values = sum(!is.finite(mean_electricity_W)),
    sd_valid_W = sd(
      mean_electricity_W[is.finite(mean_electricity_W)]
    ),
    .groups = "drop"
  ) |>
  print()




# 291. Háztartáson belüli hétvégi–hétköznapi különbségek

weekend_paired_291 <- daily_weekend_289 |>
  dplyr::group_by(homeid, season, day_type) |>
  dplyr::summarise(
    mean_W = mean(mean_electricity_W),
    observed_days = dplyr::n(),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(
    names_from = day_type,
    values_from = c(mean_W, observed_days)
  ) |>
  dplyr::mutate(
    weekend_difference_W =
      mean_W_Hétvége - mean_W_Hétköznap,
    weekend_difference_pct =
      100 * weekend_difference_W / mean_W_Hétköznap
  )

weekend_paired_291 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = dplyr::n(),
    mean_difference_W = mean(weekend_difference_W),
    median_difference_W = median(weekend_difference_W),
    mean_difference_pct = mean(weekend_difference_pct),
    households_higher_weekend = sum(weekend_difference_W > 0),
    households_lower_weekend = sum(weekend_difference_W < 0),
    wilcoxon_p = wilcox.test(
      weekend_difference_W,
      mu = 0
    )$p.value,
    .groups = "drop"
  ) |>
  print(width = Inf)



# 292. Hétvégi többlet a hat meglévő klaszterben

cluster_info_292 <- daily_weekend_289 |>
  dplyr::group_by(homeid) |>
  dplyr::summarise(
    cluster_6 = dplyr::first(cluster_6),
    .groups = "drop"
  )

weekend_clusters_292 <- weekend_paired_291 |>
  dplyr::left_join(
    cluster_info_292,
    by = "homeid"
  )

weekend_clusters_292 |>
  dplyr::group_by(season, cluster_6) |>
  dplyr::summarise(
    households = dplyr::n(),
    mean_difference_W = mean(weekend_difference_W),
    median_difference_W = median(weekend_difference_W),
    mean_difference_pct = mean(weekend_difference_pct),
    higher_weekend_pct = 100 * mean(weekend_difference_W > 0),
    .groups = "drop"
  ) |>
  dplyr::arrange(season, cluster_6) |>
  print(n = Inf, width = Inf)




# 293. A hétvégi többlet különbsége a klaszterek között

weekend_clusters_292 |>
  dplyr::group_by(season) |>
  dplyr::summarise(
    households = dplyr::n(),
    kruskal_statistic = unname(
      kruskal.test(
        weekend_difference_W ~ cluster_6
      )$statistic
    ),
    kruskal_p = kruskal.test(
      weekend_difference_W ~ cluster_6
    )$p.value,
    .groups = "drop"
  ) |>
  print()


# 294. Páronkénti klaszter-összehasonlítás Holm-korrekcióval

pairwise_weekend_294 <- weekend_clusters_292 |>
  dplyr::group_by(season) |>
  dplyr::group_modify(
    ~ {
      test <- pairwise.wilcox.test(
        x = .x$weekend_difference_W,
        g = .x$cluster_6,
        p.adjust.method = "holm",
        exact = FALSE
      )
      
      as.data.frame(as.table(test$p.value)) |>
        dplyr::filter(!is.na(Freq)) |>
        dplyr::rename(
          cluster_1 = Var1,
          cluster_2 = Var2,
          adjusted_p = Freq
        )
    }
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(season, adjusted_p)

pairwise_weekend_294 |>
  dplyr::filter(adjusted_p < 0.05) |>
  print(n = Inf)




# 295. Órás adatok előkészítésének ellenőrzése

electricity_hourly_246 |>
  dplyr::summarise(
    observations = dplyr::n(),
    households = dplyr::n_distinct(homeid),
    first_datetime = min(datetime, na.rm = TRUE),
    last_datetime = max(datetime, na.rm = TRUE),
    missing_electricity = sum(is.na(electricity_W)),
    missing_datetime = sum(is.na(datetime))
  ) |>
  print()




# 296. Hétköznapi és hétvégi órás fogyasztási profilok

hourly_profiles_296 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime),
    hour = as.POSIXlt(datetime)$hour,
    weekday_number = as.POSIXlt(date)$wday,
    day_type = dplyr::if_else(
      weekday_number %in% c(0, 6),
      "weekend",
      "weekday"
    )
  ) |>
  dplyr::group_by(homeid, day_type, hour) |>
  dplyr::summarise(
    mean_W = mean(electricity_W),
    observed_hours = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    profile_variable = paste0(
      day_type, "_hour_", sprintf("%02d", hour)
    )
  ) |>
  dplyr::select(homeid, profile_variable, mean_W) |>
  tidyr::pivot_wider(
    names_from = profile_variable,
    values_from = mean_W
  )

hourly_profiles_296 |>
  dplyr::summarise(
    households = dplyr::n(),
    profile_variables = ncol(hourly_profiles_296) - 1,
    missing_profile_values = sum(
      is.na(as.matrix(dplyr::select(., -homeid)))
    )
  ) |>
  print()







# 296. A 48 változós profil ellenőrzése – javítva

data.frame(
  households = nrow(hourly_profiles_296),
  profile_variables = ncol(hourly_profiles_296) - 1,
  missing_profile_values = sum(
    is.na(
      as.matrix(
        dplyr::select(hourly_profiles_296, -homeid)
      )
    )
  )
)





# 297. Háztartásonként normalizált 48 órás profilok

profile_matrix_297 <- hourly_profiles_296 |>
  dplyr::select(-homeid) |>
  as.matrix()

# Minden háztartás saját 48 órás átlagával osztunk
household_means_297 <- rowMeans(profile_matrix_297)

normalized_profiles_297 <- sweep(
  profile_matrix_297,
  1,
  household_means_297,
  "/"
)

# Ellenőrzés
data.frame(
  households = nrow(normalized_profiles_297),
  variables = ncol(normalized_profiles_297),
  min_household_mean = min(household_means_297),
  max_household_mean = max(household_means_297),
  non_finite_values = sum(!is.finite(normalized_profiles_297)),
  mean_normalized_value = mean(normalized_profiles_297)
)




# 298. Optimális klaszterszám vizsgálata (2–10 klaszter)

set.seed(123)

distance_298 <- dist(normalized_profiles_297)

silhouette_results_298 <- lapply(2:10, function(k) {
  
  km <- kmeans(
    normalized_profiles_297,
    centers = k,
    nstart = 50,
    iter.max = 100
  )
  
  sil <- cluster::silhouette(
    km$cluster,
    distance_298
  )
  
  data.frame(
    clusters = k,
    silhouette = mean(sil[, "sil_width"]),
    smallest_cluster = min(table(km$cluster)),
    largest_cluster = max(table(km$cluster))
  )
}) |>
  dplyr::bind_rows()

print(silhouette_results_298)






# 299. Háromklaszteres megoldás és órás profilok

set.seed(123)

kmeans_299 <- kmeans(
  normalized_profiles_297,
  centers = 3,
  nstart = 100,
  iter.max = 100
)

clusters_299 <- data.frame(
  homeid = hourly_profiles_296$homeid,
  cluster_new = factor(kmeans_299$cluster)
)

# Klaszterméretek
print(table(clusters_299$cluster_new))

# Normalizált órás profilok klaszterenként
profiles_long_299 <- as.data.frame(normalized_profiles_297) |>
  dplyr::mutate(
    homeid = hourly_profiles_296$homeid
  ) |>
  tidyr::pivot_longer(
    cols = -homeid,
    names_to = "profile_variable",
    values_to = "relative_consumption"
  ) |>
  dplyr::mutate(
    day_type = ifelse(
      grepl("^weekend", profile_variable),
      "Hétvége",
      "Hétköznap"
    ),
    hour = as.integer(
      sub(".*_hour_", "", profile_variable)
    )
  ) |>
  dplyr::left_join(clusters_299, by = "homeid") |>
  dplyr::group_by(cluster_new, day_type, hour) |>
  dplyr::summarise(
    mean_relative_consumption = mean(relative_consumption),
    .groups = "drop"
  )

ggplot2::ggplot(
  profiles_long_299,
  ggplot2::aes(
    x = hour,
    y = mean_relative_consumption,
    color = day_type
  )
) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::facet_wrap(~ cluster_new, ncol = 1) +
  ggplot2::scale_x_continuous(breaks = seq(0, 23, 2)) +
  ggplot2::labs(
    title = "Új klaszterek hétköznapi és hétvégi fogyasztási profiljai",
    x = "Óra",
    y = "Relatív fogyasztás (háztartási átlag = 1)",
    color = "Naptípus"
  ) +
  ggplot2::theme_minimal()







# 300. A három új klaszter profiljai évszakonként

seasonal_profiles_300 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime),
    hour = as.POSIXlt(datetime)$hour,
    season = ifelse(
      date < as.Date("2018-03-01"), "Tél", "Tavasz"
    ),
    day_type = ifelse(
      as.POSIXlt(date)$wday %in% c(0, 6),
      "Hétvége", "Hétköznap"
    )
  ) |>
  dplyr::left_join(clusters_299, by = "homeid") |>
  dplyr::group_by(homeid, cluster_new, season, day_type, hour) |>
  dplyr::summarise(
    mean_W = mean(electricity_W),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    data.frame(
      homeid = hourly_profiles_296$homeid,
      household_mean_W = household_means_297
    ),
    by = "homeid"
  ) |>
  dplyr::mutate(
    relative_consumption = mean_W / household_mean_W
  ) |>
  dplyr::group_by(cluster_new, season, day_type, hour) |>
  dplyr::summarise(
    mean_relative = mean(relative_consumption),
    .groups = "drop"
  )

ggplot2::ggplot(
  seasonal_profiles_300,
  ggplot2::aes(
    x = hour,
    y = mean_relative,
    color = day_type
  )
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::facet_grid(cluster_new ~ season) +
  ggplot2::scale_x_continuous(breaks = seq(0, 23, 3)) +
  ggplot2::labs(
    title = "Fogyasztási profilok klaszterenként és évszakonként",
    x = "Óra",
    y = "Relatív fogyasztás",
    color = "Naptípus"
  ) +
  ggplot2::theme_minimal()







# 301. Régi (6) és új (3) klaszterezés összehasonlítása

cluster_comparison_301 <- clusters_299 |>
  dplyr::left_join(
    cluster_info_292,
    by = "homeid"
  )

# Kereszttábla
comparison_table_301 <- table(
  Old_cluster = cluster_comparison_301$cluster_6,
  New_cluster = cluster_comparison_301$cluster_new
)

print(comparison_table_301)

# Soronkénti százalékok
print(round(prop.table(comparison_table_301, 1) * 100, 1))

# Klaszterezések egyezése
mclust::adjustedRandIndex(
  cluster_comparison_301$cluster_6,
  cluster_comparison_301$cluster_new
)




# 302. Tényleges fogyasztási szintek az új klaszterekben

cluster_consumption_302 <- data.frame(
  homeid = hourly_profiles_296$homeid,
  mean_electricity_W = household_means_297
) |>
  dplyr::left_join(clusters_299, by = "homeid")

cluster_consumption_302 |>
  dplyr::group_by(cluster_new) |>
  dplyr::summarise(
    households = dplyr::n(),
    mean_W = mean(mean_electricity_W),
    median_W = median(mean_electricity_W),
    sd_W = sd(mean_electricity_W),
    min_W = min(mean_electricity_W),
    max_W = max(mean_electricity_W),
    .groups = "drop"
  ) |>
  print(width = Inf)




# 303. Téli és tavaszi klaszterezés összehasonlítása

seasonal_matrix_303 <- electricity_hourly_246 |>
  dplyr::mutate(
    date = as.Date(datetime),
    season = ifelse(
      date < as.Date("2018-03-01"), "Tél", "Tavasz"
    ),
    hour = as.POSIXlt(datetime)$hour,
    day_type = ifelse(
      as.POSIXlt(date)$wday %in% c(0, 6),
      "weekend", "weekday"
    ),
    variable = paste0(
      day_type, "_hour_", sprintf("%02d", hour)
    )
  ) |>
  dplyr::group_by(homeid, season, variable) |>
  dplyr::summarise(
    mean_W = mean(electricity_W),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(
    names_from = variable,
    values_from = mean_W
  )

set.seed(123)

seasonal_clusters_303 <- seasonal_matrix_303 |>
  dplyr::group_by(season) |>
  dplyr::group_modify(~ {
    x <- as.matrix(dplyr::select(.x, -homeid))
    x <- sweep(x, 1, rowMeans(x), "/")
    
    km <- kmeans(
      x,
      centers = 3,
      nstart = 100,
      iter.max = 100
    )
    
    data.frame(
      homeid = .x$homeid,
      cluster = km$cluster
    )
  }) |>
  dplyr::ungroup() |>
  tidyr::pivot_wider(
    names_from = season,
    values_from = cluster
  )

# Egyezés a téli és tavaszi klaszterezés között
mclust::adjustedRandIndex(
  seasonal_clusters_303$Tél,
  seasonal_clusters_303$Tavasz
)

# Kereszttábla
table(
  Tél = seasonal_clusters_303$Tél,
  Tavasz = seasonal_clusters_303$Tavasz
)




#gyors mentés

savehistory("teljes_R_history.Rhistory")
save.image("teljes_elemzes.RData")
getwd()



getwd()

file.exists("teljes_R_history.Rhistory")
file.exists("teljes_elemzes.RData")

file.info(c("teljes_R_history.Rhistory",
            "teljes_elemzes.RData"))[, "size", drop = FALSE]







# A munkakörnyezet objektumainak áttekintése
objektumok <- ls(envir = .GlobalEnv)

# Objektumok neve, típusa és mérete
objektum_lista <- data.frame(
  nev = objektumok,
  tipus = sapply(objektumok, function(x) {
    paste(class(get(x, envir = .GlobalEnv)), collapse = ", ")
  }),
  meret_MB = round(sapply(objektumok, function(x) {
    as.numeric(object.size(get(x, envir = .GlobalEnv))) / 1024^2
  }), 3)
)

# A modellek és klaszterezési objektumok keresése
modell_nevek <- objektumok[sapply(objektumok, function(x) {
  obj <- get(x, envir = .GlobalEnv)
  inherits(obj, c("lm", "glm", "fixest", "kmeans", "hclust", "pam"))
})]

# Szöveges összefoglaló mentése
con <- file("klaszter_modellek_eredmenyek.txt", open = "wt")
sink(con)

cat("=== OBJEKTUMOK ===\n")
print(objektum_lista, row.names = FALSE)

cat("\n=== MODELLEK ===\n")
print(modell_nevek)

for (nev in modell_nevek) {
  cat("\n\n====================================\n")
  cat("MODELL:", nev, "\n")
  cat("====================================\n")
  
  obj <- get(nev, envir = .GlobalEnv)
  
  tryCatch({
    print(summary(obj))
  }, error = function(e) {
    cat("Nem sikerült kiolvasni:", conditionMessage(e), "\n")
  })
}

sink()
close(con)

cat("Elkészült: klaszter_modellek_eredmenyek.txt\n")





# Korábbi klaszterezési és statisztikai eredmények exportálása

eredmeny_nevek <- c(
  "silhouette_results",
  "multidomain_silhouette",
  "silhouette_results_298",
  "stability_167",
  "stability_188",
  "ari_168",
  "ari_169",
  "results_189",
  "pam_comparison_203",
  "reverse_summary_205",
  "reverse_summary_206",
  "reverse_survey_207",
  "cluster_sensitivity_231",
  "seasonal_means_233",
  "seasonal_paired_233",
  "seasonal_clusters_235",
  "correlation_comparison_250",
  "change_correlations_251",
  "slope_comparison_254",
  "coverage_comparison_283",
  "weekend_paired_291",
  "weekend_clusters_292",
  "pairwise_weekend_294",
  "silhouette_results_298",
  "cluster_comparison_301",
  "comparison_table_301",
  "cluster_consumption_302",
  "seasonal_clusters_303",
  "test_173",
  "test_177",
  "test_234",
  "test_236",
  "test_238",
  "chi2_191",
  "cramers_v_191",
  "hometype_test"
)

# Csak a valóban létező objektumokat exportáljuk
eredmeny_nevek <- unique(eredmeny_nevek)
eredmeny_nevek <- eredmeny_nevek[
  eredmeny_nevek %in% ls(envir = .GlobalEnv)
]

# Szöveges fájl készítése
con <- file(
  "klaszter_tovabbi_eredmenyek.txt",
  open = "wt"
)

sink(con)

for (nev in eredmeny_nevek) {
  cat("\n\n========================================\n")
  cat("OBJEKTUM:", nev, "\n")
  cat("========================================\n")
  
  obj <- get(nev, envir = .GlobalEnv)
  
  tryCatch({
    if (is.data.frame(obj)) {
      print(obj, n = Inf, width = Inf)
    } else {
      print(obj)
    }
  }, error = function(e) {
    cat("Hiba:", conditionMessage(e), "\n")
  })
}

sink()
close(con)

cat("Elkészült: klaszter_tovabbi_eredmenyek.txt\n")




# ============================================================
# 301. Érzékenységvizsgálat – a 75%-os és 90%-os
#      adatlefedettségi küszöb összehasonlítása
# ============================================================

# Cél:
# Megvizsgálni, hogyan változik a bevonható háztartások
# száma, ha a minimális téli adatlefedettséget
# 75%-ról 90%-ra emeljük.

# A korábban létrehozott minták háztartásszámainak
# összehasonlítása.

sample_comparison_301 <- data.frame(
  minta = c("75%-os lefedettség", "90%-os lefedettség"),
  haztartasok = c(
    nrow(winter_main_homes),
    nrow(winter_90_homes)
  )
)

# Eredmények megjelenítése
print(sample_comparison_301)



# ============================================================
# 302. Érzékenységvizsgálat – fogyasztási jellemzők
#      összehasonlítása a 75%-os és 90%-os mintában
# ============================================================

# Cél:
# Ellenőrizni, hogy a szigorúbb lefedettségi feltétel
# megváltoztatja-e a háztartások átlagos fogyasztását.

# A 90%-os mintába tartozó háztartások azonosítása
homes_90_302 <- winter_90_homes$homeid

# A két minta fogyasztási mutatóinak összehasonlítása
comparison_302 <- winter_electricity_home_stats %>%
  mutate(
    sample_90 = homeid %in% homes_90_302
  ) %>%
  group_by(sample_90) %>%
  summarise(
    n_homes = n(),
    mean_W = round(mean(mean_W, na.rm = TRUE), 1),
    median_W = round(median(mean_W, na.rm = TRUE), 1),
    .groups = "drop"
  )

# Eredmények megjelenítése
print(comparison_302)



# ============================================================
# 303. Érzékenységvizsgálat – klaszterezési bemeneti
#      változók ellenőrzése
# ============================================================

# Cél:
# Az eredeti hatklaszteres modell bemeneti adatainak
# azonosítása, hogy a 90%-os mintán ugyanazt a
# módszert tudjuk alkalmazni.

# A korábbi klaszterezési adatállomány oszlopai
print(names(electric_cluster_features_185))

# Az adatállomány méretének ellenőrzése
print(dim(electric_cluster_features_185))



# ============================================================
# 303. Érzékenységvizsgálat – a klaszterezési
#      bemeneti adatok azonosítása (javítva)
# ============================================================

# Cél:
# Ellenőrizni a korábbi fogyasztási profilokat és
# az eredeti hatklaszteres besorolást.

# A fogyasztási jellemzőket tartalmazó adatállomány
print(names(winter_cluster_features))
print(dim(winter_cluster_features))

# A korábbi hatklaszteres besorolás ellenőrzése
print(names(electric_cluster6_190))
print(dim(electric_cluster6_190))



# ============================================================
# 304. Érzékenységvizsgálat – hatklaszteres modell
#      újrafuttatása a 90%-os mintán
# ============================================================

# Cél:
# Ellenőrizni, hogy a szigorúbb adatlefedettségi
# feltétel mellett is hasonló klaszterek alakulnak-e ki.

# A korábbi bemeneti mátrixhoz tartozó háztartásazonosítók
homeids_304 <- winter_multidomain_features$homeid

# A 90%-os mintába tartozó háztartások kiválasztása
selected_304 <- homeids_304 %in% winter_90_homes$homeid

# Az eredeti 25 változós bemeneti mátrix szűrése
features_90_304 <- electricity_features_184[
  selected_304, , drop = FALSE
]

# A kiválasztott háztartások számának ellenőrzése
print(dim(features_90_304))

# Hatklaszteres k-means modell újrafuttatása
# Az eredeti modellhez hasonlóan 100 kezdőponttal
set.seed(123)

model_90_304 <- kmeans(
  features_90_304,
  centers = 6,
  nstart = 100
)

# A hat klaszter elemszámai
print(table(model_90_304$cluster))



# ============================================================
# 305. Érzékenységvizsgálat – klaszterbesorolások
#      egyezősége a 75%-os és 90%-os mintában
# ============================================================

# Cél:
# Megvizsgálni, hogy a 90%-os lefedettségi küszöb
# alkalmazása mennyire változtatja meg a közös
# háztartások klaszterbesorolását.

# Az új modell klaszterbesorolásainak rögzítése
clusters_90_305 <- data.frame(
  homeid = homeids_304[selected_304],
  cluster_90 = model_90_304$cluster
)

# Az eredeti és az új klaszterbesorolás összekapcsolása
comparison_305 <- electric_cluster6_190 %>%
  inner_join(clusters_90_305, by = "homeid")

# A közös háztartások számának ellenőrzése
print(nrow(comparison_305))

# Adjusted Rand Index kiszámítása
ari_305 <- mclust::adjustedRandIndex(
  comparison_305$cluster_6,
  comparison_305$cluster_90
)

# Az ARI értékének megjelenítése
print(round(ari_305, 3))

# Kereszttábla: a régi és az új klaszterek kapcsolata
print(table(
  Eredeti_klaszter = comparison_305$cluster_6,
  Uj_klaszter = comparison_305$cluster_90
))




# ============================================================
# 306. Érzékenységvizsgálat – a klaszterezés minősége
#      a 75%-os és 90%-os mintában
# ============================================================

# Cél:
# Összehasonlítani a hatklaszteres megoldás
# átlagos sziluettmutatóját a két mintában.

# Az eredeti 75%-os modell sziluettmutatója
silhouette_75_306 <- mean(
  cluster::silhouette(
    reference_189$cluster,
    dist(electricity_features_184)
  )[, "sil_width"]
)

# A 90%-os mintán újrafuttatott modell sziluettmutatója
silhouette_90_306 <- mean(
  cluster::silhouette(
    model_90_304$cluster,
    dist(features_90_304)
  )[, "sil_width"]
)

# Eredmények összehasonlítása
comparison_306 <- data.frame(
  minta = c("75%-os", "90%-os"),
  haztartasok = c(154, 118),
  silhouette = round(
    c(silhouette_75_306, silhouette_90_306),
    3
  )
)

print(comparison_306)




# ============================================================
# 307. Érzékenységvizsgálat – kétklaszteres modell
#      összehasonlítása a 75%-os és 90%-os mintában
# ============================================================

# Cél:
# Megvizsgálni, hogy a két fő fogyasztási csoport
# mennyire marad stabil a szigorúbb lefedettség mellett.

# Kétklaszteres modell a teljes, 75%-os mintán
set.seed(123)
model_75_307 <- kmeans(
  electricity_features_184,
  centers = 2,
  nstart = 100
)

# Kétklaszteres modell a 90%-os mintán
set.seed(123)
model_90_307 <- kmeans(
  features_90_304,
  centers = 2,
  nstart = 100
)

# Az eredeti modell besorolásainak leszűkítése
# ugyanarra a 118 háztartásra
original_clusters_307 <- model_75_307$cluster[selected_304]

# Klaszterbesorolások egyezősége
ari_307 <- mclust::adjustedRandIndex(
  original_clusters_307,
  model_90_307$cluster
)

# Eredmény megjelenítése
print(round(ari_307, 3))

# Kereszttábla
print(table(
  Eredeti = original_clusters_307,
  Uj = model_90_307$cluster
))





# ============================================================
# 308. LÉPÉS – A hiányzó klaszterezési eredmények exportálása
# ============================================================

# 1. Ellenőrizzük, hogy mindkét objektum rendelkezésre áll-e.
szukseges_objektumok <- c(
  "pam_comparison_203",
  "silhouette_results_298"
)

hianyzok <- szukseges_objektumok[
  !vapply(szukseges_objektumok, exists, logical(1),
          envir = .GlobalEnv)
]

if (length(hianyzok) > 0) {
  stop(
    "Hiányzó objektum(ok): ",
    paste(hianyzok, collapse = ", "),
    "\nElőbb töltsd be a teljes_elemzes.RData fájlt."
  )
}

# 2. Az objektumokat egyszerű data.frame formára alakítjuk.
# Ez segít elkerülni a korábbi kiíratási hibát.
pam_tabla_308 <- as.data.frame(pam_comparison_203)

hetvege_tabla_308 <- as.data.frame(silhouette_results_298)

# 3. Kiíratjuk a teljes táblázatokat az RStudio konzoljába.
cat("\n=== FORDÍTOTT KLASZTEREZÉS – PAM (203. lépés) ===\n")
print(pam_tabla_308, row.names = FALSE)

cat("\n=== HÉTKÖZNAPI–HÉTVÉGI KLASZTEREZÉS (298. lépés) ===\n")
print(hetvege_tabla_308, row.names = FALSE)

# 4. Elmentjük a két táblázatot egy közös TXT-fájlba.
# A fájl az aktuális munkakönyvtárba kerül.
kimenet_308 <- "klaszter_hianyzo_eredmenyek_308.txt"

con_308 <- file(kimenet_308, open = "wt", encoding = "UTF-8")

writeLines(
  "=== FORDÍTOTT KLASZTEREZÉS – PAM (203. lépés) ===",
  con_308
)

write.table(
  pam_tabla_308,
  file = con_308,
  sep = "\t",
  row.names = FALSE,
  quote = FALSE,
  na = "NA"
)

writeLines(
  "\n=== HÉTKÖZNAPI–HÉTVÉGI KLASZTEREZÉS (298. lépés) ===",
  con_308
)

write.table(
  hetvege_tabla_308,
  file = con_308,
  sep = "\t",
  row.names = FALSE,
  quote = FALSE,
  na = "NA"
)

close(con_308)

# 5. Ellenőrizzük, hová mentette a fájlt.
cat("\nAz eredmények mentési helye:\n")
cat(normalizePath(kimenet_308), "\n")




# ============================================================
# 309. Az A és B modell klasztereinek részletes jellemzése
# ============================================================

library(dplyr)
library(tidyr)

# Ugyanazokkal a beállításokkal újraillesztjük a modelleket,
# amelyeket a 42. lépésben használtunk.

set.seed(123)
model_A3_309 <- kmeans(cluster_A, centers = 3, nstart = 50)

set.seed(123)
model_B2_309 <- kmeans(cluster_B, centers = 2, nstart = 50)

# Klaszterenkénti elemszám, átlagfogyasztás, ingadozás,
# valamint hétvégi/hétköznapi fogyasztási arány.
summarise_clusters_309 <- function(cluster_labels, model_name) {
  
  winter_cluster_features %>%
    mutate(
      cluster = factor(cluster_labels),
      model = model_name
    ) %>%
    group_by(model, cluster) %>%
    summarise(
      n = n(),
      mean_W = round(mean(mean_W, na.rm = TRUE), 1),
      median_W = round(median(mean_W, na.rm = TRUE), 1),
      mean_cv = round(mean(cv_W, na.rm = TRUE), 3),
      weekend_weekday_ratio = round(
        mean(weekend_weekday_ratio, na.rm = TRUE), 3
      ),
      .groups = "drop"
    )
}

cluster_summary_309 <- bind_rows(
  summarise_clusters_309(model_A3_309$cluster, "A – 3 klaszter"),
  summarise_clusters_309(model_B2_309$cluster, "B – 2 klaszter")
)

print(cluster_summary_309, n = Inf)

# A normalizált órás fogyasztási profilok klaszterátlagai.
profile_summary_309 <- bind_rows(
  winter_cluster_features %>%
    mutate(
      cluster = factor(model_A3_309$cluster),
      model = "A – 3 klaszter"
    ),
  winter_cluster_features %>%
    mutate(
      cluster = factor(model_B2_309$cluster),
      model = "B – 2 klaszter"
    )
) %>%
  group_by(model, cluster) %>%
  summarise(
    across(starts_with("hour_"), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = starts_with("hour_"),
    names_to = "hour",
    values_to = "relative_consumption"
  )

# A teljes eredményt szöveges fájlba mentjük.
sink("AB_klaszter_eredmenyek_309.txt")
print(cluster_summary_309, n = Inf)
print(profile_summary_309, n = Inf)
sink()





# ============================================================
# 310. A modell – három klaszter napi fogyasztási profilja
# ============================================================

library(dplyr)
library(ggplot2)

# Csak az A modell adatait használjuk
plot_A_310 <- profile_summary_309 %>%
  filter(model == "A – 3 klaszter") %>%
  mutate(
    hour = as.integer(sub("hour_", "", hour)),
    cluster = factor(
      cluster,
      levels = c("1", "2", "3"),
      labels = c(
        "1. klaszter (n = 37)",
        "2. klaszter (n = 100)",
        "3. klaszter (n = 17)"
      )
    )
  )

# Ábra elkészítése
figure_A_310 <- ggplot(
  plot_A_310,
  aes(
    x = hour,
    y = relative_consumption,
    color = cluster
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey65"
  ) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(
    breaks = seq(0, 23, 2),
    limits = c(0, 23)
  ) +
  labs(
    title = "Az A modell klasztereinek napi fogyasztási profilja",
    subtitle = "Téli időszak, 154 háztartás",
    x = "Napszak (óra)",
    y = "Relatív villamosenergia-fogyasztás",
    color = "Klaszter",
    caption = "A háztartások napi átlagfogyasztása = 1"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# Ábra megjelenítése
print(figure_A_310)

# Mentés a szakdolgozathoz, nagy felbontásban
ggsave(
  filename = "A_modell_napi_fogyasztasi_profil.png",
  plot = figure_A_310,
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)



# ============================================================
# 312. A és B modell – klaszterek leíró statisztikái
# ============================================================

library(dplyr)
library(knitr)

table_AB_312 <- cluster_summary_309 %>%
  mutate(
    model = recode(
      model,
      "A – 3 klaszter" = "A modell",
      "B – 2 klaszter" = "B modell"
    )
  ) %>%
  rename(
    Modell = model,
    Klaszter = cluster,
    Elemszám = n,
    `Átlagfogyasztás (W)` = mean_W,
    `Mediánfogyasztás (W)` = median_W,
    `Variációs együttható` = mean_cv,
    `Hétvégi/hétköznapi arány` = weekend_weekday_ratio
  )

knitr::kable(
  table_AB_312,
  digits = 2,
  caption = "Az A és B modell klasztereinek leíró statisztikái"
)

# CSV-exportálás, ha később Wordben szeretnéd formázni
write.csv2(
  table_AB_312,
  "AB_modell_klaszter_summary.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)





# ============================================================
# 313. A és B modell – átlag és medián helyes számítása
# ============================================================

library(dplyr)

# Az eredeti háztartási fogyasztási változót használjuk.
# Az új összesítő változók eltérő nevet kapnak.

summary_corrected_313 <- bind_rows(
  winter_cluster_features %>%
    mutate(
      model = "A modell",
      cluster = factor(model_A3_309$cluster)
    ),
  winter_cluster_features %>%
    mutate(
      model = "B modell",
      cluster = factor(model_B2_309$cluster)
    )
) %>%
  group_by(model, cluster) %>%
  summarise(
    n = n(),
    avg_consumption_W = round(mean(mean_W, na.rm = TRUE), 1),
    median_consumption_W = round(median(mean_W, na.rm = TRUE), 1),
    avg_cv = round(mean(cv_W, na.rm = TRUE), 3),
    avg_weekend_ratio = round(
      mean(weekend_weekday_ratio, na.rm = TRUE), 3
    ),
    .groups = "drop"
  )

print(summary_corrected_313, n = Inf)

# Javított táblázat exportálása
write.csv2(
  summary_corrected_313,
  "AB_modell_javitott_summary_313.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)




# ============================================================
# 314. B modell – napi fogyasztási profilok ábrázolása
# ============================================================

library(dplyr)
library(ggplot2)

# A korábban kiszámított órás profilok kiválasztása
plot_B_314 <- profile_summary_309 %>%
  filter(model == "B – 2 klaszter") %>%
  mutate(
    hour = as.integer(sub("hour_", "", hour)),
    cluster = factor(
      cluster,
      levels = c("1", "2"),
      labels = c(
        "1. klaszter (n = 53)",
        "2. klaszter (n = 101)"
      )
    )
  )

# Ábra elkészítése
figure_B_314 <- ggplot(
  plot_B_314,
  aes(
    x = hour,
    y = relative_consumption,
    color = cluster
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey65"
  ) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(
    breaks = seq(0, 23, 2),
    limits = c(0, 23)
  ) +
  scale_y_continuous(limits = c(0, 2.2)) +
  labs(
    title = "A B modell klasztereinek napi fogyasztási profilja",
    subtitle = "Téli időszak, 154 háztartás",
    x = "Óra",
    y = "Relatív villamosenergia-fogyasztás",
    color = "Klaszter",
    caption = "A háztartások napi átlagfogyasztása = 1"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(figure_B_314)

# Mentés a szakdolgozathoz
ggsave(
  "B_modell_napi_fogyasztasi_profil.png",
  plot = figure_B_314,
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)




# ============================================================
# 315. C modell – sziluettértékek
# ============================================================

library(ggplot2)

figure_C_sil_315 <- ggplot(
  multidomain_silhouette,
  aes(x = k, y = silhouette)
) +
  geom_line(linewidth = 1, color = "#2878A0") +
  geom_point(size = 3, color = "#2878A0") +
  geom_text(
    aes(label = sprintf("%.3f", silhouette)),
    vjust = -0.8,
    size = 3.5
  ) +
  scale_x_continuous(breaks = 2:8) +
  scale_y_continuous(limits = c(0, 0.30)) +
  labs(
    title = "A C modell átlagos sziluettértékei",
    subtitle = "Fogyasztási és beltéri környezeti jellemzők",
    x = "Klaszterek száma",
    y = "Átlagos sziluettérték"
  ) +
  theme_minimal(base_size = 12)

print(figure_C_sil_315)

ggsave(
  "C_modell_sziluett.png",
  figure_C_sil_315,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)





# ============================================================
# 316. C modell – négy klaszter fogyasztási profilja
# ============================================================

library(dplyr)
library(ggplot2)

# A korábban kiszámított órás profilok
plot_C_316 <- cluster_C4_profiles %>%
  mutate(
    cluster_4 = factor(
      cluster_4,
      levels = c("1", "2", "3", "4"),
      labels = c(
        "1. klaszter (n = 17)",
        "2. klaszter (n = 60)",
        "3. klaszter (n = 41)",
        "4. klaszter (n = 36)"
      )
    )
  )

# Abszolút fogyasztási profil
figure_C_W_316 <- ggplot(
  plot_C_316,
  aes(x = hour, y = mean_W, color = cluster_4)
) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "A C modell négy klaszterének napi fogyasztása",
    subtitle = "Téli időszak, 154 háztartás",
    x = "Óra",
    y = "Átlagos villamos teljesítmény (W)",
    color = "Klaszter"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(figure_C_W_316)

ggsave(
  "C_modell_4_klaszter_W.png",
  figure_C_W_316,
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)

# Normalizált fogyasztási profil
plot_C_normalized_316 <- plot_C_316 %>%
  group_by(cluster_4) %>%
  mutate(
    relative_W = mean_W / mean(mean_W, na.rm = TRUE)
  ) %>%
  ungroup()

figure_C_relative_316 <- ggplot(
  plot_C_normalized_316,
  aes(x = hour, y = relative_W, color = cluster_4)
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey65"
  ) +
  geom_line(linewidth = 1.1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "A C modell négy klaszterének relatív napi profilja",
    subtitle = "Téli időszak, 154 háztartás",
    x = "Óra",
    y = "Relatív villamosenergia-fogyasztás",
    color = "Klaszter",
    caption = "Az adott klaszter napi átlagfogyasztása = 1"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(figure_C_relative_316)

ggsave(
  "C_modell_4_klaszter_normalizalt.png",
  figure_C_relative_316,
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)






# ============================================================
# 317. C modell – klaszterenkénti átlagos belső hőmérséklet
# ============================================================

library(ggplot2)
library(dplyr)

# A korábban kiszámított klaszterátlagok
temperature_C_317 <- data.frame(
  cluster = factor(
    c("1. klaszter", "2. klaszter",
      "3. klaszter", "4. klaszter"),
    levels = c("1. klaszter", "2. klaszter",
               "3. klaszter", "4. klaszter")
  ),
  mean_temperature = c(15.4, 18.1, 18.6, 21.1),
  n = c(17, 60, 41, 36)
)

# Oszlopdiagram
figure_C_temperature_317 <- ggplot(
  temperature_C_317,
  aes(x = cluster, y = mean_temperature, fill = cluster)
) +
  geom_col(width = 0.65, show.legend = FALSE) +
  
  # 18 °C-os referencia
  geom_hline(
    yintercept = 18,
    linetype = "dashed",
    color = "grey35",
    linewidth = 0.8
  ) +
  
  # Értékek feltüntetése az oszlopok felett
  geom_text(
    aes(label = paste0(
      format(mean_temperature, decimal.mark = ",",
             nsmall = 1), " °C"
    )),
    vjust = -0.5,
    size = 4
  ) +
  
  scale_y_continuous(
    limits = c(0, 24),
    breaks = seq(0, 24, 3)
  ) +
  
  labs(
    title = "A C modell négy klaszterének belső hőmérséklete",
    subtitle = "Téli időszak, 154 háztartás",
    x = "Klaszter",
    y = "Átlagos belső hőmérséklet (°C)",
    caption = "Szaggatott vonal: 18 °C-os referenciaérték"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(figure_C_temperature_317)

# Mentés szakdolgozathoz
ggsave(
  "C_modell_4_klaszter_homerseklet.png",
  plot = figure_C_temperature_317,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)






# ============================================================
# 318. C modell – négyklaszteres stabilitás és célfüggvény
# ============================================================

library(dplyr)
library(ggplot2)
library(mclust)

# Ellenőrizzük a korábbi C modell objektumait
print(names(cluster_multidomain))
print(class(cluster_C4))

# Ugyanaz a bemeneti mátrix, amelyet a C modellhez használtunk.
# Ha a korábbi objektumban más néven szerepel, ezt ellenőrizzük.
X_C_318 <- cluster_multidomain

# Referencia: a korábban kiválasztott 4 klaszteres megoldás
reference_C4_318 <- cluster_C4$cluster

stopifnot(
  is.matrix(X_C_318) || is.data.frame(X_C_318),
  is.numeric(as.matrix(X_C_318)),
  nrow(X_C_318) == length(reference_C4_318),
  nrow(X_C_318) == 154,
  ncol(X_C_318) == 27
)

X_C_318 <- as.matrix(X_C_318)

# A referencia célfüggvényértéke
reference_wss_318 <- sum(
  vapply(
    split(seq_len(nrow(X_C_318)), reference_C4_318),
    function(idx) {
      group <- X_C_318[idx, , drop = FALSE]
      sum(sweep(group, 2, colMeans(group), "-")^2)
    },
    numeric(1)
  )
)

# 100 különböző véletlen kezdőpont
set.seed(318)

results_C_318 <- lapply(seq_len(100), function(i) {
  
  fit <- kmeans(
    X_C_318,
    centers = 4,
    nstart = 1,
    algorithm = "Hartigan-Wong"
  )
  
  data.frame(
    run = i,
    ARI = adjustedRandIndex(
      reference_C4_318,
      fit$cluster
    ),
    WSS = fit$tot.withinss
  )
}) |>
  bind_rows() |>
  mutate(
    WSS_difference_pct =
      100 * (WSS / reference_wss_318 - 1)
  )

# Összefoglaló
print(
  results_C_318 |>
    summarise(
      reference_WSS = reference_wss_318,
      best_WSS = min(WSS),
      median_WSS = median(WSS),
      worst_WSS = max(WSS),
      median_ARI = median(ARI),
      minimum_ARI = min(ARI),
      runs_ARI_below_05 = sum(ARI < 0.5)
    )
)

# A leginkább eltérő klaszterbesorolások
print(
  results_C_318 |>
    arrange(ARI) |>
    head(10)
)

# ARI és célfüggvény kapcsolata
figure_C_318 <- ggplot(
  results_C_318,
  aes(x = WSS_difference_pct, y = ARI)
) +
  geom_point(
    alpha = 0.7,
    size = 2.5,
    color = "#377EB8"
  ) +
  geom_hline(
    yintercept = 0.8,
    linetype = "dashed",
    color = "grey55"
  ) +
  labs(
    title = "A C modell négyklaszteres megoldásának stabilitása",
    subtitle = "100 futtatás különböző kezdőpontokból",
    x = "Célfüggvény eltérése a referenciaértéktől (%)",
    y = "Korrigált Rand-index (ARI)"
  ) +
  theme_minimal(base_size = 12)

print(figure_C_318)

ggsave(
  "C_modell_4_klaszter_stabilitas_WSS_ARI.png",
  plot = figure_C_318,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)







# ============================================================
# 319. C modell – háttérváltozók feltérképezése
# ============================================================

library(dplyr)

# A C modell háztartásai
cat("C modell klaszterei:\n")
print(table(cluster_C4$cluster))

cat("\nA téli háztartási összesítő változói:\n")
print(names(winter_household_summary))

# Keressük meg a munkakörnyezetben azokat a táblákat,
# amelyek survey-, lakhatási vagy egyéb háttéradatokat
# tartalmazhatnak.

all_objects_319 <- ls(envir = .GlobalEnv)

candidate_names_319 <- all_objects_319[
  grepl(
    "survey|household|income|housing|home|metadata|meta|property|demog|winter|cluster",
    all_objects_319,
    ignore.case = TRUE
  )
]

candidate_tables_319 <- lapply(
  candidate_names_319,
  function(nm) get(nm, envir = .GlobalEnv)
)

names(candidate_tables_319) <- candidate_names_319

inventory_319 <- bind_rows(
  lapply(names(candidate_tables_319), function(nm) {
    obj <- candidate_tables_319[[nm]]
    
    if (!is.data.frame(obj) && !is.matrix(obj)) {
      return(NULL)
    }
    
    data.frame(
      object = nm,
      rows = nrow(obj),
      columns = ncol(obj),
      variables = paste(
        head(colnames(obj), 12),
        collapse = ", "
      )
    )
  })
)

cat("\nLehetséges háttéradat-táblák:\n")
print(inventory_319, n = Inf, width = Inf)

# Kulcsszavak alapján releváns változók keresése
keywords_319 <- paste(
  c(
    "income", "equiv", "salary", "earn",
    "resident", "occup", "person", "adult", "child",
    "home", "house", "building", "dwelling", "property",
    "tenure", "rent", "owner",
    "afford", "comfort", "warm", "cold",
    "heat", "fuel", "energy", "bill",
    "insulat", "age", "year", "type",
    "weekend", "weekday", "weather", "outdoor"
  ),
  collapse = "|"
)

relevant_variables_319 <- bind_rows(
  lapply(names(candidate_tables_319), function(nm) {
    obj <- candidate_tables_319[[nm]]
    
    if (!is.data.frame(obj) && !is.matrix(obj)) {
      return(NULL)
    }
    
    selected <- names(obj)[
      grepl(keywords_319, names(obj), ignore.case = TRUE)
    ]
    
    if (length(selected) == 0) {
      return(NULL)
    }
    
    data.frame(
      object = nm,
      variable = selected
    )
  })
)

cat("\nLehetséges háttérváltozók:\n")
print(relevant_variables_319, n = Inf)

# Eredmények mentése
write.csv(
  inventory_319,
  "C_modell_hatteradat_tabla_lista_319.csv",
  row.names = FALSE
)

write.csv(
  relevant_variables_319,
  "C_modell_hattervaltozok_319.csv",
  row.names = FALSE
)




# 319. lépés – a táblázatok megjelenítésének javítása

cat("\n=== HÁTTÉRADAT-TÁBLÁK ===\n")
print(as.data.frame(inventory_319), row.names = FALSE)

cat("\n=== RELEVÁNS HÁTTÉRVÁLTOZÓK ===\n")
print(as.data.frame(relevant_variables_319), row.names = FALSE)








# ============================================================
# 320. C modell – háttéradatok ellenőrzése
# ============================================================

library(dplyr)

# 1. A C modellhez kapcsolt háttéradatok
cat("\n=== C MODELL HÁTTÉRVÁLTOZÓI ===\n")
print(names(cluster_C4_metadata))

# 2. Klaszterek elemszáma
cat("\n=== KLASZTEREK ===\n")
print(table(cluster_C4_metadata$cluster_4))

# 3. Egyedi háztartások ellenőrzése
cat("\n=== HÁZTARTÁSOK ===\n")
cat("Sorok:", nrow(cluster_C4_metadata), "\n")
cat("Egyedi homeid:", n_distinct(cluster_C4_metadata$homeid), "\n")

# 4. Változótípusok és hiányzó értékek
quality_C_320 <- data.frame(
  variable = names(cluster_C4_metadata),
  type = sapply(cluster_C4_metadata, function(x) class(x)[1]),
  non_missing = sapply(
    cluster_C4_metadata,
    function(x) sum(!is.na(x))
  ),
  missing = sapply(
    cluster_C4_metadata,
    function(x) sum(is.na(x))
  )
)

cat("\n=== VÁLTOZÓK LEFEDETTSÉGE ===\n")
print(quality_C_320, row.names = FALSE)

# 5. A survey-adatok háztartási lefedettsége
survey_coverage_C_320 <- data.frame(
  dataset = c(
    "survey_household",
    "survey_responses",
    "home_metadata",
    "winter_weekday_weekend"
  ),
  households = c(
    n_distinct(survey_household$homeid),
    n_distinct(survey_responses$homeid),
    n_distinct(home_metadata$homeid),
    n_distinct(winter_weekday_weekend$homeid)
  ),
  matching_C_households = c(
    sum(unique(survey_household$homeid) %in%
          cluster_C4_metadata$homeid),
    sum(unique(survey_responses$homeid) %in%
          cluster_C4_metadata$homeid),
    sum(unique(home_metadata$homeid) %in%
          cluster_C4_metadata$homeid),
    sum(unique(winter_weekday_weekend$homeid) %in%
          cluster_C4_metadata$homeid)
  )
)

cat("\n=== SURVEY ÉS EGYÉB ADATOK LEFEDETTSÉGE ===\n")
print(survey_coverage_C_320, row.names = FALSE)

# 6. Eredmények mentése
write.csv2(
  quality_C_320,
  "C_modell_valtozok_lefedettsege_320.csv",
  row.names = FALSE
)

write.csv2(
  survey_coverage_C_320,
  "C_modell_survey_lefedettseg_320.csv",
  row.names = FALSE
)







# ============================================================
# 321. C modell – survey-adatok és hiányértékek ellenőrzése
# ============================================================

library(dplyr)

# 1. A survey azonosítóinak típusa és néhány példa
cat("\n=== SURVEY AZONOSÍTÓK ===\n")

cat("C modell homeid típusa:\n")
print(class(cluster_C4_metadata$homeid))

cat("Survey homeid típusa:\n")
print(class(survey_responses$homeid))

cat("C modell homeid példák:\n")
print(head(cluster_C4_metadata$homeid, 10))

cat("Survey homeid példák:\n")
print(head(survey_responses$homeid, 10))

# 2. Egyezés karakteres formátumra alakítás után
cat("\n=== AZONOSÍTÓK EGYEZÉSE ===\n")

c_ids_321 <- trimws(as.character(cluster_C4_metadata$homeid))
survey_ids_321 <- trimws(as.character(survey_responses$homeid))

cat(
  "Egyező háztartások:",
  sum(unique(c_ids_321) %in% unique(survey_ids_321)),
  "\n"
)

# 3. A jövedelmi változó tényleges értékei
cat("\n=== EKVIVALENS JÖVEDELEM ===\n")
print(
  sort(
    table(
      cluster_C4_metadata$equivalised_income,
      useNA = "ifany"
    ),
    decreasing = TRUE
  )
)

# 4. Jövedelmi kategóriák
cat("\n=== JÖVEDELMI KATEGÓRIÁK ===\n")
print(
  table(
    cluster_C4_metadata$income_band,
    useNA = "ifany"
  )
)

# 5. Lakástípusok
cat("\n=== LAKÁSTÍPUSOK ===\n")
print(
  table(
    cluster_C4_metadata$hometype,
    useNA = "ifany"
  )
)

# 6. Építési időszakok
cat("\n=== ÉPÍTÉSI IDŐSZAKOK ===\n")
print(
  table(
    cluster_C4_metadata$build_era_group,
    useNA = "ifany"
  )
)

# 7. Survey-kérdések értékei
cat("\n=== ENERGIA MEGFIZETHETŐSÉGE ===\n")
print(table(
  survey_household$affordability,
  useNA = "ifany"
))

cat("\n=== HŐKOMFORT ===\n")
print(table(
  survey_household$comfort,
  useNA = "ifany"
))





# ============================================================
# 322. C modell – társadalmi-gazdasági háttérváltozók
# ============================================================

library(dplyr)

C_social_322 <- cluster_C4_metadata %>%
  mutate(
    cluster_4 = factor(cluster_4),
    equivalised_income = na_if(
      equivalised_income, "missing"
    ),
    residents_clean = as.numeric(residents_clean)
  )

# 1. Jövedelmi kategóriák klaszterenként
cat("\n=== EKVIVALENS JÖVEDELEM ===\n")

income_counts_322 <- table(
  C_social_322$cluster_4,
  C_social_322$equivalised_income
)

print(income_counts_322)
print(round(prop.table(income_counts_322, 1) * 100, 1))

# Fisher-próba
income_test_322 <- fisher.test(income_counts_322)
print(income_test_322)

# 2. Háztartáslétszám klaszterenként
cat("\n=== HÁZTARTÁSLÉTSZÁM ===\n")

residents_summary_322 <- C_social_322 %>%
  group_by(cluster_4) %>%
  summarise(
    n = sum(!is.na(residents_clean)),
    mean = mean(residents_clean, na.rm = TRUE),
    median = median(residents_clean, na.rm = TRUE),
    sd = sd(residents_clean, na.rm = TRUE),
    .groups = "drop"
  )

print(residents_summary_322)

residents_test_322 <- kruskal.test(
  residents_clean ~ cluster_4,
  data = C_social_322
)

print(residents_test_322)

# 3. Lakástípus klaszterenként
cat("\n=== LAKÁSTÍPUS ===\n")

hometype_counts_322 <- table(
  C_social_322$cluster_4,
  C_social_322$hometype
)

print(hometype_counts_322)
print(round(prop.table(hometype_counts_322, 1) * 100, 1))

hometype_test_322 <- fisher.test(hometype_counts_322)
print(hometype_test_322)

# 4. Eredmények mentése
write.csv2(
  as.data.frame(income_counts_322),
  "C_modell_jovedelem_322.csv",
  row.names = FALSE
)

write.csv2(
  residents_summary_322,
  "C_modell_haztartasletszam_322.csv",
  row.names = FALSE
)

write.csv2(
  as.data.frame(hometype_counts_322),
  "C_modell_lakastipus_322.csv",
  row.names = FALSE
)






# ============================================================
# 323. C modell – hatásnagyságok, páronkénti próbák,
#      építési időszak
# ============================================================

library(dplyr)

# 1. Háztartáslétszám: páronkénti összehasonlítás
cat("\n=== HÁZTARTÁSLÉTSZÁM: PÁRONKÉNTI PRÓBÁK ===\n")

residents_pairs_323 <- pairwise.wilcox.test(
  C_social_322$residents_clean,
  C_social_322$cluster_4,
  p.adjust.method = "holm",
  exact = FALSE
)

print(residents_pairs_323)

# 2. Háztartáslétszám: epsilon-négyzet
n_323 <- sum(!is.na(C_social_322$residents_clean))
k_323 <- nlevels(C_social_322$cluster_4)
H_323 <- as.numeric(residents_test_322$statistic)

epsilon2_323 <- max(
  0,
  (H_323 - k_323 + 1) / (n_323 - k_323)
)

cat("\nKruskal–Wallis epsilon-négyzet:",
    round(epsilon2_323, 3), "\n")

# 3. Lakástípus: Cramér-féle V
cat("\n=== LAKÁSTÍPUS: HATÁSNAGYSÁG ===\n")

chi_hometype_323 <- suppressWarnings(
  chisq.test(hometype_counts_322, correct = FALSE)
)

n_hometype_323 <- sum(hometype_counts_322)

cramers_v_323 <- sqrt(
  as.numeric(chi_hometype_323$statistic) /
    (n_hometype_323 *
       min(nrow(hometype_counts_322) - 1,
           ncol(hometype_counts_322) - 1))
)

cat("Cramér-féle V:", round(cramers_v_323, 3), "\n")

# 4. Építési időszak: klaszterenkénti megoszlás
cat("\n=== ÉPÍTÉSI IDŐSZAK ===\n")

build_counts_323 <- table(
  C_social_322$cluster_4,
  C_social_322$build_era_group
)

print(build_counts_323)

cat("\nSzázalékos megoszlás klaszterenként:\n")
print(round(prop.table(build_counts_323, 1) * 100, 1))

# 5. Építési időszak: Fisher-próba
set.seed(323)

build_test_323 <- fisher.test(
  build_counts_323,
  simulate.p.value = TRUE,
  B = 100000
)

print(build_test_323)

# 6. Építési időszak: Cramér-féle V
chi_build_323 <- suppressWarnings(
  chisq.test(build_counts_323, correct = FALSE)
)

cramers_v_build_323 <- sqrt(
  as.numeric(chi_build_323$statistic) /
    (sum(build_counts_323) *
       min(nrow(build_counts_323) - 1,
           ncol(build_counts_323) - 1))
)

cat("Építési időszak – Cramér-féle V:",
    round(cramers_v_build_323, 3), "\n")

# 7. Mentés
write.csv2(
  as.data.frame(build_counts_323),
  "C_modell_epitesi_idoszak_323.csv",
  row.names = FALSE
)




# ============================================================
# 324. C modell – energia megfizethetősége és hőkomfort
# ============================================================

library(dplyr)

# 1. Survey-adatok összekapcsolása homeid alapján
C_survey_324 <- C_social_322 %>%
  left_join(
    survey_household %>%
      select(homeid, affordability, comfort),
    by = "homeid"
  )

# 2. Ellenőrzés
cat("\n=== ADATOK ELLENŐRZÉSE ===\n")
cat("Sorok:", nrow(C_survey_324), "\n")
cat("Egyedi háztartások:",
    n_distinct(C_survey_324$homeid), "\n")

# 3. Megfizethetőség klaszterenként
cat("\n=== ENERGIA MEGFIZETHETŐSÉGE ===\n")

afford_summary_324 <- C_survey_324 %>%
  group_by(cluster_4) %>%
  summarise(
    n = sum(!is.na(affordability)),
    mean = mean(affordability, na.rm = TRUE),
    median = median(affordability, na.rm = TRUE),
    sd = sd(affordability, na.rm = TRUE),
    .groups = "drop"
  )

print(afford_summary_324)

afford_test_324 <- kruskal.test(
  affordability ~ cluster_4,
  data = C_survey_324
)

print(afford_test_324)

# 4. Hőkomfort klaszterenként
cat("\n=== SZUBJEKTÍV HŐKOMFORT ===\n")

comfort_summary_324 <- C_survey_324 %>%
  group_by(cluster_4) %>%
  summarise(
    n = sum(!is.na(comfort)),
    mean = mean(comfort, na.rm = TRUE),
    median = median(comfort, na.rm = TRUE),
    sd = sd(comfort, na.rm = TRUE),
    .groups = "drop"
  )

print(comfort_summary_324)

comfort_test_324 <- kruskal.test(
  comfort ~ cluster_4,
  data = C_survey_324
)

print(comfort_test_324)

# 5. Mentés
write.csv2(
  afford_summary_324,
  "C_modell_megfizethetoseg_324.csv",
  row.names = FALSE
)

write.csv2(
  comfort_summary_324,
  "C_modell_hokomfort_324.csv",
  row.names = FALSE
)






# ============================================================
# 325. C modell – megfizethetőség részletes vizsgálata
# ============================================================

library(dplyr)

# 1. Páronkénti összehasonlítás Holm-korrekcióval
cat("\n=== MEGFIZETHETŐSÉG: KLASZTERPÁROK ===\n")

afford_pairs_325 <- pairwise.wilcox.test(
  C_survey_324$affordability,
  C_survey_324$cluster_4,
  p.adjust.method = "holm",
  exact = FALSE
)

print(afford_pairs_325)

# 2. Hatásnagyság: epsilon-négyzet
n_afford_325 <- sum(!is.na(C_survey_324$affordability))
k_afford_325 <- nlevels(C_survey_324$cluster_4)
H_afford_325 <- as.numeric(afford_test_324$statistic)

epsilon2_afford_325 <- max(
  0,
  (H_afford_325 - k_afford_325 + 1) /
    (n_afford_325 - k_afford_325)
)

cat("\nMegfizethetőség – epsilon-négyzet:",
    round(epsilon2_afford_325, 3), "\n")

# 3. A válaszok eloszlása klaszterenként
cat("\n=== MEGFIZETHETŐSÉG: VÁLASZELOSZLÁS ===\n")

afford_distribution_325 <- table(
  C_survey_324$cluster_4,
  C_survey_324$affordability,
  useNA = "ifany"
)

print(afford_distribution_325)

# 4. Survey-kérdések megfogalmazásának keresése
cat("\n=== RELEVÁNS KÉRDÉSEK ===\n")

question_columns_325 <- names(survey_questions)[
  grepl("wording|question|response",
        names(survey_questions),
        ignore.case = TRUE)
]

question_text_325 <- apply(
  survey_questions[, question_columns_325, drop = FALSE],
  1,
  function(x) paste(x, collapse = " | ")
)

matches_325 <- grepl(
  "afford|comfort|financ|pay|warm|heat|energy",
  question_text_325,
  ignore.case = TRUE
)

print(
  survey_questions[matches_325, , drop = FALSE],
  row.names = FALSE
)

# 5. A már előállított survey-változók
#    kódolásának ellenőrzése
cat("\n=== SURVEY-VÁLTOZÓK TÍPUSA ===\n")

str(survey_household)







# 325. lépés kiegészítése – eredeti kérdésszövegek

survey_questions %>%
  filter(questionid %in% c(
    "affordable_energy_4b",
    "comfortable_temp_1e"
  )) %>%
  select(
    questionid,
    contains("wording")
  ) %>%
  print(width = Inf)




# ============================================================
# 326. C modell – háztartáslétszám ábrázolása
# ============================================================

library(dplyr)
library(ggplot2)

plot_residents_326 <- C_social_322 %>%
  filter(!is.na(residents_clean)) %>%
  mutate(
    cluster_4 = factor(
      cluster_4,
      levels = c("1", "2", "3", "4"),
      labels = c(
        "1. klaszter",
        "2. klaszter",
        "3. klaszter",
        "4. klaszter"
      )
    )
  )

p_residents_326 <- ggplot(
  plot_residents_326,
  aes(x = cluster_4, y = residents_clean, fill = cluster_4)
) +
  geom_boxplot(
    width = 0.55,
    alpha = 0.75,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.12,
    alpha = 0.45,
    size = 1.7
  ) +
  scale_y_continuous(
    breaks = seq(0, 10, 1)
  ) +
  scale_fill_manual(
    values = c(
      "#4472C4",
      "#ED7D31",
      "#70AD47",
      "#8064A2"
    )
  ) +
  labs(
    title = "A háztartáslétszám megoszlása a C modell klasztereiben",
    subtitle = "Kruskal–Wallis-próba: p < 0,001",
    x = "Klaszter",
    y = "Háztartáslétszám (fő)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_residents_326)

ggsave(
  "C_modell_haztartasletszam_326.png",
  plot = p_residents_326,
  width = 9,
  height = 6,
  dpi = 300
)






# ============================================================
# 326. lépés – Egyszerű háztartáslétszám-oszlopdiagram
# ============================================================

library(ggplot2)
library(dplyr)

plot_residents_simple <- residents_summary_322 %>%
  mutate(
    cluster = paste0(cluster_4, ". klaszter")
  )

p_residents_simple <- ggplot(
  plot_residents_simple,
  aes(x = cluster, y = mean)
) +
  geom_col(
    fill = "#4472C4",
    width = 0.55
  ) +
  geom_text(
    aes(label = sprintf("%.2f", mean)),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_y_continuous(
    limits = c(0, 3.6),
    breaks = 0:3,
    expand = c(0, 0)
  ) +
  labs(
    title = "Átlagos háztartáslétszám a C modell klasztereiben",
    subtitle = "Kruskal–Wallis-próba: p < 0,001",
    x = "Klaszter",
    y = "Átlagos háztartáslétszám (fő)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_residents_simple)

ggsave(
  "C_modell_haztartasletszam_egyszeru.png",
  plot = p_residents_simple,
  width = 8,
  height = 5,
  dpi = 300
)






# ============================================================
# 327. C modell – lakóházak aránya klaszterenként
# ============================================================

library(dplyr)
library(ggplot2)

plot_hometype_simple <- C_social_322 %>%
  group_by(cluster_4) %>%
  summarise(
    arany = 100 * mean(
      hometype == "house_or_bungalow",
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    cluster = paste0(cluster_4, ". klaszter")
  )

p_hometype_simple <- ggplot(
  plot_hometype_simple,
  aes(x = cluster, y = arany)
) +
  geom_col(
    fill = "#4472C4",
    width = 0.55
  ) +
  geom_text(
    aes(label = paste0(
      format(round(arany, 1),
             decimal.mark = ",",
             nsmall = 1),
      "%"
    )),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  labs(
    title = "Lakóházban élő háztartások aránya a C modell klasztereiben",
    subtitle = "Fisher-féle egzakt próba: p < 0,001",
    x = "Klaszter",
    y = "Lakóházban élő háztartások aránya (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_hometype_simple)

ggsave(
  "C_modell_lakastipus_egyszeru.png",
  plot = p_hometype_simple,
  width = 8,
  height = 5,
  dpi = 300
)






# ============================================================
# 327. C modell – lakások és lakóházak megoszlása
# ============================================================

library(dplyr)
library(ggplot2)

plot_hometype_327 <- C_social_322 %>%
  filter(!is.na(hometype)) %>%
  mutate(
    cluster = paste0(cluster_4, ". klaszter"),
    lakastipus = case_when(
      hometype == "flat" ~ "Lakás",
      hometype == "house_or_bungalow" ~ "Lakóház"
    )
  ) %>%
  count(cluster, lakastipus, name = "n") %>%
  group_by(cluster) %>%
  mutate(arany = 100 * n / sum(n)) %>%
  ungroup()

p_hometype_327 <- ggplot(
  plot_hometype_327,
  aes(x = cluster, y = arany, fill = lakastipus)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  geom_text(
    aes(label = paste0(
      format(round(arany, 1),
             decimal.mark = ",",
             nsmall = 1),
      "%"
    )),
    position = position_dodge(width = 0.75),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "Lakás" = "#4472C4",
      "Lakóház" = "#ED7D31"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  labs(
    title = "Lakástípusok megoszlása a C modell klasztereiben",
    subtitle = "Fisher-féle egzakt próba: p < 0,001",
    x = "Klaszter",
    y = "Háztartások aránya (%)",
    fill = "Lakástípus"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

print(p_hometype_327)

ggsave(
  "C_modell_lakastipus_egyszeru.png",
  plot = p_hometype_327,
  width = 8,
  height = 5,
  dpi = 300
)






# ============================================================
# 328. C modell – építési időszak megoszlása
# ============================================================

library(dplyr)
library(ggplot2)

plot_build_328 <- C_social_322 %>%
  filter(!is.na(build_era_group)) %>%
  mutate(
    cluster = paste0(cluster_4, ". klaszter"),
    epitesi_idoszak = factor(
      build_era_group,
      levels = c(
        "1945 előtt",
        "1945–1980",
        "1981-től"
      )
    )
  ) %>%
  count(cluster, epitesi_idoszak, name = "n") %>%
  group_by(cluster) %>%
  mutate(arany = 100 * n / sum(n)) %>%
  ungroup()

p_build_328 <- ggplot(
  plot_build_328,
  aes(
    x = cluster,
    y = arany,
    fill = epitesi_idoszak
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = paste0(
      format(round(arany, 1),
             decimal.mark = ",",
             nsmall = 1),
      "%"
    )),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.8
  ) +
  scale_fill_manual(
    values = c(
      "1945 előtt" = "#4472C4",
      "1945–1980" = "#ED7D31",
      "1981-től" = "#70AD47"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  labs(
    title = "Az építési időszak megoszlása a C modell klasztereiben",
    subtitle = "Fisher-féle egzakt próba: p = 0,00454",
    x = "Klaszter",
    y = "Háztartások aránya (%)",
    fill = "Építési időszak"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

print(p_build_328)

ggsave(
  "C_modell_epitesi_idoszak_egyszeru.png",
  plot = p_build_328,
  width = 8,
  height = 5,
  dpi = 300
)





# ============================================================
# 329. C modell – energiaszámlák megfizethetősége
# ============================================================

library(dplyr)
library(ggplot2)

plot_afford_329 <- afford_summary_324 %>%
  mutate(
    cluster = paste0(cluster_4, ". klaszter")
  )

p_afford_329 <- ggplot(
  plot_afford_329,
  aes(x = cluster, y = mean)
) +
  geom_col(
    fill = "#4472C4",
    width = 0.55
  ) +
  geom_text(
    aes(label = format(
      round(mean, 2),
      decimal.mark = ",",
      nsmall = 2
    )),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_y_continuous(
    limits = c(0, 7),
    breaks = 0:7,
    expand = c(0, 0)
  ) +
  labs(
    title = "Az energiaszámlák megfizethetőségének értékelése",
    subtitle = "Kruskal–Wallis-próba: p = 0,00426",
    x = "Klaszter",
    y = "Átlagos kérdőíves pontszám"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_afford_329)

ggsave(
  "C_modell_megfizethetoseg_egyszeru.png",
  plot = p_afford_329,
  width = 8,
  height = 5,
  dpi = 300
)







# 330. Háztartáslétszám és téli átlagfogyasztás kapcsolata

library(dplyr)

korrelacio_330 <- cluster_C4_metadata %>%
  select(homeid, residents_clean) %>%
  inner_join(
    winter_household_summary %>%
      select(homeid, mean_W),
    by = "homeid"
  ) %>%
  mutate(
    residents_clean = as.numeric(as.character(residents_clean)),
    mean_W = as.numeric(mean_W)
  ) %>%
  filter(
    !is.na(residents_clean),
    !is.na(mean_W)
  )

cat("Vizsgált háztartások száma:", nrow(korrelacio_330), "\n")

# Spearman-féle rangkorreláció
spearman_330 <- cor.test(
  korrelacio_330$residents_clean,
  korrelacio_330$mean_W,
  method = "spearman",
  exact = FALSE
)

print(spearman_330)








# 331. Meglévő fordított klaszterezés és tavaszi adatok

# Kapcsolódó objektumok
objektumok_331 <- grep(
  "reverse|gower|pam|socio|spring|tavasz",
  ls(envir = .GlobalEnv),
  ignore.case = TRUE,
  value = TRUE
)

# Objektumok típusa, mérete
leltar_331 <- data.frame(
  objektum = objektumok_331,
  tipus = vapply(objektumok_331, function(x) {
    paste(class(get(x, envir = .GlobalEnv)), collapse = ", ")
  }, character(1)),
  meret = vapply(objektumok_331, function(x) {
    obj <- get(x, envir = .GlobalEnv)
    if (!is.null(dim(obj))) {
      paste(dim(obj), collapse = " x ")
    } else {
      paste0("hossz: ", length(obj))
    }
  }, character(1))
)

print(leltar_331, row.names = FALSE)

# A fordított klaszterezés bemeneti változói
if (exists("reverse_cluster_data_201")) {
  cat("\nFordított modell változói:\n")
  print(names(reverse_cluster_data_201))
}

# Tavaszra utaló adatkeretek oszlopnevei
tavasz_331 <- grep(
  "spring|tavasz",
  objektumok_331,
  ignore.case = TRUE,
  value = TRUE
)

for (nev in tavasz_331) {
  obj <- get(nev, envir = .GlobalEnv)
  if (is.data.frame(obj)) {
    cat("\n", nev, ":\n")
    print(names(obj))
  }
}






# 332. Fordított klaszterezés – meglévő eredmények

cat("\n=== PAM-MODELLEK ÖSSZEHASONLÍTÁSA ===\n")
print(pam_comparison_203)

cat("\n=== FORDÍTOTT KLASZTEREK JELLEMZŐI (205) ===\n")
print(reverse_summary_205, width = Inf)

cat("\n=== FORDÍTOTT KLASZTEREK JELLEMZŐI (206) ===\n")
print(reverse_summary_206, width = Inf)

cat("\n=== FORDÍTOTT KLASZTEREK ADATOSZLOPAI ===\n")
print(names(reverse_clusters_204))

cat("\n=== TÉLI–TAVASZI ADATOK ELSŐ SORAI ===\n")
print(head(winter_spring_220, 6))







# 333. Fordított klaszterek társadalmi-lakhatási profilja

library(dplyr)

cat("\n=== HÁZTARTÁSLÉTSZÁM ===\n")
reverse_clusters_204 %>%
  group_by(socio_cluster) %>%
  summarise(
    n = n(),
    atlagos_letszam = round(mean(residents_clean), 2),
    .groups = "drop"
  ) %>%
  print()

cat("\n=== LAKÁSTÍPUS (%) ===\n")
reverse_clusters_204 %>%
  count(socio_cluster, hometype) %>%
  group_by(socio_cluster) %>%
  mutate(szazalek = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

cat("\n=== ÉPÍTÉSI IDŐSZAK (%) ===\n")
reverse_clusters_204 %>%
  count(socio_cluster, build_era_group) %>%
  group_by(socio_cluster) %>%
  mutate(szazalek = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)

cat("\n=== EKVIVALENS JÖVEDELMI KATEGÓRIA (%) ===\n")
reverse_clusters_204 %>%
  count(socio_cluster, equivalised_income) %>%
  group_by(socio_cluster) %>%
  mutate(szazalek = round(100 * n / sum(n), 1)) %>%
  print(n = Inf)





# 334. Fordított klaszterek külső összehasonlítása

library(dplyr)

valtozok_334 <- c(
  mean_W = "Átlagos villamosenergia-fogyasztás (W)",
  mean_temp_C = "Átlagos beltéri hőmérséklet (°C)",
  share_below_18 = "18 °C alatti mérések aránya"
)

for (v in names(valtozok_334)) {
  
  cat("\n===", valtozok_334[[v]], "===\n")
  
  tesztadat <- reverse_clusters_204 %>%
    filter(!is.na(.data[[v]]), !is.na(socio_cluster))
  
  print(
    kruskal.test(
      as.formula(paste(v, "~ socio_cluster")),
      data = tesztadat
    )
  )
}





# 335. Páronkénti összehasonlítások
# Holm-korrekcióval

cat("\n=== VILLAMOS TELJESÍTMÉNY (W) ===\n")

print(
  pairwise.wilcox.test(
    reverse_clusters_204$mean_W,
    reverse_clusters_204$socio_cluster,
    p.adjust.method = "holm",
    exact = FALSE
  )
)

cat("\n=== BELTÉRI HŐMÉRSÉKLET (°C) ===\n")

print(
  pairwise.wilcox.test(
    reverse_clusters_204$mean_temp_C,
    reverse_clusters_204$socio_cluster,
    p.adjust.method = "holm",
    exact = FALSE
  )
)






# 337. Téli–tavaszi adatok ellenőrzése

cat("=== Elérhető objektumok ===\n")
print(ls(pattern = "winter|spring|season|cluster_C", 
         ignore.case = TRUE))

cat("\n=== winter_spring_220 ===\n")
print(dim(winter_spring_220))
print(names(winter_spring_220))
print(head(winter_spring_220))

cat("\n=== winter_spring_232 ===\n")
print(dim(winter_spring_232))
print(names(winter_spring_232))
print(head(winter_spring_232))





# 338. Releváns objektumok keresése

objektumok_338 <- ls()

talalatok_338 <- objektumok_338[
  grepl(
    "winter|spring|season|cluster|temp|humid|coverage",
    objektumok_338,
    ignore.case = TRUE
  )
]

cat("=== Releváns objektumok ===\n")
print(talalatok_338)





# 339. C modell és szezonális objektumok ellenőrzése

objektum_nevek_339 <- c(
  "cluster_C4",
  "cluster_C4_metadata",
  "seasonal_clusters_303",
  "seasonal_matrix_303",
  "seasonal_paired_233",
  "seasonal_means_233",
  "livingroom_season_summary"
)

for (nev in objektum_nevek_339) {
  cat("\n\n==========", nev, "==========\n")
  
  adat <- get(nev)
  
  cat("Osztály:", class(adat), "\n")
  cat("Méret:", paste(dim(adat), collapse = " x "), "\n")
  
  if (is.data.frame(adat) || is.matrix(adat)) {
    cat("Változók:\n")
    print(colnames(adat))
    cat("Első 3 sor:\n")
    print(head(adat, 3))
  } else {
    print(utils::head(adat, 6))
  }
}



# 340. C modell és szezonális fogyasztási adatok összekapcsolása

library(dplyr)

C_seasonal_340 <- seasonal_paired_233 %>%
  select(
    homeid,
    mean_W_Tél,
    mean_W_Tavasz,
    change_pct
  ) %>%
  inner_join(
    cluster_C4_metadata %>%
      select(homeid, cluster_4),
    by = "homeid"
  )

cat("=== Összekapcsolt háztartások száma ===\n")
print(nrow(C_seasonal_340))

cat("\n=== Téli C klaszterek megoszlása ===\n")
print(table(C_seasonal_340$cluster_4))

cat("\n=== Első 6 sor ===\n")
print(head(C_seasonal_340))






# 341. Téli és tavaszi villamos teljesítmény
# összehasonlítása a C modell klasztereiben

library(dplyr)

C_seasonal_summary_341 <- C_seasonal_340 %>%
  group_by(cluster_4) %>%
  summarise(
    n = n(),
    atlag_tel_W = mean(mean_W_Tél, na.rm = TRUE),
    atlag_tavasz_W = mean(mean_W_Tavasz, na.rm = TRUE),
    valtozas_W = atlag_tavasz_W - atlag_tel_W,
    valtozas_szazalek = 100 * (
      atlag_tavasz_W / atlag_tel_W - 1
    ),
    median_egyeni_valtozas_szazalek =
      median(change_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

print(C_seasonal_summary_341)






# 342. Párosított Wilcoxon-próbák klaszterenként

library(dplyr)

C_tests_342 <- C_seasonal_340 %>%
  group_by(cluster_4) %>%
  group_modify(~ {
    adat <- .x %>%
      filter(
        !is.na(mean_W_Tél),
        !is.na(mean_W_Tavasz)
      )
    
    teszt <- wilcox.test(
      adat$mean_W_Tavasz,
      adat$mean_W_Tél,
      paired = TRUE,
      exact = FALSE
    )
    
    tibble(
      n = nrow(adat),
      V = unname(teszt$statistic),
      p_ertek = teszt$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    p_holm = p.adjust(p_ertek, method = "holm"),
    szignifikans = p_holm < 0.05
  )

print(C_tests_342)






# 343. Szezonális fogyasztásváltozás
# összehasonlítása a C klaszterek között

library(dplyr)

C_change_data_343 <- C_seasonal_340 %>%
  filter(
    !is.na(change_pct),
    !is.na(cluster_4)
  )

cat("=== Háztartások száma ===\n")
print(nrow(C_change_data_343))

cat("\n=== Kruskal–Wallis-próba ===\n")

C_change_test_343 <- kruskal.test(
  change_pct ~ cluster_4,
  data = C_change_data_343
)

print(C_change_test_343)





# 344. Szezonális fogyasztásváltozás
# páronkénti összehasonlítása

C_pairwise_344 <- pairwise.wilcox.test(
  x = C_change_data_343$change_pct,
  g = C_change_data_343$cluster_4,
  p.adjust.method = "holm",
  exact = FALSE
)

print(C_pairwise_344)





# 345. A tavaszi C modell előkészítése:
# hőmérsékleti és páratartalmi objektumok ellenőrzése

objektumok_345 <- c(
  "temperature_level",
  "humidity_level",
  "temperature_wide",
  "temperature_194",
  "winter_temperature_home_stats",
  "winter_humidity_home_stats",
  "winter_multidomain_features"
)

for (nev in objektumok_345) {
  
  cat("\n==========", nev, "==========\n")
  
  if (!exists(nev)) {
    cat("Az objektum nem található.\n")
    next
  }
  
  adat <- get(nev)
  
  cat("Osztály:", paste(class(adat), collapse = ", "), "\n")
  cat("Méret:", paste(dim(adat), collapse = " x "), "\n")
  
  if (is.data.frame(adat) || is.matrix(adat)) {
    cat("Változók:\n")
    print(names(adat))
    cat("Első 2 sor:\n")
    print(head(adat, 2))
  } else {
    print(head(adat, 3))
  }
}



# 346. Nyers mérési adatbázisok keresése

objektumok_346 <- ls()

adatkeretek_346 <- objektumok_346[
  sapply(objektumok_346, function(nev) {
    is.data.frame(get(nev))
  })
]

adat_info_346 <- data.frame(
  objektum = adatkeretek_346,
  sorok = sapply(adatkeretek_346, function(nev) {
    nrow(get(nev))
  }),
  oszlopok = sapply(adatkeretek_346, function(nev) {
    ncol(get(nev))
  })
)

adat_info_346 <- adat_info_346[
  order(-adat_info_346$sorok),
]

cat("=== A 25 legnagyobb adatkeret ===\n")
print(head(adat_info_346, 25), row.names = FALSE)


















# 347. Eredeti mérési fájlok azonosítása

cat("=== Hőmérsékleti fájlok ===\n")
cat("Osztály:", class(temp_files), "\n")
cat("Elemek száma:", length(temp_files), "\n")
print(head(temp_files, 5))

cat("\n=== Páratartalmi fájlok ===\n")
cat("Osztály:", class(humidity_files), "\n")
cat("Elemek száma:", length(humidity_files), "\n")
print(head(humidity_files, 5))

cat("\n=== Fájlok elérhetősége ===\n")

if (is.character(temp_files)) {
  cat("Hőmérsékleti fájlokból elérhető:",
      sum(file.exists(temp_files)), "/", length(temp_files), "\n")
}

if (is.character(humidity_files)) {
  cat("Páratartalmi fájlokból elérhető:",
      sum(file.exists(humidity_files)), "/", length(humidity_files), "\n")
}



# 348. Nappali hőmérsékleti és páratartalmi fájlok ellenőrzése

library(dplyr)

temp_living_348 <- temp_files[
  grepl("livingroom", basename(temp_files), ignore.case = TRUE)
]

humidity_living_348 <- humidity_files[
  grepl("livingroom", basename(humidity_files), ignore.case = TRUE)
]

cat("=== Nappali szenzorfájlok száma ===\n")
cat("Hőmérséklet:", length(temp_living_348), "\n")
cat("Páratartalom:", length(humidity_living_348), "\n")

cat("\n=== Hőmérsékleti fájl mintája ===\n")
temp_sample_348 <- read.csv(temp_living_348[1])
print(names(temp_sample_348))
print(head(temp_sample_348, 3))
print(tail(temp_sample_348, 3))

cat("\n=== Páratartalmi fájl mintája ===\n")
humidity_sample_348 <- read.csv(humidity_living_348[1])
print(names(humidity_sample_348))
print(head(humidity_sample_348, 3))
print(tail(humidity_sample_348, 3))






# 349. Tavaszi nappali hőmérséklet háztartásonként

library(dplyr)
library(purrr)
library(stringr)

spring_temperature_349 <- map_dfr(temp_living_348, function(fajl) {
  
  adat <- read.csv(
    fajl,
    header = FALSE,
    col.names = c("datetime", "temperature_raw")
  )
  
  adat %>%
    mutate(
      datetime = as.POSIXct(datetime, tz = "UTC"),
      homeid = str_extract(basename(fajl), "home[0-9]+"),
      temperature_C = temperature_raw / 10
    ) %>%
    filter(
      datetime >= as.POSIXct("2018-03-01", tz = "UTC"),
      datetime < as.POSIXct("2018-06-01", tz = "UTC"),
      !is.na(temperature_C)
    ) %>%
    select(homeid, datetime, temperature_C)
  
})

spring_temperature_home_349 <- spring_temperature_349 %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_temp_C = mean(temperature_C),
    .groups = "drop"
  )

cat("=== Tavaszi hőmérsékleti adatok ===\n")
cat("Háztartások száma:",
    n_distinct(spring_temperature_home_349$homeid), "\n")

cat("Mérések száma:",
    nrow(spring_temperature_349), "\n")

cat("\n=== Első 10 háztartás ===\n")
print(head(spring_temperature_home_349, 10))

cat("\n=== Mérési lefedettség ===\n")
summary(spring_temperature_home_349$n_hours)





# 350. Nappali hőmérsékleti szenzorok ellenőrzése

library(dplyr)
library(stringr)

temp_sensors_350 <- tibble(
  fajl = temp_living_348,
  homeid = str_extract(
    basename(temp_living_348),
    "home[0-9]+"
  )
)

temp_sensors_summary_350 <- temp_sensors_350 %>%
  count(homeid, name = "n_sensors") %>%
  arrange(desc(n_sensors))

cat("=== Szenzorok száma háztartásonként ===\n")

print(
  temp_sensors_summary_350 %>%
    count(n_sensors, name = "n_homes")
)

cat("\n=== Több nappali szenzorral rendelkező háztartások ===\n")

print(
  temp_sensors_summary_350 %>%
    filter(n_sensors > 1)
)

cat("\n=== A téli C modellben szereplő háztartások ===\n")

print(
  temp_sensors_summary_350 %>%
    filter(homeid %in% winter_multidomain_features$homeid) %>%
    count(n_sensors, name = "n_homes")
)




# 351. Több nappali szenzor összevetése
# az eredeti téli C modell hőmérsékleteivel

library(dplyr)
library(purrr)
library(stringr)

dupla_homeok_351 <- c(
  "home100", "home174", "home199", "home200"
)

sensor_check_351 <- temp_sensors_350 %>%
  filter(homeid %in% dupla_homeok_351) %>%
  mutate(
    winter_mean_C = map_dbl(fajl, function(f) {
      
      adat <- read.csv(
        f,
        header = FALSE,
        col.names = c("datetime", "value")
      )
      
      adat %>%
        mutate(datetime = as.POSIXct(datetime, tz = "UTC")) %>%
        filter(
          datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
          datetime < as.POSIXct("2018-03-01", tz = "UTC")
        ) %>%
        summarise(atlag = mean(value / 10, na.rm = TRUE)) %>%
        pull(atlag)
    })
  ) %>%
  left_join(
    winter_temperature_home_stats %>%
      select(homeid, original_winter_C = mean_temp_C),
    by = "homeid"
  ) %>%
  mutate(
    kulonbseg_C = abs(winter_mean_C - original_winter_C),
    szenzor = basename(fajl)
  ) %>%
  select(
    homeid, szenzor,
    winter_mean_C, original_winter_C, kulonbseg_C
  ) %>%
  arrange(homeid, kulonbseg_C)

print(sensor_check_351, n = Inf)





# 352. Az eredeti téli hőmérsékleti adatok ellenőrzése

cat("=== winter_temperature változói ===\n")
print(names(winter_temperature))

cat("\n=== Első 5 sor ===\n")
print(head(winter_temperature, 5))

cat("\n=== Adattípusok ===\n")
str(winter_temperature)

cat("\n=== A téli összesítés változói ===\n")
print(names(winter_temperature_home_stats))






# 353. A több nappali helyiséggel rendelkező
# háztartások téli adatainak ellenőrzése

library(dplyr)

C_sensor_check_353 <- winter_temperature %>%
  filter(
    homeid %in% c(
      "home100", "home174", "home199", "home200"
    )
  ) %>%
  group_by(homeid, roomid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_temp_C = mean(temperature_C, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    winter_temperature_home_stats %>%
      select(homeid, original_mean_C = mean_temp_C),
    by = "homeid"
  ) %>%
  arrange(homeid, roomid)

print(C_sensor_check_353, n = Inf)




# 354. Tavaszi hőmérséklet összesítése
# az eredeti téli módszernek megfelelően

library(dplyr)

spring_temperature_home_354 <- spring_temperature_349 %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_temp_C = mean(temperature_C, na.rm = TRUE),
    median_temp_C = median(temperature_C, na.rm = TRUE),
    sd_temp_C = sd(temperature_C, na.rm = TRUE),
    share_below_18 = mean(temperature_C < 18, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    coverage = n_hours / 2208
  )

cat("=== Tavaszi hőmérsékleti lefedettség ===\n")

print(
  spring_temperature_home_354 %>%
    summarise(
      osszes_haztartas = n(),
      legalabb_75_szazalek = sum(coverage >= 0.75),
      eredeti_C_haztartasok = sum(
        homeid %in% winter_multidomain_features$homeid
      ),
      eredeti_C_75_szazalek = sum(
        homeid %in% winter_multidomain_features$homeid &
          coverage >= 0.75
      )
    )
)

cat("\n=== Átlaghőmérsékletek összefoglalása ===\n")
summary(spring_temperature_home_354$mean_temp_C)




# 355. Tavaszi nappali páratartalom

library(dplyr)
library(purrr)
library(stringr)

spring_humidity_355 <- map_dfr(
  humidity_living_348,
  function(fajl) {
    
    adat <- read.csv(
      fajl,
      header = FALSE,
      col.names = c("datetime", "humidity_raw")
    )
    
    adat %>%
      mutate(
        datetime = as.POSIXct(datetime, tz = "UTC"),
        homeid = str_extract(basename(fajl), "home[0-9]+"),
        humidity_pct = humidity_raw / 10
      ) %>%
      filter(
        datetime >= as.POSIXct("2018-03-01", tz = "UTC"),
        datetime < as.POSIXct("2018-06-01", tz = "UTC"),
        !is.na(humidity_pct)
      ) %>%
      select(homeid, datetime, humidity_pct)
  }
)

spring_humidity_home_355 <- spring_humidity_355 %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n_distinct(datetime),
    mean_humidity_pct = mean(humidity_pct, na.rm = TRUE),
    median_humidity_pct = median(humidity_pct, na.rm = TRUE),
    sd_humidity_pct = sd(humidity_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    coverage = n_hours / 2208
  )

cat("=== Tavaszi páratartalmi lefedettség ===\n")

print(
  spring_humidity_home_355 %>%
    summarise(
      osszes_haztartas = n(),
      legalabb_75_szazalek = sum(coverage >= 0.75),
      eredeti_C_haztartasok = sum(
        homeid %in% winter_multidomain_features$homeid
      ),
      eredeti_C_75_szazalek = sum(
        homeid %in% winter_multidomain_features$homeid &
          coverage >= 0.75
      )
    )
)

cat("\n=== Átlagos páratartalom összefoglalása ===\n")
summary(spring_humidity_home_355$mean_humidity_pct)







# 356. Közös háztartási minta meghatározása

library(dplyr)

C_common_sample_356 <- winter_multidomain_features %>%
  select(homeid) %>%
  inner_join(
    C_seasonal_340 %>%
      select(homeid, cluster_4),
    by = "homeid"
  ) %>%
  inner_join(
    spring_temperature_home_354 %>%
      filter(coverage >= 0.75) %>%
      select(homeid, spring_temp_C = mean_temp_C),
    by = "homeid"
  ) %>%
  inner_join(
    spring_humidity_home_355 %>%
      filter(coverage >= 0.75) %>%
      select(homeid, spring_humidity_pct = mean_humidity_pct),
    by = "homeid"
  )

cat("=== Közös háztartási minta ===\n")
cat("Háztartások száma:", nrow(C_common_sample_356), "\n")

cat("\n=== Eredeti C klaszterek szerinti megoszlás ===\n")
print(
  C_common_sample_356 %>%
    count(cluster_4)
)

cat("\n=== Tavaszi hőmérséklet és páratartalom ===\n")
print(
  C_common_sample_356 %>%
    summarise(
      atlag_homerseklet_C = mean(spring_temp_C),
      atlag_paratartalom = mean(spring_humidity_pct)
    )
)





# 357. Tavaszi villamosenergia-profilok ellenőrzése

library(dplyr)

cat("=== A szezonális profiladatbázis változói ===\n")
print(names(seasonal_matrix_303))

cat("\n=== Első 3 sor ===\n")
print(
  seasonal_matrix_303 %>%
    select(1:8) %>%
    head(3)
)

cat("\n=== Évszakok és háztartások ===\n")
print(
  seasonal_matrix_303 %>%
    group_by(season) %>%
    summarise(
      n_homes = n_distinct(homeid),
      .groups = "drop"
    )
)

cat("\n=== A 121 háztartás tavaszi profiljai ===\n")
print(
  seasonal_matrix_303 %>%
    filter(
      homeid %in% C_common_sample_356$homeid,
      grepl("Tavasz", season)
    ) %>%
    summarise(
      n_rows = n(),
      n_homes = n_distinct(homeid)
    )
)





# 358. Az órás villamosenergia-adatok szerkezete

cat("=== electricity_hourly_246 változói ===\n")
print(names(electricity_hourly_246))

cat("\n=== Első 5 sor ===\n")
print(head(electricity_hourly_246, 5))

cat("\n=== Adattípusok ===\n")
str(electricity_hourly_246)

cat("\n=== winter_electricity változói ===\n")
print(names(winter_electricity))

cat("\n=== Első 5 téli mérés ===\n")
print(head(winter_electricity, 5))





# 359. A villamosenergia-adatok időbeli lefedettsége

library(dplyr)

cat("=== Teljes időszak ===\n")

print(
  electricity_hourly_246 %>%
    summarise(
      elso_meres = min(datetime, na.rm = TRUE),
      utolso_meres = max(datetime, na.rm = TRUE),
      haztartasok = n_distinct(homeid)
    )
)

cat("\n=== Tavaszi időszak ===\n")

print(
  electricity_hourly_246 %>%
    filter(
      datetime >= as.POSIXct("2018-03-01", tz = "UTC"),
      datetime < as.POSIXct("2018-06-01", tz = "UTC")
    ) %>%
    summarise(
      meresek = n(),
      haztartasok = n_distinct(homeid),
      kozos_mintabol = n_distinct(
        homeid[homeid %in% C_common_sample_356$homeid]
      )
    )
)





# 360. Tavaszi, 24 órás normalizált fogyasztási profilok

library(dplyr)
library(tidyr)

spring_electricity_360 <- electricity_hourly_246 %>%
  filter(
    datetime >= as.POSIXct("2018-03-01", tz = "UTC"),
    datetime < as.POSIXct("2018-06-01", tz = "UTC"),
    homeid %in% C_common_sample_356$homeid,
    !is.na(electricity_W)
  ) %>%
  mutate(hour = as.integer(format(datetime, "%H", tz = "UTC")))

spring_electricity_home_360 <- spring_electricity_360 %>%
  group_by(homeid) %>%
  summarise(
    mean_W = mean(electricity_W),
    n_hours = n_distinct(datetime),
    coverage = n_hours / 2208,
    .groups = "drop"
  )

spring_profile_360 <- spring_electricity_360 %>%
  left_join(
    spring_electricity_home_360 %>%
      select(homeid, mean_W),
    by = "homeid"
  ) %>%
  filter(mean_W > 0) %>%
  group_by(homeid, hour) %>%
  summarise(
    normalized_W = mean(electricity_W / mean_W),
    .groups = "drop"
  ) %>%
  mutate(hour = paste0("hour_", hour)) %>%
  pivot_wider(
    names_from = hour,
    values_from = normalized_W
  )

cat("=== Tavaszi fogyasztási profilok ===\n")
cat("Háztartások:", nrow(spring_profile_360), "\n")

cat("\n=== Villamosenergia-lefedettség ===\n")
print(summary(spring_electricity_home_360$coverage))

cat("\n=== Legalább 75%-os lefedettség ===\n")
print(sum(spring_electricity_home_360$coverage >= 0.75))

cat("\n=== Hiányzó profilértékek ===\n")
print(sum(is.na(spring_profile_360)))

cat("\n=== Első 3 háztartás profilja ===\n")
print(spring_profile_360 %>% select(homeid, hour_0:hour_5) %>% head(3))






# 361. A tavaszi C modell változóinak összeállítása

library(dplyr)

spring_multidomain_features_361 <- C_common_sample_356 %>%
  select(homeid) %>%
  inner_join(
    spring_profile_360,
    by = "homeid"
  ) %>%
  inner_join(
    spring_electricity_home_360 %>%
      transmute(
        homeid,
        log_mean_W = log(mean_W)
      ),
    by = "homeid"
  ) %>%
  inner_join(
    spring_temperature_home_354 %>%
      transmute(
        homeid,
        mean_temp_C
      ),
    by = "homeid"
  ) %>%
  inner_join(
    spring_humidity_home_355 %>%
      transmute(
        homeid,
        mean_humidity_pct
      ),
    by = "homeid"
  )

cat("=== Tavaszi C modell adatmátrixa ===\n")
print(dim(spring_multidomain_features_361))

cat("\n=== Változónevek összehasonlítása ===\n")
print(
  setdiff(
    names(winter_multidomain_features),
    names(spring_multidomain_features_361)
  )
)

print(
  setdiff(
    names(spring_multidomain_features_361),
    names(winter_multidomain_features)
  )
)

cat("\n=== Hiányzó értékek ===\n")
print(sum(is.na(spring_multidomain_features_361)))

cat("\n=== Első három háztartás ===\n")
print(
  spring_multidomain_features_361 %>%
    select(homeid, log_mean_W, mean_temp_C, mean_humidity_pct) %>%
    head(3)
)



# 362. Az eredeti C modell előfeldolgozásának ellenőrzése

cat("=== C modellhez kapcsolódó objektumok ===\n")

print(
  ls(
    pattern = "cluster_C|multidomain|weight|scale|scaled|standard|block"
  )
)

cat("\n=== Téli változók ===\n")
print(names(winter_multidomain_features))

cat("\n=== Téli átlagos villamos teljesítmény ===\n")
print(summary(winter_multidomain_features$mean_W))

cat("\n=== Eredeti k-means modell szerkezete ===\n")
print(names(cluster_C4))

cat("\n=== Eredeti klaszterközéppontok mérete ===\n")
print(dim(cluster_C4$centers))

cat("\n=== Eredeti klaszterközéppontok változónevei ===\n")
print(colnames(cluster_C4$centers))






# 363. Az eredeti C modell skálázott változóinak vizsgálata

cat("=== profile_scaled ===\n")
print(class(profile_scaled))
print(dim(profile_scaled))
print(colnames(profile_scaled))
print(head(profile_scaled[, 1:5, drop = FALSE], 3))

cat("\n=== extra_scaled ===\n")
print(class(extra_scaled))
print(dim(extra_scaled))
print(colnames(extra_scaled))
print(head(extra_scaled, 3))

cat("\n=== cluster_multidomain ===\n")
print(class(cluster_multidomain))
print(dim(cluster_multidomain))
print(colnames(cluster_multidomain))
print(head(cluster_multidomain[, 1:5, drop = FALSE], 3))

cat("\n=== Eredeti C4 klaszterközéppontok utolsó 3 oszlopa ===\n")
print(cluster_C4$centers[, 25:27, drop = FALSE])













# 364. A C modell utolsó három változójának azonosítása

cat("=== A 24 órás profil súlyozása ===\n")

print(
  round(
    cluster_multidomain[1, 1:5] /
      profile_scaled[1, 1:5],
    4
  )
)

cat("\n=== Korreláció az extra_scaled változókkal ===\n")

print(
  round(
    cor(
      cluster_multidomain[, 25:27, drop = FALSE],
      extra_scaled
    ),
    4
  )
)

cat("\n=== Korreláció a téli lakhatási változókkal ===\n")

housing_vars_364 <- winter_multidomain_features[, c(
  "mean_W",
  "mean_temp_C",
  "mean_humidity_pct"
)]

print(
  round(
    cor(
      cluster_multidomain[, 25:27, drop = FALSE],
      housing_vars_364
    ),
    4
  )
)







# 365. A C modell súlyozásának azonosítása

cat("=== Profilblokk súlya ===\n")

print(
  summary(
    as.vector(
      cluster_multidomain[, 1:24] /
        profile_scaled
    )
  )
)

cat("\n=== Az utolsó három változó szórása ===\n")

print(
  apply(
    cluster_multidomain[, 25:27, drop = FALSE],
    2,
    sd
  )
)

cat("\n=== Az eredeti lakhatási változók standardizálása ===\n")

housing_scaled_365 <- scale(
  cbind(
    log_mean_W = log(winter_multidomain_features$mean_W),
    mean_temp_C = winter_multidomain_features$mean_temp_C,
    mean_humidity_pct = winter_multidomain_features$mean_humidity_pct
  )
)

cat("\n=== A skálázott változók és a C mátrix aránya ===\n")

for (j in 1:3) {
  cat(
    c("log_mean_W", "mean_temp_C", "mean_humidity_pct")[j],
    ": ",
    round(
      median(
        cluster_multidomain[, 24 + j] /
          housing_scaled_365[, j],
        na.rm = TRUE
      ),
      6
    ),
    "\n"
  )
}

cat("\n=== Rekonstrukció eltérése ===\n")

weights_365 <- sapply(1:3, function(j) {
  median(
    cluster_multidomain[, 24 + j] /
      housing_scaled_365[, j],
    na.rm = TRUE
  )
})

reconstructed_365 <- cbind(
  profile_scaled * 0.2041241,
  sweep(housing_scaled_365, 2, weights_365, "*")
)

print(
  max(
    abs(
      unname(cluster_multidomain) -
        unname(reconstructed_365)
    ),
    na.rm = TRUE
  )
)





# 366. Tavaszi közös órás lefedettség

library(dplyr)

spring_joint_coverage_366 <- spring_electricity_360 %>%
  distinct(homeid, datetime) %>%
  inner_join(
    spring_temperature_349 %>%
      distinct(homeid, datetime),
    by = c("homeid", "datetime")
  ) %>%
  count(homeid, name = "joint_hours") %>%
  mutate(
    joint_coverage = joint_hours / 2208,
    eligible = joint_coverage >= 0.75
  )

cat("=== Közös órás lefedettség ===\n")

print(
  spring_joint_coverage_366 %>%
    summarise(
      households = n(),
      eligible_75pct = sum(eligible),
      min_coverage = min(joint_coverage),
      median_coverage = median(joint_coverage),
      mean_coverage = mean(joint_coverage)
    )
)

cat("\n=== Kieső háztartások ===\n")

print(
  spring_joint_coverage_366 %>%
    filter(!eligible) %>%
    arrange(joint_coverage)
)














# 367. Tavaszi C modell - téli skálán standardizálva

library(dplyr)

# A 121 háztartás végleges mintája
spring_features_367 <- spring_multidomain_features_361 %>%
  filter(
    homeid %in% spring_joint_coverage_366$homeid[
      spring_joint_coverage_366$eligible
    ]
  )

# A téli C modell 24 profilváltozója
profile_names_367 <- paste0("hour_", 0:23)

# Téli átlagok és szórások
winter_profile_367 <- as.matrix(
  winter_multidomain_features[, profile_names_367]
)

winter_extra_367 <- cbind(
  log_mean_W = log(winter_multidomain_features$mean_W),
  mean_temp_C = winter_multidomain_features$mean_temp_C,
  mean_humidity_pct = winter_multidomain_features$mean_humidity_pct
)

# Tavaszi változók
spring_profile_raw_367 <- as.matrix(
  spring_features_367[, profile_names_367]
)

spring_extra_raw_367 <- as.matrix(
  spring_features_367[, c(
    "log_mean_W",
    "mean_temp_C",
    "mean_humidity_pct"
  )]
)

# Téli referencia szerinti standardizálás
spring_profile_scaled_367 <- scale(
  spring_profile_raw_367,
  center = colMeans(winter_profile_367),
  scale = apply(winter_profile_367, 2, sd)
)

spring_extra_scaled_367 <- scale(
  spring_extra_raw_367,
  center = colMeans(winter_extra_367),
  scale = apply(winter_extra_367, 2, sd)
)

# Négy azonos összsúlyú blokk
spring_cluster_matrix_367 <- cbind(
  spring_profile_scaled_367 / sqrt(24),
  spring_extra_scaled_367
)

colnames(spring_cluster_matrix_367) <- c(
  profile_names_367,
  "log_mean_W",
  "mean_temp_C",
  "mean_humidity_pct"
)

cat("=== Tavaszi klaszterezési mátrix ===\n")
print(dim(spring_cluster_matrix_367))

cat("\n=== Hiányzó értékek ===\n")
print(sum(is.na(spring_cluster_matrix_367)))

cat("\n=== A négy változóblokk átlagos négyzetes hozzájárulása ===\n")
print(c(
  profile = mean(rowSums(spring_cluster_matrix_367[, 1:24]^2)),
  electricity = mean(spring_cluster_matrix_367[, 25]^2),
  temperature = mean(spring_cluster_matrix_367[, 26]^2),
  humidity = mean(spring_cluster_matrix_367[, 27]^2)
))




# 368. Tavaszi C modell – négyklaszteres k-means

library(dplyr)
library(cluster)

set.seed(123)

spring_cluster_C4_368 <- kmeans(
  spring_cluster_matrix_367,
  centers = 4,
  nstart = 50
)

# Klaszterbesorolások
spring_cluster_metadata_368 <- spring_features_367 %>%
  select(homeid) %>%
  mutate(
    spring_cluster = factor(spring_cluster_C4_368$cluster)
  )

# Sziluettmutató
spring_silhouette_368 <- silhouette(
  spring_cluster_C4_368$cluster,
  dist(spring_cluster_matrix_367)
)

cat("=== Tavaszi klaszterméretek ===\n")
print(table(spring_cluster_metadata_368$spring_cluster))

cat("\n=== Tavaszi átlagos sziluettérték ===\n")
print(mean(spring_silhouette_368[, "sil_width"]))

cat("\n=== Tavaszi klaszterek átlagos jellemzői ===\n")

print(
  spring_cluster_metadata_368 %>%
    left_join(
      spring_features_367 %>%
        select(
          homeid,
          log_mean_W,
          mean_temp_C,
          mean_humidity_pct
        ),
      by = "homeid"
    ) %>%
    group_by(spring_cluster) %>%
    summarise(
      n = n(),
      mean_W = round(mean(exp(log_mean_W)), 1),
      mean_temp_C = round(mean(mean_temp_C), 1),
      mean_humidity_pct = round(mean(mean_humidity_pct), 1),
      .groups = "drop"
    )
)






# 369. Téli és tavaszi klaszterek kereszttáblája

library(dplyr)

seasonal_cluster_comparison_369 <- cluster_C4_metadata %>%
  transmute(
    homeid,
    winter_cluster = factor(cluster_4)
  ) %>%
  inner_join(
    spring_cluster_metadata_368 %>%
      select(homeid, spring_cluster),
    by = "homeid"
  )

cat("=== Összehasonlítható háztartások ===\n")
print(nrow(seasonal_cluster_comparison_369))

cat("\n=== Téli és tavaszi klaszterek kereszttáblája ===\n")

print(
  table(
    Teli = seasonal_cluster_comparison_369$winter_cluster,
    Tavaszi = seasonal_cluster_comparison_369$spring_cluster
  )
)

cat("\n=== Téli klasztereken belüli százalékos megoszlás ===\n")

print(
  round(
    prop.table(
      table(
        Teli = seasonal_cluster_comparison_369$winter_cluster,
        Tavaszi = seasonal_cluster_comparison_369$spring_cluster
      ),
      margin = 1
    ) * 100,
    1
  )
)






# 370. Téli és tavaszi klaszterek ARI-egyezése

library(mclust)

ari_seasonal_370 <- adjustedRandIndex(
  seasonal_cluster_comparison_369$winter_cluster,
  seasonal_cluster_comparison_369$spring_cluster
)

cat("=== Téli és tavaszi klaszterek ARI-mutatója ===\n")
print(ari_seasonal_370)

cat("\n=== Klasztermegfeleltetés alapján megmaradó háztartások ===\n")

matching_370 <- c(
  "1" = "1",
  "2" = "4",
  "3" = "3",
  "4" = "2"
)

seasonal_cluster_comparison_370 <-
  seasonal_cluster_comparison_369 %>%
  mutate(
    spring_cluster_matched = factor(
      matching_370[as.character(winter_cluster)],
      levels = levels(spring_cluster)
    ),
    retained = spring_cluster == spring_cluster_matched
  )

print(
  seasonal_cluster_comparison_370 %>%
    summarise(
      total = n(),
      retained = sum(retained),
      changed = sum(!retained),
      retained_pct = round(mean(retained) * 100, 1)
    )
)





# 371. Klaszterváltások javított számítása

library(dplyr)

seasonal_cluster_comparison_371 <-
  seasonal_cluster_comparison_369 %>%
  mutate(
    expected_spring_cluster = unname(
      matching_370[as.character(winter_cluster)]
    ),
    retained = as.character(spring_cluster) ==
      expected_spring_cluster
  )

cat("=== Klaszterváltások ===\n")

print(
  seasonal_cluster_comparison_371 %>%
    summarise(
      total = n(),
      retained = sum(retained),
      changed = sum(!retained),
      retained_pct = round(mean(retained) * 100, 1)
    )
)

cat("\n=== Klaszterenkénti stabilitás ===\n")

print(
  seasonal_cluster_comparison_371 %>%
    group_by(winter_cluster) %>%
    summarise(
      n = n(),
      retained = sum(retained),
      changed = sum(!retained),
      retained_pct = round(mean(retained) * 100, 1),
      .groups = "drop"
    )
)



# 372. Klaszterváltások közvetlenül a kereszttáblából

tab_372 <- table(
  seasonal_cluster_comparison_369$winter_cluster,
  seasonal_cluster_comparison_369$spring_cluster
)

# Téli 1 -> tavaszi 1
# Téli 2 -> tavaszi 4
# Téli 3 -> tavaszi 3
# Téli 4 -> tavaszi 2

matched_372 <- c(
  tab_372[1, 1],
  tab_372[2, 4],
  tab_372[3, 3],
  tab_372[4, 2]
)

total_372 <- rowSums(tab_372)

result_372 <- data.frame(
  winter_cluster = 1:4,
  total = as.integer(total_372),
  matched = as.integer(matched_372),
  changed = as.integer(total_372 - matched_372),
  matched_pct = round(100 * matched_372 / total_372, 1)
)

cat("=== Klaszterenkénti eredmények ===\n")
print(result_372)

cat("\n=== Összesített eredmények ===\n")
print(data.frame(
  total = sum(total_372),
  matched = sum(matched_372),
  changed = sum(total_372 - matched_372),
  matched_pct = round(
    100 * sum(matched_372) / sum(total_372), 1
  )
))








# 373. Téli és tavaszi sziluettérték azonos mintán

library(cluster)

# A téli C modell mátrixának sorazonosítói
winter_ids_373 <- winter_multidomain_features$homeid

# A 121 közös háztartás sorrendje
common_ids_373 <- seasonal_cluster_comparison_369$homeid

# Téli mátrix leválogatása azonos sorrendben
winter_matrix_373 <- cluster_multidomain[
  match(common_ids_373, winter_ids_373),
  ,
  drop = FALSE
]

# Téli klaszterbesorolások
winter_labels_373 <- as.integer(
  as.character(seasonal_cluster_comparison_369$winter_cluster)
)

# Tavaszi mátrix leválogatása azonos sorrendben
spring_matrix_373 <- spring_cluster_matrix_367[
  match(common_ids_373, spring_features_367$homeid),
  ,
  drop = FALSE
]

# Tavaszi klaszterbesorolások
spring_labels_373 <- as.integer(
  as.character(seasonal_cluster_comparison_369$spring_cluster)
)

# Sziluettértékek
winter_sil_373 <- mean(
  silhouette(
    winter_labels_373,
    dist(winter_matrix_373)
  )[, "sil_width"]
)

spring_sil_373 <- mean(
  silhouette(
    spring_labels_373,
    dist(spring_matrix_373)
  )[, "sil_width"]
)

cat("=== Azonos 121 háztartás sziluettértékei ===\n")

print(data.frame(
  season = c("Tél", "Tavasz"),
  households = c(
    nrow(winter_matrix_373),
    nrow(spring_matrix_373)
  ),
  silhouette = round(
    c(winter_sil_373, spring_sil_373),
    4
  )
))

cat("\n=== Tavasz mínusz tél ===\n")
print(round(spring_sil_373 - winter_sil_373, 4))










cat("Szezonális klaszterek:\n")
print(head(seasonal_clusters_303))

cat("\nA szezonális klaszterezés változói:\n")
print(names(seasonal_matrix_303))

cat("\nC modellhez tartozó objektumok:\n")
print(ls(pattern = "^cluster_C|^C_"))







cat("=== Közös C minta ===\n")
str(C_common_sample_356)

cat("\n=== Első sorok ===\n")
print(head(C_common_sample_356))

cat("\n=== Szenzoradatok ellenőrzése ===\n")
print(C_sensor_check_353)












# 357. lépés – A korábbi elemzések felderítése

objektumok <- ls()

kesobbi_objektumok <- objektumok[
  grepl("35[7-9]|3[6-9][0-9]|4[0-9][0-9]", objektumok)
]

cat("A 356. lépés utáni objektumok:\n")
print(kesobbi_objektumok)

cat("\nTavaszi és C modellhez kapcsolódó objektumok:\n")
print(
  objektumok[
    grepl(
      "spring|tavasz|seasonal|cluster_C",
      objektumok,
      ignore.case = TRUE
    )
  ]
)
















cat("=== Tavaszi C klaszterek ===\n")
print(spring_cluster_metadata_368)

cat("\n=== Tavaszi klaszterezés silhouette ===\n")
print(spring_silhouette_368)

cat("\n=== Téli–tavaszi klaszterek összehasonlítása ===\n")
print(seasonal_cluster_comparison_371)

cat("\n=== ARI ===\n")
print(ari_seasonal_370)

cat("\n=== Klasztermegfeleltetés ===\n")
print(matching_370)

cat("\n=== Téli és tavaszi silhouette ===\n")
print(winter_sil_373)
print(spring_sil_373)




library(dplyr)

seasonal_retention_375 <- seasonal_cluster_comparison_371 %>%
  summarise(
    osszes_haztartas = n(),
    megtartotta = sum(retained, na.rm = TRUE),
    atrendezodott = sum(!retained, na.rm = TRUE),
    megtartasi_arany = round(
      100 * mean(retained, na.rm = TRUE), 1
    )
  )

print(seasonal_retention_375)





# 376. lépés – Korábbi eredmények áttekintése

objektumok <- ls()

kapcsolodo <- objektumok[
  grepl(
    "temp|humid|spring|winter|season|C_common|C_sensor",
    objektumok,
    ignore.case = TRUE
  )
]

eredmenyek <- lapply(kapcsolodo, function(nev) {
  x <- get(nev)
  
  data.frame(
    objektum = nev,
    tipus = class(x)[1],
    sorok = if (is.data.frame(x)) nrow(x) else NA_integer_,
    valtozok = if (is.data.frame(x)) {
      paste(names(x), collapse = ", ")
    } else {
      paste(head(names(x), 5), collapse = ", ")
    }
  )
})

eredmenyek <- dplyr::bind_rows(eredmenyek)

print(eredmenyek, row.names = FALSE)












library(dplyr)

C_sample_check_378 <- winter_household_summary %>%
  inner_join(
    hometype_temp_data %>%
      select(homeid, cluster_4),
    by = "homeid"
  ) %>%
  mutate(
    mintacsoport = if_else(
      homeid %in% C_common_sample_356$homeid,
      "Megmaradt",
      "Kiesett"
    )
  )

cat("Téli jellemzők mintacsoportonként:\n")

C_sample_check_378 %>%
  group_by(mintacsoport) %>%
  summarise(
    n = n(),
    atlag_W = mean(mean_W, na.rm = TRUE),
    atlag_homerseklet = mean(mean_temp_C, na.rm = TRUE),
    atlag_paratartalom = mean(mean_humidity_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

cat("\nTéli klasztereloszlás:\n")

C_sample_check_378 %>%
  count(mintacsoport, cluster_4) %>%
  group_by(mintacsoport) %>%
  mutate(arany_szazalek = round(100 * n / sum(n), 1)) %>%
  print()






library(dplyr)
library(ggplot2)
library(scales)

C_sample_plot_379 <- C_sample_check_378 %>%
  count(mintacsoport, cluster_4) %>%
  group_by(mintacsoport) %>%
  mutate(
    arany = n / sum(n),
    mintacsoport = factor(
      mintacsoport,
      levels = c("Megmaradt", "Kiesett"),
      labels = c("Megmaradt (n = 121)", "Kiesett (n = 33)")
    ),
    klaszter = factor(
      paste0(cluster_4, ". klaszter"),
      levels = paste0(1:4, ". klaszter")
    )
  ) %>%
  ungroup()

ggplot(
  C_sample_plot_379,
  aes(x = klaszter, y = arany, fill = mintacsoport)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  geom_text(
    aes(label = percent(arany, accuracy = 0.1)),
    position = position_dodge(width = 0.75),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.65),
    breaks = seq(0, 0.6, 0.15)
  ) +
  scale_fill_manual(
    values = c(
      "Megmaradt (n = 121)" = "#527DA3",
      "Kiesett (n = 33)" = "#D49B69"
    )
  ) +
  labs(
    title = "A téli C klaszterek megoszlása a két mintacsoportban",
    subtitle = "A háztartások százalékos megoszlása a téli klaszterbesorolás szerint",
    x = NULL,
    y = "Háztartások aránya",
    fill = NULL,
    caption = "Forrás: IDEAL-adatbázis, saját számítás"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )






library(dplyr)

C_spring_profile_380 <- spring_features_367 %>%
  left_join(
    spring_cluster_metadata_368 %>%
      select(homeid, spring_cluster),
    by = "homeid"
  ) %>%
  group_by(spring_cluster) %>%
  summarise(
    haztartasok = n(),
    atlagos_teljesitmeny_W = round(
      mean(exp(log_mean_W), na.rm = TRUE), 1
    ),
    atlagos_homerseklet_C = round(
      mean(mean_temp_C, na.rm = TRUE), 1
    ),
    atlagos_paratartalom_pct = round(
      mean(mean_humidity_pct, na.rm = TRUE), 1
    ),
    .groups = "drop"
  )

print(C_spring_profile_380)










C_complete_comparison_381 <- C_common_sample_356 %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_W),
    by = "homeid"
  ) %>%
  left_join(
    spring_electricity_home_360 %>%
      select(homeid, spring_W = mean_W),
    by = "homeid"
  ) %>%
  group_by(cluster_4) %>%
  summarise(
    tel_W = round(mean(mean_W), 1),
    tavasz_W = round(mean(spring_W), 1),
    valtozas_pct = round(
      100 * (mean(spring_W) / mean(mean_W) - 1), 1
    ),
    .groups = "drop"
  )

print(C_complete_comparison_381)











forditott_objektumok_382 <- ls(
  pattern = "reverse|forditott|gower|pam|social|housing|kw_|wilcox|pairwise",
  ignore.case = TRUE
)

print(forditott_objektumok_382)

































cat("\n=== FORDÍTOTT KLASZTEREZÉS BEMENETI ADATAI ===\n")

cat("\nBemeneti adatkeret mérete:\n")
print(dim(reverse_cluster_data_201))

cat("\nBemeneti változók:\n")
print(names(reverse_cluster_data_201))

cat("\nVáltozók típusa:\n")
str(reverse_cluster_data_201)

cat("\n=== KLASZTEREZETT HÁZTARTÁSOK ===\n")

cat("\nKlaszterezett adatkeret mérete:\n")
print(dim(reverse_clusters_204))

cat("\nKlaszterek elemszáma:\n")
print(table(reverse_clusters_204$socio_cluster))

cat("\nAzonosítók és időszakra utaló oszlopok:\n")
print(grep(
  "homeid|date|time|period|season|winter|spring",
  names(reverse_clusters_204),
  ignore.case = TRUE,
  value = TRUE
))








library(dplyr)

cat("\n=== A 8 KIESŐ HÁZTARTÁS ===\n")

reverse_cluster_data_201 %>%
  filter(!homeid %in% reverse_clusters_204$homeid) %>%
  select(
    homeid,
    hometype,
    residents_clean,
    build_era_group,
    equivalised_income
  ) %>%
  print(n = Inf, width = Inf)

cat("\n=== HIÁNYZÓ TÁRSADALMI-LAKHATÁSI ADATOK ===\n")

reverse_cluster_data_201 %>%
  summarise(
    across(
      c(
        hometype,
        residents_clean,
        build_era_group,
        equivalised_income
      ),
      ~ sum(is.na(.x))
    )
  ) %>%
  print(width = Inf)

cat("\n=== KORÁBBI TÉLI ADATOBJEKTUMOK ===\n")

print(
  grep(
    "winter|daily|hourly|summary|household",
    ls(envir = .GlobalEnv),
    ignore.case = TRUE,
    value = TRUE
  )
)




































library(dplyr)

cat("\n=== TÉLI ADATOBJEKTUMOK OSZLOPAI ===\n")

for (nev in c(
  "winter_household_summary",
  "winter_cluster_data",
  "winter_multidomain_features"
)) {
  if (exists(nev)) {
    cat("\n", nev, ":\n")
    print(dim(get(nev)))
    print(names(get(nev)))
  }
}

cat("\n=== FORDÍTOTT MODELL ÉS TÉLI C MODELL ÖSSZEVETÉSE ===\n")

if (exists("winter_household_summary")) {
  
  kozos_oszlopok <- intersect(
    c("homeid", "mean_W", "mean_temp_C"),
    names(winter_household_summary)
  )
  
  print(
    reverse_cluster_data_201 %>%
      select(homeid, mean_W, mean_temp_C) %>%
      inner_join(
        winter_household_summary %>%
          select(all_of(kozos_oszlopok)),
        by = "homeid",
        suffix = c("_reverse", "_winter")
      ) %>%
      head(10)
  )
}


library(dplyr)

ellenorzes_386 <- reverse_cluster_data_201 %>%
  select(homeid, mean_W, mean_temp_C, share_below_18) %>%
  inner_join(
    winter_household_summary %>%
      select(homeid, mean_W, mean_temp_C, share_below_18),
    by = "homeid",
    suffix = c("_reverse", "_winter")
  )

ellenorzes_386 %>%
  summarise(
    osszehasonlitott_haztartasok = n(),
    
    teljesitmeny_egyezik = sum(
      near(mean_W_reverse, mean_W_winter)
    ),
    
    homerseklet_egyezik = sum(
      near(mean_temp_C_reverse, mean_temp_C_winter)
    ),
    
    arany_egyezik = sum(
      near(share_below_18_reverse, share_below_18_winter)
    )
  ) %>%
  print()







library(dplyr)

profil_387 <- reverse_clusters_204 %>%
  group_by(socio_cluster) %>%
  summarise(
    n = n(),
    
    atlagos_haztartasletszam =
      round(mean(residents_clean, na.rm = TRUE), 2),
    
    leggyakoribb_lakastipus =
      names(sort(table(hometype), decreasing = TRUE))[1],
    
    leggyakoribb_epitesi_idoszak =
      names(sort(table(build_era_group), decreasing = TRUE))[1],
    
    leggyakoribb_jovedelmi_kategoria =
      names(sort(table(equivalised_income), decreasing = TRUE))[1],
    
    atlagos_teljesitmeny_W =
      round(mean(mean_W, na.rm = TRUE), 1),
    
    atlagos_homerseklet_C =
      round(mean(mean_temp_C, na.rm = TRUE), 1),
    
    atlagos_18_alatti_arany_szazalek =
      round(mean(share_below_18, na.rm = TRUE) * 100, 1),
    
    .groups = "drop"
  )

print(profil_387, width = Inf)





library(ggplot2)

silhouette_adatok_388 <- data.frame(
  klaszterszam = 2:6,
  silhouette = c(0.440, 0.440, 0.482, 0.529, 0.541)
)

silhouette_abra_388 <- ggplot(
  silhouette_adatok_388,
  aes(x = factor(klaszterszam), y = silhouette)
) +
  geom_col(
    fill = "#7796A8",
    width = 0.65
  ) +
  geom_text(
    aes(label = sprintf("%.3f", silhouette)),
    vjust = -0.5,
    size = 4
  ) +
  labs(
    title = "A fordított klaszterezés silhouette-értékei",
    x = "Klaszterek száma",
    y = "Átlagos silhouette-érték"
  ) +
  scale_y_continuous(
    limits = c(0, 0.65),
    breaks = seq(0, 0.6, 0.1)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank()
  )

print(silhouette_abra_388)

ggsave(
  "forditott_klaszterezes_silhouette.png",
  plot = silhouette_abra_388,
  width = 8,
  height = 5,
  dpi = 300
)








library(ggplot2)

silhouette_adatok_388 <- data.frame(
  klaszterszam = 2:6,
  silhouette = c(0.440, 0.440, 0.482, 0.529, 0.541)
)

silhouette_abra_388 <- ggplot(
  silhouette_adatok_388,
  aes(x = klaszterszam, y = silhouette)
) +
  geom_line(
    color = "#1769AA",
    linewidth = 0.7
  ) +
  geom_point(
    color = "#1769AA",
    size = 2.5
  ) +
  geom_text(
    aes(label = sprintf("%.3f", silhouette)),
    vjust = -0.8,
    size = 3.3
  ) +
  scale_x_continuous(
    breaks = 2:6
  ) +
  scale_y_continuous(
    limits = c(0, 0.65),
    breaks = seq(0, 0.6, 0.1)
  ) +
  labs(
    title = "A fordított klaszterezés átlagos sziluettértékei",
    subtitle = "Társadalmi és lakhatási jellemzők",
    x = "Klaszterek száma",
    y = "Átlagos sziluettérték"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(
      size = 13,
      face = "plain"
    ),
    plot.subtitle = element_text(size = 11),
    panel.grid.major = element_line(
      color = "#E5E5E5",
      linewidth = 0.4
    ),
    panel.grid.minor = element_line(
      color = "#EAEAEA",
      linewidth = 0.3
    )
  )

print(silhouette_abra_388)

ggsave(
  "forditott_klaszterezes_sziluett.png",
  plot = silhouette_abra_388,
  width = 11,
  height = 6,
  dpi = 300
)








library(dplyr)
library(tidyr)

profil_reszletes_388 <- reverse_clusters_204 %>%
  select(
    socio_cluster,
    hometype,
    build_era_group,
    equivalised_income
  ) %>%
  pivot_longer(
    cols = -socio_cluster,
    names_to = "valtozo",
    values_to = "kategoria"
  ) %>%
  count(socio_cluster, valtozo, kategoria) %>%
  group_by(socio_cluster, valtozo) %>%
  mutate(
    szazalek = round(100 * n / sum(n), 1)
  ) %>%
  ungroup() %>%
  arrange(valtozo, socio_cluster, desc(szazalek))

print(profil_reszletes_388, n = Inf, width = Inf)






library(dplyr)

tesztek_389 <- lapply(
  c("mean_W", "mean_temp_C", "share_below_18"),
  function(v) {
    
    adat <- reverse_clusters_204 %>%
      filter(
        !is.na(.data[[v]]),
        !is.na(socio_cluster)
      )
    
    teszt <- kruskal.test(
      as.formula(paste(v, "~ socio_cluster")),
      data = adat
    )
    
    data.frame(
      valtozo = v,
      n = nrow(adat),
      khi_negyzet = round(unname(teszt$statistic), 3),
      szabadsagfok = unname(teszt$parameter),
      p_ertek = signif(teszt$p.value, 4)
    )
  }
)

eredmenyek_389 <- bind_rows(tesztek_389)

print(eredmenyek_389, row.names = FALSE)





cat("\n=== KORÁBBI KÉRDŐÍVES ELEMZÉSEK ===\n")

print(
  grep(
    "afford|comfort|bill|survey|question",
    ls(envir = .GlobalEnv),
    ignore.case = TRUE,
    value = TRUE
  )
)

cat("\n=== KÉRDŐÍVES ADATÁLLOMÁNY OSZLOPAI ===\n")

print(names(survey_household))

cat("\n=== KORÁBBI KÉRDŐÍVES ÖSSZESÍTÉSEK ===\n")

for (nev in c("afford_summary_324", "comfort_summary_324")) {
  if (exists(nev)) {
    cat("\n", nev, ":\n")
    print(get(nev))
  }
}



cat("\n=== KÉRDŐÍVES VÁLTOZÓK ===\n")

print(
  grep(
    "afford|comfort|warm|heat|bill|cost|difficult|homeid",
    names(survey_household),
    ignore.case = TRUE,
    value = TRUE
  )
)

cat("\n=== KORÁBBI KÉRDŐÍVES ELEMZÉSEK OBJEKTUMAI ===\n")

print(
  grep(
    "afford|comfort|survey|question",
    ls(envir = .GlobalEnv),
    ignore.case = TRUE,
    value = TRUE
  )
)



cat("\n=== FORDÍTOTT KLASZTEREZÉS KÉRDŐÍVES ADATAI ===\n")

print(dim(reverse_survey_207))
print(names(reverse_survey_207))

cat("\n=== VÁLTOZÓK SZERKEZETE ===\n")

str(reverse_survey_207)

cat("\n=== VÁLASZKATEGÓRIÁK ===\n")

for (v in c("affordability", "comfort")) {
  
  if (v %in% names(reverse_survey_207)) {
    
    cat("\n", v, ":\n")
    
    print(
      table(
        reverse_survey_207[[v]],
        useNA = "ifany"
      )
    )
  }
}

cat("\n=== KÉRDÉSEK MEGFOGALMAZÁSA ===\n")

print(survey_question_wordings)






library(dplyr)

kerdoiv_profil_394 <- reverse_survey_207 %>%
  group_by(socio_cluster) %>%
  summarise(
    haztartasok = n(),
    
    ervenyes_megfizethetoseg = sum(!is.na(affordability)),
    megfizethetoseg_atlag = round(
      mean(affordability, na.rm = TRUE), 2
    ),
    
    ervenyes_hokomfort = sum(!is.na(comfort)),
    hokomfort_atlag = round(
      mean(comfort, na.rm = TRUE), 2
    ),
    
    megfizetesi_nehezseg_pct = round(
      mean(affordability_difficulty, na.rm = TRUE) * 100, 1
    ),
    
    hokomfort_nehezseg_pct = round(
      mean(comfort_difficulty, na.rm = TRUE) * 100, 1
    ),
    
    .groups = "drop"
  )

print(kerdoiv_profil_394, width = Inf)


cat("\n=== MEGFIZETHETŐSÉG ===\n")

print(
  kruskal.test(
    affordability ~ socio_cluster,
    data = reverse_survey_207
  )
)

cat("\n=== HŐKOMFORT ===\n")

print(
  kruskal.test(
    comfort ~ socio_cluster,
    data = reverse_survey_207
  )
)



cat("\n=== HŐKOMFORT: PÁRONKÉNTI ÖSSZEHASONLÍTÁS ===\n")

comfort_pairs_396 <- pairwise.wilcox.test(
  x = reverse_survey_207$comfort,
  g = reverse_survey_207$socio_cluster,
  p.adjust.method = "holm",
  exact = FALSE
)

print(comfort_pairs_396)



cat("\n=== MEGFIZETHETŐSÉGI INDIKÁTOR ===\n")

print(
  table(
    reverse_survey_207$affordability,
    reverse_survey_207$affordability_difficulty,
    useNA = "ifany"
  )
)

cat("\n=== HŐKOMFORT-INDIKÁTOR ===\n")

print(
  table(
    reverse_survey_207$comfort,
    reverse_survey_207$comfort_difficulty,
    useNA = "ifany"
  )
)






cat("\n=== VILLAMOS TELJESÍTMÉNY: PÁRONKÉNTI ÖSSZEHASONLÍTÁS ===\n")

power_pairs_399 <- pairwise.wilcox.test(
  x = reverse_clusters_204$mean_W,
  g = reverse_clusters_204$socio_cluster,
  p.adjust.method = "holm",
  exact = FALSE
)

print(power_pairs_399)




library(cluster)
library(dplyr)

pam_comparison_400 <- lapply(2:8, function(k) {
  
  model <- pam(
    x = gower_dist_202,
    k = k,
    diss = TRUE
  )
  
  data.frame(
    k = k,
    silhouette = model$silinfo$avg.width,
    min_cluster_size = min(table(model$clustering)),
    max_cluster_size = max(table(model$clustering))
  )
  
}) %>%
  bind_rows()

print(pam_comparison_400)



ls(
  pattern = "gower|dist|pam|reverse",
  ignore.case = TRUE
)




ls(pattern = "[Gg]ower|[Dd]ist|[Pp]am|[Rr]everse")






library(cluster)
library(dplyr)

pam_comparison_402 <- lapply(2:8, function(k) {
  
  model <- pam(
    x = gower_202,
    k = k,
    diss = TRUE
  )
  
  data.frame(
    k = k,
    silhouette = round(model$silinfo$avg.width, 4),
    min_cluster_size = min(table(model$clustering)),
    max_cluster_size = max(table(model$clustering))
  )
  
}) %>%
  bind_rows()

print(pam_comparison_402)





library(cluster)

for (k in 6:8) {
  
  model <- pam(
    x = gower_202,
    k = k,
    diss = TRUE
  )
  
  cat("\n===", k, "KLASZTERES MODELL ===\n")
  print(table(model$clustering))
  
}






library(dplyr)
library(cluster)

for (k in 7:8) {
  
  model <- pam(
    x = gower_202,
    k = k,
    diss = TRUE
  )
  
  cat("\n===", k, "KLASZTERES MODELL PROFILJA ===\n")
  
  profil <- reverse_complete_202 %>%
    mutate(cluster = factor(model$clustering)) %>%
    group_by(cluster) %>%
    summarise(
      n = n(),
      atlag_letszam = round(mean(residents_clean), 2),
      fo_lakastipus = names(sort(table(hometype), decreasing = TRUE))[1],
      fo_epitesi_idoszak = names(sort(table(build_era_group), decreasing = TRUE))[1],
      fo_jovedelem = names(sort(table(equivalised_income), decreasing = TRUE))[1],
      .groups = "drop"
    )
  
  print(profil, width = Inf)
}






library(dplyr)
library(cluster)

pam8_405 <- pam(
  x = gower_202,
  k = 8,
  diss = TRUE
)

reverse8_405 <- reverse_complete_202 %>%
  mutate(cluster8 = factor(pam8_405$clustering)) %>%
  left_join(
    reverse_cluster_data_201 %>%
      select(homeid, mean_W, mean_temp_C, share_below_18),
    by = "homeid"
  )

reverse8_summary_405 <- reverse8_405 %>%
  group_by(cluster8) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W), 1),
    mean_temp_C = round(mean(mean_temp_C), 1),
    below_18_pct = round(mean(share_below_18) * 100, 1),
    .groups = "drop"
  )

print(reverse8_summary_405, width = Inf)




names(reverse8_405)






library(dplyr)

reverse8_summary_406 <- reverse8_405 %>%
  group_by(cluster8) %>%
  summarise(
    n = n(),
    mean_W = round(mean(mean_W.x, na.rm = TRUE), 1),
    mean_temp_C = round(mean(mean_temp_C.x, na.rm = TRUE), 1),
    below_18_pct = round(mean(share_below_18.x, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  )

print(reverse8_summary_406, width = Inf)





ls(pattern = "kmeans|cluster|scaled|features|winter", ignore.case = TRUE)




# Megkeressük az R-környezetben azokat az objektumokat,
# amelyek neve a korábbi klaszterezéshez kapcsolódhat.
# Ezek között keressük az eredeti k-means bemeneti adatmátrixát.

ls(
  pattern = "kmeans|cluster|scaled|features|winter",
  ignore.case = TRUE
)




# Megkeressük a korábbi klaszterezéshez kapcsolódó objektumokat.
# Az ls() kilistázza az objektumok neveit.
# A grep() kiszűri a releváns neveket.
# Az ignore.case = TRUE figyelmen kívül hagyja a kis- és nagybetűket.

grep(
  pattern = "kmeans|cluster|scaled|features|winter",
  x = ls(),
  ignore.case = TRUE,
  value = TRUE
)



# Ellenőrizzük a korábbi klaszterezéshez kapcsolódó
# három objektum méretét és típusát.
# A cél az eredeti 154 háztartás és 27 változó azonosítása.

lapply(
  list(
    cluster_matrix = cluster_matrix,
    profile_scaled = profile_scaled,
    extra_scaled = extra_scaled
  ),
  function(x) {
    list(
      meret = dim(x),
      tipus = class(x),
      valtozok = colnames(x)
    )
  }
)






# Egyesítjük a 24 órás fogyasztási profilt
# és a 3 kiegészítő fogyasztási változót.
# Ellenőrizzük, hogy nincs-e hiányzó vagy végtelen érték.
# Az eredeti objektumokat nem módosítjuk.

ward_input <- cbind(profile_scaled, extra_scaled)

list(
  meret = dim(ward_input),
  hianyzo_ertekek = sum(is.na(ward_input)),
  nem_veges_ertekek = sum(!is.finite(ward_input)),
  valtozok = colnames(ward_input)
)




# Megvizsgáljuk a korábban elmentett k-means modell bemeneti adatait.
# Ellenőrizzük a változók számát és a klaszterek számát.
# Így biztosíthatjuk a két módszer összehasonlíthatóságát.

list(
  kmeans_valtozok_szama = ncol(kmeans_299$centers),
  kmeans_klaszterek_szama = nrow(kmeans_299$centers),
  kmeans_valtozok = colnames(kmeans_299$centers),
  ward_valtozok = colnames(ward_input),
  azonos_valtozok = identical(
    colnames(kmeans_299$centers),
    colnames(ward_input)
  )
)




# Megkeressük az R-környezetben az összes kmeans típusú objektumot.
# Mindegyiknél kiírjuk a klaszterek, a változók
# és a besorolt háztartások számát.

kmeans_objektumok <- Filter(
  function(x) inherits(x, "kmeans"),
  mget(ls(), envir = .GlobalEnv)
)

data.frame(
  objektum = names(kmeans_objektumok),
  klaszterek = sapply(kmeans_objektumok, function(x) nrow(x$centers)),
  valtozok = sapply(kmeans_objektumok, function(x) ncol(x$centers)),
  haztartasok = sapply(kmeans_objektumok, function(x) length(x$cluster))
)




# Ellenőrizzük, hogy az eredeti négyklaszteres k-means modell
# és a Ward-elemzéshez előkészített mátrix
# ugyanazt a 27 változót tartalmazza-e, azonos sorrendben.

list(
  azonos_valtozok = identical(
    colnames(cluster_C4$centers),
    colnames(ward_input)
  ),
  eredeti_valtozok = colnames(cluster_C4$centers),
  ward_valtozok = colnames(ward_input)
  
  
  
)







# Kiszámítjuk a 154 háztartás közötti euklideszi távolságokat
# a 27 standardizált fogyasztási változó alapján.

ward_dist <- dist(ward_input, method = "euclidean")

# Elvégezzük a Ward-féle hierarchikus klaszterezést.
# A ward.D2 módszer a csoportokon belüli szóródás
# növekedésének minimalizálására törekszik.

ward_model <- hclust(ward_dist, method = "ward.D2")

# Megjelenítjük a modell alapadatait.

print(ward_model)





# Euklideszi távolság számítása a háztartások között
ward_dist <- dist(ward_input, method = "euclidean")

# Hierarchikus klaszterezés Ward-módszerrel
ward_model <- hclust(ward_dist, method = "ward.D2")


# Megjelenítjük a Ward-féle hierarchikus klaszterezés fáját.
# A függőleges tengely az összevonások magasságát mutatja.
# A nagyobb ugrások lehetséges klaszterhatárokat jelezhetnek.

plot(
  ward_model,
  labels = FALSE,
  hang = -1,
  main = "Háztartások hierarchikus klaszterezése – Ward-módszer",
  xlab = "Háztartások",
  ylab = "Összevonási magasság"
)



# Betöltjük a silhouette-mutató számításához szükséges csomagot.
library(cluster)

# Megvizsgáljuk a 2–10 klaszteres hierarchikus megoldásokat.
# Minden klaszterszámhoz kiszámítjuk az átlagos silhouette-értéket.
# A klasztereket a már elkészült Ward-féle dendrogramból vágjuk ki.

ward_silhouette <- sapply(2:10, function(k) {
  klaszterek <- cutree(ward_model, k = k)
  mean(silhouette(klaszterek, ward_dist)[, "sil_width"])
})

# Táblázatban megjelenítjük az eredményeket.
data.frame(
  klaszterek_szama = 2:10,
  atlagos_silhouette = round(ward_silhouette, 4)
)



# A hierarchikus fát három, illetve hat klaszterre vágjuk.
# Ezzel minden háztartáshoz hozzárendelünk egy klaszterazonosítót.

ward_k3 <- cutree(ward_model, k = 3)
ward_k6 <- cutree(ward_model, k = 6)

# Megvizsgáljuk, hány háztartás tartozik az egyes klaszterekbe.
# A nagyon kicsi csoportok külön figyelmet igényelnek.

list(
  harom_klaszter = table(ward_k3),
  hat_klaszter = table(ward_k6)
)





# A háromklaszteres besorolást hozzárendeljük
# a 154 háztartás standardizált fogyasztási változóihoz.

ward_k3_data <- data.frame(
  klaszter = ward_k3,
  ward_input
)

# Kiszámítjuk mind a 27 változó klaszterenkénti átlagát.
# Mivel standardizált változókkal dolgozunk,
# a pozitív érték átlag feletti, a negatív átlag alatti
# értéket jelent az adott változó esetében.

ward_k3_means <- aggregate(
  . ~ klaszter,
  data = ward_k3_data,
  FUN = mean
)

# Elsőként a három kiegészítő fogyasztási jellemzőt vizsgáljuk.
# Ezek segítenek a klaszterek kezdeti értelmezésében.

ward_k3_means[
  ,
  c(
    "klaszter",
    "log_mean_W",
    "cv_W",
    "weekend_weekday_ratio"
  )
]




# 8. R-LÉPÉS – A három hierarchikus klaszter napi fogyasztási profilja
# A 24 órás, standardizált fogyasztási változó átlagát ábrázoljuk.
# Az ábra megmutatja, mely napszakokban térnek el a klaszterek.

# Kiválasztjuk a 24 órás profilváltozót.
oras_valtozok <- paste0("hour_", 0:23)

# Ábrázoljuk a három klaszter átlagos profilját.
matplot(
  x = 0:23,
  y = t(as.matrix(ward_k3_means[, oras_valtozok])),
  type = "l",
  lty = 1,
  lwd = 2,
  col = c("steelblue", "firebrick", "darkgreen"),
  xlab = "A nap órája",
  ylab = "Standardizált fogyasztási profil",
  main = "A három hierarchikus klaszter napi fogyasztási profilja"
)

# Jelmagyarázat a klaszterek háztartásszámával.
legend(
  "topright",
  legend = c("1. klaszter (n=69)", "2. klaszter (n=25)", "3. klaszter (n=60)"),
  col = c("steelblue", "firebrick", "darkgreen"),
  lty = 1,
  lwd = 2,
  bty = "n"
)




# 9. R-LÉPÉS – A hétköznapi és hétvégi profilok adatainak keresése
# Megkeressük azokat az objektumokat, amelyek 48 változót tartalmaznak.
# Ezek között lehet a korábban elkészített,
# 24 hétköznapi + 24 hétvégi órás fogyasztási mátrix.

profil48_objektumok <- Filter(
  function(x) {
    (is.matrix(x) || is.data.frame(x)) &&
      ncol(x) == 48
  },
  mget(ls(), envir = .GlobalEnv)
)

# Megjelenítjük az objektumok nevét és háztartásszámát.
data.frame(
  objektum = names(profil48_objektumok),
  haztartasok = sapply(profil48_objektumok, nrow)
)



# 10. R-LÉPÉS – A hétköznapi és hétvégi profilok ellenőrzése
# Megnézzük a két korábbi objektum változóneveit,
# a háztartásazonosítókat és a hiányzó értékek számát.
# A kód nem módosítja az adatokat.

list(
  normalized_valtozok = colnames(normalized_profiles_297),
  matrix_valtozok = colnames(profile_matrix_297),
  normalized_azonositok = head(rownames(normalized_profiles_297)),
  matrix_azonositok = head(rownames(profile_matrix_297)),
  normalized_hianyzo = sum(is.na(normalized_profiles_297)),
  matrix_hianyzo = sum(is.na(profile_matrix_297))
)




# 11. R-LÉPÉS – A hétköznapi és hétvégi profilok forrásának keresése
# Megkeressük azokat az adatkereteket és mátrixokat,
# amelyek pontosan 134 háztartást tartalmaznak.
# Ezek között lehet az a tábla, amelyből a 48 változós
# fogyasztási profilokat korábban előállítottuk.
# A kód nem módosít semmilyen adatot.

adatok_134 <- Filter(
  function(x) {
    (is.data.frame(x) || is.matrix(x)) &&
      nrow(x) == 134
  },
  mget(ls(), envir = .GlobalEnv)
)

# Megjelenítjük az objektumok nevét,
# változóinak számát és az első hat változónevet.

data.frame(
  objektum = names(adatok_134),
  valtozok_szama = sapply(adatok_134, ncol),
  elso_valtozok = sapply(
    adatok_134,
    function(x) paste(head(colnames(x), 6), collapse = ", ")
  ),
  row.names = NULL
)
