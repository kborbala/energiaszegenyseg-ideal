# Adatok

Az adatokat a tárhely nem tartalmazza. Az elemzés az IDEAL Household Energy Dataset nyilvános adatbázisára épül:

- Az adatbázis: Goddard, N. és munkatársai (2021): The IDEAL Household Energy Dataset. Edinburgh DataShare. https://doi.org/10.7488/ds/2836
- A leírása: Pullinger, M. és munkatársai (2021): The IDEAL household energy dataset, electricity, gas, contextual sensor data and survey data for 255 UK homes. *Scientific Data* 8, 146. https://doi.org/10.1038/s41597-021-00921-y

A felhasználási feltételeket az Edinburgh DataShare oldalán érdemes ellenőrizni.

A letöltött és kicsomagolt mappa elérési útját az `R/00_beallitasok.R` fájlban az `ideal_mappa` változónak kell megadni. A szkriptek ezen belül a következő almappákat használják:

- `sensordata` – a szenzoros mérések,
- `kibontás/auxiliarydata/hourly_readings` – az órás összesítő adatok,
- `metadata_and_surveys_extracted` – a háztartási metaadatok és a kérdőívek.

A kültéri hőmérsékleti adatokat a szkriptek az Open-Meteo archív API-jából (ERA5 reanalízis) töltik le, ehhez internetkapcsolat kell.
