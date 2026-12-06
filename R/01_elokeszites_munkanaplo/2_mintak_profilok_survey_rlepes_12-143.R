# Az eredeti munkanapló (harmadik ideal3.R) 2. része, 14334–19978. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").

# 12. R-LÉPÉS – A két vizsgálati minta összehasonlítása
# Megnézzük a korábbi 134 háztartás azonosítóit,
# valamint a jelenlegi 154 háztartásos minta szerkezetét.
# Egyelőre nem kapcsolunk össze adatokat,
# és nem módosítunk meglévő objektumokat.

list(
  profil_134 = list(
    haztartasok = nrow(hourly_profiles_296),
    egyedi_azonositok = length(unique(hourly_profiles_296$homeid)),
    elso_azonositok = head(hourly_profiles_296$homeid)
  ),
  teli_minta_154 = list(
    meret = dim(winter_cluster_features),
    valtozok = colnames(winter_cluster_features),
    elso_sorok = head(winter_cluster_features, 3)
  )
)





# 13. R-LÉPÉS – A 134 és 154 háztartásos minta összehasonlítása
# Azonosítjuk a közös háztartásokat és az eltéréseket.
# A kód nem módosítja az eredeti adatállományokat.

# A két minta háztartásazonosítói
id_154 <- unique(winter_cluster_features$homeid)
id_134 <- unique(hourly_profiles_296$homeid)

# Megvizsgáljuk a két minta átfedését.
data.frame(
  mutato = c(
    "Téli minta",
    "Hétköznap-hétvége minta",
    "Mindkét mintában szerepel",
    "Csak a téli mintában szerepel",
    "Csak a hétköznap-hétvége mintában szerepel"
  ),
  haztartasok = c(
    length(id_154),
    length(id_134),
    length(intersect(id_154, id_134)),
    length(setdiff(id_154, id_134)),
    length(setdiff(id_134, id_154))
  )
)





# 14. R-LÉPÉS – A 48 változós profilokból kimaradt háztartások
# Azonosítjuk azt a 20 háztartást, amely szerepel
# a téli mintában, de nincs benne a korábbi
# hétköznapi–hétvégi fogyasztási profilok között.
# A meglévő adatokat nem módosítjuk.

kimaradt_20 <- setdiff(id_154, id_134)

# Megjelenítjük a kimaradt háztartások azonosítóit.
print(kimaradt_20)






# 15. R-LÉPÉS – A kimaradt 20 háztartás fogyasztási adatainak ellenőrzése
# Megvizsgáljuk, hogy a 154 háztartásos téli adatállományban
# hiányoznak-e fogyasztási mutatók a 20 kimaradt háztartásnál.
# Az eredeti adatokat nem módosítjuk.

# Kiválasztjuk a kimaradt háztartások adatait.
kimaradt_adatok <- winter_cluster_features[
  winter_cluster_features$homeid %in% kimaradt_20,
]

# Megszámoljuk a hiányzó értékeket változónként.
data.frame(
  valtozo = names(kimaradt_adatok),
  hianyzo_ertekek = sapply(kimaradt_adatok, function(x) sum(is.na(x)))
)




# 16. R-LÉPÉS – A fogyasztási idősoros adatállományok keresése
# Megkeressük a környezetben azokat az adatkereteket,
# amelyek háztartásazonosítót tartalmaznak és legalább
# 1000 sorból állnak.
# Ezek között kereshetjük az órás fogyasztási alapadatokat.
# A kód semmit nem módosít.

idosoros_adatok <- Filter(
  function(x) {
    is.data.frame(x) &&
      nrow(x) >= 1000 &&
      "homeid" %in% names(x)
  },
  mget(ls(), envir = .GlobalEnv)
)

# Kiírjuk az objektumok nevét, méretét és első változóit.
data.frame(
  objektum = names(idosoros_adatok),
  sorok = sapply(idosoros_adatok, nrow),
  oszlopok = sapply(idosoros_adatok, ncol),
  elso_valtozok = sapply(
    idosoros_adatok,
    function(x) paste(head(names(x), 8), collapse = ", ")
  ),
  row.names = NULL
)



# 17. R-LÉPÉS – A téli fogyasztási adatok hétköznapi és hétvégi lefedettsége
# Megszámoljuk, hány különböző hétköznapon és hétvégi napon
# rendelkezünk fogyasztási megfigyelésekkel háztartásonként.
# A meglévő objektumokat nem módosítjuk.

library(dplyr)

teli_napok_ellenorzes <- winter_electricity %>%
  mutate(
    datum = as.Date(datetime),
    het_napja = as.POSIXlt(datum)$wday,
    naptipus = if_else(
      het_napja %in% c(0, 6),
      "hetvege",
      "hetkoznap"
    )
  ) %>%
  group_by(homeid, naptipus) %>%
  summarise(
    napok_szama = n_distinct(datum),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = naptipus,
    values_from = napok_szama,
    values_fill = 0
  )

# Csak a 154 háztartásos téli mintát vizsgáljuk.
teli_napok_ellenorzes <- winter_cluster_features %>%
  select(homeid) %>%
  left_join(teli_napok_ellenorzes, by = "homeid") %>%
  mutate(
    hetkoznap = coalesce(hetkoznap, 0L),
    hetvege = coalesce(hetvege, 0L)
  )

# Összefoglaljuk a mérési napok számát.
summary(teli_napok_ellenorzes[, c("hetkoznap", "hetvege")])

# Megszámoljuk, hány háztartásnál van legalább
# 10 hétköznapi és 4 hétvégi mérési nap.
sum(
  teli_napok_ellenorzes$hetkoznap >= 10 &
    teli_napok_ellenorzes$hetvege >= 4
)





# 18. R-LÉPÉS – A 48 órás fogyasztási profil lefedettsége
# Háztartásonként és naptípusonként megszámoljuk,
# hogy minden órához hány fogyasztási megfigyelés tartozik.
# Az eredeti adatállományt nem módosítjuk.

library(dplyr)
library(tidyr)

oras_lefedettseg_18 <- winter_electricity %>%
  filter(homeid %in% winter_cluster_features$homeid) %>%
  mutate(
    datum = as.Date(datetime),
    het_napja = as.POSIXlt(datum)$wday,
    naptipus = if_else(
      het_napja %in% c(0, 6),
      "hetvege",
      "hetkoznap"
    ),
    ora = as.POSIXlt(datetime)$hour
  ) %>%
  group_by(homeid, naptipus, ora) %>%
  summarise(
    megfigyelesek = sum(!is.na(electricity_W)),
    .groups = "drop"
  ) %>%
  complete(
    homeid = winter_cluster_features$homeid,
    naptipus = c("hetkoznap", "hetvege"),
    ora = 0:23,
    fill = list(megfigyelesek = 0)
  )

# Megnézzük, mennyi a legkisebb óránkénti lefedettség
# egy-egy háztartáson belül.
haztartasi_minimum_18 <- oras_lefedettseg_18 %>%
  group_by(homeid) %>%
  summarise(
    minimum_megfigyeles = min(megfigyelesek),
    .groups = "drop"
  )

summary(haztartasi_minimum_18$minimum_megfigyeles)

# Hány háztartásnál van minden órára legalább
# 10 érvényes fogyasztási megfigyelés?
sum(haztartasi_minimum_18$minimum_megfigyeles >= 10)



# 19. R-LÉPÉS – A 48 változós fogyasztási profilok előállítása
# A téli órás fogyasztási adatokból külön átlagos
# hétköznapi és hétvégi profilt készítünk.
# Az eredeti adatokat és korábbi modelleket nem módosítjuk.

library(dplyr)
library(tidyr)

teli_profilok_48_19 <- winter_electricity %>%
  filter(homeid %in% winter_cluster_features$homeid) %>%
  mutate(
    datum = as.Date(datetime),
    het_napja = as.POSIXlt(datum)$wday,
    naptipus = if_else(
      het_napja %in% c(0, 6),
      "weekend",
      "weekday"
    ),
    ora = as.POSIXlt(datetime)$hour
  ) %>%
  group_by(homeid, naptipus, ora) %>%
  summarise(
    atlag_W = mean(electricity_W, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    valtozo = sprintf("%s_hour_%02d", naptipus, ora)
  ) %>%
  select(homeid, valtozo, atlag_W) %>%
  pivot_wider(
    names_from = valtozo,
    values_from = atlag_W
  ) %>%
  arrange(homeid)

# Ellenőrizzük a háztartások és változók számát.
dim(teli_profilok_48_19)

# Ellenőrizzük a hiányzó és nem véges értékeket.
sum(is.na(teli_profilok_48_19))
sum(!is.finite(as.matrix(teli_profilok_48_19[, -1])))


# 20. R-LÉPÉS – A 48 órás fogyasztási profil normalizálása
# Minden háztartás fogyasztási értékeit elosztjuk
# a saját 48 órakategóriájának átlagával.
# A korábbi adatállományokat nem módosítjuk.

# Kiválasztjuk a 48 fogyasztási változót.
profil_matrix_20 <- as.matrix(teli_profilok_48_19[, -1])

# Kiszámítjuk a háztartásonkénti átlagokat.
haztartasi_atlag_20 <- rowMeans(profil_matrix_20)

# Normalizáljuk a profilokat.
normalizalt_profilok_20 <- sweep(
  profil_matrix_20,
  1,
  haztartasi_atlag_20,
  FUN = "/"
)

# Ellenőrizzük az eredményt.
dim(normalizalt_profilok_20)

summary(haztartasi_atlag_20)

sum(!is.finite(normalizalt_profilok_20))

summary(rowMeans(normalizalt_profilok_20))


# 21. R-LÉPÉS – A normalizált fogyasztási profilok ellenőrzése
# Megvizsgáljuk az értékek eloszlását és a legnagyobb
# háztartásonkénti fogyasztási csúcsokat.
# Nem módosítjuk a normalizált adatokat.

# Az összes normalizált fogyasztási érték eloszlása
summary(as.vector(normalizalt_profilok_20))

# Háztartásonként a legmagasabb normalizált érték
haztartasi_csucs_21 <- apply(
  normalizalt_profilok_20,
  1,
  max
)

summary(haztartasi_csucs_21)

# Az öt legmagasabb csúccsal rendelkező háztartás
data.frame(
  homeid = teli_profilok_48_19$homeid,
  maximalis_relativ_fogyasztas = haztartasi_csucs_21
) |>
  dplyr::arrange(dplyr::desc(maximalis_relativ_fogyasztas)) |>
  head(5)




# 22. R-LÉPÉS – Ward-féle hierarchikus klaszterezés
# A 154 háztartás 48 normalizált fogyasztási
# profilváltozójából euklideszi távolságot számítunk.
# Ezután Ward.D2 módszerrel hierarchikus modellt készítünk.
# A korábbi modelleket nem módosítjuk.

# Euklideszi távolságmátrix létrehozása
ward_tavolsag_22 <- dist(
  normalizalt_profilok_20,
  method = "euclidean"
)

# Hierarchikus klasztermodell létrehozása
ward_modell_22 <- hclust(
  ward_tavolsag_22,
  method = "ward.D2"
)

# A modell ellenőrzése
ward_modell_22$method
length(ward_modell_22$order)
range(ward_modell_22$height)

# Dendrogram megjelenítése
plot(
  ward_modell_22,
  labels = FALSE,
  main = "Téli fogyasztási profilok – Ward.D2 (154 háztartás)",
  xlab = "Háztartások",
  ylab = "Összevonási magasság"
)




# 23. R-LÉPÉS – Sziluettmutatók kiszámítása
# A 2–10 klaszteres Ward-megoldásokat hasonlítjuk össze.
# A már elkészült modellt és távolságmátrixot használjuk.
# A korábbi objektumokat nem módosítjuk.

library(cluster)

ward_sziluett_23 <- sapply(2:10, function(k) {
  
  # A dendrogram felosztása k klaszterre
  besorolas <- cutree(ward_modell_22, k = k)
  
  # Az átlagos sziluettérték kiszámítása
  mean(
    silhouette(besorolas, ward_tavolsag_22)[, "sil_width"]
  )
})

# Az eredmények megjelenítése
data.frame(
  klaszterek_szama = 2:10,
  atlagos_sziluett = round(ward_sziluett_23, 4)
)




# 24. R-LÉPÉS – Klaszterméretek összehasonlítása
# Megvizsgáljuk, hogyan oszlik meg a 154 háztartás
# a 3 és a 4 klaszteres Ward-megoldásban.
# A meglévő modelleket nem módosítjuk.

# Háztartások besorolása
ward_k3_24 <- cutree(ward_modell_22, k = 3)
ward_k4_24 <- cutree(ward_modell_22, k = 4)

# Klaszterenkénti háztartásszám
cat("3 klaszteres megoldás:\n")
print(table(ward_k3_24))

cat("\n4 klaszteres megoldás:\n")
print(table(ward_k4_24))

# Megnézzük, hogyan válik szét a 3 klaszteres
# megoldás egyik csoportja a 4 klaszteres változatban.
cat("\nA két besorolás kereszttáblája:\n")
print(table(
  harom_klaszter = ward_k3_24,
  negy_klaszter = ward_k4_24
))




# 25. R-LÉPÉS – A négytagú klaszter ellenőrzése
# Azonosítjuk a 4. klaszter háztartásait,
# és megvizsgáljuk a normalizált fogyasztási csúcsaikat.
# Nem módosítjuk a korábbi modelleket.

negyes_klaszter_25 <- data.frame(
  homeid = teli_profilok_48_19$homeid,
  klaszter = ward_k4_24,
  maximalis_relativ_fogyasztas = haztartasi_csucs_21
)

# Csak a négytagú klaszter háztartásait jelenítjük meg.
negyes_klaszter_25 |>
  dplyr::filter(klaszter == 4) |>
  dplyr::arrange(
    dplyr::desc(maximalis_relativ_fogyasztas)
  )


# 26. R-LÉPÉS – A három klaszter átlagos fogyasztási profilja
# A 48 normalizált változóból klaszterenként átlagot számítunk.
# Külön ábrázoljuk a hétköznapi és hétvégi órákat.
# A meglévő modelleket nem módosítjuk.

library(dplyr)
library(tidyr)
library(ggplot2)

# Klaszterazonosítók hozzáadása
profilok_k3_26 <- as.data.frame(normalizalt_profilok_20) %>%
  mutate(klaszter = factor(ward_k3_24))

# Átalakítás hosszú formátumba és klaszterátlagok számítása
atlagprofilok_26 <- profilok_k3_26 %>%
  pivot_longer(
    cols = -klaszter,
    names_to = "valtozo",
    values_to = "relativ_fogyasztas"
  ) %>%
  mutate(
    naptipus = if_else(
      grepl("^weekday", valtozo),
      "Hétköznap",
      "Hétvége"
    ),
    ora = as.integer(sub(".*_hour_", "", valtozo))
  ) %>%
  group_by(klaszter, naptipus, ora) %>%
  summarise(
    atlag = mean(relativ_fogyasztas),
    .groups = "drop"
  )

# A három klaszter fogyasztási görbéinek ábrázolása
ggplot(
  atlagprofilok_26,
  aes(x = ora, y = atlag, color = klaszter)
) +
  geom_line(linewidth = 1.1) +
  facet_wrap(~naptipus, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "A három Ward-klaszter fogyasztási profilja",
    x = "Óra",
    y = "Relatív villamosenergia-fogyasztás",
    color = "Klaszter"
  ) +
  theme_minimal()




# 27. R-LÉPÉS – Hétköznapi és hétvégi fogyasztás összehasonlítása
# A három Ward-klaszterben megvizsgáljuk a hétvégi
# és hétköznapi átlagfogyasztás arányát.
# A meglévő modelleket nem módosítjuk.

library(dplyr)

ward_aranyok_27 <- winter_cluster_features %>%
  select(homeid, weekend_weekday_ratio) %>%
  left_join(
    data.frame(
      homeid = teli_profilok_48_19$homeid,
      klaszter = ward_k3_24
    ),
    by = "homeid"
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    atlagos_arany = mean(weekend_weekday_ratio, na.rm = TRUE),
    median_arany = median(weekend_weekday_ratio, na.rm = TRUE),
    szoras = sd(weekend_weekday_ratio, na.rm = TRUE),
    .groups = "drop"
  )

print(ward_aranyok_27)


# 28. R-LÉPÉS – Fogyasztási szint és ingadozás klaszterenként
# A három Ward-klaszter abszolút fogyasztását és
# fogyasztási ingadozását hasonlítjuk össze.
# Ezek a változók nem szerepeltek a klaszterképzésben.
# A korábbi modelleket nem módosítjuk.

library(dplyr)

ward_fogyasztas_28 <- winter_cluster_features %>%
  select(homeid, mean_W, cv_W) %>%
  left_join(
    data.frame(
      homeid = teli_profilok_48_19$homeid,
      klaszter = ward_k3_24
    ),
    by = "homeid"
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    atlagos_fogyasztas_W = mean(mean_W),
    median_fogyasztas_W = median(mean_W),
    atlagos_cv = mean(cv_W),
    median_cv = median(cv_W),
    .groups = "drop"
  )

print(ward_fogyasztas_28)



# 29. R-LÉPÉS – Beltéri hőmérsékleti adatok lefedettsége
# Ellenőrizzük, hány háztartásnál áll rendelkezésre
# érvényes téli beltéri hőmérsékleti megfigyelés.
# Nem módosítjuk a korábbi objektumokat.

library(dplyr)

homerseklet_lefedettseg_29 <- winter_temperature_hourly %>%
  filter(homeid %in% winter_cluster_features$homeid) %>%
  group_by(homeid) %>%
  summarise(
    ervenyes_orak = sum(is.finite(temperature_C)),
    .groups = "drop"
  )

# A teljes, 154 háztartásos mintához viszonyítunk.
homerseklet_lefedettseg_29 <- winter_cluster_features %>%
  select(homeid) %>%
  left_join(homerseklet_lefedettseg_29, by = "homeid") %>%
  mutate(ervenyes_orak = coalesce(ervenyes_orak, 0L))

# A lefedettség összefoglalása
summary(homerseklet_lefedettseg_29$ervenyes_orak)

# Hány háztartás rendelkezik legalább 1000 érvényes órával?
sum(homerseklet_lefedettseg_29$ervenyes_orak >= 1000)



# 30. R-LÉPÉS – Beltéri hőmérséklet klaszterenként
# Háztartásonként kiszámítjuk az átlagos téli hőmérsékletet,
# majd a három Ward-klaszter szerint összesítjük.
# A meglévő modelleket nem módosítjuk.

library(dplyr)

# Háztartásonkénti átlaghőmérséklet
haztartasi_homerseklet_30 <- winter_temperature_hourly %>%
  filter(
    homeid %in% winter_cluster_features$homeid,
    is.finite(temperature_C)
  ) %>%
  group_by(homeid) %>%
  summarise(
    atlag_homerseklet_C = mean(temperature_C),
    .groups = "drop"
  )

# Összekapcsolás a háromklaszteres besorolással
ward_homerseklet_30 <- data.frame(
  homeid = teli_profilok_48_19$homeid,
  klaszter = ward_k3_24
) %>%
  left_join(haztartasi_homerseklet_30, by = "homeid") %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    atlag_C = mean(atlag_homerseklet_C, na.rm = TRUE),
    median_C = median(atlag_homerseklet_C, na.rm = TRUE),
    szoras_C = sd(atlag_homerseklet_C, na.rm = TRUE),
    minimum_C = min(atlag_homerseklet_C, na.rm = TRUE),
    maximum_C = max(atlag_homerseklet_C, na.rm = TRUE),
    .groups = "drop"
  )

print(ward_homerseklet_30)




# 31. R-LÉPÉS – Hőmérsékleti különbségek statisztikai vizsgálata
# A háztartási átlaghőmérsékleteket hasonlítjuk össze.
# Minden háztartás egy megfigyelésként szerepel.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

homerseklet_teszt_31 <- data.frame(
  homeid = teli_profilok_48_19$homeid,
  klaszter = factor(ward_k3_24)
) %>%
  left_join(haztartasi_homerseklet_30, by = "homeid")

# Ellenőrizzük, hogy mind a 154 háztartás szerepel-e.
table(homerseklet_teszt_31$klaszter)
sum(is.na(homerseklet_teszt_31$atlag_homerseklet_C))

# Kruskal–Wallis-próba
kruskal.test(
  atlag_homerseklet_C ~ klaszter,
  data = homerseklet_teszt_31
)




# 32. R-LÉPÉS – Páronkénti hőmérsékleti összehasonlítás
# A három Ward-klaszter háztartási átlaghőmérsékletét
# páronként hasonlítjuk össze.
# Holm-korrekciót alkalmazunk a többszörös tesztelésre.
# A korábbi adatokat és modelleket nem módosítjuk.

homerseklet_parok_32 <- pairwise.wilcox.test(
  x = homerseklet_teszt_31$atlag_homerseklet_C,
  g = homerseklet_teszt_31$klaszter,
  p.adjust.method = "holm",
  exact = FALSE
)

print(homerseklet_parok_32)





# 33. R-LÉPÉS – 18 °C alatti átlaghőmérséklet klaszterenként
# Megvizsgáljuk, hány háztartás átlagos téli
# beltéri hőmérséklete marad 18 °C alatt.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

homerseklet_kuszob_33 <- homerseklet_teszt_31 %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    tizennyolc_alatt = sum(atlag_homerseklet_C < 18),
    arany_szazalek = round(
      100 * mean(atlag_homerseklet_C < 18), 1
    ),
    .groups = "drop"
  )

print(homerseklet_kuszob_33)




# 34. R-LÉPÉS – Klasztertagság és 18 °C alatti átlaghőmérséklet
# Khi-négyzet-próbával vizsgáljuk a két változó kapcsolatát.
# Ellenőrizzük a várható cellagyakoriságokat is.
# A korábbi objektumokat nem módosítjuk.

homerseklet_tabla_34 <- table(
  Klaszter = homerseklet_teszt_31$klaszter,
  Homerseklet_18_alatt =
    homerseklet_teszt_31$atlag_homerseklet_C < 18
)

print(homerseklet_tabla_34)

khinegyzet_34 <- chisq.test(
  homerseklet_tabla_34,
  correct = FALSE
)

print(khinegyzet_34)

# A próba alkalmazhatóságának ellenőrzése
print(khinegyzet_34$expected)






# 35. R-LÉPÉS – Cramér-féle V kiszámítása
# Megmérjük a klasztertagság és a 18 °C alatti
# átlaghőmérséklet közötti kapcsolat erősségét.
# A korábbi objektumokat nem módosítjuk.

# Megfigyelések száma
n_35 <- sum(homerseklet_tabla_34)

# Kontingenciatábla dimenziói
r_35 <- nrow(homerseklet_tabla_34)
c_35 <- ncol(homerseklet_tabla_34)

# Cramér-féle V
cramer_v_35 <- sqrt(
  as.numeric(khinegyzet_34$statistic) /
    (n_35 * min(r_35 - 1, c_35 - 1))
)

print(cramer_v_35)




# 36. R-LÉPÉS – Téli gázfogyasztási adatok ellenőrzése
# Megvizsgáljuk az adatállomány szerkezetét és azt,
# hogy hány klaszterezett háztartáshoz tartozik gázadat.
# A meglévő objektumokat nem módosítjuk.

library(dplyr)

# Adatállomány mérete és változói
dim(winter_gas)
names(winter_gas)

# Első megfigyelések
head(winter_gas)

# Egyedi háztartások száma
n_distinct(winter_gas$homeid)

# A 154 klaszterezett háztartás közül hány szerepel?
length(intersect(
  unique(winter_gas$homeid),
  teli_profilok_48_19$homeid
))



# 37. R-LÉPÉS – A gas_Wh változó ellenőrzése
# Megvizsgáljuk, hogyan változnak a gázértékek
# egymást követő időpontokban.
# A meglévő adatállományt nem módosítjuk.

library(dplyr)

gaz_ellenorzes_37 <- winter_gas %>%
  arrange(homeid, datetime) %>%
  group_by(homeid) %>%
  mutate(
    elozo_ertek = lag(gas_Wh),
    kulonbseg_Wh = gas_Wh - elozo_ertek
  ) %>%
  ungroup()

# Egy háztartás első 20 mérése
gaz_ellenorzes_37 %>%
  filter(homeid == "home100") %>%
  select(datetime, gas_Wh, kulonbseg_Wh) %>%
  head(20) %>%
  print(n = 20)

# A különbségek előjele az összes háztartásnál
gaz_ellenorzes_37 %>%
  filter(is.finite(kulonbseg_Wh)) %>%
  summarise(
    negativ_szazalek = 100 * mean(kulonbseg_Wh < 0),
    nulla_szazalek = 100 * mean(kulonbseg_Wh == 0),
    pozitiv_szazalek = 100 * mean(kulonbseg_Wh > 0)
  ) %>%
  print()




# 38. R-LÉPÉS – Gázadatok lefedettségének ellenőrzése
# Háztartásonként megvizsgáljuk az érvényes mérések
# számát, az időbeli lefedettséget és a szélsőértékeket.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_lefedettseg_38 <- winter_gas %>%
  group_by(homeid) %>%
  summarise(
    meresek = n(),
    ervenyes_meresek = sum(is.finite(gas_Wh)),
    egyedi_idopontok = n_distinct(datetime),
    elso_meres = min(datetime),
    utolso_meres = max(datetime),
    minimum_Wh = min(gas_Wh, na.rm = TRUE),
    maximum_Wh = max(gas_Wh, na.rm = TRUE),
    .groups = "drop"
  )

# A háztartásonkénti mérési számok eloszlása
summary(gaz_lefedettseg_38$ervenyes_meresek)

# A mérési értékek ellenőrzése
winter_gas %>%
  summarise(
    hianyzo = sum(is.na(gas_Wh)),
    negativ = sum(gas_Wh < 0, na.rm = TRUE),
    nulla = sum(gas_Wh == 0, na.rm = TRUE),
    minimum = min(gas_Wh, na.rm = TRUE),
    maximum = max(gas_Wh, na.rm = TRUE)
  ) %>%
  print()

# Az öt legkevesebb méréssel rendelkező háztartás
gaz_lefedettseg_38 %>%
  arrange(ervenyes_meresek) %>%
  head(5) %>%
  print()



# 39. R-LÉPÉS – Kiugró gázértékek és mérési időközök
# Megvizsgáljuk a legnagyobb gázértékeket és azt,
# hogy hány óra telt el az előző mérés óta.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_idokozok_39 <- winter_gas %>%
  arrange(homeid, datetime) %>%
  group_by(homeid) %>%
  mutate(
    elozo_idopont = lag(datetime),
    eltelt_orak = as.numeric(
      difftime(datetime, elozo_idopont, units = "hours")
    )
  ) %>%
  ungroup()

# A 10 legnagyobb gázérték
gaz_idokozok_39 %>%
  arrange(desc(gas_Wh)) %>%
  select(homeid, datetime, gas_Wh, eltelt_orak) %>%
  head(10) %>%
  print(n = 10)

# Mérési időközök eloszlása
summary(gaz_idokozok_39$eltelt_orak)

# Hány mérés követi pontosan egy órával az előzőt?
gaz_idokozok_39 %>%
  filter(!is.na(eltelt_orak)) %>%
  summarise(
    egyoras_szazalek = round(
      100 * mean(eltelt_orak == 1), 1
    ),
    tobb_oras_szazalek = round(
      100 * mean(eltelt_orak > 1), 1
    )
  ) %>%
  print()





# 40. R-LÉPÉS – Gázfogyasztás és mérési időköz kapcsolata
# Ellenőrizzük, hogy hosszabb mérési szünetek után
# nagyobb energiaértékek jelentkeznek-e.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_idokoz_vizsgalat_40 <- gaz_idokozok_39 %>%
  filter(
    is.finite(gas_Wh),
    is.finite(eltelt_orak),
    eltelt_orak > 0
  ) %>%
  mutate(
    idokoz_kategoria = case_when(
      eltelt_orak == 1 ~ "1 óra",
      eltelt_orak <= 6 ~ "2–6 óra",
      eltelt_orak <= 24 ~ "7–24 óra",
      TRUE ~ "24 óránál több"
    ),
    atlagos_teljesitmeny_W = gas_Wh / eltelt_orak
  ) %>%
  group_by(idokoz_kategoria) %>%
  summarise(
    meresek = n(),
    median_gaz_Wh = median(gas_Wh),
    median_teljesitmeny_W = median(atlagos_teljesitmeny_W),
    .groups = "drop"
  )

print(gaz_idokoz_vizsgalat_40)

# A mérési időköz és a rögzített energiaérték kapcsolata
cor(
  gaz_idokozok_39$eltelt_orak,
  gaz_idokozok_39$gas_Wh,
  method = "spearman",
  use = "complete.obs"
)



# 41. R-LÉPÉS – Gázértékek eloszlása mérési időköz szerint
# Az egyórás és hosszabb időközű megfigyelések
# fogyasztási értékeinek eloszlását vizsgáljuk.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_eloszlas_41 <- gaz_idokozok_39 %>%
  filter(
    is.finite(gas_Wh),
    is.finite(eltelt_orak),
    eltelt_orak > 0
  ) %>%
  mutate(
    idokoz = case_when(
      eltelt_orak == 1 ~ "1 óra",
      eltelt_orak <= 6 ~ "2–6 óra",
      eltelt_orak <= 24 ~ "7–24 óra",
      TRUE ~ "24 óránál több"
    )
  ) %>%
  group_by(idokoz) %>%
  summarise(
    meresek = n(),
    p10_Wh = quantile(gas_Wh, 0.10),
    median_Wh = median(gas_Wh),
    p90_Wh = quantile(gas_Wh, 0.90),
    p99_Wh = quantile(gas_Wh, 0.99),
    .groups = "drop"
  )

print(gaz_eloszlas_41)





# 42. R-LÉPÉS – Kiugró gázérték környezetének vizsgálata
# A home163 háztartás 2017. december 14-i
# kiugró mérésének környezetét ellenőrizzük.
# A meglévő objektumokat nem módosítjuk.

library(dplyr)

gaz_pelda_42 <- gaz_idokozok_39 %>%
  filter(
    homeid == "home163",
    datetime >= as.POSIXct("2017-12-01 00:00:00"),
    datetime <= as.POSIXct("2017-12-20 23:59:59")
  ) %>%
  select(homeid, datetime, gas_Wh, eltelt_orak)

print(gaz_pelda_42, n = 50)



# 43. R-LÉPÉS – Hosszú gázmérési időközök ellenőrzése
# Csak a 24 óránál hosszabb időközöket vizsgáljuk.
# A számított teljesítmény egyelőre diagnosztikai mutató,
# nem a végleges gázfogyasztási változó.

library(dplyr)

gaz_hosszu_idokoz_43 <- gaz_idokozok_39 %>%
  filter(
    is.finite(gas_Wh),
    is.finite(eltelt_orak),
    eltelt_orak > 24
  ) %>%
  mutate(
    becsult_atlag_W = gas_Wh / eltelt_orak
  )

# Az időtartammal osztott értékek eloszlása
summary(gaz_hosszu_idokoz_43$becsult_atlag_W)

# A legnagyobb energiaértékekhez tartozó átlagteljesítmény
gaz_hosszu_idokoz_43 %>%
  arrange(desc(gas_Wh)) %>%
  select(homeid, datetime, gas_Wh, eltelt_orak, becsult_atlag_W) %>%
  head(10) %>%
  print(n = 10)



# 44. R-LÉPÉS – Gázértékek mérési felbontása
# Megvizsgáljuk a leggyakoribb gázértékeket,
# valamint a 316 Wh-os egységhez való illeszkedést.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

# A 15 leggyakoribb gázérték
winter_gas %>%
  count(gas_Wh, sort = TRUE) %>%
  head(15) %>%
  print(n = 15)

# A 316 Wh többszöröseihez való illeszkedés
winter_gas %>%
  summarise(
    meresek = n(),
    pontos_316_tobbszoros_szazalek =
      round(100 * mean(gas_Wh %% 316 == 0), 2),
    egesz_ertek_szazalek =
      round(100 * mean(gas_Wh %% 1 == 0), 2)
  ) %>%
  print()





# 45. R-LÉPÉS – Gázmérési mintázatok háztartásonként

library(dplyr)

gaz_meresi_mintazat_45 <- winter_gas %>%
  group_by(homeid) %>%
  summarise(
    meresek = n(),
    arany_316 = mean(gas_Wh %% 316 == 0),
    arany_112 = mean(gas_Wh %% 112 == 0),
    .groups = "drop"
  ) %>%
  mutate(
    dominans_mintazat = case_when(
      arany_316 >= 0.95 ~ "316 Wh",
      arany_112 >= 0.95 ~ "112 Wh",
      TRUE ~ "Vegyes / egyéb"
    )
  )

# Háztartások száma mérési mintázatonként
gaz_meresi_mintazat_45 %>%
  count(dominans_mintazat)

# Példák az egyes mintázatokra
gaz_meresi_mintazat_45 %>%
  group_by(dominans_mintazat) %>%
  slice_head(n = 5) %>%
  ungroup() %>%
  print(n = 15)






# 46. R-LÉPÉS – Gázértékek legnagyobb közös osztója
# Diagnosztikai vizsgálat; a korábbi objektumokat nem módosítjuk.

library(dplyr)

lnko_46 <- function(a, b) {
  a <- abs(as.integer(a))
  b <- abs(as.integer(b))
  
  while (b != 0L) {
    maradek <- a %% b
    a <- b
    b <- maradek
  }
  
  a
}

gaz_lepeskoz_46 <- winter_gas %>%
  group_by(homeid) %>%
  summarise(
    meresek = n(),
    lnko_Wh = Reduce(lnko_46, gas_Wh),
    .groups = "drop"
  )

# A leggyakoribb háztartási lépésközök
gaz_lepeskoz_46 %>%
  count(lnko_Wh, sort = TRUE) %>%
  print(n = 20)

# Példák a 316 Wh-tól eltérő lépésközökre
gaz_lepeskoz_46 %>%
  filter(lnko_Wh != 316) %>%
  arrange(desc(meresek)) %>%
  head(15) %>%
  print(n = 15)






# 47. R-LÉPÉS – Egyórás gázmérések lefedettsége
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_egyora_lefedettseg_47 <- gaz_idokozok_39 %>%
  group_by(homeid) %>%
  summarise(
    osszes_meres = n(),
    egyoras_meres = sum(
      eltelt_orak == 1,
      na.rm = TRUE
    ),
    egyoras_arany = round(
      100 * egyoras_meres / osszes_meres, 1
    ),
    .groups = "drop"
  )

# Egyórás megfigyelések száma háztartásonként
summary(gaz_egyora_lefedettseg_47$egyoras_meres)

# Háztartások száma különböző lefedettségi küszöböknél
gaz_egyora_lefedettseg_47 %>%
  summarise(
    legalabb_100_ora = sum(egyoras_meres >= 100),
    legalabb_300_ora = sum(egyoras_meres >= 300),
    legalabb_500_ora = sum(egyoras_meres >= 500),
    legalabb_1000_ora = sum(egyoras_meres >= 1000)
  ) %>%
  print()




# 48. R-LÉPÉS – Gázadatok lefedettsége klaszterenként
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_klaszter_lefedettseg_48 <- tibble(
  homeid = names(ward_k3_24),
  klaszter = as.integer(ward_k3_24)
) %>%
  left_join(
    gaz_egyora_lefedettseg_47,
    by = "homeid"
  ) %>%
  mutate(
    egyoras_meres = coalesce(egyoras_meres, 0L)
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    legalabb_300 = sum(egyoras_meres >= 300),
    legalabb_500 = sum(egyoras_meres >= 500),
    arany_300 = round(100 * mean(egyoras_meres >= 300), 1),
    arany_500 = round(100 * mean(egyoras_meres >= 500), 1),
    .groups = "drop"
  )

print(gaz_klaszter_lefedettseg_48)







# 48. R-LÉPÉS – Gázadatok lefedettsége klaszterenként
# JAVÍTOTT VÁLTOZAT
# A háztartásazonosítókat a teli_profilok_48_19
# objektumból vesszük át.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

# Ellenőrizzük a háztartások számának egyezését
stopifnot(
  nrow(teli_profilok_48_19) == length(ward_k3_24)
)

gaz_klaszter_lefedettseg_48 <- tibble(
  homeid = teli_profilok_48_19$homeid,
  klaszter = as.integer(ward_k3_24)
) %>%
  left_join(
    gaz_egyora_lefedettseg_47,
    by = "homeid"
  ) %>%
  mutate(
    egyoras_meres = coalesce(egyoras_meres, 0L)
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    legalabb_300 = sum(egyoras_meres >= 300),
    legalabb_500 = sum(egyoras_meres >= 500),
    arany_300 = round(
      100 * mean(egyoras_meres >= 300), 1
    ),
    arany_500 = round(
      100 * mean(egyoras_meres >= 500), 1
    ),
    .groups = "drop"
  )

print(gaz_klaszter_lefedettseg_48)





# 49. R-LÉPÉS – Szenzorlefedettségi adatok keresése
# Csak a meglévő objektumok neveit ellenőrizzük.
# Semmit nem módosítunk vagy törlünk.

objektumok_49 <- ls(envir = .GlobalEnv)

lefedettseg_objektumok_49 <- grep(
  "propag|coverage|sensor|auxiliary|missing",
  objektumok_49,
  value = TRUE,
  ignore.case = TRUE
)

print(lefedettseg_objektumok_49)





# 50. R-LÉPÉS – Szenzorlefedettségi objektumok vizsgálata
# Megnézzük a meglévő adatok szerkezetét.
# Egyetlen korábbi objektumot sem módosítunk.

vizsgalt_objektumok_50 <- c(
  "propagation_data",
  "winter_propagation",
  "gas_propagation_stats",
  "winter_propagation_stats"
)

for (obj_nev in vizsgalt_objektumok_50) {
  
  cat("\n============================\n")
  cat("OBJEKTUM:", obj_nev, "\n")
  
  if (exists(obj_nev, envir = .GlobalEnv)) {
    
    obj <- get(obj_nev, envir = .GlobalEnv)
    
    cat("Osztály:", class(obj), "\n")
    
    if (is.data.frame(obj)) {
      cat("Méret:", nrow(obj), "sor ×",
          ncol(obj), "oszlop\n")
      
      cat("Oszlopnevek:\n")
      print(names(obj))
      
      cat("Első 3 sor:\n")
      print(head(obj, 3))
      
    } else {
      str(obj, max.level = 1)
    }
    
  } else {
    cat("Az objektum nem található.\n")
  }
}







# 51. R-LÉPÉS – Téli szenzorlefedettség ellenőrzése
# A 151 gázzal rendelkező háztartás lefedettségi
# mutatóit vizsgáljuk.

library(dplyr)

gaz_lefedettseg_51 <- winter_propagation_stats %>%
  semi_join(
    winter_gas %>% distinct(homeid),
    by = "homeid"
  )

# Háztartások száma
cat("Háztartások:", nrow(gaz_lefedettseg_51), "\n")

# Átlagos lefedettség eloszlása
summary(gaz_lefedettseg_51$mean_propagation)

# Nulla lefedettségű órák arányának eloszlása
summary(gaz_lefedettseg_51$share_zero)

# A legalacsonyabb lefedettségű háztartások
gaz_lefedettseg_51 %>%
  arrange(mean_propagation) %>%
  head(10) %>%
  print(n = 10)





# 52. R-LÉPÉS – Propagation és gázmérések kapcsolata
# Az órás időpontokat egyeztetjük.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)
library(lubridate)

# A gázmérések órás időpontjai
gaz_orak_52 <- winter_gas %>%
  transmute(
    homeid,
    ora = floor_date(datetime, "hour")
  ) %>%
  distinct()

# A propagation-időpontok órás egyeztetése
propagation_orak_52 <- winter_propagation %>%
  transmute(
    homeid,
    ora = floor_date(time, "hour"),
    propagation_pct
  ) %>%
  left_join(
    gaz_orak_52 %>%
      mutate(van_gazmeres = TRUE),
    by = c("homeid", "ora")
  ) %>%
  mutate(
    van_gazmeres = coalesce(van_gazmeres, FALSE),
    propagation_kategoria = case_when(
      is.na(propagation_pct) ~ "Hiányzó propagation",
      propagation_pct == 0 ~ "0%",
      propagation_pct > 0 ~ "0% felett"
    )
  )

# Gázmérések előfordulása propagation-kategóriánként
propagation_orak_52 %>%
  group_by(propagation_kategoria) %>%
  summarise(
    orak = n(),
    gazmereses_orak = sum(van_gazmeres),
    gazmereses_arany = round(
      100 * mean(van_gazmeres), 1
    ),
    .groups = "drop"
  ) %>%
  print()




# 53. R-LÉPÉS – Propagation és gázmérések időbeli egyeztetése
# A floor_date és round_date eredményeit hasonlítjuk össze.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)
library(lubridate)

gaz_orak_53 <- winter_gas %>%
  transmute(
    homeid,
    ora = floor_date(datetime, "hour")
  ) %>%
  distinct()

propagation_egyeztetes_53 <- bind_rows(
  winter_propagation %>%
    transmute(
      homeid,
      ora = floor_date(time, "hour"),
      propagation_pct,
      modszer = "Lefelé kerekítés"
    ),
  winter_propagation %>%
    transmute(
      homeid,
      ora = round_date(time, "hour"),
      propagation_pct,
      modszer = "Legközelebbi óra"
    )
) %>%
  left_join(
    gaz_orak_53 %>% mutate(van_gazmeres = TRUE),
    by = c("homeid", "ora")
  ) %>%
  mutate(
    van_gazmeres = coalesce(van_gazmeres, FALSE),
    nulla_propagation = propagation_pct == 0
  ) %>%
  group_by(modszer, nulla_propagation) %>%
  summarise(
    orak = n(),
    gazmereses_orak = sum(van_gazmeres),
    gazmereses_arany = round(100 * mean(van_gazmeres), 1),
    .groups = "drop"
  )

print(propagation_egyeztetes_53)




# 54. R-LÉPÉS – Propagation-adatok forrásának ellenőrzése
# A meglévő objektumokat nem módosítjuk.

vizsgalt_objektumok_54 <- c(
  "auxiliary_path",
  "propagation_files",
  "gas_propagation_files"
)

for (nev in vizsgalt_objektumok_54) {
  
  cat("\n========================\n")
  cat("OBJEKTUM:", nev, "\n")
  
  if (exists(nev, envir = .GlobalEnv)) {
    
    obj <- get(nev, envir = .GlobalEnv)
    
    cat("Osztály:", class(obj), "\n")
    cat("Elemszám:", length(obj), "\n")
    
    print(head(obj, 10))
    
  } else {
    cat("Az objektum nem található.\n")
  }
}



# 55. R-LÉPÉS – Gázszenzor propagation-fájl szerkezete
# Csak az első fájlt olvassuk be.
# A korábbi objektumokat nem módosítjuk.

library(readr)

cat("Vizsgált fájl:\n")
print(basename(gas_propagation_files[1]))

# Ellenőrizzük, hogy elérhető-e a fájl
cat("\nFájl létezik:",
    file.exists(gas_propagation_files[1]), "\n")

# Az első fájl beolvasása
gaz_propagation_minta_55 <- read_csv(
  gas_propagation_files[1],
  show_col_types = FALSE
)

cat("\nAdatok mérete:\n")
print(dim(gaz_propagation_minta_55))

cat("\nOszlopnevek:\n")
print(names(gaz_propagation_minta_55))

cat("\nElső 10 sor:\n")
print(head(gaz_propagation_minta_55, 10))



# 56. R-LÉPÉS – Gázszenzor propagation-fájl javított beolvasása
# Az első adatsort is megtartjuk.
# A korábbi objektumokat nem módosítjuk.

library(readr)
library(dplyr)

gaz_propagation_minta_56 <- read_csv(
  gas_propagation_files[1],
  col_names = c("time", "propagation_pct"),
  col_types = cols(
    time = col_datetime(),
    propagation_pct = col_double()
  ),
  show_col_types = FALSE
)

cat("Adatok mérete:\n")
print(dim(gaz_propagation_minta_56))

cat("\nElső 5 sor:\n")
print(head(gaz_propagation_minta_56, 5))

cat("\nPropagation értékek eloszlása:\n")
print(summary(gaz_propagation_minta_56$propagation_pct))

cat("\nIdőszak:\n")
print(range(gaz_propagation_minta_56$time))

cat("\nHiányzó értékek száma:\n")
print(colSums(is.na(gaz_propagation_minta_56)))




# 57. R-LÉPÉS – Gázszenzor-fájlok háztartási azonosítása
# Csak a fájlneveket vizsgáljuk, adatokat nem módosítunk.

library(dplyr)
library(stringr)

gaz_fajlok_57 <- tibble(
  fajl = gas_propagation_files,
  fajlnev = basename(gas_propagation_files)
) %>%
  mutate(
    homeid = str_extract(fajlnev, "^home[0-9]+"),
    sensorid = str_extract(fajlnev, "sensor[0-9]+")
  )

gaz_fajlok_teli_57 <- gaz_fajlok_57 %>%
  semi_join(
    winter_gas %>% distinct(homeid),
    by = "homeid"
  )

cat("Összes gázszenzor-fájl:",
    nrow(gaz_fajlok_57), "\n")

cat("Téli mintához tartozó fájlok:",
    nrow(gaz_fajlok_teli_57), "\n")

cat("Érintett téli háztartások:",
    n_distinct(gaz_fajlok_teli_57$homeid), "\n")

cat("\nSzenzorok száma háztartásonként:\n")

gaz_fajlok_teli_57 %>%
  count(homeid, name = "szenzorok_szama") %>%
  count(szenzorok_szama, name = "haztartasok") %>%
  print()

cat("\nTöbb gázszenzorral rendelkező háztartások:\n")

gaz_fajlok_teli_57 %>%
  count(homeid, name = "szenzorok_szama") %>%
  filter(szenzorok_szama > 1) %>%
  arrange(desc(szenzorok_szama)) %>%
  print(n = 30)



# 58. R-LÉPÉS – Gázszenzorok téli lefedettsége
# A 151 gázszenzor-fájlt dolgozzuk fel.
# A korábbi objektumokat nem módosítjuk.

library(dplyr)
library(readr)
library(purrr)
library(lubridate)

gaz_propagation_teli_58 <- map2_dfr(
  gaz_fajlok_teli_57$fajl,
  gaz_fajlok_teli_57$homeid,
  function(fajl, haztartas) {
    
    read_csv(
      fajl,
      col_names = c("time", "propagation_pct"),
      col_types = cols(
        time = col_datetime(),
        propagation_pct = col_double()
      ),
      show_col_types = FALSE
    ) %>%
      filter(
        time >= as.POSIXct("2017-12-01", tz = "UTC"),
        time < as.POSIXct("2018-03-01", tz = "UTC")
      ) %>%
      mutate(homeid = haztartas)
  }
)

gaz_propagation_stats_58 <- gaz_propagation_teli_58 %>%
  group_by(homeid) %>%
  summarise(
    n_hours = n(),
    mean_propagation = mean(propagation_pct, na.rm = TRUE),
    share_zero = mean(propagation_pct == 0, na.rm = TRUE),
    .groups = "drop"
  )

cat("Feldolgozott háztartások:",
    nrow(gaz_propagation_stats_58), "\n")

cat("\nÁtlagos propagation eloszlása:\n")
print(summary(gaz_propagation_stats_58$mean_propagation))

cat("\nNulla propagation arányának eloszlása:\n")
print(summary(gaz_propagation_stats_58$share_zero))

cat("\nMegfigyelt órák száma:\n")
print(summary(gaz_propagation_stats_58$n_hours))

cat("\nLegalacsonyabb lefedettségű háztartások:\n")
gaz_propagation_stats_58 %>%
  arrange(mean_propagation) %>%
  head(10) %>%
  print(n = 10)





# 59. R-LÉPÉS – Gázszenzorok lefedettségi kategóriái
# A meglévő objektumokat nem módosítjuk.

library(dplyr)

gaz_minoseg_59 <- gaz_propagation_stats_58 %>%
  mutate(
    propagation_kategoria = cut(
      mean_propagation,
      breaks = c(-Inf, 25, 50, 70, 85, Inf),
      labels = c(
        "0–25%",
        "25–50%",
        "50–70%",
        "70–85%",
        "85% felett"
      ),
      right = TRUE
    )
  )

cat("Háztartások megoszlása:\n")

gaz_minoseg_59 %>%
  count(propagation_kategoria, name = "haztartasok") %>%
  mutate(
    arany_szazalek = round(
      100 * haztartasok / sum(haztartasok), 1
    )
  ) %>%
  print()

cat("\nHáztartások legalább 85%-os propagation mellett:\n")
print(sum(gaz_minoseg_59$mean_propagation >= 85))

cat("\nHáztartások legalább 70%-os propagation mellett:\n")
print(sum(gaz_minoseg_59$mean_propagation >= 70))

cat("\nHáztartások 25% alatti propagation mellett:\n")
print(sum(gaz_minoseg_59$mean_propagation < 25))



# 60. R-LÉPÉS – Gázszenzorok adatminősége klaszterenként
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

# A Ward-klaszterek háztartási azonosítói
klaszterek_60 <- tibble(
  homeid = teli_profilok_48_19$homeid,
  klaszter = as.integer(ward_k3_24)
)

# A klaszterek és a gázszenzor-adatminőség összekapcsolása
gaz_klaszter_minoseg_60 <- klaszterek_60 %>%
  left_join(
    gaz_propagation_stats_58,
    by = "homeid"
  )

# Összesítés klaszterenként
gaz_klaszter_minoseg_60 %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    gazszenzorral = sum(!is.na(mean_propagation)),
    atlag_propagation = round(
      mean(mean_propagation, na.rm = TRUE), 1
    ),
    median_propagation = round(
      median(mean_propagation, na.rm = TRUE), 1
    ),
    legalabb_70 = sum(mean_propagation >= 70, na.rm = TRUE),
    legalabb_85 = sum(mean_propagation >= 85, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()



# 61. R-LÉPÉS – A winter_gas adatbázis ellenőrzése
# Nem módosítunk meglévő objektumokat.

library(dplyr)
library(lubridate)

cat("Adatbázis szerkezete:\n")
str(winter_gas)

cat("\nElső 10 megfigyelés:\n")
print(head(winter_gas, 10))

cat("\nPerc és másodperc szerinti időbélyegek:\n")
winter_gas %>%
  mutate(
    perc = minute(datetime),
    masodperc = second(datetime)
  ) %>%
  count(perc, masodperc, sort = TRUE) %>%
  head(10) %>%
  print()

cat("\nEgy háztartás egy órájára jutó rekordok:\n")
winter_gas %>%
  mutate(ora = floor_date(datetime, "hour")) %>%
  count(homeid, ora, name = "rekordok") %>%
  summarise(
    orak_szama = n(),
    maximum_rekord = max(rekordok),
    tobb_rekordos_orak = sum(rekordok > 1)
  ) %>%
  print()





# 62. R-LÉPÉS – Az eredeti gázadatok keresése
# Csak a meglévő objektumok nevét és szerkezetét vizsgáljuk.

gaz_objektumok_62 <- grep(
  "gas|gaz",
  ls(envir = .GlobalEnv),
  value = TRUE,
  ignore.case = TRUE
)

cat("Gázzal kapcsolatos objektumok:\n")
print(gaz_objektumok_62)

cat("\nAdatkeretek mérete és oszlopai:\n")

for (nev in gaz_objektumok_62) {
  
  obj <- get(nev, envir = .GlobalEnv)
  
  if (is.data.frame(obj)) {
    
    cat("\n", nev, "\n")
    cat("Méret:", nrow(obj), "×", ncol(obj), "\n")
    cat("Oszlopok:", paste(names(obj), collapse = ", "), "\n")
    
  }
}



# 63. R-LÉPÉS – Eredeti gázadatok ellenőrzése
# Csak egyetlen fájlt olvasunk be.
# Meglévő objektumokat nem módosítunk.

library(readr)
library(dplyr)

# A home100 eredeti gázadatfájljának megkeresése
eredeti_gaz_fajl_63 <- gas_raw_files[
  grepl("home100_", basename(gas_raw_files))
]

cat("Talált fájlok száma:\n")
print(length(eredeti_gaz_fajl_63))

cat("\nFájlnevek:\n")
print(basename(eredeti_gaz_fajl_63))

# Csak akkor olvasunk be, ha pontosan egy fájlt találtunk
if (length(eredeti_gaz_fajl_63) == 1) {
  
  eredeti_gaz_minta_63 <- read_csv(
    eredeti_gaz_fajl_63,
    col_names = FALSE,
    show_col_types = FALSE
  )
  
  cat("\nEredeti fájl mérete:\n")
  print(dim(eredeti_gaz_minta_63))
  
  cat("\nElső 10 eredeti rekord:\n")
  print(head(eredeti_gaz_minta_63, 10))
  
  cat("\nFeldolgozott téli adatok első 10 rekordja:\n")
  winter_gas %>%
    filter(homeid == "home100") %>%
    arrange(datetime) %>%
    head(10) %>%
    print()
  
}



# 64. R-LÉPÉS – Az azonos nevű fájlok ellenőrzése
# Nem módosítunk korábbi objektumokat.

fajl_ellenorzes_64 <- data.frame(
  teljes_utvonal = eredeti_gaz_fajl_63,
  letezik = file.exists(eredeti_gaz_fajl_63),
  meret_MB = round(
    file.info(eredeti_gaz_fajl_63)$size / 1024^2, 3
  )
)

print(fajl_ellenorzes_64, row.names = FALSE)

cat("\nEgyedi teljes elérési utak száma:\n")
print(length(unique(eredeti_gaz_fajl_63)))





# 65. R-LÉPÉS – A home100 eredeti órás gázadatainak ellenőrzése
# Korábbi objektumokat nem módosítunk.

library(readr)
library(dplyr)

# Kizárólag a hourly_readings mappából választunk
gaz_oras_fajl_65 <- eredeti_gaz_fajl_63[
  grepl("hourly_readings", eredeti_gaz_fajl_63)
]

cat("Kiválasztott fájl:\n")
print(gaz_oras_fajl_65)

# Az eredeti órás adatok beolvasása
gaz_oras_minta_65 <- read_csv(
  gaz_oras_fajl_65,
  col_names = FALSE,
  show_col_types = FALSE
)

cat("\nEredeti fájl szerkezete:\n")
str(gaz_oras_minta_65)

cat("\nElső 10 eredeti rekord:\n")
print(head(gaz_oras_minta_65, 10))

cat("\nElső 10 feldolgozott téli rekord:\n")
winter_gas %>%
  filter(homeid == "home100") %>%
  arrange(datetime) %>%
  head(10) %>%
  print()


# 66. R-LÉPÉS – Eredeti és feldolgozott gázadatok egyezése
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

eredeti_teli_gaz_66 <- gaz_oras_minta_65 %>%
  transmute(
    datetime = X1,
    eredeti_Wh = X2
  ) %>%
  filter(
    datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
    datetime < as.POSIXct("2018-03-01", tz = "UTC")
  )

osszehasonlitas_66 <- winter_gas %>%
  filter(homeid == "home100") %>%
  full_join(eredeti_teli_gaz_66, by = "datetime") %>%
  mutate(
    egyezik = !is.na(gas_Wh) &
      !is.na(eredeti_Wh) &
      abs(gas_Wh - eredeti_Wh) < 0.001
  )

cat("Összehasonlítás eredménye:\n")

osszehasonlitas_66 %>%
  summarise(
    eredeti_rekordok = sum(!is.na(eredeti_Wh)),
    feldolgozott_rekordok = sum(!is.na(gas_Wh)),
    egyezo_rekordok = sum(egyezik),
    eltero_vagy_hianyzo = sum(!egyezik)
  ) %>%
  print()

cat("\nElső 10 összehasonlított rekord:\n")

osszehasonlitas_66 %>%
  arrange(datetime) %>%
  head(10) %>%
  print()



# 67. R-LÉPÉS – Az összes téli gázmérés egyezősége
# A meglévő objektumokat nem módosítjuk.

library(dplyr)
library(readr)
library(purrr)
library(stringr)

# Az eredeti órás gázfájlok kiválasztása
gaz_fajlok_67 <- unique(gas_raw_files[
  grepl("hourly_readings", gas_raw_files)
])

# Csak a winter_gas háztartásait vizsgáljuk
gaz_fajlok_67 <- gaz_fajlok_67[
  str_extract(basename(gaz_fajlok_67), "^home[0-9]+") %in%
    unique(winter_gas$homeid)
]

# Eredeti téli adatok beolvasása
eredeti_gaz_67 <- map_dfr(gaz_fajlok_67, function(fajl) {
  
  haztartas <- str_extract(basename(fajl), "^home[0-9]+")
  
  read_csv(
    fajl,
    col_names = c("datetime", "eredeti_Wh"),
    col_types = cols(
      datetime = col_datetime(),
      eredeti_Wh = col_double()
    ),
    show_col_types = FALSE
  ) %>%
    filter(
      datetime >= as.POSIXct("2017-12-01", tz = "UTC"),
      datetime < as.POSIXct("2018-03-01", tz = "UTC")
    ) %>%
    mutate(homeid = haztartas)
})

# Összehasonlítás
gaz_egyezes_67 <- winter_gas %>%
  full_join(
    eredeti_gaz_67,
    by = c("homeid", "datetime")
  ) %>%
  mutate(
    egyezik = !is.na(gas_Wh) &
      !is.na(eredeti_Wh) &
      abs(gas_Wh - eredeti_Wh) < 0.001
  )

cat("Ellenőrzött eredeti fájlok:",
    length(gaz_fajlok_67), "\n")

gaz_egyezes_67 %>%
  summarise(
    eredeti_rekordok = sum(!is.na(eredeti_Wh)),
    feldolgozott_rekordok = sum(!is.na(gas_Wh)),
    egyezo_rekordok = sum(egyezik),
    eltero_vagy_hianyzo = sum(!egyezik)
  ) %>%
  print()



# 68. R-LÉPÉS – Téli gázenergia klaszterenként
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

# Háztartásonkénti gázenergia-összesítés
gaz_fogyasztas_68 <- winter_gas %>%
  group_by(homeid) %>%
  summarise(
    gaz_kWh = sum(gas_Wh, na.rm = TRUE) / 1000,
    meresi_orak = n(),
    .groups = "drop"
  ) %>%
  left_join(
    klaszterek_60,
    by = "homeid"
  ) %>%
  left_join(
    gaz_propagation_stats_58 %>%
      select(homeid, mean_propagation),
    by = "homeid"
  )

cat("Téli gázenergia klaszterenként:\n")

gaz_fogyasztas_68 %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    atlag_kWh = round(mean(gaz_kWh), 1),
    median_kWh = round(median(gaz_kWh), 1),
    minimum_kWh = round(min(gaz_kWh), 1),
    maximum_kWh = round(max(gaz_kWh), 1),
    median_meresi_orak = median(meresi_orak),
    .groups = "drop"
  ) %>%
  print()

cat("\nÖsszes háztartás gázenergia-eloszlása:\n")
print(summary(gaz_fogyasztas_68$gaz_kWh))




# 69. R-LÉPÉS – Gázenergia-összehasonlítás adatminőség szerint
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

gaz_erzekenyseg_69 <- bind_rows(
  gaz_fogyasztas_68 %>%
    mutate(minta = "Összes háztartás"),
  
  gaz_fogyasztas_68 %>%
    filter(mean_propagation >= 70) %>%
    mutate(minta = "Legalább 70% propagation"),
  
  gaz_fogyasztas_68 %>%
    filter(mean_propagation >= 85) %>%
    mutate(minta = "Legalább 85% propagation")
) %>%
  group_by(minta, klaszter) %>%
  summarise(
    haztartasok = n(),
    atlag_kWh = round(mean(gaz_kWh), 1),
    median_kWh = round(median(gaz_kWh), 1),
    median_meresi_orak = median(meresi_orak),
    .groups = "drop"
  )

print(gaz_erzekenyseg_69, n = Inf)

# 70. R-LÉPÉS – Gázenergia és mérési óraszám kapcsolata
# Korábbi objektumokat nem módosítunk.

library(dplyr)

cat("Spearman-korreláció az összes háztartásban:\n")

print(
  cor.test(
    gaz_fogyasztas_68$gaz_kWh,
    gaz_fogyasztas_68$meresi_orak,
    method = "spearman",
    exact = FALSE
  )
)

cat("\nSpearman-korreláció klaszterenként:\n")

gaz_korrelacio_70 <- gaz_fogyasztas_68 %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    spearman_rho = round(
      cor(gaz_kWh, meresi_orak, method = "spearman"),
      3
    ),
    .groups = "drop"
  )

print(gaz_korrelacio_70)

cat("\nKorreláció legalább 85%-os propagation mellett:\n")

gaz_fogyasztas_68 %>%
  filter(mean_propagation >= 85) %>%
  summarise(
    haztartasok = n(),
    spearman_rho = round(
      cor(gaz_kWh, meresi_orak, method = "spearman"),
      3
    )
  ) %>%
  print()




# 71. R-LÉPÉS – Gázenergia-különbségek statisztikai tesztje
# Korábbi objektumokat nem módosítunk.

library(dplyr)

# Teljes minta
gaz_kw_teljes_71 <- kruskal.test(
  gaz_kWh ~ factor(klaszter),
  data = gaz_fogyasztas_68
)

cat("TELJES MINTA (151 háztartás)\n")
print(gaz_kw_teljes_71)

# Jobb adatbeérkezésű részminta
gaz_jo_minoseg_71 <- gaz_fogyasztas_68 %>%
  filter(mean_propagation >= 85)

gaz_kw_85_71 <- kruskal.test(
  gaz_kWh ~ factor(klaszter),
  data = gaz_jo_minoseg_71
)

cat("\nLEGALÁBB 85%-OS PROPAGATION (72 háztartás)\n")
print(gaz_kw_85_71)

# Páronkénti összehasonlítás csak szignifikáns
# Kruskal–Wallis-eredmény esetén
if (gaz_kw_85_71$p.value < 0.05) {
  
  cat("\nPáronkénti Wilcoxon-próbák, Holm-korrekcióval:\n")
  
  print(
    pairwise.wilcox.test(
      gaz_jo_minoseg_71$gaz_kWh,
      gaz_jo_minoseg_71$klaszter,
      p.adjust.method = "holm",
      exact = FALSE
    )
  )
}


# 72. R-LÉPÉS – A tavaszi adatok szerkezete
# A korábbi objektumokat nem módosítjuk.

cat("Tavaszi villamosenergia-adatok:\n")
str(spring_electricity_360)

cat("\nTavaszi hőmérsékleti adatok:\n")
str(spring_temperature_349)

cat("\nTavaszi villamosenergia-adatok első sorai:\n")
print(head(spring_electricity_360, 5))

cat("\nTavaszi hőmérsékleti adatok első sorai:\n")
print(head(spring_temperature_349, 5))





# 73. R-LÉPÉS – Tavaszi adatok lefedettsége
# Korábbi objektumokat nem módosítunk.

library(dplyr)

tavaszi_lefedettseg_73 <- bind_rows(
  spring_electricity_360 %>%
    transmute(
      homeid,
      datetime,
      adat = "Villamosenergia"
    ),
  
  spring_temperature_349 %>%
    transmute(
      homeid,
      datetime,
      adat = "Beltéri hőmérséklet"
    )
) %>%
  group_by(adat) %>%
  summarise(
    rekordok = n(),
    haztartasok = n_distinct(homeid),
    teli_klaszterben_szereplo = n_distinct(
      homeid[homeid %in% klaszterek_60$homeid]
    ),
    kezdet = min(datetime, na.rm = TRUE),
    veg = max(datetime, na.rm = TRUE),
    .groups = "drop"
  )

print(tavaszi_lefedettseg_73)

cat("\nMindkét tavaszi adatbázisban szereplő háztartások:\n")

kozos_haztartasok_73 <- intersect(
  unique(spring_electricity_360$homeid),
  unique(spring_temperature_349$homeid)
)

cat("Közös háztartások:", length(kozos_haztartasok_73), "\n")

cat(
  "Közülük téli klaszterbe sorolt:",
  sum(kozos_haztartasok_73 %in% klaszterek_60$homeid),
  "\n"
)



# 74. R-LÉPÉS – Tavaszi minták klaszterenként
# Korábbi objektumokat nem módosítunk.

library(dplyr)

tavaszi_minta_74 <- klaszterek_60 %>%
  mutate(
    van_tavaszi_aram = homeid %in%
      unique(spring_electricity_360$homeid),
    
    van_tavaszi_homerseklet = homeid %in%
      unique(spring_temperature_349$homeid),
    
    van_mindketto = van_tavaszi_aram &
      van_tavaszi_homerseklet
  )

tavaszi_klaszterek_74 <- tavaszi_minta_74 %>%
  group_by(klaszter) %>%
  summarise(
    teli_haztartasok = n(),
    tavaszi_aram = sum(van_tavaszi_aram),
    tavaszi_homerseklet = sum(van_tavaszi_homerseklet),
    mindketto = sum(van_mindketto),
    megtartasi_arany_pct = round(
      100 * mean(van_mindketto), 1
    ),
    .groups = "drop"
  )

print(tavaszi_klaszterek_74)



# 75. R-LÉPÉS – Téli és tavaszi beltéri hőmérséklet
# A korábbi objektumokat nem módosítjuk.

library(dplyr)

# Téli háztartási átlaghőmérséklet
teli_homerseklet_75 <- winter_temperature_hourly %>%
  group_by(homeid) %>%
  summarise(
    tel_C = mean(temperature_C, na.rm = TRUE),
    .groups = "drop"
  )

# Tavaszi háztartási átlaghőmérséklet
tavaszi_homerseklet_75 <- spring_temperature_349 %>%
  group_by(homeid) %>%
  summarise(
    tavasz_C = mean(temperature_C, na.rm = TRUE),
    .groups = "drop"
  )

# Ugyanazon háztartások összehasonlítása
homerseklet_valtozas_75 <- klaszterek_60 %>%
  inner_join(teli_homerseklet_75, by = "homeid") %>%
  inner_join(tavaszi_homerseklet_75, by = "homeid") %>%
  mutate(
    valtozas_C = tavasz_C - tel_C
  )

# Klaszterenkénti összefoglalás
homerseklet_eredmeny_75 <- homerseklet_valtozas_75 %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    teli_atlag_C = round(mean(tel_C), 2),
    tavaszi_atlag_C = round(mean(tavasz_C), 2),
    atlagos_valtozas_C = round(mean(valtozas_C), 2),
    median_valtozas_C = round(median(valtozas_C), 2),
    .groups = "drop"
  )

print(homerseklet_eredmeny_75)

cat("\nÖsszes párosítható háztartás:",
    nrow(homerseklet_valtozas_75), "\n")



# 76. R-LÉPÉS – Hőmérséklet-változás klaszterkülönbségei
# Korábbi objektumokat nem módosítunk.

library(dplyr)

homerseklet_kw_76 <- kruskal.test(
  valtozas_C ~ factor(klaszter),
  data = homerseklet_valtozas_75
)

cat("Kruskal–Wallis-próba:\n")
print(homerseklet_kw_76)

if (homerseklet_kw_76$p.value < 0.05) {
  
  cat("\nPáronkénti Wilcoxon-próbák (Holm-korrekció):\n")
  
  homerseklet_paros_76 <- pairwise.wilcox.test(
    x = homerseklet_valtozas_75$valtozas_C,
    g = homerseklet_valtozas_75$klaszter,
    p.adjust.method = "holm",
    exact = FALSE
  )
  
  print(homerseklet_paros_76)
}



# 77. R-LÉPÉS – 18 °C alatti átlaghőmérséklet
# Korábbi objektumokat nem módosítunk.

library(dplyr)
library(tidyr)

homerseklet_kuszob_77 <- homerseklet_valtozas_75 %>%
  mutate(
    tel_18_alatt = tel_C < 18,
    tavasz_18_alatt = tavasz_C < 18
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    tel_18_alatt_db = sum(tel_18_alatt),
    tel_18_alatt_pct = round(100 * mean(tel_18_alatt), 1),
    tavasz_18_alatt_db = sum(tavasz_18_alatt),
    tavasz_18_alatt_pct = round(
      100 * mean(tavasz_18_alatt), 1
    ),
    .groups = "drop"
  )

print(homerseklet_kuszob_77)


# 78. R-LÉPÉS – Az A modell objektumainak ellenőrzése
# Nem módosítunk és nem törlünk meglévő objektumokat.

# A korábbi klaszterezésekhez kapcsolódó objektumok
a_modell_objektumok_78 <- ls(
  pattern = "kmeans|k_means|modell|profil|normaliz|cluster|klaszter",
  ignore.case = TRUE
)

cat("Lehetséges klaszterezési objektumok:\n")
print(a_modell_objektumok_78)

# A korábban használt normalizált profilok ellenőrzése
cat("\nNormalizált profilok szerkezete:\n")
str(normalizalt_profilok_20)

cat("\nNormalizált profilok mérete:\n")
print(dim(normalizalt_profilok_20))

# A változónevek ellenőrzése
cat("\nVáltozónevek:\n")
print(colnames(normalizalt_profilok_20))





# 78. R-LÉPÉS – Az A modell objektumainak ellenőrzése
# Javított változat

a_modell_objektumok_78 <- ls(
  pattern = "(?i)kmeans|k_means|modell|profil|normaliz|cluster|klaszter"
)

cat("Lehetséges klaszterezési objektumok:\n")
print(a_modell_objektumok_78)

cat("\nNormalizált profilok szerkezete:\n")
str(normalizalt_profilok_20)

cat("\nNormalizált profilok mérete:\n")
print(dim(normalizalt_profilok_20))

cat("\nVáltozónevek:\n")
print(colnames(normalizalt_profilok_20))



# 79. R-LÉPÉS – Az A modell eredeti adatainak azonosítása
# Nem módosítunk meglévő objektumokat.

jeloltek_79 <- c(
  "cluster_A",
  "profile_matrix",
  "profile_scaled",
  "cluster_matrix",
  "winter_hourly_profiles",
  "winter_profiles_normalized",
  "winter_average_daily_profile"
)

for (nev in jeloltek_79) {
  
  cat("\n------------------------------\n")
  cat("OBJEKTUM:", nev, "\n")
  
  if (exists(nev)) {
    
    obj <- get(nev)
    
    cat("Osztály:", paste(class(obj), collapse = ", "), "\n")
    cat("Méret:", paste(dim(obj), collapse = " × "), "\n")
    
    if (is.matrix(obj) || is.data.frame(obj)) {
      cat("Első változónevek:\n")
      print(head(colnames(obj), 8))
    }
    
    if (inherits(obj, "kmeans")) {
      cat("Klaszterek száma:", length(obj$size), "\n")
      cat("Klaszterméretek:\n")
      print(obj$size)
    }
    
  } else {
    cat("Az objektum nem található.\n")
  }
}



# 80. R-LÉPÉS – Az A modell bemeneti mátrixainak összehasonlítása
# Meglévő objektumokat nem módosítunk.

matricak_80 <- list(
  cluster_A = cluster_A,
  profile_matrix = profile_matrix,
  profile_scaled = profile_scaled,
  cluster_matrix = cluster_matrix
)

cat("A mátrixok jellemzői:\n")

for (nev in names(matricak_80)) {
  
  x <- matricak_80[[nev]]
  
  cat("\n", nev, "\n")
  cat("Minimum:", round(min(x, na.rm = TRUE), 3), "\n")
  cat("Maximum:", round(max(x, na.rm = TRUE), 3), "\n")
  cat("Átlag:", round(mean(x, na.rm = TRUE), 3), "\n")
  cat("Szórás:", round(sd(as.vector(x), na.rm = TRUE), 3), "\n")
  cat("Hiányzó értékek:", sum(!is.finite(x)), "\n")
}

cat("\nPáronkénti azonosság:\n")

print(
  outer(
    names(matricak_80),
    names(matricak_80),
    Vectorize(function(a, b) {
      isTRUE(all.equal(
        matricak_80[[a]],
        matricak_80[[b]],
        check.attributes = FALSE
      ))
    }),
    dimnames = list(
      names(matricak_80),
      names(matricak_80)
    )
  )
)





# 80. R-LÉPÉS – Mátrixok azonosságának ellenőrzése
# Csak a korábban hibára futott részt javítjuk.

cat("cluster_A = cluster_matrix:\n")
print(isTRUE(all.equal(
  cluster_A, cluster_matrix,
  check.attributes = FALSE
)))

cat("\nprofile_matrix = profile_scaled:\n")
print(isTRUE(all.equal(
  profile_matrix, profile_scaled,
  check.attributes = FALSE
)))

cat("\ncluster_A = profile_matrix:\n")
print(isTRUE(all.equal(
  cluster_A, profile_matrix,
  check.attributes = FALSE
)))



# 81. R-LÉPÉS – A modell: Ward.D2 hierarchikus klaszterezés
# Korábbi objektumokat nem módosítunk.

library(cluster)

# Euklideszi távolság a normalizált órás profilok között
a_tavolsag_81 <- dist(cluster_A, method = "euclidean")

# Ward-féle hierarchikus klaszterezés
a_ward_81 <- hclust(
  a_tavolsag_81,
  method = "ward.D2"
)

# Sziluettértékek 2–6 klaszter esetén
a_silhouette_81 <- data.frame(
  klaszterszam = 2:6,
  atlagos_sziluett = sapply(2:6, function(k) {
    
    besorolas <- cutree(a_ward_81, k = k)
    
    mean(
      silhouette(besorolas, a_tavolsag_81)[, "sil_width"]
    )
  })
)

cat("A modell – Ward.D2 sziluettértékek:\n")
print(a_silhouette_81)

# Legmagasabb sziluettértékű megoldás
a_legjobb_k_81 <- a_silhouette_81$klaszterszam[
  which.max(a_silhouette_81$atlagos_sziluett)
]

cat("\nLegjobb klaszterszám:", a_legjobb_k_81, "\n")

cat("\nKlaszterméretek:\n")
print(table(cutree(a_ward_81, k = a_legjobb_k_81)))




# 82. R-LÉPÉS – K-means és Ward összehasonlítása az A modellen
# Korábbi objektumokat nem módosítunk.

library(cluster)

set.seed(123)

a_kmeans_82 <- lapply(2:6, function(k) {
  kmeans(
    cluster_A,
    centers = k,
    nstart = 100,
    iter.max = 100
  )
})

a_osszehasonlitas_82 <- data.frame(
  klaszterszam = 2:6,
  
  kmeans_sziluett = sapply(a_kmeans_82, function(modell) {
    mean(silhouette(
      modell$cluster,
      a_tavolsag_81
    )[, "sil_width"])
  }),
  
  ward_sziluett = a_silhouette_81$atlagos_sziluett
)

a_osszehasonlitas_82$kulonbseg <- round(
  a_osszehasonlitas_82$ward_sziluett -
    a_osszehasonlitas_82$kmeans_sziluett,
  4
)

print(round(a_osszehasonlitas_82, 4))

cat("\nK-means klaszterméretek (k = 3):\n")
print(table(a_kmeans_82[[2]]$cluster))

cat("\nWard klaszterméretek (k = 3):\n")
print(table(cutree(a_ward_81, k = 3)))




# 83. R-LÉPÉS – A modell: K-means és Ward besorolások egyezése
# Korábbi objektumokat nem módosítunk.

kmeans_a_83 <- a_kmeans_82[[2]]$cluster
ward_a_83 <- cutree(a_ward_81, k = 3)

cat("K-means és Ward kereszttábla:\n")
print(table(
  Kmeans = kmeans_a_83,
  Ward = ward_a_83
))

# Korrigált Rand-index külön csomag nélkül
n_ij <- table(kmeans_a_83, ward_a_83)

parok <- function(x) sum(x * (x - 1) / 2)

a <- parok(rowSums(n_ij))
b <- parok(colSums(n_ij))
c <- parok(n_ij)
osszes_par <- choose(sum(n_ij), 2)

vart <- a * b / osszes_par
maximum <- (a + b) / 2

ari_83 <- (c - vart) / (maximum - vart)

cat("\nKorrigált Rand-index (ARI):",
    round(ari_83, 4), "\n")





# 84. R-LÉPÉS – B modell lehetséges bemeneti objektumai
# Meglévő objektumokat nem módosítunk.

jeloltek_84 <- c(
  "cluster_B",
  "winter_cluster_data",
  "winter_cluster_features",
  "cluster_multidomain",
  "cluster_C2"
)

for (nev in jeloltek_84) {
  cat("\n----------------------------\n")
  cat("OBJEKTUM:", nev, "\n")
  
  if (exists(nev)) {
    x <- get(nev)
    
    cat("Osztály:", paste(class(x), collapse = ", "), "\n")
    cat("Méret:", paste(dim(x), collapse = " × "), "\n")
    
    if (is.matrix(x) || is.data.frame(x)) {
      cat("Változónevek:\n")
      print(colnames(x))
    }
  } else {
    cat("Nem található.\n")
  }
}



# 85. R-LÉPÉS – B modell: K-means és Ward.D2
# Korábbi objektumokat nem módosítunk.

library(cluster)

cat("B modell mérete:", paste(dim(cluster_B), collapse = " × "), "\n")
cat("Nem véges értékek:", sum(!is.finite(cluster_B)), "\n")

# Változók átlagai és szórásai
b_skala_85 <- data.frame(
  valtozo = colnames(cluster_B),
  atlag = round(colMeans(cluster_B), 3),
  szoras = round(apply(cluster_B, 2, sd), 3)
)



# 86. R-LÉPÉS – B modell: K-means és Ward egyezése
# Korábbi objektumokat nem módosítunk.

b_kmeans_csoport_86 <- b_kmeans_85[[1]]$cluster
b_ward_csoport_86 <- cutree(b_ward_85, k = 2)

cat("Kereszttábla:\n")
print(table(
  Kmeans = b_kmeans_csoport_86,
  Ward = b_ward_csoport_86
))

# Korrigált Rand-index (ARI)
tabla_86 <- table(b_kmeans_csoport_86, b_ward_csoport_86)

parszam_86 <- function(x) sum(x * (x - 1) / 2)

a_86 <- parszam_86(rowSums(tabla_86))
b_86 <- parszam_86(colSums(tabla_86))
c_86 <- parszam_86(tabla_86)

osszes_86 <- choose(sum(tabla_86), 2)
vart_86 <- a_86 * b_86 / osszes_86

ari_86 <- (c_86 - vart_86) /
  ((a_86 + b_86) / 2 - vart_86)

cat("\nKorrigált Rand-index (ARI):",
    round(ari_86, 4), "\n")

print(b_skala_85)

if (any(!is.finite(cluster_B))) {
  stop("A B modell bemenetében hiányzó vagy nem véges érték található.")
}

# Hierarchikus klaszterezés
b_tavolsag_85 <- dist(cluster_B, method = "euclidean")
b_ward_85 <- hclust(b_tavolsag_85, method = "ward.D2")

# K-means klaszterezés
set.seed(123)

b_kmeans_85 <- lapply(2:6, function(k) {
  kmeans(cluster_B, centers = k, nstart = 100, iter.max = 100)
})

# Sziluettértékek összehasonlítása
b_osszehasonlitas_85 <- data.frame(
  klaszterszam = 2:6,
  kmeans = sapply(b_kmeans_85, function(m) {
    mean(silhouette(m$cluster, b_tavolsag_85)[, "sil_width"])
  }),
  ward = sapply(2:6, function(k) {
    mean(silhouette(
      cutree(b_ward_85, k = k),
      b_tavolsag_85
    )[, "sil_width"])
  })
)

b_osszehasonlitas_85$kulonbseg <-
  b_osszehasonlitas_85$ward - b_osszehasonlitas_85$kmeans

cat("\nB modell – algoritmusok összehasonlítása:\n")
print(round(b_osszehasonlitas_85, 4))

cat("\nKlaszterméretek a legjobb sziluettértékű megoldásoknál:\n")

for (modszer in c("kmeans", "ward")) {
  k <- b_osszehasonlitas_85$klaszterszam[
    which.max(b_osszehasonlitas_85[[modszer]])
  ]
  
  cat("\n", modszer, "– k =", k, "\n")
  
  if (modszer == "kmeans") {
    print(table(b_kmeans_85[[k - 1]]$cluster))
  } else {
    print(table(cutree(b_ward_85, k = k)))
  }
}



# 87. R-LÉPÉS – Survey-adatbázisok azonosítása
# Korábbi objektumokat nem módosítunk.

jeloltek_87 <- c(
  "reverse_cluster_data_201",
  "survey_cluster6_198",
  "cluster6_metadata_190",
  "cluster6_summary_192",
  "winter_cluster_features"
)

for (nev in jeloltek_87) {
  
  cat("\n-----------------------------\n")
  cat("OBJEKTUM:", nev, "\n")
  
  if (!exists(nev)) {
    cat("Nem található.\n")
    next
  }
  
  x <- get(nev)
  
  cat("Osztály:", paste(class(x), collapse = ", "), "\n")
  cat("Méret:", paste(dim(x), collapse = " × "), "\n")
  
  if (is.data.frame(x) || is.matrix(x)) {
    cat("Változónevek:\n")
    print(colnames(x))
  }
}



# 88. R-LÉPÉS – További survey-adatállományok keresése

objektumok_88 <- ls(envir = .GlobalEnv)

jeloltek_88 <- objektumok_88[
  grepl(
    "survey|household|metadata|income|housing|home_info|questionnaire",
    objektumok_88,
    ignore.case = TRUE
  )
]

cat("Lehetséges survey-objektumok száma:",
    length(jeloltek_88), "\n")

for (nev in jeloltek_88) {
  
  x <- get(nev, envir = .GlobalEnv)
  
  if (!is.data.frame(x) && !is.matrix(x)) next
  
  cat("\n--------------------------------\n")
  cat("Objektum:", nev, "\n")
  cat("Méret:", nrow(x), "×", ncol(x), "\n")
  
  if (ncol(x) <= 80) {
    print(names(x))
  } else {
    cat("Első 30 változó:\n")
    print(head(names(x), 30))
  }
}


# 89. R-LÉPÉS – Releváns survey-változók és lefedettségük

survey_minta_89 <- paste(
  "energy|afford|heat|warm|cold|comfort|temp|",
  "fuel|bill|cost|pay|income|occup|home|",
  "insulat|window|boiler|thermostat|",
  "appliance|draught|damp|condens|mould",
  sep = ""
)

survey_valtozok_89 <- names(survey_responses)[
  grepl(survey_minta_89, names(survey_responses),
        ignore.case = TRUE)
]

survey_lefedettseg_89 <- do.call(
  rbind,
  lapply(survey_valtozok_89, function(nev) {
    
    x <- survey_responses[[nev]]
    ervenyes <- !is.na(x) & trimws(as.character(x)) != ""
    
    data.frame(
      valtozo = nev,
      ervenyes_valasz = sum(ervenyes),
      haztartasok = length(unique(
        survey_responses$homeid[ervenyes &
                                  !is.na(survey_responses$homeid)]
      )),
      kulonbozo_ertekek = length(unique(x[ervenyes]))
    )
  })
)

survey_lefedettseg_89 <- survey_lefedettseg_89[
  order(-survey_lefedettseg_89$haztartasok),
]

cat("Releváns változók száma:",
    nrow(survey_lefedettseg_89), "\n\n")

print(survey_lefedettseg_89, row.names = FALSE)

cat("\nSurvey-adatok: összes személy és háztartás:\n")
cat("Személyek:", length(unique(survey_responses$personid)), "\n")
cat("Háztartások:", length(unique(survey_responses$homeid)), "\n")


# 90. R-LÉPÉS – Survey-lefedettség a téli 154 háztartásban

kerdesek_90 <- c(
  "affordable_energy_4b_end",
  "finances_energy_1d_end",
  "comfortable_temp_1e_end",
  "damp_probs_1d_end",
  "payless_elec_4b_end",
  "payless_gas_4b_end",
  "saveenergy_4b_initial",
  "importance_comfort_4b_initial"
)

teli_homeid_90 <- unique(winter_cluster_features$homeid)

survey_teli_90 <- survey_responses[
  as.character(survey_responses$homeid) %in%
    as.character(teli_homeid_90),
]

eredmeny_90 <- do.call(rbind, lapply(kerdesek_90, function(v) {
  
  x <- survey_teli_90[, c("homeid", v)]
  names(x)[2] <- "valasz"
  
  x <- x[
    !is.na(x$valasz) &
      trimws(as.character(x$valasz)) != "",
  ]
  
  haztartasonkenti_ertekek <- tapply(
    as.character(x$valasz),
    x$homeid,
    function(z) length(unique(z))
  )
  
  data.frame(
    valtozo = v,
    szemelyvalaszok = nrow(x),
    haztartasok = length(unique(x$homeid)),
    eltero_valaszu_haztartasok =
      sum(haztartasonkenti_ertekek > 1)
  )
}))

cat("Téli klaszterháztartások:", length(teli_homeid_90), "\n")
cat("Survey-ben megtalálható téli háztartások:",
    length(unique(survey_teli_90$homeid)), "\n\n")

print(eredmeny_90, row.names = FALSE)




# 91. R-LÉPÉS – Háztartásazonosítók diagnosztikája
# Korábbi objektumokat nem módosítunk.

adatok_91 <- list(
  winter_cluster_features = winter_cluster_features,
  winter_household_summary = winter_household_summary,
  home_metadata = home_metadata,
  survey_responses = survey_responses,
  survey_household = survey_household,
  C_survey_324 = C_survey_324
)

for (nev in names(adatok_91)) {
  id <- adatok_91[[nev]]$homeid
  
  cat("\n---", nev, "---\n")
  cat("Típus:", paste(class(id), collapse = ", "), "\n")
  cat("Sorok:", length(id), "\n")
  cat("Egyedi azonosítók:", length(unique(id)), "\n")
  cat("Hiányzó azonosítók:", sum(is.na(id)), "\n")
  cat("Első 10 azonosító:\n")
  print(head(id, 10))
}

# Átfedések páronként
azonositok_91 <- lapply(adatok_91, function(x) {
  unique(trimws(as.character(x$homeid)))
})

atfedes_91 <- outer(
  names(azonositok_91),
  names(azonositok_91),
  Vectorize(function(a, b) {
    length(intersect(
      azonositok_91[[a]],
      azonositok_91[[b]]
    ))
  })
)

cat("\nHáztartásazonosítók átfedése:\n")
print(atfedes_91)




# 92. R-LÉPÉS – Javított survey-összekapcsolás és lefedettség
# Eredeti objektumokat nem módosítunk.

survey_javitott_92 <- survey_responses

survey_javitott_92$homeid <- paste0(
  "home", as.character(survey_javitott_92$homeid)
)

teli_id_92 <- unique(winter_cluster_features$homeid)

survey_teli_92 <- survey_javitott_92[
  survey_javitott_92$homeid %in% teli_id_92,
]

cat("Téli háztartások:", length(teli_id_92), "\n")
cat("Összekapcsolt háztartások:",
    length(unique(survey_teli_92$homeid)), "\n")
cat("Személyszintű sorok:", nrow(survey_teli_92), "\n\n")

eredmeny_92 <- do.call(rbind, lapply(kerdesek_90, function(v) {
  
  x <- survey_teli_92[, c("homeid", v)]
  names(x)[2] <- "valasz"
  
  ervenyes <- !is.na(x$valasz) &
    trimws(as.character(x$valasz)) != ""
  
  x <- x[ervenyes, , drop = FALSE]
  
  elteres <- tapply(
    as.character(x$valasz),
    x$homeid,
    function(z) length(unique(z)) > 1
  )
  
  data.frame(
    valtozo = v,
    szemelyvalaszok = nrow(x),
    haztartasok = length(unique(x$homeid)),
    eltero_valaszu_haztartasok = sum(elteres)
  )
}))

print(eredmeny_92, row.names = FALSE)



# 93. R-LÉPÉS – A nyolc survey-változó válaszkódjai
# Korábbi objektumokat nem módosítunk.

for (v in kerdesek_90) {
  
  cat("\n================================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  x <- survey_teli_92[[v]]
  
  ervenyes <- !is.na(x) &
    trimws(as.character(x)) != ""
  
  cat("Érvényes személyválaszok:",
      sum(ervenyes), "\n")
  
  cat("Válaszok gyakorisága:\n")
  print(table(x[ervenyes], useNA = "ifany"))
}

cat("\n================================\n")
cat("Kérdésszövegek – energiaszegénységi témák:\n")

szovegek_93 <- unique(unlist(
  survey_questions[
    grepl(
      "energy|afford|financ|comfort|temp|damp|save",
      apply(survey_questions, 1, paste, collapse = " "),
      ignore.case = TRUE
    ),
    grep("wording", names(survey_questions)),
    drop = FALSE
  ],
  use.names = FALSE
))

szovegek_93 <- szovegek_93[
  !is.na(szovegek_93) &
    trimws(as.character(szovegek_93)) != ""
]

print(head(szovegek_93, 35))




# 94. R-LÉPÉS – Survey-változók és kérdésszövegek megfeleltetése

azonositok_94 <- sub("_(initial|mid|end)$", "", kerdesek_90)

kerdesek_talalat_94 <- survey_questions[
  apply(survey_questions, 1, function(sor) {
    szoveg <- paste(sor, collapse = " ")
    any(vapply(azonositok_94, function(id) {
      grepl(id, szoveg, fixed = TRUE)
    }, logical(1)))
  }),
]

cat("Talált dokumentációs sorok:",
    nrow(kerdesek_talalat_94), "\n\n")

for (i in seq_len(nrow(kerdesek_talalat_94))) {
  cat("\n----------------------------\n")
  cat("Dokumentációs sor:", i, "\n")
  
  sor <- kerdesek_talalat_94[i, ]
  
  for (nev in names(sor)) {
    ertek <- as.character(sor[[nev]])
    
    if (!is.na(ertek) && nzchar(trimws(ertek))) {
      cat(nev, ":", ertek, "\n")
    }
  }
}


# 95. R-LÉPÉS – Ward-klaszterek társadalmi-lakhatási profilja

ward_survey_95 <- merge(
  klaszterek_60[, c("homeid", "klaszter")],
  C_survey_324[, c(
    "homeid", "equivalised_income",
    "residents_clean", "hometype",
    "build_era_group"
  )],
  by = "homeid",
  all.x = TRUE
)

cat("Összekapcsolt háztartások:", nrow(ward_survey_95), "\n")
cat("\nKlaszterméretek:\n")
print(table(ward_survey_95$klaszter))

cat("\n--- Ekvivalens jövedelem ---\n")
print(by(
  ward_survey_95$equivalised_income,
  ward_survey_95$klaszter,
  function(x) c(
    n = sum(!is.na(x)),
    median = median(x, na.rm = TRUE),
    mean = mean(x, na.rm = TRUE)
  )
))

cat("\n--- Háztartásméret ---\n")
print(by(
  ward_survey_95$residents_clean,
  ward_survey_95$klaszter,
  function(x) c(
    n = sum(!is.na(x)),
    median = median(x, na.rm = TRUE),
    mean = mean(x, na.rm = TRUE)
  )
))

cat("\n--- Lakástípus klaszterenként ---\n")
print(table(
  ward_survey_95$klaszter,
  ward_survey_95$hometype,
  useNA = "ifany"
))

cat("\n--- Építési időszak klaszterenként ---\n")
print(table(
  ward_survey_95$klaszter,
  ward_survey_95$build_era_group,
  useNA = "ifany"
))




# 96. R-LÉPÉS – Jövedelemkategóriák a Ward-klaszterekben

cat("Jövedelemkategóriák:\n")
print(table(
  ward_survey_95$equivalised_income,
  useNA = "ifany"
))

# Hiányzó jövedelmi adatok nélkül
income_valid_96 <- ward_survey_95[
  !is.na(ward_survey_95$equivalised_income),
]

tabla_96 <- table(
  income_valid_96$klaszter,
  income_valid_96$equivalised_income
)

cat("\nJövedelmi megoszlás – darabszám:\n")
print(tabla_96)

cat("\nJövedelmi megoszlás – klaszteren belüli százalék:\n")
print(round(prop.table(tabla_96, margin = 1) * 100, 1))

cat("\nPearson-féle khi-négyzet próba:\n")
teszt_96 <- suppressWarnings(chisq.test(tabla_96))
print(teszt_96)

cat("\nVárható cellagyakoriságok:\n")
print(round(teszt_96$expected, 2))

cat("\nFisher-féle egzakt próba:\n")
print(fisher.test(tabla_96))






# 97. R-LÉPÉS – Építési időszak és Ward-klaszterek

tabla_97 <- table(
  ward_survey_95$klaszter,
  ward_survey_95$build_era_group
)

cat("Építési időszakok – darabszám:\n")
print(tabla_97)

cat("\nKlaszteren belüli százalékok:\n")
print(round(prop.table(tabla_97, 1) * 100, 1))

cat("\nPearson-féle khi-négyzet próba:\n")
teszt_97 <- suppressWarnings(chisq.test(tabla_97))
print(teszt_97)

cat("\nVárható cellagyakoriságok:\n")
print(round(teszt_97$expected, 2))

cat("\nCramér-féle V:\n")
n_97 <- sum(tabla_97)
v_97 <- sqrt(
  as.numeric(teszt_97$statistic) /
    (n_97 * (min(dim(tabla_97)) - 1))
)
print(v_97)

cat("\nMonte Carlo khi-négyzet próba:\n")
set.seed(123)
print(chisq.test(tabla_97, simulate.p.value = TRUE, B = 10000))




# 98. R-LÉPÉS – Megfizethetőség és hőkomfort Ward-klaszterenként

valtozok_98 <- c(
  "affordable_energy_4b_end",
  "comfortable_temp_1e_end"
)

survey_hh_98 <- do.call(rbind, lapply(valtozok_98, function(v) {
  
  x <- survey_teli_92[, c("homeid", v)]
  names(x)[2] <- "valasz"
  
  x$kod <- suppressWarnings(
    as.integer(sub("^([1-7]).*$", "\\1", as.character(x$valasz)))
  )
  
  x <- x[!is.na(x$kod) & x$kod %in% 1:7, ]
  
  h <- split(x$kod, x$homeid)
  
  data.frame(
    homeid = names(h),
    valtozo = v,
    kategoria = vapply(h, function(z) {
      if (length(unique(z)) > 1) return("eltérő válasz")
      if (z[1] <= 3) return("nehézség")
      if (z[1] == 4) return("semleges")
      "kedvező"
    }, character(1))
  )
}))

survey_hh_98 <- merge(
  survey_hh_98,
  klaszterek_60,
  by = "homeid"
)

for (v in valtozok_98) {
  cat("\n====================================\n")
  cat("Változó:", v, "\n")
  
  x <- survey_hh_98[survey_hh_98$valtozo == v, ]
  
  tab <- table(x$klaszter, x$kategoria)
  
  cat("\nHáztartások száma:\n")
  print(tab)
  
  cat("\nKlaszteren belüli százalékok:\n")
  print(round(prop.table(tab, 1) * 100, 1))
}



# 99. R-LÉPÉS – Survey-különbségek és válaszadási arányok

set.seed(123)

for (v in valtozok_98) {
  
  cat("\n====================================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  x <- survey_hh_98[
    survey_hh_98$valtozo == v &
      survey_hh_98$kategoria != "eltérő válasz",
  ]
  
  tabla <- table(x$klaszter, x$kategoria)
  
  cat("\nVálaszkategóriák (egyértelmű háztartási válaszok):\n")
  print(tabla)
  
  cat("\nMonte Carlo khi-négyzet próba:\n")
  print(chisq.test(
    tabla,
    simulate.p.value = TRUE,
    B = 10000
  ))
  
  # Válaszadási arány: legalább egy személy adott választ
  osszes_hh <- klaszterek_60[, c("homeid", "klaszter")]
  
  valaszolt_id <- unique(
    survey_hh_98$homeid[
      survey_hh_98$valtozo == v
    ]
  )
  
  osszes_hh$valaszolt <- ifelse(
    osszes_hh$homeid %in% valaszolt_id,
    "igen", "nem"
  )
  
  tabla_valasz <- table(
    osszes_hh$klaszter,
    osszes_hh$valaszolt
  )
  
  cat("\nVálaszadási lefedettség klaszterenként:\n")
  print(tabla_valasz)
  
  cat("\nVálaszadási arányok (%):\n")
  print(round(prop.table(tabla_valasz, 1) * 100, 1))
  
  cat("\nVálaszadás és klaszter kapcsolata:\n")
  print(chisq.test(
    tabla_valasz,
    simulate.p.value = TRUE,
    B = 10000
  ))
}


# 100. R-LÉPÉS – Cramér V és korrigált standardizált reziduumok

x_100 <- survey_hh_98[
  survey_hh_98$valtozo == "affordable_energy_4b_end" &
    survey_hh_98$kategoria != "eltérő válasz",
]

tabla_100 <- table(
  x_100$klaszter,
  x_100$kategoria
)

teszt_100 <- chisq.test(tabla_100)

n_100 <- sum(tabla_100)

cramer_v_100 <- sqrt(
  as.numeric(teszt_100$statistic) /
    (n_100 * (min(dim(tabla_100)) - 1))
)

cat("Cramér-féle V:\n")
print(cramer_v_100)

cat("\nVárt cellagyakoriságok:\n")
print(round(teszt_100$expected, 2))

cat("\nKorrigált standardizált reziduumok:\n")
print(round(teszt_100$stdres, 2))

cat("\nCellák hozzájárulása a khi-négyzethez:\n")
hozzajarulas_100 <- (
  (tabla_100 - teszt_100$expected)^2 /
    teszt_100$expected
)

print(round(hozzajarulas_100, 2))




# 101. R-LÉPÉS – Mért hőmérséklet és szubjektív hőkomfort

homerseklet_101 <- reverse_cluster_data_201[
  , c("homeid", "mean_temp_C")
]

komfort_101 <- survey_hh_98[
  survey_hh_98$valtozo == "comfortable_temp_1e_end" &
    survey_hh_98$kategoria != "eltérő válasz",
  c("homeid", "kategoria")
]

adat_101 <- merge(
  homerseklet_101,
  komfort_101,
  by = "homeid"
)

adat_101 <- adat_101[
  !is.na(adat_101$mean_temp_C), 
]

adat_101$homerseklet <- ifelse(
  adat_101$mean_temp_C < 18,
  "18 C alatt",
  "legalabb 18 C"
)

tabla_101 <- table(
  adat_101$homerseklet,
  adat_101$kategoria
)

cat("Összekapcsolt háztartások:", nrow(adat_101), "\n")

cat("\nDarabszámok:\n")
print(tabla_101)

cat("\nHőmérsékleti csoporton belüli százalékok:\n")
print(round(prop.table(tabla_101, 1) * 100, 1))

cat("\nMonte Carlo khi-négyzet próba:\n")
set.seed(123)
print(chisq.test(
  tabla_101,
  simulate.p.value = TRUE,
  B = 10000
))



# 102. R-LÉPÉS – Folytonos hőmérséklet és hőkomfort

cat("Téli átlaghőmérséklet hőkomfort-kategóriánként:\n")

print(by(
  adat_101$mean_temp_C,
  adat_101$kategoria,
  function(x) c(
    n = length(x),
    mean = mean(x),
    median = median(x),
    sd = sd(x),
    min = min(x),
    max = max(x)
  )
))

cat("\nKruskal–Wallis-próba:\n")
print(kruskal.test(
  mean_temp_C ~ kategoria,
  data = adat_101
))

cat("\nPáronkénti Wilcoxon-próbák (Holm-korrekció):\n")
print(pairwise.wilcox.test(
  adat_101$mean_temp_C,
  adat_101$kategoria,
  p.adjust.method = "holm",
  exact = FALSE
))

cat("\nHőmérsékleti eloszlások ábrája:\n")
boxplot(
  mean_temp_C ~ kategoria,
  data = adat_101,
  xlab = "Szubjektív hőkomfort",
  ylab = "Téli átlagos beltéri hőmérséklet (°C)",
  main = "Mért hőmérséklet és szubjektív hőkomfort"
)
abline(h = 18, lty = 2)




# 103. R-LÉPÉS – 18 °C alatti idő aránya és hőkomfort

hideg_103 <- winter_household_summary[
  , c("homeid", "share_below_18")
]

komfort_103 <- survey_hh_98[
  survey_hh_98$valtozo == "comfortable_temp_1e_end" &
    survey_hh_98$kategoria != "eltérő válasz",
  c("homeid", "kategoria")
]

adat_103 <- merge(
  hideg_103,
  komfort_103,
  by = "homeid"
)

adat_103 <- adat_103[
  !is.na(adat_103$share_below_18),
]

cat("Háztartások száma:", nrow(adat_103), "\n")

cat("\n18 °C alatti mérések aránya kategóriánként:\n")
print(by(
  adat_103$share_below_18,
  adat_103$kategoria,
  function(x) c(
    n = length(x),
    mean = mean(x),
    median = median(x),
    sd = sd(x)
  )
))

cat("\nKruskal–Wallis-próba:\n")
print(kruskal.test(
  share_below_18 ~ kategoria,
  data = adat_103
))

cat("\nPáronkénti Wilcoxon-próbák (Holm):\n")
print(pairwise.wilcox.test(
  adat_103$share_below_18,
  adat_103$kategoria,
  p.adjust.method = "holm",
  exact = FALSE
))

boxplot(
  share_below_18 ~ kategoria,
  data = adat_103,
  xlab = "Szubjektív hőkomfort",
  ylab = "18 °C alatti mérések aránya",
  main = "Hidegnek való kitettség és szubjektív hőkomfort"
)



# 104. R-LÉPÉS – Hidegnek való kitettség és megfizethetőség

megfizethetoseg_104 <- survey_hh_98[
  survey_hh_98$valtozo == "affordable_energy_4b_end" &
    survey_hh_98$kategoria != "eltérő válasz",
  c("homeid", "kategoria")
]

adat_104 <- merge(
  winter_household_summary[, c("homeid", "share_below_18")],
  megfizethetoseg_104,
  by = "homeid"
)

adat_104 <- adat_104[
  !is.na(adat_104$share_below_18),
]

cat("Háztartások száma:", nrow(adat_104), "\n")

cat("\n18 °C alatti mérések aránya megfizethetőség szerint:\n")
print(by(
  adat_104$share_below_18,
  adat_104$kategoria,
  function(x) c(
    n = length(x),
    mean = mean(x),
    median = median(x),
    sd = sd(x)
  )
))

cat("\nKruskal–Wallis-próba:\n")
print(kruskal.test(
  share_below_18 ~ kategoria,
  data = adat_104
))

cat("\nPáronkénti Wilcoxon-próbák (Holm-korrekció):\n")
print(pairwise.wilcox.test(
  adat_104$share_below_18,
  adat_104$kategoria,
  p.adjust.method = "holm",
  exact = FALSE
))

boxplot(
  share_below_18 ~ kategoria,
  data = adat_104,
  xlab = "Energiaszámlák szubjektív megfizethetősége",
  ylab = "18 °C alatti mérések aránya",
  main = "Hidegnek való kitettség és megfizethetőség"
)
# 105. R-LÉPÉS – Megfizethetőség és hidegkitettség, klaszterekre kontrollálva

adat_105 <- merge(
  adat_104,
  klaszterek_60[, c("homeid", "klaszter")],
  by = "homeid"
)

adat_105$kategoria <- factor(
  adat_105$kategoria,
  levels = c("kedvező", "nehézség", "semleges")
)

adat_105$klaszter <- factor(adat_105$klaszter)

cat("Elemzett háztartások:", nrow(adat_105), "\n")

cat("\nMegfizethetőségi kategóriák klaszterenként:\n")
print(table(adat_105$klaszter, adat_105$kategoria))

modell_105 <- lm(
  share_below_18 ~ kategoria + klaszter,
  data = adat_105
)

cat("\nLineáris regresszió:\n")
print(summary(modell_105))

cat("\n95%-os konfidenciaintervallumok:\n")
print(confint(modell_105))

cat("\nModell által magyarázott variancia:\n")
print(summary(modell_105)$r.squared)



# 106. R-LÉPÉS – HC3 robusztus standard hibák

if (!requireNamespace("sandwich", quietly = TRUE)) {
  install.packages("sandwich")
}

if (!requireNamespace("lmtest", quietly = TRUE)) {
  install.packages("lmtest")
}

library(sandwich)
library(lmtest)

# HC3 heteroszkedaszticitás-robusztus kovarianciamátrix
vcov_106 <- vcovHC(modell_105, type = "HC3")

cat("HC3 robusztus regressziós eredmények:\n")
eredmeny_106 <- coeftest(
  modell_105,
  vcov. = vcov_106
)
print(eredmeny_106)

# Robusztus 95%-os konfidenciaintervallumok
becsles_106 <- coef(modell_105)
se_106 <- sqrt(diag(vcov_106))
kritikus_106 <- qt(0.975, df.residual(modell_105))

ci_106 <- cbind(
  becsles = becsles_106,
  also_95 = becsles_106 - kritikus_106 * se_106,
  felso_95 = becsles_106 + kritikus_106 * se_106
)

cat("\nHC3 robusztus 95%-os konfidenciaintervallumok:\n")
print(round(ci_106, 4))




# 107. R-LÉPÉS – Frakcionális logit regresszió

modell_107 <- glm(
  share_below_18 ~ kategoria + klaszter,
  data = adat_105,
  family = quasibinomial(link = "logit")
)

cat("Frakcionális logit modell:\n")
print(summary(modell_107))

cat("\nHC3 robusztus standard hibák:\n")
print(lmtest::coeftest(
  modell_107,
  vcov. = sandwich::vcovHC(modell_107, type = "HC3")
))

cat("\nÁtlagos marginális hatások (százalékpont):\n")

valtozok_107 <- c("kategoria", "klaszter")

for (v in valtozok_107) {
  szintek <- levels(adat_105[[v]])
  referencia <- szintek[1]
  
  for (szint in szintek[-1]) {
    uj_0 <- adat_105
    uj_1 <- adat_105
    
    uj_0[[v]] <- factor(
      referencia, levels = szintek
    )
    uj_1[[v]] <- factor(
      szint, levels = szintek
    )
    
    hatas <- mean(
      predict(modell_107, newdata = uj_1, type = "response") -
        predict(modell_107, newdata = uj_0, type = "response")
    ) * 100
    
    cat(v, szint, "vs.", referencia, ":",
        round(hatas, 2), "százalékpont\n")
  }
}

# 108. R-LÉPÉS – GAMM adatforrásainak ellenőrzése

objektumok_108 <- ls(
  pattern = "temperature|weather|outdoor|external|gamm|temp"
)

cat("Lehetséges GAMM-adatforrások:\n")
print(objektumok_108)

cat("\nTéli beltéri hőmérsékleti adatok:\n")
if (exists("winter_temperature")) {
  print(dim(winter_temperature))
  print(names(winter_temperature))
}

cat("\nKülső hőmérsékletre utaló objektumok:\n")
print(
  objektumok_108[
    grepl(
      "weather|outdoor|external",
      objektumok_108,
      ignore.case = TRUE
    )
  ]
)





# 109. R-LÉPÉS – GAMM-bemenetek szerkezetének ellenőrzése

for (nev in c(
  "winter_temperature_hourly",
  "weather_edinburgh_244",
  "weather_raw_244",
  "daily_weather_248"
)) {
  cat("\n====================================\n")
  cat("ADATÁLLOMÁNY:", nev, "\n")
  
  if (exists(nev)) {
    x <- get(nev)
    
    cat("Méret:\n")
    print(dim(x))
    
    cat("\nOszlopnevek:\n")
    print(names(x))
    
    cat("\nElső 3 sor:\n")
    print(utils::head(x, 3))
  } else {
    cat("Az objektum nem található.\n")
  }
}




# 110. R-LÉPÉS – Órás GAMM-adatbázis összeállítása

cat("Időzónák:\n")
print(attr(winter_temperature_hourly$datetime, "tzone"))
print(attr(weather_edinburgh_244$datetime, "tzone"))

gamm_adat_110 <- merge(
  winter_temperature_hourly,
  weather_edinburgh_244,
  by = "datetime",
  all.x = TRUE
)

gamm_adat_110 <- merge(
  gamm_adat_110,
  klaszterek_60[, c("homeid", "klaszter")],
  by = "homeid",
  all.x = TRUE
)

cat("\nÖsszekapcsolt sorok:", nrow(gamm_adat_110), "\n")

cat("\nHiányzó külső hőmérséklet:\n")
print(sum(is.na(gamm_adat_110$outdoor_temp_C)))

cat("\nHiányzó klaszterbesorolás:\n")
print(sum(is.na(gamm_adat_110$klaszter)))

gamm_adat_110 <- subset(
  gamm_adat_110,
  !is.na(temperature_C) &
    !is.na(outdoor_temp_C) &
    !is.na(klaszter)
)

cat("\nModellezésre alkalmas sorok:\n")
print(nrow(gamm_adat_110))

cat("\nHáztartások száma:\n")
print(length(unique(gamm_adat_110$homeid)))

cat("\nKlaszterenkénti háztartások:\n")
print(tapply(
  gamm_adat_110$homeid,
  gamm_adat_110$klaszter,
  function(x) length(unique(x))
))

cat("\nIdőszak:\n")
print(range(gamm_adat_110$datetime))

cat("\nHőmérsékletek összefoglalása:\n")
print(summary(gamm_adat_110[
  , c("temperature_C", "outdoor_temp_C")
]))




# 111. R-LÉPÉS – Első GAMM napi adatokon

library(mgcv)

gamm_adat_111 <- gamm_adat_110

gamm_adat_111$date <- as.Date(
  gamm_adat_111$datetime, tz = "UTC"
)

# Háztartásonkénti napi átlagok
napi_111 <- aggregate(
  cbind(temperature_C, outdoor_temp_C) ~ homeid + klaszter + date,
  data = gamm_adat_111,
  FUN = mean
)

napi_111$homeid <- factor(napi_111$homeid)
napi_111$klaszter <- factor(napi_111$klaszter)
napi_111$nap <- as.numeric(
  napi_111$date - min(napi_111$date)
)

cat("Napi megfigyelések:", nrow(napi_111), "\n")
cat("Háztartások:", nlevels(napi_111$homeid), "\n")

# GAM véletlen háztartás-intercepttel
modell_111 <- bam(
  temperature_C ~
    klaszter +
    s(outdoor_temp_C, k = 10) +
    s(nap, k = 12) +
    s(homeid, bs = "re"),
  data = napi_111,
  method = "fREML",
  discrete = TRUE
)

cat("\nGAMM-jellegű modell eredménye:\n")
print(summary(modell_111))

cat("\nModell diagnosztika:\n")
print(gam.check(modell_111))






# 112. R-LÉPÉS – Napi reziduumok autokorrelációja

diagnosztika_112 <- napi_111

diagnosztika_112$reziduum <- residuals(
  modell_111,
  type = "response"
)

diagnosztika_112 <- diagnosztika_112[
  order(diagnosztika_112$homeid,
        diagnosztika_112$date),
]

# Csak valóban egymást követő napokat hasonlítunk össze
acf_112 <- by(
  diagnosztika_112,
  diagnosztika_112$homeid,
  function(x) {
    if (nrow(x) < 3) return(NA_real_)
    
    elozo <- head(x$reziduum, -1)
    kovetkezo <- tail(x$reziduum, -1)
    
    napkulonbseg <- as.numeric(diff(x$date))
    ervenyes <- napkulonbseg == 1
    
    if (sum(ervenyes) < 3) return(NA_real_)
    
    cor(elozo[ervenyes], kovetkezo[ervenyes])
  }
)

acf_112 <- as.numeric(acf_112)

cat("Háztartások értékelhető autokorrelációval:\n")
print(sum(is.finite(acf_112)))

cat("\nEgynapos reziduális autokorreláció:\n")
print(summary(acf_112))

cat("\n0,3 feletti autokorrelációjú háztartások aránya:\n")
print(mean(acf_112 > 0.3, na.rm = TRUE))

hist(
  acf_112,
  breaks = 20,
  main = "Napi reziduumok autokorrelációja",
  xlab = "Háztartáson belüli egynapos korreláció"
)



# 113. R-LÉPÉS – GAMM AR(1) hibastruktúrával

library(mgcv)

# Háztartásonként időrendbe rendezés
napi_113 <- napi_111[
  order(napi_111$homeid, napi_111$date),
]

# Új AR(1) sorozat indul háztartásváltáskor
# és minden egynaposnál hosszabb mérési szünet után
napi_113$AR_start <- c(
  TRUE,
  as.character(tail(napi_113$homeid, -1)) !=
    as.character(head(napi_113$homeid, -1)) |
    as.numeric(diff(napi_113$date)) != 1
)

# Kezdeti autokorrelációs paraméter
rho_113 <- median(acf_112, na.rm = TRUE)

cat("Alkalmazott rho:", rho_113, "\n")
cat("AR(1) sorozatok száma:",
    sum(napi_113$AR_start), "\n")

# Újrabecslés
modell_113 <- bam(
  temperature_C ~
    klaszter +
    s(outdoor_temp_C, k = 10) +
    s(nap, k = 12) +
    s(homeid, bs = "re"),
  data = napi_113,
  method = "fREML",
  discrete = TRUE,
  rho = rho_113,
  AR.start = napi_113$AR_start
)

cat("\nAR(1)-korrigált modell:\n")
print(summary(modell_113))

cat("\nKlaszteregyütthatók összehasonlítása:\n")
print(rbind(
  eredeti = coef(summary(modell_111))$p.table["klaszter3", ],
  AR1 = coef(summary(modell_113))$p.table["klaszter3", ]
))



# 114. R-LÉPÉS – AR(1) utáni reziduális autokorreláció

cat("AR(1) standardizált reziduumok elérhetők:\n")
print(!is.null(modell_113$std.rsd))

if (!is.null(modell_113$std.rsd)) {
  
  ellenorzes_114 <- napi_113
  ellenorzes_114$reziduum <- as.numeric(modell_113$std.rsd)
  
  acf_114 <- by(
    ellenorzes_114,
    ellenorzes_114$homeid,
    function(x) {
      elozo <- head(x$reziduum, -1)
      kovetkezo <- tail(x$reziduum, -1)
      
      ervenyes <- as.numeric(diff(x$date)) == 1
      
      if (sum(ervenyes) < 3) return(NA_real_)
      
      cor(elozo[ervenyes], kovetkezo[ervenyes])
    }
  )
  
  acf_114 <- as.numeric(acf_114)
  
  cat("\nKorábbi reziduális korreláció:\n")
  print(summary(acf_112))
  
  cat("\nAR(1) utáni standardizált reziduumkorreláció:\n")
  print(summary(acf_114))
  
  cat("\n0,3 feletti korrelációjú háztartások aránya:\n")
  print(mean(acf_114 > 0.3, na.rm = TRUE))
  
} else {
  cat("A modell nem tartalmaz std.rsd értékeket.\n")
}


# 115. R-LÉPÉS – Témavezetői klaszterösszefoglaló

library(dplyr)

# Háztartásszintű téli mutatók
osszefoglalo_115 <- klaszterek_60 %>%
  left_join(
    winter_household_summary %>%
      select(homeid, mean_W, mean_temp_C, share_below_18),
    by = "homeid"
  ) %>%
  group_by(klaszter) %>%
  summarise(
    haztartasok = n(),
    atlag_fogyasztas_W = round(mean(mean_W, na.rm = TRUE), 1),
    atlag_belteri_homerseklet_C =
      round(mean(mean_temp_C, na.rm = TRUE), 2),
    atlag_hidegkitettség_szazalek =
      round(100 * mean(share_below_18, na.rm = TRUE), 1),
    atlagosan_18_alatti_haztartasok =
      sum(mean_temp_C < 18, na.rm = TRUE),
    .groups = "drop"
  )

cat("WARD-KLASZTEREK – TÉMAVEZETŐI ÖSSZEFOGLALÓ\n")
print(osszefoglalo_115, width = Inf)

cat("\nGAMM – AR(1) KLASZTEREGYÜTTHATÓK\n")
print(summary(modell_113)$p.table)




# 116. R-LÉPÉS – Objektív és szubjektív mutatók egy táblázatban

library(dplyr)

szubjektiv_116 <- survey_hh_98 %>%
  filter(
    kategoria != "eltérő válasz",
    valtozo %in% c(
      "affordable_energy_4b_end",
      "comfortable_temp_1e_end"
    )
  ) %>%
  group_by(klaszter, valtozo) %>%
  summarise(
    valaszolok = n(),
    nehezseg_db = sum(kategoria == "nehézség"),
    nehezseg_szazalek = round(
      100 * mean(kategoria == "nehézség"), 1
    ),
    kedvezo_szazalek = round(
      100 * mean(kategoria == "kedvező"), 1
    ),
    .groups = "drop"
  )

cat("SZUBJEKTÍV MUTATÓK KLASZTERENKÉNT:\n")
print(szubjektiv_116, n = Inf, width = Inf)

cat("\nOBJEKTÍV MUTATÓK:\n")
print(osszefoglalo_115, width = Inf)



# 117. R-LÉPÉS – Ward és K-means összehasonlítása

modszerek_117 <- data.frame(
  modell = c("A", "A", "B", "B"),
  eljaras = c("Ward", "K-means", "Ward", "K-means"),
  klaszterszam = c(3, 3, 2, 2),
  silhouette = c(0.1955, 0.1744, 0.1202, 0.1895)
)

cat("KLASZTEREZÉSI MÓDSZEREK ÖSSZEHASONLÍTÁSA:\n")
print(modszerek_117, row.names = FALSE)

cat("\nWARD ÉS K-MEANS BESOROLÁSOK EGYEZÉSE:\n")

egyezes_117 <- data.frame(
  modell = c("A", "B"),
  ARI = c(0.5072, 0.2011)
)

print(egyezes_117, row.names = FALSE)




# 118. R-LÉPÉS – C modell bemeneti adatainak azonosítása

cat("C modell lehetséges objektumai:\n")

print(ls(pattern = "cluster_C|cluster_multidomain|kmeans_C"))

for (nev in c("cluster_multidomain", "cluster_C2")) {
  
  cat("\n==============================\n")
  cat("Objektum:", nev, "\n")
  
  if (exists(nev)) {
    x <- get(nev)
    
    cat("Osztály:\n")
    print(class(x))
    
    cat("Méret:\n")
    print(dim(x))
    
    cat("Oszlopok vagy komponensek:\n")
    print(names(x))
    
    if (is.data.frame(x) || is.matrix(x)) {
      cat("Első 3 sor:\n")
      print(head(x, 3))
    }
  }
}



# 119. R-LÉPÉS – Klaszterspecifikus GAMM-görbék

library(mgcv)

napi_119 <- napi_113
napi_119$klaszter <- factor(napi_119$klaszter)

modell_119 <- bam(
  temperature_C ~
    klaszter +
    s(outdoor_temp_C, by = klaszter, k = 8) +
    s(nap, k = 12) +
    s(homeid, bs = "re"),
  data = napi_119,
  method = "fREML",
  discrete = TRUE,
  rho = rho_113,
  AR.start = napi_119$AR_start
)

cat("KLASZTERSPECIFIKUS GAMM EREDMÉNYEI:\n")
print(summary(modell_119))

cat("\nAZ EGYES GÖRBÉK:\n")
plot(
  modell_119,
  select = 1:3,
  pages = 1,
  shade = TRUE,
  scale = 0
)


# 120. R-LÉPÉS – Klaszterspecifikus GAMM-görbék

library(ggplot2)

# Külső hőmérséklet közös tartománya
kulso_120 <- seq(
  quantile(napi_119$outdoor_temp_C, 0.05),
  quantile(napi_119$outdoor_temp_C, 0.95),
  length.out = 100
)

# Predikciós adatbázis
pred_120 <- expand.grid(
  outdoor_temp_C = kulso_120,
  klaszter = levels(napi_119$klaszter)
)

pred_120$klaszter <- factor(
  pred_120$klaszter,
  levels = levels(napi_119$klaszter)
)

pred_120$nap <- median(napi_119$nap)

pred_120$homeid <- factor(
  levels(napi_119$homeid)[1],
  levels = levels(napi_119$homeid)
)

# Háztartási véletlen hatás kizárása
becsles_120 <- predict(
  modell_119,
  newdata = pred_120,
  type = "response",
  exclude = "s(homeid)",
  se.fit = TRUE
)

pred_120$becsult_temp <- becsles_120$fit

pred_120$also <- (
  becsles_120$fit - 1.96 * becsles_120$se.fit
)

pred_120$felso <- (
  becsles_120$fit + 1.96 * becsles_120$se.fit
)

# Közös grafikon
grafikon_120 <- ggplot(
  pred_120,
  aes(
    x = outdoor_temp_C,
    y = becsult_temp,
    color = klaszter,
    fill = klaszter
  )
) +
  geom_ribbon(
    aes(ymin = also, ymax = felso),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "Beltéri hőmérséklet és külső hőmérséklet",
    subtitle = "AR(1)-korrigált GAMM, Ward-klaszterenként",
    x = "Külső hőmérséklet (°C)",
    y = "Becsült beltéri hőmérséklet (°C)",
    color = "Klaszter",
    fill = "Klaszter"
  ) +
  theme_minimal()

print(grafikon_120)



# 121. R-LÉPÉS – Közös és klaszterspecifikus GAMM összehasonlítása

osszehasonlitas_121 <- data.frame(
  modell = c("Közös görbe (113)", "Külön görbék (119)"),
  AIC = c(AIC(modell_113), AIC(modell_119)),
  korrigalt_R2 = c(
    summary(modell_113)$r.sq,
    summary(modell_119)$r.sq
  ),
  magyarazott_deviancia = c(
    summary(modell_113)$dev.expl,
    summary(modell_119)$dev.expl
  )
)

print(osszehasonlitas_121, row.names = FALSE)

cat("\nAIC különbség (119 mínusz 113):\n")
print(AIC(modell_119) - AIC(modell_113))




# 125. R-LÉPÉS – Teljes minta: jövedelem és deprivációs változók

cat("TELJES HÁZTARTÁSI MINTA:\n")
cat("Háztartások száma:",
    length(unique(home_metadata$homeid)), "\n")

# 1. Jövedelmi helyzet
if ("equivalised_income" %in% names(home_metadata)) {
  
  cat("\nEKVIVALIZÁLT JÖVEDELEM – GYAKORISÁG:\n")
  
  print(table(
    home_metadata$equivalised_income,
    useNA = "ifany"
  ))
  
  cat("\nSZÁZALÉKOS MEGOSZLÁS (HIÁNYZÓKKAL):\n")
  
  print(round(100 * prop.table(table(
    home_metadata$equivalised_income,
    useNA = "ifany"
  )), 1))
}

# 2. Lehetséges társadalmi deprivációs változók
minta_125 <- "income|financial|finance|poverty|depriv|benefit|employment|unemploy|work|tenure|rent|social|education|disab|health|household|residents|occup"

cat("\nRELEVÁNS HOME_METADATA VÁLTOZÓK:\n")
print(grep(minta_125, names(home_metadata),
           value = TRUE, ignore.case = TRUE))

cat("\nRELEVÁNS SURVEY VÁLTOZÓK:\n")
print(grep(minta_125, names(survey_responses),
           value = TRUE, ignore.case = TRUE))

# 3. Jövedelmi és társadalmi változók lefedettsége
jeloltek_125 <- grep(
  minta_125, names(home_metadata),
  value = TRUE, ignore.case = TRUE
)

cat("\nHOME_METADATA – LEFEDETTSÉG:\n")

print(data.frame(
  valtozo = jeloltek_125,
  ervenyes_haztartas = sapply(
    home_metadata[jeloltek_125],
    function(x) sum(!is.na(x) & trimws(as.character(x)) != "")
  )
), row.names = FALSE)






# 126. R-LÉPÉS – Pénzügyi nehézségek survey-változói

valtozok_126 <- c(
  "finances_managing_1d_initial",
  "finances_managing_1d_mid",
  "income_change_initial"
)

for (v in valtozok_126) {
  
  cat("\n============================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  if (v %in% names(survey_responses)) {
    
    x <- survey_responses[[v]]
    
    cat("\nVálaszkategóriák:\n")
    print(table(x, useNA = "ifany"))
    
    ervenyes <- !is.na(x) &
      trimws(as.character(x)) != "" &
      !tolower(trimws(as.character(x))) %in%
      c("missing", "na", "n/a")
    
    cat("\nÉrvényes személyes válaszok:",
        sum(ervenyes), "\n")
    
    cat("Érintett különböző háztartások:",
        length(unique(
          survey_responses$homeid[ervenyes]
        )), "\n")
    
    # Egy háztartáson belül lehet több, eltérő válasz
    haztartasi_valaszok <- split(
      as.character(x[ervenyes]),
      survey_responses$homeid[ervenyes]
    )
    
    eltero <- sum(sapply(
      haztartasi_valaszok,
      function(z) length(unique(z)) > 1
    ))
    
    cat("Eltérő válaszokat adó háztartások:",
        eltero, "\n")
  }
}



# 127. R-LÉPÉS – Jövedelem és pénzügyi nehézség kereszttáblája

survey_127 <- survey_responses[
  !is.na(survey_responses$finances_managing_1d_initial),
  c("homeid", "finances_managing_1d_initial")
]

survey_127 <- unique(survey_127)

adat_127 <- merge(
  home_metadata[, c("homeid", "equivalised_income")],
  survey_127,
  by = "homeid",
  all.x = TRUE
)

valasz_127 <- as.character(
  adat_127$finances_managing_1d_initial
)

adat_127$anyagi_helyzet <- ifelse(
  valasz_127 %in% c(
    "Finding it quite difficult",
    "Finding it very difficult"
  ),
  "Kifejezett nehézség",
  ifelse(
    valasz_127 == "Just about getting by",
    "Éppen boldogul",
    ifelse(
      valasz_127 %in% c(
        "Doing alright",
        "Living comfortably"
      ),
      "Megfelelően boldogul",
      "Nem értékelhető"
    )
  )
)

cat("HÁZTARTÁSOK SZÁMA:\n")
print(nrow(adat_127))

cat("\nJÖVEDELEM × ANYAGI HELYZET:\n")
print(table(
  adat_127$equivalised_income,
  adat_127$anyagi_helyzet,
  useNA = "ifany"
))

cat("\nMEDIÁN ALATTI ÉS ANYAGILAG SÉRÜLÉKENY:\n")
print(sum(
  adat_127$equivalised_income == "below_median" &
    adat_127$anyagi_helyzet %in% c(
      "Kifejezett nehézség",
      "Éppen boldogul"
    ),
  na.rm = TRUE
))





# 128. R-LÉPÉS – HOMEID összekapcsolási probléma

cat("HOME_METADATA HOMEID:\n")
print(class(home_metadata$homeid))
print(head(home_metadata$homeid, 10))

cat("\nSURVEY_RESPONSES HOMEID:\n")
print(class(survey_responses$homeid))
print(head(survey_responses$homeid, 10))

# Egységes karakteres összehasonlítás
id_meta_128 <- trimws(as.character(home_metadata$homeid))
id_survey_128 <- trimws(as.character(survey_responses$homeid))

cat("\nEGYEDI AZONOSÍTÓK SZÁMA:\n")
cat("Metadata:", length(unique(id_meta_128)), "\n")
cat("Survey:", length(unique(id_survey_128)), "\n")

cat("\nEGYEZŐ HÁZTARTÁSAZONOSÍTÓK:\n")
print(length(intersect(id_meta_128, id_survey_128)))

cat("\nCSAK METADATA-BAN SZEREPLŐ AZONOSÍTÓK (első 10):\n")
print(head(setdiff(id_meta_128, id_survey_128), 10))

cat("\nCSAK SURVEY-BEN SZEREPLŐ AZONOSÍTÓK (első 10):\n")
print(head(setdiff(id_survey_128, id_meta_128), 10))




# 128. R-LÉPÉS – HOMEID összekapcsolási probléma

cat("HOME_METADATA HOMEID:\n")
print(class(home_metadata$homeid))
print(head(home_metadata$homeid, 10))

cat("\nSURVEY_RESPONSES HOMEID:\n")
print(class(survey_responses$homeid))
print(head(survey_responses$homeid, 10))

# Egységes karakteres összehasonlítás
id_meta_128 <- trimws(as.character(home_metadata$homeid))
id_survey_128 <- trimws(as.character(survey_responses$homeid))

cat("\nEGYEDI AZONOSÍTÓK SZÁMA:\n")
cat("Metadata:", length(unique(id_meta_128)), "\n")
cat("Survey:", length(unique(id_survey_128)), "\n")

cat("\nEGYEZŐ HÁZTARTÁSAZONOSÍTÓK:\n")
print(length(intersect(id_meta_128, id_survey_128)))

cat("\nCSAK METADATA-BAN SZEREPLŐ AZONOSÍTÓK (első 10):\n")
print(head(setdiff(id_meta_128, id_survey_128), 10))

cat("\nCSAK SURVEY-BEN SZEREPLŐ AZONOSÍTÓK (első 10):\n")
print(head(setdiff(id_survey_128, id_meta_128), 10))





# 129. R-LÉPÉS – Javított azonosítók, háztartásszintű kereszttábla

survey_129 <- survey_responses[
  !is.na(survey_responses$finances_managing_1d_initial),
  c("homeid", "finances_managing_1d_initial")
]

survey_129$homeid <- paste0("home", survey_129$homeid)
survey_129 <- unique(survey_129)

# Ellenőrizzük, nincs-e többféle válasz egy háztartáshoz
stopifnot(!anyDuplicated(survey_129$homeid))

adat_129 <- merge(
  home_metadata[, c("homeid", "equivalised_income")],
  survey_129,
  by = "homeid",
  all.x = TRUE
)

stopifnot(nrow(adat_129) == 255)

cat("Összekapcsolt háztartások:",
    sum(!is.na(adat_129$finances_managing_1d_initial)),
    "/ 255\n")

valasz_129 <- as.character(adat_129$finances_managing_1d_initial)

adat_129$anyagi_helyzet <- ifelse(
  valasz_129 %in% c(
    "Finding it quite difficult",
    "Finding it very difficult"
  ),
  "Kifejezett nehézség",
  ifelse(
    valasz_129 == "Just about getting by",
    "Éppen boldogul",
    ifelse(
      valasz_129 %in% c("Doing alright", "Living comfortably"),
      "Megfelelően boldogul",
      "Nem értékelhető"
    )
  )
)

cat("\nJÖVEDELEM × ANYAGI HELYZET:\n")
print(table(
  adat_129$equivalised_income,
  adat_129$anyagi_helyzet,
  useNA = "ifany"
))

cat("\nMEDIÁN ALATTI + KIFEJEZETT NEHÉZSÉG:\n")
print(sum(
  adat_129$equivalised_income == "below_median" &
    adat_129$anyagi_helyzet == "Kifejezett nehézség",
  na.rm = TRUE
))

cat("\nMEDIÁN ALATTI + TÁGABB PÉNZÜGYI SÉRÜLÉKENYSÉG:\n")
print(sum(
  adat_129$equivalised_income == "below_median" &
    adat_129$anyagi_helyzet %in%
    c("Kifejezett nehézség", "Éppen boldogul"),
  na.rm = TRUE
))





# 130. R-LÉPÉS – További deprivációs indikátorok keresése

kulcsszavak_130 <- paste(
  c("afford", "debt", "arrear", "bill", "benefit",
    "food", "meal", "poverty", "depriv", "difficult",
    "housing", "house", "tenure", "rent", "mortgage",
    "damp", "mould", "repair", "condition",
    "health", "disab", "employment", "workingstatus",
    "education", "financial", "finances", "income"),
  collapse = "|"
)

valtozok_130 <- grep(
  kulcsszavak_130,
  names(survey_responses),
  value = TRUE,
  ignore.case = TRUE
)

eredmeny_130 <- data.frame(
  valtozo = valtozok_130,
  ervenyes_valasz = sapply(
    survey_responses[valtozok_130],
    function(x) sum(
      !is.na(x) &
        trimws(as.character(x)) != "" &
        !tolower(trimws(as.character(x))) %in%
        c("missing", "refused", "don't know")
    )
  ),
  stringsAsFactors = FALSE
)

eredmeny_130 <- eredmeny_130[
  order(-eredmeny_130$ervenyes_valasz),
]

print(eredmeny_130, row.names = FALSE)




# 131. R-LÉPÉS – További társadalmi hátrányok vizsgálata

valtozok_131 <- c(
  "access_education_8_initial",
  "income_change_initial",
  "damp_probs_1d_end",
  "workingstatus_repeat_end"
)

for (v in valtozok_131) {
  
  cat("\n================================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  x <- survey_responses[[v]]
  
  cat("\nVÁLASZKATEGÓRIÁK:\n")
  print(table(x, useNA = "ifany"))
  
  ervenyes <- !is.na(x) &
    trimws(as.character(x)) != "" &
    !tolower(trimws(as.character(x))) %in%
    c("missing", "refused", "don't know", "n/a")
  
  cat("\nÉrvényes válaszok:",
      sum(ervenyes), "\n")
  
  cat("Érintett háztartások:",
      length(unique(survey_responses$homeid[ervenyes])),
      "\n")
}







# 132. R-LÉPÉS – Tág sérülékenységi szűrő, 255 háztartás

# Kiindulás: a 129. lépés összekapcsolt háztartási adatai
adat_132 <- adat_129

# Azonosítók egységesítése a survey-ben
survey_132 <- survey_responses
survey_132$homeid <- paste0("home", survey_132$homeid)

# Háztartásonként: volt-e legalább egy kedvezőtlen válasz?
van_jelzes_132 <- function(valtozo, kedvezotlen) {
  x <- as.character(survey_132[[valtozo]])
  jelzett <- unique(survey_132$homeid[
    !is.na(x) & x %in% kedvezotlen
  ])
  adat_132$homeid %in% jelzett
}

# 1. Alacsonyabb jövedelem
adat_132$alacsony_jov <- 
  adat_132$equivalised_income == "below_median"

# 2. Pénzügyi nehézség – tág definíció
adat_132$penzugyi_nehezseg <- 
  adat_132$anyagi_helyzet %in%
  c("Kifejezett nehézség", "Éppen boldogul")

# 3. Jövedelemcsökkenés
adat_132$jovedelemcsokkenes <- van_jelzes_132(
  "income_change_initial", "Gone down"
)

# 4. Oktatáshoz nehéz hozzáférés (1–3)
adat_132$oktatas_nehez <- van_jelzes_132(
  "access_education_8_initial",
  c("1: Very difficult to access", "2", "3")
)

# 5. Lakásnedvesedésre utaló válasz (5–7)
adat_132$nedvesedes <- van_jelzes_132(
  "damp_probs_1d_end",
  c("5", "6", "7: Strongly agree")
)

# 6. Munkanélküliség vagy tartós betegség/fogyatékosság
adat_132$munkaeropiaci_hatrany <- van_jelzes_132(
  "workingstatus_repeat_end",
  c(
    "Unemployed (seeking work)",
    "Unemployed (not seeking work)",
    "Permanently sick/disabled"
  )
)

jelzok_132 <- c(
  "alacsony_jov",
  "penzugyi_nehezseg",
  "jovedelemcsokkenes",
  "oktatas_nehez",
  "nedvesedes",
  "munkaeropiaci_hatrany"
)

# Háztartásonként hány hátrányjelző van?
adat_132$jelzok_szama <- rowSums(
  adat_132[, jelzok_132], na.rm = TRUE
)

# Tág szűrő: legalább egy jelzés
adat_132$potencialisan_serulekeny <-
  adat_132$jelzok_szama >= 1

cat("TELJES MINTA:", nrow(adat_132), "\n")

cat("\nJELZŐNKÉNTI HÁZTARTÁSSZÁM:\n")
print(colSums(adat_132[, jelzok_132]))

cat("\nHÁTRÁNYJELZŐK SZÁMA HÁZTARTÁSONKÉNT:\n")
print(table(adat_132$jelzok_szama))

cat("\nLEGALÁBB EGY JELZŐVEL RENDELKEZŐ HÁZTARTÁS:\n")
print(sum(adat_132$potencialisan_serulekeny))

cat("\nARÁNY A TELJES MINTÁBAN (%):\n")
print(round(
  mean(adat_132$potencialisan_serulekeny) * 100, 1
))

# Azonosított háztartások és bekerülési okok
serulekenyek_132 <- adat_132[
  adat_132$potencialisan_serulekeny,
  c("homeid", "jelzok_szama", jelzok_132)
]

cat("\nELSŐ 20 AZONOSÍTOTT HÁZTARTÁS:\n")
print(head(serulekenyek_132, 20), row.names = FALSE)






# 134. R-LÉPÉS – Energia- és számlafizetési survey-kérdések

energia_valtozok_134 <- grep(
  "energy|bill|afford|fuel|payment|arrear|debt|paying|cost",
  names(survey_responses),
  value = TRUE,
  ignore.case = TRUE
)

cat("ENERGIÁVAL ÉS SZÁMLÁKKAL KAPCSOLATOS VÁLTOZÓK:\n")
print(energia_valtozok_134)

for (v in energia_valtozok_134) {
  
  cat("\n====================================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  x <- as.character(survey_responses[[v]])
  
  cat("\nVÁLASZKATEGÓRIÁK:\n")
  print(table(x, useNA = "ifany"))
  
  ervenyes <- !is.na(x) &
    trimws(x) != "" &
    !tolower(trimws(x)) %in%
    c("missing", "refused", "don't know", "n/a")
  
  cat("\nÉrvényes válaszok:",
      sum(ervenyes), "\n")
  
  cat("Érintett különböző háztartások:",
      length(unique(
        survey_responses$homeid[ervenyes]
      )), "\n")
}



# 135. R-LÉPÉS – Energiával kapcsolatos jelzők és kibővített csoport

adat_135 <- adat_132

# Energia megfizethetőségi nehézség: 1–3-as válasz
adat_135$energia_nem_megfizetheto <- van_jelzes_132(
  "affordable_energy_4b_end",
  c("1: Strongly disagree", "2", "3")
)

# Második energiával kapcsolatos pénzügyi változó:
# egyelőre csak feltételes jelző, nem végleges deprivációs indikátor
adat_135$energia_penzugyi_jelzes <- van_jelzes_132(
  "finances_energy_1d_end",
  c("1: Strongly disagree", "2", "3")
)

# A korábbi 6 indikátor + biztosan értelmezhető energiaindikátor
biztos_jelzok_135 <- c(
  jelzok_132,
  "energia_nem_megfizetheto"
)

adat_135$jelzok_szama <- rowSums(
  adat_135[, biztos_jelzok_135],
  na.rm = TRUE
)

adat_135$potencialisan_serulekeny <-
  adat_135$jelzok_szama >= 1

cat("TELJES MINTA:", nrow(adat_135), "\n")

cat("\nENERGIA-MEGFIZETHETŐSÉGI NEHÉZSÉG:\n")
print(sum(adat_135$energia_nem_megfizetheto))

cat("\nMÁSODIK ENERGIAPÉNZÜGYI JELZŐ (FELTÉTELES):\n")
print(sum(adat_135$energia_penzugyi_jelzes))

cat("\nKORÁBBI SÉRÜLÉKENY CSOPORT:\n")
print(sum(adat_132$potencialisan_serulekeny))

cat("\nKIBŐVÍTETT SÉRÜLÉKENY CSOPORT:\n")
print(sum(adat_135$potencialisan_serulekeny))

cat("\nÚJONNAN BEKERÜLŐ HÁZTARTÁSOK:\n")
print(sum(
  !adat_132$potencialisan_serulekeny &
    adat_135$potencialisan_serulekeny
))

cat("\nJELZŐK SZÁMA SZERINT:\n")
print(table(adat_135$jelzok_szama))

cat("\nA MÁSODIK ENERGIAPÉNZÜGYI JELZŐ TOVÁBBI ESETEI:\n")
print(sum(
  !adat_135$potencialisan_serulekeny &
    adat_135$energia_penzugyi_jelzes
))




# 136. R-LÉPÉS – Kérdésszövegek és változómetaadatok

valtozok_136 <- c(
  "affordable_energy_4b_end",
  "finances_energy_1d_end"
)

for (v in valtozok_136) {
  
  cat("\n====================================\n")
  cat("VÁLTOZÓ:", v, "\n")
  
  x <- survey_responses[[v]]
  
  cat("\nVÁLTOZÓ ATTRIBÚTUMAI:\n")
  print(attributes(x))
  
  cat("\nVÁLASZOK:\n")
  print(table(x, useNA = "ifany"))
}

cat("\nSURVEY ADATBÁZIS ATTRIBÚTUMAI:\n")
print(attributes(survey_responses)[
  setdiff(names(attributes(survey_responses)),
          c("names", "row.names"))
])

cat("\nKÉRDŐÍVRE / KÓDKÖNYVRE UTALÓ OBJEKTUMOK:\n")
print(grep(
  "question|codebook|dictionary|metadata|survey|label",
  ls(),
  value = TRUE,
  ignore.case = TRUE
))



# A 131 háztartás egyediségének ellenőrzése

azonositott_135 <- adat_135[
  adat_135$potencialisan_serulekeny, ]

cat("Sorok száma:", nrow(azonositott_135), "\n")
cat("Egyedi háztartások:",
    length(unique(azonositott_135$homeid)), "\n")
cat("Duplikált azonosítók:",
    sum(duplicated(azonositott_135$homeid)), "\n")



# 137. R-LÉPÉS – Az energiás kérdések szövegének keresése

for (nev in c("survey_question_wordings",
              "survey_questions")) {
  
  cat("\n==============================\n")
  cat("OBJEKTUM:", nev, "\n")
  
  x <- get(nev)
  
  cat("\nOSZTÁLY:\n")
  print(class(x))
  
  cat("\nSTRUKTÚRA:\n")
  str(x, max.level = 1)
  
  cat("\nENERGIÁS KÉRDÉSEKRE UTALÓ TALÁLATOK:\n")
  
  sorok <- capture.output(print(x))
  
  talalat <- grep(
    "affordable_energy|finances_energy",
    sorok,
    ignore.case = TRUE
  )
  
  if (length(talalat) > 0) {
    print(sorok[talalat])
  } else {
    cat("Nincs közvetlen találat.\n")
    print(head(x, 5))
  }
}





# 138. R-LÉPÉS – Négy kérdés pontos szövegének ellenőrzése

keresett_138 <- c(
  "affordable_energy_4b",
  "finances_energy_1d",
  "access_education_8",
  "damp_probs_1d"
)

for (v in keresett_138) {
  
  sor <- survey_question_wordings[
    survey_question_wordings$questionid == v, ,
    drop = FALSE
  ]
  
  cat("\n========================================\n")
  cat("KÉRDÉS AZONOSÍTÓJA:", v, "\n")
  
  if (nrow(sor) == 0) {
    cat("Nem található.\n")
    next
  }
  
  for (oszlop in c(
    "superquestion_wording_initial",
    "question_wording_initial",
    "superquestion_wording_end",
    "question_wording_end"
  )) {
    
    ertek <- sor[[oszlop]][1]
    
    if (!is.na(ertek) && nzchar(trimws(ertek))) {
      cat("\n", oszlop, ":\n", ertek, "\n", sep = "")
    }
  }
}



# 139. R-LÉPÉS – Kibővített sérülékenységi szűrő

adat_139 <- adat_135

# A második energiás jelzőt is bevonjuk
jelzok_139 <- c(
  jelzok_132,
  "energia_nem_megfizetheto",
  "energia_penzugyi_jelzes"
)

# Jelzők száma háztartásonként
adat_139$jelzok_szama <- rowSums(
  adat_139[, jelzok_139],
  na.rm = TRUE
)

# Legalább egy jelző
adat_139$potencialisan_serulekeny <-
  adat_139$jelzok_szama >= 1

# Egyedi háztartások listája
serulekenyek_139 <- adat_139[
  adat_139$potencialisan_serulekeny,
]

cat("TELJES MINTA:", nrow(adat_139), "\n")

cat("\nAZONOSÍTOTT HÁZTARTÁSOK:\n")
print(nrow(serulekenyek_139))

cat("\nEGYEDI HOMEID-K:\n")
print(length(unique(serulekenyek_139$homeid)))

cat("\nDUPLIKÁCIÓK:\n")
print(sum(duplicated(serulekenyek_139$homeid)))

cat("\nARÁNY A TELJES MINTÁBAN (%):\n")
print(round(
  nrow(serulekenyek_139) / nrow(adat_139) * 100, 1
))

cat("\nJELZŐK SZÁMA SZERINT:\n")
print(table(adat_139$jelzok_szama))

cat("\nAZ EGYES JELZŐK GYAKORISÁGA:\n")
print(colSums(adat_139[, jelzok_139]))

cat("\nCSAK AZ ENERGIÁS KÉRDÉSEK MIATT BEKERÜLŐK:\n")
print(sum(
  adat_139$potencialisan_serulekeny &
    !adat_132$potencialisan_serulekeny
))




# 140. R-LÉPÉS – Mérési adatok forrásainak azonosítása

cat("Vizsgált egyedi háztartások:",
    length(unique(serulekenyek_139$homeid)), "\n\n")

objektumok_140 <- ls(envir = .GlobalEnv)

eredmeny_140 <- lapply(objektumok_140, function(nev) {
  
  x <- get(nev, envir = .GlobalEnv)
  
  if (!is.data.frame(x)) return(NULL)
  
  oszlopok <- names(x)
  
  id <- grep(
    "homeid|household.?id",
    oszlopok, value = TRUE, ignore.case = TRUE
  )
  
  ido <- grep(
    "date|time|timestamp|datetime|^nap$|^hour$",
    oszlopok, value = TRUE, ignore.case = TRUE
  )
  
  if (length(id) == 0 || length(ido) == 0) {
    return(NULL)
  }
  
  data.frame(
    objektum = nev,
    sorok = nrow(x),
    id_oszlop = paste(id, collapse = ", "),
    ido_oszlop = paste(ido, collapse = ", "),
    stringsAsFactors = FALSE
  )
})

adatbazisok_140 <- do.call(
  rbind,
  Filter(Negate(is.null), eredmeny_140)
)

if (is.null(adatbazisok_140)) {
  cat("Nem találtunk megfelelő adatkeretet.\n")
} else {
  adatbazisok_140 <- adatbazisok_140[
    order(-adatbazisok_140$sorok), ,
    drop = FALSE
  ]
  
  rownames(adatbazisok_140) <- NULL
  
  cat("IDŐBELI ADATOKAT TARTALMAZÓ OBJEKTUMOK:\n")
  print(adatbazisok_140, row.names = FALSE)
}




# 141. R-LÉPÉS – Teljes időszakot lefedő mérési források keresése

jeloltek_141 <- adatbazisok_140

# Korábbi időszaki és elemzési részadatok kizárása
kizar_141 <- paste(
  "winter", "spring", "teli", "tavasz",
  "gamm", "daily", "napi", "cluster",
  "survey", "pred", "diagnosztika",
  "ellenorzes", "comparison",
  "osszehasonlitas", "plot",
  sep = "|"
)

jeloltek_141 <- jeloltek_141[
  !grepl(kizar_141, jeloltek_141$objektum,
         ignore.case = TRUE),
  ,
  drop = FALSE
]

cat("LEHETSÉGES TELJES IDŐSZAKI ADATFORRÁSOK:\n")
print(jeloltek_141, row.names = FALSE)

cat("\nAZ ADATFORRÁSOK IDŐBELI KITERJEDÉSE:\n")

for (nev in jeloltek_141$objektum) {
  
  x <- get(nev)
  
  ido_nev <- intersect(
    c("datetime", "time", "date",
      "starttime", "starttime_enhanced"),
    names(x)
  )
  
  if (length(ido_nev) == 0) next
  
  ido <- x[[ido_nev[1]]]
  ido <- ido[!is.na(ido)]
  
  cat("\n", nev, "\n", sep = "")
  cat("Sorok:", nrow(x), "\n")
  cat("Egyedi háztartások:",
      length(unique(x$homeid)), "\n")
  cat("Időváltozó:", ido_nev[1], "\n")
  
  if (length(ido) > 0) {
    cat("Első időpont:",
        as.character(min(ido)), "\n")
    cat("Utolsó időpont:",
        as.character(max(ido)), "\n")
  }
}



# 142. R-LÉPÉS – A 153 háztartás részvételi időszaka

library(dplyr)

# Dátumok helyes átalakítása (nap/hónap/év)
ido_142 <- home_metadata %>%
  mutate(
    kezdet = as.POSIXct(
      starttime_enhanced,
      format = "%d/%m/%Y %H:%M",
      tz = "UTC"
    ),
    kezdet_eredeti = as.POSIXct(
      starttime,
      format = "%d/%m/%Y %H:%M",
      tz = "UTC"
    ),
    veg = as.POSIXct(
      endtime,
      format = "%d/%m/%Y %H:%M",
      tz = "UTC"
    ),
    kezdet = coalesce(kezdet, kezdet_eredeti),
    reszveteli_napok = as.numeric(
      difftime(veg, kezdet, units = "days")
    )
  ) %>%
  filter(homeid %in% serulekenyek_139$homeid)

cat("AZONOSÍTOTT HÁZTARTÁSOK:", nrow(ido_142), "\n")

cat("\nHIÁNYZÓ KEZDETI/VÉGSŐ IDŐPONTOK:\n")
print(c(
  kezdet = sum(is.na(ido_142$kezdet)),
  veg = sum(is.na(ido_142$veg))
))

cat("\nRÉSZVÉTELI IDŐTARTAM (NAP):\n")
print(summary(ido_142$reszveteli_napok))

cat("\nHIBÁS, NEGATÍV IDŐTARTAMOK:\n")
print(sum(ido_142$reszveteli_napok < 0, na.rm = TRUE))

cat("\nTELJES RÉSZVÉTELI IDŐSZAK:\n")
print(range(ido_142$kezdet, na.rm = TRUE))
print(range(ido_142$veg, na.rm = TRUE))

cat("\nELSŐ 15 HÁZTARTÁS:\n")
print(
  head(
    ido_142 %>%
      select(homeid, kezdet, veg, reszveteli_napok) %>%
      arrange(kezdet),
    15
  )
)




# 143. R-LÉPÉS – Teljes időszaki mérési állományok felkutatása

nevek_143 <- ls(envir = .GlobalEnv)

info_143 <- lapply(nevek_143, function(nev) {
  
  x <- get(nev, envir = .GlobalEnv)
  
  if (!is.data.frame(x)) return(NULL)
  
  data.frame(
    objektum = nev,
    sorok = nrow(x),
    oszlopok = ncol(x),
    meret_MB = round(
      as.numeric(object.size(x)) / 1024^2, 1
    ),
    stringsAsFactors = FALSE
  )
})

info_143 <- do.call(
  rbind,
  Filter(Negate(is.null), info_143)
)

# A legnagyobb objektumok: lehetséges eredeti mérési adatok
info_143 <- info_143[
  order(-info_143$sorok), ,
  drop = FALSE
]

cat("A 30 LEGNAGYOBB ADATKERET:\n")
print(head(info_143, 30), row.names = FALSE)

cat("\nMÉRÉSI ADATOKRA UTALÓ OBJEKTUMNEVEK:\n")
print(grep(
  "temperature|humidity|electric|power|gas|sensor|reading|raw|original|path",
  nevek_143,
  value = TRUE,
  ignore.case = TRUE
))

cat("\nERRE UTALÓ FÁJLOK AZ AKTUÁLIS MAPPÁBAN:\n")
print(list.files(
  path = ".",
  pattern = "temp|humid|electric|power|gas|sensor|reading",
  ignore.case = TRUE,
  recursive = FALSE
))

cat("\nAKTUÁLIS MUNKAMAPPA:\n")
print(getwd())






# 144. R-LÉPÉS – Eredeti mérési fájlok és test_electricity

cat("1. NAGY VILLAMOSENERGIA-ADATBÁZIS\n")
print(names(test_electricity))
print(head(test_electricity, 5))
print(sapply(test_electricity, class))

cat("\n2. EREDETI ADATOK ELÉRÉSI ÚTJAI\n")

utak_144 <- c(
  "sensor_path",
  "hourly_path",
  "metadata_path",
  "auxiliary_path"
)

for (nev in utak_144) {
  if (exists(nev)) {
    cat("\n", nev, ":\n", sep = "")
    print(get(nev))
  }
}

cat("\n3. MÉRÉSI FÁJLLELTÁRAK\n")

leltarak_144 <- c(
  "electricity_files",
  "temperature_inventory",
  "humidity_inventory",
  "gas_inventory",
  "sensor_inventory"
)

for (nev in leltarak_144) {
  
  if (!exists(nev)) next
  
  x <- get(nev)
  
  cat("\n", nev, "\n", sep = "")
  cat("Osztály:", paste(class(x), collapse = ", "), "\n")
  cat("Elemek/sorok:", length(x), 
      if (is.data.frame(x)) paste0(" / ", nrow(x), " sor") else "",
      "\n")
  
  if (is.data.frame(x)) {
    print(names(x))
    print(head(x, 3))
  } else {
    print(head(x, 5))
  }
}




# 145. R-LÉPÉS – Eredeti mérési fájlok háztartási lefedettsége

library(dplyr)

cel_145 <- unique(as.character(serulekenyek_139$homeid))

# Villamosenergia-fájlok azonosítói
villany_145 <- data.frame(
  file = electricity_files,
  homeid = sub(
    "^.*[/\\\\](home[0-9]+)_.*$",
    "\\1",
    electricity_files
  )
)

# Háztartási lefedettség mérési típusonként
forrasok_145 <- list(
  homerseklet = temperature_inventory,
  paratartalom = humidity_inventory,
  villamosenergia = villany_145,
  gaz = gas_inventory
)

lefedettseg_145 <- lapply(names(forrasok_145), function(nev) {
  
  x <- forrasok_145[[nev]]
  
  x <- x %>%
    filter(homeid %in% cel_145)
  
  data.frame(
    meres = nev,
    haztartasok = n_distinct(x$homeid),
    fajlok = nrow(x),
    hianyzo_haztartasok =
      length(setdiff(cel_145, unique(x$homeid)))
  )
}) %>%
  bind_rows()

cat("VIZSGÁLT HÁZTARTÁSOK:", length(cel_145), "\n\n")

print(lefedettseg_145, row.names = FALSE)

# Hány különböző mérési típus van háztartásonként?
tipusok_145 <- data.frame(homeid = cel_145)

for (nev in names(forrasok_145)) {
  tipusok_145[[nev]] <-
    cel_145 %in% forrasok_145[[nev]]$homeid
}

tipusok_145$merestipusok_szama <- rowSums(
  tipusok_145[, names(forrasok_145)]
)

cat("\nELÉRHETŐ MÉRÉSTÍPUSOK SZÁMA HÁZTARTÁSONKÉNT:\n")
print(table(tipusok_145$merestipusok_szama))

cat("\nMIND A NÉGY MÉRÉSTÍPUSSAL RENDELKEZŐ HÁZTARTÁSOK:\n")
print(sum(tipusok_145$merestipusok_szama == 4))

cat("\nEGYETLEN MÉRÉSTÍPUSSAL SEM RENDELKEZŐ HÁZTARTÁSOK:\n")
print(sum(tipusok_145$merestipusok_szama == 0))











cat("Téli fogyasztási minta:",
    n_distinct(winter_cluster_features$homeid), "háztartás\n")

cat("Hétköznap–hétvége profil:",
    n_distinct(hourly_profiles_296$homeid), "háztartás\n")

missing_homes_334 <- setdiff(
  winter_cluster_features$homeid,
  hourly_profiles_296$homeid
)

cat("Hiányzó háztartások száma:",
    length(missing_homes_334), "\n")

print(missing_homes_334)








# 335. lépés – A rendelkezésre álló órás fogyasztási adatállományok keresése
# Cél: azonosítani a hétköznap–hétvége profilok előállításához
# felhasználható eredeti vagy feldolgozott adatokat.

# Megkeressük az electricity, hourly és winter nevű objektumokat.
adat_objektumok_335 <- ls(
  pattern = "electricity|hourly|winter",
  ignore.case = TRUE
)

# Kiírjuk az objektumok nevét és osztályát.
data.frame(
  objektum = adat_objektumok_335,
  osztaly = sapply(
    adat_objektumok_335,
    function(x) paste(class(get(x)), collapse = ", ")
  ),
  row.names = NULL
)



# 335. lépés – A rendelkezésre álló órás fogyasztási adatállományok keresése
# Cél: azonosítani azokat az objektumokat, amelyekből
# ellenőrizhető a 20 hiányzó háztartás mérési lefedettsége.

# 1. Az electricity, hourly és winter nevű objektumok megkeresése
# A grepl() ignore.case argumentuma lehetővé teszi,
# hogy a kis- és nagybetűket ne különböztessük meg.

adat_objektumok_335 <- ls()[
  grepl("electricity|hourly|winter", ls(), ignore.case = TRUE)
]

# 2. Az objektumok nevének és osztályának megjelenítése

data.frame(
  objektum = adat_objektumok_335,
  osztaly = sapply(
    adat_objektumok_335,
    function(x) paste(class(get(x)), collapse = ", ")
  ),
  row.names = NULL
)



# 336. lépés – A téli mintaválasztás és mérési lefedettség ellenőrzése
# Cél: megismerni a korábban létrehozott lefedettségi táblák
# szerkezetét anélkül, hogy módosítanánk az adatokat.

# Kiválasztjuk a vizsgálandó objektumokat.
objektumok_336 <- c(
  "winter_sample_75",
  "winter_monthly_coverage",
  "winter_weekday_weekend",
  "electricity_home_hour_coverage",
  "hourly_profiles_296"
)

# Kiírjuk a sorok számát és az oszlopneveket.
for (nev in objektumok_336) {
  cat("\n---", nev, "---\n")
  cat("Sorok száma:", nrow(get(nev)), "\n")
  cat("Oszlopok:", paste(names(get(nev)), collapse = ", "), "\n")
}



# 337. lépés – A 134 megtartott és 20 kimaradó háztartás összehasonlítása
# Cél: megvizsgálni, hogy a kieső háztartásoknak rosszabb-e
# a teljes téli vagy a havi mérési lefedettsége.

library(dplyr)

# 1. A háztartások két csoportba sorolása
# 2. Téli lefedettség összehasonlítása
winter_sample_75 %>%
  mutate(
    csoport = if_else(
      homeid %in% missing_homes_334,
      "Kimaradt (20)",
      "Megmaradt (134)"
    )
  ) %>%
  group_by(csoport) %>%
  summarise(
    n = n(),
    min_lefedettseg = min(winter_coverage_ratio, na.rm = TRUE),
    median_lefedettseg = median(winter_coverage_ratio, na.rm = TRUE),
    max_lefedettseg = max(winter_coverage_ratio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# 3. A 20 kimaradó háztartás havi lefedettsége
winter_monthly_coverage %>%
  filter(homeid %in% missing_homes_334) %>%
  group_by(month) %>%
  summarise(
    n = n(),
    min_lefedettseg = min(monthly_coverage, na.rm = TRUE),
    median_lefedettseg = median(monthly_coverage, na.rm = TRUE),
    max_lefedettseg = max(monthly_coverage, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()



# 338. lépés – Survey- és háztartási adatállományok keresése
# Cél: megtalálni a társadalmi-gazdasági és lakhatási
# kérdőíves változókat tartalmazó objektumokat.

# 1. A lehetséges survey-adatállományok neveinek keresése
objektumok_338 <- ls()

survey_objektumok_338 <- objektumok_338[
  grepl(
    "survey|question|household|metadata|socio|depriv|poverty|vulnerab",
    objektumok_338,
    ignore.case = TRUE
  )
]

# 2. Az objektumok osztályának és méretének megjelenítése
data.frame(
  objektum = survey_objektumok_338,
  osztaly = sapply(
    survey_objektumok_338,
    function(x) paste(class(get(x)), collapse = ", ")
  ),
  sorok = sapply(
    survey_objektumok_338,
    function(x) {
      n <- nrow(get(x))
      if (is.null(n)) NA_integer_ else n
    }
  ),
  row.names = NULL
)



# 339. lépés – A survey-adatok szerkezetének és azonosítóinak ellenőrzése
# Cél: megtalálni a társadalmi-gazdasági és lakhatási változókat,
# valamint ellenőrizni a 154 téli háztartással való összekapcsolhatóságot.
# Ez a lépés nem módosítja az adatállományokat.

# 1. A legfontosabb survey-adatállományok kiválasztása
objektumok_339 <- c(
  "home_metadata",
  "survey_127",
  "survey_129",
  "survey_household",
  "cluster_2_survey"
)

# 2. Oszlopnevek és azonosítók ellenőrzése
for (nev in objektumok_339) {
  
  adat <- get(nev)
  
  cat("\n---", nev, "---\n")
  cat("Sorok száma:", nrow(adat), "\n")
  cat("Oszlopok száma:", ncol(adat), "\n")
  cat("Oszlopnevek:\n")
  print(names(adat))
  
  # Ha van homeid, ellenőrizzük a téli mintával való átfedést.
  if ("homeid" %in% names(adat)) {
    cat("Egyedi háztartások:",
        length(unique(adat$homeid)), "\n")
    
    cat("Téli mintával közös háztartások:",
        length(intersect(
          winter_sample_75$homeid,
          adat$homeid
        )), "\n")
  }
}
