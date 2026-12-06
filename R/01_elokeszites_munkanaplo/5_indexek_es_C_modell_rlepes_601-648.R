# Az eredeti munkanapló (harmadik ideal3.R) 5. része, 41176–50290. sor.
# A részek egymásra épülnek: sorrendben, ugyanabban az R-munkamenetben
# futtatandók. Előtte: source("R/00_beallitasok.R").

# 601. R-lépés
# Háztartási átlag, medián, szórás
# és legkedvezőtlenebb válasz

library(dplyr)

stopifnot(
  exists("adat_599"),
  exists("valtozok_599")
)

# 1. Az egyes állítások iránya
# reverse: az alacsonyabb válasz jelent nagyobb kockázatot
# direct:  a magasabb válasz jelent nagyobb kockázatot

irany_601 <- c(
  affordable_energy_4b_end = "reverse",
  finances_energy_1d_end = "reverse",
  comfortable_temp_1e_end = "reverse",
  extra_clothes_need_2g_end = "direct",
  extra_clothes_choice_2g_end = "direct",
  damp_probs_1d_end = "direct"
)

# A saját döntésből viselt többletruha
# csak leíró mutató, nem automatikus depriváció.

# 2. Skálaátalakító
kockazat_601 <- function(x, irany) {
  if (irany == "reverse") {
    (7 - x) / 6
  } else {
    (x - 1) / 6
  }
}

# 3. Személyes válaszok háztartási összesítése

osszesites_601 <- bind_rows(
  lapply(names(irany_601), function(v) {
    
    pont <- kockazat_601(
      adat_599[[v]],
      irany_601[[v]]
    )
    
    data.frame(
      homeid = adat_599$homeid,
      pont = pont
    ) |>
      group_by(homeid) |>
      summarise(
        n_valasz = sum(!is.na(pont)),
        
        atlag = if (all(is.na(pont))) {
          NA_real_
        } else {
          mean(pont, na.rm = TRUE)
        },
        
        median = if (all(is.na(pont))) {
          NA_real_
        } else {
          median(pont, na.rm = TRUE)
        },
        
        szoras = if (sum(!is.na(pont)) >= 2) {
          sd(pont, na.rm = TRUE)
        } else {
          NA_real_
        },
        
        legsulyosabb = if (all(is.na(pont))) {
          NA_real_
        } else {
          max(pont, na.rm = TRUE)
        },
        
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        .before = 1
      )
  })
)

# 4. Hány háztartásban állnak rendelkezésre
# az egyes összesítő mutatók?

cat("\n--- LEFEDETTSÉG ---\n")

print(
  as.data.frame(
    osszesites_601 |>
      group_by(valtozo) |>
      summarise(
        n_atlag = sum(!is.na(atlag)),
        n_median = sum(!is.na(median)),
        n_szoras = sum(!is.na(szoras)),
        n_tobb_valasz = sum(n_valasz >= 2),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 5. Mennyire tér el a medián az átlagtól?

cat("\n--- ÁTLAG ÉS MEDIÁN ELTÉRÉSE ---\n")

print(
  as.data.frame(
    osszesites_601 |>
      filter(n_valasz >= 2) |>
      group_by(valtozo) |>
      summarise(
        max_atlag_median_elteres =
          max(abs(atlag - median)),
        max_szoras = max(szoras),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 6. A négy érintett háztartás
# valamennyi mutatója

cat("\n--- TÖBBVÁLASZOS HÁZTARTÁSOK ---\n")

print(
  as.data.frame(
    osszesites_601 |>
      filter(n_valasz >= 2) |>
      arrange(homeid, valtozo) |>
      mutate(
        across(
          c(atlag, median, szoras, legsulyosabb),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 7. Az átlag és a legsúlyosabb válasz
# közötti különbség

cat("\n--- A LEGSÚLYOSABB VÁLASZ TÖBBLETE ---\n")

print(
  as.data.frame(
    osszesites_601 |>
      filter(n_valasz >= 2) |>
      mutate(
        kulonbseg = legsulyosabb - atlag
      ) |>
      group_by(valtozo) |>
      summarise(
        atlagos_kulonbseg =
          round(mean(kulonbseg), 3),
        legnagyobb_kulonbseg =
          round(max(kulonbseg), 3),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 8. Eredmények mentése

saveRDS(
  osszesites_601,
  "IDEAL_haztartasi_serulekenyseg_601.rds"
)





# 602. R-lépés – Irányhelyes hátrányjelzők
# és a jelzések Pareto-diagramja

library(dplyr)
library(ggplot2)

stopifnot(
  exists("adat_599"),
  exists("anyagi_adat_593"),
  exists("azonosit_594")
)

# 1. Kérdések és helyes irányuk
# reverse: 1–3 jelzi a nehézséget
# direct:  5–7 jelzi a nehézséget

szabalyok_602 <- data.frame(
  valtozo = c(
    "affordable_energy_4b_end",
    "comfortable_temp_1e_end",
    "extra_clothes_need_2g_end",
    "damp_probs_1d_end"
  ),
  nev = c(
    "Energia megfizethetősége",
    "Hőkomfort nehézsége",
    "Kényszerű többletruha",
    "Lakás nedvesedése"
  ),
  irany = c(
    "reverse", "reverse",
    "direct", "direct"
  )
)

# 2. Háztartásonkénti jelzők
# 1: legalább egy kedvezőtlen válasz
# 0: legalább egy kedvező válasz,
#    semleges vagy kedvezőtlen nélkül
# NA: csak semleges vagy hiányzó válasz

jelzo_602 <- function(v, irany) {
  
  x <- adat_599[[v]]
  
  rossz <- if (irany == "reverse") {
    !is.na(x) & x <= 3
  } else {
    !is.na(x) & x >= 5
  }
  
  jo <- if (irany == "reverse") {
    !is.na(x) & x >= 5
  } else {
    !is.na(x) & x <= 3
  }
  
  data.frame(
    homeid = adat_599$homeid,
    rossz = rossz,
    jo = jo,
    semleges = !is.na(x) & x == 4,
    ervenyes = !is.na(x)
  ) |>
    group_by(homeid) |>
    summarise(
      n_valasz = sum(ervenyes),
      n_rossz = sum(rossz),
      n_jo = sum(jo),
      n_semleges = sum(semleges),
      
      jelzo = case_when(
        n_rossz > 0 ~ 1L,
        n_semleges > 0 ~ NA_integer_,
        n_jo > 0 ~ 0L,
        TRUE ~ NA_integer_
      ),
      
      eltero_irany =
        n_rossz > 0 & n_jo > 0,
      
      .groups = "drop"
    )
}

# 3. Háztartási adatállomány
jelzok_602 <- data.frame(
  homeid = unique(adat_599$homeid)
)

for (i in seq_len(nrow(szabalyok_602))) {
  
  v <- szabalyok_602$valtozo[i]
  
  temp <- jelzo_602(
    v,
    szabalyok_602$irany[i]
  )
  
  names(temp)[
    names(temp) == "jelzo"
  ] <- v
  
  jelzok_602 <- left_join(
    jelzok_602,
    temp[, c("homeid", v)],
    by = "homeid"
  )
}

# 4. Jelzések gyakorisága
pareto_602 <- bind_rows(
  lapply(seq_len(nrow(szabalyok_602)), function(i) {
    
    v <- szabalyok_602$valtozo[i]
    x <- jelzok_602[[v]]
    
    data.frame(
      valtozo = v,
      nev = szabalyok_602$nev[i],
      n_igen = sum(x == 1, na.rm = TRUE),
      n_nem = sum(x == 0, na.rm = TRUE),
      n_ismeretlen = sum(is.na(x))
    )
  })
) |>
  mutate(
    n_besorolhato = n_igen + n_nem,
    
    arany_pct = round(
      100 * n_igen /
        pmax(n_besorolhato, 1),
      1
    )
  ) |>
  arrange(desc(n_igen))

cat("\n--- HÁTRÁNYJELZÉSEK ÉS LEFEDETTSÉG ---\n")

print(
  as.data.frame(pareto_602),
  row.names = FALSE
)

# 5. Pareto-diagram
# A kumulált százalék a pozitív
# JELZÉSEKRE, nem egyedi háztartásokra
# vonatkozik, mert a hátrányok átfedhetnek.

pareto_602 <- pareto_602 |>
  mutate(
    kumulalt_pct =
      100 * cumsum(n_igen) / sum(n_igen),
    
    nev = factor(
      nev,
      levels = nev
    )
  )

p_602 <- ggplot(
  pareto_602,
  aes(x = nev)
) +
  geom_col(
    aes(y = n_igen),
    fill = "#458A96",
    width = 0.65
  ) +
  geom_line(
    aes(
      y = kumulalt_pct *
        max(n_igen) / 100,
      group = 1
    ),
    color = "#D17C48",
    linewidth = 1
  ) +
  geom_point(
    aes(
      y = kumulalt_pct *
        max(n_igen) / 100
    ),
    color = "#D17C48",
    size = 2.5
  ) +
  scale_y_continuous(
    name = "Pozitív hátrányjelzések (db)",
    sec.axis = sec_axis(
      ~ . / max(pareto_602$n_igen) * 100,
      name = "Kumulált jelzések (%)"
    )
  ) +
  labs(
    title = "Energiasérülékenységi jelzések",
    subtitle = "Előzetes, irányhelyes besorolás",
    x = NULL,
    caption = paste(
      "A hátrányok átfedhetnek;",
      "a kumulált arány nem a háztartások aránya."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    )
  )

print(p_602)

# 6. Hány hátrány ismert háztartásonként?
# A hiányzót NEM tekintjük nullának.

jelzo_matrix_602 <- as.matrix(
  jelzok_602[, szabalyok_602$valtozo]
)

jelzok_602$n_ismert <- rowSums(
  !is.na(jelzo_matrix_602)
)

jelzok_602$n_igazolt_hatrany <- rowSums(
  jelzo_matrix_602 == 1,
  na.rm = TRUE
)

cat("\n--- HALMOZÓDÁS ÉS ADATLEFEDETTSÉG ---\n")

print(
  as.data.frame(
    jelzok_602 |>
      count(
        n_ismert,
        n_igazolt_hatrany,
        name = "haztartas"
      ) |>
      arrange(
        n_ismert,
        n_igazolt_hatrany
      )
  ),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    szabalyok = szabalyok_602,
    gyakorisagok = pareto_602,
    haztartasok = jelzok_602
  ),
  "IDEAL_hatranyjelzok_602.rds"
)

ggsave(
  "IDEAL_pareto_602.png",
  plot = p_602,
  width = 9,
  height = 5,
  dpi = 300
)




# 603. R-lépés
# Anyagi és energiasérülékenység külön vizsgálata

library(dplyr)

stopifnot(
  exists("adat_597"),
  exists("jelzok_602")
)

# 1. A két külön dimenzió

anyagi_603 <- adat_597 |>
  select(
    homeid,
    jel_jovedelem,
    jel_penzugy
  )

energia_603 <- jelzok_602 |>
  select(
    homeid,
    affordable_energy_4b_end,
    comfortable_temp_1e_end,
    extra_clothes_need_2g_end
  )

# 2. Közös háztartási állomány

adat_603 <- anyagi_603 |>
  left_join(
    energia_603,
    by = "homeid"
  )

stopifnot(
  nrow(adat_603) == 145,
  !anyDuplicated(adat_603$homeid)
)

# 3. Indikátormátrixok
# 1 = jelzett hátrány
# 0 = nem jelzett hátrány
# NA = nem besorolható

a_603 <- as.matrix(
  adat_603[, c(
    "jel_jovedelem",
    "jel_penzugy"
  )]
)

e_603 <- as.matrix(
  adat_603[, c(
    "affordable_energy_4b_end",
    "comfortable_temp_1e_end",
    "extra_clothes_need_2g_end"
  )]
)

# 4. Hátrányok és ismert adatok száma
# A hiányzó adat nem számít 0-nak.

adat_603 <- adat_603 |>
  mutate(
    anyagi_ismert = rowSums(!is.na(a_603)),
    anyagi_hatrany = rowSums(a_603 == 1, na.rm = TRUE),
    
    energia_ismert = rowSums(!is.na(e_603)),
    energia_hatrany = rowSums(e_603 == 1, na.rm = TRUE),
    
    # Legfeljebb ennyi hátrány lehetne,
    # ha a hiányzó válaszok is kedvezőtlenek
    anyagi_max = anyagi_hatrany +
      (2 - anyagi_ismert),
    
    energia_max = energia_hatrany +
      (3 - energia_ismert)
  )

# 5. Biztosan megállapítható érintettség

adat_603 <- adat_603 |>
  mutate(
    anyagi_statusz = case_when(
      anyagi_hatrany > 0 ~ "Van jelzett hátrány",
      anyagi_ismert == 2 ~ "Nincs jelzett hátrány",
      TRUE ~ "Nem dönthető el"
    ),
    
    energia_statusz = case_when(
      energia_hatrany > 0 ~ "Van jelzett hátrány",
      energia_ismert == 3 ~ "Nincs jelzett hátrány",
      TRUE ~ "Nem dönthető el"
    )
  )

# 6. Az egyes dimenziók lefedettsége

cat("\n--- ADATLEFEDETTSÉG ---\n")

print(
  as.data.frame(
    adat_603 |>
      count(
        anyagi_ismert,
        energia_ismert,
        name = "haztartas"
      ) |>
      arrange(anyagi_ismert, energia_ismert)
  ),
  row.names = FALSE
)

# 7. Anyagi hátrányok száma,
# kizárólag teljes anyagi adatokkal

cat("\n--- ANYAGI HÁTRÁNYOK HALMOZÓDÁSA ---\n")

print(
  as.data.frame(
    adat_603 |>
      filter(anyagi_ismert == 2) |>
      count(anyagi_hatrany, name = "haztartas")
  ),
  row.names = FALSE
)

# 8. Energiahátrányok száma,
# kizárólag teljes energiaadatokkal

cat("\n--- ENERGIAHÁTRÁNYOK HALMOZÓDÁSA ---\n")

print(
  as.data.frame(
    adat_603 |>
      filter(energia_ismert == 3) |>
      count(energia_hatrany, name = "haztartas")
  ),
  row.names = FALSE
)

# 9. Anyagi és energiasérülékenység átfedése

cat("\n--- A KÉT DIMENZIÓ ÁTFEDÉSE ---\n")

print(
  as.data.frame(
    adat_603 |>
      count(
        anyagi_statusz,
        energia_statusz,
        name = "haztartas"
      ) |>
      arrange(anyagi_statusz, energia_statusz)
  ),
  row.names = FALSE
)

# 10. Mentés

saveRDS(
  adat_603,
  "IDEAL_ket_serulekenysegi_dimenzio_603.rds"
)






# 604. R-lépés
# Indikátorok együttjárása és önálló információtartalma

library(dplyr)

stopifnot(
  exists("adat_603"),
  exists("adat_599"),
  exists("anyagi_adat_593")
)

# 1. Az anyagi hátrányok kombinációi

cat("\n--- ANYAGI INDIKÁTOROK ÁTFEDÉSE ---\n")

print(
  as.data.frame(
    adat_603 |>
      count(
        jel_jovedelem,
        jel_penzugy,
        name = "haztartas"
      ) |>
      arrange(
        jel_jovedelem,
        jel_penzugy
      )
  ),
  row.names = FALSE
)

# 2. A három energiaindikátor kombinációi
# A hiányzó válaszokat is külön látjuk.

cat("\n--- ENERGIAINDIKÁTOROK ÁTFEDÉSE ---\n")

energia_kombinaciok_604 <- adat_603 |>
  count(
    affordable_energy_4b_end,
    comfortable_temp_1e_end,
    extra_clothes_need_2g_end,
    name = "haztartas"
  ) |>
  arrange(desc(haztartas))

print(
  as.data.frame(energia_kombinaciok_604),
  row.names = FALSE,
  na = "NA"
)

# 3. Milyen gyakori, hogy valaki egyszerre
# saját döntésből ÉS kényszerből visel
# több ruhát?

# A személyszintű válaszokat vizsgáljuk,
# hogy ne veszítsük el az eltérő
# háztartástagi tapasztalatokat.

ruha_604 <- adat_599 |>
  filter(
    !is.na(extra_clothes_need_2g_end),
    !is.na(extra_clothes_choice_2g_end)
  ) |>
  mutate(
    kenyszer = case_when(
      extra_clothes_need_2g_end >= 5 ~ "Igen",
      extra_clothes_need_2g_end <= 3 ~ "Nem",
      TRUE ~ "Semleges"
    ),
    
    sajat_dontes = case_when(
      extra_clothes_choice_2g_end >= 5 ~ "Igen",
      extra_clothes_choice_2g_end <= 3 ~ "Nem",
      TRUE ~ "Semleges"
    )
  )

cat("\n--- KÉNYSZER ÉS SAJÁT DÖNTÉS ÁTFEDÉSE ---\n")

print(
  as.data.frame(
    ruha_604 |>
      count(
        kenyszer,
        sajat_dontes,
        name = "szemely"
      )
  ),
  row.names = FALSE
)

cat("\n--- RUHÁZATI VÁLASZOK LEFEDETTSÉGE ---\n")

print(
  data.frame(
    szemelyek = nrow(ruha_604),
    haztartasok = n_distinct(ruha_604$homeid)
  ),
  row.names = FALSE
)

# 4. Jövedelmi sáv és szubjektív
# pénzügyi boldogulás

cat("\n--- JÖVEDELMI SÁVOK ÉS PÉNZÜGYI HELYZET ---\n")

print(
  as.data.frame(
    anyagi_adat_593 |>
      count(
        income_band,
        penzugyek,
        name = "haztartas"
      ) |>
      arrange(
        income_band,
        penzugyek
      )
  ),
  row.names = FALSE,
  na = "NA"
)

# 5. Korábban képzett anyagi mutatók
# ellenőrzése: ne pontozzuk kétszer
# ugyanazt a jövedelmi információt.

cat("\n--- ANYAGI ADATOK ELÉRHETŐ VÁLTOZÓI ---\n")

print(
  grep(
    "income|joved|penzug|kockazat|skala",
    names(anyagi_adat_593),
    ignore.case = TRUE,
    value = TRUE
  )
)

# 6. Közös, teljes adattal rendelkező
# alminta mérete és hátrányszámai

cat("\n--- KÉT DIMENZIÓ EGYÜTT: TELJES ADATOK ---\n")

teljes_604 <- adat_603 |>
  filter(
    anyagi_ismert == 2,
    energia_ismert == 3
  )

print(
  as.data.frame(
    teljes_604 |>
      count(
        anyagi_hatrany,
        energia_hatrany,
        name = "haztartas"
      ) |>
      arrange(
        anyagi_hatrany,
        energia_hatrany
      )
  ),
  row.names = FALSE
)

cat(
  "\nTeljes adattal rendelkező háztartások:",
  nrow(teljes_604),
  "\n"
)

# 7. Mentés

saveRDS(
  list(
    energia_kombinaciok = energia_kombinaciok_604,
    ruhazati_valaszok = ruha_604,
    teljes_alminta = teljes_604
  ),
  "IDEAL_index_elokeszites_604.rds"
)





# 605. R-lépés
# Teljes IDEAL-minta és klaszterezett alminta:
# adatlefedettség ellenőrzése

library(dplyr)

stopifnot(
  exists("survey_responses"),
  exists("home_data"),
  exists("klaszterek_582"),
  exists("azonosit_594"),
  exists("ervenyes_594")
)

# 1. A teljes kérdőíves minta háztartásai

teljes_id_605 <- unique(
  azonosit_594(survey_responses$homeid)
)

klaszter_id_605 <- unique(
  azonosit_594(klaszterek_582$homeid)
)

cat("\n--- MINTANAGYSÁGOK ---\n")

print(
  data.frame(
    kerdoives_haztartasok = length(teljes_id_605),
    home_data_haztartasok = length(unique(
      azonosit_594(home_data$homeid)
    )),
    klaszterezett_haztartasok = length(klaszter_id_605),
    klaszteren_kivuliek = length(
      setdiff(teljes_id_605, klaszter_id_605)
    ),
    klaszter_survey_nelkul = length(
      setdiff(klaszter_id_605, teljes_id_605)
    )
  ),
  row.names = FALSE
)

# 2. Fontos kérdőíves változók

valtozok_605 <- c(
  "finances_managing_1d_initial",
  "income_change_initial",
  "affordable_energy_4b_end",
  "finances_energy_1d_end",
  "comfortable_temp_1e_end",
  "extra_clothes_need_2g_end",
  "extra_clothes_choice_2g_end",
  "damp_probs_1d_end"
)

stopifnot(all(
  valtozok_605 %in% names(survey_responses)
))

# 3. Kérdőíves válaszok háztartási
# elérhetősége, személyes válaszok
# összevonása nélkül

survey_605 <- survey_responses |>
  mutate(
    homeid = azonosit_594(homeid)
  ) |>
  group_by(homeid) |>
  summarise(
    szemelyek = n_distinct(
      personid,
      na.rm = TRUE
    ),
    
    across(
      all_of(valtozok_605),
      ~ any(ervenyes_594(.x)),
      .names = "van_{.col}"
    ),
    
    .groups = "drop"
  )

# 4. Home_data egyedi háztartási adatai

home_605 <- home_data |>
  mutate(
    homeid = azonosit_594(homeid)
  )

stopifnot(
  !anyDuplicated(home_605$homeid)
)

# 5. Teljes kérdőíves adatállomány

adat_605 <- data.frame(
  homeid = teljes_id_605
) |>
  left_join(
    home_605,
    by = "homeid"
  ) |>
  left_join(
    survey_605,
    by = "homeid"
  ) |>
  mutate(
    minta = if_else(
      homeid %in% klaszter_id_605,
      "Klaszterezett 145",
      "Klaszteren kívüli"
    ),
    
    van_jovedelmi_sav =
      ervenyes_594(income_band),
    
    van_ekvivalens_jovedelem =
      ervenyes_594(equivalised_income)
  )

stopifnot(
  nrow(adat_605) == length(teljes_id_605),
  !anyDuplicated(adat_605$homeid)
)

# 6. Lefedettségi összefoglaló

lefedettseg_605 <- function(adat) {
  
  adat |>
    summarise(
      n = n(),
      
      jovedelmi_sav =
        sum(van_jovedelmi_sav),
      
      ekvivalens_jovedelem =
        sum(van_ekvivalens_jovedelem),
      
      penzugyi_helyzet =
        sum(van_finances_managing_1d_initial),
      
      jovedelem_valtozas =
        sum(van_income_change_initial),
      
      energia_megfizethetoseg =
        sum(van_affordable_energy_4b_end),
      
      energiaszamla_elegedettseg =
        sum(van_finances_energy_1d_end),
      
      hokomfort =
        sum(van_comfortable_temp_1e_end),
      
      kenyszeru_tobbletruha =
        sum(van_extra_clothes_need_2g_end),
      
      valasztott_tobbletruha =
        sum(van_extra_clothes_choice_2g_end),
      
      nedvesedes =
        sum(van_damp_probs_1d_end)
    )
}

cat("\n--- TELJES MINTA ---\n")

print(
  as.data.frame(
    lefedettseg_605(adat_605)
  ),
  row.names = FALSE
)

cat("\n--- KLASZTEREZETT ÉS NEM KLASZTEREZETT MINTA ---\n")

lefedettseg_csoport_605 <- adat_605 |>
  group_by(minta) |>
  group_modify(
    ~ lefedettseg_605(.x)
  ) |>
  ungroup()

print(
  as.data.frame(lefedettseg_csoport_605),
  row.names = FALSE
)

# 7. Válaszadási arányok mintánként

aranyok_605 <- lefedettseg_csoport_605 |>
  mutate(
    across(
      -c(minta, n),
      ~ round(100 * .x / n, 1)
    )
  )

cat("\n--- LEFEDETTSÉGI ARÁNYOK (%) ---\n")

print(
  as.data.frame(aranyok_605),
  row.names = FALSE
)

# 8. A klaszterváltozó azonosítása
# A következő lépésben ennek alapján
# külön-külön megvizsgáljuk a klaszterek
# válaszadási arányait.

cat("\n--- KLASZTERÁLLOMÁNY OSZLOPAI ---\n")

print(names(klaszterek_582))

cat("\n--- LEHETSÉGES KLASZTERAZONOSÍTÓK ---\n")

klaszter_valtozok_605 <- grep(
  "klaszt|cluster|csoport|pam",
  names(klaszterek_582),
  ignore.case = TRUE,
  value = TRUE
)

print(klaszter_valtozok_605)

# 9. Mentés

saveRDS(
  list(
    teljes = adat_605,
    lefedettseg = lefedettseg_csoport_605,
    aranyok = aranyok_605,
    klaszter_valtozok = klaszter_valtozok_605
  ),
  "IDEAL_teljes_minta_lefedettseg_605.rds"
)






# 606. R-lépés
# Klaszterenkénti lefedettség és hátrányjelzések

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("adat_605"),
  exists("adat_603"),
  all(c("A4", "C3") %in% names(klaszterek_582))
)

# 1. Klaszterek és adatlefedettség összekapcsolása

alap_606 <- klaszterek_582 |>
  mutate(homeid = azonosit_594(homeid)) |>
  select(homeid, A4, C3) |>
  left_join(
    adat_605 |>
      select(
        homeid,
        van_ekvivalens_jovedelem,
        van_finances_managing_1d_initial,
        van_affordable_energy_4b_end,
        van_comfortable_temp_1e_end,
        van_extra_clothes_need_2g_end
      ),
    by = "homeid"
  ) |>
  left_join(
    adat_603 |>
      select(
        homeid,
        anyagi_ismert,
        anyagi_hatrany,
        energia_ismert,
        energia_hatrany,
        affordable_energy_4b_end,
        comfortable_temp_1e_end,
        extra_clothes_need_2g_end
      ),
    by = "homeid"
  )

stopifnot(
  nrow(alap_606) == 145,
  !anyDuplicated(alap_606$homeid)
)

# 2. Klaszterenkénti összefoglaló függvény

profil_606 <- function(klaszter_oszlop) {
  
  alap_606 |>
    mutate(
      megoldas = klaszter_oszlop,
      klaszter = as.character(
        .data[[klaszter_oszlop]]
      )
    ) |>
    group_by(megoldas, klaszter) |>
    summarise(
      n_klaszter = n(),
      
      # Kérdésenkénti válaszadási lefedettség
      n_jovedelem = sum(
        van_ekvivalens_jovedelem, na.rm = TRUE
      ),
      n_penzugy = sum(
        van_finances_managing_1d_initial,
        na.rm = TRUE
      ),
      n_megfizethetoseg = sum(
        van_affordable_energy_4b_end,
        na.rm = TRUE
      ),
      n_hokomfort = sum(
        van_comfortable_temp_1e_end,
        na.rm = TRUE
      ),
      n_tobbletruha = sum(
        van_extra_clothes_need_2g_end,
        na.rm = TRUE
      ),
      
      # Az összes előzetes indikátoron
      # besorolható háztartások
      n_anyagi_teljes = sum(
        anyagi_ismert == 2, na.rm = TRUE
      ),
      n_energia_teljes = sum(
        energia_ismert == 3, na.rm = TRUE
      ),
      n_mindketto_teljes = sum(
        anyagi_ismert == 2 &
          energia_ismert == 3,
        na.rm = TRUE
      ),
      
      # A súlyosabb halmozódás előzetes
      # mutatói, csak teljes adatokon
      n_anyagi_ketto = sum(
        anyagi_ismert == 2 &
          anyagi_hatrany == 2,
        na.rm = TRUE
      ),
      n_energia_legalabb_ketto = sum(
        energia_ismert == 3 &
          energia_hatrany >= 2,
        na.rm = TRUE
      ),
      
      # Megfizethetőségi hátrány:
      # csak a besorolható válaszok
      n_megfiz_besorolhato = sum(
        !is.na(affordable_energy_4b_end)
      ),
      n_megfiz_hatrany = sum(
        affordable_energy_4b_end == 1,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    ) |>
    mutate(
      pct_penzugy_lefedettseg = round(
        100 * n_penzugy / n_klaszter, 1
      ),
      pct_energia_lefedettseg = round(
        100 * n_energia_teljes / n_klaszter, 1
      ),
      pct_mindketto_lefedettseg = round(
        100 * n_mindketto_teljes / n_klaszter, 1
      ),
      pct_anyagi_ketto = if_else(
        n_anyagi_teljes > 0,
        100 * n_anyagi_ketto /
          pmax(n_anyagi_teljes, 1),
        NA_real_
      ),
      pct_energia_legalabb_ketto = if_else(
        n_energia_teljes > 0,
        100 * n_energia_legalabb_ketto /
          pmax(n_energia_teljes, 1),
        NA_real_
      ),
      pct_megfiz_hatrany = if_else(
        n_megfiz_besorolhato > 0,
        100 * n_megfiz_hatrany /
          pmax(n_megfiz_besorolhato, 1),
        NA_real_
      )
    ) |>
    mutate(
      across(
        starts_with("pct_"),
        ~ round(.x, 1)
      )
    )
}

# 3. Mindkét klasztermegoldás

profilok_606 <- bind_rows(
  profil_606("A4"),
  profil_606("C3")
) |>
  arrange(megoldas, klaszter)

# 4. Klaszterenkénti mintanagyságok

cat("\n--- KLASZTERENKÉNTI LEFEDETTSÉG ---\n")

print(
  as.data.frame(
    profilok_606 |>
      select(
        megoldas,
        klaszter,
        n_klaszter,
        n_jovedelem,
        n_penzugy,
        n_megfizethetoseg,
        n_hokomfort,
        n_tobbletruha,
        n_anyagi_teljes,
        n_energia_teljes,
        n_mindketto_teljes
      )
  ),
  row.names = FALSE
)

# 5. A válaszadási arányok és
# előzetes sérülékenységi gyakoriságok

cat("\n--- KLASZTERENKÉNTI ARÁNYOK (%) ---\n")

print(
  as.data.frame(
    profilok_606 |>
      select(
        megoldas,
        klaszter,
        n_klaszter,
        pct_penzugy_lefedettseg,
        pct_energia_lefedettseg,
        pct_mindketto_lefedettseg,
        pct_anyagi_ketto,
        pct_energia_legalabb_ketto,
        pct_megfiz_hatrany
      )
  ),
  row.names = FALSE
)

# 6. Ellenőrzés: minden háztartás
# pontosan egy klaszterhez tartozik-e
# az adott megoldásban?

cat("\n--- KLASZTERMEGOLDÁSOK ELLENŐRZÉSE ---\n")

print(
  as.data.frame(
    profilok_606 |>
      group_by(megoldas) |>
      summarise(
        klaszterek_szama = n(),
        besorolt_haztartasok = sum(n_klaszter),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    adat = alap_606,
    profilok = profilok_606
  ),
  "IDEAL_klaszterenkenti_lefedettseg_606.rds"
)

write.csv(
  profilok_606,
  "IDEAL_klaszterenkenti_lefedettseg_606.csv",
  row.names = FALSE
)




































# 607. R-lépés
# A két index összetevői a teljes 255-ös mintán

library(dplyr)

stopifnot(
  exists("home_data"),
  exists("survey_responses"),
  exists("azonosit_594"),
  exists("ervenyes_594")
)

# 1. Teljes háztartási alapállomány

alap_607 <- home_data |>
  mutate(homeid = azonosit_594(homeid)) |>
  select(
    homeid, income_band, equivalised_income,
    residents, hometype
  )

stopifnot(
  nrow(alap_607) == 255,
  !anyDuplicated(alap_607$homeid)
)

survey_607 <- survey_responses |>
  mutate(homeid = azonosit_594(homeid))

# 2. A jövedelmi besorolás pontos ellenőrzése
# Még nem rendelünk hozzá önkényes pontszámot.

cat("\n--- EKVIVALENS JÖVEDELEM KATEGÓRIÁI ---\n")
print(table(
  alap_607$equivalised_income,
  useNA = "always"
))

cat("\n--- JÖVEDELMI SÁVOK ---\n")
print(table(
  alap_607$income_band,
  useNA = "always"
))

# 3. Általános pénzügyi nehézség
# 0 = nem jelez nehézséget
# 1 = éppen kijön a pénzéből
# 2 = meglehetősen nehéz
# 3 = nagyon nehéz

penz_607 <- survey_607 |>
  mutate(
    penzugyi_fok = case_when(
      finances_managing_1d_initial ==
        "Living comfortably" ~ 0L,
      
      finances_managing_1d_initial ==
        "Doing alright" ~ 0L,
      
      finances_managing_1d_initial ==
        "Just about getting by" ~ 1L,
      
      finances_managing_1d_initial ==
        "Finding it quite difficult" ~ 2L,
      
      finances_managing_1d_initial ==
        "Finding it very difficult" ~ 3L,
      
      TRUE ~ NA_integer_
    )
  ) |>
  group_by(homeid) |>
  summarise(
    penzugyi_valaszado = sum(!is.na(penzugyi_fok)),
    
    penzugyi_elteres = n_distinct(
      penzugyi_fok, na.rm = TRUE
    ) > 1,
    
    penzugyi_fok = if (
      all(is.na(penzugyi_fok))
    ) NA_integer_ else
      max(penzugyi_fok, na.rm = TRUE),
    
    .groups = "drop"
  )

# 4. Energiaindikátorok: irány és súlyosság

szabaly_607 <- data.frame(
  valtozo = c(
    "affordable_energy_4b_end",
    "comfortable_temp_1e_end",
    "extra_clothes_need_2g_end",
    "damp_probs_1d_end"
  ),
  irany = c(
    "forditott",
    "forditott",
    "egyenes",
    "egyenes"
  )
)

likert_607 <- function(x) {
  z <- trimws(as.character(x))
  jo <- !is.na(z) &
    grepl("^[1-7]($|[^0-9])", z)
  
  eredmeny <- rep(NA_integer_, length(z))
  eredmeny[jo] <- as.integer(substr(z[jo], 1, 1))
  eredmeny
}

energia_fok_607 <- function(x, irany) {
  
  if (irany == "forditott") {
    case_when(
      x == 1 ~ 3L,
      x == 2 ~ 2L,
      x == 3 ~ 1L,
      x %in% 4:7 ~ 0L,
      TRUE ~ NA_integer_
    )
  } else {
    case_when(
      x == 7 ~ 3L,
      x == 6 ~ 2L,
      x == 5 ~ 1L,
      x %in% 1:4 ~ 0L,
      TRUE ~ NA_integer_
    )
  }
}

# 5. Háztartási szintű kategóriák
# A semleges (4-es) külön jelölést kap.

energia_607 <- bind_rows(
  lapply(seq_len(nrow(szabaly_607)), function(i) {
    
    v <- szabaly_607$valtozo[i]
    x <- likert_607(survey_607[[v]])
    
    fok <- energia_fok_607(
      x, szabaly_607$irany[i]
    )
    
    data.frame(
      homeid = survey_607$homeid,
      eredeti = x,
      fok = fok
    ) |>
      group_by(homeid) |>
      summarise(
        n_valasz = sum(!is.na(eredeti)),
        n_semleges = sum(eredeti == 4, na.rm = TRUE),
        n_hatrany = sum(fok > 0, na.rm = TRUE),
        
        legsulyosabb_fok = if (
          all(is.na(fok))
        ) NA_integer_ else
          max(fok, na.rm = TRUE),
        
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        .before = 1
      )
  })
)

# 6. Teljes mintás anyagi adatállomány

anyagi_607 <- alap_607 |>
  left_join(penz_607, by = "homeid")

# 7. Ellenőrzések

cat("\n--- ANYAGI KOMPONENS, 255 HÁZTARTÁS ---\n")

print(table(
  anyagi_607$penzugyi_fok,
  useNA = "always"
))

cat("\n--- ENERGIAKOMPONENSEK, 255 HÁZTARTÁS ---\n")

print(
  as.data.frame(
    energia_607 |>
      group_by(valtozo) |>
      summarise(
        osszes = n(),
        ervenyes = sum(n_valasz > 0),
        semleges_valaszt_is_adott =
          sum(n_semleges > 0),
        jelzett_hatrany = sum(n_hatrany > 0),
        sulyos_2_3 = sum(
          legsulyosabb_fok >= 2,
          na.rm = TRUE
        ),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

cat("\n--- ENERGIAHÁTRÁNYOK SÚLYOSSÁGI FOKAI ---\n")

print(
  as.data.frame(
    energia_607 |>
      count(
        valtozo,
        legsulyosabb_fok,
        name = "haztartas"
      ) |>
      arrange(valtozo, legsulyosabb_fok)
  ),
  row.names = FALSE
)

cat("\n--- TÖBBFÉLE PÉNZÜGYI VÁLASZ ---\n")
print(table(anyagi_607$penzugyi_elteres, useNA = "always"))

# 8. Mentés

saveRDS(
  list(
    anyagi = anyagi_607,
    energia = energia_607,
    szabalyok = szabaly_607
  ),
  "IDEAL_teljes_index_alap_607.rds"
)




























# 608. R-lépés
# Jövedelmi fokozatok és teljes válaszskálák

library(dplyr)

stopifnot(
  exists("alap_607"),
  exists("survey_607"),
  exists("likert_607")
)

# 1. A jövedelmi sávok tényleges sorrendje

savok_608 <- c(
  "less than £10,800",
  "£10,800 to £13,499",
  "£13,500 to £16,199",
  "£16,200 to £19,799",
  "£19,800 to £23,399",
  "£23,400 to £26,999",
  "£27,000 to £32,399",
  "£32,400 to £37,799",
  "£37,800 to £43,199",
  "£43,200 to £48,599",
  "£48,600 to £53,999",
  "£54,000 to £65,999",
  "£66,000 to £77,999",
  "£78,000 to £89,999",
  "£90,000 or more"
)

# 2. Hiányzó jövedelmi értékek külön

jovedelem_608 <- alap_607 |>
  mutate(
    income_band = trimws(as.character(income_band)),
    equivalised_income = trimws(
      as.character(equivalised_income)
    ),
    
    income_band = if_else(
      income_band %in% c("Missing", "", "NA"),
      NA_character_,
      income_band
    ),
    
    equivalised_income = if_else(
      equivalised_income %in%
        c("missing", "Missing", "", "NA"),
      NA_character_,
      equivalised_income
    ),
    
    jovedelem_sorrend = match(
      income_band,
      savok_608
    )
  )

stopifnot(
  all(
    is.na(jovedelem_608$income_band) |
      !is.na(jovedelem_608$jovedelem_sorrend)
  )
)

# 3. Jövedelmi sáv és ekvivalált jövedelem
# A sorszám még NEM indexpontszám.

cat("\n--- JÖVEDELMI SÁVOK ÉS MEDIÁNBESOROLÁS ---\n")

jovedelem_tabla_608 <- jovedelem_608 |>
  group_by(jovedelem_sorrend, income_band) |>
  summarise(
    n = n(),
    n_median_alatt = sum(
      equivalised_income == "below_median",
      na.rm = TRUE
    ),
    n_median_felett = sum(
      equivalised_income == "above_median",
      na.rm = TRUE
    ),
    n_median_hiany = sum(
      is.na(equivalised_income)
    ),
    .groups = "drop"
  ) |>
  arrange(jovedelem_sorrend)

print(
  as.data.frame(jovedelem_tabla_608),
  row.names = FALSE
)

# 4. Az öt eredeti pénzügyi kategória

penzugyi_sorrend_608 <- c(
  "Living comfortably",
  "Doing alright",
  "Just about getting by",
  "Finding it quite difficult",
  "Finding it very difficult"
)

penz_608 <- survey_607 |>
  mutate(
    valasz = as.character(
      finances_managing_1d_initial
    ),
    valasz = if_else(
      valasz %in% penzugyi_sorrend_608,
      valasz,
      NA_character_
    )
  ) |>
  group_by(homeid) |>
  summarise(
    penzugyi_valasz = {
      z <- unique(valasz[!is.na(valasz)])
      if (length(z) == 1) z[1] else NA_character_
    },
    .groups = "drop"
  ) |>
  mutate(
    penzugyi_sorrend = match(
      penzugyi_valasz,
      penzugyi_sorrend_608
    )
  )

cat("\n--- PÉNZÜGYI HELYZET: ÖT KATEGÓRIA ---\n")

print(
  as.data.frame(
    penz_608 |>
      count(
        penzugyi_sorrend,
        penzugyi_valasz,
        name = "haztartas"
      ) |>
      arrange(penzugyi_sorrend)
  ),
  row.names = FALSE
)

# 5. Energiaindikátorok egységes irányban
# Mindenhol:
# 1 = legkedvezőbb állításbeli értékelés
# 4 = semleges
# 7 = legkedvezőtlenebb értékelés

energia_irany_608 <- c(
  affordable_energy_4b_end = "forditott",
  comfortable_temp_1e_end = "forditott",
  extra_clothes_need_2g_end = "egyenes",
  damp_probs_1d_end = "egyenes"
)

energia_608 <- bind_rows(
  lapply(names(energia_irany_608), function(v) {
    
    x <- likert_607(survey_607[[v]])
    
    y <- if (
      energia_irany_608[[v]] == "forditott"
    ) {
      8L - x
    } else {
      x
    }
    
    data.frame(
      homeid = survey_607$homeid,
      valasz_1_7 = y
    ) |>
      group_by(homeid) |>
      summarise(
        n_valasz = sum(!is.na(valasz_1_7)),
        
        n_semleges = sum(
          valasz_1_7 == 4,
          na.rm = TRUE
        ),
        
        n_kedvezotlen = sum(
          valasz_1_7 >= 5,
          na.rm = TRUE
        ),
        
        legsulyosabb_valasz = if (
          all(is.na(valasz_1_7))
        ) {
          NA_integer_
        } else {
          max(valasz_1_7, na.rm = TRUE)
        },
        
        .groups = "drop"
      ) |>
      mutate(
        valtozo = v,
        .before = 1
      )
  })
)

# A legsúlyosabb érték egyelőre
# csak az egyéni nehézség megőrzésére
# szolgál, nem végleges indexaggregálás.

cat("\n--- ENERGIAINDIKÁTOROK: TELJES 1–7 SKÁLA ---\n")

print(
  as.data.frame(
    energia_608 |>
      count(
        valtozo,
        legsulyosabb_valasz,
        name = "haztartas"
      ) |>
      arrange(valtozo, legsulyosabb_valasz)
  ),
  row.names = FALSE
)

# 6. Teljes mintás ellenőrzés

stopifnot(
  nrow(jovedelem_608) == 255,
  nrow(penz_608) == 255,
  all(
    energia_608 |>
      count(valtozo) |>
      pull(n) == 255
  )
)

# 7. Mentés

saveRDS(
  list(
    jovedelem = jovedelem_608,
    jovedelem_tabla = jovedelem_tabla_608,
    penzugy = penz_608,
    energia = energia_608,
    energia_irany = energia_irany_608
  ),
  "IDEAL_index_iranyhelyes_608.rds"
)





# 609. R-lépés
# Két 0–1 közötti, súlyosságérzékeny próbaindex

library(dplyr)

stopifnot(
  exists("jovedelem_608"),
  exists("penz_608"),
  exists("energia_608")
)

# 1. Monoton, nemlineáris súlyossági függvény
# Az eredeti kategóriák teljes sorrendjét megőrzi.

pont_609 <- function(x, kategoriak_szama) {
  ((x - 1) / (kategoriak_szama - 1))^3
}

# 2. Anyagi index: jövedelmi helyzet + pénzügyi boldogulás
# Az ekvivalált jövedelem forrásváltozója
# csak medián alatti / feletti besorolást tartalmaz.

anyagi_index_609 <- jovedelem_608 |>
  select(homeid, equivalised_income,
         jovedelem_sorrend) |>
  left_join(
    penz_608 |>
      select(homeid, penzugyi_sorrend),
    by = "homeid"
  ) |>
  mutate(
    jovedelem_pont = case_when(
      equivalised_income == "below_median" ~ 1,
      equivalised_income == "above_median" ~ 0,
      TRUE ~ NA_real_
    ),
    
    penzugy_pont = pont_609(
      penzugyi_sorrend, 5
    ),
    
    anyagi_teljes = !is.na(jovedelem_pont) &
      !is.na(penzugy_pont),
    
    # Két dimenzió halmozódó összesítése
    # Mindkettő legfeljebb 0,5-ös hozzájárulással
    # lép a képletbe; a maximumot 1-re normáljuk.
    anyagi_index = if_else(
      anyagi_teljes,
      (
        1 -
          (1 - 0.5 * jovedelem_pont) *
          (1 - 0.5 * penzugy_pont)
      ) / 0.75,
      NA_real_
    )
  )

# 3. Energiaindikátorok széles formátumba

energia_szeles_609 <- energia_608 |>
  select(
    homeid, valtozo, legsulyosabb_valasz
  ) |>
  tidyr::pivot_wider(
    names_from = valtozo,
    values_from = legsulyosabb_valasz
  )

# 4. Energiaindex: megfizethetőség és
# hőkomfort / alkalmazkodás

energia_index_609 <- energia_szeles_609 |>
  mutate(
    megfiz_pont = pont_609(
      affordable_energy_4b_end, 7
    ),
    
    komfort_pont = pont_609(
      comfortable_temp_1e_end, 7
    ),
    
    ruha_pont = pont_609(
      extra_clothes_need_2g_end, 7
    ),
    
    # Nem kétszerezzük meg automatikusan
    # az összefüggő hőkomfort-jelzéseket.
    termikus_pont = pmax(
      komfort_pont,
      ruha_pont
    ),
    
    energia_teljes =
      !is.na(megfiz_pont) &
      !is.na(komfort_pont) &
      !is.na(ruha_pont),
    
    energia_index = if_else(
      energia_teljes,
      (
        1 -
          (1 - 0.5 * megfiz_pont) *
          (1 - 0.5 * termikus_pont)
      ) / 0.75,
      NA_real_
    ),
    
    # Megtartjuk a semleges válaszok számát
    energia_semleges_db =
      rowSums(
        cbind(
          affordable_energy_4b_end == 4,
          comfortable_temp_1e_end == 4,
          extra_clothes_need_2g_end == 4
        ),
        na.rm = TRUE
      )
  )

# 5. Két index egy adatállományban

indexek_609 <- anyagi_index_609 |>
  left_join(
    energia_index_609 |>
      select(
        homeid,
        megfiz_pont,
        komfort_pont,
        ruha_pont,
        termikus_pont,
        energia_teljes,
        energia_semleges_db,
        energia_index
      ),
    by = "homeid"
  )

stopifnot(
  nrow(indexek_609) == 255,
  !anyDuplicated(indexek_609$homeid),
  all(
    is.na(indexek_609$anyagi_index) |
      dplyr::between(indexek_609$anyagi_index, 0, 1)
  ),
  all(
    is.na(indexek_609$energia_index) |
      dplyr::between(indexek_609$energia_index, 0, 1)
  )
)

# 6. Lefedettség

cat("\n--- INDEXEK ADATLEFEDETTSÉGE ---\n")

print(
  data.frame(
    teljes_minta = nrow(indexek_609),
    anyagi_index_ervenyes =
      sum(!is.na(indexek_609$anyagi_index)),
    energia_index_ervenyes =
      sum(!is.na(indexek_609$energia_index)),
    mindketto_ervenyes = sum(
      !is.na(indexek_609$anyagi_index) &
        !is.na(indexek_609$energia_index)
    )
  ),
  row.names = FALSE
)

# 7. Eloszlások – a két index külön

eloszlas_609 <- function(x) {
  z <- x[!is.na(x)]
  
  data.frame(
    n = length(z),
    minimum = min(z),
    p25 = unname(quantile(z, 0.25)),
    median = median(z),
    p75 = unname(quantile(z, 0.75)),
    maximum = max(z),
    szoras = sd(z)
  )
}

cat("\n--- ANYAGI INDEX ELOSZLÁSA ---\n")

print(
  round(eloszlas_609(indexek_609$anyagi_index), 3),
  row.names = FALSE
)

cat("\n--- ENERGIAINDEX ELOSZLÁSA ---\n")

print(
  round(eloszlas_609(indexek_609$energia_index), 3),
  row.names = FALSE
)

# 8. Az indexek leggyakoribb értékei
# Ezzel azt is látjuk, mennyire részletesek
# a ténylegesen kapott pontszámok.

cat("\n--- ANYAGI INDEX: LEGGYAKORIBB ÉRTÉKEK ---\n")

print(
  as.data.frame(
    indexek_609 |>
      count(anyagi_index, sort = TRUE) |>
      head(12)
  ),
  row.names = FALSE
)

cat("\n--- ENERGIAINDEX: LEGGYAKORIBB ÉRTÉKEK ---\n")

print(
  as.data.frame(
    indexek_609 |>
      count(energia_index, sort = TRUE) |>
      head(12)
  ),
  row.names = FALSE
)

# 9. A két index együttjárása
# Csak mindkét indexen megfigyelt háztartások.

cat("\n--- A KÉT INDEX SPEARMAN-KORRELÁCIÓJA ---\n")

kozos_609 <- indexek_609 |>
  filter(
    !is.na(anyagi_index),
    !is.na(energia_index)
  )

print(
  cor.test(
    kozos_609$anyagi_index,
    kozos_609$energia_index,
    method = "spearman",
    exact = FALSE
  )
)

# 10. Mentés

saveRDS(
  indexek_609,
  "IDEAL_ket_serulekenysegi_probaindex_609.rds"
)




# 610. R-lépés
# Anyagi index: a jövedelmi súlyosság finomítása

library(dplyr)

stopifnot(
  exists("indexek_609"),
  exists("jovedelem_608"),
  exists("savok_608")
)

# 1. Ellenőrizzük a szükséges változókat

stopifnot(
  all(c(
    "homeid", "anyagi_index", "energia_index",
    "penzugy_pont", "jovedelem_sorrend",
    "equivalised_income"
  ) %in% names(indexek_609))
)

# 2. Közös összesítő képlet
# Ugyanaz, mint a 609. lépésben.

index_keplet_610 <- function(jovedelem, penzugy) {
  
  (1 -
     (1 - 0.5 * jovedelem) *
     (1 - 0.5 * penzugy)) / 0.75
}

# 3. Jövedelem két alternatív pontozása

indexek_610 <- indexek_609 |>
  mutate(
    
    # B: kizárólag a 15 sáv sorrendje
    # 15. sáv = 0; 1. sáv = 1
    jovedelem_sav_pont =
      (15 - jovedelem_sorrend) / 14,
    
    # C: az ekvivalált mediánbesorolás
    # és a sávon belüli relatív helyzet
    # EGYETLEN jövedelmi dimenzióként.
    jovedelem_ekv_finom = case_when(
      equivalised_income == "below_median" ~
        0.5 + 0.5 * jovedelem_sav_pont,
      
      equivalised_income == "above_median" ~
        0.5 * jovedelem_sav_pont,
      
      TRUE ~ NA_real_
    ),
    
    # B: sávon alapuló anyagi index
    anyagi_sav_index = index_keplet_610(
      jovedelem_sav_pont,
      penzugy_pont
    ),
    
    # C: ekvivalált besorolással finomított
    # jövedelmi komponensű anyagi index
    anyagi_ekv_finom_index = index_keplet_610(
      jovedelem_ekv_finom,
      penzugy_pont
    )
  )

# 4. Értéktartományok ellenőrzése

for (v in c(
  "jovedelem_sav_pont",
  "jovedelem_ekv_finom",
  "anyagi_sav_index",
  "anyagi_ekv_finom_index"
)) {
  stopifnot(
    all(
      is.na(indexek_610[[v]]) |
        (indexek_610[[v]] >= 0 &
           indexek_610[[v]] <= 1)
    )
  )
}

# 5. Összehasonlítható eloszlási táblázat

eloszlas_610 <- function(x, nev) {
  
  z <- x[!is.na(x)]
  
  data.frame(
    valtozat = nev,
    n = length(z),
    egyedi_ertekek = length(unique(z)),
    minimum = round(min(z), 3),
    p25 = round(unname(quantile(z, 0.25)), 3),
    median = round(median(z), 3),
    p75 = round(unname(quantile(z, 0.75)), 3),
    maximum = round(max(z), 3),
    szoras = round(sd(z), 3)
  )
}

eloszlasok_610 <- bind_rows(
  eloszlas_610(
    indexek_610$anyagi_index,
    "A - eredeti 609"
  ),
  eloszlas_610(
    indexek_610$anyagi_sav_index,
    "B - jovedelmi sav"
  ),
  eloszlas_610(
    indexek_610$anyagi_ekv_finom_index,
    "C - ekvivalalt es sav"
  )
)

cat("\n--- HÁROM ANYAGI INDEX ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(eloszlasok_610),
  row.names = FALSE
)

# 6. Hogyan különülnek el az ekvivalált
# medián alatti és feletti háztartások?

cat("\n--- INDEXEK AZ EKVIVALÁLT BESOROLÁS SZERINT ---\n")

print(
  as.data.frame(
    indexek_610 |>
      group_by(equivalised_income) |>
      summarise(
        n = n(),
        
        median_A = median(
          anyagi_index, na.rm = TRUE
        ),
        median_B = median(
          anyagi_sav_index, na.rm = TRUE
        ),
        median_C = median(
          anyagi_ekv_finom_index, na.rm = TRUE
        ),
        
        .groups = "drop"
      ) |>
      mutate(
        across(
          starts_with("median_"),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 7. A két új változat együttjárása
# az energiaindexszel

cat("\n--- ANYAGI-ENERGIA KORRELÁCIÓK ---\n")

korrelaciok_610 <- bind_rows(
  lapply(
    c(
      "anyagi_index",
      "anyagi_sav_index",
      "anyagi_ekv_finom_index"
    ),
    function(v) {
      
      adat <- indexek_610 |>
        filter(
          !is.na(.data[[v]]),
          !is.na(energia_index)
        )
      
      data.frame(
        valtozat = v,
        n = nrow(adat),
        spearman_rho = round(
          cor(
            adat[[v]],
            adat$energia_index,
            method = "spearman"
          ),
          3
        )
      )
    }
  )
)

print(
  as.data.frame(korrelaciok_610),
  row.names = FALSE
)

# 8. Konkrét példák: változik-e a pontszám
# a különböző jövedelmi sávok miatt?

cat("\n--- PÉLDÁK A LEGNAGYOBB ELTÉRÉSEKRE ---\n")

print(
  as.data.frame(
    indexek_610 |>
      filter(
        !is.na(anyagi_index),
        !is.na(anyagi_ekv_finom_index)
      ) |>
      mutate(
        elteres = abs(
          anyagi_ekv_finom_index - anyagi_index
        )
      ) |>
      arrange(desc(elteres)) |>
      select(
        homeid,
        equivalised_income,
        jovedelem_sorrend,
        penzugy_pont,
        anyagi_index,
        anyagi_sav_index,
        anyagi_ekv_finom_index,
        elteres
      ) |>
      slice_head(n = 12) |>
      mutate(
        across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 9. Mentés

saveRDS(
  list(
    indexek = indexek_610,
    eloszlasok = eloszlasok_610,
    korrelaciok = korrelaciok_610
  ),
  "IDE
  
  
  
  
  
  
  
  
  
  AL_anyagi_index_alternativak_610.rds"
)





























# 611. R-lépés
# Indexpontozás érzékenysége
# A teljes 255 háztartáson

library(dplyr)

stopifnot(
  exists("indexek_610"),
  exists("energia_szeles_609")
)

# 1. Alternatív súlyossági skála
# 1–4: nincs igazolt kedvezőtlen jelzés
# 5: enyhe, 6: erős, 7: nagyon erős
# A 4-es semleges választ külön is megőrizzük.

pont_alt_611 <- function(x) {
  case_when(
    x %in% 1:4 ~ 0,
    x == 5 ~ 0.20,
    x == 6 ~ 0.55,
    x == 7 ~ 1.00,
    TRUE ~ NA_real_
  )
}

# 2. Alternatív energiaindex

energia_alt_611 <- energia_szeles_609 |>
  mutate(
    megfiz_alt = pont_alt_611(
      affordable_energy_4b_end
    ),
    komfort_alt = pont_alt_611(
      comfortable_temp_1e_end
    ),
    ruha_alt = pont_alt_611(
      extra_clothes_need_2g_end
    ),
    
    termikus_alt = pmax(
      komfort_alt, ruha_alt
    ),
    
    energia_alt = (
      1 -
        (1 - 0.5 * megfiz_alt) *
        (1 - 0.5 * termikus_alt)
    ) / 0.75
  ) |>
  select(homeid, energia_alt)

# 3. Összekapcsolás

adat_611 <- indexek_610 |>
  left_join(
    energia_alt_611,
    by = "homeid"
  )

stopifnot(
  nrow(adat_611) == 255,
  !anyDuplicated(adat_611$homeid)
)

# 4. Indexváltozatok összehasonlítása

valtozatok_611 <- c(
  anyagi_B = "anyagi_sav_index",
  anyagi_C = "anyagi_ekv_finom_index",
  energia_kobos = "energia_index",
  energia_hatranyalapu = "energia_alt"
)

osszefoglalo_611 <- bind_rows(
  lapply(names(valtozatok_611), function(nev) {
    x <- adat_611[[valtozatok_611[[nev]]]]
    z <- x[!is.na(x)]
    
    data.frame(
      valtozat = nev,
      n = length(z),
      egyedi_ertek = length(unique(z)),
      median = round(median(z), 3),
      p75 = round(
        unname(quantile(z, 0.75)), 3
      ),
      maximum = round(max(z), 3)
    )
  })
)

cat("\n--- INDEXEK ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(osszefoglalo_611),
  row.names = FALSE
)

# 5. Azonos háztartásokon vizsgáljuk,
# mennyire változik a sorrend.

parok_611 <- list(
  anyagi = c(
    "anyagi_sav_index",
    "anyagi_ekv_finom_index"
  ),
  energia = c(
    "energia_index",
    "energia_alt"
  )
)

stabilitas_611 <- bind_rows(
  lapply(names(parok_611), function(nev) {
    
    v <- parok_611[[nev]]
    
    d <- adat_611 |>
      filter(
        !is.na(.data[[v[1]]]),
        !is.na(.data[[v[2]]])
      )
    
    # Legmagasabb 25% összevetése,
    # kizárólag módszertani stabilitásra.
    # Ez NEM szegénységi küszöb.
    n_top <- ceiling(nrow(d) * 0.25)
    
    top1 <- d$homeid[
      order(d[[v[1]]], decreasing = TRUE)
    ][seq_len(n_top)]
    
    top2 <- d$homeid[
      order(d[[v[2]]], decreasing = TRUE)
    ][seq_len(n_top)]
    
    data.frame(
      dimenzio = nev,
      n = nrow(d),
      spearman = round(
        cor(
          d[[v[1]]],
          d[[v[2]]],
          method = "spearman"
        ), 3
      ),
      top25_kozos = length(
        intersect(top1, top2)
      ),
      top25_osszes = n_top
    )
  })
)

cat("\n--- PONTOZÁS STABILITÁSA ---\n")

print(
  as.data.frame(stabilitas_611),
  row.names = FALSE
)

# 6. Pontszámeltérések

cat("\n--- ENERGIAINDEX: LEGNAGYOBB ELTÉRÉSEK ---\n")

print(
  as.data.frame(
    adat_611 |>
      filter(
        !is.na(energia_index),
        !is.na(energia_alt)
      ) |>
      mutate(
        elteres = abs(
          energia_index - energia_alt
        )
      ) |>
      arrange(desc(elteres)) |>
      select(
        homeid,
        energia_index,
        energia_alt,
        elteres
      ) |>
      slice_head(n = 10) |>
      mutate(
        across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    adat = adat_611,
    osszefoglalo = osszefoglalo_611,
    stabilitas = stabilitas_611
  ),
  "IDEAL_index_erzekenyseg_611.rds"
)






# 612. R-lépés
# Két sérülékenységi index rögzítése és ábrázolása

library(dplyr)
library(ggplot2)

stopifnot(
  exists("adat_611"),
  exists("klaszterek_582"),
  exists("azonosit_594")
)

# 1. Elsődleges indexek és alternatív változatok

indexek_612 <- adat_611 |>
  transmute(
    homeid,
    
    # Elsődleges munkaváltozatok
    anyagi_index = anyagi_sav_index,
    energia_index = energia_alt,
    
    # Érzékenységvizsgálati alternatívák
    anyagi_alternativ = anyagi_ekv_finom_index,
    energia_alternativ = .data$energia_index,
    
    # Az eredeti komponensek megőrzése
    jovedelem_sav_pont,
    penzugy_pont,
    energia_semleges_db
  )

# 2. Korábbi fogyasztási klaszterek hozzárendelése

klaszterek_612 <- klaszterek_582 |>
  mutate(homeid = azonosit_594(homeid)) |>
  select(homeid, A4, C3)

indexek_612 <- indexek_612 |>
  left_join(
    klaszterek_612,
    by = "homeid"
  ) |>
  mutate(
    minta = if_else(
      homeid %in% klaszterek_612$homeid,
      "Fogyasztási klaszterben",
      "Klaszteren kívül"
    ),
    
    mindketto_ervenyes =
      !is.na(anyagi_index) &
      !is.na(energia_index)
  )

stopifnot(
  nrow(indexek_612) == 255,
  !anyDuplicated(indexek_612$homeid),
  all(
    is.na(indexek_612$anyagi_index) |
      between(indexek_612$anyagi_index, 0, 1)
  ),
  all(
    is.na(indexek_612$energia_index) |
      between(indexek_612$energia_index, 0, 1)
  )
)

# 3. Adatlefedettség

cat("\n--- A KÉT INDEX LEFEDETTSÉGE ---\n")

lefedettseg_612 <- indexek_612 |>
  group_by(minta) |>
  summarise(
    haztartas = n(),
    anyagi_ervenyes = sum(!is.na(anyagi_index)),
    energia_ervenyes = sum(!is.na(energia_index)),
    mindketto_ervenyes = sum(mindketto_ervenyes),
    .groups = "drop"
  )

print(
  as.data.frame(lefedettseg_612),
  row.names = FALSE
)

# 4. A két index eloszlása

cat("\n--- INDEXEK ELOSZLÁSA ---\n")

eloszlas_612 <- function(x, nev) {
  z <- x[!is.na(x)]
  
  data.frame(
    index = nev,
    n = length(z),
    minimum = round(min(z), 3),
    median = round(median(z), 3),
    p75 = round(unname(quantile(z, 0.75)), 3),
    maximum = round(max(z), 3),
    szoras = round(sd(z), 3)
  )
}

print(
  as.data.frame(
    bind_rows(
      eloszlas_612(
        indexek_612$anyagi_index,
        "Anyagi"
      ),
      eloszlas_612(
        indexek_612$energia_index,
        "Energia"
      )
    )
  ),
  row.names = FALSE
)

# 5. A két index együttjárása
# Csak azonos háztartásokon

kozos_612 <- indexek_612 |>
  filter(mindketto_ervenyes)

cat("\n--- A KÉT INDEX KAPCSOLATA ---\n")

print(
  cor.test(
    kozos_612$anyagi_index,
    kozos_612$energia_index,
    method = "spearman",
    exact = FALSE
  )
)

# 6. Kétdimenziós ábra
# Nem húzunk be önkényes választóvonalakat.

p_612 <- ggplot(
  kozos_612,
  aes(
    x = anyagi_index,
    y = energia_index,
    color = minta
  )
) +
  geom_point(
    alpha = 0.65,
    size = 2.3
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  coord_equal() +
  labs(
    title = "Anyagi és energiasérülékenység",
    subtitle = paste(
      "IDEAL-adatbázis,",
      nrow(kozos_612),
      "háztartás"
    ),
    x = "Anyagi sérülékenységi index",
    y = "Energiasérülékenységi index",
    color = "Alminta",
    caption = paste(
      "Előzetes kutatási indexek;",
      "a pontszámok nem hivatalos",
      "szegénységi küszöbök."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom"
  )

print(p_612)

# 7. Mentés

saveRDS(
  list(
    indexek = indexek_612,
    lefedettseg = lefedettseg_612,
    pontozas = list(
      anyagi = "B - jövedelmi sáv és pénzügyi helyzet",
      energia = "611 - hátrányalapú súlyossági skála",
      anyagi_alternativ = "C - ekvivalált és sáv",
      energia_alternativ = "609 - köbös"
    )
  ),
  "IDEAL_ket_index_612.rds"
)

write.csv(
  indexek_612,
  "IDEAL_ket_index_612.csv",
  row.names = FALSE
)

ggsave(
  "IDEAL_anyagi_energia_pontdiagram_612.png",
  plot = p_612,
  width = 8,
  height = 7,
  dpi = 300
)



























# 613. R-lépés
# Két külön sérülékenységi pontdiagram

library(dplyr)
library(ggplot2)

stopifnot(
  exists("indexek_612"),
  exists("kozos_612")
)

# 1. Két alminta különválasztása

klaszteres_613 <- kozos_612 |>
  filter(minta == "Fogyasztási klaszterben")

kivuli_613 <- kozos_612 |>
  filter(minta == "Klaszteren kívül")

cat("\n--- MINTANAGYSÁGOK ---\n")

print(
  data.frame(
    minta = c(
      "Fogyasztási klaszterben",
      "Klaszteren kívül"
    ),
    n = c(
      nrow(klaszteres_613),
      nrow(kivuli_613)
    )
  ),
  row.names = FALSE
)

# 2. Megnézzük, hány háztartás osztozik
# ugyanazon indexkoordinátán

pontok_613 <- kozos_612 |>
  count(
    minta,
    anyagi_index,
    energia_index,
    name = "haztartasok"
  )

cat("\n--- AZONOS KOORDINÁTÁJÚ HÁZTARTÁSOK ---\n")

print(
  as.data.frame(
    pontok_613 |>
      group_by(minta) |>
      summarise(
        kulonbozo_pontok = n(),
        legnagyobb_atfedes = max(haztartasok),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 3. Egységes ábrakészítő függvény

abra_613 <- function(adat, cim, szin) {
  
  ggplot(
    adat,
    aes(
      x = anyagi_index,
      y = energia_index
    )
  ) +
    geom_count(
      color = szin,
      alpha = 0.75
    ) +
    scale_size_continuous(
      name = "Háztartások száma",
      range = c(2.5, 9),
      limits = c(
        1,
        max(pontok_613$haztartasok)
      )
    ) +
    scale_x_continuous(
      breaks = seq(0, 1, 0.2)
    ) +
    scale_y_continuous(
      breaks = seq(0, 1, 0.2)
    ) +
    coord_equal(
      xlim = c(0, 1),
      ylim = c(0, 1),
      expand = FALSE
    ) +
    labs(
      title = cim,
      subtitle = paste(
        "IDEAL-adatbázis,",
        nrow(adat),
        "háztartás"
      ),
      x = "Anyagi sérülékenységi index",
      y = "Energiasérülékenységi index",
      caption = paste(
        "A pontméret az azonos",
        "indexértékű háztartások számát jelzi."
      )
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "bold"
      ),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

# 4. Első ábra:
# fogyasztási klaszterekben szereplők

p_613_klaszter <- abra_613(
  klaszteres_613,
  "Anyagi és energiasérülékenység – klaszterezett minta",
  "#C86D62"
)

print(p_613_klaszter)

# 5. Második ábra:
# fogyasztási klasztereken kívüliek

p_613_kivul <- abra_613(
  kivuli_613,
  "Anyagi és energiasérülékenység – klasztereken kívüli minta",
  "#318F9F"
)

print(p_613_kivul)

# 6. A két ábra mentése

ggsave(
  "IDEAL_index_klaszterezett_613.png",
  plot = p_613_klaszter,
  width = 8,
  height = 6.5,
  dpi = 300
)

ggsave(
  "IDEAL_index_klaszteren_kivul_613.png",
  plot = p_613_kivul,
  width = 8,
  height = 6.5,
  dpi = 300
)

# 7. Adatok mentése

saveRDS(
  list(
    klaszteres = klaszteres_613,
    kivuli = kivuli_613,
    pontgyakorisagok = pontok_613
  ),
  "IDEAL_index_abraak_613.rds"
)











# 614. R-lépés
# A4 és C3 fogyasztási klaszterek
# sérülékenységi profiljai

library(dplyr)
library(ggplot2)

stopifnot(
  exists("indexek_612"),
  all(c("A4", "C3") %in% names(indexek_612))
)

# 1. Klasztermegoldások hosszú formátumban

adat_614 <- bind_rows(
  lapply(c("A4", "C3"), function(m) {
    
    indexek_612 |>
      filter(!is.na(.data[[m]])) |>
      transmute(
        homeid,
        megoldas = m,
        klaszter = as.character(.data[[m]]),
        anyagi_index,
        energia_index
      )
  })
)

# 2. Biztonságos medián és kvartilis

median_614 <- function(x) {
  z <- x[!is.na(x)]
  if (length(z) == 0) NA_real_ else median(z)
}

kvartilis_614 <- function(x, p) {
  z <- x[!is.na(x)]
  if (length(z) == 0) NA_real_ else
    unname(quantile(z, p))
}

# 3. Klaszterenkénti összefoglaló

profil_614 <- adat_614 |>
  group_by(megoldas, klaszter) |>
  summarise(
    n_klaszter = n(),
    
    n_anyagi = sum(!is.na(anyagi_index)),
    anyagi_median = median_614(anyagi_index),
    anyagi_q25 = kvartilis_614(anyagi_index, .25),
    anyagi_q75 = kvartilis_614(anyagi_index, .75),
    
    n_energia = sum(!is.na(energia_index)),
    energia_median = median_614(energia_index),
    energia_q25 = kvartilis_614(energia_index, .25),
    energia_q75 = kvartilis_614(energia_index, .75),
    
    # A pozitív érték legalább egy
    # kedvezőtlen energiajelzést jelent,
    # nem hivatalos szegénységi besorolást.
    n_energia_pozitiv = sum(
      energia_index > 0,
      na.rm = TRUE
    ),
    
    n_mindketto = sum(
      !is.na(anyagi_index) &
        !is.na(energia_index)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    energia_lefedettseg_pct =
      round(100 * n_energia / n_klaszter, 1),
    
    energia_pozitiv_pct = if_else(
      n_energia > 0,
      round(
        100 * n_energia_pozitiv / n_energia,
        1
      ),
      NA_real_
    ),
    
    across(
      c(
        anyagi_median, anyagi_q25, anyagi_q75,
        energia_median, energia_q25, energia_q75
      ),
      ~ round(.x, 3)
    )
  ) |>
  arrange(megoldas, klaszter)

# 4. Teljes mintanagyságok

cat("\n--- KLASZTERENKÉNTI INDEXLEFEDETTSÉG ---\n")

print(
  as.data.frame(
    profil_614 |>
      select(
        megoldas, klaszter, n_klaszter,
        n_anyagi, n_energia, n_mindketto,
        energia_lefedettseg_pct
      )
  ),
  row.names = FALSE
)

# 5. Sérülékenységi eloszlások

cat("\n--- KLASZTERENKÉNTI INDEXELOSZLÁSOK ---\n")

print(
  as.data.frame(
    profil_614 |>
      select(
        megoldas, klaszter,
        starts_with("anyagi_"),
        starts_with("energia_"),
        n_energia_pozitiv
      )
  ),
  row.names = FALSE
)

# 6. Klaszterenként külön X–Y diagram

abra_614 <- function(m) {
  
  d <- adat_614 |>
    filter(
      megoldas == m,
      !is.na(anyagi_index),
      !is.na(energia_index)
    ) |>
    mutate(
      klaszter = factor(
        klaszter,
        levels = sort(unique(klaszter))
      )
    )
  
  ggplot(
    d,
    aes(
      x = anyagi_index,
      y = energia_index
    )
  ) +
    geom_count(
      color = "#377F93",
      alpha = 0.75
    ) +
    facet_wrap(
      ~ klaszter,
      nrow = 1,
      labeller = labeller(
        klaszter = function(x) {
          paste("Klaszter", x)
        }
      )
    ) +
    scale_size_continuous(
      name = "Háztartások",
      range = c(1.8, 6.5)
    ) +
    scale_x_continuous(
      breaks = seq(0, 1, 0.25)
    ) +
    scale_y_continuous(
      breaks = seq(0, 1, 0.25)
    ) +
    coord_cartesian(
      xlim = c(0, 1),
      ylim = c(0, 1)
    ) +
    labs(
      title = paste0(
        m,
        " modell – anyagi és energiasérülékenység"
      ),
      subtitle = paste(
        nrow(d),
        "háztartás mindkét indexszel"
      ),
      x = "Anyagi sérülékenységi index",
      y = "Energiasérülékenységi index"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
}

p_614_A4 <- abra_614("A4")
p_614_C3 <- abra_614("C3")

print(p_614_A4)
print(p_614_C3)

# 7. Mentés

ggsave(
  "IDEAL_A4_klaszter_indexek_614.png",
  p_614_A4,
  width = 12,
  height = 4.8,
  dpi = 300
)

ggsave(
  "IDEAL_C3_klaszter_indexek_614.png",
  p_614_C3,
  width = 10,
  height = 4.8,
  dpi = 300
)

write.csv(
  profil_614,
  "IDEAL_klaszter_indexprofilok_614.csv",
  row.names = FALSE
)

saveRDS(
  list(
    adat = adat_614,
    profilok = profil_614
  ),
  "IDEAL_klaszter_indexprofilok_614.rds"
)



# 615. R-lépés
# A4 és C3 klaszterek társadalmi-lakhatási profilja

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("home_data"),
  exists("indexek_612"),
  exists("azonosit_594")
)

# 1. A 145 klaszterezett háztartás
# lakhatási és sérülékenységi adatai

lakas_615 <- home_data |>
  mutate(
    homeid = azonosit_594(homeid),
    
    letszam = suppressWarnings(
      as.numeric(as.character(residents))
    ),
    
    epulettipus = as.character(hometype),
    epitesi_idoszak = as.character(build_era),
    
    epulettipus = if_else(
      is.na(epulettipus) |
        epulettipus %in% c("", "Missing", "missing"),
      NA_character_,
      epulettipus
    ),
    
    epitesi_idoszak = if_else(
      is.na(epitesi_idoszak) |
        epitesi_idoszak %in% c("", "Missing", "missing"),
      NA_character_,
      epitesi_idoszak
    )
  ) |>
  select(
    homeid,
    letszam,
    epulettipus,
    epitesi_idoszak
  )

alap_615 <- klaszterek_582 |>
  mutate(homeid = azonosit_594(homeid)) |>
  select(homeid, A4, C3) |>
  left_join(lakas_615, by = "homeid") |>
  left_join(
    indexek_612 |>
      select(homeid, anyagi_index, energia_index),
    by = "homeid"
  )

stopifnot(
  nrow(alap_615) == 145,
  !anyDuplicated(alap_615$homeid)
)

# 2. Két klasztermegoldás egységes formában

adat_615 <- bind_rows(
  lapply(c("A4", "C3"), function(m) {
    alap_615 |>
      transmute(
        homeid,
        megoldas = m,
        klaszter = as.character(.data[[m]]),
        letszam,
        epulettipus,
        epitesi_idoszak,
        anyagi_index,
        energia_index
      )
  })
)

# 3. Háztartáslétszámok

letszam_615 <- adat_615 |>
  group_by(megoldas, klaszter) |>
  summarise(
    n_klaszter = n(),
    n_letszam = sum(!is.na(letszam)),
    letszam_atlag = if (
      all(is.na(letszam))
    ) NA_real_ else mean(letszam, na.rm = TRUE),
    
    letszam_median = if (
      all(is.na(letszam))
    ) NA_real_ else median(letszam, na.rm = TRUE),
    
    letszam_szoras = if (
      sum(!is.na(letszam)) > 1
    ) sd(letszam, na.rm = TRUE) else NA_real_,
    
    n_egyfos = sum(letszam == 1, na.rm = TRUE),
    n_legalabb_haromfos = sum(
      letszam >= 3, na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    pct_egyfos = if_else(
      n_letszam > 0,
      100 * n_egyfos / n_letszam,
      NA_real_
    ),
    
    pct_legalabb_haromfos = if_else(
      n_letszam > 0,
      100 * n_legalabb_haromfos / n_letszam,
      NA_real_
    ),
    
    across(
      c(
        letszam_atlag, letszam_median,
        letszam_szoras,
        pct_egyfos, pct_legalabb_haromfos
      ),
      ~ round(.x, 2)
    )
  )

cat("\n--- HÁZTARTÁSLÉTSZÁM KLASZTERENKÉNT ---\n")

print(
  as.data.frame(letszam_615),
  row.names = FALSE
)

# 4. Épülettípusok eloszlása
# A hiányzókat külön kategóriaként kezeljük.

tipus_615 <- adat_615 |>
  mutate(
    epulettipus = if_else(
      is.na(epulettipus),
      "Hiányzó",
      epulettipus
    )
  ) |>
  count(
    megoldas,
    klaszter,
    epulettipus,
    name = "haztartas"
  ) |>
  group_by(megoldas, klaszter) |>
  mutate(
    n_klaszter = sum(haztartas),
    pct_klaszter = round(
      100 * haztartas / n_klaszter, 1
    )
  ) |>
  ungroup() |>
  arrange(megoldas, klaszter, desc(haztartas))

cat("\n--- ÉPÜLETTÍPUSOK KLASZTERENKÉNT ---\n")

print(
  as.data.frame(tipus_615),
  row.names = FALSE
)

# 5. Építési időszakok eloszlása

epites_615 <- adat_615 |>
  mutate(
    epitesi_idoszak = if_else(
      is.na(epitesi_idoszak),
      "Hiányzó",
      epitesi_idoszak
    )
  ) |>
  count(
    megoldas,
    klaszter,
    epitesi_idoszak,
    name = "haztartas"
  ) |>
  group_by(megoldas, klaszter) |>
  mutate(
    n_klaszter = sum(haztartas),
    pct_klaszter = round(
      100 * haztartas / n_klaszter, 1
    )
  ) |>
  ungroup() |>
  arrange(
    megoldas, klaszter, desc(haztartas)
  )

cat("\n--- ÉPÍTÉSI IDŐSZAKOK KLASZTERENKÉNT ---\n")

print(
  as.data.frame(epites_615),
  row.names = FALSE
)

# 6. Eredmények mentése

saveRDS(
  list(
    adat = adat_615,
    letszam = letszam_615,
    epulettipus = tipus_615,
    epitesi_idoszak = epites_615
  ),
  "IDEAL_A4_C3_lakhatasi_profil_615.rds"
)

write.csv(
  letszam_615,
  "IDEAL_A4_C3_letszam_615.csv",
  row.names = FALSE
)



# 618. R-lépés
# Az A modell módszertanának visszakeresése

library(dplyr)

stopifnot(exists("klaszterek_582"))

# 1. A3 és A4 besorolások összehasonlítása

cat("\n--- A3 ÉS A4 KLASZTERMEGOLDÁSOK ---\n")

print(
  table(
    A3 = klaszterek_582$A3,
    A4 = klaszterek_582$A4,
    useNA = "ifany"
  )
)

# 2. Releváns objektumnevek keresése

mintazat_618 <- paste(
  c(
    "^A[0-9_]", "ward", "hclust", "hier",
    "klasz", "cluster", "pam",
    "sil", "stabil", "boot",
    "dist", "tavols",
    "scale", "standard", "feature",
    "modell", "model", "matrix", "matr"
  ),
  collapse = "|"
)

nevek_618 <- ls(envir = .GlobalEnv)

jeloltek_618 <- grep(
  mintazat_618,
  nevek_618,
  ignore.case = TRUE,
  value = TRUE
)

cat("\n--- LEHETSÉGES KLASZTEREZÉSI OBJEKTUMOK ---\n")
cat("Találatok száma:", length(jeloltek_618), "\n")

print(head(jeloltek_618, 100))

# 3. Az objektumok típusának áttekintése

objektum_info_618 <- bind_rows(
  lapply(jeloltek_618, function(nm) {
    
    x <- get(nm, envir = .GlobalEnv)
    
    data.frame(
      objektum = nm,
      osztaly = paste(class(x), collapse = "/"),
      sor = if (is.data.frame(x) || is.matrix(x))
        nrow(x) else NA_integer_,
      oszlop = if (is.data.frame(x) || is.matrix(x))
        ncol(x) else NA_integer_,
      meret_MB = round(
        as.numeric(object.size(x)) / 1024^2,
        2
      )
    )
  })
)

cat("\n--- OBJEKTUMOK SZERKEZETE ---\n")

print(
  as.data.frame(
    head(
      objektum_info_618 |>
        arrange(objektum),
      80
    )
  ),
  row.names = FALSE
)

# 4. Hierarchikus klaszterezési objektumok
# Közvetlenül az eredeti objektumból olvassuk ki
# a módszer nevét, ha elérhető.

hc_nevek_618 <- jeloltek_618[
  vapply(
    jeloltek_618,
    function(nm) {
      inherits(
        get(nm, envir = .GlobalEnv),
        "hclust"
      )
    },
    logical(1)
  )
]

cat("\n--- HIERARCHIKUS KLASZTEREZÉSEK ---\n")
cat("Talált objektumok:", length(hc_nevek_618), "\n")

for (nm in head(hc_nevek_618, 20)) {
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Módszer:", x$method, "\n")
  cat("Távolság:", x$dist.method, "\n")
  cat("Megfigyelések:", length(x$order), "\n")
  
  if (!is.null(x$call)) {
    cat("Eredeti hívás:\n")
    print(x$call)
  }
}

# 5. PAM-objektumok ellenőrzése

pam_nevek_618 <- jeloltek_618[
  vapply(
    jeloltek_618,
    function(nm) {
      inherits(
        get(nm, envir = .GlobalEnv),
        "pam"
      )
    },
    logical(1)
  )
]

cat("\n--- PAM KLASZTEREZÉSEK ---\n")

for (nm in head(pam_nevek_618, 20)) {
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Klaszterek:", length(unique(x$clustering)), "\n")
  cat("Megfigyelések:", length(x$clustering), "\n")
  
  if (!is.null(x$silinfo$avg.width)) {
    cat(
      "Átlagos sziluett:",
      x$silinfo$avg.width,
      "\n"
    )
  }
  
  if (!is.null(x$call)) print(x$call)
}

# 6. Kifejezetten validálási eredmények keresése

cat("\n--- VALIDÁLÁSI ÉS STABILITÁSI OBJEKTUMOK ---\n")

valid_nevek_618 <- grep(
  "sil|stabil|boot|valid|gap|cophen|jaccard",
  nevek_618,
  ignore.case = TRUE,
  value = TRUE
)

print(head(valid_nevek_618, 100))

# 7. A potenciális bemeneti adatállományok
# oszlopneveinek áttekintése

cat("\n--- LEHETSÉGES BEMENETI ADATOK ---\n")

adat_jeloltek_618 <- objektum_info_618 |>
  filter(
    !is.na(sor),
    sor >= 100,
    sor <= 300
  ) |>
  arrange(desc(oszlop))

for (nm in head(adat_jeloltek_618$objektum, 12)) {
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\n", nm, ":\n", sep = "")
  print(head(colnames(x), 25))
}

# 8. Mentés

saveRDS(
  list(
    objektumok = objektum_info_618,
    hierarchikus = hc_nevek_618,
    pam = pam_nevek_618,
    validalas = valid_nevek_618,
    adatjeloltek = adat_jeloltek_618
  ),
  "IDEAL_A_modell_modszertan_618.rds"
)















# 619. R-lépés – Teljes, javított változat

library(dplyr)

cat("\n--- BEMENETI MÁTRIXOK ---\n")

for (nm in c(
  "X_fix_564", "X_564", "X",
  "standard_adat_588",
  "cluster_A", "cluster_B", "tav"
)) {
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Osztály:", paste(class(x), collapse = "/"), "\n")
  
  if (is.matrix(x) || is.data.frame(x)) {
    cat("Méret:", nrow(x), "x", ncol(x), "\n")
    print(colnames(x))
    cat("Első sorazonosítók:\n")
    print(head(rownames(x), 5))
  } else if (inherits(x, "dist")) {
    cat("Távolság:", attr(x, "method"), "\n")
    cat("Megfigyelések:", attr(x, "Size"), "\n")
  }
}

# 2. Modellobjektumok felépítése

cat("\n--- MODELLGYŰJTEMÉNYEK ---\n")

for (nm in c(
  "modellek_570", "modellek_574",
  "modellek_fix_576", "modellek_577"
)) {
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Elemek nevei:\n")
  print(names(x))
  
  if (is.list(x)) {
    print(
      data.frame(
        elem = if (is.null(names(x)))
          as.character(seq_along(x)) else names(x),
        osztaly = vapply(
          x,
          function(z) paste(class(z), collapse = "/"),
          character(1)
        ),
        hossz = vapply(x, length, integer(1))
      ),
      row.names = FALSE
    )
  }
}

# 3. A korábban számított validálási táblák

cat("\n--- SZILUETT ÉS STABILITÁS ---\n")

for (nm in c(
  "silhouette_559",
  "ossz_silhouette_559",
  "klaszter_stabilitas_ossz_573",
  "stabilitas_ossz_572",
  "hideg_stabilitas_581",
  "sziluett_klaszter_587"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Méret:", nrow(x), "x", ncol(x), "\n")
  print(as.data.frame(head(x, 15)), row.names = FALSE)
}

# 4. Megnézzük, hogy a 145 elemű Ward-objektumok
# ténylegesen ugyanazt a felosztást adják-e,
# mint a klaszterek_582 A4 változója.

cat("\n--- A4 BESOROLÁS ÉS WARD EGYEZÉSE ---\n")

for (nm in c("ward", "ward_fix_564")) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  hc <- get(nm, envir = .GlobalEnv)
  if (!inherits(hc, "hclust")) next
  
  c4 <- cutree(hc, k = 4)
  cimkek <- names(c4)
  
  # Csak valódi, egyértelmű homeid azonosító
  # esetén hasonlítunk össze.
  if (
    is.null(cimkek) ||
    !all(grepl("^home[0-9]+$", cimkek))
  ) {
    cat(
      nm,
      ": a klasztertagság nem kapcsolható",
      "biztonságosan a homeid-hez.\n"
    )
    next
  }
  
  uj <- data.frame(
    homeid = cimkek,
    uj_klaszter = as.integer(c4)
  )
  
  regi <- klaszterek_582 |>
    transmute(
      homeid = as.character(homeid),
      A4 = as.character(A4)
    )
  
  d <- inner_join(regi, uj, by = "homeid")
  
  if (nrow(d) != 145) {
    cat(nm, ": csak", nrow(d),
        "háztartás illeszthető.\n")
    next
  }
  
  tab <- table(d$A4, d$uj_klaszter)
  
  cat("\n", nm, ":\n", sep = "")
  print(tab)
  
  egyezik <- all(rowSums(tab > 0) == 1) &&
    all(colSums(tab > 0) == 1)
  
  cat(
    "Azonos négyklaszteres felosztás:",
    egyezik, "\n"
  )
}

# 5. A 145 háztartásos A modellhez
# kapcsolódó további változónevek

cat("\n--- EGYÉB RELEVÁNS OBJEKTUMOK ---\n")

print(
  grep(
    "^(X_|tav|gaz_tel_modellek|gaz_modellek|standardizalas)",
    ls(envir = .GlobalEnv),
    value = TRUE
  )
)



# 620. R-lépés
# Az A4 klaszterezés pontos eredetének ellenőrzése

library(dplyr)

# 1. A későbbi bemeneti mátrixok

for (nm in c("X_fix_576", "X_lista_570")) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\n---", nm, "---\n")
  
  if (is.matrix(x) || is.data.frame(x)) {
    cat("Méret:", nrow(x), "x", ncol(x), "\n")
    print(colnames(x))
    print(head(rownames(x), 5))
  }
  
  if (is.list(x) && !is.data.frame(x)) {
    print(names(x))
    
    for (i in seq_along(x)) {
      z <- x[[i]]
      
      cat(
        if (is.null(names(x))) i else names(x)[i],
        ":",
        paste(class(z), collapse = "/"),
        "| méret:",
        paste(dim(z), collapse = " x "),
        "\n"
      )
      
      if (is.matrix(z) || is.data.frame(z)) {
        print(colnames(z))
        print(head(rownames(z), 3))
      }
    }
  }
}

# 2. Az A modell tárolt eredményei

for (nm in c(
  "modellek_570",
  "modellek_574",
  "modellek_fix_576"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (is.null(x$A)) next
  
  cat("\n---", nm, "$A ---\n")
  
  a <- x$A
  
  cat("Osztály:", paste(class(a), collapse = "/"), "\n")
  cat("Elemek nevei:\n")
  print(names(a))
  
  for (i in seq_along(a)) {
    
    z <- a[[i]]
    
    cat(
      "\nElem:",
      if (is.null(names(a))) i else names(a)[i],
      "\nOsztály:",
      paste(class(z), collapse = "/"),
      "\nHossz:", length(z), "\n"
    )
    
    if (inherits(z, "hclust")) {
      
      cat("Módszer:", z$method, "\n")
      cat("Távolság:", z$dist.method, "\n")
      cat("Háztartások:", length(z$order), "\n")
      
      c4 <- cutree(z, k = 4)
      
      if (
        length(c4) == 145 &&
        !is.null(names(c4)) &&
        all(grepl("^home[0-9]+$", names(c4)))
      ) {
        
        uj <- data.frame(
          homeid = names(c4),
          uj = as.integer(c4)
        )
        
        regi <- klaszterek_582 |>
          transmute(
            homeid = as.character(homeid),
            A4 = as.character(A4)
          )
        
        d <- inner_join(regi, uj, by = "homeid")
        
        if (nrow(d) == 145) {
          
          tab <- table(d$A4, d$uj)
          print(tab)
          
          egyezes <- all(rowSums(tab > 0) == 1) &&
            all(colSums(tab > 0) == 1)
          
          cat(
            "A jelenlegi A4-gyel azonos felosztás:",
            egyezes, "\n"
          )
        }
        
      } else {
        cat("Azonosítók:", head(names(c4), 5), "\n")
      }
      
    } else if (is.list(z)) {
      cat("Belső elemek nevei:\n")
      print(head(names(z), 15))
    } else if (is.matrix(z) || is.data.frame(z)) {
      cat("Méret:", nrow(z), "x", ncol(z), "\n")
      print(head(colnames(z), 15))
    }
  }
}

# 3. A standardizálás korábban mentett adatai

if (exists("standardizalas_564")) {
  cat("\n--- STANDARDIZÁLÁS ---\n")
  print(
    as.data.frame(standardizalas_564),
    row.names = FALSE
  )
}

# 4. Egyéb korábbi sziluettösszefoglaló

if (exists("silhouette_results")) {
  cat("\n--- KORÁBBI SZILUETTÖSSZEFOGLALÓ ---\n")
  print(
    as.data.frame(silhouette_results),
    row.names = FALSE
  )
}




# 621. R-lépés
# Az eredeti A modell módszertani ellenőrzése

library(dplyr)

stopifnot(
  exists("X_lista_570"),
  exists("modellek_570"),
  exists("klaszterek_582"),
  requireNamespace("cluster", quietly = TRUE)
)

# 1. Az eredeti A modell objektumai

X_A_621 <- X_lista_570$A
modell_A_621 <- modellek_570$A
ward_A_621 <- modell_A_621$ward
tav_A_621 <- modell_A_621$tav

stopifnot(
  nrow(X_A_621) == 145,
  inherits(ward_A_621, "hclust"),
  inherits(tav_A_621, "dist"),
  length(ward_A_621$order) == 145,
  identical(rownames(X_A_621), attr(tav_A_621, "Labels"))
)

# 2. Az eredeti mátrix skálázásának vizsgálata

cat("\n--- A MODELL BEMENETI VÁLTOZÓI ---\n")

skala_621 <- data.frame(
  valtozo = colnames(X_A_621),
  atlag = round(colMeans(X_A_621), 5),
  szoras = round(apply(X_A_621, 2, sd), 5),
  minimum = round(apply(X_A_621, 2, min), 5),
  maximum = round(apply(X_A_621, 2, max), 5)
)

print(skala_621, row.names = FALSE)

# 3. A távolságmátrix valóban
# ebből a bemeneti mátrixból készült-e?

uj_tav_621 <- dist(X_A_621, method = "euclidean")

tav_elteres_621 <- max(abs(
  as.vector(tav_A_621) -
    as.vector(uj_tav_621)
))

cat("\n--- TÁVOLSÁGMÁTRIX ELLENŐRZÉSE ---\n")
cat("Legnagyobb abszolút eltérés:",
    tav_elteres_621, "\n")

cat(
  "Közvetlen egyezés:",
  isTRUE(all.equal(
    as.vector(tav_A_621),
    as.vector(uj_tav_621),
    tolerance = 1e-8
  )),
  "\n"
)

# 4. A jelenlegi A3 és A4 besorolás
# visszaellenőrzése az eredeti modellből

cat("\n--- BESOROLÁSOK ELLENŐRZÉSE ---\n")

for (k in c(3, 4)) {
  
  uj <- cutree(ward_A_621, k = k)
  
  regi <- klaszterek_582[[
    paste0("A", k)
  ]]
  
  names(regi) <- as.character(klaszterek_582$homeid)
  
  d <- data.frame(
    homeid = names(uj),
    uj = as.character(uj),
    regi = as.character(regi[names(uj)])
  )
  
  cat("\nKlaszterszám:", k, "\n")
  print(table(d$regi, d$uj))
  
  cat(
    "Pontosan azonos besorolás:",
    all(!is.na(d$regi) & d$regi == d$uj),
    "\n"
  )
}

# 5. Sziluettértékek k = 2, 3, 4, 5 mellett

sziluett_621 <- bind_rows(
  lapply(2:5, function(k) {
    
    cs <- cutree(ward_A_621, k = k)
    
    s <- cluster::silhouette(
      cs, tav_A_621
    )
    
    data.frame(
      k = k,
      atlag_sziluett = mean(s[, "sil_width"]),
      negativ_db = sum(s[, "sil_width"] < 0),
      legkisebb_klaszter = min(table(cs)),
      meretek = paste(
        as.integer(table(cs)),
        collapse = ", "
      )
    )
  })
)

cat("\n--- AZ A MODELL SZILUETTJE ---\n")

print(
  as.data.frame(sziluett_621),
  row.names = FALSE
)

# 6. Klaszterenkénti sziluett:
# külön a 3 és 4 klaszteres változatra

sziluett_reszlet_621 <- bind_rows(
  lapply(c(3, 4), function(k) {
    
    cs <- cutree(ward_A_621, k = k)
    s <- cluster::silhouette(cs, tav_A_621)
    
    data.frame(
      k = k,
      klaszter = as.integer(cs),
      sziluett = s[, "sil_width"]
    ) |>
      group_by(k, klaszter) |>
      summarise(
        n = n(),
        atlag = round(mean(sziluett), 4),
        median = round(median(sziluett), 4),
        negativ_db = sum(sziluett < 0),
        gyenge_025_pct = round(
          100 * mean(sziluett < 0.25), 1
        ),
        .groups = "drop"
      )
  })
)

cat("\n--- KLASZTERENKÉNTI SZILUETT ---\n")

print(
  as.data.frame(sziluett_reszlet_621),
  row.names = FALSE
)

# 7. Korábbi stabilitási eredmények
# Csak az A modellre

cat("\n--- JACCARD-STABILITÁS ---\n")

if (exists("klaszter_stabilitas_ossz_573")) {
  print(
    as.data.frame(
      klaszter_stabilitas_ossz_573 |>
        filter(modell == "A", k %in% c(3, 4))
    ),
    row.names = FALSE
  )
}

cat("\n--- ARI-STABILITÁS ---\n")

if (exists("stabilitas_ossz_572")) {
  print(
    as.data.frame(
      stabilitas_ossz_572 |>
        filter(modell == "A", k %in% c(3, 4))
    ),
    row.names = FALSE
  )
}

# 8. Mentés

saveRDS(
  list(
    skala = skala_621,
    tavolsag_elteres = tav_elteres_621,
    sziluett = sziluett_621,
    klaszter_sziluett = sziluett_reszlet_621
  ),
  "IDEAL_A_modell_eredeti_validalas_621.rds"
)




# 622. R-lépés
# Az A modell súlyozásának és
# az A2–A4 felbontásnak az ellenőrzése

library(dplyr)

stopifnot(
  exists("X_lista_570"),
  exists("standard_adat_588"),
  exists("klaszterek_582")
)

X_622 <- X_lista_570$A

villany_622 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas"
)

gaz_622 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "gaz_hetvegi_kulonbseg_arany"
)

valtozok_622 <- c(villany_622, gaz_622)

stopifnot(
  identical(colnames(X_622), valtozok_622)
)

# 1. Az eredeti, mértékegységes
# fogyasztási változók sorrendbe rendezése

eredeti_622 <- standard_adat_588 |>
  select(homeid, all_of(valtozok_622))

stopifnot(
  !anyDuplicated(eredeti_622$homeid),
  setequal(
    as.character(eredeti_622$homeid),
    rownames(X_622)
  )
)

eredeti_622 <- eredeti_622[
  match(
    rownames(X_622),
    as.character(eredeti_622$homeid)
  ),
]

nyers_622 <- as.matrix(
  eredeti_622[, valtozok_622]
)

storage.mode(nyers_622) <- "double"

stopifnot(all(is.finite(nyers_622)))

# 2. Rekonstrukció:
# csoportonként 50–50% összvariancia-súly

rekonstruált_622 <- scale(nyers_622)

rekonstruált_622[, villany_622] <-
  rekonstruált_622[, villany_622] /
  sqrt(2 * length(villany_622))

rekonstruált_622[, gaz_622] <-
  rekonstruált_622[, gaz_622] /
  sqrt(2 * length(gaz_622))

elteres_622 <- abs(
  rekonstruált_622 - X_622
)

cat("\n--- STANDARDIZÁLÁS ELLENŐRZÉSE ---\n")

print(data.frame(
  maximum_elteres = max(elteres_622),
  atlagos_elteres = mean(elteres_622),
  pontosan_rekonstrualhato =
    max(elteres_622) < 1e-8
))

cat("\n--- VÁLTOZÓCSOPORTOK VARIANCIASÚLYA ---\n")

print(data.frame(
  csoport = c("Villamos energia", "Gáz"),
  osszesitett_variancia = c(
    sum(apply(X_622[, villany_622], 2, var)),
    sum(apply(X_622[, gaz_622], 2, var))
  )
))

# 3. Az A2 és A4 nyers fogyasztási profiljai

adat_622 <- eredeti_622 |>
  left_join(
    klaszterek_582 |>
      select(homeid, A4),
    by = "homeid"
  ) |>
  filter(A4 %in% c(2, 4))

profil_622 <- bind_rows(
  lapply(valtozok_622, function(v) {
    
    adat_622 |>
      group_by(A4) |>
      summarise(
        valtozo = v,
        n = sum(!is.na(.data[[v]])),
        atlag = mean(.data[[v]], na.rm = TRUE),
        median = median(.data[[v]], na.rm = TRUE),
        q25 = unname(quantile(
          .data[[v]], .25, na.rm = TRUE
        )),
        q75 = unname(quantile(
          .data[[v]], .75, na.rm = TRUE
        )),
        .groups = "drop"
      )
  })
) |>
  mutate(
    across(
      c(atlag, median, q25, q75),
      ~ round(.x, 3)
    )
  ) |>
  select(
    valtozo, A4, n,
    atlag, median, q25, q75
  ) |>
  arrange(
    match(valtozo, valtozok_622),
    A4
  )

cat("\n--- A2 ÉS A4 FOGYASZTÁSI KÜLÖNBSÉGEI ---\n")

print(
  as.data.frame(profil_622),
  row.names = FALSE
)

# 4. Mentés

saveRDS(
  list(
    skala_elteres = elteres_622,
    profil = profil_622
  ),
  "IDEAL_A_modell_felbontas_622.rds"
)




# 623. R-lépés
# Az A2–A4 hétvégi gázfogyasztási különbségének
# robusztussága és eredeti adatforrása

library(dplyr)

stopifnot(
  exists("X_lista_570"),
  exists("klaszterek_582")
)

# 1. A klaszterezéshez ténylegesen
# használt, súlyozott változóértékek

X_623 <- X_lista_570$A

adat_623 <- as.data.frame(X_623) |>
  mutate(
    homeid = rownames(X_623)
  ) |>
  left_join(
    klaszterek_582 |>
      select(homeid, A4),
    by = "homeid"
  ) |>
  filter(A4 %in% c(2, 4))

stopifnot(
  nrow(adat_623) == 40,
  !anyNA(adat_623$A4)
)

# 2. A hétvégi gázmutató eloszlása
# a két klaszterben

cat("\n--- HÉTVÉGI GÁZMUTATÓ ELOSZLÁSA ---\n")

eloszlas_623 <- adat_623 |>
  group_by(A4) |>
  summarise(
    n = n(),
    minimum = min(gaz_hetvegi_kulonbseg_arany),
    q10 = unname(quantile(
      gaz_hetvegi_kulonbseg_arany, 0.10
    )),
    q25 = unname(quantile(
      gaz_hetvegi_kulonbseg_arany, 0.25
    )),
    median = median(gaz_hetvegi_kulonbseg_arany),
    q75 = unname(quantile(
      gaz_hetvegi_kulonbseg_arany, 0.75
    )),
    q90 = unname(quantile(
      gaz_hetvegi_kulonbseg_arany, 0.90
    )),
    maximum = max(gaz_hetvegi_kulonbseg_arany),
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 3)
    )
  )

print(
  as.data.frame(eloszlas_623),
  row.names = FALSE
)

# 3. Az A4 mind a 11 háztartásának
# egyedi hétvégi gázmutatója

cat("\n--- AZ A4 KLASZTER 11 HÁZTARTÁSA ---\n")

print(
  as.data.frame(
    adat_623 |>
      filter(A4 == 4) |>
      select(
        homeid,
        gaz_hetvegi_kulonbseg_arany,
        gaz_5C_kWh,
        gaz_hofok_erzekenyseg,
        hetvegi_kulonbseg_arany
      ) |>
      arrange(
        desc(gaz_hetvegi_kulonbseg_arany)
      ) |>
      mutate(
        across(
          where(is.numeric),
          ~ round(.x, 3)
        )
      )
  ),
  row.names = FALSE
)

# 4. Az eredeti hétvégi gázmutató
# lehetséges forrásainak keresése

cat("\n--- EREDETI GÁZMUTATÓ FORRÁSAI ---\n")

objektumnevek_623 <- ls(
  envir = .GlobalEnv
)

talalatok_623 <- lapply(
  objektumnevek_623,
  function(nm) {
    
    x <- get(nm, envir = .GlobalEnv)
    
    if (!is.data.frame(x)) return(NULL)
    
    oszlopok <- grep(
      "gaz.*hetveg|gas.*weekend|weekend.*gas",
      names(x),
      ignore.case = TRUE,
      value = TRUE
    )
    
    if (length(oszlopok) == 0) return(NULL)
    
    data.frame(
      objektum = nm,
      sor = nrow(x),
      valtozok = paste(
        oszlopok,
        collapse = ", "
      )
    )
  }
)

forrasok_623 <- bind_rows(
  talalatok_623
) |>
  arrange(objektum)

print(
  as.data.frame(
    forrasok_623
  ),
  row.names = FALSE
)

# 5. Kapcsolódó korábbi gázmodellek
# szerkezetének ellenőrzése

for (nm in c(
  "gaz_modellek_554",
  "gaz_tel_modellek_561"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\n---", nm, "---\n")
  print(names(x))
  print(
    as.data.frame(head(x, 3)),
    row.names = FALSE
  )
}


# 624. R-lépés
# A2 és A4: eredeti és téli hétvégi gázmutatók

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("kozos_adat_570"),
  exists("gaz_tel_modellek_561")
)

# 1. Az adatforrások ellenőrzése

cat("\n--- EREDETI ADATFORRÁSOK ---\n")
print(names(kozos_adat_570))
print(names(gaz_tel_modellek_561))

# 2. A két klaszter adatainak összekapcsolása

alap_624 <- klaszterek_582 |>
  mutate(homeid = as.character(homeid)) |>
  filter(A4 %in% c(2, 4)) |>
  select(homeid, A4)

eredeti_624 <- kozos_adat_570 |>
  mutate(homeid = as.character(homeid)) |>
  select(
    homeid,
    eredeti_hetvege = gaz_hetvegi_kulonbseg_arany,
    eredeti_gaz_5C = gaz_5C_kWh
  )

teli_624 <- gaz_tel_modellek_561 |>
  mutate(homeid = as.character(homeid)) |>
  select(
    homeid,
    napok_tel,
    hetvege_tel_pct,
    gaz_5C_tel,
    hofok_tel
  )

stopifnot(
  !anyDuplicated(eredeti_624$homeid),
  !anyDuplicated(teli_624$homeid)
)

adat_624 <- alap_624 |>
  left_join(eredeti_624, by = "homeid") |>
  left_join(teli_624, by = "homeid")

stopifnot(nrow(adat_624) == 40)

# 3. Biztonságos összefoglaló függvény

median_624 <- function(x) {
  if (all(is.na(x))) NA_real_
  else median(x, na.rm = TRUE)
}

# 4. Klaszterenkénti összehasonlítás

ossz_624 <- adat_624 |>
  group_by(A4) |>
  summarise(
    n = n(),
    
    n_eredeti = sum(!is.na(eredeti_hetvege)),
    eredeti_median = median_624(eredeti_hetvege),
    eredeti_pozitiv_db =
      sum(eredeti_hetvege > 0, na.rm = TRUE),
    
    n_teli = sum(!is.na(hetvege_tel_pct)),
    teli_median_pct = median_624(hetvege_tel_pct),
    teli_pozitiv_db =
      sum(hetvege_tel_pct > 0, na.rm = TRUE),
    
    napok_tel_median = median_624(napok_tel),
    gaz_5C_tel_median = median_624(gaz_5C_tel),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric) &
        !any_of(c(
          "A4", "n", "n_eredeti",
          "eredeti_pozitiv_db",
          "n_teli", "teli_pozitiv_db"
        )),
      ~ round(.x, 3)
    )
  )

cat("\n--- A2 ÉS A4 ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(ossz_624),
  row.names = FALSE
)

# 5. A4: egyedi téli értékek,
# hogy lássuk, mennyire következetes a mintázat

cat("\n--- A4: 11 HÁZTARTÁS TÉLI ADATAI ---\n")

print(
  as.data.frame(
    adat_624 |>
      filter(A4 == 4) |>
      arrange(desc(hetvege_tel_pct))
  ),
  row.names = FALSE
)

# 6. Az eredeti és téli mutató kapcsolata

cat("\n--- EREDETI ÉS TÉLI MUTATÓ KAPCSOLATA ---\n")

parok_624 <- adat_624 |>
  filter(
    !is.na(eredeti_hetvege),
    !is.na(hetvege_tel_pct)
  )

cat("Összehasonlítható háztartások:",
    nrow(parok_624), "\n")

if (nrow(parok_624) >= 3) {
  print(
    cor.test(
      parok_624$eredeti_hetvege,
      parok_624$hetvege_tel_pct,
      method = "spearman",
      exact = FALSE
    )
  )
}

# 7. Mentés

saveRDS(
  list(
    adat = adat_624,
    osszefoglalo = ossz_624
  ),
  "IDEAL_A2_A4_hetvegi_gaz_624.rds"
)




# 625. R-lépés
# Az A2–A4 hétvégi gázmutató adatminőségi ellenőrzése

library(dplyr)

forrasok_625 <- c(
  "gaz_modell_adat_554",
  "gaz_diagnosztika_578",
  "gaz_lefedettseg_579",
  "gaz_tel_modellek_561",
  "kozos_adat_570"
)

# 1. A forrásadatok szerkezete

cat("\n--- GÁZFOGYASZTÁSI ADATFORRÁSOK ---\n")

for (nm in forrasok_625) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\nOBJEKTUM:", nm, "\n")
  cat("Méret:", nrow(x), "x", ncol(x), "\n")
  print(names(x))
}

# 2. A diagnosztikai és lefedettségi adatok
# összekapcsolása az A2 és A4 klaszterekkel

klaszter_625 <- klaszterek_582 |>
  mutate(homeid = as.character(homeid)) |>
  filter(A4 %in% c(2, 4)) |>
  select(homeid, A4)

for (nm in c(
  "gaz_diagnosztika_578",
  "gaz_lefedettseg_579"
)) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!"homeid" %in% names(x)) next
  
  x <- x |>
    mutate(homeid = as.character(homeid)) |>
    semi_join(klaszter_625, by = "homeid") |>
    left_join(klaszter_625, by = "homeid")
  
  cat("\n---", nm, ": KLASZTERENKÉNT ---\n")
  
  print(
    x |>
      group_by(A4) |>
      summarise(
        haztartasok = n(),
        across(
          where(is.numeric) &
            !any_of("A4"),
          ~ round(median(.x, na.rm = TRUE), 3)
        ),
        .groups = "drop"
      ),
    width = Inf
  )
  
  cat("\nA4: EGYEDI DIAGNOSZTIKAI ADATOK\n")
  
  print(
    as.data.frame(
      x |>
        filter(A4 == 4)
    ),
    row.names = FALSE
  )
}

# 3. Téli megfigyelési napok és
# hétvégi százalékos eltérések kapcsolata

adat_625 <- adat_624 |>
  mutate(
    pozitiv_hetvege = hetvege_tel_pct > 0
  )

cat("\n--- MEGFIGYELÉSI NAPOK ÉS HÉTVÉGI ELTÉRÉS ---\n")

print(
  as.data.frame(
    adat_625 |>
      group_by(A4) |>
      summarise(
        n = n(),
        napok_min = min(napok_tel, na.rm = TRUE),
        napok_median = median(napok_tel, na.rm = TRUE),
        napok_max = max(napok_tel, na.rm = TRUE),
        n_60_nap_alatt = sum(napok_tel < 60, na.rm = TRUE),
        hetvege_median_pct =
          median(hetvege_tel_pct, na.rm = TRUE),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

cat("\n--- A4: HÁZTARTÁSOK 60 NAP ALATT ---\n")

print(
  as.data.frame(
    adat_625 |>
      filter(A4 == 4, napok_tel < 60) |>
      select(
        homeid,
        napok_tel,
        hetvege_tel_pct,
        gaz_5C_tel
      )
  ),
  row.names = FALSE
)








# 626. R-lépés
# A2 és A4: hétvégi gázkülönbség
# közvetlen fogyasztási adatok és minőségi szűrés alapján

library(dplyr)

stopifnot(
  exists("gaz_lefedettseg_579"),
  exists("klaszterek_582")
)

# 1. Adatok összekapcsolása

adat_626 <- gaz_lefedettseg_579 |>
  select(
    -any_of("A4_klaszter")
  ) |>
  left_join(
    klaszterek_582 |>
      select(homeid, A4),
    by = "homeid"
  ) |>
  filter(A4 %in% c(2, 4)) |>
  mutate(
    # Nyers, megfigyelt napi átlagokból
    # számított hétvégi százalékos különbség
    nyers_hetvege_pct = if_else(
      !is.na(atlag_hetkoznapi_kWh) &
        atlag_hetkoznapi_kWh > 0,
      100 * (
        atlag_hetvegi_kWh /
          atlag_hetkoznapi_kWh - 1
      ),
      NA_real_
    ),
    
    jo_lefedettseg =
      osszes_nap >= 60 &
      hetvegi_lefedettseg_pct >= 75 &
      hetkoznapi_lefedettseg_pct >= 75
  )

stopifnot(nrow(adat_626) == 40)

# 2. Eredeti mutató és közvetlenül
# számított százalékos eltérés összevetése

cat("\n--- KÉT HÉTVÉGI MUTATÓ ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(
    adat_626 |>
      group_by(A4) |>
      summarise(
        n = n(),
        eredeti_median_pct =
          median(gaz_hetvegi_kulonbseg_arany),
        nyers_median_pct =
          median(nyers_hetvege_pct, na.rm = TRUE),
        n_nyers_pozitiv =
          sum(nyers_hetvege_pct > 0, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        across(
          ends_with("_pct"),
          ~ round(.x, 2)
        )
      )
  ),
  row.names = FALSE
)

# 3. Minőségi szűrés hatása

cat("\n--- SZIGORÚBB MINŐSÉGI SZŰRÉS ---\n")

print(
  as.data.frame(
    adat_626 |>
      group_by(A4) |>
      summarise(
        teljes_n = n(),
        megfelelo_n = sum(jo_lefedettseg),
        kiesok = paste(
          homeid[!jo_lefedettseg],
          collapse = ", "
        ),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 4. Csak megfelelő lefedettségű
# háztartások fogyasztási eltérései

cat("\n--- SZŰRT HÉTVÉGI KÜLÖNBSÉGEK ---\n")

eredmeny_626 <- adat_626 |>
  filter(jo_lefedettseg) |>
  group_by(A4) |>
  summarise(
    n = n(),
    eredeti_median_pct =
      median(gaz_hetvegi_kulonbseg_arany),
    
    nyers_median_pct =
      median(nyers_hetvege_pct, na.rm = TRUE),
    
    nyers_q25 = unname(
      quantile(nyers_hetvege_pct, .25, na.rm = TRUE)
    ),
    
    nyers_q75 = unname(
      quantile(nyers_hetvege_pct, .75, na.rm = TRUE)
    ),
    
    n_pozitiv =
      sum(nyers_hetvege_pct > 0, na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        eredeti_median_pct,
        nyers_median_pct,
        nyers_q25,
        nyers_q75
      ),
      ~ round(.x, 2)
    )
  )

print(
  as.data.frame(eredmeny_626),
  row.names = FALSE
)

# 5. Az A4 klaszter egyedi ellenőrzése

cat("\n--- A4: EGYEDI ELLENŐRZÉS ---\n")

print(
  as.data.frame(
    adat_626 |>
      filter(A4 == 4) |>
      transmute(
        homeid,
        osszes_nap,
        hetvegi_lefedettseg_pct =
          round(hetvegi_lefedettseg_pct, 1),
        hetkoznapi_lefedettseg_pct =
          round(hetkoznapi_lefedettseg_pct, 1),
        eredeti_pct =
          round(gaz_hetvegi_kulonbseg_arany, 2),
        nyers_pct =
          round(nyers_hetvege_pct, 2),
        jo_lefedettseg
      ) |>
      arrange(desc(nyers_pct))
  ),
  row.names = FALSE
)

saveRDS(
  list(
    adat = adat_626,
    szurt_eredmeny = eredmeny_626
  ),
  "IDEAL_A_hetvegi_robusztussag_626.rds"
)






# 627. R-lépés
# A1–A4: teljes fogyasztási és hőmérsékleti profil
# Eredeti mértékegységű adatokból

library(dplyr)
library(tidyr)

stopifnot(
  exists("klaszterek_582"),
  exists("kozos_adat_570"),
  exists("gaz_lefedettseg_579")
)

# 1. A változók külön csoportosítása

villany_627 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas"
)

gaz_627 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "gaz_hetvegi_kulonbseg_arany"
)

belteri_627 <- c(
  "belteri_hom_C",
  "belteri_para_pct"
)

valtozok_627 <- c(
  villany_627,
  gaz_627,
  belteri_627
)

stopifnot(
  all(valtozok_627 %in% names(kozos_adat_570))
)

# 2. A 145 háztartás adatainak összekapcsolása

fogyasztas_627 <- kozos_adat_570 |>
  mutate(homeid = as.character(homeid)) |>
  select(homeid, all_of(valtozok_627))

lefedettseg_627 <- gaz_lefedettseg_579 |>
  mutate(homeid = as.character(homeid)) |>
  select(
    homeid,
    osszes_nap,
    hetvegi_lefedettseg_pct,
    hetkoznapi_lefedettseg_pct
  )

stopifnot(
  !anyDuplicated(fogyasztas_627$homeid),
  !anyDuplicated(lefedettseg_627$homeid)
)

adat_627 <- klaszterek_582 |>
  mutate(homeid = as.character(homeid)) |>
  select(homeid, A4) |>
  left_join(fogyasztas_627, by = "homeid") |>
  left_join(lefedettseg_627, by = "homeid")

stopifnot(
  nrow(adat_627) == 145,
  !anyDuplicated(adat_627$homeid),
  !anyNA(adat_627$A4)
)

# 3. Biztonságos összesítő függvények

med_627 <- function(x) {
  if (all(is.na(x))) NA_real_
  else median(x, na.rm = TRUE)
}

kv_627 <- function(x, p) {
  if (all(is.na(x))) NA_real_
  else unname(quantile(x, p, na.rm = TRUE))
}

# 4. Változónkénti fogyasztási profilok

profil_627 <- adat_627 |>
  pivot_longer(
    cols = all_of(valtozok_627),
    names_to = "valtozo",
    values_to = "ertek"
  ) |>
  mutate(
    csoport = case_when(
      valtozo %in% villany_627 ~ "Villamosenergia",
      valtozo %in% gaz_627 ~ "Gázfogyasztás",
      TRUE ~ "Beltéri környezet"
    )
  ) |>
  group_by(A4, csoport, valtozo) |>
  summarise(
    n_ervenyes = sum(!is.na(ertek)),
    median = med_627(ertek),
    q25 = kv_627(ertek, .25),
    q75 = kv_627(ertek, .75),
    atlag = if (all(is.na(ertek)))
      NA_real_ else mean(ertek, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(median, q25, q75, atlag),
      ~ round(.x, 3)
    )
  ) |>
  arrange(
    match(csoport, c(
      "Villamosenergia",
      "Gázfogyasztás",
      "Beltéri környezet"
    )),
    match(valtozo, valtozok_627),
    A4
  )

# 5. Külön táblázatok a három változócsoportra

for (cs in c(
  "Villamosenergia",
  "Gázfogyasztás",
  "Beltéri környezet"
)) {
  
  cat("\n====================================\n")
  cat(cs, "\n")
  cat("====================================\n")
  
  print(
    as.data.frame(
      profil_627 |>
        filter(csoport == cs) |>
        select(
          valtozo, A4,
          n_ervenyes, median, q25, q75, atlag
        )
    ),
    row.names = FALSE
  )
}

# 6. A mérési lefedettség összefoglalása

minoseg_627 <- adat_627 |>
  group_by(A4) |>
  summarise(
    haztartasok = n(),
    n_nap = sum(!is.na(osszes_nap)),
    napok_median = med_627(osszes_nap),
    hetvegi_lefedettseg_median =
      med_627(hetvegi_lefedettseg_pct),
    hetkoznapi_lefedettseg_median =
      med_627(hetkoznapi_lefedettseg_pct),
    
    n_jo_lefedettseg = sum(
      osszes_nap >= 60 &
        hetvegi_lefedettseg_pct >= 75 &
        hetkoznapi_lefedettseg_pct >= 75,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        napok_median,
        hetvegi_lefedettseg_median,
        hetkoznapi_lefedettseg_median
      ),
      ~ round(.x, 2)
    )
  )

cat("\n--- ADATMINŐSÉG A NÉGY KLASZTERBEN ---\n")

print(
  as.data.frame(minoseg_627),
  row.names = FALSE
)

# 7. Eredmények mentése

write.csv(
  profil_627,
  "IDEAL_A4_teljes_fogyasztasi_profil_627.csv",
  row.names = FALSE
)

saveRDS(
  list(
    adat = adat_627,
    profil = profil_627,
    minoseg = minoseg_627
  ),
  "IDEAL_A4_teljes_fogyasztasi_profil_627.rds"
)




# 628. R-lépés
# Beltéri hőmérséklet és energiasérülékenység
# Kizárólag az A modell négy klaszterében

library(dplyr)
library(ggplot2)

stopifnot(
  exists("adat_627"),
  exists("indexek_612")
)

# 1. Hőmérsékleti és kérdőíves adatok

adat_628 <- adat_627 |>
  select(
    homeid,
    A4,
    belteri_hom_C,
    belteri_para_pct,
    osszes_nap,
    hetvegi_lefedettseg_pct,
    hetkoznapi_lefedettseg_pct
  ) |>
  left_join(
    indexek_612 |>
      transmute(
        homeid = as.character(homeid),
        anyagi_index,
        energia_index
      ),
    by = "homeid"
  ) |>
  mutate(
    hom_18_alatt = belteri_hom_C < 18,
    
    jo_gazlefedettseg =
      osszes_nap >= 60 &
      hetvegi_lefedettseg_pct >= 75 &
      hetkoznapi_lefedettseg_pct >= 75
  )

stopifnot(
  nrow(adat_628) == 145,
  !anyDuplicated(adat_628$homeid)
)

# 2. Hőmérsékleti és sérülékenységi profil

profil_628 <- adat_628 |>
  group_by(A4) |>
  summarise(
    n = n(),
    
    n_homerseklet =
      sum(!is.na(belteri_hom_C)),
    
    homerseklet_median =
      median(belteri_hom_C, na.rm = TRUE),
    
    hom_18_alatt_db =
      sum(hom_18_alatt, na.rm = TRUE),
    
    hom_18_alatt_pct =
      100 * hom_18_alatt_db / n_homerseklet,
    
    n_energiaindex =
      sum(!is.na(energia_index)),
    
    n_hom_es_index =
      sum(
        !is.na(belteri_hom_C) &
          !is.na(energia_index)
      ),
    
    n_hideg_es_energiagond =
      sum(
        hom_18_alatt &
          energia_index > 0,
        na.rm = TRUE
      ),
    
    hom_18_alatt_jo_lefedettseg =
      sum(
        hom_18_alatt & jo_gazlefedettseg,
        na.rm = TRUE
      ),
    
    n_jo_lefedettseg =
      sum(jo_gazlefedettseg, na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    hideg_es_energiagond_pct = if_else(
      n_hom_es_index > 0,
      100 * n_hideg_es_energiagond /
        n_hom_es_index,
      NA_real_
    ),
    
    across(
      ends_with("_pct"),
      ~ round(.x, 1)
    ),
    
    homerseklet_median =
      round(homerseklet_median, 2)
  )

cat("\n--- HŐMÉRSÉKLET ÉS ENERGIASÉRÜLÉKENYSÉG ---\n")

print(
  as.data.frame(profil_628),
  row.names = FALSE
)

# 3. Beltéri hőmérséklet eloszlása

p_628 <- ggplot(
  adat_628,
  aes(
    x = factor(A4),
    y = belteri_hom_C
  )
) +
  geom_boxplot(
    width = 0.55,
    fill = "#85AFC2",
    alpha = 0.65,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.12,
    alpha = 0.45,
    size = 1.7,
    color = "#315B70"
  ) +
  geom_hline(
    yintercept = 18,
    linetype = "dashed",
    color = "#BA574F",
    linewidth = 0.8
  ) +
  labs(
    title = "Beltéri hőmérséklet az A modell klasztereiben",
    subtitle = "Háztartásonkénti összesített hőmérsékleti mutató",
    x = "A modell klasztere",
    y = "Beltéri hőmérséklet (°C)",
    caption = paste(
      "A szaggatott vonal 18 °C-os",
      "leíró összehasonlítási határérték."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p_628)

# 4. Mentés

ggsave(
  "IDEAL_A4_belteri_homerseklet_628.png",
  plot = p_628,
  width = 9,
  height = 6,
  dpi = 300
)

saveRDS(
  list(
    adat = adat_628,
    profil = profil_628
  ),
  "IDEAL_A4_homerseklet_serulekenyseg_628.rds"
)




# 629. R-lépés
# Az A4 hőmérsékleti profiljának és
# a hőmérsékleti adatforrásnak az ellenőrzése

library(dplyr)

stopifnot(exists("adat_628"))

# 1. A 11 A4-es háztartás egyedi jellemzői

cat("\n--- A4: EGYEDI HŐMÉRSÉKLETI ADATOK ---\n")

a4_629 <- adat_628 |>
  filter(A4 == 4) |>
  transmute(
    homeid,
    homerseklet_C = round(belteri_hom_C, 2),
    paratartalom_pct = round(belteri_para_pct, 1),
    hom_18_alatt,
    energia_index = round(energia_index, 3),
    pozitiv_energiaindex = if_else(
      is.na(energia_index),
      NA,
      energia_index > 0
    ),
    jo_gazlefedettseg
  ) |>
  arrange(homerseklet_C)

print(as.data.frame(a4_629), row.names = FALSE)

# 2. Hőmérsékleti különbségek
# a szigorú gázadat-lefedettségi szűrés mellett

cat("\n--- JÓ GÁZLEFEDETTSÉGŰ HÁZTARTÁSOK ---\n")

szurt_629 <- adat_628 |>
  filter(jo_gazlefedettseg) |>
  group_by(A4) |>
  summarise(
    n = n(),
    homerseklet_median =
      round(median(belteri_hom_C, na.rm = TRUE), 2),
    hom_18_alatt_db =
      sum(belteri_hom_C < 18, na.rm = TRUE),
    hom_18_alatt_pct =
      round(100 * mean(belteri_hom_C < 18), 1),
    energiaindex_ervenyes =
      sum(!is.na(energia_index)),
    hideg_es_pozitiv_index =
      sum(
        belteri_hom_C < 18 &
          energia_index > 0,
        na.rm = TRUE
      ),
    .groups = "drop"
  )

print(as.data.frame(szurt_629), row.names = FALSE)

# 3. Hőmérséklethez kapcsolódó
# objektumnevek keresése

cat("\n--- HŐMÉRSÉKLETI OBJEKTUMOK ---\n")

objektumok_629 <- ls(envir = .GlobalEnv)

print(
  grep(
    "homersek|hom_|temp|indoor|belteri|sensor",
    objektumok_629,
    ignore.case = TRUE,
    value = TRUE
  )
)

# 4. Hőmérsékleti adatokat tartalmazó
# táblák és lehetséges időváltozók

cat("\n--- HŐMÉRSÉKLETI ADATFORRÁSOK ---\n")

forrasok_629 <- bind_rows(
  lapply(objektumok_629, function(nm) {
    
    x <- get(nm, envir = .GlobalEnv)
    
    if (!is.data.frame(x)) return(NULL)
    
    hom_oszlopok <- grep(
      "temp|temperature|homersek|belteri_hom|indoor",
      names(x),
      ignore.case = TRUE,
      value = TRUE
    )
    
    if (length(hom_oszlopok) == 0) return(NULL)
    
    ido_oszlopok <- grep(
      "date|datum|time|timestamp|honap|month",
      names(x),
      ignore.case = TRUE,
      value = TRUE
    )
    
    data.frame(
      objektum = nm,
      sor = nrow(x),
      homerseklet_valtozok =
        paste(head(hom_oszlopok, 6), collapse = ", "),
      idovaltozok =
        paste(head(ido_oszlopok, 6), collapse = ", ")
    )
  })
)

print(
  as.data.frame(
    forrasok_629 |>
      arrange(objektum)
  ),
  row.names = FALSE
)

# 5. Mentés

saveRDS(
  list(
    A4_egyedi = a4_629,
    szurt_profil = szurt_629,
    homersekleti_forrasok = forrasok_629
  ),
  "IDEAL_A4_homerseklet_ellenorzes_629.rds"
)






# 630. R-lépés
# Hőmérsékleti adatforrások és mérési időszak

library(dplyr)

objektumok_630 <- c(
  "belteri_lefedettseg_565",
  "belteri_minoseg_567",
  "belteri_profil_568",
  "belteri_robosztus_569",
  "belteri_ellenorzes_569",
  "hom_nyers_566",
  "hom_ora_565",
  "hom_havi_568",
  "winter_temperature",
  "winter_temperature_hourly",
  "winter_temperature_home_stats"
)

cat("\n--- HŐMÉRSÉKLETI ADATÁLLOMÁNYOK ---\n")

for (nm in objektumok_630) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("\n====================================\n")
  cat("OBJEKTUM:", nm, "\n")
  cat("Osztály:", paste(class(x), collapse = "/"), "\n")
  
  if (!is.data.frame(x)) {
    cat("Elemek:", length(x), "\n")
    next
  }
  
  cat("Méret:", nrow(x), "x", ncol(x), "\n")
  
  print(names(x))
  
  # Dátum- és időoszlopok keresése
  ido <- grep(
    "date|datum|datetime|timestamp|^time$|honap|month",
    names(x),
    ignore.case = TRUE,
    value = TRUE
  )
  
  if (length(ido) > 0) {
    
    cat("IDŐSZAKOK:\n")
    
    for (v in head(ido, 5)) {
      
      ertek <- x[[v]]
      
      cat("\n", v, "\n", sep = "")
      
      cat("Típus:", paste(class(ertek), collapse = "/"), "\n")
      
      if (inherits(ertek, c("Date", "POSIXt")) ||
          is.numeric(ertek)) {
        
        if (any(!is.na(ertek))) {
          print(range(ertek, na.rm = TRUE))
        }
        
      } else {
        
        print(head(unique(
          as.character(ertek[!is.na(ertek)])
        ), 5))
        
        cat("Eltérő értékek:",
            n_distinct(ertek, na.rm = TRUE), "\n")
      }
    }
  }
  
  # A kisebb, összesített táblákból mintasorok
  if (nrow(x) <= 300) {
    
    cat("\nELSŐ HÁROM SOR:\n")
    
    print(
      as.data.frame(head(x, 3)),
      row.names = FALSE
    )
  }
}

# Külön ellenőrzés: pontosan ugyanaz-e
# a korábbi beltéri profil és a 627-es érték?

cat("\n--- KORÁBBI BELTÉRI PROFIL ELLENŐRZÉSE ---\n")

if (exists("belteri_profil_568")) {
  
  x <- belteri_profil_568
  
  cat("Oszlopok:\n")
  print(names(x))
  
  if (all(c("homeid", "belteri_hom_C") %in% names(x))) {
    
    d <- kozos_adat_570 |>
      select(homeid, belteri_hom_C) |>
      inner_join(
        x |>
          select(
            homeid,
            korabbi_hom_C = belteri_hom_C
          ),
        by = "homeid"
      )
    
    cat("Összekapcsolt háztartások:", nrow(d), "\n")
    
    cat(
      "Legnagyobb eltérés:",
      max(
        abs(d$belteri_hom_C - d$korabbi_hom_C),
        na.rm = TRUE
      ),
      "\n"
    )
  }
}






# 631. R-lépés
# Hőmérsékleti lefedettség, 18 °C alatti órák,
# és robusztus hőmérsékleti mutatók

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("belteri_profil_568"),
  exists("belteri_lefedettseg_565"),
  exists("belteri_minoseg_567"),
  exists("belteri_robosztus_569")
)

# 1. Az eddig előállított hőmérsékleti adatok

hom_adat_631 <- klaszterek_582 |>
  transmute(
    homeid = as.character(homeid),
    A4
  ) |>
  left_join(
    belteri_profil_568 |>
      select(
        homeid,
        belteri_hom_C,
        hideg_18_pct,
        havi_hom_tartomany
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_lefedettseg_565 |>
      select(
        homeid,
        hom_orak,
        hom_pct
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_minoseg_567 |>
      select(
        homeid,
        median_szobaszam,
        egy_szoba_pct,
        hom_10_alatt_pct,
        hom_30_felett_pct,
        legrosszabb_honap_pct,
        honapok_80_felett
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_robosztus_569 |>
      select(
        homeid,
        robusztus_hom_C
      ),
    by = "homeid"
  ) |>
  mutate(
    hom_elteres_C =
      robusztus_hom_C - belteri_hom_C,
    
    jo_homlefedettseg =
      !is.na(hom_pct) &
      !is.na(honapok_80_felett) &
      hom_pct >= 80 &
      honapok_80_felett >= 2
  )

stopifnot(
  nrow(hom_adat_631) == 145,
  !anyDuplicated(hom_adat_631$homeid)
)

# 2. A négy klaszter összefoglalása

cat("\n--- HŐMÉRSÉKLETI ADATMINŐSÉG KLASZTERENKÉNT ---\n")

ossz_631 <- hom_adat_631 |>
  group_by(A4) |>
  summarise(
    n = n(),
    
    hom_orak_median =
      median(hom_orak, na.rm = TRUE),
    
    lefedettseg_median_pct =
      median(hom_pct, na.rm = TRUE),
    
    legrosszabb_honap_median_pct =
      median(legrosszabb_honap_pct, na.rm = TRUE),
    
    jo_homlefedettseg_db =
      sum(jo_homlefedettseg),
    
    homerseklet_median =
      median(belteri_hom_C, na.rm = TRUE),
    
    robusztus_hom_median =
      median(robusztus_hom_C, na.rm = TRUE),
    
    hideg_orak_median_pct =
      median(hideg_18_pct, na.rm = TRUE),
    
    abs_elteres_median_C =
      median(abs(hom_elteres_C), na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric) &
        !any_of(c("A4", "n", "jo_homlefedettseg_db")),
      ~ round(.x, 2)
    )
  )

print(as.data.frame(ossz_631), row.names = FALSE)

# 3. Szigorú hőmérsékleti lefedettség mellett
# milyen hőmérsékleteket látunk?

cat("\n--- JÓ HŐMÉRSÉKLETI LEFEDETTSÉGŰ MINTA ---\n")

szurt_631 <- hom_adat_631 |>
  filter(jo_homlefedettseg) |>
  group_by(A4) |>
  summarise(
    n = n(),
    
    hom_median =
      median(belteri_hom_C, na.rm = TRUE),
    
    robusztus_median =
      median(robusztus_hom_C, na.rm = TRUE),
    
    hom_18_alatt_db =
      sum(belteri_hom_C < 18, na.rm = TRUE),
    
    hom_18_alatt_pct =
      100 * mean(belteri_hom_C < 18, na.rm = TRUE),
    
    hideg_orak_median_pct =
      median(hideg_18_pct, na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric) &
        !any_of(c("A4", "n", "hom_18_alatt_db")),
      ~ round(.x, 2)
    )
  )

print(as.data.frame(szurt_631), row.names = FALSE)

# 4. Az A4 mind a 11 háztartásának
# hőmérsékleti minőségellenőrzése

cat("\n--- A4: EGYEDI HŐMÉRSÉKLETI ELLENŐRZÉS ---\n")

a4_631 <- hom_adat_631 |>
  filter(A4 == 4) |>
  select(
    homeid,
    hom_orak,
    hom_pct,
    legrosszabb_honap_pct,
    honapok_80_felett,
    median_szobaszam,
    hom_10_alatt_pct,
    hom_30_felett_pct,
    belteri_hom_C,
    robusztus_hom_C,
    hom_elteres_C,
    hideg_18_pct,
    jo_homlefedettseg
  ) |>
  arrange(belteri_hom_C) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

print(
  as.data.frame(a4_631),
  row.names = FALSE
)

# 5. Mentés

saveRDS(
  list(
    adat = hom_adat_631,
    osszefoglalo = ossz_631,
    szurt = szurt_631,
    A4_egyedi = a4_631
  ),
  "IDEAL_A4_homerseklet_minoseg_631.rds"
)






# 632. R-lépés
# Az A modell havi hőmérsékleti profilja
# és az A4-ben mért helyiségek

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("hom_havi_568"),
  exists("hom_nyers_566"),
  exists("winter_temperature")
)

klaszter_id_632 <- klaszterek_582 |>
  transmute(
    homeid = as.character(homeid),
    A4
  )

# 1. A négy klaszter havi hőmérsékleti profilja

havi_632 <- hom_havi_568 |>
  mutate(homeid = as.character(homeid)) |>
  inner_join(klaszter_id_632, by = "homeid")

stopifnot(
  n_distinct(havi_632$homeid) == 145,
  nrow(havi_632) == 435
)

cat("\n--- HAVI HŐMÉRSÉKLETEK KLASZTERENKÉNT ---\n")

havi_profil_632 <- havi_632 |>
  group_by(A4, honap) |>
  summarise(
    n = n(),
    homerseklet_median_C =
      round(median(atlag_hom, na.rm = TRUE), 2),
    hom_18_alatt_db =
      sum(atlag_hom < 18, na.rm = TRUE),
    hideg_orak_median_pct =
      round(median(hideg_18_pct, na.rm = TRUE), 2),
    .groups = "drop"
  ) |>
  arrange(A4, honap)

print(
  as.data.frame(havi_profil_632),
  row.names = FALSE
)

# 2. Az A4 háztartások havi megfigyelési számai

oras_632 <- hom_nyers_566 |>
  mutate(
    homeid = as.character(homeid),
    honap = format(datetime, "%Y-%m")
  ) |>
  semi_join(
    klaszter_id_632 |> filter(A4 == 4),
    by = "homeid"
  ) |>
  group_by(homeid, honap) |>
  summarise(
    mert_orak = n_distinct(datetime),
    .groups = "drop"
  )

a4_havi_632 <- havi_632 |>
  filter(A4 == 4) |>
  left_join(
    oras_632,
    by = c("homeid", "honap")
  ) |>
  select(
    homeid,
    honap,
    mert_orak,
    atlag_hom,
    hideg_18_pct
  ) |>
  arrange(homeid, honap) |>
  mutate(
    across(
      c(atlag_hom, hideg_18_pct),
      ~ round(.x, 2)
    )
  )

cat("\n--- A4: HÁZTARTÁSONKÉNTI HAVI ADATOK ---\n")

print(
  as.data.frame(a4_havi_632),
  row.names = FALSE
)

# 3. Milyen helyiségtípusokból származnak
# az A4 klaszter hőmérsékleti mérései?

helyisegek_632 <- winter_temperature |>
  mutate(homeid = as.character(homeid)) |>
  semi_join(
    klaszter_id_632 |> filter(A4 == 4),
    by = "homeid"
  ) |>
  group_by(homeid, roomid, room_type) |>
  summarise(
    mert_orak = n_distinct(datetime),
    .groups = "drop"
  ) |>
  arrange(homeid, desc(mert_orak))

cat("\n--- A4: MÉRT HELYISÉGEK ---\n")

print(
  as.data.frame(helyisegek_632),
  row.names = FALSE
)

# 4. Mentés

saveRDS(
  list(
    havi_profil = havi_profil_632,
    A4_havi = a4_havi_632,
    helyisegek = helyisegek_632
  ),
  "IDEAL_A4_havi_homerseklet_632.rds"
)






# 633. R-lépés
# Az A modell 145 háztartásos mintájának eredete

library(dplyr)

forrasok_633 <- c(
  "winter_temperature_home_stats",
  "gaz_tel_modellek_561",
  "kozos_profil_559",
  "kozos_adat_570",
  "klaszterek_582"
)

# 1. Háztartásazonosítók összegyűjtése

id_lista_633 <- list()

for (nm in forrasok_633) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!is.data.frame(x) ||
      !"homeid" %in% names(x)) next
  
  id_lista_633[[nm]] <- unique(
    as.character(x$homeid)
  )
}

cat("\n--- MINTANAGYSÁGOK ---\n")

print(
  data.frame(
    objektum = names(id_lista_633),
    haztartasok = lengths(id_lista_633)
  ),
  row.names = FALSE
)

# 2. Pontos különbségek a források között

cat("\n--- MINTÁK KÖZÖTTI KÜLÖNBSÉGEK ---\n")

parok_633 <- list(
  c("winter_temperature_home_stats",
    "gaz_tel_modellek_561"),
  c("gaz_tel_modellek_561",
    "kozos_adat_570"),
  c("kozos_profil_559",
    "kozos_adat_570"),
  c("kozos_adat_570",
    "klaszterek_582")
)

for (par in parok_633) {
  
  if (!all(par %in% names(id_lista_633))) next
  
  elso <- id_lista_633[[par[1]]]
  masodik <- id_lista_633[[par[2]]]
  
  cat("\n", par[1], " -> ", par[2], "\n", sep = "")
  
  cat("Elsőben van, másodikban nincs:\n")
  print(sort(setdiff(elso, masodik)))
  
  cat("Másodikban van, elsőben nincs:\n")
  print(sort(setdiff(masodik, elso)))
}

# 3. A korábban kizárt háztartások vizsgálata

cat("\n--- KORÁBBI KIZÁRÁSOK ---\n")

if (exists("kiesok_563")) {
  
  print(names(kiesok_563))
  
  print(
    as.data.frame(kiesok_563),
    row.names = FALSE
  )
  
} else {
  
  cat("A kiesok_563 objektum nem található.\n")
}

# 4. A kizárásokhoz kapcsolódó változók

cat("\n--- KORÁBBI KÖZÖS PROFIL SZERKEZETE ---\n")

if (exists("kozos_profil_559")) {
  print(names(kozos_profil_559))
}

cat("\n--- VÉGSŐ MINTA ELLENŐRZÉSE ---\n")

stopifnot(
  nrow(kozos_adat_570) == 145,
  nrow(klaszterek_582) == 145,
  setequal(
    as.character(kozos_adat_570$homeid),
    as.character(klaszterek_582$homeid)
  )
)

cat("A végső 145 háztartás azonosítója egyezik.\n")

# 5. A mintaképzés eredményének mentése

saveRDS(
  list(
    forrasok = id_lista_633,
    kizarasok = if (exists("kiesok_563"))
      kiesok_563 else NULL
  ),
  "IDEAL_A_modell_mintakepzes_633.rds"
)





# 634. R-lépés
# A végső mintaszűrés szabályának ellenőrzése

library(dplyr)

stopifnot(
  exists("kozos_profil_559"),
  exists("kozos_adat_570"),
  exists("gaz_tel_modellek_561")
)

# 1. Megtartott és kizárt háztartások
# eredeti megfigyelt napszámai

minta_634 <- kozos_profil_559 |>
  mutate(
    homeid = as.character(homeid),
    megtartott = homeid %in%
      as.character(kozos_adat_570$homeid)
  ) |>
  select(
    homeid,
    napok,
    megtartott
  )

cat("\n--- NAPSZÁMOK A MINTASZŰRÉS ELŐTT ---\n")

print(
  as.data.frame(
    minta_634 |>
      group_by(megtartott) |>
      summarise(
        n = n(),
        minimum = min(napok, na.rm = TRUE),
        median = median(napok, na.rm = TRUE),
        maximum = max(napok, na.rm = TRUE),
        .groups = "drop"
      )
  ),
  row.names = FALSE
)

# 2. A legkevesebb megfigyelt nappal
# rendelkező háztartások

cat("\n--- LEGALACSONYABB NAPSZÁMOK ---\n")

print(
  as.data.frame(
    minta_634 |>
      arrange(napok) |>
      slice_head(n = 20)
  ),
  row.names = FALSE
)

# 3. Lehetséges minimális napszámok

cat("\n--- LEHETSÉGES SZŰRÉSI KÜSZÖBÖK ---\n")

kuszobok_634 <- data.frame(
  kuszob = 40:70
) |>
  rowwise() |>
  mutate(
    megtartott_db = sum(
      minta_634$napok >= kuszob,
      na.rm = TRUE
    ),
    pontos_egyezes = all(
      (minta_634$napok >= kuszob) ==
        minta_634$megtartott
    )
  ) |>
  ungroup()

print(
  as.data.frame(
    kuszobok_634 |>
      filter(
        pontos_egyezes |
          megtartott_db %in% 143:147
      )
  ),
  row.names = FALSE
)

# 4. Az első hat hiányzó háztartás
# előfordulása a korábbi gázadatokban

cat("\n--- A HAT HIÁNYZÓ HÁZTARTÁS ---\n")

hianyzo_634 <- setdiff(
  as.character(
    winter_temperature_home_stats$homeid
  ),
  as.character(
    gaz_tel_modellek_561$homeid
  )
)

forras_nevek_634 <- c(
  "gaz_modell_adat_554",
  "gaz_tel_adat_561",
  "gaz_modellek_554",
  "gaz_tel_modellek_561"
)

for (nm in forras_nevek_634) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!is.data.frame(x) ||
      !"homeid" %in% names(x)) next
  
  cat("\nFORRÁS:", nm, "\n")
  
  print(
    data.frame(
      homeid = hianyzo_634,
      szerepel = hianyzo_634 %in%
        as.character(x$homeid)
    ),
    row.names = FALSE
  )
}

# 5. Eredmények mentése

saveRDS(
  list(
    minta = minta_634,
    kuszobok = kuszobok_634,
    elso_hat_hianyzo = hianyzo_634
  ),
  "IDEAL_A_mintaszures_634.rds"
)




# 635. R-lépés
# C modellváltozatok azonosítása és ellenőrzése

library(dplyr)

stopifnot(
  exists("modellek_570"),
  exists("X_lista_570"),
  exists("klaszterek_582")
)

# 1. Modellváltozatok

cat("\n--- ELÉRHETŐ MODELLVÁLTOZATOK ---\n")

print(names(modellek_570))
print(names(X_lista_570))

# 2. C modellváltozatok részletes vizsgálata

c_modellek_635 <- intersect(
  c("C1", "C2", "C3", "C"),
  intersect(
    names(modellek_570),
    names(X_lista_570)
  )
)

for (nev in c_modellek_635) {
  
  cat("\n====================================\n")
  cat("MODELL:", nev, "\n")
  cat("====================================\n")
  
  X <- X_lista_570[[nev]]
  modell <- modellek_570[[nev]]
  
  cat("\nBemeneti mátrix mérete:\n")
  print(dim(X))
  
  cat("\nBemeneti változók:\n")
  print(colnames(X))
  
  cat("\nBemeneti mátrix típusa:\n")
  print(class(X))
  
  cat("\nModell elemei:\n")
  print(names(modell))
  
  if (!is.null(modell$ward) &&
      inherits(modell$ward, "hclust")) {
    
    cat("\nHierarchikus módszer:\n")
    print(modell$ward$method)
    
    cat("\nKlaszterméretek k = 3 esetén:\n")
    print(table(cutree(modell$ward, k = 3)))
    
    cat("\nKlaszterméretek k = 4 esetén:\n")
    print(table(cutree(modell$ward, k = 4)))
  }
}

# 3. Mentett C besorolások

cat("\n--- MENTETT C BESOROLÁSOK ---\n")

print(
  names(klaszterek_582)
)

for (valtozo in intersect(
  c("C3", "C1_4"),
  names(klaszterek_582)
)) {
  
  cat("\nBesorolás:", valtozo, "\n")
  
  print(
    table(
      klaszterek_582[[valtozo]],
      useNA = "ifany"
    )
  )
}

# 4. Modell és mentett besorolás egyezésének
# ellenőrzése homeid alapján

cat("\n--- C BESOROLÁSOK EGYEZÉSE ---\n")

for (nev in c_modellek_635) {
  
  hc <- modellek_570[[nev]]$ward
  
  if (is.null(hc) ||
      !inherits(hc, "hclust")) next
  
  for (k in c(3, 4)) {
    
    uj <- cutree(hc, k = k)
    
    if (is.null(names(uj))) next
    
    uj_adat <- data.frame(
      homeid = names(uj),
      uj_klaszter = as.integer(uj)
    )
    
    for (mentett in intersect(
      c("C3", "C1_4"),
      names(klaszterek_582)
    )) {
      
      eredeti <- klaszterek_582 |>
        transmute(
          homeid = as.character(homeid),
          regi_klaszter =
            as.integer(as.character(.data[[mentett]]))
        )
      
      d <- inner_join(
        eredeti,
        uj_adat,
        by = "homeid"
      )
      
      if (nrow(d) != 145) next
      
      tab <- table(
        d$regi_klaszter,
        d$uj_klaszter
      )
      
      azonos_felosztas <-
        all(rowSums(tab > 0) == 1) &&
        all(colSums(tab > 0) == 1)
      
      cat(
        nev,
        "| k =", k,
        "| mentett =", mentett,
        "| azonos felosztás =",
        azonos_felosztas,
        "\n"
      )
    }
  }
}









# 636. R-lépés
# C1, C2, C3: változócsoportok súlyozása
# és klaszterszámok összehasonlítása

library(dplyr)

stopifnot(
  exists("X_lista_570"),
  exists("modellek_570"),
  requireNamespace("cluster", quietly = TRUE)
)

modellek_636 <- c("C1", "C2", "C3")

villany_636 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas"
)

gaz_636 <- c(
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "gaz_hetvegi_kulonbseg_arany"
)

belteri_636 <- c(
  "belteri_hom_C",
  "belteri_para_pct"
)

# 1. A tényleges bemeneti mátrixok
# oszloponkénti szórása és varianciája

sulyok_636 <- bind_rows(
  lapply(modellek_636, function(nev) {
    
    X <- X_lista_570[[nev]]
    
    stopifnot(
      is.matrix(X),
      nrow(X) == 145,
      all(c(
        villany_636,
        gaz_636,
        belteri_636
      ) %in% colnames(X)),
      all(is.finite(X))
    )
    
    data.frame(
      modell = nev,
      valtozo = colnames(X),
      szoras = apply(X, 2, sd),
      variancia = apply(X, 2, var)
    )
  })
) |>
  mutate(
    csoport = case_when(
      valtozo %in% villany_636 ~ "Villamosenergia",
      valtozo %in% gaz_636 ~ "Gáz",
      valtozo %in% belteri_636 ~ "Beltéri környezet",
      TRUE ~ "Egyéb"
    )
  )

cat("\n--- VÁLTOZÓNKÉNTI SÚLYOZÁS ---\n")

print(
  as.data.frame(
    sulyok_636 |>
      mutate(
        szoras = round(szoras, 5),
        variancia = round(variancia, 5)
      ) |>
      arrange(modell, csoport, valtozo)
  ),
  row.names = FALSE
)

# 2. Változócsoportonkénti varianciasúlyok

csoport_sulyok_636 <- sulyok_636 |>
  group_by(modell, csoport) |>
  summarise(
    valtozok_szama = n(),
    osszes_variancia = sum(variancia),
    .groups = "drop"
  ) |>
  group_by(modell) |>
  mutate(
    suly_pct = 100 * osszes_variancia /
      sum(osszes_variancia)
  ) |>
  ungroup() |>
  mutate(
    osszes_variancia = round(osszes_variancia, 5),
    suly_pct = round(suly_pct, 2)
  )

cat("\n--- ENERGIAHORDOZÓK ÉS BELTÉRI KÖRNYEZET SÚLYAI ---\n")

print(
  as.data.frame(csoport_sulyok_636),
  row.names = FALSE
)

# 3. Sziluettértékek az eredeti távolságokból

sziluett_636 <- bind_rows(
  lapply(modellek_636, function(nev) {
    
    mod <- modellek_570[[nev]]
    
    stopifnot(
      inherits(mod$ward, "hclust"),
      inherits(mod$tav, "dist"),
      attr(mod$tav, "Size") == 145
    )
    
    bind_rows(
      lapply(2:5, function(k) {
        
        cl <- cutree(mod$ward, k = k)
        
        sil <- cluster::silhouette(
          cl,
          mod$tav
        )
        
        meretek <- as.integer(table(cl))
        
        data.frame(
          modell = nev,
          k = k,
          atlag_silhouette =
            mean(sil[, "sil_width"]),
          negativ_db =
            sum(sil[, "sil_width"] < 0),
          legkisebb_klaszter =
            min(meretek),
          klasztermeretek =
            paste(meretek, collapse = " / ")
        )
      })
    )
  })
) |>
  mutate(
    atlag_silhouette =
      round(atlag_silhouette, 4)
  ) |>
  arrange(modell, k)

cat("\n--- KLASZTERSZÁMOK ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(sziluett_636),
  row.names = FALSE
)

# 4. A három modell háztartásazonossága

cat("\n--- BEMENETI MINTÁK EGYEZÉSE ---\n")

for (nev in modellek_636) {
  
  X <- X_lista_570[[nev]]
  
  cat(
    nev,
    "| sorok:", nrow(X),
    "| oszlopok:", ncol(X),
    "| egyező azonosítók az A modellel:",
    identical(
      rownames(X),
      rownames(X_lista_570$A)
    ),
    "\n"
  )
}

# 5. Mentés

saveRDS(
  list(
    valtozok = sulyok_636,
    csoportsulyok = csoport_sulyok_636,
    sziluettek = sziluett_636
  ),
  "IDEAL_C_modellek_osszehasonlitas_636.rds"
)




# 637. R-lépés
# C1 és C3: klaszterprofilok és A4-átfedések

library(dplyr)
library(tidyr)

stopifnot(
  exists("klaszterek_582"),
  exists("kozos_adat_570"),
  exists("modellek_570"),
  exists("belteri_profil_568"),
  exists("indexek_612")
)

# 1. C1 háromklaszteres besorolásának visszanyerése

c1_3_637 <- cutree(
  modellek_570$C1$ward,
  k = 3
)

stopifnot(
  !is.null(names(c1_3_637)),
  setequal(
    names(c1_3_637),
    as.character(klaszterek_582$homeid)
  )
)

c1_3_adat_637 <- data.frame(
  homeid = names(c1_3_637),
  C1_3 = as.character(c1_3_637)
)

# 2. A klaszterbesorolások és az eredeti
# mért, illetve számított mutatók összekapcsolása

adat_637 <- klaszterek_582 |>
  mutate(
    homeid = as.character(homeid),
    across(c(A4, C3, C1_4), as.character)
  ) |>
  select(homeid, A4, C3, C1_4) |>
  left_join(c1_3_adat_637, by = "homeid") |>
  left_join(
    kozos_adat_570 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        atlag_W,
        gaz_5C_kWh,
        gaz_hetvegi_kulonbseg_arany,
        belteri_hom_C,
        belteri_para_pct
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_profil_568 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, hideg_18_pct),
    by = "homeid"
  ) |>
  left_join(
    indexek_612 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, anyagi_index, energia_index),
    by = "homeid"
  )

stopifnot(
  nrow(adat_637) == 145,
  !anyDuplicated(adat_637$homeid),
  !anyNA(adat_637$C1_3),
  !anyNA(adat_637$C1_4),
  !anyNA(adat_637$C3)
)

# 3. A három vizsgált C-megoldás egységesítése

hosszu_637 <- bind_rows(
  lapply(
    c("C1_3", "C1_4", "C3"),
    function(nev) {
      
      adat_637 |>
        mutate(
          modell = nev,
          klaszter = .data[[nev]]
        ) |>
        select(
          modell,
          klaszter,
          homeid,
          A4,
          atlag_W,
          gaz_5C_kWh,
          gaz_hetvegi_kulonbseg_arany,
          belteri_hom_C,
          belteri_para_pct,
          hideg_18_pct,
          anyagi_index,
          energia_index
        )
    }
  )
)

biztonsagos_median_637 <- function(x) {
  if (all(is.na(x))) NA_real_
  else median(x, na.rm = TRUE)
}

# 4. Klaszterenkénti részletes profilok

profil_637 <- hosszu_637 |>
  group_by(modell, klaszter) |>
  summarise(
    n = n(),
    
    villany_W =
      biztonsagos_median_637(atlag_W),
    
    gaz_5C_kWh =
      biztonsagos_median_637(gaz_5C_kWh),
    
    gaz_hetvege_pct =
      biztonsagos_median_637(
        gaz_hetvegi_kulonbseg_arany
      ),
    
    homerseklet_C =
      biztonsagos_median_637(belteri_hom_C),
    
    hideg_orak_pct =
      biztonsagos_median_637(hideg_18_pct),
    
    paratartalom_pct =
      biztonsagos_median_637(belteri_para_pct),
    
    n_anyagi =
      sum(!is.na(anyagi_index)),
    
    anyagi_median =
      biztonsagos_median_637(anyagi_index),
    
    n_energia =
      sum(!is.na(energia_index)),
    
    energia_median =
      biztonsagos_median_637(energia_index),
    
    pozitiv_energia_db =
      sum(energia_index > 0, na.rm = TRUE),
    
    hom_18_alatt_db =
      sum(belteri_hom_C < 18, na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    pozitiv_energia_pct =
      if_else(
        n_energia > 0,
        100 * pozitiv_energia_db / n_energia,
        NA_real_
      ),
    
    hom_18_alatt_pct =
      100 * hom_18_alatt_db / n,
    
    across(
      c(
        villany_W,
        gaz_5C_kWh,
        gaz_hetvege_pct,
        homerseklet_C,
        hideg_orak_pct,
        paratartalom_pct,
        anyagi_median,
        energia_median,
        pozitiv_energia_pct,
        hom_18_alatt_pct
      ),
      ~ round(.x, 2)
    )
  ) |>
  arrange(modell, as.integer(klaszter))

cat("\n--- C MODELLEK: FOGYASZTÁS ÉS BELTÉRI KÖRNYEZET ---\n")

print(
  as.data.frame(
    profil_637 |>
      select(
        modell,
        klaszter,
        n,
        villany_W,
        gaz_5C_kWh,
        gaz_hetvege_pct,
        homerseklet_C,
        hideg_orak_pct,
        paratartalom_pct
      )
  ),
  row.names = FALSE
)

cat("\n--- C MODELLEK: KÉRDŐÍVES INDEXEK ---\n")

print(
  as.data.frame(
    profil_637 |>
      select(
        modell,
        klaszter,
        n,
        n_anyagi,
        anyagi_median,
        n_energia,
        energia_median,
        pozitiv_energia_db,
        pozitiv_energia_pct,
        hom_18_alatt_db,
        hom_18_alatt_pct
      )
  ),
  row.names = FALSE
)

# 5. Az A modell és a C modellek kapcsolata

cat("\n--- A4 ÉS C1_3 ---\n")
print(table(adat_637$A4, adat_637$C1_3))

cat("\n--- A4 ÉS C1_4 ---\n")
print(table(adat_637$A4, adat_637$C1_4))

cat("\n--- A4 ÉS C3 ---\n")
print(table(adat_637$A4, adat_637$C3))

# 6. Az A4 legérdekesebb, 11 háztartásának
# hova sorolása az egyes C modellekben

cat("\n--- AZ A4 11 HÁZTARTÁSÁNAK C BESOROLÁSA ---\n")

print(
  as.data.frame(
    adat_637 |>
      filter(A4 == "4") |>
      transmute(
        homeid,
        C1_3,
        C1_4,
        C3,
        homerseklet_C = round(belteri_hom_C, 2),
        gaz_5C_kWh = round(gaz_5C_kWh, 2),
        energia_index = round(energia_index, 3)
      ) |>
      arrange(homerseklet_C)
  ),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    adat = adat_637,
    profil = profil_637
  ),
  "IDEAL_C_klaszterprofilok_637.rds"
)





# 638. R-lépés
# C modellek részmintás stabilitásvizsgálata

library(dplyr)

stopifnot(
  exists("X_lista_570"),
  exists("modellek_570")
)

set.seed(638)

# 1. Összehasonlítandó felosztások

jeloltek_638 <- data.frame(
  megoldas = c("C1_3", "C1_4", "C3_3"),
  modell = c("C1", "C1", "C3"),
  k = c(3L, 4L, 3L)
)

# 2. Korrigált Rand-index
# külső csomag nélkül

ari_638 <- function(a, b) {
  
  tab <- table(a, b)
  
  parok <- function(x) {
    sum(x * (x - 1) / 2)
  }
  
  n <- sum(tab)
  osszes <- n * (n - 1) / 2
  
  kozos <- parok(tab)
  sor <- parok(rowSums(tab))
  oszlop <- parok(colSums(tab))
  
  vart <- sor * oszlop / osszes
  maximum <- (sor + oszlop) / 2
  
  if (abs(maximum - vart) < 1e-12) {
    return(NA_real_)
  }
  
  (kozos - vart) / (maximum - vart)
}

# 3. Eredeti klaszter és új klaszter
# legjobb Jaccard-egyezése

jaccard_638 <- function(eredeti, uj, cel) {
  
  eredeti_tagok <- names(eredeti)[
    eredeti == cel
  ]
  
  max(
    sapply(unique(uj), function(j) {
      
      uj_tagok <- names(uj)[uj == j]
      
      length(intersect(
        eredeti_tagok, uj_tagok
      )) /
        length(union(
          eredeti_tagok, uj_tagok
        ))
    })
  )
}

# 4. Ismételt 80%-os részmintavételezés

eredmenyek_638 <- list()
jaccardok_638 <- list()

for (i in seq_len(nrow(jeloltek_638))) {
  
  megoldas <- jeloltek_638$megoldas[i]
  modellnev <- jeloltek_638$modell[i]
  k <- jeloltek_638$k[i]
  
  X <- X_lista_570[[modellnev]]
  
  eredeti <- cutree(
    modellek_570[[modellnev]]$ward,
    k = k
  )
  
  stopifnot(
    identical(
      rownames(X),
      names(eredeti)
    )
  )
  
  for (b in seq_len(100)) {
    
    idx <- sort(sample(
      seq_len(nrow(X)),
      size = floor(0.8 * nrow(X)),
      replace = FALSE
    ))
    
    X_resz <- X[idx, , drop = FALSE]
    
    uj <- cutree(
      hclust(
        dist(X_resz, method = "euclidean"),
        method = "ward.D2"
      ),
      k = k
    )
    
    regi_resz <- eredeti[rownames(X_resz)]
    
    eredmenyek_638[[length(eredmenyek_638) + 1]] <-
      data.frame(
        megoldas = megoldas,
        ismetles = b,
        ARI = ari_638(regi_resz, uj)
      )
    
    # A C1 esetében a két alacsonyabb
    # fogyasztású csoportot vizsgáljuk.
    # A C3 esetében a második klasztert.
    
    celok <- if (megoldas == "C1_4") {
      c("2", "4")
    } else {
      "2"
    }
    
    for (cel in celok) {
      
      jaccardok_638[[
        length(jaccardok_638) + 1
      ]] <- data.frame(
        megoldas = megoldas,
        klaszter = cel,
        ismetles = b,
        Jaccard = jaccard_638(
          regi_resz, uj, as.integer(cel)
        )
      )
    }
  }
}

eredmenyek_638 <- bind_rows(eredmenyek_638)
jaccardok_638 <- bind_rows(jaccardok_638)

# 5. Teljes besorolások stabilitása

cat("\n--- RÉSZMINTÁS STABILITÁS: ARI ---\n")

ari_profil_638 <- eredmenyek_638 |>
  group_by(megoldas) |>
  summarise(
    ismetlesek = n(),
    ARI_atlag = mean(ARI, na.rm = TRUE),
    ARI_median = median(ARI, na.rm = TRUE),
    ARI_Q1 = quantile(ARI, 0.25, na.rm = TRUE),
    ARI_Q3 = quantile(ARI, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    across(
      starts_with("ARI_"),
      ~ round(.x, 3)
    )
  )

print(
  as.data.frame(ari_profil_638),
  row.names = FALSE
)

# 6. Az érdekes klaszterek megmaradása

cat("\n--- KLASZTERENKÉNTI JACCARD-EGYEZÉS ---\n")

jaccard_profil_638 <- jaccardok_638 |>
  group_by(megoldas, klaszter) |>
  summarise(
    Jaccard_atlag = mean(Jaccard),
    Jaccard_median = median(Jaccard),
    Jaccard_Q1 = quantile(Jaccard, 0.25),
    Jaccard_Q3 = quantile(Jaccard, 0.75),
    legalabb_075_pct =
      100 * mean(Jaccard >= 0.75),
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 3)
    )
  )

print(
  as.data.frame(jaccard_profil_638),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    ARI = eredmenyek_638,
    Jaccard = jaccardok_638,
    ARI_osszefoglalo = ari_profil_638,
    Jaccard_osszefoglalo = jaccard_profil_638
  ),
  "IDEAL_C_modellek_stabilitas_638.rds"
)





# 639. R-lépés
# A C3 teljes fogyasztási, lakhatási
# és kérdőíves profiljának dokumentálása

library(dplyr)

stopifnot(
  exists("klaszterek_582"),
  exists("kozos_adat_570"),
  exists("lakas_615"),
  exists("indexek_612"),
  exists("belteri_profil_568")
)

# 1. Egységes háztartási adatállomány

adat_639 <- klaszterek_582 |>
  transmute(
    homeid = as.character(homeid),
    A4 = as.character(A4),
    C3 = as.character(C3)
  ) |>
  left_join(
    kozos_adat_570 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        atlag_W,
        hetkoznapi_alap_W,
        cv_W,
        esti_reggeli_kulonbseg,
        hetvegi_kulonbseg_arany,
        napszakos_eltolodas,
        gaz_5C_kWh,
        gaz_hofok_erzekenyseg,
        gaz_hetvegi_kulonbseg_arany,
        belteri_hom_C,
        belteri_para_pct
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_profil_568 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, hideg_18_pct),
    by = "homeid"
  ) |>
  left_join(
    lakas_615 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        letszam,
        epulettipus,
        epitesi_idoszak
      ),
    by = "homeid"
  ) |>
  left_join(
    indexek_612 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, anyagi_index, energia_index),
    by = "homeid"
  )

stopifnot(
  nrow(adat_639) == 145,
  !anyDuplicated(adat_639$homeid)
)

# 2. Mind a 11 bemeneti változó mediánja

valtozok_639 <- c(
  "atlag_W",
  "hetkoznapi_alap_W",
  "cv_W",
  "esti_reggeli_kulonbseg",
  "hetvegi_kulonbseg_arany",
  "napszakos_eltolodas",
  "gaz_5C_kWh",
  "gaz_hofok_erzekenyseg",
  "gaz_hetvegi_kulonbseg_arany",
  "belteri_hom_C",
  "belteri_para_pct"
)

cat("\n--- C3: TELJES BEMENETI PROFIL ---\n")

fogyasztas_639 <- adat_639 |>
  group_by(C3) |>
  summarise(
    n = n(),
    across(
      all_of(valtozok_639),
      ~ round(median(.x, na.rm = TRUE), 3)
    ),
    .groups = "drop"
  )

print(
  as.data.frame(fogyasztas_639),
  row.names = FALSE
)

# 3. Lakhatási és háztartási jellemzők

cat("\n--- C3: TÁRSADALMI-LAKHATÁSI PROFIL ---\n")

lakhatas_639 <- adat_639 |>
  group_by(C3) |>
  summarise(
    n = n(),
    
    letszam_ervenyes =
      sum(!is.na(letszam)),
    
    letszam_atlag =
      mean(letszam, na.rm = TRUE),
    
    egyfos_pct =
      100 * mean(
        letszam == 1, na.rm = TRUE
      ),
    
    legalabb_haromfos_pct =
      100 * mean(
        letszam >= 3, na.rm = TRUE
      ),
    
    epulettipus_ervenyes =
      sum(!is.na(epulettipus)),
    
    lakas_pct =
      100 * mean(
        epulettipus == "flat",
        na.rm = TRUE
      ),
    
    epites_ervenyes =
      sum(!is.na(epitesi_idoszak)),
    
    epites_1919_elott_pct =
      100 * mean(
        epitesi_idoszak == "before_1919",
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric) &
        !any_of(c(
          "n",
          "letszam_ervenyes",
          "epulettipus_ervenyes",
          "epites_ervenyes"
        )),
      ~ round(.x, 2)
    )
  )

print(
  as.data.frame(lakhatas_639),
  row.names = FALSE
)

# 4. Kérdőíves és hőmérsékleti profil

cat("\n--- C3: SÉRÜLÉKENYSÉGI PROFIL ---\n")

serulekenyseg_639 <- adat_639 |>
  group_by(C3) |>
  summarise(
    n = n(),
    
    anyagi_ervenyes =
      sum(!is.na(anyagi_index)),
    
    anyagi_median =
      median(anyagi_index, na.rm = TRUE),
    
    energia_ervenyes =
      sum(!is.na(energia_index)),
    
    energia_median =
      median(energia_index, na.rm = TRUE),
    
    pozitiv_energia_db =
      sum(energia_index > 0, na.rm = TRUE),
    
    hideg_18_orak_median =
      median(hideg_18_pct, na.rm = TRUE),
    
    hom_18_alatt_db =
      sum(belteri_hom_C < 18, na.rm = TRUE),
    
    hideg_es_pozitiv_energia =
      sum(
        belteri_hom_C < 18 &
          energia_index > 0,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) |>
  mutate(
    pozitiv_energia_pct =
      100 * pozitiv_energia_db / energia_ervenyes,
    
    hom_18_alatt_pct =
      100 * hom_18_alatt_db / n,
    
    across(
      c(
        anyagi_median,
        energia_median,
        hideg_18_orak_median,
        pozitiv_energia_pct,
        hom_18_alatt_pct
      ),
      ~ round(.x, 3)
    )
  )

print(
  as.data.frame(serulekenyseg_639),
  row.names = FALSE
)

# 5. A C3 második klaszterének eredete
# az A modell négy klaszteréhez viszonyítva

cat("\n--- C3 MÁSODIK KLASZTERÉNEK ÖSSZETÉTELE ---\n")

print(
  as.data.frame(
    adat_639 |>
      filter(C3 == "2") |>
      count(A4, name = "haztartasok") |>
      mutate(
        arany_pct =
          round(100 * haztartasok /
                  sum(haztartasok), 2)
      )
  ),
  row.names = FALSE
)

# 6. Mentés

saveRDS(
  list(
    adat = adat_639,
    fogyasztas = fogyasztas_639,
    lakhatas = lakhatas_639,
    serulekenyseg = serulekenyseg_639
  ),
  "IDEAL_C3_teljes_profil_639.rds"
)



# 640. R-lépés
# Épületkori kódolás és C3 lakhatási profil javítása

library(dplyr)

stopifnot(
  exists("adat_639"),
  exists("lakhatas_639")
)

# 1. Eredeti épületkori kategóriák

cat("\n--- ÉPÜLETKORI KATEGÓRIÁK ---\n")

print(
  sort(unique(
    as.character(adat_639$epitesi_idoszak)
  ))
)

cat("\n--- ÉPÜLETKOR: TELJES GYAKORISÁG ---\n")

epuletkor_640 <- adat_639 |>
  count(epitesi_idoszak, name = "n") |>
  arrange(desc(n))

print(
  as.data.frame(epuletkor_640),
  row.names = FALSE
)

# 2. Épületkori kategóriák C3 klaszterenként

cat("\n--- ÉPÜLETKOR KLASZTERENKÉNT ---\n")

epuletkor_c3_640 <- adat_639 |>
  count(C3, epitesi_idoszak, name = "n") |>
  group_by(C3) |>
  mutate(
    arany_pct = round(100 * n / sum(n), 2)
  ) |>
  ungroup() |>
  arrange(C3, epitesi_idoszak)

print(
  as.data.frame(epuletkor_c3_640),
  row.names = FALSE
)

# 3. Az 1919 előtti kategóriák azonosítása
# Csak egyértelmű megnevezéseket fogadunk el

kategoriak_640 <- unique(
  as.character(
    na.omit(adat_639$epitesi_idoszak)
  )
)

regi_kodok_640 <- kategoriak_640[
  grepl(
    "^before[_ -]?1919$|^pre[_ -]?1919$|^1919 előtt$|^built before 1919$",
    trimws(kategoriak_640),
    ignore.case = TRUE
  )
]

cat("\n--- AZONOSÍTOTT 1919 ELŐTTI KÓDOK ---\n")
print(regi_kodok_640)

# 4. Helyes arány, ha a kategória felismerhető

if (length(regi_kodok_640) > 0) {
  
  javitott_640 <- adat_639 |>
    group_by(C3) |>
    summarise(
      n = n(),
      
      epites_ervenyes =
        sum(!is.na(epitesi_idoszak)),
      
      epites_1919_elott_db =
        sum(
          epitesi_idoszak %in% regi_kodok_640
        ),
      
      epites_1919_elott_pct =
        round(
          100 * epites_1919_elott_db /
            epites_ervenyes,
          2
        ),
      
      .groups = "drop"
    )
  
  cat("\n--- JAVÍTOTT ÉPÜLETKORI PROFIL ---\n")
  
  print(
    as.data.frame(javitott_640),
    row.names = FALSE
  )
  
} else {
  
  javitott_640 <- NULL
  
  cat(
    "\nA kategória nem azonosítható",
    "egyértelműen a megadott kódokból.\n",
    "A fenti gyakorisági táblából",
    "ellenőrizzük a helyes megnevezést.\n"
  )
}

# 5. Mentés

saveRDS(
  list(
    teljes_gyakorisag = epuletkor_640,
    c3_gyakorisag = epuletkor_c3_640,
    regi_kodok = regi_kodok_640,
    javitott = javitott_640
  ),
  "IDEAL_C3_epuletkor_ellenorzes_640.rds"
)








# 641. R-lépés
# Épületkori adatok javítása és A–C3 összehasonlítás

library(dplyr)

stopifnot(
  exists("adat_639"),
  exists("lakhatas_639"),
  exists("klaszterek_582")
)

# 1. Az eredeti épületkori kategóriák

korai_1919_641 <- c(
  "Before 1850",
  "1850-1899",
  "1900-1918"
)

korai_1945_641 <- c(
  korai_1919_641,
  "1919-1930",
  "1931-1944"
)

ismert_kategoriak_641 <- c(
  korai_1945_641,
  "1945-1964",
  "1965-1980",
  "1981-1990",
  "1991-1995",
  "1996-2001",
  "2002 or later"
)

stopifnot(
  all(
    na.omit(unique(adat_639$epitesi_idoszak)) %in%
      ismert_kategoriak_641
  )
)

# 2. Javított épületkori mutatók

epites_641 <- adat_639 |>
  group_by(C3) |>
  summarise(
    epites_1919_elott_db = sum(
      epitesi_idoszak %in% korai_1919_641
    ),
    
    epites_1945_elott_db = sum(
      epitesi_idoszak %in% korai_1945_641
    ),
    
    epites_ervenyes = sum(
      !is.na(epitesi_idoszak)
    ),
    
    epites_1919_elott_pct = round(
      100 * epites_1919_elott_db / epites_ervenyes,
      2
    ),
    
    epites_1945_elott_pct = round(
      100 * epites_1945_elott_db / epites_ervenyes,
      2
    ),
    
    .groups = "drop"
  )

cat("\n--- JAVÍTOTT ÉPÜLETKORI PROFIL ---\n")

print(
  as.data.frame(epites_641),
  row.names = FALSE
)

# 3. A korábbi lakhatási tábla javítása
# Az eredeti objektumot megőrizzük

lakhatas_javitott_641 <- lakhatas_639 |>
  select(-epites_1919_elott_pct) |>
  left_join(
    epites_641 |>
      select(
        C3,
        epites_1919_elott_db,
        epites_1919_elott_pct,
        epites_1945_elott_db,
        epites_1945_elott_pct
      ),
    by = "C3"
  )

stopifnot(
  sum(epites_641$epites_1919_elott_db) == 66,
  sum(epites_641$epites_1945_elott_db) == 81
)

cat("\n--- VÉGLEGES C3 LAKHATÁSI TÁBLA ---\n")

print(
  as.data.frame(lakhatas_javitott_641),
  row.names = FALSE
)

# 4. A két modell kereszttáblája

cat("\n--- A4 ÉS C3 KERESZTTÁBLA ---\n")

atfedes_641 <- table(
  A4 = adat_639$A4,
  C3 = adat_639$C3
)

print(atfedes_641)

# 5. Korrigált Rand-index

ari_641 <- function(a, b) {
  
  tab <- table(a, b)
  
  parok <- function(x) {
    sum(x * (x - 1) / 2)
  }
  
  n <- sum(tab)
  
  osszes <- n * (n - 1) / 2
  
  kozos <- parok(tab)
  sor <- parok(rowSums(tab))
  oszlop <- parok(colSums(tab))
  
  vart <- sor * oszlop / osszes
  maximum <- (sor + oszlop) / 2
  
  if (abs(maximum - vart) < 1e-12) {
    return(NA_real_)
  }
  
  (kozos - vart) / (maximum - vart)
}

cat("\n--- A ÉS C3 MODELL EGYEZÉSE ---\n")

print(
  data.frame(
    osszehasonlitas = c(
      "A3 vs C3",
      "A4 vs C3"
    ),
    ARI = round(
      c(
        ari_641(
          klaszterek_582$A3,
          klaszterek_582$C3
        ),
        ari_641(
          klaszterek_582$A4,
          klaszterek_582$C3
        )
      ),
      4
    )
  ),
  row.names = FALSE
)

# 6. A C3–2 klaszter összetétele az A4 alapján

cat("\n--- A C3–2 KLASZTER EREDETE ---\n")

c3_2_641 <- adat_639 |>
  filter(C3 == "2") |>
  count(A4, name = "n") |>
  mutate(
    arany_pct = round(
      100 * n / sum(n),
      2
    )
  )

print(
  as.data.frame(c3_2_641),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    epites = epites_641,
    lakhatas_javitott = lakhatas_javitott_641,
    A4_C3_atfedes = atfedes_641,
    C3_2_osszetetel = c3_2_641
  ),
  "IDEAL_A_C3_osszehasonlitas_641.rds"
)






# 642. R-lépés
# C3 klaszterek adatminőségi érzékenységvizsgálata

library(dplyr)

stopifnot(
  exists("adat_639"),
  exists("belteri_lefedettseg_565"),
  exists("belteri_minoseg_567"),
  exists("gaz_lefedettseg_579")
)

# 1. Adatminőségi mutatók összekapcsolása

minoseg_642 <- adat_639 |>
  mutate(homeid = as.character(homeid)) |>
  left_join(
    belteri_lefedettseg_565 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, hom_orak, hom_pct),
    by = "homeid"
  ) |>
  left_join(
    belteri_minoseg_567 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        honapok_80_felett,
        legrosszabb_honap_pct
      ),
    by = "homeid"
  ) |>
  left_join(
    gaz_lefedettseg_579 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        osszes_nap,
        hetvegi_lefedettseg_pct,
        hetkoznapi_lefedettseg_pct
      ),
    by = "homeid"
  ) |>
  mutate(
    jo_hom = !is.na(hom_pct) &
      !is.na(honapok_80_felett) &
      hom_pct >= 80 &
      honapok_80_felett >= 2,
    
    jo_gaz = !is.na(osszes_nap) &
      !is.na(hetvegi_lefedettseg_pct) &
      !is.na(hetkoznapi_lefedettseg_pct) &
      osszes_nap >= 60 &
      hetvegi_lefedettseg_pct >= 75 &
      hetkoznapi_lefedettseg_pct >= 75
  )

stopifnot(
  nrow(minoseg_642) == 145,
  !anyDuplicated(minoseg_642$homeid)
)

# 2. Adatminőség klaszterenként

cat("\n--- C3 KLASZTEREK ADATMINŐSÉGE ---\n")

ossz_642 <- minoseg_642 |>
  group_by(C3) |>
  summarise(
    n = n(),
    hom_lefedettseg_median =
      median(hom_pct, na.rm = TRUE),
    gaz_napok_median =
      median(osszes_nap, na.rm = TRUE),
    jo_hom_db = sum(jo_hom),
    jo_gaz_db = sum(jo_gaz),
    mindketto_jo_db = sum(jo_hom & jo_gaz),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(hom_lefedettseg_median, gaz_napok_median),
      ~ round(.x, 2)
    )
  )

print(as.data.frame(ossz_642), row.names = FALSE)

# 3. Hőmérsékleti profil az eredeti
# és jó lefedettségű mintában

cat("\n--- HŐMÉRSÉKLETI ÉRZÉKENYSÉGVIZSGÁLAT ---\n")

hom_642 <- bind_rows(
  minoseg_642 |>
    mutate(minta = "Teljes"),
  
  minoseg_642 |>
    filter(jo_hom) |>
    mutate(minta = "Jó hőmérsékleti lefedettség")
) |>
  group_by(minta, C3) |>
  summarise(
    n = n(),
    hom_median_C =
      median(belteri_hom_C, na.rm = TRUE),
    hideg_orak_median_pct =
      median(hideg_18_pct, na.rm = TRUE),
    hom_18_alatt_db =
      sum(belteri_hom_C < 18, na.rm = TRUE),
    hom_18_alatt_pct =
      100 * mean(belteri_hom_C < 18, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        hom_median_C,
        hideg_orak_median_pct,
        hom_18_alatt_pct
      ),
      ~ round(.x, 2)
    )
  )

print(as.data.frame(hom_642), row.names = FALSE)

# 4. Gázfogyasztási profil az eredeti
# és jó lefedettségű mintában

cat("\n--- GÁZFOGYASZTÁSI ÉRZÉKENYSÉGVIZSGÁLAT ---\n")

gaz_642 <- bind_rows(
  minoseg_642 |>
    mutate(minta = "Teljes"),
  
  minoseg_642 |>
    filter(jo_gaz) |>
    mutate(minta = "Jó gázlefedettség")
) |>
  group_by(minta, C3) |>
  summarise(
    n = n(),
    gaz_5C_median_kWh =
      median(gaz_5C_kWh, na.rm = TRUE),
    gaz_hetvege_median_pct =
      median(
        gaz_hetvegi_kulonbseg_arany,
        na.rm = TRUE
      ),
    hom_median_C =
      median(belteri_hom_C, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        gaz_5C_median_kWh,
        gaz_hetvege_median_pct,
        hom_median_C
      ),
      ~ round(.x, 2)
    )
  )

print(as.data.frame(gaz_642), row.names = FALSE)

# 5. C3–2 összetétele az A modell alapján
# adatminőségi szűrések után

cat("\n--- C3–2 ÖSSZETÉTELE ÉS ADATMINŐSÉGE ---\n")

c3_2_642 <- minoseg_642 |>
  filter(C3 == "2") |>
  group_by(A4) |>
  summarise(
    n = n(),
    jo_hom_db = sum(jo_hom),
    jo_gaz_db = sum(jo_gaz),
    mindketto_jo_db = sum(jo_hom & jo_gaz),
    hom_median_C =
      round(median(belteri_hom_C), 2),
    .groups = "drop"
  )

print(as.data.frame(c3_2_642), row.names = FALSE)

# 6. Mentés

saveRDS(
  list(
    adat = minoseg_642,
    osszefoglalo = ossz_642,
    homerseklet = hom_642,
    gaz = gaz_642,
    C3_2 = c3_2_642
  ),
  "IDEAL_C3_adatminoseg_642.rds"
)





# 643. R-lépés
# Az A és C modell végleges eredményeinek archiválása

library(dplyr)

szukseges_643 <- c(
  "klaszterek_582",
  "fogyasztas_639",
  "lakhatas_javitott_641",
  "serulekenyseg_639",
  "ossz_642",
  "hom_642",
  "gaz_642",
  "atfedes_641",
  "ari_profil_638",
  "jaccard_profil_638",
  "csoport_sulyok_636",
  "sziluett_636"
)

stopifnot(
  all(vapply(
    szukseges_643,
    exists,
    logical(1),
    envir = .GlobalEnv
  ))
)

# 1. Végleges dokumentációs csomag

klaszter_dokumentacio_643 <- list(
  besorolasok = klaszterek_582,
  C3_fogyasztas = fogyasztas_639,
  C3_lakhatas = lakhatas_javitott_641,
  C3_serulekenyseg = serulekenyseg_639,
  C3_adatminoseg = ossz_642,
  C3_homerseklet_erzekenyseg = hom_642,
  C3_gaz_erzekenyseg = gaz_642,
  A4_C3_atfedes = atfedes_641,
  C_stabilitas_ARI = ari_profil_638,
  C_stabilitas_Jaccard = jaccard_profil_638,
  C_sulyozas = csoport_sulyok_636,
  C_sziluett = sziluett_636
)

# 2. Archiválás RDS formátumban

saveRDS(
  klaszter_dokumentacio_643,
  "IDEAL_klaszterelemzes_vegleges_643.rds"
)

# 3. Főbb táblázatok CSV formátumban

write.csv(
  fogyasztas_639,
  "IDEAL_C3_fogyasztasi_profil.csv",
  row.names = FALSE
)

write.csv(
  lakhatas_javitott_641,
  "IDEAL_C3_lakhatasi_profil.csv",
  row.names = FALSE
)

write.csv(
  serulekenyseg_639,
  "IDEAL_C3_serulekenysegi_profil.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame.matrix(atfedes_641),
  "IDEAL_A4_C3_klaszteratfedes.csv",
  row.names = TRUE
)

# 4. Visszaolvasási ellenőrzés

ellenorzes_643 <- readRDS(
  "IDEAL_klaszterelemzes_vegleges_643.rds"
)

stopifnot(
  length(ellenorzes_643) == 12,
  nrow(ellenorzes_643$besorolasok) == 145,
  sum(ellenorzes_643$A4_C3_atfedes) == 145
)

cat("\nA klaszterelemzés archiválása sikeres.\n")
cat("Mentett elemek:",
    paste(names(ellenorzes_643), collapse = ", "),
    "\n")





# 644. R-lépés
# Fordított klaszterezés: adatforrások és változók

library(dplyr)

forrasok_644 <- c(
  "reverse_survey_207",
  "indexek_612",
  "lakas_615",
  "kozos_adat_570",
  "klaszterek_582"
)

# 1. Forrásadatok szerkezete

for (nm in forrasok_644) {
  
  cat("\n====================================\n")
  cat("OBJEKTUM:", nm, "\n")
  cat("====================================\n")
  
  if (!exists(nm, envir = .GlobalEnv)) {
    cat("Az objektum nem található.\n")
    next
  }
  
  x <- get(nm, envir = .GlobalEnv)
  
  cat("Típus:", paste(class(x), collapse = ", "), "\n")
  
  if (!is.data.frame(x)) next
  
  cat("Méret:", nrow(x), "x", ncol(x), "\n")
  
  cat("\nVáltozók:\n")
  print(names(x))
  
  if ("homeid" %in% names(x)) {
    cat(
      "\nEgyedi háztartások:",
      n_distinct(x$homeid),
      "\n"
    )
  }
}

# 2. A korábbi fordított klaszterezés
# és az új indexek lehetséges bemeneti változói

jeloltek_644 <- c(
  "hometype",
  "residents_clean",
  "build_era_group",
  "equivalised_income",
  "letszam",
  "epulettipus",
  "epitesi_idoszak",
  "anyagi_index",
  "energia_index"
)

cat("\n--- JELÖLT VÁLTOZÓK ELÉRHETŐSÉGE ---\n")

elerhetoseg_644 <- list()

for (nm in forrasok_644) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!is.data.frame(x)) next
  
  valtozok <- intersect(jeloltek_644, names(x))
  
  if (length(valtozok) == 0) next
  
  elerhetoseg_644[[nm]] <- bind_rows(
    lapply(valtozok, function(v) {
      
      z <- x[[v]]
      
      data.frame(
        objektum = nm,
        valtozo = v,
        tipus = paste(class(z), collapse = "/"),
        ervenyes_db = sum(!is.na(z)),
        hianyzo_db = sum(is.na(z)),
        kulonbozo_ertekek = n_distinct(
          z, na.rm = TRUE
        )
      )
    })
  )
}

elerhetoseg_644 <- bind_rows(elerhetoseg_644)

print(
  as.data.frame(elerhetoseg_644),
  row.names = FALSE
)

# 3. A korábbi társadalmi-kérdőíves
# állomány és az indexek közös háztartásai

cat("\n--- ADATFORRÁSOK ÁTFEDÉSE ---\n")

id_lista_644 <- list()

for (nm in forrasok_644) {
  
  if (!exists(nm, envir = .GlobalEnv)) next
  
  x <- get(nm, envir = .GlobalEnv)
  
  if (!is.data.frame(x) ||
      !"homeid" %in% names(x)) next
  
  id_lista_644[[nm]] <- unique(
    as.character(x$homeid)
  )
}

atfedes_644 <- expand.grid(
  forras1 = names(id_lista_644),
  forras2 = names(id_lista_644),
  stringsAsFactors = FALSE
) |>
  rowwise() |>
  mutate(
    kozos_haztartasok = length(
      intersect(
        id_lista_644[[forras1]],
        id_lista_644[[forras2]]
      )
    )
  ) |>
  ungroup()

print(
  as.data.frame(atfedes_644),
  row.names = FALSE
)

# 4. A kérdőíves indexek közös érvényessége

if (exists("indexek_612")) {
  
  cat("\n--- INDEXEK KÖZÖS ÉRVÉNYESSÉGE ---\n")
  
  print(
    as.data.frame(
      indexek_612 |>
        summarise(
          osszes_haztartas = n_distinct(homeid),
          
          ervenyes_anyagi = sum(
            !is.na(anyagi_index)
          ),
          
          ervenyes_energia = sum(
            !is.na(energia_index)
          ),
          
          mindketto_ervenyes = sum(
            !is.na(anyagi_index) &
              !is.na(energia_index)
          )
        )
    ),
    row.names = FALSE
  )
}

# 5. Eredmény mentése

saveRDS(
  list(
    elerhetoseg = elerhetoseg_644,
    atfedes = atfedes_644,
    id_lista = id_lista_644
  ),
  "IDEAL_forditott_klaszter_adatforrasok_644.rds"
)




# 645. R-lépés
# Fordított hierarchikus klaszterezés:
# társadalmi, lakhatási és survey változók

library(dplyr)
library(cluster)

stopifnot(
  exists("indexek_612"),
  exists("lakas_615"),
  exists("kozos_adat_570")
)

# 1. Háztartási és kérdőíves adatállomány

forditott_645 <- lakas_615 |>
  mutate(homeid = as.character(homeid)) |>
  select(
    homeid,
    letszam,
    epulettipus,
    epitesi_idoszak
  ) |>
  inner_join(
    indexek_612 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        anyagi_index,
        energia_index
      ),
    by = "homeid"
  ) |>
  mutate(
    epitesi_csoport = case_when(
      epitesi_idoszak %in% c(
        "Before 1850",
        "1850-1899",
        "1900-1918"
      ) ~ "1919 előtt",
      
      epitesi_idoszak %in% c(
        "1919-1930",
        "1931-1944"
      ) ~ "1919–1944",
      
      epitesi_idoszak %in% c(
        "1945-1964",
        "1965-1980"
      ) ~ "1945–1980",
      
      epitesi_idoszak %in% c(
        "1981-1990",
        "1991-1995",
        "1996-2001",
        "2002 or later"
      ) ~ "1981-től",
      
      TRUE ~ NA_character_
    )
  ) |>
  filter(
    !is.na(letszam),
    !is.na(epulettipus),
    !is.na(epitesi_csoport),
    !is.na(anyagi_index),
    !is.na(energia_index)
  ) |>
  arrange(homeid)

stopifnot(
  !anyDuplicated(forditott_645$homeid)
)

cat("\n--- ELEMZÉSI MINTA ---\n")
cat("Háztartások száma:", nrow(forditott_645), "\n")

cat(
  "A korábbi fogyasztási mintával közös háztartások:",
  sum(
    forditott_645$homeid %in%
      as.character(kozos_adat_570$homeid)
  ),
  "\n"
)

# 2. A klaszterképző változók
# külön adatmátrixa

X_forditott_645 <- forditott_645 |>
  transmute(
    letszam = as.numeric(letszam),
    epulettipus = factor(epulettipus),
    epitesi_csoport = factor(epitesi_csoport),
    anyagi_index = as.numeric(anyagi_index),
    energia_index = as.numeric(energia_index)
  )

rownames(X_forditott_645) <-
  forditott_645$homeid

stopifnot(
  nrow(X_forditott_645) >= 20,
  !anyNA(X_forditott_645)
)

cat("\n--- KLASZTERKÉPZŐ VÁLTOZÓK ---\n")
print(summary(X_forditott_645))

# 3. Gower-távolság

tav_forditott_645 <- cluster::daisy(
  X_forditott_645,
  metric = "gower"
)

# 4. Hierarchikus klaszterezés
# Average linkage

hc_forditott_645 <- hclust(
  tav_forditott_645,
  method = "average"
)

cat("\n--- KLASZTEREZÉSI MÓDSZER ---\n")
cat("Távolság: Gower\n")
cat("Kapcsolási módszer: average\n")

# 5. Klaszterszámok összehasonlítása

sil_forditott_645 <- bind_rows(
  lapply(2:6, function(k) {
    
    besorolas <- cutree(
      hc_forditott_645,
      k = k
    )
    
    sil <- cluster::silhouette(
      besorolas,
      tav_forditott_645
    )
    
    meretek <- as.integer(
      table(besorolas)
    )
    
    data.frame(
      k = k,
      atlag_silhouette = round(
        mean(sil[, "sil_width"]),
        4
      ),
      negativ_db = sum(
        sil[, "sil_width"] < 0
      ),
      legkisebb_klaszter = min(meretek),
      klasztermeretek = paste(
        meretek,
        collapse = " / "
      )
    )
  })
)

cat("\n--- KLASZTERSZÁMOK ÖSSZEHASONLÍTÁSA ---\n")

print(
  as.data.frame(sil_forditott_645),
  row.names = FALSE
)

# 6. Hierarchikus fa megjelenítése

plot(
  hc_forditott_645,
  labels = FALSE,
  main = "Fordított hierarchikus klaszterezés",
  xlab = "Háztartások",
  ylab = "Gower-távolság",
  sub = ""
)

# 7. Objektumok mentése

saveRDS(
  list(
    adat = forditott_645,
    bemenet = X_forditott_645,
    tavolsag = tav_forditott_645,
    hierarchia = hc_forditott_645,
    sziluettek = sil_forditott_645
  ),
  "IDEAL_forditott_hierarchikus_645.rds"
)




# 646. R-lépés
# Fordított klaszterezés:
# társadalmi profilok és épülettípus hatása

library(dplyr)
library(cluster)

stopifnot(
  exists("forditott_645"),
  exists("hc_forditott_645"),
  exists("tav_forditott_645"),
  exists("kozos_adat_570")
)

# 1. Klaszterbesorolások létrehozása

besorolas_646 <- forditott_645 |>
  mutate(
    F2 = as.character(
      cutree(hc_forditott_645, k = 2)[homeid]
    ),
    F4 = as.character(
      cutree(hc_forditott_645, k = 4)[homeid]
    ),
    F6 = as.character(
      cutree(hc_forditott_645, k = 6)[homeid]
    )
  )

stopifnot(
  nrow(besorolas_646) == 172,
  !anyNA(besorolas_646$F6)
)

# 2. Az épülettípus szerepe

cat("\n--- 2 KLASZTER ÉS ÉPÜLETTÍPUS ---\n")
print(table(
  besorolas_646$F2,
  besorolas_646$epulettipus
))

cat("\n--- 6 KLASZTER ÉS ÉPÜLETTÍPUS ---\n")
print(table(
  besorolas_646$F6,
  besorolas_646$epulettipus
))

cat("\n--- 6 KLASZTER ÉS ÉPÜLETKOR ---\n")
print(table(
  besorolas_646$F6,
  besorolas_646$epitesi_csoport
))

# 3. Nulla háztartáslétszám ellenőrzése

cat("\n--- NULLA HÁZTARTÁSLÉTSZÁM ---\n")

print(
  as.data.frame(
    besorolas_646 |>
      filter(letszam == 0) |>
      select(
        homeid, letszam, epulettipus,
        anyagi_index, energia_index,
        F2, F4, F6
      )
  ),
  row.names = FALSE
)

# 4. Egységes profilok 2, 4 és 6 klaszterhez

profilok_646 <- bind_rows(
  lapply(c("F2", "F4", "F6"), function(nev) {
    
    besorolas_646 |>
      group_by(klaszter = .data[[nev]]) |>
      summarise(
        megoldas = nev,
        n = n(),
        letszam_median = median(letszam),
        letszam_atlag = mean(letszam),
        lakas_pct = 100 * mean(
          epulettipus == "flat"
        ),
        regi_epulet_pct = 100 * mean(
          epitesi_csoport == "1919 előtt"
        ),
        anyagi_median = median(anyagi_index),
        energia_median = median(energia_index),
        pozitiv_energia_pct = 100 * mean(
          energia_index > 0
        ),
        .groups = "drop"
      )
  })
) |>
  mutate(
    across(
      where(is.numeric) & !any_of("n"),
      ~ round(.x, 3)
    )
  ) |>
  select(megoldas, klaszter, everything()) |>
  arrange(megoldas, as.integer(klaszter))

cat("\n--- TÁRSADALMI ÉS SURVEY PROFILOK ---\n")

print(
  as.data.frame(profilok_646),
  row.names = FALSE
)

# 5. A hat klaszter egyedi sziluettjei

cl6_646 <- cutree(
  hc_forditott_645, k = 6
)

sil6_646 <- cluster::silhouette(
  cl6_646, tav_forditott_645
)

sil_profil_646 <- data.frame(
  klaszter = as.character(sil6_646[, "cluster"]),
  silhouette = sil6_646[, "sil_width"]
) |>
  group_by(klaszter) |>
  summarise(
    n = n(),
    silhouette_atlag = round(
      mean(silhouette), 3
    ),
    negativ_db = sum(silhouette < 0),
    .groups = "drop"
  ) |>
  arrange(as.integer(klaszter))

cat("\n--- 6 KLASZTER: ELKÜLÖNÜLÉS ---\n")

print(
  as.data.frame(sil_profil_646),
  row.names = FALSE
)

# 6. Fogyasztási adatok elérhetősége

cat("\n--- FOGYASZTÁSI ADATOK LEFEDETTSÉGE ---\n")

lefedettseg_646 <- besorolas_646 |>
  mutate(
    van_fogyasztas = homeid %in%
      as.character(kozos_adat_570$homeid)
  ) |>
  group_by(F6) |>
  summarise(
    osszes = n(),
    fogyasztassal = sum(van_fogyasztas),
    fogyasztas_pct = round(
      100 * mean(van_fogyasztas), 1
    ),
    .groups = "drop"
  )

print(
  as.data.frame(lefedettseg_646),
  row.names = FALSE
)

# 7. Mentés

saveRDS(
  list(
    besorolas = besorolas_646,
    profilok = profilok_646,
    silhouette = sil_profil_646,
    fogyasztas_lefedettseg = lefedettseg_646
  ),
  "IDEAL_forditott_profilok_646.rds"
)




# 647. R-lépés
# Anyagi és kérdőíves alapú fordított klaszterezés

library(dplyr)
library(cluster)

stopifnot(
  exists("forditott_645"),
  exists("kozos_adat_570")
)

# 1. A két klaszterképző index

valtozok_647 <- c(
  "anyagi_index",
  "energia_index"
)

X_nyers_647 <- forditott_645 |>
  select(all_of(valtozok_647)) |>
  as.matrix()

rownames(X_nyers_647) <- forditott_645$homeid

stopifnot(
  nrow(X_nyers_647) == 172,
  !anyNA(X_nyers_647),
  all(apply(X_nyers_647, 2, sd) > 0)
)

# 2. Standardizálás
# Mindkét index azonos súlyt kap

X_forditott_647 <- scale(X_nyers_647)

# 3. Hierarchikus klaszterezés

tav_forditott_647 <- dist(
  X_forditott_647,
  method = "euclidean"
)

hc_forditott_647 <- hclust(
  tav_forditott_647,
  method = "ward.D2"
)

# 4. Klaszterszámok összehasonlítása

sil_forditott_647 <- bind_rows(
  lapply(2:6, function(k) {
    
    cl <- cutree(
      hc_forditott_647,
      k = k
    )
    
    sil <- cluster::silhouette(
      cl,
      tav_forditott_647
    )
    
    meretek <- as.integer(table(cl))
    
    data.frame(
      k = k,
      atlag_silhouette = round(
        mean(sil[, "sil_width"]), 4
      ),
      negativ_db = sum(
        sil[, "sil_width"] < 0
      ),
      legkisebb_klaszter = min(meretek),
      klasztermeretek = paste(
        meretek,
        collapse = " / "
      )
    )
  })
)

cat("\n--- KLASZTERSZÁMOK ---\n")

print(
  as.data.frame(sil_forditott_647),
  row.names = FALSE
)

# 5. Indexek eloszlása és nullás értékei

cat("\n--- AZ INDEXEK ELOSZLÁSA ---\n")

print(
  summary(forditott_645[, valtozok_647])
)

cat(
  "\nNullás energiaindexű háztartások:",
  sum(forditott_645$energia_index == 0),
  "\n"
)

# 6. Klaszterprofilok 2–6 klaszter mellett

profilok_647 <- bind_rows(
  lapply(2:6, function(k) {
    
    cl <- cutree(
      hc_forditott_647,
      k = k
    )
    
    forditott_645 |>
      mutate(
        klaszter = as.character(
          cl[homeid]
        )
      ) |>
      group_by(klaszter) |>
      summarise(
        k = k,
        n = n(),
        
        anyagi_median =
          median(anyagi_index),
        
        energia_median =
          median(energia_index),
        
        pozitiv_energia_pct =
          100 * mean(energia_index > 0),
        
        letszam_atlag =
          mean(
            ifelse(letszam > 0, letszam, NA),
            na.rm = TRUE
          ),
        
        lakas_pct =
          100 * mean(epulettipus == "flat"),
        
        regi_epulet_pct =
          100 * mean(
            epitesi_csoport == "1919 előtt"
          ),
        
        .groups = "drop"
      )
  })
) |>
  mutate(
    across(
      where(is.numeric) & !any_of(c("k", "n")),
      ~ round(.x, 3)
    )
  ) |>
  select(
    k, klaszter, n, everything()
  ) |>
  arrange(k, as.integer(klaszter))

cat("\n--- ANYAGI ÉS SURVEY KLASZTERPROFILOK ---\n")

print(
  as.data.frame(profilok_647),
  row.names = FALSE
)

# 7. Fogyasztási adatok elérhetősége
# a 3 és 4 klaszteres megoldásban

cat("\n--- FOGYASZTÁSI LEFEDETTSÉG ---\n")

for (k in c(3, 4)) {
  
  cl <- cutree(
    hc_forditott_647,
    k = k
  )
  
  lefedettseg <- forditott_645 |>
    mutate(
      klaszter = as.character(cl[homeid]),
      van_fogyasztas =
        homeid %in% kozos_adat_570$homeid
    ) |>
    group_by(klaszter) |>
    summarise(
      n = n(),
      fogyasztassal = sum(van_fogyasztas),
      .groups = "drop"
    )
  
  cat("\nk =", k, "\n")
  
  print(
    as.data.frame(lefedettseg),
    row.names = FALSE
  )
}

# 8. Mentés

saveRDS(
  list(
    adat = forditott_645,
    bemenet = X_forditott_647,
    tavolsag = tav_forditott_647,
    hierarchia = hc_forditott_647,
    sziluettek = sil_forditott_647,
    profilok = profilok_647
  ),
  "IDEAL_forditott_anyagi_survey_647.rds"
)




# 648. R-lépés
# Fordított klaszterek külső fogyasztási profiljai

library(dplyr)

stopifnot(
  exists("forditott_645"),
  exists("hc_forditott_647"),
  exists("kozos_adat_570"),
  exists("belteri_profil_568")
)

# 1. Három- és négyklaszteres besorolások

forditott_besorolas_648 <- forditott_645 |>
  mutate(
    homeid = as.character(homeid),
    S_k3 = as.character(
      cutree(hc_forditott_647, k = 3)[homeid]
    ),
    S_k4 = as.character(
      cutree(hc_forditott_647, k = 4)[homeid]
    )
  )

# 2. Fogyasztási és hőmérsékleti adatok

forditott_adat_648 <- forditott_besorolas_648 |>
  left_join(
    kozos_adat_570 |>
      mutate(homeid = as.character(homeid)) |>
      select(
        homeid,
        atlag_W,
        hetkoznapi_alap_W,
        cv_W,
        gaz_5C_kWh,
        gaz_hofok_erzekenyseg,
        gaz_hetvegi_kulonbseg_arany,
        belteri_hom_C,
        belteri_para_pct
      ),
    by = "homeid"
  ) |>
  left_join(
    belteri_profil_568 |>
      mutate(homeid = as.character(homeid)) |>
      select(homeid, hideg_18_pct),
    by = "homeid"
  )

stopifnot(
  nrow(forditott_adat_648) == 172,
  !anyDuplicated(forditott_adat_648$homeid),
  !anyNA(forditott_adat_648$S_k4)
)

# 3. Biztonságos mediánszámítás

median_648 <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  median(x, na.rm = TRUE)
}

# 4. Mindkét felosztás külső profiljai

profil_648 <- bind_rows(
  lapply(c("S_k3", "S_k4"), function(nev) {
    
    forditott_adat_648 |>
      group_by(klaszter = .data[[nev]]) |>
      summarise(
        megoldas = nev,
        n_ossz = n(),
        
        n_fogyasztas = sum(!is.na(atlag_W)),
        n_gaz = sum(!is.na(gaz_5C_kWh)),
        n_hom = sum(!is.na(belteri_hom_C)),
        
        villany_W = median_648(atlag_W),
        alap_W = median_648(hetkoznapi_alap_W),
        cv_W = median_648(cv_W),
        
        gaz_5C_kWh = median_648(gaz_5C_kWh),
        gaz_hofok = median_648(
          gaz_hofok_erzekenyseg
        ),
        gaz_hetvege = median_648(
          gaz_hetvegi_kulonbseg_arany
        ),
        
        hom_C = median_648(belteri_hom_C),
        para_pct = median_648(belteri_para_pct),
        hideg_orak_pct = median_648(hideg_18_pct),
        
        hom_18_alatt_db = sum(
          belteri_hom_C < 18,
          na.rm = TRUE
        ),
        
        .groups = "drop"
      )
  })
) |>
  mutate(
    fogyasztasi_lefedettseg_pct =
      100 * n_fogyasztas / n_ossz,
    
    hom_18_alatt_pct = if_else(
      n_hom > 0,
      100 * hom_18_alatt_db / n_hom,
      NA_real_
    ),
    
    across(
      c(
        villany_W, alap_W, cv_W,
        gaz_5C_kWh, gaz_hofok, gaz_hetvege,
        hom_C, para_pct, hideg_orak_pct,
        fogyasztasi_lefedettseg_pct,
        hom_18_alatt_pct
      ),
      ~ round(.x, 2)
    )
  ) |>
  select(
    megoldas, klaszter, n_ossz,
    n_fogyasztas, n_gaz, n_hom,
    everything()
  ) |>
  arrange(megoldas, as.integer(klaszter))

# 5. Fogyasztási összehasonlítás

cat("\n--- FORDÍTOTT KLASZTEREK: FOGYASZTÁS ---\n")

print(
  as.data.frame(
    profil_648 |>
      select(
        megoldas, klaszter,
        n_ossz, n_fogyasztas,
        fogyasztasi_lefedettseg_pct,
        villany_W, alap_W, cv_W,
        gaz_5C_kWh, gaz_hofok, gaz_hetvege
      )
  ),
  row.names = FALSE
)

# 6. Beltéri hőmérsékleti összehasonlítás

cat("\n--- FORDÍTOTT KLASZTEREK: BELTÉRI KÖRNYEZET ---\n")

print(
  as.data.frame(
    profil_648 |>
      select(
        megoldas, klaszter,
        n_hom,
        hom_C, para_pct, hideg_orak_pct,
        hom_18_alatt_db, hom_18_alatt_pct
      )
  ),
  row.names = FALSE
)

# 7. A négyklaszteres megoldás
# társadalmi profilja

cat("\n--- NÉGY KLASZTER: TÁRSADALMI PROFIL ---\n")

tarsadalmi_648 <- forditott_adat_648 |>
  group_by(S_k4) |>
  summarise(
    n = n(),
    
    anyagi_median = median(anyagi_index),
    energia_median = median(energia_index),
    
    pozitiv_energia_pct =
      100 * mean(energia_index > 0),
    
    letszam_atlag = mean(
      ifelse(letszam > 0, letszam, NA_real_),
      na.rm = TRUE
    ),
    
    lakas_pct =
      100 * mean(epulettipus == "flat"),
    
    regi_epulet_pct =
      100 * mean(epitesi_csoport == "1919 előtt"),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric) & !any_of("n"),
      ~ round(.x, 3)
    )
  )

print(
  as.data.frame(tarsadalmi_648),
  row.names = FALSE
)

# 8. Mintaellenőrzés

cat("\n--- MINTAELLENŐRZÉS ---\n")

cat(
  "Társadalmi-kérdőíves háztartások:",
  nrow(forditott_adat_648), "\n"
)

cat(
  "Fogyasztási adattal rendelkező háztartások:",
  sum(!is.na(forditott_adat_648$atlag_W)),
  "\n"
)

# 9. Mentés

saveRDS(
  list(
    adat = forditott_adat_648,
    profil = profil_648,
    tarsadalmi = tarsadalmi_648
  ),
  "IDEAL_forditott_fogyasztasi_profil_648.rds"
)
