# =====================================================================
# 743. R-lépés – Befolyásolhatta-e az IDEAL visszajelző kísérlete
#   (kontroll / kísérleti / enhanced csoport) az eredményeket?
#
#   Háttér (Pullinger és munkatársai 2021): a 216 standard háztartást
#   véletlenszerűen, jövedelem és háztartásméret szerinti cellákon belül
#   sorolták kontroll vagy kísérleti csoportba, havonta, a telepítést
#   követő hónap 15-e körül. A kontrollcsoport is kapott alap visszajelzést
#   (a kötelező okosmérő-kijelző funkcióit utánzó appot), a kísérleti csoport
#   emellett további kijelzéseket, tanácsokat és kihívásokat. A két app
#   2017. március 15-től tért el. A 39 enhanced háztartás nem vett részt
#   a kísérletben, de elsőként kapta meg a kísérleti funkciókat.
#
#   Ellenőrzések:
#     1. Csoportösszetétel a mintákban (255, 148, 145, 119)
#     2. Mikor kerültek csoportba a GAMM-minta háztartásai (a vizsgált
#        időszak 2017.11.01-jén kezdődik)
#     3. Klasztertagság és csoport kapcsolata (Fisher)
#     4. Indexek, beltéri hőmérséklet, gázfogyasztás csoportonként
#     5. GAMM érzékenységvizsgálat: a végleges (716) modell kiegészítve
#        a csoporttal és a csoport × kültéri hőmérséklet taggal
#        (FIGYELEM: ez egy teljes GAMM-illesztés, a 716-hoz hasonló ideig tart;
#        ha nem kell, állítsd gamm_futtatas_743 <- FALSE-ra)
#
# Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

library(dplyr)
library(readr)
library(mgcv)

gamm_futtatas_743 <- TRUE

szor <- function(a, b) a / (1 / b)
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szazalek <- function(x) round(mean(x, na.rm = TRUE) / 0.01, 1)
if (!exists("szalak")) szalak <- max(1, parallel::detectCores() - 1)

if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))


# 1. Csoportok és minták --------------------------------------------------

# A besorolás dátuma a cohortid végéről ([csoport]_[dátum])
datum_ki <- function(x) {
  s <- vapply(strsplit(as.character(x), "_", fixed = TRUE), function(r) r[length(r)], character(1))
  d <- suppressWarnings(as.Date(s, format = "%Y-%m-%d"))
  i <- is.na(d)
  d[i] <- suppressWarnings(as.Date(s[i], format = "%Y%m%d"))
  d
}

home <- read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE) |>
  transmute(homeid = hid(homeid), study_class, cohortid,
            starttime = as.Date(substr(as.character(starttime), 1, 10)),
            besorolas_datum = datum_ki(cohortid),
            csoport = factor(study_class, levels = c("control", "treatment", "enhanced"),
                             labels = c("kontroll", "kísérleti", "enhanced")))
cat("Csoportok a teljes mintában:\n"); print(table(home$csoport, useNA = "ifany"))
cat("Példa cohortid értékek:", head(unique(home$cohortid), 4), "\n")
cat("Besorolás dátuma kiolvasható:", sum(!is.na(home$besorolas_datum)), "háztartásnál\n")

r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
mintak <- list(
  teljes_255 = home$homeid,
  gamm_148 = unique(hid(r700$minta_gamm148)),
  klaszter_145 = unique(hid(r700$klaszter_kieg$homeid)),
  koltsegteher_119 = if (file.exists("IDEAL_koltsegteher_741.rds"))
    unique(readRDS("IDEAL_koltsegteher_741.rds")$adat$homeid) else NULL
)
mintak <- Filter(Negate(is.null), mintak)

cat("\n--- 1. CSOPORTÖSSZETÉTEL A MINTÁKBAN (n és %) ---\n")
print(do.call(rbind, lapply(names(mintak), function(m) {
  t <- table(home$csoport[home$homeid %in% mintak[[m]]])
  data.frame(minta = m, kontroll = t[["kontroll"]], kisérleti = t[["kísérleti"]], enhanced = t[["enhanced"]],
             kontroll_pct = round(t[["kontroll"]] / sum(t) / 0.01, 1),
             kiserleti_pct = round(t[["kísérleti"]] / sum(t) / 0.01, 1),
             enhanced_pct = round(t[["enhanced"]] / sum(t) / 0.01, 1))
})), row.names = FALSE)


# 2. Mikor kerültek csoportba a GAMM-minta háztartásai? -------------------

kezdet <- as.Date("2017-11-01"); veg <- as.Date("2018-03-31")
h148 <- home |> filter(homeid %in% mintak$gamm_148)
cat("\n--- 2. BESOROLÁS IDEJE (GAMM-minta, 148) ---\n")
cat("Besorolva 2017.11.01 előtt:", sum(h148$besorolas_datum < kezdet, na.rm = TRUE),
    "| a vizsgált időszak alatt:", sum(h148$besorolas_datum >= kezdet & h148$besorolas_datum <= veg, na.rm = TRUE),
    "| később vagy ismeretlen:", sum(is.na(h148$besorolas_datum) | h148$besorolas_datum > veg), "\n")
cat("Telepítés dátuma (148): legkorábbi", format(min(h148$starttime, na.rm = TRUE)),
    "| legkésőbbi", format(max(h148$starttime, na.rm = TRUE)), "\n")
print(table(format(h148$besorolas_datum, "%Y-%m"), h148$csoport, useNA = "ifany"))


# 3. Klasztertagság és csoport -------------------------------------------

kl <- r700$klaszter_kieg |>
  mutate(homeid = hid(homeid), A = paste0("A", A_klaszter), B = paste0("B", B_klaszter)) |>
  left_join(home |> select(homeid, csoport), by = "homeid")
set.seed(743)
for (m in c("A", "B")) {
  cat("\n--- 3.", m, "MODELL KLASZTEREI CSOPORTONKÉNT ---\n")
  t <- table(kl[[m]], kl$csoport)
  print(t)
  cat("Fisher-próba (szimulált p): p =",
      signif(fisher.test(t, simulate.p.value = TRUE, B = 1e4)$p.value, 3), "\n")
}


# 4. Indexek, beltéri hőmérséklet, gáz csoportonként (klaszterminta) -------

leiro <- kl |>
  left_join(readRDS("IDEAL_additiv_index_720.rds")$indexek |>
              transmute(homeid = hid(homeid), anyagi_index = anyagi_eredeti, energia_index = energia_eredeti),
            by = "homeid") |>
  left_join(readRDS("A_C_sulyozasi_osszehasonlitas_570.rds")$adat |>
              transmute(homeid = hid(homeid), belteri_hom_C, gaz_5C_kWh), by = "homeid")
cat("\n--- 4. MEDIÁNOK CSOPORTONKÉNT (145 klaszteres háztartás) ---\n")
print(as.data.frame(leiro |> group_by(csoport) |>
  summarise(n = n(), across(c(anyagi_index, energia_index, belteri_hom_C, gaz_5C_kWh),
                            ~ round(median(.x, na.rm = TRUE), 3)), .groups = "drop")), row.names = FALSE)
cat("Kruskal–Wallis p:\n")
print(sapply(c("anyagi_index", "energia_index", "belteri_hom_C", "gaz_5C_kWh"),
             function(v) signif(kruskal.test(leiro[[v]], leiro$csoport)$p.value, 3)))


# 5. GAMM érzékenységvizsgálat -------------------------------------------

if (gamm_futtatas_743) {
  if (!exists("gamm_710")) {
    gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
      mutate(het_napja = as.integer(format(datum_671, "%u")),
             hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                              levels = c("hetkoznap", "hetvege")),
             hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))
    r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
    kulteri_710 <- r656$idojaras |>
      arrange(location, datetime) |>
      group_by(location) |>
      mutate(kulteri_gord24_C = as.numeric(stats::filter(outdoor_temp_C, rep(1 / 24, 24), sides = 1))) |>
      ungroup() |>
      select(location, datetime, kulteri_gord24_C)
    gamm_710 <- gamm_672 |>
      select(-any_of(c("location", "location.x", "location.y"))) |>
      mutate(homeid_chr = hid(homeid)) |>
      left_join(r656$haztartas_terulet |>
                  transmute(homeid_chr = hid(homeid), location = as.character(location)) |>
                  distinct(), by = "homeid_chr") |>
      left_join(kulteri_710 |> mutate(location = as.character(location)),
                by = c("location", "datetime")) |>
      mutate(homeid = droplevels(factor(homeid)),
             gord24_center = kulteri_gord24_C - 5,
             haz_gord24 = if_else(epulettipus == "house_or_bungalow", gord24_center, 0)) |>
      arrange(homeid, datetime)
    stopifnot(n_distinct(gamm_710$homeid) == 148, !anyNA(gamm_710$kulteri_gord24_C))
    rm(gamm_672, r656, kulteri_710)
  }

  r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
  m716 <- r716$modell

  gamm_743 <- gamm_710 |>
    mutate(homeid_chr = hid(homeid)) |>
    select(-any_of("csoport")) |>
    left_join(home |> select(homeid_chr = homeid, csoport), by = "homeid_chr") |>
    mutate(csoport = droplevels(csoport)) |>
    arrange(homeid, datetime)
  stopifnot(nrow(gamm_743) == nrow(gamm_710), !anyNA(gamm_743$csoport))
  cat("\n--- 5. GAMM: órák csoportonként ---\n"); print(table(gamm_743$csoport))

  keplet_743 <- update(formula(m716), . ~ . + csoport + csoport:gord24_center)
  cat("Képlet:\n"); print(keplet_743)

  t0 <- Sys.time()
  m743 <- bam(keplet_743, data = gamm_743, family = gaussian(), method = "fREML",
              discrete = TRUE, nthreads = szalak, rho = r716$rho,
              AR.start = AR_start_671, knots = list(ora = c(-0.5, 23.5)))
  cat("Illesztési idő:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")

  p_uj <- summary(m743)$p.table; p_regi <- summary(m716)$p.table
  cat("\nA csoport hatása (viszonyítás: kontroll):\n")
  print(round(p_uj[grepl("csoport", rownames(p_uj)), , drop = FALSE], 4))

  kozos <- intersect(rownames(p_regi), rownames(p_uj))
  osszevet_743 <- data.frame(
    tag = kozos,
    becsles_716 = round(p_regi[kozos, 1], 4), p_716 = signif(p_regi[kozos, 4], 3),
    becsles_743 = round(p_uj[kozos, 1], 4), p_743 = signif(p_uj[kozos, 4], 3),
    valtozas = round(p_uj[kozos, 1] - p_regi[kozos, 1], 4), row.names = NULL)
  cat("\nA végleges modell rögzített hatásai a csoporttal és anélkül:\n")
  print(osszevet_743, row.names = FALSE)
  cat("\nIllesztés: dev. expl.", round(summary(m743)$dev.expl / 0.01, 2), "% (716:",
      round(summary(m716)$dev.expl / 0.01, 2), "%) | AIC", round(AIC(m743), 1),
      "(716:", round(AIC(m716), 1), ")\n")

  write.csv2(osszevet_743, "IDEAL_GAMM_visszajelzes_osszevetes_743.csv", row.names = FALSE)
  saveRDS(list(modell = m743, osszevetes = osszevet_743), "IDEAL_GAMM_visszajelzes_743.rds")
}

saveRDS(list(home = home, klaszter = kl, leiro = leiro), "IDEAL_visszajelzes_743.rds")
cat("\nA 743. R-lépés befejeződött.\n")
