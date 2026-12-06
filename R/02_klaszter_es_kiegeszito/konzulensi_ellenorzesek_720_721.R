# =====================================================================
# 720–721. R-lépés – A konzulens által kért ellenőrzések
#
#   720: Egyszerű additív indexek
#        - a két index újraszámolása a nyers válaszokból,
#        - additív változat: a komponensek lineáris pontozása,
#          egyszerű átlaga,
#        - összevetés: korreláció, klaszterenkénti mediánok,
#          GAMM újraillesztése additív indexekkel (716-os szerkezet).
#   721: Szelekciós torzítás
#        - a klaszter- (145), a fő GAMM- (148) és az általános
#          GAMM-minta (215) háztartásai a kimaradtakhoz képest
#          jövedelmi sáv, ekvivalált jövedelem, létszám, épülettípus
#          és építési időszak szerint.
#
# Futtatás (a mappából, a többi mentett .rds mellett):
#   sink("kimenet_720_721.txt", split = TRUE)
#   source("konzulensi_ellenorzesek_720_721.R", encoding = "UTF-8", echo = TRUE)
#   sink()
#
# A 721. rész gyors (pár másodperc), a 720. részben a GAMM-illesztés
# a 716-oshoz hasonlóan hosszabb ideig tart. Ha előbb csak a gyors
# részeket szeretnéd, állítsd FALSE-ra:
gamm_futtatas_720 <- TRUE
#
# Semmit nem ír felül, minden objektum és fájl _720 / _721 végű.
# =====================================================================

library(dplyr)
library(readr)
library(mgcv)

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
# Szorzás csillag nélkül (a csillag másoláskor elveszhet): a / (1 / b) = a szorozva b-vel
szor <- function(a, b) a / (1 / b)
szalak <- max(1, parallel::detectCores() - 1)

# Az IDEAL metaadatok helye (mint a 700. lépésben)
if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))


# =====================================================================
# 0. A minták háztartáslistái
# =====================================================================

r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
minta_148 <- unique(hid(r700$minta_gamm148))
klaszter_145 <- r700$klaszter_kieg |> select(homeid, A_klaszter, B_klaszter) |>
  mutate(homeid = hid(homeid))
minta_145 <- unique(klaszter_145$homeid)
minta_215 <- unique(hid(readRDS("IDEAL_GAMM_kibovitett_215_679.rds")$modelladat$homeid))

stopifnot(length(minta_148) == 148, length(minta_145) == 145, length(minta_215) == 215)
cat("Minták: klaszter", length(minta_145), "| GAMM", length(minta_148),
    "| általános GAMM", length(minta_215), "\n")


# =====================================================================
# 720. Additív indexek
# =====================================================================

r608 <- readRDS("IDEAL_index_iranyhelyes_608.rds")

energia_szeles_720 <- r608$energia |>
  mutate(homeid = hid(homeid)) |>
  select(homeid, valtozo, legsulyosabb_valasz) |>
  tidyr::pivot_wider(names_from = valtozo, values_from = legsulyosabb_valasz)

index_720 <- r608$jovedelem |>
  transmute(homeid = hid(homeid), jovedelem_sorrend) |>
  left_join(r608$penzugy |> transmute(homeid = hid(homeid), penzugyi_sorrend),
            by = "homeid") |>
  left_join(energia_szeles_720, by = "homeid") |>
  mutate(
    # Jövedelem: 15 sáv, a legalacsonyabb = 1 (mindkét változatban lineáris)
    J = (15 - jovedelem_sorrend) / 14,

    # --- Eredeti pontozás (609–612. lépés) ---
    P_eredeti = ((penzugyi_sorrend - 1) / 4)^3,
    anyagi_eredeti = (1 - szor(1 - J / 2, 1 - P_eredeti / 2)) / 0.75,
    megfiz_e = case_when(affordable_energy_4b_end %in% 1:4 ~ 0,
                         affordable_energy_4b_end == 5 ~ 0.20,
                         affordable_energy_4b_end == 6 ~ 0.55,
                         affordable_energy_4b_end == 7 ~ 1),
    komfort_e = case_when(comfortable_temp_1e_end %in% 1:4 ~ 0,
                          comfortable_temp_1e_end == 5 ~ 0.20,
                          comfortable_temp_1e_end == 6 ~ 0.55,
                          comfortable_temp_1e_end == 7 ~ 1),
    ruha_e = case_when(extra_clothes_need_2g_end %in% 1:4 ~ 0,
                       extra_clothes_need_2g_end == 5 ~ 0.20,
                       extra_clothes_need_2g_end == 6 ~ 0.55,
                       extra_clothes_need_2g_end == 7 ~ 1),
    energia_eredeti = (1 - szor(1 - megfiz_e / 2, 1 - pmax(komfort_e, ruha_e) / 2)) / 0.75,

    # --- Egyszerű additív változat ---
    # minden komponens lineárisan 0–1 közé, majd egyszerű átlag
    P_lin = (penzugyi_sorrend - 1) / 4,
    anyagi_additiv = (J + P_lin) / 2,
    energia_additiv = ((affordable_energy_4b_end - 1) / 6 +
                       (comfortable_temp_1e_end - 1) / 6 +
                       (extra_clothes_need_2g_end - 1) / 6) / 3
  )

# Ellenőrzés: az újraszámolt eredeti index egyezik-e a GAMM-adatban lévővel
gamm_index_720 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
  mutate(homeid = hid(homeid)) |>
  distinct(homeid, anyagi_index, energia_index) |>
  left_join(index_720 |> select(homeid, anyagi_eredeti, energia_eredeti), by = "homeid")

elteres_720 <- c(
  anyagi = max(abs(gamm_index_720$anyagi_index - gamm_index_720$anyagi_eredeti), na.rm = TRUE),
  energia = max(abs(gamm_index_720$energia_index - gamm_index_720$energia_eredeti), na.rm = TRUE)
)
cat("\n--- 720. ELLENŐRZÉS: újraszámolt vs. GAMM-ben használt index (max. eltérés) ---\n")
print(round(elteres_720, 8))
if (any(elteres_720 > 1e-6)) {
  stop("Az újraszámolt index nem egyezik a GAMM-ben használttal, a további lépések nem értelmezhetők.")
}

# 1. A komponensek közötti kapcsolat (az összevonás indoklásához) ------

alfa <- function(d) {                       # Cronbach-alfa, csomag nélkül
  d <- na.omit(as.data.frame(d)); k <- ncol(d)
  szor(k / (k - 1), 1 - sum(sapply(d, var)) / var(rowSums(d)))
}
spearman <- function(x, y) round(cor(x, y, method = "spearman", use = "complete.obs"), 3)

cat("\n--- 720. KOMPONENSEK KAPCSOLATA (255 háztartás, Spearman) ---\n")
cat("Jövedelmi sáv – pénzügyi boldogulás:", spearman(index_720$J, index_720$P_lin), "\n")
print(round(cor(index_720[, c("affordable_energy_4b_end", "comfortable_temp_1e_end",
                              "extra_clothes_need_2g_end")],
                method = "spearman", use = "pairwise.complete.obs"), 3))
cat("Cronbach-alfa, energia (3 állítás):",
    round(alfa(index_720[, c("affordable_energy_4b_end", "comfortable_temp_1e_end",
                             "extra_clothes_need_2g_end")]), 3), "\n")

# 2. Eredeti és additív index egyezése mintánként ----------------------

egyezes <- function(ids, nev) {
  d <- index_720 |> filter(homeid %in% ids)
  data.frame(
    minta = nev,
    n_anyagi = sum(!is.na(d$anyagi_eredeti) & !is.na(d$anyagi_additiv)),
    anyagi_pearson = round(cor(d$anyagi_eredeti, d$anyagi_additiv, use = "complete.obs"), 3),
    anyagi_spearman = spearman(d$anyagi_eredeti, d$anyagi_additiv),
    n_energia = sum(!is.na(d$energia_eredeti) & !is.na(d$energia_additiv)),
    energia_pearson = round(cor(d$energia_eredeti, d$energia_additiv, use = "complete.obs"), 3),
    energia_spearman = spearman(d$energia_eredeti, d$energia_additiv)
  )
}
egyezes_720 <- bind_rows(
  egyezes(index_720$homeid, "Mind (255)"),
  egyezes(minta_145, "Klaszter (145)"),
  egyezes(minta_148, "GAMM (148)")
)
cat("\n--- 720. EREDETI ÉS ADDITÍV INDEX KORRELÁCIÓJA ---\n"); print(egyezes_720)

# A felső negyedbe (legkedvezőtlenebb 25%) sorolt háztartások átfedése
felso <- function(x) x >= quantile(x, 0.75, na.rm = TRUE)
d148 <- index_720 |> filter(homeid %in% minta_148)
cat("\nFelső negyed átfedése a GAMM-mintában (azonos besorolás aránya):\n")
cat("  anyagi:", round(mean(felso(d148$anyagi_eredeti) == felso(d148$anyagi_additiv), na.rm = TRUE), 3),
    " | energia:", round(mean(felso(d148$energia_eredeti) == felso(d148$energia_additiv), na.rm = TRUE), 3), "\n")

# 3. Klaszterenkénti mediánok, mindkét változattal ---------------------

klaszter_index_720 <- klaszter_145 |> left_join(index_720, by = "homeid")
klaszter_osszevet <- function(csop) {
  t <- klaszter_index_720 |>
    group_by(klaszter = .data[[csop]]) |>
    summarise(n = n(),
              anyagi_eredeti = round(median(anyagi_eredeti, na.rm = TRUE), 3),
              anyagi_additiv = round(median(anyagi_additiv, na.rm = TRUE), 3),
              energia_eredeti = round(median(energia_eredeti, na.rm = TRUE), 3),
              energia_additiv = round(median(energia_additiv, na.rm = TRUE), 3),
              .groups = "drop")
  kw <- sapply(c("anyagi_eredeti", "anyagi_additiv", "energia_eredeti", "energia_additiv"),
               function(v) kruskal.test(klaszter_index_720[[v]], factor(klaszter_index_720[[csop]]))$p.value)
  print(t); cat("Kruskal–Wallis p:", paste(names(kw), signif(kw, 3), sep = " = ", collapse = " | "), "\n")
  invisible(list(tabla = t, kw = kw))
}
cat("\n--- 720. KLASZTERENKÉNTI MEDIÁNOK: A MODELL ---\n"); kl_A_720 <- klaszter_osszevet("A_klaszter")
cat("\n--- 720. KLASZTERENKÉNTI MEDIÁNOK: B MODELL ---\n"); kl_B_720 <- klaszter_osszevet("B_klaszter")

# 4. GAMM additív indexekkel (716-os szerkezet, azonos ρ) ---------------

gamm_add_720 <- NULL; osszevet_gamm_720 <- NULL
if (gamm_futtatas_720) {

  # Ha az R-munkamenet közben újraindult, a 710. lépés adatait és a két
  # függvényt itt újraépítjük (illesztés nélkül, gyorsan)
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
  if (!exists("keplet_712")) {
    keplet_712 <- function(k_kulteri = 20, k_szezon = 20, k_ti = c(8, 8), k_fs = 8,
                           kulteri = "outdoor_temp_C", kozep = "outdoor_center",
                           haz_inter = "haz_kulteri") {
      as.formula(paste0(
        "temperature_C ~ anyagi_center + energia_center + epulettipus + epites_kat + letszam_center + ",
        "anyagi_center:", kozep, " + energia_center:", kozep, " + ", haz_inter, " + hetvege + ",
        "s(", kulteri, ", k = ", k_kulteri, ") + ",
        "s(ora, bs = 'cc', k = 16) + ",
        "s(nap_szezon, k = ", k_szezon, ") + ",
        "ti(ora, nap_szezon, bs = c('cc', 'cr'), k = c(", k_ti[1], ", ", k_ti[2], ")) + ",
        "s(ora, by = hetvege_rend, bs = 'cc', k = 10) + ",
        "s(homeid, ", kozep, ", bs = 're') + ",
        "s(ora, homeid, bs = 'fs', xt = list(bs = 'cc'), k = ", k_fs, ")"
      ))
    }
  }
  if (!exists("illeszt_712")) {
    illeszt_712 <- function(keplet, adat, rho) {
      bam(keplet, data = adat, family = gaussian(), method = "fREML",
          discrete = TRUE, nthreads = szalak, rho = rho,
          AR.start = AR_start_671, knots = list(ora = c(-0.5, 23.5)))
    }
  }

  r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
  rho_720 <- r716$rho

  keplet_720 <- keplet_712(k_kulteri = 30, k_szezon = 35, k_ti = c(10, 12), k_fs = 10,
                           kulteri = "kulteri_gord24_C", kozep = "gord24_center",
                           haz_inter = "haz_gord24")

  # Additív indexek központosítása a 148 háztartás átlagával
  add148 <- index_720 |> filter(homeid %in% minta_148) |>
    select(homeid, anyagi_additiv, energia_additiv)
  gamm_720 <- gamm_710 |>
    mutate(homeid_chr = hid(homeid)) |>
    select(-any_of(c("anyagi_additiv", "energia_additiv"))) |>
    left_join(add148, by = c("homeid_chr" = "homeid")) |>
    mutate(anyagi_center = anyagi_additiv - mean(add148$anyagi_additiv),
           energia_center = energia_additiv - mean(add148$energia_additiv)) |>
    arrange(homeid, datetime)
  stopifnot(nrow(gamm_720) == nrow(gamm_710), !anyNA(gamm_720$anyagi_center),
            !anyNA(gamm_720$energia_center))

  cat("\n--- 720. GAMM ADDITÍV INDEXEKKEL, ρ =", rho_720, "---\n")
  t0 <- Sys.time()
  gamm_add_720 <- illeszt_712(keplet_720, gamm_720, rho = rho_720)
  cat("Illesztési idő:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")
  print(summary(gamm_add_720)$p.table)

  # Összevetés a végleges (716) modellel. A két index skálája eltér,
  # ezért a háztartások közötti szórással szorzott hatást is kiírjuk
  # (egy szórásnyi különbség becsült hatása, °C).
  sd_eredeti <- c(anyagi = sd(gamm_index_720$anyagi_index[gamm_index_720$homeid %in% minta_148]),
                  energia = sd(gamm_index_720$energia_index[gamm_index_720$homeid %in% minta_148]))
  sd_additiv <- c(anyagi = sd(add148$anyagi_additiv), energia = sd(add148$energia_additiv))

  kivonat <- function(m, sds, utotag) {
    p <- summary(m)$p.table
    tagok <- c("anyagi_center", "energia_center",
               "anyagi_center:gord24_center", "energia_center:gord24_center")
    tagok <- intersect(tagok, rownames(p))
    data.frame(tag = tagok,
               becsles = round(p[tagok, 1], 4),
               se = round(p[tagok, 2], 4),
               p = signif(p[tagok, 4], 3),
               szorasnyi = round(szor(p[tagok, 1], ifelse(grepl("^anyagi", tagok),
                                                     sds["anyagi"], sds["energia"])), 4),
               row.names = NULL) |>
      rename_with(~ paste0(.x, "_", utotag), -tag)
  }
  osszevet_gamm_720 <- full_join(kivonat(r716$modell, sd_eredeti, "eredeti"),
                                 kivonat(gamm_add_720, sd_additiv, "additiv"), by = "tag")
  cat("\n--- 720. INDEXHATÁSOK: eredeti vs. additív index ---\n")
  cat("(szorasnyi = egy háztartások közötti szórásnyi különbség becsült hatása, °C;\n",
      " az interakcióknál: a kültéri meredekség változása, °C / °C)\n")
  print(osszevet_gamm_720)
  cat("Index-szórások a 148 háztartásban – eredeti:", round(sd_eredeti, 3),
      " | additív:", round(sd_additiv, 3), "\n")
  cat("Deviancia-magyarázat: eredeti", round(summary(r716$modell)$dev.expl / 0.01, 2),
      "% | additív", round(summary(gamm_add_720)$dev.expl / 0.01, 2), "%\n")
  cat("AIC: eredeti", round(AIC(r716$modell), 1), " | additív", round(AIC(gamm_add_720), 1), "\n")

  write.csv2(osszevet_gamm_720, "IDEAL_GAMM_additiv_index_osszevetes_720.csv", row.names = FALSE)
}

saveRDS(list(indexek = index_720, egyezes = egyezes_720, klaszter_A = kl_A_720,
             klaszter_B = kl_B_720, gamm_osszevetes = osszevet_gamm_720,
             gamm_additiv = gamm_add_720),
        "IDEAL_additiv_index_720.rds")
write.csv2(index_720 |> select(homeid, anyagi_eredeti, anyagi_additiv,
                               energia_eredeti, energia_additiv),
           "IDEAL_additiv_index_720.csv", row.names = FALSE)


# =====================================================================
# 721. Szelekciós torzítás: bent maradt vs. kimaradt háztartások
# =====================================================================

home_721 <- read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE) |>
  transmute(
    homeid = hid(homeid),
    jovedelmi_sav = r608$jovedelem$jovedelem_sorrend[match(hid(homeid), hid(r608$jovedelem$homeid))],
    median_alatt = case_when(equivalised_income == "below_median" ~ TRUE,
                             equivalised_income == "above_median" ~ FALSE),
    letszam = if_else(as.numeric(residents) > 0, as.numeric(residents), NA_real_),
    egyszemelyes = letszam == 1,
    haz = case_when(hometype == "house_or_bungalow" ~ TRUE, hometype == "flat" ~ FALSE),
    epites_kat = case_when(
      build_era %in% c("Before 1850", "1850-1899", "1900-1918") ~ "1919 előtt",
      build_era %in% c("1919-1930", "1931-1944") ~ "1919–1944",
      build_era %in% c("1945-1964", "1965-1980") ~ "1945–1980",
      build_era %in% c("1981-1990", "1991-1995", "1996-2001", "2002 or later") ~ "1981 után"
    ),
    epites_kat = factor(epites_kat, levels = c("1919 előtt", "1919–1944", "1945–1980", "1981 után"))
  )
stopifnot(nrow(home_721) == 255)
cat("\nHiányzó értékek a 255 háztartásban:\n")
print(colSums(is.na(home_721[, -1])))

szelekcio <- function(ids, nev) {
  d <- home_721 |> mutate(bent = homeid %in% ids)
  b <- d[d$bent, ]; k <- d[!d$bent, ]
  sor <- function(valtozo, bent_ert, kint_ert, p)
    data.frame(minta = nev, valtozo = valtozo, bent = bent_ert, kimaradt = kint_ert,
               p = signif(p, 3))
  pct <- function(x) paste0(round(mean(x, na.rm = TRUE) / 0.01, 1), "%")
  med <- function(x) as.character(median(x, na.rm = TRUE))
  fisher_p <- function(x) {
    tb <- table(d$bent, x)
    if (all(dim(tb) == 2)) fisher.test(tb)$p.value
    else fisher.test(tb, simulate.p.value = TRUE, B = 20000)$p.value
  }
  ep <- function(x) paste0(names(table(x)), ": ", round(prop.table(table(x)) / 0.01, 0), "%",
                           collapse = "; ")
  bind_rows(
    sor("N", as.character(nrow(b)), as.character(nrow(k)), NA),
    sor("Jövedelmi sáv (medián, 1–15)", med(b$jovedelmi_sav), med(k$jovedelmi_sav),
        wilcox.test(b$jovedelmi_sav, k$jovedelmi_sav, exact = FALSE)$p.value),
    sor("Ekvivalált jövedelem medián alatt", pct(b$median_alatt), pct(k$median_alatt),
        fisher_p(d$median_alatt)),
    sor("Létszám (átlag)", as.character(round(mean(b$letszam, na.rm = TRUE), 2)),
        as.character(round(mean(k$letszam, na.rm = TRUE), 2)),
        wilcox.test(b$letszam, k$letszam, exact = FALSE)$p.value),
    sor("Egyszemélyes háztartás", pct(b$egyszemelyes), pct(k$egyszemelyes),
        fisher_p(d$egyszemelyes)),
    sor("Ház (nem lakás)", pct(b$haz), pct(k$haz), fisher_p(d$haz)),
    sor("Építési időszak", ep(b$epites_kat), ep(k$epites_kat), fisher_p(d$epites_kat))
  )
}

set.seed(721)
szelekcio_721 <- bind_rows(
  szelekcio(minta_145, "Klaszter (145)"),
  szelekcio(minta_148, "GAMM (148)"),
  szelekcio(minta_215, "Általános GAMM (215)")
)

cat("\n--- 721. SZELEKCIÓS TORZÍTÁS: bent maradt vs. kimaradt (a 255-ből) ---\n")
cat("(Wilcoxon-próba a jövedelmi sávra és a létszámra, Fisher-próba a többire;\n",
    " az építési időszaknál szimulált p-érték)\n")
regi_szel <- options(width = 250)
for (mn in unique(szelekcio_721$minta)) {
  cat("\n", mn, "\n")
  print(szelekcio_721 |> filter(minta == mn) |> select(-minta), row.names = FALSE, right = FALSE)
}
options(regi_szel)

write.csv2(szelekcio_721, "IDEAL_szelekcio_721.csv", row.names = FALSE)
saveRDS(list(adat = home_721, tabla = szelekcio_721), "IDEAL_szelekcio_721.rds")

cat("\nA 720–721. R-lépés befejeződött.\n")
