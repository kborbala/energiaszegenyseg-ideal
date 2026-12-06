# =====================================================================
# 747. R-lépés – Concurvity a teljes, végleges modellszerkezeten
#   A végleges (716) modell képlete minden taggal, a háztartásonkénti
#   véletlen meredekséggel és napszaki görbékkel együtt.
#   A concurvity csak a magyarázó változók szerkezetétől függ, az AR(1)
#   paramétertől nem, ezért az illesztés itt AR(1) nélkül fut.
#
#   teljes_adat <- FALSE: az órák véletlen 25%-án (kb. 100 ezer sor),
#                         ez biztosan elfér a memóriában
#   teljes_adat <- TRUE:  mind a kb. 400 ezer órán; ha elfogy a memória,
#                         a kód kiírja, és visszaáll a 25%-os változatra
#
# A Dokumentumok mappából futtasd. Kimenet: IDEAL_concurvity_teljes_747.rds
# Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

teljes_adat <- TRUE

library(dplyr)
library(mgcv)
options(OutDec = ",")
hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
if (!exists("szalak")) szalak <- max(1, parallel::detectCores() - 1)

# Adatok (a gamm_710 újraépítése, ha nincs a munkamenetben)
if (!exists("gamm_710")) {
  cat("A gamm_710 újraépítése...\n")
  r656 <- readRDS("IDEAL_GAMM_teljes_idojaras_656.rds")
  gamm_672 <- readRDS("IDEAL_GAMM_futesi_fomodell_671.rds")$modelladat |>
    mutate(het_napja = as.integer(format(datum_671, "%u")),
           hetvege = factor(if_else(het_napja >= 6, "hetvege", "hetkoznap"),
                            levels = c("hetkoznap", "hetvege")),
           hetvege_rend = ordered(as.character(hetvege), levels = c("hetkoznap", "hetvege")))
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
  rm(gamm_672, kulteri_710, r656); gc()
}

# A végleges képlet (a modellt csak a képletért töltjük be, utána töröljük)
r716 <- readRDS("IDEAL_GAMM_vegleges_716.rds")
keplet_747 <- formula(r716$modell)
rm(r716); gc()
cat("Képlet:\n"); print(keplet_747)

futtat <- function(adat, cimke) {
  cat("\n---", cimke, ":", nrow(adat), "óra ---\n")
  t0 <- Sys.time()
  m <- bam(keplet_747, data = adat, family = gaussian(), method = "fREML",
           discrete = TRUE, nthreads = szalak, knots = list(ora = c(-0.5, 23.5)))
  cat("Illesztés:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")
  t0 <- Sys.time()
  teljes <- concurvity(m, full = TRUE)
  paros <- concurvity(m, full = FALSE)
  cat("Concurvity:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "perc\n")
  list(minta = cimke, n = nrow(adat), teljes = round(teljes, 3),
       paros_worst = round(paros$worst, 3), paros_observed = round(paros$observed, 3))
}

eredmeny <- NULL
if (teljes_adat) {
  eredmeny <- tryCatch(futtat(gamm_710, "minden óra"),
                       error = function(e) {
                         cat("\nA teljes adaton nem futott le:", conditionMessage(e),
                             "\nÁtállok az órák 25%-ára.\n")
                         NULL
                       })
  gc()
}
if (is.null(eredmeny)) {
  set.seed(747)
  resz <- gamm_710[sort(sample(nrow(gamm_710), round(nrow(gamm_710) / 4))), ]
  resz$homeid <- droplevels(resz$homeid)
  eredmeny <- futtat(resz, "az órák 25%-a")
}

cat("\n=== CONCURVITY, TELJES MODELLSZERKEZET (", eredmeny$minta, ") ===\n")
cat("\nEgy görbe a többi összesével szemben (full = TRUE):\n")
print(eredmeny$teljes)

sor <- grep("kulteri_gord24_C", rownames(eredmeny$paros_worst))
cat("\nA kültéri görbe páronként minden taggal, worst:\n")
print(eredmeny$paros_worst[sor, , drop = FALSE])
cat("\nA kültéri görbe páronként minden taggal, observed:\n")
print(eredmeny$paros_observed[sor, , drop = FALSE])

saveRDS(eredmeny, "IDEAL_concurvity_teljes_747.rds")
cat("\nA 747. R-lépés befejeződött.\n")
