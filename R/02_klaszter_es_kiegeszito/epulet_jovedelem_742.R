# =====================================================================
# 742. R-lépés – Építési kor, épülettípus és jövedelem a teljes mintában
#   Kérdés: kik laknak az újabb, illetve a régi lakásokban? A 741. lépés
#   119 háztartásában az 1981 után épült lakásokban élők 57%-a volt
#   alacsony jövedelmű. Ez a teljes IDEAL-mintában (255 háztartás) is
#   így van, vagy csak a kisebb minta sajátossága?
#
#   Jövedelem: income_band (bruttó sáv, 241 háztartásnál ismert),
#     equivalised_income (az IDEAL saját besorolása: a nemzeti medián
#     ekvivalens jövedelem alatt vagy felett), és az anyagi index (720).
#   Mintánként: teljes (255), GAMM (148), klaszter (145), költségteher (119).
#
# Semmit nem ír felül. Csillag nincs benne.
# =====================================================================

library(dplyr)
library(readr)

hid <- function(x) paste0("home", gsub("\\D", "", as.character(x)))
szazalek <- function(x) round(mean(x, na.rm = TRUE) / 0.01, 1)

if (!exists("metadata_path")) {
  hourly_path <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
  data_root <- dirname(dirname(hourly_path))
  metadata_path <- file.path(dirname(data_root), "metadata_and_surveys_extracted")
}
stopifnot(dir.exists(metadata_path))

# Jövedelmi sáv sorszáma (1 = legalacsonyabb, 15 = legmagasabb), a sáv
# alsó határa alapján, a £ jel kódolásától függetlenül
sav_sorszam <- function(x) {
  also <- vapply(x, function(s) {
    if (is.na(s) || s == "Missing") return(NA_real_)
    if (grepl("less than", s)) return(0)
    as.numeric(gsub(",", "", regmatches(s, regexpr("[0-9][0-9,]+", s))))
  }, numeric(1), USE.NAMES = FALSE)
  as.integer(factor(also, levels = sort(unique(also[!is.na(also)]))))
}

home <- read_csv(file.path(metadata_path, "metadata", "home.csv"), show_col_types = FALSE) |>
  transmute(
    homeid = hid(homeid), income_band, hometype,
    epites_kat = case_when(
      build_era %in% c("Before 1850", "1850-1899", "1900-1918") ~ "1919 előtt",
      build_era %in% c("1919-1930", "1931-1944") ~ "1919–1944",
      build_era %in% c("1945-1964", "1965-1980") ~ "1945–1980",
      build_era %in% c("1981-1990", "1991-1995", "1996-2001", "2002 or later") ~ "1981 után"),
    epites_kat = factor(epites_kat, levels = c("1919 előtt", "1919–1944", "1945–1980", "1981 után")),
    tipus = factor(ifelse(hometype == "house_or_bungalow", "családi ház", "lakás")),
    alacsony_jov = case_when(equivalised_income == "below_median" ~ TRUE,
                             equivalised_income == "above_median" ~ FALSE),
    jov_sav = sav_sorszam(income_band)
  ) |>
  left_join(readRDS("IDEAL_additiv_index_720.rds")$indexek |>
              transmute(homeid = hid(homeid), anyagi_index = anyagi_eredeti), by = "homeid")
cat("Háztartások:", nrow(home), "| építési kor ismert:", sum(!is.na(home$epites_kat)),
    "| ekvivalens jövedelem ismert:", sum(!is.na(home$alacsony_jov)),
    "| anyagi index:", sum(!is.na(home$anyagi_index)), "\n")
cat("Jövedelmi sávok száma:", max(home$jov_sav, na.rm = TRUE), "(15 kell)\n")

# Minták
r700 <- readRDS("IDEAL_kiegeszito_metaadatok_700.rds")
mintak <- list(
  teljes_255 = home$homeid,
  gamm_148 = unique(hid(r700$minta_gamm148)),
  klaszter_145 = unique(hid(r700$klaszter_kieg$homeid)),
  koltsegteher_119 = if (file.exists("IDEAL_koltsegteher_741.rds"))
    unique(readRDS("IDEAL_koltsegteher_741.rds")$adat$homeid) else NULL
)
mintak <- Filter(Negate(is.null), mintak)


# 1. Építési kor szerint, mintánként -------------------------------------

kor_tabla <- function(ids) {
  as.data.frame(
    home |> filter(homeid %in% ids, !is.na(epites_kat)) |>
      group_by(epites_kat) |>
      summarise(n = n(),
                alacsony_jov_pct = szazalek(alacsony_jov),
                jov_sav_median = median(jov_sav, na.rm = TRUE),
                anyagi_index_median = round(median(anyagi_index, na.rm = TRUE), 3),
                lakas_pct = szazalek(tipus == "lakás"),
                .groups = "drop"))
}
probak <- function(ids) {
  d <- home |> filter(homeid %in% ids, !is.na(epites_kat))
  f <- d |> filter(!is.na(alacsony_jov))
  c(fisher_alacsony_jov = fisher.test(table(f$epites_kat, f$alacsony_jov), simulate.p.value = TRUE, B = 1e4)$p.value,
    kw_jov_sav = kruskal.test(jov_sav ~ epites_kat, data = d)$p.value,
    kw_anyagi_index = kruskal.test(anyagi_index ~ epites_kat, data = d)$p.value)
}
set.seed(742)
for (m in names(mintak)) {
  cat("\n---", m, ": ÉPÍTÉSI KOR SZERINT ---\n")
  print(kor_tabla(mintak[[m]]), row.names = FALSE)
  cat("p-értékek:\n"); print(signif(probak(mintak[[m]]), 3))
}


# 2. Épülettípus szerint (teljes minta) ----------------------------------

cat("\n--- TELJES MINTA: ÉPÜLETTÍPUS SZERINT ---\n")
print(as.data.frame(
  home |> filter(!is.na(tipus)) |> group_by(tipus) |>
    summarise(n = n(), alacsony_jov_pct = szazalek(alacsony_jov),
              jov_sav_median = median(jov_sav, na.rm = TRUE),
              anyagi_index_median = round(median(anyagi_index, na.rm = TRUE), 3), .groups = "drop")),
  row.names = FALSE)
f <- home |> filter(!is.na(tipus), !is.na(alacsony_jov))
cat("Fisher (alacsony jövedelem ~ típus): p =", signif(fisher.test(table(f$tipus, f$alacsony_jov))$p.value, 3), "\n")


# 3. Építési kor és épülettípus együtt (teljes minta) --------------------

cat("\n--- TELJES MINTA: ÉPÍTÉSI KOR ÉS TÍPUS EGYÜTT (n, alacsony jövedelmű %) ---\n")
print(as.data.frame(
  home |> filter(!is.na(epites_kat), !is.na(tipus)) |>
    group_by(epites_kat, tipus) |>
    summarise(n = n(), alacsony_jov_pct = szazalek(alacsony_jov),
              jov_sav_median = median(jov_sav, na.rm = TRUE), .groups = "drop")),
  row.names = FALSE)

saveRDS(list(adat = home, mintak = mintak), "IDEAL_epulet_jovedelem_742.rds")
cat("\nA 742. R-lépés befejeződött.\n")
