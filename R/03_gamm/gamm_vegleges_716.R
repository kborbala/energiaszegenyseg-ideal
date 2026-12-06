# =====================================================================
# 716. R-lépés – A végleges GAMM-specifikáció
#
# A 711–714. lépés alapján:
#   - a ρ-rács minimuma a rács szélén (0,95) volt -> kiterjesztés
#     0,95–0,99 között, 0,01-es lépésekkel;
#   - a nagyobb bázisdimenzió (713) AIC alapján jelentősen jobb;
#   - a 24 órás gördülő átlag kültéri hőmérséklet (714) AIC alapján
#     jobb, mint az órás érték (épületek hőtehetetlensége).
# Végleges modell: nagyobb k + 24 órás gördülő átlag, a kiterjesztett
# rácson választott ρ-val. Érzékenységvizsgálat: ugyanez órás kültéri
# hőmérséklettel. Végül a 215 háztartásos általános modell is.
#
# A 710–715. lépésre épül (gamm_710, gamm_715, keplet_712, illeszt_712,
# simito_tabla, egyutthato_tabla, kor_lag). Semmit nem ír felül.
# =====================================================================

library(dplyr)
library(mgcv)

stopifnot(exists("gamm_710"), exists("keplet_712"), exists("illeszt_712"),
          exists("simito_tabla"), exists("egyutthato_tabla"), exists("kor_lag"))

# A végleges képlet: nagyobb k + 24 órás gördülő átlag
keplet_716 <- function()
  keplet_712(k_kulteri = 30, k_szezon = 35, k_ti = c(10, 12), k_fs = 10,
             kulteri = "kulteri_gord24_C", kozep = "gord24_center",
             haz_inter = "haz_gord24")

# Érzékenységvizsgálati képlet: nagyobb k + órás kültéri hőmérséklet
keplet_716_oras <- function()
  keplet_712(k_kulteri = 30, k_szezon = 35, k_ti = c(10, 12), k_fs = 10)

cat("Végleges képlet:\n"); print(keplet_716())


# 1. Kiterjesztett ρ-rács a végleges képlettel ------------------------
# (az fREML-pontszámok csak azonos képlet mellett hasonlíthatók össze,
# ezért a rácsot a végleges képlettel futtatjuk)

rho_racs_716 <- c(0.93, 0.94, 0.95, 0.96, 0.97, 0.98, 0.99)
rho_fajl_716 <- "IDEAL_GAMM_rho_racs_716.csv"

rho_eredmeny_716 <- if (file.exists(rho_fajl_716)) read.csv2(rho_fajl_716) else
  data.frame(rho = numeric(0), fREML = numeric(0), perc = numeric(0))

legjobb_716 <- NULL; legjobb_rho_716 <- NA
for (r in rho_racs_716) {
  if (any(abs(rho_eredmeny_716$rho - r) < 1e-9)) next
  cat("\nρ =", r, " illesztése...\n")
  t0 <- Sys.time()
  m <- illeszt_712(keplet_716(), gamm_710, rho = r)
  perc <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  rho_eredmeny_716 <- rbind(rho_eredmeny_716,
                            data.frame(rho = r, fREML = as.numeric(m$gcv.ubre), perc = perc))
  write.csv2(rho_eredmeny_716, rho_fajl_716, row.names = FALSE)
  cat("  fREML =", round(m$gcv.ubre, 1), " | idő:", perc, "perc\n")
  if (as.numeric(m$gcv.ubre) <= min(rho_eredmeny_716$fREML)) {
    legjobb_716 <- m; legjobb_rho_716 <- r
  }
  rm(m); gc()
}

rho_eredmeny_716 <- rho_eredmeny_716[order(rho_eredmeny_716$rho), ]
rho_716 <- rho_eredmeny_716$rho[which.min(rho_eredmeny_716$fREML)]
cat("\n--- 716. KITERJESZTETT ρ-RÁCS (végleges képlet) ---\n"); print(rho_eredmeny_716)
cat("Választott ρ:", rho_716, "\n")
if (rho_716 %in% range(rho_racs_716)) cat("FIGYELEM: a minimum ismét a rács szélén van.\n")
plot(rho_eredmeny_716$rho, rho_eredmeny_716$fREML, type = "b",
     xlab = "ρ", ylab = "fREML-pontszám", main = "ρ kiválasztása (végleges képlet)")
abline(v = rho_716, lty = 2, col = "red")


# 2. Végleges modell -------------------------------------------------

gamm_vegleges_716 <- if (!is.null(legjobb_716) && isTRUE(abs(legjobb_rho_716 - rho_716) < 1e-9))
  legjobb_716 else illeszt_712(keplet_716(), gamm_710, rho = rho_716)
rm(legjobb_716); gc()

cat("\n--- 716. VÉGLEGES MODELL ---\n")
print(summary(gamm_vegleges_716))
cat("\nk.check:\n"); print(k.check(gamm_vegleges_716))

acf_716 <- c(lag1 = kor_lag(gamm_vegleges_716, gamm_710, 1),
             lag24 = kor_lag(gamm_vegleges_716, gamm_710, 24))
cat("\nReziduális korreláció:", round(acf_716, 3),
    " (712: 0,327 / 0,230; 672: ≈0,40 / 0,34)\n")

write.csv2(simito_tabla(gamm_vegleges_716), "IDEAL_GAMM_simitotabla_vegleges_716.csv", row.names = FALSE)
write.csv2(egyutthato_tabla(gamm_vegleges_716), "IDEAL_GAMM_egyutthatok_vegleges_716.csv", row.names = FALSE)
writeLines(c(paste(deparse(formula(gamm_vegleges_716), width.cutoff = 500), collapse = " "),
             paste("rho =", rho_716)),
           "IDEAL_GAMM_modellkeplet_vegleges_716.txt")


# 3. Érzékenységvizsgálat: ugyanez órás kültéri hőmérséklettel -------

gamm_oras_716 <- illeszt_712(keplet_716_oras(), gamm_710, rho = rho_716)

kulcs_716 <- "anyagi|energia|epulettipus|epites_kat|letszam|haz_|hetvegehetvege"
osszevet_716 <- full_join(
  egyutthato_tabla(gamm_vegleges_716) |> filter(grepl(kulcs_716, tag)) |>
    mutate(tag = sub("gord24_center", "kulteri", sub("haz_gord24", "haz_kulteri", tag))) |>
    select(tag, becsles_gord24 = becsles, se_gord24 = se, p_gord24 = p),
  egyutthato_tabla(gamm_oras_716) |> filter(grepl(kulcs_716, tag)) |>
    mutate(tag = sub("outdoor_center", "kulteri", tag)) |>
    select(tag, becsles_oras = becsles, se_oras = se, p_oras = p),
  by = "tag"
)
cat("\n--- Rögzített hatások: 24 órás gördülő átlag vs. órás kültéri ---\n")
print(osszevet_716)
cat("AIC: gördülő", round(AIC(gamm_vegleges_716), 1), " | órás", round(AIC(gamm_oras_716), 1), "\n")

# Kültéri hatás −3, 0 és 10 °C-on az 5 °C-hoz képest, 95%-os sávval
kulteri_hatas_ci <- function(m, valtozo) {
  nd <- gamm_710[rep(1, 4), ]; nd[[valtozo]] <- c(-3, 0, 5, 10)
  X <- predict(m, nd, type = "lpmatrix")
  oszl <- grep(paste0("^s\\(", valtozo, "\\)"), colnames(X))
  D <- X[c(1, 2, 4), oszl, drop = FALSE] - X[rep(3, 3), oszl, drop = FALSE]
  b <- coef(m)[oszl]; V <- vcov(m)[oszl, oszl]
  est <- drop(D %*% b); se <- sqrt(rowSums((D %*% V) * D))
  data.frame(kulteri_C = c(-3, 0, 10), elteres_C = round(est, 3),
             also95 = round(est - 1.96 * se, 3), felso95 = round(est + 1.96 * se, 3))
}
cat("\nKültéri hatás (gördülő átlag), °C, 5 °C-hoz képest:\n")
print(kulteri_hatas_ci(gamm_vegleges_716, "kulteri_gord24_C"))
cat("\nKültéri hatás (órás), °C, 5 °C-hoz képest:\n")
print(kulteri_hatas_ci(gamm_oras_716, "outdoor_temp_C"))

# A kültéri simító ábrája a végleges modellből
plot(gamm_vegleges_716, select = 1, shade = TRUE, rug = FALSE,
     xlab = "Kültéri hőmérséklet, 24 órás gördülő átlag (°C)",
     ylab = "Becsült hatás a beltéri hőmérsékletre (°C)")
abline(h = 0, lty = 3)

saveRDS(list(modell = gamm_vegleges_716, oras = gamm_oras_716, rho_racs = rho_eredmeny_716,
             rho = rho_716, acf = acf_716, osszevetes = osszevet_716),
        "IDEAL_GAMM_vegleges_716.rds")


# 4. A 215 háztartásos általános modell a végleges szerkezettel -------

if (!exists("gamm_715")) {
  gamm_715 <- readRDS("IDEAL_GAMM_kibovitett_215_679.rds")$modelladat |>
    mutate(homeid = droplevels(factor(homeid)), outdoor_center = outdoor_temp_C - 5) |>
    arrange(homeid, datetime)
}
if (!exists("kulteri_710")) stop("Futtasd előbb a 710. lépést (kulteri_710).")

gamm_715g <- gamm_715 |>
  select(-any_of(c("location", "location.x", "location.y"))) |>
  mutate(homeid_chr = paste0("home", gsub("\\D", "", as.character(homeid)))) |>
  left_join(home_geo_656 |>
              transmute(homeid_chr = paste0("home", gsub("\\D", "", as.character(homeid))),
                        location = as.character(location)) |> distinct(),
            by = "homeid_chr") |>
  left_join(kulteri_710 |> mutate(location = as.character(location)),
            by = c("location", "datetime")) |>
  mutate(gord24_center = kulteri_gord24_C - 5) |>
  arrange(homeid, datetime)
stopifnot(nrow(gamm_715g) == nrow(gamm_715), !anyNA(gamm_715g$kulteri_gord24_C))

gamm_215_716 <- bam(
  temperature_C ~
    s(kulteri_gord24_C, k = 30) +
    s(ora, bs = "cc", k = 16) +
    s(nap_szezon, k = 35) +
    ti(ora, nap_szezon, bs = c("cc", "cr"), k = c(10, 12)) +
    hetvege +
    s(ora, by = hetvege_rend, bs = "cc", k = 10) +
    s(homeid, gord24_center, bs = "re") +
    s(ora, homeid, bs = "fs", xt = list(bs = "cc"), k = 10),
  data = gamm_715g, family = gaussian(), method = "fREML",
  discrete = TRUE, nthreads = szalak, rho = rho_716,
  AR.start = AR_start_679, knots = list(ora = c(-0.5, 23.5))
)

cat("\n--- 716. 215 HÁZTARTÁS, VÉGLEGES SZERKEZET ---\n")
print(summary(gamm_215_716))
write.csv2(simito_tabla(gamm_215_716), "IDEAL_GAMM_simitotabla_215_vegleges_716.csv", row.names = FALSE)

nd215 <- gamm_715g[rep(1, 4), ]; nd215$kulteri_gord24_C <- c(-3, 0, 5, 10)
p215 <- predict(gamm_215_716, nd215, type = "terms")[, "s(kulteri_gord24_C)"]
cat("\nKültéri hatás (215 háztartás, gördülő átlag), °C, 5 °C-hoz képest:\n")
print(round(p215 - p215[3], 3))
acf_215_716 <- c(lag1 = kor_lag(gamm_215_716, gamm_715g, 1),
                 lag24 = kor_lag(gamm_215_716, gamm_715g, 24))
cat("Reziduális korreláció (215):", round(acf_215_716, 3), "\n")

saveRDS(list(modell = gamm_215_716, acf = acf_215_716, rho = rho_716),
        "IDEAL_GAMM_215_vegleges_716.rds")

cat("\nA 716. R-lépés befejeződött.\n")
