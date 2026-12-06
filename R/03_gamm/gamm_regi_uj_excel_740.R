# =====================================================================
# 740. R-lépés – A régi és az új GAMM-eredmények egy Excel-fájlban
#
#   Régi modellek:  672 (148 háztartás), 679 (215 háztartás)
#   Új modellek:    716 végleges (148 háztartás, 24 órás gördülő átlag)
#                   716 érzékenységvizsgálat (148 háztartás, órás kültéri)
#                   716 végleges szerkezet (215 háztartás)
#
# Semmit nem illeszt újra és semmit nem ír felül, csak a mentett
# .rds és .csv fájlokat olvassa be (ugyanabból a munkakönyvtárból,
# ahonnan a 716. lépést futtattad).
# Kimenet: IDEAL_GAMM_regi_uj_osszehasonlitas_740.xlsx
#
# Lapok:
#   Mi változott        – a két specifikáció különbségei
#   Összefoglaló        – illeszkedés és kültéri hatás egymás mellett
#   Rögzített 148 / 215 – együtthatótáblák régi és új egymás mellett
#   Simítók 148 / 215   – simítótáblák (edf, F, p) egymás mellett
#   Kültéri hatás       – −3, 0, 10 °C az 5 °C-hoz képest, 95%-os sávval
#   ρ-rács, additív index (720), hétvégi eltérés (731), ha megvannak
#   Modellképletek      – a pontos R-képletek és a ρ
#   R output …          – az R summary() kimenete változtatás nélkül
# =====================================================================

library(mgcv)
# Az Excel írásához nem kell Excel a gépen, csak az openxlsx csomag.
# Ha a csomag nincs meg, a kód akkor is lefut, és egy kis .rds fájlba
# menti az összes táblát (IDEAL_GAMM_regi_uj_740_tablak.rds), amiből
# egy másik gépen is elkészíthető az Excel.
van_openxlsx <- requireNamespace("openxlsx", quietly = TRUE)
if (van_openxlsx) library(openxlsx) else
  cat("Az openxlsx csomag nincs telepítve: csak a táblák .rds fájlja készül el.\n")

szor <- function(a, b) a / (1 / b)
kimenet_740 <- "IDEAL_GAMM_regi_uj_osszehasonlitas_740.xlsx"


# 1. Modellek beolvasása -----------------------------------------------
# Ha a modell még az R-munkamenetben van, azt használja, különben a
# mentett fájlból olvassa be.

modell_a_listabol <- function(x, elem) {
  if (inherits(x, "gam")) return(x)
  if (is.list(x) && !is.null(x[[elem]]) && inherits(x[[elem]], "gam")) return(x[[elem]])
  if (is.list(x) && elem == "modell") {
    g <- Filter(function(e) inherits(e, "gam"), x)
    if (length(g) > 0) return(g[[1]])
  }
  NULL
}
beolvas <- function(objektum, fajl, elem = "modell") {
  if (!is.null(objektum) && exists(objektum)) {
    m <- modell_a_listabol(get(objektum), elem)
    if (!is.null(m)) { cat("Környezetből:", objektum, "\n"); return(m) }
  }
  if (!file.exists(fajl)) { cat("NINCS MEG:", fajl, "\n"); return(NULL) }
  m <- modell_a_listabol(readRDS(fajl), elem)
  if (is.null(m)) cat("A fájlban nincs modell (", elem, "):", fajl, "\n") else cat("Fájlból:", fajl, elem, "\n")
  m
}

modellek <- list(
  regi_148    = beolvas("gamm_hetvege_672", "IDEAL_GAMM_hetvegi_mintazatok_672.rds"),
  uj_148      = beolvas("gamm_vegleges_716", "IDEAL_GAMM_vegleges_716.rds"),
  uj_148_oras = beolvas("gamm_oras_716", "IDEAL_GAMM_vegleges_716.rds", "oras"),
  regi_215    = beolvas("gamm_nagy_679", "IDEAL_GAMM_kibovitett_215_679.rds"),
  uj_215      = beolvas("gamm_215_716", "IDEAL_GAMM_215_vegleges_716.rds")
)
gc()

rovid <- c(regi_148 = "Régi 672", uj_148 = "Új 716", uj_148_oras = "Új 716 órás",
           regi_215 = "Régi 679", uj_215 = "Új 716")
hosszu <- c(regi_148 = "Régi modell (672), 148 háztartás, órás kültéri",
            uj_148 = "Új végleges modell (716), 148 háztartás, 24 órás gördülő átlag",
            uj_148_oras = "Új modell, érzékenységvizsgálat (716), 148 háztartás, órás kültéri",
            regi_215 = "Régi általános modell (679), 215 háztartás, órás kültéri",
            uj_215 = "Új általános modell (716), 215 háztartás, 24 órás gördülő átlag")

cat("\nÖsszegzések számítása (modellenként fél-egy perc is lehet)...\n")
osszegzes <- lapply(modellek, function(m) if (is.null(m)) NULL else summary(m))


# 2. Segédfüggvények -----------------------------------------------------

# A régi és az új modellben a kültéri hőmérséklet neve eltér, ezért
# egységes nevet kap, hogy a sorok egymás mellé kerülhessenek
norm_tag <- function(x) {
  x <- gsub("kulteri_gord24_C|outdoor_temp_C", "kulteri", x)
  x <- gsub("gord24_center|outdoor_center", "kulteri_c", x)
  x <- gsub("haz_gord24|haz_kulteri", "haz:kulteri_c", x)
  x
}

cimke1 <- function(t) {
  if (t == "(Intercept)") return("Tengelymetszet")
  if (grepl("^anyagi_center:", t)) return("Anyagi index × kültéri hőmérséklet")
  if (grepl("^energia_center:", t)) return("Energiaindex × kültéri hőmérséklet")
  if (t == "haz:kulteri_c") return("Családi ház × kültéri hőmérséklet")
  if (t == "anyagi_center") return("Anyagi index")
  if (t == "energia_center") return("Energiaindex")
  if (t == "letszam_center") return("Háztartáslétszám")
  if (grepl("^hetvege", t)) return("Hétvége (a hétköznaphoz képest)")
  if (grepl("^epulettipus", t)) return(paste("Épülettípus:", sub("^epulettipus", "", t)))
  if (grepl("^epites_kat", t)) return(paste("Építési kor:", sub("^epites_kat", "", t)))
  if (t == "s(kulteri)") return("Kültéri hőmérséklet simítója")
  if (t == "s(ora)") return("Napszaki görbe (ciklikus)")
  if (t == "s(nap_szezon)") return("Szezonális görbe")
  if (grepl("^ti\\(ora,nap_szezon", t)) return("Napszak és szezon kölcsönhatása")
  if (grepl("hetvege_rend", t)) return("Hétvégi napszaki eltérés")
  if (t == "s(homeid)") return("Háztartási véletlen tengelymetszet")
  if (grepl("^s\\(kulteri_c,homeid\\)|^s\\(homeid,kulteri_c\\)", t)) return("Háztartási véletlen meredekség (kültéri)")
  if (grepl("^s\\(ora,homeid\\)", t)) return("Háztartásonkénti napszaki görbe")
  t
}
cimke <- function(x) unname(vapply(x, cimke1, character(1)))

valtozas <- function(p1, p2) {
  ifelse(is.na(p1) | is.na(p2), "csak az egyik modellben van",
  ifelse(p1 < 0.05 & p2 >= 0.05, "szignifikánsból NEM szignifikáns",
  ifelse(p1 >= 0.05 & p2 < 0.05, "nem szignifikánsból szignifikáns",
  ifelse(p1 < 0.05, "mindkettőben szignifikáns", "egyikben sem szignifikáns"))))
}

# Együttható- vagy simítótábla több modellre egymás mellett
szeles <- function(kulcsok, tipus = c("p", "s"), regi = NULL, uj = NULL) {
  tipus <- match.arg(tipus)
  lista <- lapply(kulcsok, function(k) {
    s <- osszegzes[[k]]
    if (is.null(s)) return(NULL)
    if (tipus == "p") {
      t <- s$p.table
      d <- data.frame(tag = norm_tag(rownames(t)), t[, 1], t[, 2], t[, 4])
      names(d)[2:4] <- paste0(c("becsles.", "se.", "p."), k)
    } else {
      t <- s$s.table
      d <- data.frame(tag = norm_tag(rownames(t)), t[, "edf"], t[, "Ref.df"], t[, "F"], t[, "p-value"])
      names(d)[2:5] <- paste0(c("edf.", "refdf.", "F.", "p."), k)
    }
    d
  })
  lista <- Filter(Negate(is.null), lista)
  if (length(lista) == 0) return(NULL)
  sorrend <- unique(unlist(lapply(lista, function(d) d$tag)))
  out <- Reduce(function(a, b) merge(a, b, by = "tag", all = TRUE), lista)
  out <- out[match(sorrend, out$tag), ]
  if (!is.null(regi) && !is.null(uj) &&
      all(paste0("p.", c(regi, uj)) %in% names(out))) {
    if (tipus == "p") out$se_arany <- round(out[[paste0("se.", uj)]] / out[[paste0("se.", regi)]], 2)
    out$valtozas <- valtozas(out[[paste0("p.", regi)]], out[[paste0("p.", uj)]])
  }
  out <- cbind(tag = out$tag, megnevezes = cimke(out$tag), out[, -1, drop = FALSE])
  rownames(out) <- NULL
  out
}

# Olvasható oszlopnevek az Excelbe
oszlopnev <- function(n) {
  for (k in names(rovid)) {
    n <- sub(paste0("^becsles\\.", k, "$"), paste("Becslés –", rovid[k]), n)
    n <- sub(paste0("^se\\.", k, "$"), paste("SE –", rovid[k]), n)
    n <- sub(paste0("^p\\.", k, "$"), paste("p –", rovid[k]), n)
    n <- sub(paste0("^edf\\.", k, "$"), paste("edf –", rovid[k]), n)
    n <- sub(paste0("^refdf\\.", k, "$"), paste("Ref.df –", rovid[k]), n)
    n <- sub(paste0("^F\\.", k, "$"), paste("F –", rovid[k]), n)
  }
  n[n == "tag"] <- "Tag (R-név, egységesítve)"
  n[n == "megnevezes"] <- "Megnevezés"
  n[n == "se_arany"] <- "SE aránya (új / régi)"
  n[n == "valtozas"] <- "Szignifikancia változása (5%)"
  n
}

# Reziduális korreláció 1 és 24 óránál (ugyanaz, mint a 712. lépésben)
kor_lag <- function(m, adat, k) {
  r <- as.numeric(m$std.rsd)
  i <- seq.int(k + 1L, nrow(adat)); j <- i - k
  ok <- as.character(adat$homeid[i]) == as.character(adat$homeid[j]) &
    abs(as.numeric(adat$datetime[i]) - as.numeric(adat$datetime[j]) - szor(k, 3600)) < 1
  cor(r[i[ok]], r[j[ok]], use = "complete.obs")
}
acf_regi <- function(m, fajl) {
  if (is.null(m) || is.null(m$std.rsd) || !file.exists(fajl)) return(c(NA, NA))
  adat <- readRDS(fajl)$modelladat
  if (is.null(adat) || nrow(adat) != length(m$std.rsd) ||
      !all(c("homeid", "datetime") %in% names(adat))) {
    cat("A régi modell reziduumai nem párosíthatók az adattal:", fajl, "\n"); return(c(NA, NA))
  }
  c(kor_lag(m, adat, 1), kor_lag(m, adat, 24))
}
acf_mentett <- function(fajl) {
  if (!file.exists(fajl)) return(c(NA, NA))
  a <- readRDS(fajl)$acf
  if (is.null(a)) c(NA, NA) else as.numeric(a[1:2])
}

acf_lista <- list(
  regi_148    = acf_regi(modellek$regi_148, "IDEAL_GAMM_futesi_fomodell_671.rds"),
  uj_148      = acf_mentett("IDEAL_GAMM_vegleges_716.rds"),
  uj_148_oras = c(NA, NA),
  regi_215    = acf_regi(modellek$regi_215, "IDEAL_GAMM_kibovitett_215_679.rds"),
  uj_215      = acf_mentett("IDEAL_GAMM_215_vegleges_716.rds")
)
gc()

illeszkedes <- function(kulcsok) {
  mutatok <- c("Háztartások száma", "Megfigyelt órák száma", "AR(1) ρ",
               "Magyarázott deviancia (%)", "Korrigált R²", "AIC (eltérő ρ miatt csak tájékoztató)",
               "fREML-pontszám", "Reziduális korreláció, 1 óra", "Reziduális korreláció, 24 óra")
  out <- data.frame(Mutató = mutatok)
  for (k in kulcsok) {
    m <- modellek[[k]]; s <- osszegzes[[k]]
    if (is.null(m)) next
    hh <- if (!is.null(m$model$homeid)) nlevels(droplevels(factor(m$model$homeid))) else NA
    rho <- if (!is.null(m$AR1.rho)) m$AR1.rho else NA
    out[[rovid[k]]] <- c(hh, length(m$y), round(rho, 3), round(s$dev.expl / 0.01, 2),
                        round(s$r.sq, 4), round(AIC(m), 1), round(as.numeric(m$gcv.ubre), 1),
                        round(acf_lista[[k]][1], 3), round(acf_lista[[k]][2], 3))
  }
  out
}

# Kültéri hatás: a simító értéke −3, 0 és 10 °C-on az 5 °C-hoz képest,
# 95%-os sávval (csak a kültéri simító együtthatóiból)
kulteri_hatas <- function(k) {
  m <- modellek[[k]]
  if (is.null(m)) return(NULL)
  cimkek <- vapply(m$smooth, function(s) s$label, character(1))
  i <- which(cimkek %in% c("s(kulteri_gord24_C)", "s(outdoor_temp_C)"))[1]
  if (is.na(i)) return(NULL)
  sm <- m$smooth[[i]]
  nd <- data.frame(x = c(-3, 0, 5, 10)); names(nd) <- sm$term
  X <- PredictMat(sm, nd)
  D <- X[c(1, 2, 4), , drop = FALSE] - X[c(3, 3, 3), , drop = FALSE]
  idx <- sm$first.para:sm$last.para
  b <- coef(m)[idx]; V <- vcov(m)[idx, idx]
  est <- drop(tcrossprod(D, matrix(b, nrow = 1)))
  se <- sqrt(rowSums(szor(tcrossprod(D, t(V)), D)))
  data.frame(Modell = hosszu[k],
             `Kültéri változó` = if (sm$term == "kulteri_gord24_C") "24 órás gördülő átlag" else "órás érték",
             `Kültéri (°C)` = c(-3, 0, 10),
             `Eltérés az 5 °C-hoz képest (°C)` = round(est, 3),
             `Alsó 95%` = round(est - szor(1.96, se), 3),
             `Felső 95%` = round(est + szor(1.96, se), 3),
             check.names = FALSE, row.names = NULL)
}


# 3. Táblák ------------------------------------------------------------

k148 <- c("regi_148", "uj_148", "uj_148_oras")
k215 <- c("regi_215", "uj_215")

p148 <- szeles(k148, "p", regi = "regi_148", uj = "uj_148")
s148 <- szeles(k148, "s", regi = "regi_148", uj = "uj_148")
p215 <- szeles(k215, "p", regi = "regi_215", uj = "uj_215")
s215 <- szeles(k215, "s", regi = "regi_215", uj = "uj_215")
ill148 <- illeszkedes(k148)
ill215 <- illeszkedes(k215)
kult <- do.call(rbind, lapply(names(modellek), kulteri_hatas))

# A legfontosabb rögzített hatások (az összefoglalóba)
fontos <- "anyagi|energia|haz:|epites_kat|epulettipus|hetvege|letszam"
p148_fontos <- if (!is.null(p148)) p148[grepl(fontos, p148$tag), ] else NULL

valtozasok <- data.frame(
  Elem = c("Háztartási véletlen hatás",
           "Kültéri hőmérséklet a modellben",
           "Bázisdimenzió (k)",
           "AR(1) paraméter (ρ)",
           "Háztartások / órák"),
  `Régi modell (672 és 679)` = c(
    "csak véletlen tengelymetszet, s(homeid, bs = \"re\")",
    "órás érték",
    "kültéri 20, szezon 20, napszak és szezon kölcsönhatása 8 és 8",
    paste("rögzített:", round(if (!is.null(modellek$regi_148$AR1.rho)) modellek$regi_148$AR1.rho else NA, 3)),
    "148 (társadalmi modell) és 215 (általános modell)"),
  `Új modell (716)` = c(
    "háztartási véletlen meredekség a kültéri hőmérsékletre és háztartásonkénti ciklikus napszaki görbe (a tengelymetszetet ez utóbbi tartalmazza)",
    "24 órás gördülő átlag (érzékenységvizsgálat: órás érték)",
    "kültéri 30, szezon 35, napszak és szezon kölcsönhatása 10 és 12, háztartási görbe 10",
    paste("fREML-rácson választva:", round(if (!is.null(modellek$uj_148$AR1.rho)) modellek$uj_148$AR1.rho else NA, 3)),
    "ugyanaz a 148 és 215 háztartás, ugyanazok az órák"),
  check.names = FALSE)

csv_ha_van <- function(f) if (file.exists(f)) read.csv2(f) else NULL
rho711 <- csv_ha_van("IDEAL_GAMM_rho_racs_711.csv")
rho716 <- csv_ha_van("IDEAL_GAMM_rho_racs_716.csv")
add720 <- csv_ha_van("IDEAL_GAMM_additiv_index_osszevetes_720.csv")
het731 <- csv_ha_van("IDEAL_GAMM_hetvegi_elteres_731.csv")

kepletek <- do.call(rbind, lapply(names(modellek), function(k) {
  m <- modellek[[k]]
  if (is.null(m)) return(NULL)
  data.frame(Modell = hosszu[k],
             `R-képlet` = paste(deparse(formula(m), width.cutoff = 500), collapse = " "),
             `ρ` = if (!is.null(m$AR1.rho)) m$AR1.rho else NA,
             check.names = FALSE, row.names = NULL)
}))


# 4. A táblák mentése (Excel nélkül is) -------------------------------

r_outputok <- lapply(names(modellek), function(k)
  if (is.null(osszegzes[[k]])) NULL else c(hosszu[k], "", capture.output(print(osszegzes[[k]]))))
names(r_outputok) <- names(modellek)
saveRDS(list(valtozasok = valtozasok, ill148 = ill148, ill215 = ill215,
             p148 = p148, s148 = s148, p215 = p215, s215 = s215,
             p148_fontos = p148_fontos, kult = kult, rho711 = rho711, rho716 = rho716,
             add720 = add720, het731 = het731, kepletek = kepletek,
             r_outputok = r_outputok, rovid = rovid, hosszu = hosszu),
        "IDEAL_GAMM_regi_uj_740_tablak.rds")
cat("\nMentve: IDEAL_GAMM_regi_uj_740_tablak.rds\n")
if (!van_openxlsx) stop("Az Excel nem készült el (nincs openxlsx). A táblák .rds fájlja megvan, ezt kell átvinni.", call. = FALSE)


# 5. Excel ---------------------------------------------------------------

wb <- createWorkbook()
modifyBaseFont(wb, fontSize = 10, fontName = "Calibri")
fej <- createStyle(textDecoration = "bold", fgFill = "#DDEBF7", wrapText = TRUE,
                   border = "Bottom", valign = "top")
cimst <- createStyle(textDecoration = "bold", fontSize = 12)
kod <- createStyle(fontName = "Consolas", fontSize = 9)
piros <- createStyle(fontColour = "#C00000", textDecoration = "bold")
zold <- createStyle(fontColour = "#00703C", textDecoration = "bold")

formaz <- function(lap, d, sor) {
  n <- nrow(d); if (n == 0) return(invisible())
  sorok <- sor + seq_len(n)
  for (j in seq_along(d)) {
    nm <- names(d)[j]
    fmt <- if (grepl("^p –|^p$|p_|p\\.", nm)) '[<0.0001]"< 0,0001";0.0000' else
      if (grepl("^Becslés|^SE –|becsles|^se", nm)) "0.0000" else
      if (grepl("^edf|^Ref.df|^F –", nm)) "0.00" else NULL
    if (!is.null(fmt) && is.numeric(d[[j]]))
      addStyle(wb, lap, createStyle(numFmt = fmt), rows = sorok, cols = j, gridExpand = TRUE, stack = TRUE)
  }
  jv <- which(names(d) == "Szignifikancia változása (5%)")
  if (length(jv) == 1) {
    conditionalFormatting(wb, lap, cols = jv, rows = sorok, type = "contains",
                          rule = "szignifikánsból NEM", style = piros)
    conditionalFormatting(wb, lap, cols = jv, rows = sorok, type = "contains",
                          rule = "nem szignifikánsból szignifikáns", style = zold)
  }
}

blokk <- function(lap, d, cim, sor) {
  if (is.null(d)) {
    writeData(wb, lap, paste(cim, "– nem érhető el (hiányzó fájl)"), startRow = sor)
    return(sor + 2)
  }
  writeData(wb, lap, cim, startRow = sor); addStyle(wb, lap, cimst, rows = sor, cols = 1)
  writeData(wb, lap, d, startRow = sor + 1, headerStyle = fej)
  formaz(lap, d, sor + 1)
  sor + nrow(d) + 4
}

uj_lap <- function(nev, oszlopszel = NULL) {
  addWorksheet(wb, nev)
  if (!is.null(oszlopszel)) setColWidths(wb, nev, cols = seq_along(oszlopszel), widths = oszlopszel)
  nev
}

# Megjelenített nevek: a lépések sorszámai (672, 679, 716) csak a
# "Mi változott" lapon szerepelnek, máshol "Régi modell" / "Új modell"
regi_rovid <- rovid
rovid <- c(regi_148 = "Régi modell", uj_148 = "Új modell", uj_148_oras = "Új modell, órás kültéri",
           regi_215 = "Régi modell", uj_215 = "Új modell")
atcimke <- function(x) {
  for (k in names(rovid)) x[x == regi_rovid[k]] <- rovid[k]
  gsub(" \\((672|679|716)\\)", "", x)
}
names(ill148) <- atcimke(names(ill148)); names(ill215) <- atcimke(names(ill215))
if (!is.null(kepletek)) kepletek$Modell <- atcimke(kepletek$Modell)

atnevez <- function(d) { if (!is.null(d)) names(d) <- oszlopnev(names(d)); d }

# Kültéri hatás széles formában: sor = kültéri hőmérséklet, oszlop = modell,
# a végén a változás (új mínusz régi becslés)
vesszo <- function(x) gsub(".", ",", sprintf("%.3f", x), fixed = TRUE)
kulteri_szeles <- function(kulcsok, regi, uj) {
  if (is.null(kult)) return(NULL)
  fok <- c(-3, 0, 10)
  out <- data.frame(`Kültéri hőmérséklet (°C)` = fok, check.names = FALSE)
  becs <- list()
  for (k in kulcsok) {
    d <- kult[kult$Modell == hosszu[k], ]
    if (nrow(d) == 0) next
    d <- d[match(fok, d[[3]]), ]
    becs[[k]] <- d[[4]]
    out[[if (grepl("órás", rovid[k])) rovid[k] else paste0(rovid[k], " (", d[[2]][1], ")")]] <-
      paste0(vesszo(d[[4]]), " [", vesszo(d[[5]]), "; ", vesszo(d[[6]]), "]")
  }
  if (!is.null(becs[[regi]]) && !is.null(becs[[uj]]))
    out[["Változás (új − régi), °C"]] <- round(becs[[uj]] - becs[[regi]], 3)
  out
}
kult148 <- kulteri_szeles(c("regi_148", "uj_148", "uj_148_oras"), "regi_148", "uj_148")
kult215 <- kulteri_szeles(c("regi_215", "uj_215"), "regi_215", "uj_215")

# A csak az egyik modellben szereplő tagok (a háztartási véletlen hatások)
# pontosabb jelölése, és a táblázat végére rendezése
pontosit <- function(d, regi, uj) {
  if (is.null(d) || is.null(d$valtozas)) return(d)
  pr <- d[[paste0("p.", regi)]]; pu <- d[[paste0("p.", uj)]]
  csak_regi <- is.na(pu) & !is.na(pr); csak_uj <- is.na(pr) & !is.na(pu)
  d$valtozas[csak_regi] <- "csak a régi modellben (az újban a háztartási meredekség és napszakos görbe váltja)"
  d$valtozas[csak_uj] <- "új tag (a régi háztartási tengelymetszet helyett)"
  d[order(csak_regi | csak_uj, csak_uj), ]
}
p148 <- pontosit(p148, "regi_148", "uj_148"); s148 <- pontosit(s148, "regi_148", "uj_148")
p215 <- pontosit(p215, "regi_215", "uj_215"); s215 <- pontosit(s215, "regi_215", "uj_215")

# Mi változott
lap <- uj_lap("Mi változott", c(30, 55, 75))
sor <- blokk(lap, valtozasok, "A régi és az új GAMM-specifikáció különbségei", 1)
addStyle(wb, lap, createStyle(wrapText = TRUE, valign = "top"), rows = 3:7, cols = 1:3, gridExpand = TRUE, stack = TRUE)
writeData(wb, lap, c(
  "Olvasási útmutató:",
  "– A régi modellekben a háztartások csak a szintjükben különbözhettek, ezért a kültéri hőmérséklettel vett interakciók standard hibái túl kicsik voltak.",
  "– Az új modellben minden háztartásnak saját kültéri meredeksége és saját napszaki görbéje van, ezért az interakciók standard hibái nagyobbak (SE aránya oszlop).",
  "– A „Szignifikancia változása” oszlopban piros: a régi modellben szignifikáns volt, az újban nem; zöld: fordítva.",
  "– Az „Új modell, órás kültéri” oszlop az érzékenységvizsgálat: ugyanaz az új szerkezet, de órás kültéri hőmérséklettel."),
  startRow = sor)

# Összefoglaló
lap <- uj_lap("Összefoglaló", c(40, 22, rep(15, 12)))
sor <- 1
sor <- blokk(lap, ill148, "Illeszkedés, 148 háztartás (társadalmi-lakhatási modell)", sor)
sor <- blokk(lap, ill215, "Illeszkedés, 215 háztartás (általános modell)", sor)
sor <- blokk(lap, atnevez(if (is.null(p148_fontos)) NULL else p148_fontos[, -1]), "A fontos rögzített hatások, 148 háztartás", sor)
sor <- blokk(lap, kult148, "Kültéri hatás, 148 háztartás (becsült beltéri eltérés az 5 °C-os kültéri értékhez képest, °C, 95%-os sáv)", sor)
sor <- blokk(lap, kult215, "Kültéri hatás, 215 háztartás (ugyanígy)", sor)

# Teljes táblák
lap <- uj_lap("Rögzített 148", c(28, 38, rep(13, 12), 30)); blokk(lap, atnevez(p148), "Rögzített hatások (summary p.table), 148 háztartás", 1)
lap <- uj_lap("Simítók 148", c(28, 38, rep(11, 13), 30));    blokk(lap, atnevez(s148), "Simítótagok (summary s.table), 148 háztartás", 1)
lap <- uj_lap("Rögzített 215", c(28, 38, rep(13, 8), 30));  blokk(lap, atnevez(p215), "Rögzített hatások (summary p.table), 215 háztartás", 1)
lap <- uj_lap("Simítók 215", c(28, 38, rep(11, 9), 30));    blokk(lap, atnevez(s215), "Simítótagok (summary s.table), 215 háztartás", 1)
lap <- uj_lap("Kültéri hatás", c(24, 30, 34, 30, 24))
sor <- blokk(lap, kult148, "Kültéri hatás, 148 háztartás (becslés [95%-os sáv], °C, az 5 °C-os értékhez képest)", 1)
blokk(lap, kult215, "Kültéri hatás, 215 háztartás", sor)

# Kiegészítő lépések, ha a fájlok megvannak
lap <- uj_lap("ρ-rács", c(12, 16, 10))
sor <- blokk(lap, rho711, "Első ρ-rács (0,50–0,95), az első új képlettel", 1)
blokk(lap, rho716, "Kiterjesztett ρ-rács, végleges képlettel (a legkisebb fREML a választott)", sor)
if (!is.null(add720)) { lap <- uj_lap("Additív index"); blokk(lap, add720, "Eredeti és egyszerű additív indexek összevetése", 1) }
if (!is.null(het731)) { lap <- uj_lap("Hétvégi eltérés"); blokk(lap, het731, "Hétvégi és hétköznapi napszakos eltérés", 1) }

lap <- uj_lap("Modellképletek", c(60, 150, 8))
blokk(lap, kepletek, "A pontos R-képletek", 1)
addStyle(wb, lap, createStyle(wrapText = TRUE, valign = "top"), rows = 3:8, cols = 2, gridExpand = TRUE, stack = TRUE)

# R output változtatás nélkül
for (k in names(modellek)) {
  if (is.null(osszegzes[[k]])) next
  lapnev <- c(regi_148 = "R output régi 148", uj_148 = "R output új 148", uj_148_oras = "R output új 148 órás",
              regi_215 = "R output régi 215", uj_215 = "R output új 215")
  lap <- uj_lap(lapnev[[k]], 160)
  sorok <- r_outputok[[k]]; sorok[1] <- atcimke(sorok[1])
  writeData(wb, lap, sorok, startRow = 1)
  addStyle(wb, lap, kod, rows = seq_along(sorok), cols = 1)
  addStyle(wb, lap, cimst, rows = 1, cols = 1, stack = TRUE)
}

saveWorkbook(wb, kimenet_740, overwrite = TRUE)
cat("\nKész:", normalizePath(kimenet_740), "\n")
cat("Beolvasott modellek:", paste(names(modellek)[!vapply(modellek, is.null, logical(1))], collapse = ", "), "\n")
