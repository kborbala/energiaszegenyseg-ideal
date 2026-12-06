# =====================================================================
# Beállítások – minden más szkript előtt futtasd:
#   source("R/00_beallitasok.R", encoding = "UTF-8")
#
# 1. Írd át az ideal_mappa értékét arra a mappára, ahová az IDEAL-adatokat
#    kicsomagoltad (lásd adatok/README.md). Ebben a mappában ezeknek kell
#    lenniük: sensordata, kibontás/auxiliarydata/hourly_readings,
#    metadata_and_surveys_extracted.
# 2. A munka_mappa az a mappa, ahová a szkriptek a köztes .rds, .csv és
#    ábrafájlokat mentik, és ahonnan a későbbi lépések beolvassák őket.
# =====================================================================

ideal_mappa <- "IDE_IRD_AZ_IDEAL_ADATOK_MAPPAJAT"
munka_mappa <- "IDE_IRD_A_MUNKAMAPPAT"

stopifnot("Állítsd be az ideal_mappa értékét" = dir.exists(ideal_mappa),
          "Állítsd be a munka_mappa értékét" = dir.exists(munka_mappa))

hourly_path   <- file.path(ideal_mappa, "kibontás", "auxiliarydata", "hourly_readings")
metadata_path <- file.path(ideal_mappa, "metadata_and_surveys_extracted")
setwd(munka_mappa)

# Szükséges csomagok (egyszer kell telepíteni)
csomagok <- c("dplyr", "tidyr", "readr", "stringr", "purrr", "lubridate", "tibble",
              "ggplot2", "scales", "cluster", "mclust", "mgcv", "MASS", "fixest",
              "sandwich", "lmtest", "jsonlite", "knitr", "openxlsx")
hianyzo <- setdiff(csomagok, rownames(installed.packages()))
if (length(hianyzo)) message("Hiányzó csomagok: ", paste(hianyzo, collapse = ", "),
                             "\nTelepítés: install.packages(c(\"", paste(hianyzo, collapse = "\", \""), "\"))")

# Párhuzamos szálak a bam() illesztésekhez
szalak <- max(1, parallel::detectCores() - 1)
