## Basura (marine litter) ARSA -> formato DATRAS LT
## Versión sin Java: usa readxl en lugar de xlsx/rJava
library(readxl)
library(data.table)
library(dplyr)
library(CampR)
library(foreign)

camp  <- "225"
anyo  <- 2025   # ARSA 225 = otoño 2025
fich  <- "D:/FVG/campañas/datras/datos/basura/arsa/Basuras_Estadillo nuevo_ARSA225.xlsx"

#### 1. Lectura de las hojas de lances (L1, L2, ...) ####
## Cabecera en la fila 5; datos en filas 6-25. Columnas: 1 tipo, 3 categoría, 5 peso, 6 número, 7 origen
hojas <- grep("^L[0-9]+$", excel_sheets(fich), value = TRUE)
datos <- rbindlist(lapply(hojas, function(h) {
  x <- read_excel(fich, sheet = h, range = cell_limits(c(5, 1), c(25, 7)),
                  col_names = TRUE, col_types = "text", .name_repair = "minimal")
  x <- x[grepl("^[A-Ja-j][0-9]+$", trimws(x[[1]])), ]   # solo filas con código de basura válido
  if (nrow(x) == 0) return(NULL)                           # lance sin basura -> saldrá como RECO-LT
  data.table(year = anyo, lance = h, tipo = toupper(trimws(x[[1]])), categ = trimws(x[[3]]),
             peso = as.numeric(x[[5]]), origen = trimws(x[[7]]), norgs = as.numeric(x[[6]]))
}))
datos[, lan := formatC(as.numeric(gsub("L", "", lance)), flag = 0, width = 3)]
head(datos)

#### 2. Cruce con los lances de la campaña ####
lances <- data.table(datlan.camp(camp, "Arsa", redux = TRUE, incl0 = TRUE))
#lances <- lances[validez == 1, ]
lances$lance <- formatC(lances$lance, flag = 0, width = 3)
datos <- datos[lan %in% lances$lance, ]
setorder(datos, lan)
dumbmerg <- merge(datos, lances, by.x = c("lan", "year"), by.y = c("lance", "year"), all.x = TRUE, all.y = TRUE)
if (any(is.na(dumbmerg$cuadricula))) warning("Hay lances de basura sin cruzar con datlan.camp: revisar year")

datalit <- data.frame(RecordHeader = "LT", Quarter = 1, Country = "ES", Platform = "29VE", Gear = "BAK",
                      Survey = "G4309", Rs1 = -9, Rs2 = -9,
                      StationNumber = formatC(dumbmerg$cuadricula, flag = 0, width = 3),
                      HaulNumber = dumbmerg$lan, Year = dumbmerg$year, LTREF = "C-TS-REV2",
                      PARAM = toupper(dumbmerg$tipo), LTSZC = dumbmerg$categ, UnitWeight = "kg/haul",
                      LT_Weight = dumbmerg$peso, UnitItem = "items/haul", LT_Items = dumbmerg$norgs,
                      LTSRC = dumbmerg$origen, TYPPL = -9, LTPRP = dumbmerg$norgs,
                      stringsAsFactors = FALSE)

#### 3. Basura registrada en fauna (grupo 6) ####
codslit <- read.csv("D:/FVG/Campañas/DATRAS/Datos/Basura/DEMERSALES/codigos_basuraN17b.csv")
fauna <- read.dbf(paste0("c:/camp/arsa/fauna", camp, ".dbf"), as.is = TRUE)
names(fauna) <- tolower(names(fauna))
fauna <- data.table(fauna)[grupo == 6]
fauna$lan <- formatC(as.numeric(fauna$lance), flag = 0, width = 3)
fauna$esp <- as.integer(fauna$esp)
fauna <- merge(fauna, codslit, by.x = "esp", by.y = "codieo")
fauna$codlit <- as.character(fauna$codlit)
fauna <- fauna[lan %in% lances$lance, ]
fauna$peso <- fauna$peso_gr / 1000

DB <- merge(datalit, fauna, by.x = c("HaulNumber", "PARAM"), by.y = c("lan", "codlit"), all.x = TRUE, all.y = TRUE)
DB$PARAM[DB$LTREF == "RECO-LT"] <- "LT-TOT"
DB[is.na(DB$PARAM), "LTREF"] <- "RECO-LT"
DB$PARAM[is.na(DB$PARAM)] <- "LT-TOT"

DB$LTPRP <- -9
DB$Year <- anyo
# Para comunicar lances sin ninguna basura: LTREF = RECO-LT, PARAM = LT-TOT, UnitItem = items/haul, LT_Items = 0
reco <- DB$LTREF == "RECO-LT"
DB$LT_Items[reco] <- 0
DB$LT_Weight[reco] <- 0
DB$LTSZC[reco] <- -9
DB$LTSRC[reco] <- -9
DB$TYPPL[reco] <- -9
DB$LTPRP[reco] <- -9
DB$LTSRC[DB$PARAM %in% c("A5", "A6", "A7", "A8", "A9", "C3", "D5", "E2")] <- "SBF"
DB$Rs1 <- -9
DB$Rs2 <- -9
DB <- DB[, c("RecordHeader", "Quarter", "Country", "Platform", "Gear", "Survey", "Rs1", "Rs2", "StationNumber",
             "HaulNumber", "Year", "LTREF", "PARAM", "LTSZC", "UnitWeight", "LT_Weight", "UnitItem", "LT_Items",
             "LTSRC", "TYPPL", "LTPRP")]

write.csv(DB, paste0("D:/FVG/campañas/datras/datos/basura/arsa/basura", camp, ".csv"), row.names = FALSE)
