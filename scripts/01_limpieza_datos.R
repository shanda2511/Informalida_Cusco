# ==========================================================================
# SCRIPT 01 — LIMPIEZA DE DATOS (Entrega 1: base depurada y diccionario)
# --------------------------------------------------------------------------
# Qué hace:
#   1. Importa los datos crudos de datos_raw/ (rutas relativas, UTF-8)
#   2. Limpia: duplicados, valores perdidos, atípicos
#   3. Construye las variables de análisis (mujer, informal, ing, lning,
#      educ, nivel, sector) según el diccionario del informe
#   4. Guarda las bases limpias en datos_clean/
#   5. Exporta el diccionario de variables (Entrega 1)
#
# Ejecutar desde la raíz del proyecto:  source("scripts/01_limpieza_datos.R")
# Requisito previo: datos en datos_raw/ (reales del INEI o los de ejemplo
#                   generados con scripts/00_datos_ejemplo.R)
# ==========================================================================

dir.create("datos_clean", showWarnings = FALSE)

# ==========================================================================
# PARTE A — IPC DE CUSCO
# ==========================================================================

# --- A.1 Importar (fileEncoding garantiza UTF-8 aunque el CSV venga de Excel)
ipc_raw       <- read.csv("datos_raw/ipc_cusco_2022_2024_raw.csv", fileEncoding = "UTF-8")
ipc_larga_raw <- read.csv("datos_raw/ipc_cusco_2018_2021_raw.csv", fileEncoding = "UTF-8")

# --- A.2 Duplicados (mismo año y mes)
ipc_raw       <- ipc_raw[!duplicated(ipc_raw[c("anio", "mes")]), ]
ipc_larga_raw <- ipc_larga_raw[!duplicated(ipc_larga_raw[c("anio", "mes")]), ]

# --- A.3 Valores perdidos: reportar y eliminar si los hubiera
cat("IPC 2022-2024: NA =", sum(is.na(ipc_raw$ipc)),
    "| IPC 2018-2021: NA =", sum(is.na(ipc_larga_raw$ipc)), "\n")
ipc_raw       <- ipc_raw[!is.na(ipc_raw$ipc), ]
ipc_larga_raw <- ipc_larga_raw[!is.na(ipc_larga_raw$ipc), ]

# --- A.4 Ordenar cronológicamente y verificar que la serie esté completa
ipc_raw       <- ipc_raw[order(ipc_raw$anio, ipc_raw$mes), ]
ipc_larga_raw <- ipc_larga_raw[order(ipc_larga_raw$anio, ipc_larga_raw$mes), ]
stopifnot(nrow(ipc_raw) == 36, nrow(ipc_larga_raw) == 48)   # 36 + 48 meses

# --- A.5 Guardar limpios
write.csv(ipc_raw,       "datos_clean/ipc_cusco_2022_2024.csv", row.names = FALSE)
write.csv(ipc_larga_raw, "datos_clean/ipc_cusco_2018_2021.csv", row.names = FALSE)

# ==========================================================================
# PARTE B — EPEN 2023 CUSCO (microdatos)
# ==========================================================================

# --- B.1 Importar ---------------------------------------------------------
# Microdatos reales del INEI (EPEN 2023), filtrados a Cusco (CCDD = 08).
epen <- read.csv("datos_raw/08_Cusco_EPEN_Anual_2023.csv", fileEncoding = "UTF-8",
                 na.strings = c("", " ", "NA"), strip.white = TRUE)
epen$horas <- epen$whoraT      # horas trabajadas a la semana
epen$mes   <- epen$MES         # mes de la entrevista
epen$id    <- seq_len(nrow(epen))

n0 <- nrow(epen)
cat("Registros en la base cruda:", n0, "\n")

# --- B.2 Duplicados exactos ------------------------------------------------
epen <- epen[!duplicated(epen[setdiff(names(epen), "id")]), ]
cat("Duplicados eliminados:", n0 - nrow(epen), "\n")

# --- B.3 Outliers (valores atípicos) ---------------------------------------
# Regla: ingresos por encima del percentil 99.9 se revisan; el valor 999999
# es claramente un error de digitación -> se trata como dato perdido (NA).
p999 <- quantile(epen$ingtrabw, 0.999, na.rm = TRUE)
n_atipicos <- sum(epen$ingtrabw > 3 * p999, na.rm = TRUE)
epen$ingtrabw[epen$ingtrabw > 3 * p999] <- NA
cat("Ingresos convertidos a NA por atípicos:", n_atipicos, "\n")

# --- B.4 Construcción de la muestra (reproduce la Tabla 1 del informe) -----
# Paso 1: ocupados (OCUP300 == 1)
ocup <- epen[epen$OCUP300 == 1, ]
cat("Ocupados (OCUP300 = 1):", nrow(ocup), "\n")

# Paso 2: ocupados CON factor de expansión (se pierden los que tienen NA)
ocup <- ocup[!is.na(ocup$FAC300_ANUAL), ]
cat("Ocupados con FAC300_ANUAL:", nrow(ocup),
    "(expandidos:", round(sum(ocup$FAC300_ANUAL)), ")\n")

# Paso 3: ocupados con ingreso positivo (se excluyen familiares no remunerados)
ocup_ing <- ocup[!is.na(ocup$ingtrabw) & ocup$ingtrabw > 0, ]
cat("Ocupados con ingreso positivo:", nrow(ocup_ing),
    "(expandidos:", round(sum(ocup_ing$FAC300_ANUAL)), ")\n")

# --- B.5 Variables construidas (ver diccionario, Tabla 2 del informe) ------
ocup_ing$mujer    <- as.integer(ocup_ing$C207 == 2)      # 1 = mujer
ocup_ing$informal <- as.integer(ocup_ing$Informal_P == 1)  # EPEN: 1 = informal, 2 = formal
ocup_ing$ing      <- ocup_ing$ingtrabw                   # ingreso mensual (S/)
ocup_ing$lning    <- log(ocup_ing$ing)                   # logaritmo del ingreso

# Años de educación según la codificación C366 (1 a 12) de la EPEN
grado <- ifelse(is.na(ocup_ing$C366_1), ocup_ing$C366_2, ocup_ing$C366_1)
c366  <- ocup_ing$C366
ocup_ing$educ <- ifelse(c366 %in% c(1, 2), 0,
                 ifelse(c366 %in% c(3, 7), grado,
                 ifelse(c366 == 4, 6,
                 ifelse(c366 == 5, 6 + ocup_ing$C366_1,
                 ifelse(c366 == 6, 11,
                 ifelse(c366 %in% 8:11, 11 + ocup_ing$C366_1, 16 + ocup_ing$C366_1))))))

# Nivel educativo (etiquetas)
ocup_ing$nivel <- factor(ifelse(c366 %in% c(1, 2), 1,
                         ifelse(c366 %in% c(3, 4, 7), 2,
                         ifelse(c366 %in% c(5, 6), 3,
                         ifelse(c366 %in% c(8, 9), 4,
                         ifelse(c366 %in% c(10, 11), 5, 6))))), levels = 1:6,
  labels = c("Inicial o sin nivel", "Primaria", "Secundaria",
             "Superior no universitaria", "Superior universitaria", "Posgrado"))

# Sector de actividad (ramas agrupadas desde CIIU Rev. 4 - C309_COD)
div <- floor(ocup_ing$C309_COD / 100)   # división CIIU (2 dígitos)
ocup_ing$sector <- cut(div,
  breaks = c(0, 3, 9, 33, 43, 47, 53, 56, 83, 99),
  labels = c("Agropecuario y pesca", "Minería", "Manufactura", "Construcción",
             "Comercio", "Transporte y comunicaciones", "Alojamiento y restaurantes",
             "Adm. pública, educación y salud", "Otros servicios"),
  include.lowest = TRUE)
# Ajuste fino: CIIU 84-88 es adm. pública/educación/salud; 90-99 otros servicios
ocup_ing$sector <- as.character(ocup_ing$sector)
ocup_ing$sector[div >= 84 & div <= 88] <- "Adm. pública, educación y salud"
ocup_ing$sector[div >= 90] <- "Otros servicios"
ocup_ing$sector <- factor(ocup_ing$sector)

# --- B.6 Guardar la base limpia ---------------------------------------------
vars_finales <- c("id", "mujer", "informal", "ing", "lning", "educ", "nivel",
                  "sector", "horas", "mes", "FAC300_ANUAL")
write.csv(ocup_ing[vars_finales], "datos_clean/epen_cusco_limpia.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# ==========================================================================
# PARTE C — DICCIONARIO DE VARIABLES (Entrega 1)
# ==========================================================================
diccionario <- data.frame(
  variable = vars_finales,
  definicion = c("Identificador de la persona",
                 "1 si es mujer, 0 si es hombre (C207)",
                 "1 si tiene empleo informal (Informal_P)",
                 "Ingreso laboral mensual en soles (ingtrabw)",
                 "Logaritmo natural del ingreso laboral",
                 "Años de educación aprobados, 0 a 18 (C366, C366_1, C366_2)",
                 "Nivel educativo alcanzado (C366)",
                 "Sector de actividad, CIIU Rev. 4 agrupada (C309_COD)",
                 "Horas trabajadas a la semana",
                 "Mes de la entrevista (1-12)",
                 "Factor de expansión anual del ocupado"),
  tipo = c("entero", "binaria", "binaria", "numérica (S/)", "numérica",
           "numérica (años)", "categórica", "categórica", "numérica",
           "numérica (mes)", "numérica (ponderador)")
)
write.csv(diccionario, "datos_clean/diccionario_variables.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

cat("\n✔ Script 01 terminado. Archivos en datos_clean/:\n")
cat("  - ipc_cusco_2022_2024.csv\n  - ipc_cusco_2018_2021.csv\n")
cat("  - epen_cusco_limpia.csv  (", nrow(ocup_ing), " ocupados con ingreso)\n", sep = "")
cat("  - diccionario_variables.csv\n")
cat("\nNota: el factor de expansión FAC300_ANUAL se usará como ponderador (w)\n")
cat("en los scripts 02 y 03 (equivalente a svyset/pweight de Stata).\n")
