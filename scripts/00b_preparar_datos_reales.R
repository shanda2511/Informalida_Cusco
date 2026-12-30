# ==========================================================================
# SCRIPT 00b — ADAPTAR LOS DATOS REALES DEL INEI AL FORMATO DEL PROYECTO
# --------------------------------------------------------------------------
# ¿POR QUÉ? Los scripts 01-04 NO hay que modificarlos: esperan 3 archivos
# crudos con nombres y columnas fijas. Este script convierte tus archivos
# REALES (descargados del INEI) a ese formato:
#
#   datos_raw/ipc_cusco_2022_2024_raw.csv   columnas: anio, mes, ipc (base dic-2021=100)
#   datos_raw/ipc_cusco_2018_2021_raw.csv   columnas: anio, mes, ipc (base 2009=100)
#   datos_raw/epen2023_cusco.csv            microdatos EPEN Cusco (ver Parte B)
#
# DESPUÉS DE CORRER ESTE SCRIPT:
#   1. NO ejecutar 00_datos_ejemplo.R (ese genera datos simulados)
#   2. En scripts/01_limpieza_datos.R cambiar UNA línea (Parte B.1):
#        de:  read.csv("datos_raw/epen2023_cusco_SIMULADA.csv", ...)
#        a:   read.csv("datos_raw/epen2023_cusco.csv", ...)
#   3. Correr 01 → 04 normalmente.
# ==========================================================================

# ==========================================================================
# PARTE A — IPC DE CUSCO (INEI)
# --------------------------------------------------------------------------
# De dónde salen: INEI → Estadísticas → Precios → Índice de Precios al
# Consumidor (serie histórica por ciudad, Cusco). Ustedes ya lo usaron en la
# Entrega 2 (base dic-2021 = 100 para 2022-2024; base 2009 = 100 para 2018-2021).
#
# FORMA MÁS FÁCIL: en Excel, dejen solo 3 columnas con encabezados
#   anio | mes | ipc
# y guárdenlo como "CSV UTF-8" en datos_raw/. Ejemplo de cómo debe verse:
#   anio,mes,ipc
#   2022,1,100.41
#   2022,2,100.59
#   ...
#
# Si ya lo tienen así, esta parte solo VERIFICA y renombra:
# ==========================================================================

preparar_ipc <- function(archivo_tuyo, archivo_salida, n_meses_esperados) {
  d <- read.csv(archivo_tuyo, fileEncoding = "UTF-8")
  names(d) <- tolower(trimws(names(d)))          # nombres a minúsculas, sin espacios
  stopifnot(all(c("anio", "mes", "ipc") %in% names(d)))
  d <- d[order(d$anio, d$mes), c("anio", "mes", "ipc")]
  d$ipc <- as.numeric(d$ipc)                      # por si viene como texto
  stopifnot(nrow(d) == n_meses_esperados,         # 36 meses / 48 meses
            !any(is.na(d$ipc)),
            !any(duplicated(d[c("anio", "mes")])))
  write.csv(d, archivo_salida, row.names = FALSE)
  cat("✔", archivo_salida, ":", nrow(d), "meses |",
      d$anio[1], "-", d$anio[nrow(d)], "\n")
}

# Quitar el comentario y apuntar a TU archivo descargado del INEI:
# preparar_ipc("datos_raw/MI_IPC_2022_2024.csv", "datos_raw/ipc_cusco_2022_2024_raw.csv", 36)
# preparar_ipc("datos_raw/MI_IPC_2018_2021.csv", "datos_raw/ipc_cusco_2018_2021_raw.csv", 48)

# Verificación rápida (deben coincidir con la Tabla 3 de su informe):
#   promedios anuales: 105.36 / 112.26 / 113.84
#   diciembres:        109.89 / 112.95 / 114.80

# ==========================================================================
# PARTE B — EPEN 2023 CUSCO (microdatos INEI)
# --------------------------------------------------------------------------
# De dónde sale: https://proyectos.inei.gob.pe/microdatos → Encuesta
# Permanente de Empleo Nacional → 2023 → descargar el módulo de EMPLEO
# (donde están OCUP300 y FAC300_ANUAL). Viene en .sav (SPSS), .dta o .csv.
#
# COLUMNAS QUE NECESITA EL PROYECTO (ya las usaron en su Entrega 2):
#   C207          sexo (1 hombre, 2 mujer)
#   OCUP300       condición de ocupación (1 = ocupado)
#   Informal_P    empleo informal (1 = informal)
#   ingtrabw      ingreso laboral mensual (S/)
#   FAC300_ANUAL  factor de expansión anual
#   C366          nivel educativo; C366_1 / C366_2 grado o año aprobado
#   C309_COD      rama de actividad CIIU Rev. 4
#   <horas>       horas trabajadas a la semana (revisar nombre real en el
#                 registro de variables de la EPEN; podría ser C321 u otro)
#   <mes>         mes de la entrevista (revisar nombre real; podría ser MES)
# ==========================================================================

# --- B.1 Leer el archivo real (elige UNA opción según tu formato) ----------

# OPCIÓN 1: archivo SPSS (.sav) — el más común en el INEI
# install.packages("haven")   # solo la primera vez
# library(haven)
# epen_real <- as.data.frame(read_sav("datos_raw/TU_ARCHIVO_EPEN.sav"))

# OPCIÓN 2: archivo Stata (.dta)
# library(haven)
# epen_real <- as.data.frame(read_dta("datos_raw/TU_ARCHIVO_EPEN.dta"))

# OPCIÓN 3: archivo CSV (si el INEI te dio CSV o lo exportaste de Excel/SPSS)
# epen_real <- read.csv("datos_raw/TU_ARCHIVO_EPEN.csv", fileEncoding = "UTF-8")

# --- B.2 Normalizar nombres y tipos ----------------------------------------
# (esto se aplica igual venga de .sav, .dta o .csv)
preparar_epen <- function(epen_real) {
  names(epen_real) <- toupper(trimws(names(epen_real)))   # C207, OCUP300, ...

  # Las columnas "con etiquetas" de SPSS/Stata se convierten a número
  for (v in names(epen_real)) {
    if (!is.numeric(epen_real[[v]])) {
      conv <- suppressWarnings(as.numeric(as.character(epen_real[[v]])))
      if (sum(!is.na(conv)) > 0) epen_real[[v]] <- conv
    }
  }

  # ⚠️ REVISAR Y AJUSTAR: filtro geográfico. Si tu archivo ya es SOLO Cusco,
  #    comenta esta línea. Si es nacional, filtra el departamento (Cusco = "08";
  #    verifica el nombre de la variable: CCDD, DPTO, REGION, etc.)
  # epen_real <- epen_real[epen_real$CCDD == "08", ]

  # ⚠️ REVISAR Y AJUSTAR: nombres de horas y mes según el registro EPEN
  # epen_real$horas <- epen_real$C321      # ejemplo; cambia C321 por el real
  # epen_real$mes   <- epen_real$MES       # ejemplo; cambia MES por el real

  columnas <- c("C207", "OCUP300", "INFORMAL_P", "INGTRABW", "FAC300_ANUAL",
                "C366", "C366_1", "C366_2", "C309_COD", "HORAS", "MES")
  faltan <- setdiff(columnas, names(epen_real))
  if (length(faltan) > 0)
    stop("Faltan estas columnas, revisa los nombres: ", paste(faltan, collapse = ", "))

  salida <- epen_real[, columnas]
  salida$id <- seq_len(nrow(salida))
  # nombres exactos que espera el script 01:
  names(salida) <- c("C207", "OCUP300", "Informal_P", "ingtrabw", "FAC300_ANUAL",
                     "C366", "C366_1", "C366_2", "C309_COD", "horas", "mes", "id")
  salida
}

# epen_ok <- preparar_epen(epen_real)
# write.csv(epen_ok, "datos_raw/epen2023_cusco.csv", row.names = FALSE,
#           fileEncoding = "UTF-8")

# --- B.3 Verificación: deben salir los números de su Tabla 1 (Entrega 2) ---
#   Personas en la base:                    13 365
#   Ocupados (OCUP300 = 1):                  6 200
#   Con FAC300_ANUAL no vacío:               6 187
#   Con ingreso positivo (ingtrabw > 0):     5 353
# Si estos números coinciden, ¡la adaptación quedó perfecta!
verificar_epen <- function(epen_ok) {
  cat("Registros totales:      ", nrow(epen_ok), "  (esperado: 13365)\n")
  cat("Ocupados:               ", sum(epen_ok$OCUP300 == 1, na.rm = TRUE), "  (esperado: 6200)\n")
  oc <- epen_ok[epen_ok$OCUP300 == 1 & !is.na(epen_ok$FAC300_ANUAL), ]
  cat("Ocupados con factor:    ", nrow(oc), "  (esperado: 6187)\n")
  cat("Con ingreso positivo:   ",
      sum(oc$ingtrabw > 0, na.rm = TRUE), "  (esperado: 5353)\n")
}
# verificar_epen(epen_ok)

# ==========================================================================
# PARTE C — CHECKLIST FINAL
# ==========================================================================
# [ ] datos_raw/ipc_cusco_2022_2024_raw.csv  (36 filas; dic-2024 = 114.80)
# [ ] datos_raw/ipc_cusco_2018_2021_raw.csv  (48 filas, base 2009)
# [ ] datos_raw/epen2023_cusco.csv           (pasó la verificación B.3)
# [ ] Script 01, línea de lectura apunta a "datos_raw/epen2023_cusco.csv"
# [ ] NO correr 00_datos_ejemplo.R
# [ ] Correr 01 → 04 y comparar los resultados con su informe:
#       tablero_ipc_anual.csv debe dar 105.36 / 112.26 / 113.84
#       e informalidad ≈ 80.2 %, ingreso medio ≈ S/ 1 416, Gini ≈ 0.470
# ==========================================================================
