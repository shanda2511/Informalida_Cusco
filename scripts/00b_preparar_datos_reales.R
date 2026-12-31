# ==========================================================================
# SCRIPT 00b — ADAPTAR LOS DATOS REALES DEL INEI (.sav) AL FORMATO DEL PROYECTO
# --------------------------------------------------------------------------
# Archivos reales en datos_raw/:
#   - 08_Cusco_EPEN_Anual_2023.csv   (microdatos EPEN 2023, Cusco — ~108 MB)
#   - IPC_CUSCO.sav                  (serie del IPC de Cusco; ver nota en PASO 1)
#
# Qué produce (los "crudos" que esperan los scripts 01-04):
#   - datos_raw/epen2023_cusco.csv
#   - datos_raw/ipc_cusco_2022_2024_raw.csv   (36 meses, base dic-2021=100)
#   - datos_raw/ipc_cusco_2018_2021_raw.csv   (48 meses, base 2009=100)
#
# ==========================================================================

# --- 0. haven lee archivos .sav de SPSS (instalar UNA sola vez) ------------
# install.packages("haven")
library(haven)

# ==========================================================================
# PASO 1 — INSPECCIÓN: ver los nombres reales de las variables
# --------------------------------------------------------------------------
# ==========================================================================
epen_real <- read.csv("datos_raw/08_Cusco_EPEN_Anual_2023.csv",
                      fileEncoding = "UTF-8")

# El IPC_CUSCO.sav (3 KB) sí puede ser válido: una serie de ~84 meses pesa
# poco. Si read_sav falla o las columnas se ven raras, reemplázalo por tu
# Excel/CSV del IPC de la Entrega 2:  ipc_real <- read.csv("datos_raw/TU_IPC.csv")
ipc_real  <- as.data.frame(read_sav("datos_raw/IPC_CUSCO.sav"))

cat("=== Columnas de la EPEN ===\n");  print(names(epen_real))
cat("\n=== Columnas del IPC ===\n");    print(names(ipc_real))
cat("\n=== Primeras filas del IPC ===\n"); print(head(ipc_real, 15))

# Buscadores de ayuda (imprimen candidatos para horas, mes y departamento):
cat("\nCandidatos HORAS:   ", grep("HORA", names(epen_real), value = TRUE, ignore.case = TRUE), "\n")
cat("Candidatos MES:     ", grep("MES|FECHA", names(epen_real), value = TRUE, ignore.case = TRUE), "\n")
cat("Candidatos DPTO:    ", grep("CCDD|DPTO|DEPA|UBIGEO", names(epen_real), value = TRUE, ignore.case = TRUE), "\n")

# ==========================================================================
# PASO 2 — CONFIGURACIÓN 
# --------------------------------------------------------------------------
# A) Nombres en la EPEN (ya confirmados por su informe de la Entrega 2):
#    C207 sexo | OCUP300 ocupado | Informal_P informal | ingtrabw ingreso
#    FAC300_ANUAL factor | C366, C366_1, C366_2 educación | C309_COD CIIU
#
# B) 
VAR_HORAS <- "whoraT"    # <-- tu variable real de horas
VAR_MES   <- "MES"
#
# C) 
#    y el mes como texto "Ene.", "Feb.", ... — el código lo convierte solo):
IPC_ANIO <- "Año"       # <-- columna del año
IPC_MES  <- "Mes"       # <-- columna del mes (texto en español o número)
IPC_VAL  <- "IPC"       # <-- columna del índice
# ==========================================================================

# ==========================================================================
# PASO 3 — EPEN: normalizar y guardar
# ==========================================================================
preparar_epen <- function(epen_real) {
  names(epen_real) <- toupper(trimws(names(epen_real)))   # C207, OCUP300, ...
  
  # Renombrar horas y mes al nombre que espera el proyecto
  vh <- toupper(VAR_HORAS); vm <- toupper(VAR_MES)
  if (!(vh %in% names(epen_real))) stop("No existe la variable de horas '", vh,
                                        "'. Revisa el PASO 1 y corrige VAR_HORAS en el PASO 2.")
  if (!(vm %in% names(epen_real))) stop("No existe la variable de mes '", vm,
                                        "'. Revisa el PASO 1 y corrige VAR_MES en el PASO 2.")
  names(epen_real)[names(epen_real) == vh] <- "HORAS"
  names(epen_real)[names(epen_real) == vm] <- "MES"
  
  # Las columnas etiquetadas de SPSS se pasan a número
  for (v in names(epen_real)) {
    if (!is.numeric(epen_real[[v]])) {
      conv <- suppressWarnings(as.numeric(as.character(epen_real[[v]])))
      if (sum(!is.na(conv)) > 0) epen_real[[v]] <- conv
    }
  }
  epen_real <- epen_real[epen_real$CCDD == 8, ]   # 8 = Cusco (13,365 registros)
  
  columnas <- c("C207", "OCUP300", "INFORMAL_P", "INGTRABW", "FAC300_ANUAL",
                "C366", "C366_1", "C366_2", "C309_COD", "HORAS", "MES")
  faltan <- setdiff(columnas, names(epen_real))
  if (length(faltan) > 0)
    stop("Faltan columnas: ", paste(faltan, collapse = ", "),
         "\nRevisa los nombres con el PASO 1.")
  
  salida <- epen_real[, columnas]
  salida$id <- seq_len(nrow(salida))
  names(salida) <- c("C207", "OCUP300", "Informal_P", "ingtrabw", "FAC300_ANUAL",
                     "C366", "C366_1", "C366_2", "C309_COD", "horas", "mes", "id")
  salida
}

epen_ok <- preparar_epen(epen_real)
write.csv(epen_ok, "datos_raw/epen2023_cusco.csv", row.names = FALSE,
          fileEncoding = "UTF-8")

# --- Verificación: deben salir los números de su Tabla 1 (Entrega 2) -------
cat("\n=== Verificación EPEN (meta: 13365 / 6200 / 6187 / 5353) ===\n")
cat("Registros totales:      ", nrow(epen_ok), "\n")
oc1 <- epen_ok[epen_ok$OCUP300 == 1 & !is.na(epen_ok$FAC300_ANUAL), ]
cat("Ocupados:               ", sum(epen_ok$OCUP300 == 1, na.rm = TRUE), "\n")
cat("Ocupados con factor:    ", nrow(oc1), "\n")
cat("Con ingreso positivo:   ", sum(oc1$ingtrabw > 0, na.rm = TRUE), "\n")

# ==========================================================================
# PASO 4 — IPC: normalizar, separar en dos archivos y verificar
# ==========================================================================
preparar_ipc <- function(ipc_real) {
  d <- data.frame(anio    = as.numeric(ipc_real[[IPC_ANIO]]),
                  mes_raw = trimws(as.character(ipc_real[[IPC_MES]])),
                  ipc     = as.numeric(ipc_real[[IPC_VAL]]))
  # Acepta el mes como número (1-12) o como texto ("Ene.", "feb", "Marzo"...)
  meses_txt <- c("ene","feb","mar","abr","may","jun",
                 "jul","ago","sep","oct","nov","dic")
  num <- suppressWarnings(as.numeric(d$mes_raw))
  m3  <- tolower(substr(d$mes_raw, 1, 3))
  m3[m3 == "set"] <- "sep"   # en Perú setiembre se abrevia "Set."
  d$mes <- ifelse(!is.na(num), num, match(m3, meses_txt))
  if (any(is.na(d$mes))) stop("Meses no reconocidos: ",
                              paste(unique(d$mes_raw[is.na(d$mes)]), collapse = ", "))
  d <- d[!is.na(d$ipc), c("anio", "mes", "ipc")]
  d <- d[order(d$anio, d$mes), ]
  d <- d[!duplicated(d[c("anio", "mes")]), ]
  d
}

ipc_ok <- preparar_ipc(ipc_real)
cat("Años disponibles en el IPC:", paste(range(ipc_ok$anio), collapse = " a "), "\n")

# Separar los dos tramos (ajusta los años si tu serie difiere)
ipc_22_24 <- ipc_ok[ipc_ok$anio %in% 2022:2024, ]
ipc_18_21 <- ipc_ok[ipc_ok$anio %in% 2018:2021, ]

# Si este archivo NO trae 2018-2021, intentar con la serie larga del otro .sav
if (nrow(ipc_18_21) == 0 && file.exists("datos_raw/IPC CUSCO.sav")) {
  cat(" Este archivo no trae 2018-2021; leyendo 'IPC CUSCO.sav' (serie larga)...\n")
  ipc_larga_real <- as.data.frame(read_sav("datos_raw/IPC CUSCO.sav"))
  ipc_18_21 <- preparar_ipc(ipc_larga_real)
  ipc_18_21 <- ipc_18_21[ipc_18_21$anio %in% 2018:2021, ]
}

write.csv(ipc_22_24, "datos_raw/ipc_cusco_2022_2024_raw.csv", row.names = FALSE)
if (nrow(ipc_18_21) > 0)
  write.csv(ipc_18_21, "datos_raw/ipc_cusco_2018_2021_raw.csv", row.names = FALSE)

cat("\n=== Verificación IPC ===\n")
cat("2022-2024:", nrow(ipc_22_24), "meses (meta: 36) |",
    "dic-2024 =", ipc_22_24$ipc[ipc_22_24$anio == 2024 & ipc_22_24$mes == 12],
    "\n")
cat("2018-2021:", nrow(ipc_18_21), "meses (meta: 48)\n")
cat("Promedios anuales 2022-2024:\n")
print(round(tapply(ipc_22_24$ipc, ipc_22_24$anio, mean), 2))

cat("\n✔ Si las metas coinciden, la adaptación quedó lista.\n")
cat("  Ahora cambia UNA línea en scripts/01_limpieza_datos.R (ver encabezado)\n")
cat("  y corre los scripts 01 → 04.\n")