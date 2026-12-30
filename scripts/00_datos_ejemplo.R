# ==========================================================================
# SCRIPT 00 — DATOS DE EJEMPLO (SIMULADOS) PARA PROBAR QUE TODO EL CÓDIGO CORRE
# --------------------------------------------------------------------------
# ⚠️ IMPORTANTE: Este script genera datos SIMULADOS con características
#    parecidas a las reales (IPC ancla con los valores publicados en su
#    informe: dic-2022 = 109.89, dic-2023 = 112.95, dic-2024 = 114.80;
#    EPEN con 80% informalidad, ingreso medio ~S/ 1 416, Gini ~0.47).
#
#    ► Cuando tengan sus datos REALES del INEI (IPC y EPEN 2023),
#      NO ejecuten este script: copien sus archivos a datos_raw/
#      respetando los mismos nombres de columna y empiecen desde el script 01.
#
# Uso: source("scripts/00_datos_ejemplo.R")   # desde la raíz del proyecto
# ==========================================================================

set.seed(2026)   # semilla fija: los datos simulados son reproducibles

dir.create("datos_raw", showWarnings = FALSE)

# --------------------------------------------------------------------------
# 1. IPC de Cusco 2022-2024 (base dic-2021 = 100)
#    Serie de ejemplo que respeta los valores clave del informe:
#    promedios anuales 105.36 / 112.26 / 113.84 y diciembres 109.89 / 112.95 / 114.80
# --------------------------------------------------------------------------
ipc_22 <- c(100.41, 100.59, 102.29, 103.32, 104.38, 105.35,
            106.16, 106.91, 107.55, 108.41, 109.06, 109.89)
ipc_23 <- c(111.26, 112.48, 111.53, 111.85, 112.20, 112.50,
            112.75, 112.60, 112.45, 112.40, 112.15, 112.95)
ipc_24 <- c(112.77, 112.76, 113.24, 113.45, 113.60, 113.75,
            113.95, 114.15, 114.35, 114.55, 114.71, 114.80)

ipc_raw <- data.frame(
  anio = rep(2022:2024, each = 12),
  mes  = rep(1:12, 3),
  ipc  = c(ipc_22, ipc_23, ipc_24)
)
write.csv(ipc_raw, "datos_raw/ipc_cusco_2022_2024_raw.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# 2. IPC de Cusco 2018-2021 (base 2009 = 100) — solo para estimar el ciclo
#    En la realidad se descarga del INEI con base 2009; aquí se simula una
#    trayectoria creciente con inflación moderada y repunte en 2021.
# --------------------------------------------------------------------------
n_larga <- 48
t_larga <- 1:n_larga
nivel   <- 118 + 0.28 * t_larga + pmax(0, t_larga - 36) * 0.55   # acelera en 2021
estac   <- 0.4 * sin(2 * pi * t_larga / 12)                      # leve estacionalidad
ruido   <- rnorm(n_larga, 0, 0.25)
ipc_larga_raw <- data.frame(
  anio = rep(2018:2021, each = 12),
  mes  = rep(1:12, 4),
  ipc  = round(nivel + estac + ruido, 2)
)
write.csv(ipc_larga_raw, "datos_raw/ipc_cusco_2018_2021_raw.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# 3. EPEN 2023 Cusco SIMULADA
#    Reproduce la estructura de la Tabla 1 del informe de la Entrega 2:
#    13 365 registros → 6 200 ocupados (OCUP300 = 1) → 13 sin factor de
#    expansión → 834 ocupados con ingreso cero → 5 353 con ingreso positivo.
#    Variables originales: C207 (sexo), OCUP300, Informal_P, ingtrabw,
#    FAC300_ANUAL, C366 / C366_1 / C366_2 (educación), C309_COD (CIIU), mes.
# --------------------------------------------------------------------------
n_total <- 13365
id      <- 1:n_total

# --- Ocupación: 6 200 ocupados, el resto no ocupados ---
ocup300 <- sample(c(rep(1L, 6200), rep(0L, n_total - 6200)))

# --- Sexo (C207: 1 = hombre, 2 = mujer); 45.9% mujeres ---
c207 <- sample(c(1L, 2L), n_total, replace = TRUE, prob = c(0.541, 0.459))

# --- Sectores CIIU (C309_COD) con la estructura del informe ---
sectores <- c("agro", "comercio", "adm_pub", "otros_serv", "alojamiento",
              "transporte", "manufactura", "construccion", "mineria")
prob_sec <- c(0.395, 0.148, 0.131, 0.074, 0.073, 0.059, 0.057, 0.056, 0.007)
ciiu_ej  <- c(1, 47, 84, 90, 55, 49, 15, 41, 7)   # códigos CIIU Rev.4 típicos
sector   <- sample(sectores, n_total, replace = TRUE, prob = prob_sec)
c309_cod <- ciiu_ej[match(sector, sectores)]

# --- Educación: nivel (C366), año/grado aprobado (C366_1, C366_2) ---
#     1=inicial 3=primaria 5=secundaria 7=sup. no univ. 9=sup. univ. 11=posgrado
c366 <- sample(c(1, 3, 5, 7, 9, 11), n_total, replace = TRUE,
               prob = c(0.03, 0.22, 0.42, 0.15, 0.17, 0.01))
c366_1 <- sample(0:6, n_total, replace = TRUE)   # último grado/año aprobado
c366_2 <- NA_integer_                            # (alternativo según nivel)

# --- Informalidad (Informal_P): depende del sector, como en el informe ---
prob_inf <- c(agro = 0.997, comercio = 0.78, adm_pub = 0.32,
              otros_serv = 0.62, alojamiento = 0.88, transporte = 0.85,
              manufactura = 0.81, construccion = 0.86, mineria = 0.60)
informal_p <- rbinom(n_total, 1, prob_inf[sector])

# --- Años de educación construidos (para simular el ingreso) ---
#     OJO: se construye con LA MISMA fórmula del script 01 para que la
#     regresión recupere el rendimiento de la educación (~6% por año)
anios_base <- c("1" = 0, "3" = 0, "5" = 6, "7" = 11, "9" = 11, "11" = 16)
educ <- anios_base[as.character(c366)] + c366_1
educ[c366 == 3] <- pmin(educ[c366 == 3], 6)    # primaria: máx 6
educ[c366 == 5] <- pmin(educ[c366 == 5], 11)   # secundaria: máx 11
educ <- pmin(18, pmax(0, educ))

# --- Horas trabajadas a la semana ---
horas <- pmax(4, pmin(84, round(rnorm(n_total, 38 - 3 * (c207 == 2), 12))))

# --- Ingreso laboral mensual (ingtrabw), en soles ---
#     log-lineal: educación +6%, informalidad −64%, mujer −20% aprox.
#     (parámetros calibrados para reproducir los promedios del informe:
#      total ~S/ 1 400, formales ~S/ 2 750, informales ~S/ 970, Gini ~0.47)
eps <- rnorm(n_total, 0, 0.70)
lning <- 6.90 + 0.055 * educ - 1.02 * informal_p - 0.22 * (c207 == 2) +
         0.008 * horas + eps
ingtrabw <- round(exp(lning), 0)

# --- 834 ocupados con ingreso cero (trabajadores familiares no remunerados),
#     sobre todo en agro ---
en_agro <- which(ocup300 == 1 & sector == "agro")
ceros   <- c(sample(en_agro, 600),
             sample(setdiff(which(ocup300 == 1), en_agro), 234))
ingtrabw[ceros] <- 0

# --- Ingreso de los NO ocupados: sin dato ---
ingtrabw[ocup300 == 0] <- NA

# --- Factor de expansión anual (FAC300_ANUAL) ---
fac300 <- round(runif(n_total, 105, 145), 1)
# 13 ocupados con factor perdido (para ejercitar la limpieza)
fac300[sample(which(ocup300 == 1), 13)] <- NA

# --- Mes de entrevista (para deflactar con el IPC de ese mes) ---
mes <- sample(1:12, n_total, replace = TRUE)

# --- Ensamblar la base cruda ---
epen_raw <- data.frame(id, C207 = c207, OCUP300 = ocup300,
                       Informal_P = informal_p, ingtrabw,
                       FAC300_ANUAL = fac300, C366 = c366, C366_1 = c366_1,
                       C366_2 = c366_2, C309_COD = c309_cod, horas, mes)

# --- "Ensuciar" un poco para que el script 01 tenga qué limpiar ---
epen_raw <- rbind(epen_raw, epen_raw[c(100, 2500), ])      # 2 duplicados
epen_raw$ingtrabw[3000] <- 999999                          # 1 outlier extremo
epen_raw$ingtrabw[4500] <- NA                              # 1 ingreso perdido

write.csv(epen_raw, "datos_raw/epen2023_cusco_SIMULADA.csv", row.names = FALSE)

cat("Datos de ejemplo creados en datos_raw/:\n")
cat(" - ipc_cusco_2022_2024_raw.csv  (36 meses, base dic-2021=100)\n")
cat(" - ipc_cusco_2018_2021_raw.csv  (48 meses, base 2009=100)\n")
cat(" - epen2023_cusco_SIMULADA.csv  (", nrow(epen_raw), "registros)\n", sep = "")
cat("\n⚠️  Recuerda: son datos SIMULADOS solo para probar el código.\n")
cat("    Con sus datos reales del INEI, empiecen desde el script 01.\n")
