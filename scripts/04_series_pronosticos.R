# ==========================================================================
# ENTREGA FINAL (UNIDAD III): Series de tiempo y pronósticos del IPC de Cusco
# Curso: Análisis de Datos Económicos — UNSAAC
# Requiere: datos_clean/ipc_cusco_2022_2024.csv (columnas: anio, mes, ipc)
#           datos_clean/ipc_cusco_2018_2021.csv (serie larga, base 2009=100)
# Nota: usar RUTAS RELATIVAS. No usar setwd() con rutas absolutas.
# ==========================================================================

# --------------------------------------------------------------------------
# 0. Cargar datos (rutas relativas)
# --------------------------------------------------------------------------
ipc       <- read.csv("datos_clean/ipc_cusco_2022_2024.csv", fileEncoding = "UTF-8")
ipc_larga <- read.csv("datos_clean/ipc_cusco_2018_2021.csv", fileEncoding = "UTF-8")

# --------------------------------------------------------------------------
# 1. Crear la serie de tiempo mensual (ene-2022 a dic-2024)
# --------------------------------------------------------------------------
serie <- ts(ipc$ipc, start = c(2022, 1), frequency = 12)

# --------------------------------------------------------------------------
# 2. Descomposición STL: tendencia, estacionalidad y componente irregular
# --------------------------------------------------------------------------
desc_stl <- stl(serie, s.window = "periodic", robust = TRUE)

png("reportes/fig_descomposicion_stl.png", width = 900, height = 700, res = 110)
plot(desc_stl, main = "Descomposición STL del IPC de Cusco (2022–2024)")
dev.off()

# --------------------------------------------------------------------------
# 3. Modelos de pronóstico
#    - Referencia: Naïve y Naïve estacional
#    - Suavizamiento: Holt-Winters aditivo
#    - Tendencia: lineal y con dummies estacionales
# --------------------------------------------------------------------------
tabla_t <- function(y) data.frame(y = as.numeric(y), t = seq_along(y),
                                  mes = factor(cycle(y), levels = 1:12))

futuro <- function(y, h) data.frame(
  t   = length(y) + 1:h,
  mes = factor((cycle(y)[length(y)] + 0:(h - 1)) %% 12 + 1, levels = 1:12))

modelos <- list(
  "Naive"                     = function(y, h) rep(as.numeric(tail(y, 1)), h),
  "Naive estacional"          = function(y, h) rep(as.numeric(tail(y, 12)), length.out = h),
  "Holt-Winters aditivo"      = function(y, h) as.numeric(predict(HoltWinters(y, seasonal = "additive"), n.ahead = h)),
  "Tendencia lineal"          = function(y, h) as.numeric(predict(lm(y ~ t, tabla_t(y)), futuro(y, h))),
  "Tendencia + dummies mes"   = function(y, h) as.numeric(predict(lm(y ~ t + mes, tabla_t(y)), futuro(y, h)))
)

# --------------------------------------------------------------------------
# 4. Validación fuera de muestra (backtesting):
#    entrenar con 2022–2023 y pronosticar 2024; medir RMSE y MAPE
# --------------------------------------------------------------------------
entreno <- window(serie, end = c(2023, 12))
prueba  <- as.numeric(window(serie, start = c(2024, 1)))

pred_bt <- sapply(modelos, function(f) f(entreno, 12))

errores <- data.frame(
  Modelo = names(modelos),
  RMSE   = apply(pred_bt, 2, function(p) sqrt(mean((prueba - p)^2))),
  MAPE   = apply(pred_bt, 2, function(p) mean(abs((prueba - p) / prueba)) * 100),
  row.names = NULL)
errores <- errores[order(errores$RMSE), ]
print(errores)
write.csv(errores, "datos_clean/errores_backtesting.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# 5. Serie larga (2018–2024): empalme de base y ciclo con filtro HP
# --------------------------------------------------------------------------
# 5.1 Empalmar base 2009=100 a base dic-2021=100
base_dic21 <- ipc_larga$ipc[ipc_larga$anio == 2021 & ipc_larga$mes == 12]
ipc_empalme <- ipc_larga$ipc / base_dic21 * 100
serie_larga <- ts(c(ipc_empalme, ipc$ipc), start = c(2018, 1), frequency = 12)

# 5.2 Filtro de Hodrick-Prescott (lambda = 129600 para datos mensuales)
filtro_hp <- function(y, lambda = 129600) {
  n <- length(y)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), as.numeric(y)))
}

# 5.3 Serie = tendencia + estacionalidad + ciclo + irregular
estacional <- as.numeric(stl(serie_larga, s.window = "periodic", robust = TRUE)$time.series[, "seasonal"])
sin_estac  <- as.numeric(serie_larga) - estacional
tendencia  <- filtro_hp(sin_estac)
resto      <- sin_estac - tendencia
ciclo      <- as.numeric(stats::filter(resto, rep(1 / 7, 7)))
ciclo[is.na(ciclo)] <- resto[is.na(ciclo)]

componentes <- ts(cbind(Serie      = as.numeric(serie_larga),
                        Tendencia  = tendencia,
                        Estacional = estacional,
                        Ciclo      = ciclo,
                        Irregular  = resto - ciclo),
                  start = c(2018, 1), frequency = 12)

png("reportes/fig_componentes_ipc.png", width = 900, height = 800, res = 110)
plot(componentes, main = "Componentes del IPC de Cusco (2018–2024)")
dev.off()

# --------------------------------------------------------------------------
# 6. Comparación con proyecciones oficiales (BCRP y MEF)
#    Proyecciones de inflación dic-dic (Perú / Lima Metropolitana)
# --------------------------------------------------------------------------
BCRP_2024 <- 2.3   # Reporte de Inflación dic-2023 (rango central)
MEF_2024  <- 3.0   # MMM 2024–2027 (ago. 2023)

ipc_dic23 <- as.numeric(tail(entreno, 1))
ipc_dic24 <- tail(prueba, 1)

ipc_proy <- c(ipc_dic23 * (1 + c(BCRP_2024, MEF_2024) / 100),
              sapply(modelos, function(f) f(entreno, 12)[12]))

comparacion <- data.frame(
  Fuente         = c("BCRP", "MEF", names(modelos)),
  Inflacion_2024 = (ipc_proy / ipc_dic23 - 1) * 100,
  Error_IPC      = abs(ipc_proy - ipc_dic24),
  Error_pct      = abs(ipc_proy / ipc_dic24 - 1) * 100,
  row.names = NULL)
comparacion <- comparacion[order(comparacion$Error_pct), ]
print(comparacion)
write.csv(comparacion, "datos_clean/comparacion_bcrp_mef.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# 7. Pronóstico 2025 con el mejor modelo (menor RMSE en backtesting)
# --------------------------------------------------------------------------
mejor     <- errores$Modelo[1]
cat("Mejor modelo según backtesting:", mejor, "\n")

pred_2025 <- modelos[[mejor]](serie, 12)
infla_2025 <- (pred_2025[12] / as.numeric(tail(serie, 1)) - 1) * 100
cat(sprintf("Inflación proyectada dic-2025 (%%): %.2f\n", infla_2025))

serie_pred <- ts(c(as.numeric(serie), pred_2025), start = c(2022, 1), frequency = 12)

png("reportes/fig_pronostico_2025.png", width = 900, height = 550, res = 110)
plot(serie_pred, type = "n", ylab = "IPC (base dic-2021 = 100)",
     main = paste("IPC de Cusco: observado y pronóstico 2025 —", mejor))
lines(window(serie_pred, end = c(2024, 12)), lwd = 2)
lines(window(serie_pred, start = c(2025, 1)), col = "red", lwd = 2, lty = 2)
legend("topleft", c("Observado", "Pronóstico 2025"),
       col = c("black", "red"), lty = c(1, 2), lwd = 2, bty = "n")
dev.off()

write.csv(data.frame(anio = 2025, mes = 1:12, ipc_pronosticado = round(pred_2025, 2)),
          "datos_clean/pronostico_ipc_2025.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# 8. Escenarios oficiales 2025 y ejercicio ilustrativo (Tabla 16 del informe)
#    ¿Cuánto tendría que subir un ingreso de S/ 1 416 para mantener el
#    poder de compra bajo cada escenario de inflación?
# --------------------------------------------------------------------------
BCRP_2025 <- 2.0   # Reporte de Inflación dic-2024 (escenario central)
MEF_2025  <- 2.5   # MMM 2025-2028 (escenario alto)
ingreso_base <- 1416

escenarios_2025 <- data.frame(
  Escenario   = c("Central (BCRP)", "Alto (MEF)"),
  Inflacion   = c(BCRP_2025, MEF_2025),
  Ingreso_necesario = round(ingreso_base * (1 + c(BCRP_2025, MEF_2025) / 100))
)
print(escenarios_2025)
write.csv(escenarios_2025, "datos_clean/escenarios_2025.csv", row.names = FALSE)

cat("Listo: tablas en datos_clean/ y figuras en reportes/\n")
