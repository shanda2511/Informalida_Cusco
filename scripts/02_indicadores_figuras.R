# ==========================================================================
# SCRIPT 02 — TABLERO DE INDICADORES, DESIGUALDAD Y GALERÍA DE GRÁFICOS
#           (Entrega 2: análisis estadístico descriptivo)
# --------------------------------------------------------------------------
# Requiere haber corrido scripts/01_limpieza_datos.R
# Todo se calcula PONDERADO con el factor de expansión (FAC300_ANUAL).
# Guarda tablas en datos_clean/ y figuras PNG en reportes/.
# ==========================================================================

dir.create("reportes", showWarnings = FALSE)

ipc  <- read.csv("datos_clean/ipc_cusco_2022_2024.csv", fileEncoding = "UTF-8")
epen <- read.csv("datos_clean/epen_cusco_limpia.csv",  fileEncoding = "UTF-8")

# Al leer desde CSV, las variables categóricas vuelven como texto: se
# reconvierten a factor para que levels() y los gráficos funcionen.
epen$sector <- factor(epen$sector)
epen$nivel  <- factor(epen$nivel,
  levels = c("Inicial o sin nivel", "Primaria", "Secundaria",
             "Superior no universitaria", "Superior universitaria", "Posgrado"))

# Paleta accesible (Okabe-Ito, apta para daltónicos) — calidad editorial
AZUL <- "#0072B2"; NARANJA <- "#E69F00"; VERDE <- "#009E73"; GRIS <- "#666666"

# --------------------------------------------------------------------------
# Funciones ponderadas (equivalente a survey::svymean / svyquantile de R
# o a [pw=factor] de Stata)
# --------------------------------------------------------------------------
wmean <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)])

# Percentiles ponderados
wquantile <- function(x, w, probs) {
  o  <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  sapply(probs, function(p) x[which(cw >= p)[1]])
}

# Gini ponderado con la fórmula trapezoidal sobre la curva de Lorenz:
# G = 1 - sum( (X_i - X_{i-1}) * (Y_i + Y_{i-1}) )
wgini <- function(x, w) {
  o  <- order(x); x <- x[o]; w <- w[o]
  X  <- cumsum(w) / sum(w)                 # % acumulado de ocupados
  Y  <- cumsum(x * w) / sum(x * w)         # % acumulado del ingreso
  X  <- c(0, X); Y <- c(0, Y)
  1 - sum(diff(X) * (Y[-1] + Y[-length(Y)]))
}

# Curva de Lorenz ponderada (para graficar)
wlorenz <- function(x, w) {
  o <- order(x); x <- x[o]; w <- w[o]
  list(X = c(0, cumsum(w) / sum(w)),
       Y = c(0, cumsum(x * w) / sum(x * w)))
}

# ==========================================================================
# 1. TABLERO DE INFLACIÓN EN CUSCO, 2022-2024 (Tabla 3 del informe)
# ==========================================================================
ipc$var_mensual     <- c(NA, diff(ipc$ipc) / ipc$ipc[-nrow(ipc)] * 100)
ipc$var_interanual  <- c(rep(NA, 12),
                         ipc$ipc[13:36] / ipc$ipc[1:24] * 100 - 100)

tablero_ipc <- do.call(rbind, lapply(split(ipc, ipc$anio), function(d) {
  data.frame(
    anio             = d$anio[1],
    ipc_promedio     = mean(d$ipc),
    ipc_diciembre    = d$ipc[d$mes == 12],
    inflacion_dicdic = NA_real_,          # se completa abajo
    var_mensual_max  = max(d$var_mensual, na.rm = TRUE),   # enero 2022 es NA;
    var_mensual_min  = min(d$var_mensual, na.rm = TRUE)    # en los demás años sí cuenta
  )
}))
dic <- ipc$ipc[ipc$mes == 12]                       # IPC de cada diciembre
tablero_ipc$inflacion_dicdic <- c(NA, diff(dic) / dic[-length(dic)] * 100)
tablero_ipc[2:4] <- round(tablero_ipc[2:4], 2)
tablero_ipc[5:6] <- round(tablero_ipc[5:6], 2)
print(tablero_ipc)
write.csv(tablero_ipc, "datos_clean/tablero_ipc_anual.csv", row.names = FALSE)

# Crecimiento promedio mensual (media geométrica) y anualizado
vm      <- ipc$var_mensual[-1] / 100
g_mes   <- (prod(1 + vm))^(1 / length(vm)) - 1
cat(sprintf("Crecimiento promedio mensual: %.2f %%  (anualizado: %.1f %%)\n",
            g_mes * 100, ((1 + g_mes)^12 - 1) * 100))
cat(sprintf("Máximo interanual: %s | Mínimo interanual: %s\n",
            format(max(ipc$var_interanual, na.rm = TRUE), digits = 3),
            format(min(ipc$var_interanual, na.rm = TRUE), digits = 3)))

# --- Figura 1: variación interanual y mensual del IPC ----------------------
png("reportes/fig01_variacion_ipc.png", width = 900, height = 520, res = 110)
par(mar = c(4, 4.5, 3, 1))
fecha <- ipc$anio + (ipc$mes - 1) / 12
plot(fecha, ipc$var_interanual, type = "l", lwd = 2.2, col = AZUL,
     xlab = "", ylab = "Variación (%)",
     main = "Variación interanual y mensual del IPC de Cusco, 2022-2024",
     ylim = range(ipc$var_mensual, ipc$var_interanual, na.rm = TRUE))
lines(fecha, ipc$var_mensual, lwd = 1.8, col = NARANJA)
abline(h = 0, col = GRIS, lty = 3)
legend("topright", c("Interanual", "Mensual"), col = c(AZUL, NARANJA),
       lwd = 2, bty = "n")
mtext("Fuente: elaboración propia con datos del INEI (IPC Cusco).", 1, 3, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# ==========================================================================
# 2. DEFLACTACIÓN: ingreso real a precios de dic-2021 (Tabla 4)
# ==========================================================================
# Se deflacta cada ingreso con el IPC de Cusco del MES de la entrevista:
#   Ingreso real = (Ingreso nominal / IPC_mes) * 100
ipc_2023 <- ipc$ipc[ipc$anio == 2023]
epen$ipc_mes <- ipc_2023[epen$mes]
epen$ing_real <- epen$ing / epen$ipc_mes * 100

grupos <- list("Total Cusco" = rep(TRUE, nrow(epen)),
               "Hombres"     = epen$mujer == 0,
               "Mujeres"     = epen$mujer == 1,
               "Formales"    = epen$informal == 0,
               "Informales"  = epen$informal == 1)
tabla_deflac <- data.frame(
  Grupo   = names(grupos),
  Nominal = sapply(grupos, function(g) wmean(epen$ing[g],      epen$FAC300_ANUAL[g])),
  Real    = sapply(grupos, function(g) wmean(epen$ing_real[g], epen$FAC300_ANUAL[g])),
  row.names = NULL
)
tabla_deflac[2:3] <- round(tabla_deflac[2:3])
print(tabla_deflac)
write.csv(tabla_deflac, "datos_clean/deflactacion_ingreso.csv", row.names = FALSE)

# --- Figura 2: ingreso promedio nominal y real por mes, 2023 ----------------
ing_mes <- do.call(rbind, lapply(1:12, function(m) {
  g <- epen$mes == m
  data.frame(mes = m,
             nominal = wmean(epen$ing[g], epen$FAC300_ANUAL[g]),
             real    = wmean(epen$ing_real[g], epen$FAC300_ANUAL[g]))
}))
png("reportes/fig02_ingreso_nominal_real.png", width = 900, height = 520, res = 110)
par(mar = c(5, 4.5, 3, 1))
plot(ing_mes$mes, ing_mes$nominal, type = "b", pch = 19, lwd = 2, col = AZUL,
     xlab = "Mes de 2023", ylab = "Ingreso promedio (S/)",
     main = "Ingreso laboral promedio nominal y real por mes, 2023",
     ylim = range(ing_mes$nominal, ing_mes$real), xaxt = "n")
lines(ing_mes$mes, ing_mes$real, type = "b", pch = 17, lwd = 2, col = NARANJA)
axis(1, at = 1:12)
legend("topright", c("Nominal", "Real (S/ de dic-2021)"),
       col = c(AZUL, NARANJA), pch = c(19, 17), lwd = 2, bty = "n")
mtext("Fuente: EPEN 2023 e IPC de Cusco (INEI). Promedios ponderados.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# ==========================================================================
# 3. ESTRUCTURA SECTORIAL DEL EMPLEO (Tabla 5)
# ==========================================================================
tabla_sector <- do.call(rbind, lapply(levels(epen$sector), function(s) {
  g <- epen$sector == s & !is.na(epen$sector)
  data.frame(
    Sector        = s,
    Participacion = sum(epen$FAC300_ANUAL[g]) / sum(epen$FAC300_ANUAL) * 100,
    Ocupados      = sum(epen$FAC300_ANUAL[g]),
    Informalidad  = wmean(epen$informal[g], epen$FAC300_ANUAL[g]) * 100,
    Ingreso_prom  = wmean(epen$ing[g], epen$FAC300_ANUAL[g]),
    Mujeres       = wmean(epen$mujer[g], epen$FAC300_ANUAL[g]) * 100
  )
}))
tabla_sector <- tabla_sector[order(-tabla_sector$Participacion), ]
tabla_sector[-1] <- round(tabla_sector[-1], 1)
tabla_sector$Ocupados <- round(tabla_sector$Ocupados)
print(tabla_sector)
write.csv(tabla_sector, "datos_clean/estructura_sectorial.csv", row.names = FALSE)

# --- Figura 3: participación sectorial --------------------------------------
png("reportes/fig03_sectorial.png", width = 900, height = 560, res = 110)
par(mar = c(5, 13, 3, 1))
ts_ord <- tabla_sector[order(tabla_sector$Participacion), ]
barplot(ts_ord$Participacion, names.arg = ts_ord$Sector, horiz = TRUE, las = 1,
        col = AZUL, border = NA, xlab = "Participación en el empleo (%)",
        main = "Participación sectorial del empleo en Cusco, 2023")
mtext("Fuente: EPEN 2023 (INEI). Población ocupada expandida.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# ==========================================================================
# 4. INDICADORES SOCIOECONÓMICOS PONDERADOS
# ==========================================================================

# --- 4.1 Ingreso por sexo y formalidad (Figura 4) ---------------------------
celdas <- list("Hombre formal"   = epen$mujer == 0 & epen$informal == 0,
               "Hombre informal" = epen$mujer == 0 & epen$informal == 1,
               "Mujer formal"    = epen$mujer == 1 & epen$informal == 0,
               "Mujer informal"  = epen$mujer == 1 & epen$informal == 1)
ing_4 <- sapply(celdas, function(g) wmean(epen$ing[g], epen$FAC300_ANUAL[g]))

png("reportes/fig04_ingreso_sexo_formalidad.png", width = 900, height = 540, res = 110)
par(mar = c(5, 4.5, 3, 1))
bp <- barplot(ing_4, col = c(AZUL, AZUL, NARANJA, NARANJA), border = NA,
              density = c(100, 30, 100, 30),
              ylab = "Ingreso promedio mensual (S/)",
              main = "Ingreso laboral promedio por sexo y condición de formalidad",
              ylim = c(0, max(ing_4) * 1.15))
text(bp, ing_4, paste0("S/ ", round(ing_4)), pos = 3, cex = 0.9)
legend("topleft", c("Hombres", "Mujeres", "Formal", "Informal"),
       fill = c(AZUL, NARANJA, "white", "white"),
       density = c(NA, NA, 100, 30), border = c(NA, NA, "black", "black"),
       bty = "n", cex = 0.85)
mtext("Fuente: EPEN 2023 (INEI). Promedios ponderados con FAC300_ANUAL.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# --- 4.2 Informalidad: Cusco vs Perú (Figura 5) ------------------------------
# Cusco sobre TODOS los ocupados, igual que la tasa nacional
base <- read.csv("datos_raw/epen2023_cusco.csv", fileEncoding = "UTF-8")
base <- base[which(base$OCUP300 == 1 & !is.na(base$FAC300_ANUAL) & !is.na(base$Informal_P)), ]
tasa_cusco <- wmean(as.integer(base$Informal_P == 1), base$FAC300_ANUAL) * 100
tasa_peru  <- 71.1    # INEI, Producción y empleo informal 2022-2023
cat(sprintf("Informalidad Cusco: %.1f %% | Perú: %.1f %% (diferencia: %.1f p.p.)\n",
            tasa_cusco, tasa_peru, tasa_cusco - tasa_peru))

png("reportes/fig05_informalidad_cusco_peru.png", width = 760, height = 520, res = 110)
par(mar = c(5, 4.5, 3, 1))
bp <- barplot(c(Cusco = tasa_cusco, "Perú" = tasa_peru),
              col = c(NARANJA, GRIS), border = NA, ylim = c(0, 100),
              ylab = "Tasa de empleo informal (%)",
              main = "Tasa de empleo informal: Cusco y Perú, 2023")
text(bp, c(tasa_cusco, tasa_peru),
     paste0(round(c(tasa_cusco, tasa_peru), 1), " %"), pos = 3)
mtext("Fuente: EPEN 2023 e INEI, Producción y empleo informal 2022-2023.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# ==========================================================================
# 5. DESIGUALDAD: percentiles, Lorenz y Gini (Tablas 6 y 7)
# ==========================================================================
w <- epen$FAC300_ANUAL
gini_total <- wgini(epen$ing, w)
gini_h     <- wgini(epen$ing[epen$mujer == 0], w[epen$mujer == 0])
gini_m     <- wgini(epen$ing[epen$mujer == 1], w[epen$mujer == 1])

# Participación del 50% más pobre, 20% y 10% más rico en el ingreso total
o   <- order(epen$ing); ing_o <- epen$ing[o]; w_o <- w[o]
X   <- cumsum(w_o) / sum(w_o); Y <- cumsum(ing_o * w_o) / sum(ing_o * w_o)
p50 <- Y[which(X >= 0.5)[1]]                 # lo que recibe el 50% más pobre
p80 <- Y[which(X >= 0.8)[1]]
p90 <- Y[which(X >= 0.9)[1]]

tabla_gini <- data.frame(
  Medida = c("Gini, ocupados con ingreso positivo", "Gini, hombres", "Gini, mujeres",
             "Participación del 50 % más pobre", "Participación del 20 % más rico",
             "Participación del 10 % más rico"),
  Valor  = c(round(c(gini_total, gini_h, gini_m), 3),
             paste0(round(c(p50, 1 - p80, 1 - p90) * 100, 1), " %"))
)
print(tabla_gini)
write.csv(tabla_gini, "datos_clean/desigualdad_gini.csv", row.names = FALSE)

percentiles <- wquantile(epen$ing, w, c(0.10, 0.25, 0.50, 0.75, 0.90, 0.99))
tabla_perc  <- data.frame(
  Percentil = c("P10", "P25", "P50 (mediana)", "P75", "P90", "P99"),
  Ingreso_nominal = round(percentiles),
  Ingreso_real    = round(percentiles / mean(ipc_2023) * 100)
)
print(tabla_perc)
write.csv(tabla_perc, "datos_clean/percentiles_ingreso.csv", row.names = FALSE)
cat(sprintf("Razón P90/P10: %.1f\n", percentiles[5] / percentiles[1]))

# --- Figura 6: curva de Lorenz ----------------------------------------------
L <- wlorenz(epen$ing, w)
png("reportes/fig06_lorenz.png", width = 760, height = 700, res = 110)
par(mar = c(5, 4.5, 3, 1))
plot(L$X, L$Y, type = "l", lwd = 2.2, col = AZUL, asp = 1,
     xlab = "Proporción acumulada de ocupados",
     ylab = "Proporción acumulada del ingreso",
     main = sprintf("Curva de Lorenz del ingreso laboral, Cusco 2023 (Gini = %.3f)", gini_total))
abline(0, 1, col = GRIS, lty = 2)
polygon(c(L$X, rev(L$X)), c(L$Y, rev(L$X)),
        col = adjustcolor(AZUL, alpha.f = 0.15), border = NA)
mtext("Fuente: EPEN 2023 (INEI). Cálculo ponderado, fórmula trapezoidal.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# ==========================================================================
# 6. GALERÍA: cajas y dispersión (Figuras 7 y 8)
# ==========================================================================
# Muestra ponderada por remuestreo con probabilidad proporcional al factor
# (equivalente práctico a graficar cuartiles ponderados)
set.seed(2026)
idx <- sample(seq_len(nrow(epen)), 12000, replace = TRUE, prob = epen$FAC300_ANUAL)
muestra <- epen[idx, ]

# --- Figura 7: cajas por sexo y nivel educativo ------------------------------
niveles4 <- c("Primaria", "Secundaria", "Superior no universitaria",
              "Superior universitaria")
m4 <- muestra[muestra$nivel %in% niveles4, ]
m4$nivel4 <- factor(m4$nivel, levels = niveles4)
m4$sexo   <- ifelse(m4$mujer == 1, "Mujeres", "Hombres")
# Orden explícito de los 8 grupos: nivel (Hombres, Mujeres), nivel (Hombres, ...)
m4$grupo <- factor(paste(m4$nivel4, m4$sexo, sep = " - "),
                   levels = as.vector(t(outer(niveles4, c("Hombres", "Mujeres"),
                                              paste, sep = " - "))))

png("reportes/fig07_cajas_sexo_nivel.png", width = 980, height = 560, res = 110)
par(mar = c(8, 4.5, 3, 1))
cols8 <- rep(c(AZUL, NARANJA), 4)
boxplot(ing ~ grupo, m4, col = cols8, outline = FALSE, las = 2,
        ylab = "Ingreso mensual (S/)", xaxt = "n",
        main = "Distribución del ingreso laboral por sexo y nivel educativo")
axis(1, at = seq(1.5, 7.5, 2), labels = c("Primaria", "Secundaria",
                                          "Sup. no univ.", "Sup. univ."), tick = FALSE)
legend("topleft", c("Hombres", "Mujeres"), fill = c(AZUL, NARANJA), bty = "n")
mtext("Fuente: EPEN 2023 (INEI). Cuartiles ponderados.", 1, 7, adj = 0, cex = 0.8, col = GRIS)
dev.off()

# --- Figura 8: dispersión ingreso vs educación --------------------------------
png("reportes/fig08_dispersion_educ.png", width = 900, height = 560, res = 110)
par(mar = c(5, 4.5, 3, 1))
es_mujer <- m4$mujer == 1
plot(jitter(m4$educ[!es_mujer]), m4$lning[!es_mujer], pch = 16, cex = 0.5,
     col = adjustcolor(AZUL, alpha.f = 0.25),
     xlab = "Años de educación", ylab = "Logaritmo del ingreso",
     main = "Ingreso laboral según años de educación, por sexo")
points(jitter(m4$educ[es_mujer]), m4$lning[es_mujer], pch = 16, cex = 0.5,
       col = adjustcolor(NARANJA, alpha.f = 0.25))
abline(lm(lning ~ educ, epen[epen$mujer == 0, ], weights = FAC300_ANUAL),
       col = AZUL, lwd = 2.5)
abline(lm(lning ~ educ, epen[epen$mujer == 1, ], weights = FAC300_ANUAL),
       col = NARANJA, lwd = 2.5)
legend("bottomright", c("Hombres", "Mujeres"), col = c(AZUL, NARANJA),
       pch = 16, bty = "n")
mtext("Fuente: EPEN 2023 (INEI). Rectas de regresión ponderadas.", 1, 4, adj = 0, cex = 0.8, col = GRIS)
dev.off()

cat("\n✔ Script 02 terminado: 8 figuras en reportes/ y 6 tablas en datos_clean/.\n")
