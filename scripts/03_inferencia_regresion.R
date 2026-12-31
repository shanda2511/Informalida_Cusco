# ==========================================================================
# SCRIPT 03 — PRUEBAS DE HIPÓTESIS Y REGRESIÓN LINEAL (Entrega 2)
# --------------------------------------------------------------------------
# Requiere haber corrido scripts/01_limpieza_datos.R
# Incluye:
#   1. Prueba de diferencia de medias ponderada (hombres vs mujeres;
#      formales vs informales)
#   2. Prueba de proporciones: informalidad de Cusco vs promedio nacional
#   3. Regresión del logaritmo del ingreso: lning ~ mujer + informal + educ + horas
#      con interpretación de coeficientes, semielasticidades y R^2
#
# Nota metodológica: lm(..., weights = w) replica los coeficientes del diseño
# ponderado. Si la EPEN trae variables de estrato y conglomerado, lo ideal es
# el paquete survey (código comentado al final).
# ==========================================================================

epen <- read.csv("datos_clean/epen_cusco_limpia.csv", fileEncoding = "UTF-8")
w    <- epen$FAC300_ANUAL

# --------------------------------------------------------------------------
# Funciones auxiliares ponderadas
# --------------------------------------------------------------------------
wmean <- function(x, w) sum(x * w) / sum(w)
wvar  <- function(x, w) { m <- wmean(x, w); sum(w * (x - m)^2) / sum(w) }
neff  <- function(w) sum(w)^2 / sum(w^2)          # tamaño de muestra efectivo

# Prueba t de Welch ponderada: H0: media_A = media_B
ttest_pond <- function(x, w, grupo) {
  A <- grupo == levels(factor(grupo))[1]; B <- !A
  mA <- wmean(x[A], w[A]); mB <- wmean(x[B], w[B])
  sA <- wvar(x[A], w[A]);  sB <- wvar(x[B], w[B])
  nA <- neff(w[A]);        nB <- neff(w[B])
  t  <- (mA - mB) / sqrt(sA / nA + sB / nB)
  p  <- 2 * pnorm(-abs(t))                        # n grande: aprox. normal
  list(media_A = mA, media_B = mB, dif = mA - mB, t = t, p = p)
}

# ==========================================================================
# 1. DIFERENCIA DE MEDIAS: ingreso de hombres vs mujeres
# ==========================================================================
p_sexo <- ttest_pond(epen$ing, w, epen$mujer)
cat("== Ingreso por sexo ==\n")
cat(sprintf("Hombres: S/ %.0f | Mujeres: S/ %.0f | Diferencia: S/ %.0f\n",
            p_sexo$media_A, p_sexo$media_B, p_sexo$dif))
cat(sprintf("t = %.1f, p-valor = %.3g -> %s\n\n", p_sexo$t, p_sexo$p,
            ifelse(p_sexo$p < 0.05, "significativa al 5%", "no significativa")))

# Y formales vs informales
p_form <- ttest_pond(epen$ing, w, epen$informal)
cat("== Ingreso por formalidad ==\n")
cat(sprintf("Formales: S/ %.0f | Informales: S/ %.0f | Diferencia: S/ %.0f\n",
            p_form$media_A, p_form$media_B, p_form$dif))
cat(sprintf("t = %.1f, p-valor = %.3g\n\n", p_form$t, p_form$p))

# ==========================================================================
# 2. PROPORCIÓN: informalidad de Cusco vs promedio nacional (71.1 %, INEI)
# ==========================================================================
# La tasa nacional (71,1 %) es sobre TODOS los ocupados: Cusco se calcula igual
base    <- read.csv("datos_raw/epen2023_cusco.csv", fileEncoding = "UTF-8")
base    <- base[which(base$OCUP300 == 1 & !is.na(base$FAC300_ANUAL) & !is.na(base$Informal_P)), ]
p_cusco <- wmean(as.integer(base$Informal_P == 1), base$FAC300_ANUAL)
p_peru  <- 0.711
n_ef    <- neff(base$FAC300_ANUAL)
z       <- (p_cusco - p_peru) / sqrt(p_peru * (1 - p_peru) / n_ef)
p_prop  <- 2 * pnorm(-abs(z))
cat("== Informalidad: Cusco vs Perú ==\n")
cat(sprintf("Cusco: %.1f %% | Perú: %.1f %% | z = %.1f, p = %.3g -> %s\n\n",
            p_cusco * 100, p_peru * 100, z, p_prop,
            ifelse(p_prop < 0.05, "la diferencia es significativa",
                   "no hay evidencia de diferencia")))

tabla_pruebas <- data.frame(
  Prueba = c("Dif. medias ingreso: hombres - mujeres",
             "Dif. medias ingreso: formales - informales",
             "Proporción informal: Cusco vs Perú (71.1 %)"),
  Estadistico = round(c(p_sexo$t, p_form$t, z), 2),
  p_valor     = signif(c(p_sexo$p, p_form$p, p_prop), 3),
  Decision_5pct = c(ifelse(p_sexo$p < 0.05, "Rechaza H0", "No rechaza H0"),
                    ifelse(p_form$p < 0.05, "Rechaza H0", "No rechaza H0"),
                    ifelse(p_prop  < 0.05, "Rechaza H0", "No rechaza H0"))
)
print(tabla_pruebas)
write.csv(tabla_pruebas, "datos_clean/pruebas_hipotesis.csv", row.names = FALSE)

# ==========================================================================
# 3. REGRESIÓN LINEAL: determinantes del ingreso
#    Modelo: log(ingreso) = b0 + b1*mujer + b2*informal + b3*educ + b4*horas + e
#    Interpretación: como la variable dependiente está en logaritmos,
#    100*(exp(b)-1) es el cambio porcentual del ingreso (semielasticidad).
# ==========================================================================
modelo <- lm(lning ~ mujer + informal + educ + horas, data = epen, weights = w)
resumen <- summary(modelo)
print(resumen)

tabla_reg <- data.frame(
  Coeficiente = coef(modelo),
  Efecto_pct  = (exp(coef(modelo)) - 1) * 100,   # semielasticidad
  p_valor     = resumen$coefficients[, 4]
)
tabla_reg["(Intercept)", "Efecto_pct"] <- NA   # el intercepto no se interpreta como %
tabla_reg <- round(tabla_reg, 4)
cat("\n== Interpretación (efecto porcentual sobre el ingreso) ==\n")
print(tabla_reg)
cat(sprintf("R^2 = %.3f | R^2 ajustado = %.3f\n",
            resumen$r.squared, resumen$adj.r.squared))
cat(sprintf("-> Ser informal se asocia con ingresos %.1f %% menores.\n",
            tabla_reg["informal", "Efecto_pct"]))
cat(sprintf("-> Cada año adicional de educación se asocia con %.1f %% más de ingreso.\n",
            tabla_reg["educ", "Efecto_pct"]))
cat(sprintf("-> Ser mujer se asocia con ingresos %.1f %% menores, a igualdad de\n",
            tabla_reg["mujer", "Efecto_pct"]))
cat("   educación, formalidad y horas (brecha salarial residual).\n")

write.csv(cbind(Variable = rownames(tabla_reg), tabla_reg),
          "datos_clean/regresion_ingreso.csv", row.names = FALSE)

# --------------------------------------------------------------------------
# OPCIONAL (mejor práctica): errores estándar con diseño muestral completo.
# Instalar una vez: install.packages("survey"); luego:
#   library(survey)
#   diseno <- svydesign(ids = ~conglome, strata = ~estrato,
#                       weights = ~FAC300_ANUAL, data = epen)
#   svyglm(lning ~ mujer + informal + educ + horas, design = diseno)
# --------------------------------------------------------------------------

cat("\n✔ Script 03 terminado: pruebas_hipotesis.csv y regresion_ingreso.csv en datos_clean/.\n")
