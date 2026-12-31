# Informalidad, ingresos e inflación en Cusco: series de tiempo y pronósticos

**Universidad Nacional de San Antonio Abad del Cusco — Facultad de Economía**
**Curso:** Análisis de Datos Económicos · **Semestre:** 2026-II

**Integrantes:**
- Ccalloquispe Alvarez, Yaedi Luz
- Cuyo Lima, Lizbeth Maribel
- Muñoz Mayhua, Shanda Melisa
- Surco Quispe, Rosmery

---

## Preguntas de investigación

1. ¿Cómo se relacionan la informalidad, el sexo y la educación con el ingreso laboral en Cusco?
2. ¿Qué componentes (tendencia, estacionalidad y ciclo) explican la evolución del IPC de Cusco?
3. ¿Qué método pronostica mejor el IPC y cómo se compara con las proyecciones oficiales del BCRP y del MEF?

## Estructura del repositorio

```
informalidad-cusco/
├── datos_raw/        # Datos originales sin modificar (INEI, EPEN)
├── datos_clean/      # Datos procesados y tablas de resultados (15 CSV)
├── scripts/          # Código R en orden de ejecución (01 → 04)
└── reportes/         # Informe dinámico (.Rmd) y figuras (11 PNG)
```

## Instrucciones de reproducción

1. Clonar el repositorio y abrirlo como proyecto en RStudio:
   ```bash
   git clone https://github.com/shanda2511/Informalida_Cusco.git
   ```
2. Ejecutar los scripts en orden, **desde la raíz del proyecto**:

   | Script | Qué hace |
   |---|---|
   | `scripts/00b_preparar_datos_reales.R` | Adapta los archivos **reales del INEI** (.sav/.csv del IPC y la EPEN) al formato que esperan los scripts, con verificaciones automáticas. |
   | `scripts/01_limpieza_datos.R` | Limpieza: duplicados, valores perdidos, atípicos; construye variables y exporta el diccionario. |
   | `scripts/02_indicadores_figuras.R` | Tablero de inflación, deflactación, estructura sectorial, Gini/Lorenz y 8 figuras. |
   | `scripts/03_inferencia_regresion.R` | Pruebas de hipótesis y regresión del logaritmo del ingreso. |
   | `scripts/04_series_pronosticos.R` | Descomposición STL + filtro HP, 5 modelos de pronóstico, backtesting (RMSE/MAPE), comparación BCRP–MEF y pronóstico 2025. |

   ```r
   source("scripts/01_limpieza_datos.R")
   source("scripts/02_indicadores_figuras.R")
   source("scripts/03_inferencia_regresion.R")
   source("scripts/04_series_pronosticos.R")
   ```
3. Compilar el informe dinámico: abrir `reportes/informe_final.Rmd` y presionar **Knit**
   (requiere una sola vez: `install.packages("rmarkdown")`).

## Paquetes de R necesarios

- Los **scripts 01 a 04 usan solo R base** (`stats`): no requieren instalar nada.
- Para compilar el informe: `install.packages("rmarkdown")` (incluye `knitr`).
- Opcional, si la EPEN se descarga en formato SPSS (.sav): `install.packages("haven")`.

## Fuentes de datos

- **IPC de Cusco (2018–2024):** INEI — <https://www.inei.gob.pe> (base dic-2021 = 100; la serie 2018–2021 se empalmó desde base 2009)
- **Microdatos EPEN 2023 (Cusco):** INEI — <https://proyectos.inei.gob.pe/microdatos/> (se pondera con `FAC300_ANUAL`)
- **Proyecciones de inflación:** BCRP, *Reporte de Inflación* dic-2023 y dic-2024 — <https://www.bcrp.gob.pe>
- **MMM 2024–2027 y 2025–2028:** MEF — <https://www.mef.gob.pe>

> Los archivos de `datos_raw/` y `datos_clean/` incluidos en este repositorio
> son los datos **reales del INEI** ya procesados (EPEN 2023 Cusco e IPC 2018–2024).
> El archivo de microdatos original `08_Cusco_EPEN_Anual_2023.csv` (~108 MB) no se
> incluye por el límite de tamaño de GitHub (100 MB); se descarga del portal de
> microdatos del INEI y se coloca en `datos_raw/` para reproducir todo el pipeline
> desde el script `00b`.

## Principales resultados

- La inflación anual de Cusco se desaceleró de 9,89 % (2022) a **1,64 % (2024)**.
- El **80,2 %** de los ocupados de Cusco tiene empleo informal, 9,1 puntos más que el promedio del Perú (71,1 %); el Gini del ingreso laboral es ≈ 0,47 (el 20 % más rico concentra 50,1 % del ingreso).
- Ser informal se asocia con ingresos ≈ **54 % menores**; cada año de educación, con ≈ **7,0 % más** de ingreso; y ser mujer, con ≈ 17,8 % menos (todos significativos).
- Con una serie corta (36 meses), el método **Naïve** obtuvo el menor error de pronóstico para 2024 (RMSE ≈ 1,14; MAPE ≈ 0,84 %).
- La proyección del **BCRP (2,3 %)** fue más precisa que la del MEF (3,0 %) para 2024 (error de 0,65 p.p. vs. 1,34 p.p.).
