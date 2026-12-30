# 1. Instalar paquetes que aún no estén en el equipo
paquetes <- c("tidyverse", "haven", "scales", "rmarkdown", "knitr", "survey")
faltantes <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltantes) > 0) install.packages(faltantes)

# 2. Verificar qué archivos hay en datos_raw
list.files("datos_raw")

# 3. Filtrar la EPEN 2023 solo para Cusco (CCDD = 08) sin sobrescribir el archivo crudo
ruta_epen <- "datos_raw/08_Cusco_EPEN_Anual_2023.csv"
if (file.exists(ruta_epen)) {
  datos_epen <- readr::read_csv(
    ruta_epen,
    col_types = readr::cols(.default = "c"),
    show_col_types = FALSE
  )
  epen_cusco <- subset(datos_epen, as.numeric(CCDD) == 8)
  message("Registros encontrados para Cusco: ", nrow(epen_cusco))
  if (nrow(epen_cusco) > 0) {
    readr::write_csv(epen_cusco, "datos_clean/08_Cusco_EPEN_Anual_2023_cusco.csv", na = "")
  }
} else {
  message("No se encontró ", ruta_epen, ". Verifica la carpeta datos_raw/.")
}
