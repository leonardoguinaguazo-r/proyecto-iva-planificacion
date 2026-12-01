# ============================================================
# CONSTRUCCION DEL PANEL IPC PRODUCTO-CIUDAD-MES (2023-2025)
# Fuente: INEC, IPC base 2014
# Unidad de observacion: producto x ciudad x mes
# ============================================================

# Instalar paquetes si hace falta:
# install.packages(c("readxl", "dplyr", "tidyr", "purrr", "stringr", "lubridate", "haven", "readr"))

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(lubridate)
library(haven)
library(readr)

# 1. Seleccionar los archivos originales descargados del INEC
archivo_indices <- "6. Serie de índices IPC base 2014.xlsx"
archivo_variaciones <- "7. Serie de variaciones mensuales IPC base 2014.xlsx"

library(readxl)
panel_ipc_productos_ciudades_2023_2025_1_ <- read_excel("C:/Users/USUARIO/Downloads/panel_ipc_productos_ciudades_2023_2025 (1).xlsx")
View(panel_ipc_productos_ciudades_2023_2025_1_)

# 2. Hojas correspondientes a las nueve ciudades del IPC
hojas_ciudades <- c(
  "4. Guayaquil", "5. Esmeraldas", "6. Machala",
  "7. Manta", "8. Sto. Domingo", "9. Quito",
  "10. Loja", "11. Cuenca", "12. Ambato"
)

# 3. Meses comprendidos entre enero de 2023 y diciembre de 2025
meses <- c("ene", "feb", "mar", "abr", "may", "jun",
           "jul", "ago", "sep", "oct", "nov", "dic")
periodos <- unlist(lapply(c("23", "24", "25"), function(anio) {
  paste0(meses, "-", anio)
}))

# 4. Función para leer y transformar una hoja de ciudad
procesar_ciudad <- function(hoja) {

  # Los encabezados están en la fila 5 del Excel
  indices <- read_excel(archivo_indices, sheet = hoja, skip = 4)
  variaciones <- read_excel(archivo_variaciones, sheet = hoja, skip = 4)

  # Conservar exclusivamente el nivel Producto
  indices_producto <- indices %>%
    filter(Nivel == "Producto") %>%
    mutate(
      codigo_ccif = str_pad(as.character(as.integer(`Cód. CCIF`)),
                            width = 8, side = "left", pad = "0")
    ) %>%
    select(codigo_ccif, producto = `Descripción CCIF`,
           ponderacion = Ponderación, all_of(periodos)) %>%
    pivot_longer(
      cols = all_of(periodos),
      names_to = "periodo",
      values_to = "indice_precio"
    )

  variaciones_producto <- variaciones %>%
    filter(Nivel == "Producto") %>%
    mutate(
      codigo_ccif = str_pad(as.character(as.integer(`Cód. CCIF`)),
                            width = 8, side = "left", pad = "0")
    ) %>%
    select(codigo_ccif, all_of(periodos)) %>%
    pivot_longer(
      cols = all_of(periodos),
      names_to = "periodo",
      values_to = "variacion_mensual_pct"
    )

  # Unir índice y variación mensual del mismo producto y periodo
  base <- indices_producto %>%
    left_join(variaciones_producto,
              by = c("codigo_ccif", "periodo")) %>%
    mutate(
      ciudad = str_remove(hoja, "^[0-9]+\\. "),
      anio = 2000 + as.integer(str_sub(periodo, -2, -1)),
      mes = match(str_sub(periodo, 1, 3), meses),
      fecha = as.Date(sprintf("%04d-%02d-01", anio, mes))
    ) %>%
    select(codigo_ccif, producto, ciudad, fecha, anio, mes,
           periodo, ponderacion, indice_precio, variacion_mensual_pct)

  return(base)
}

# 5. Construir el panel de las nueve ciudades
panel_ipc <- map_dfr(hojas_ciudades, procesar_ciudad) %>%
  arrange(ciudad, codigo_ccif, fecha)

# 6. Verificaciones básicas
cat("Número de observaciones:", nrow(panel_ipc), "\\n")
cat("Número de productos:", n_distinct(panel_ipc$codigo_ccif), "\\n")
cat("Número de ciudades:", n_distinct(panel_ipc$ciudad), "\\n")
cat("Número de meses:", n_distinct(panel_ipc$fecha), "\\n")

# Debe existir una sola observación por producto-ciudad-fecha
duplicados <- panel_ipc %>%
  count(codigo_ccif, ciudad, fecha) %>%
  filter(n > 1)

if (nrow(duplicados) > 0) {
  stop("Hay duplicados en producto-ciudad-fecha. Revisar antes de estimar.")
}

# 7. Guardar archivos para R, Excel y Stata
write_csv(panel_ipc, "panel_ipc_productos_ciudades_2023_2025.csv")

write_dta(panel_ipc, "panel_ipc_productos_ciudades_2023_2025.dta")

# 8. Guardar un resumen de cobertura
resumen <- panel_ipc %>%
  group_by(ciudad) %>%
  summarise(
    observaciones = n(),
    productos = n_distinct(codigo_ccif),
    meses = n_distinct(fecha),
    .groups = "drop"
  )

write_csv(resumen, "resumen_panel_ipc.csv")
print(resumen)
