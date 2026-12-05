# ============================================================
# INVESTIGACIÓN: EFECTO DEL INCREMENTO DEL IVA SOBRE LOS PRECIOS
# ECUADOR, 2023-2025
# METODOLOGÍA: DIFERENCIAS EN DIFERENCIAS (DiD)
# ============================================================


# ============================================================
# 1. CARGAR PAQUETES
# ============================================================

library(dplyr)
library(stringr)
library(stringi)
library(readxl)
library(fixest)


# ============================================================
# 2. LIMPIAR BASES ORIGINALES DEL INEC
# ============================================================

# BASE DE ÍNDICES

indices_limpios <- X6_Serie_de_índices_IPC_base_2014

encabezados_indices <- str_trim(
  as.character(unlist(indices_limpios[2, ], use.names = FALSE))
)

encabezados_indices[
  is.na(encabezados_indices) | encabezados_indices == ""
] <- paste0(
  "columna_",
  which(is.na(encabezados_indices) | encabezados_indices == "")
)

names(indices_limpios) <- make.unique(encabezados_indices)

indices_limpios <- indices_limpios[-c(1, 2), ]


# BASE DE VARIACIONES

variaciones_limpias <- X7_Serie_de_variaciones_mensuales_IPC_base_2014

encabezados_variaciones <- str_trim(
  as.character(unlist(variaciones_limpias[2, ], use.names = FALSE))
)

encabezados_variaciones[
  is.na(encabezados_variaciones) | encabezados_variaciones == ""
] <- paste0(
  "columna_",
  which(is.na(encabezados_variaciones) | encabezados_variaciones == "")
)

names(variaciones_limpias) <- make.unique(encabezados_variaciones)

variaciones_limpias <- variaciones_limpias[-c(1, 2), ]


# ============================================================
# 3. CONSTRUIR CATÁLOGO DE PRODUCTOS
# ============================================================

catalogo_indices <- indices_limpios %>%
  filter(Nivel == "Producto") %>%
  transmute(
    codigo_ccif = str_trim(`Cód. CCIF`),
    producto_inec = str_trim(`Descripción CCIF`),
    ponderacion_inec = `Ponderación`
  ) %>%
  distinct(codigo_ccif, .keep_all = TRUE)


# ============================================================
# 4. IMPORTAR CLASIFICACIÓN DEL INEC
# ============================================================

archivo_clasificacion <- file.choose()

clasificacion_original <- read_excel(
  archivo_clasificacion,
  skip = 3,
  col_types = c(
    "text", "text", "numeric",
    "text", "text", "text", "text"
  )
)

clasificacion_inec <- clasificacion_original %>%
  filter(str_detect(CODIGO, "^\\d{8}$")) %>%
  transmute(
    codigo_ccif = str_trim(CODIGO),
    producto_clasificacion = str_trim(NOMBRE),
    ponderacion_clasificacion = PONDERACIÓN,
    alimento = `ALIMENTO / NO ALIMENTO`,
    tipo = `BIEN / SERVICIO`,
    transable = `TRANSABLE / NO TRANSABLE`,
    iva_inec = `CON IVA / SIN VA`
  ) %>%
  distinct(codigo_ccif, .keep_all = TRUE)


# ============================================================
# 5. CONSTRUIR CATÁLOGO TRIBUTARIO
# ============================================================

catalogo_tributario <- catalogo_indices %>%
  left_join(
    clasificacion_inec %>%
      select(
        codigo_ccif,
        alimento,
        tipo,
        transable,
        iva_inec
      ),
    by = "codigo_ccif"
  ) %>%
  mutate(
    codigo_ccif = as.character(codigo_ccif)
  )


# ============================================================
# 6. REVISIÓN DE PRODUCTOS ESPECIALES
# ============================================================

revision_especial <- catalogo_tributario %>%
  mutate(
    producto_normalizado = stri_trans_general(
      str_to_upper(producto_inec),
      "Latin-ASCII"
    ),
    
    revisar_especial = case_when(
      str_detect(
        producto_normalizado,
        "CEMENTO|MATERIALES PARA REPARACION|PINTURA"
      ) ~ "Construcción",
      
      str_detect(
        producto_normalizado,
        "ALOJAMIENTO|HOTEL|PAQUETE DE VACACIONES"
      ) ~ "Turismo y alojamiento",
      
      str_detect(
        producto_normalizado,
        "GASOLINA|DIESEL|GAS DOMESTICO"
      ) ~ "Combustibles",
      
      str_detect(
        producto_normalizado,
        "ALMUERZO|DESAYUNO|COMIDA RAPIDA|COMIDA TRADICIONAL|PLATOS PREPARADOS"
      ) ~ "Servicios de alimentación",
      
      TRUE ~ "Revisión ordinaria"
    ),
    
    decision_preliminar = case_when(
      producto_normalizado == "CEMENTO" ~
        "Excluir: tarifa especial del 5%",
      
      producto_normalizado == "MATERIALES PARA REPARACION DE LA VIVIENDA" ~
        "Pendiente: composición no especificada",
      
      producto_normalizado == "PINTURA" ~
        "Pendiente: verificar tarifa legal",
      
      producto_normalizado %in% c(
        "DIESEL",
        "GASOLINA ALTO OCTANAJE",
        "GASOLINA BAJO OCTANAJE",
        "GASOLINA ECOLOGICA",
        "GAS DOMESTICO"
      ) ~ "Pendiente: verificar tratamiento tributario",
      
      revisar_especial %in% c(
        "Turismo y alojamiento",
        "Servicios de alimentación"
      ) ~ "Pendiente: verificar actividad turística",
      
      TRUE ~ "Revisión ordinaria"
    )
  )


# ============================================================
# 7. REVISIÓN DE PRODUCTOS SIN IVA
# ============================================================

revision_sin_iva <- catalogo_tributario %>%
  filter(iva_inec == "Sin IVA")

revision_control <- revision_sin_iva %>%
  mutate(
    producto_normalizado = stri_trans_general(
      str_to_upper(producto_inec),
      "Latin-ASCII"
    ),
    
    revision_legal = case_when(
      str_detect(
        producto_normalizado,
        "ALQUILER DE CASA|ALQUILER DE DEPARTAMENTO|ALQUILER DE PIEZA"
      ) ~ "Candidato: alquiler de vivienda",
      
      str_detect(
        producto_normalizado,
        "CONSULTA MEDICO|EXAMEN DE LABORATORIO|EXAMENES MEDICOS|GASTOS EN HOSPITALIZACION|SERVICIOS ODONTOLOGICOS"
      ) ~ "Candidato: servicios de salud",
      
      str_detect(
        producto_normalizado,
        "EDUCACION"
      ) ~ "Candidato: servicios de educación",
      
      str_detect(
        producto_normalizado,
        "SERVICIO DE CONSUMO ELECTRICO|SUMINISTRO DE AGUA"
      ) ~ "Candidato: servicios públicos",
      
      str_detect(
        producto_normalizado,
        "SERVICIO DE GUARDERIAS"
      ) ~ "Candidato: guarderías",
      
      str_detect(
        producto_normalizado,
        "TAXI URBANO|TRANSPORTE ESCOLAR|TRANSPORTE INTERURBANO|TRANSPORTE URBANO"
      ) ~ "Candidato: transporte terrestre",
      
      TRUE ~ "Pendiente: verificar individualmente"
    )
  )


# ============================================================
# 8. REVISIÓN DE ALIMENTOS
# ============================================================

revision_alimentos <- revision_control %>%
  filter(
    revision_legal == "Pendiente: verificar individualmente",
    tipo == "Bien",
    alimento == "Alimento"
  ) %>%
  mutate(
    decision_alimento = case_when(
      str_detect(
        producto_normalizado,
        "ACELGA|AGUACATE|AJO|ARVEJA|BANANA|BROCOLI|CEBOLLA|CHOCLO|COL|COLIFLOR|CULANTRO|FRUTAS|FRUTILLA|FREJOL|HABA|LECHUGA|LENTEJA|LIMON|MANDARINA|MANZANA|MARACUYA|MELLOCO|MELON|MORA|NARANJA|NARANJILLA|PAPA|PAPAYA|PEPINILLO|PIMIENTO|PINA|PLATANO|REMOLACHA|SANDIA|TOMATE|UVAS|YUCA|CAMOTE|ZANAHORIA"
      ) ~ "Candidato: producto agrícola",
      
      str_detect(
        producto_normalizado,
        "CARNE|POLLO|PESCADO FRESCO|CAMARON|HUEVOS|VISCERAS"
      ) ~ "Candidato: producto pecuario o pesquero",
      
      str_detect(
        producto_normalizado,
        "LECHE|QUESO|YOGURT"
      ) ~ "Candidato: lácteos",
      
      str_detect(
        producto_normalizado,
        "PAN|AZUCAR|SAL|MANTECA|MARGARINA|AVENA|FIDEOS|HARINA"
      ) ~ "Candidato: producto expresamente mencionado",
      
      TRUE ~ "Pendiente: revisión legal individual"
    )
  )

revision_alimentos_ajustada <- revision_alimentos %>%
  mutate(
    decision_alimento_ajustada = case_when(
      str_detect(
        producto_normalizado,
        "LECHE LIQUIDA VEGETAL|LECHE LIQUIDA LARGA VIDA|LECHE EN POLVO"
      ) ~ "Pendiente: verificar tipo de leche y condiciones legales",
      
      str_detect(
        producto_normalizado,
        "ATUN EN CONSERVA|SARDINAS EN CONSERVA"
      ) ~ "Pendiente: verificar producción nacional",
      
      str_detect(
        producto_normalizado,
        "CHORIZO|JAMON|MORTADELA|SALCHICHA"
      ) ~ "Candidato: embutido, sujeto a verificación",
      
      str_detect(
        producto_normalizado,
        "SUSTITUTO DEL AZUCAR|MANTEQUILLA|CAFE MOLIDO|ACEITE PURO|ACEITE VEGETAL|AGUA EMBOTELLADA|MANI|MOTE|CEREALES ENTEROS"
      ) ~ "Pendiente: revisión legal individual",
      
      str_detect(
        producto_normalizado,
        "CHULETA DE CERDO"
      ) ~ "Candidato: producto pecuario",
      
      TRUE ~ decision_alimento
    )
  )


# ============================================================
# 9. REVISIÓN DE BIENES NO ALIMENTICIOS
# ============================================================

revision_bienes_no_alimentos <- revision_control %>%
  filter(
    revision_legal == "Pendiente: verificar individualmente",
    tipo == "Bien",
    alimento == "No Alimento"
  ) %>%
  mutate(
    decision_bien = case_when(
      str_detect(
        producto_normalizado,
        "MEDICAMENTO|ANTIBIOTICO|ANALGESICO|ANTICONCEPTIVO|ANTIFUNGICO|ANTIHELMINTICO|ANTIHISTAMINICO|ANTIINFLAMATORIO|OFTALMOLOGICO|DERMATOLOGICO|VITAMINAS|MINERALES"
      ) ~ "Candidato: medicamentos",
      
      str_detect(
        producto_normalizado,
        "LIBROS|TEXTOS DE ENSENANZA"
      ) ~ "Candidato: libros y textos",
      
      str_detect(
        producto_normalizado,
        "CUADERNOS|BOLIGRAFOS|UTILES ESCOLARES"
      ) ~ "Pendiente: verificar clasificación de útiles escolares",
      
      TRUE ~ "Pendiente: revisión legal individual"
    )
  )


# ============================================================
# 10. INTEGRAR REVISIONES TRIBUTARIAS
# ============================================================

base_maestra_did <- catalogo_tributario %>%
  left_join(
    revision_alimentos_ajustada %>%
      select(codigo_ccif, decision_alimento_ajustada),
    by = "codigo_ccif"
  ) %>%
  left_join(
    revision_bienes_no_alimentos %>%
      select(codigo_ccif, decision_bien),
    by = "codigo_ccif"
  ) %>%
  left_join(
    revision_control %>%
      select(codigo_ccif, revision_legal),
    by = "codigo_ccif"
  ) %>%
  left_join(
    revision_especial %>%
      select(codigo_ccif, revisar_especial, decision_preliminar),
    by = "codigo_ccif"
  ) %>%
  mutate(
    candidato_control = str_detect(
      coalesce(
        decision_alimento_ajustada,
        decision_bien,
        revision_legal,
        ""
      ),
      "^Candidato:"
    ),
    
    producto_especial = !is.na(revisar_especial) &
      revisar_especial != "Revisión ordinaria",
    
    grupo_did = case_when(
      producto_especial ~ "Excluir: tratamiento especial o incierto",
      iva_inec == "Con IVA" ~ "Tratamiento preliminar",
      candidato_control ~ "Control preliminar",
      TRUE ~ "Pendiente de clasificación legal"
    )
  )


# ============================================================
# 11. CLASIFICACIÓN OPERATIVA FINAL
# ============================================================

base_final_did <- base_maestra_did %>%
  mutate(
    exclusion_especial = case_when(
      producto_inec == "CEMENTO" ~
        "Excluir: tarifa especial del 5%",
      
      producto_inec %in% c(
        "PINTURA",
        "MATERIALES PARA REPARACIÓN DE LA VIVIENDA",
        "GAS DOMÉSTICO",
        "DIÉSEL",
        "GASOLINA ECOLÓGICA",
        "GASOLINA BAJO OCTANAJE",
        "GASOLINA ALTO OCTANAJE",
        "PAQUETE DE VACACIONES",
        "DESAYUNO",
        "ALMUERZO POPULAR",
        "ALMUERZO EJECUTIVO",
        "COMIDA TRADICIONAL PREPARADA",
        "PLATOS PREPARADOS",
        "COMIDA RÁPIDA",
        "ALOJAMIENTO EN HOTELES",
        "ALOJAMIENTO EN HOSTALES"
      ) ~ "Excluir: tratamiento especial o incierto",
      
      TRUE ~ NA_character_
    ),
    
    grupo_final = case_when(
      !is.na(exclusion_especial) ~ exclusion_especial,
      iva_inec == "Con IVA" ~ "Tratamiento: tarifa general",
      grupo_did == "Control preliminar" ~
        "Control candidato: tarifa cero por verificar",
      TRUE ~ "Pendiente de verificación legal"
    ),
    
    tratado = case_when(
      grupo_final == "Tratamiento: tarifa general" ~ 1L,
      grupo_final == "Control candidato: tarifa cero por verificar" ~ 0L,
      TRUE ~ NA_integer_
    ),
    
    excluir = as.integer(is.na(tratado)),
    
    tarifa_antes = case_when(
      tratado == 1L ~ 12,
      tratado == 0L ~ 0,
      TRUE ~ NA_real_
    ),
    
    tarifa_despues = case_when(
      tratado == 1L ~ 15,
      tratado == 0L ~ 0,
      TRUE ~ NA_real_
    )
  )


# ============================================================
# 12. CONSTRUIR PANEL ECONOMÉTRICO
# ============================================================

panel_final_did <- panel_ipc %>%
  mutate(
    codigo_ccif = as.character(codigo_ccif),
    fecha = as.Date(fecha)
  ) %>%
  left_join(
    base_final_did %>%
      select(
        codigo_ccif,
        grupo_final,
        tratado,
        excluir,
        tarifa_antes,
        tarifa_despues
      ),
    by = "codigo_ccif"
  ) %>%
  mutate(
    post = as.integer(fecha >= as.Date("2024-04-01")),
    
    muestra_did = as.integer(
      fecha < as.Date("2024-01-01") |
        fecha >= as.Date("2024-04-01")
    ),
    
    log_indice = log(indice_precio)
  )


# ============================================================
# 13. PREPARAR MUESTRA DE ESTIMACIÓN
# ============================================================

muestra_modelo <- panel_final_did %>%
  filter(
    muestra_did == 1,
    !is.na(tratado),
    excluir == 0
  ) %>%
  mutate(
    producto_ciudad = interaction(
      codigo_ccif, ciudad, drop = TRUE
    ),
    
    ciudad_mes = interaction(
      ciudad, fecha, drop = TRUE
    ),
    
    interaccion_did = tratado * post
  )


# ============================================================
# 14. ESTIMAR MODELO DiD
# ============================================================

modelo_did <- feols(
  log_indice ~ interaccion_did |
    producto_ciudad + ciudad_mes,
  data = muestra_modelo,
  cluster = ~codigo_ccif
)

summary(modelo_did)


# ============================================================
# 15. CALCULAR EFECTO PORCENTUAL
# ============================================================

beta <- coef(modelo_did)["interaccion_did"]

efecto_porcentual <- 100 * (exp(beta) - 1)

cat(
  "\nEFECTO ESTIMADO DEL AUMENTO DEL IVA:",
  round(efecto_porcentual, 4),
  "%\n"
)


# ============================================================
# 16. GUARDAR BASES Y RESULTADOS
# ============================================================

write.csv(
  base_final_did,
  "base_final_did.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  panel_final_did,
  "panel_final_did.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  muestra_modelo,
  "muestra_modelo_did.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

saveRDS(base_final_did, "base_final_did.rds")
saveRDS(panel_final_did, "panel_final_did.rds")
saveRDS(muestra_modelo, "muestra_modelo_did.rds")
saveRDS(modelo_did, "modelo_did.rds")

etable(
  modelo_did,
  file = "resultados_modelo_did.txt"
)

cat("\nPROCESO FINALIZADO.\n")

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
