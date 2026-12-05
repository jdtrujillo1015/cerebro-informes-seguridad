#Combinaciones

tipos_ruido <- c(
  "Perturbacion tranq. publica",
  "Perturbación por ruido en vivienda o unidad residencial",
  "Perturbación por ruido en establecimiento",
  "Perturbación por ruido en espacio público")

cierres_negativos <- c(
  "Caso negativo",
  "Negativo - falsa alarma",
  "Negativo - no se logra contacto con el reportante",
  "Negativo - no se encuentra la dirección registrada")

# Filtros desde ruido
ruido_todo        <- ruido    %>% filter(tipo_caso %in% tipos_ruido)
ruido_negativos   <- ruido    %>% filter(tipo_caso %in% tipos_ruido, cierre %in% cierres_negativos)
ruido_sin_recurso <- ruido    %>% filter(tipo_caso %in% tipos_ruido, cierre == "Sin recurso disponible")

# Filtros desde llamadas
ruido_general  <- llamadas %>% filter(tipo_caso %in% tipos_ruido)
ruido_vivienda <- llamadas %>% filter(tipo_caso == "Perturbación por ruido en vivienda o unidad residencial")
ruido_comercio <- llamadas %>% filter(tipo_caso == "Perturbación por ruido en establecimiento")
ruido_ep       <- llamadas %>% filter(tipo_caso == "Perturbación por ruido en espacio público")

# Vectores de nombres
combinaciones_ruido <- c("ruido_todo", "ruido_negativos", "ruido_sin_recurso",
                         "ruido_general", "ruido_vivienda", "ruido_comercio", "ruido_ep")
ruido_completo      <- c("ruido_todo", "ruido_negativos", "ruido_sin_recurso", "ruido_general")

#-----------MAPAS-----------------#

lista_ruidos <- mget(combinaciones_ruido)

for (nombre_delito in names(lista_ruidos)) {
  
  tabla_var <- calcular_variacion_interanual(lista_ruidos[[nombre_delito]], fecha_anio_actual)
  
  mapa <- construir_mapa_variacion(tabla_var, barrio, comuna, manzana)
  
  exportar_mapa(
    mapa,
    "Informes/Ruido/Variacion",
    paste0("Mapa_variacion_", nombre_delito)
  )
  
  ruta_jpg <- paste0("Informes/Ruido/Concentracion/Concentracion_", nombre_delito, ".jpg")
  ruta_pdf <- paste0("Informes/Ruido/Concentracion/Concentracion_", nombre_delito, ".pdf")
  
  crear_mapa_calor(lista_ruidos[[nombre_delito]], ruta_jpg)
  
  m_png <- magick::image_read(ruta_jpg)
  magick::image_write(m_png, path = ruta_pdf, format = "pdf")
}

source("Informes/Ruido/Scripts/Tablas_ruido.R")

#-----------PDF-----------------#

ruta_base <- normalizePath(getwd(), winslash = "/")
#Genera el pdf
nombre_pdf <- glue::glue("Informe llamadas por ruido semana {semana_corte} 2026.pdf")

ruta_salida <- file.path("Resultados/Dateos/Ruido", nombre_pdf)

rmarkdown::render("Informes/Ruido/Scripts/PDF_Ruido.Rmd",
                  output_file = nombre_pdf,
                  output_dir = "Resultados/Dateos/Ruido")

file.copy(from = ruta_salida,
          to = file.path("Resultados/Internos", nombre_pdf),
          overwrite = TRUE)

