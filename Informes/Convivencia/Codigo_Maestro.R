# ---- PREPARACIÓN DE BASES ----

grupos_convivencia <- clasificar_problematicas(
  llamadas   = llamadas,
  ruido      = ruido,
  homicidios = homicidios_ajustada,
  medidas    = medidas,
  lesiones   = lesiones
)

grupos_convivencia <- grupos_convivencia[c(
  "ruido_total",
  "medidas_ruido",
  "riña",
  "lesiones_rinas",
  "medidas_rinas",
  "consumo",
  "medidas_consumo",
  "homicidio_convivencia"
)]

# ---- CÁLCULOS ----

source("Informes/Convivencia/Scripts/Tablas.R")

# ---- MAPAS ----

for (nombre_delito in names(grupos_convivencia)) {

  tabla_var <- calcular_variacion_interanual(
    grupos_convivencia[[nombre_delito]],
    fecha_anio_actual
  )

  mapa <- construir_mapa_variacion(
    tabla_var, barrio, comuna, manzana
  )

  exportar_mapa(
    mapa,
    "Informes/Convivencia/Variacion",
    paste0("Mapa_variacion_", nombre_delito)
  )
}

#-----------MAPAS DE CALOR-----------------#

inicio_anio_actual <- as.Date(paste0(lubridate::year(as.Date(fecha_anio_actual)), "-01-01"))

for (nombre_delito in names(grupos_convivencia)) {
  
  datos <- grupos_convivencia[[nombre_delito]] %>%
    dplyr::filter(
      fecha_hecho >= inicio_anio_actual,
      fecha_hecho <= as.Date(fecha_anio_actual)
    )
  
  nombre_archivo_seguro <- gsub("ñ", "n", nombre_delito)
  
  crear_mapa_calor(
    datos,
    paste0("Informes/Convivencia/Calor/", nombre_archivo_seguro, ".jpg")
  )
}

# ---- PDF ----

ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("Informe estadístico convivencia semana {semana_corte} 2026.pdf")
ruta_salida <- file.path("Resultados/Dateos/Convivencia", nombre_pdf)

rmarkdown::render(
  "Informes/Convivencia/Scripts/PDF_Convivencia.Rmd",
  output_file = nombre_pdf,
  output_dir  = "Resultados/Dateos/Convivencia"
)

file.copy(
  from     = ruta_salida,
  to       = file.path("Resultados/Internos", nombre_pdf),
  overwrite = TRUE
)
