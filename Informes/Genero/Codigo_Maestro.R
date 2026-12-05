# ---- PREPARACIÓN DE BASES ----

homicidios_genero <- homicidios_ajustada %>%
  dplyr::filter(sexo %in% c("Mujer", "Femenino", "Mujer trans"))

feminicidios <- homicidios_genero %>%
  dplyr::filter(grupo_feminicidio == "Si")

violencia_intrafamiliar_genero <- vif_ajustado %>%
  dplyr::filter(sexo == "Mujer")

lesiones_genero <- lesiones %>%
  dplyr::filter(sexo == "Mujer")

delitos_sexuales_genero <- delitos_sexuales %>%
  dplyr::filter(sexo == "Mujer")

ESCNNA_genero <- delitos_sexuales_genero %>%
  dplyr::filter(articulo %in% c(
    "219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con personas menores de 18 años",
    "218. Pornografía con personas menores de 18 años",
    "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad",
    "213a. Proxenetismo con menor de edad",
    "213. Inducción a la prostitución",
    "214. Constreñimiento a la prostitución",
    "217. Estimulo a la prostitución de menores"
  ))

ESCNNA_total <- delitos_sexuales %>%
  dplyr::filter(articulo %in% c(
    "219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con personas menores de 18 años",
    "218. Pornografía con personas menores de 18 años",
    "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad",
    "213a. Proxenetismo con menor de edad",
    "213. Inducción a la prostitución",
    "214. Constreñimiento a la prostitución",
    "217. Estimulo a la prostitución de menores"
  ))

grupos_genero <- list(
  homicidios               = homicidios_genero,
  feminicidios             = feminicidios,
  violencia_intrafamiliar  = violencia_intrafamiliar_genero,
  lesiones_personales      = lesiones_genero,
  delitos_sexuales         = delitos_sexuales_genero,
  ESCNNA                   = ESCNNA_genero
)

# ---- CÁLCULOS ----

source("Informes/Genero/Scripts/Tablas.R")

# ---- MAPAS ----

for (nombre_delito in names(grupos_genero)) {
  tabla_var <- calcular_variacion_interanual(
    grupos_genero[[nombre_delito]],
    fecha_anio_actual
  )
  mapa <- construir_mapa_variacion(
    tabla_var, barrio, comuna, manzana
  )
  exportar_mapa(
    mapa,
    "Informes/Genero/Variacion",
    paste0("Mapa_variacion_", nombre_delito)
  )
}

#-----------MAPAS DE CALOR-----------------#
grupos_calor <- grupos_genero[c("homicidios", "feminicidios", "violencia_intrafamiliar")]

inicio_anio_actual <- as.Date(paste0(lubridate::year(as.Date(fecha_anio_actual)), "-01-01"))

for (nombre_delito in names(grupos_calor)) {
  
  datos <- grupos_calor[[nombre_delito]] %>%
    dplyr::filter(
      fecha_hecho >= inicio_anio_actual,
      fecha_hecho <= as.Date(fecha_anio_actual)
    )
  
  nombre_archivo_seguro <- gsub("ñ", "n", nombre_delito)
  
  crear_mapa_calor(
    datos,
    paste0("Informes/Genero/Calor/", nombre_archivo_seguro, ".jpg")
  )
}

# ---- PDF ----

ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("Informe estadístico violencia de género semana {semana_corte} 2026.pdf")
ruta_salida <- file.path("Resultados/Dateos/Genero", nombre_pdf)
rmarkdown::render(
  "Informes/Genero/Scripts/PDF_Genero.Rmd",
  output_file = nombre_pdf,
  output_dir  = "Resultados/Dateos/Genero"
)
file.copy(
  from     = ruta_salida,
  to       = file.path("Resultados/Internos", nombre_pdf),
  overwrite = TRUE
)
