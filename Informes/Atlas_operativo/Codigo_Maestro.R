listado_zonas <- c("Medellin", "D1", "D2", "D3", "D4", "D5")

for (zona in listado_zonas) {
  
  # Filtrar atlas según zona
  atlas_zona <- if (zona == "Medellin") {
    atlas_operativo
  } else {
    atlas_operativo %>% dplyr::filter(distrito == zona)
  }
  
  #-----------MAPAS-----------------#
  
  if (zona == "Medellin") {
    generar_mapa_atlas(
      fecha_corte     = fecha_final,
      atlas_operativo = atlas_zona,
      barrio_shape    = barrio,
      comuna_shape    = comuna,
      ruta_base       = glue::glue("Informes/Atlas_operativo/General"),
      nombre_archivo  = glue::glue("mapa_actividades_{zona}")
    )
  } else {
    generar_mapa_atlas_distrito(
      fecha_corte     = fecha_final,
      zona            = zona,
      atlas_operativo = atlas_zona,
      barrio_shape    = barrio,
      manzana_shape   = manzana,
      distrito_shape  = distrito,
      ruta_base       = glue::glue("Informes/Atlas_operativo/General"),
      nombre_archivo  = glue::glue("mapa_actividades_{zona}")
    )
  }
  
  #-----------TABLAS-----------------#
  
  for (modo_tabla in 1:5) {
    nombres_modo <- c("actividades", "problematicas", "resultados", "comunas", "entidades")
    titulos_modo <- c("Tipo de Operativo", "Problemáticas Abordadas", "Resultados Obtenidos", "Comunas y Corregimientos", "Entidades Articuladas")
    generar_tabla_completa_atlas(
      fecha_corte     = fecha_final,
      modo            = modo_tabla,
      atlas_operativo = atlas_zona,
      ruta_base       = glue::glue("Informes/Atlas_operativo/General"),
      nombre_archivo  = glue::glue("{nombres_modo[modo_tabla]}_{zona}"),
      titulo          = titulos_modo[modo_tabla]
    )
  }
  
  generar_tabla_html_atlas_establecimientos(
    fecha_corte     = fecha_final,
    atlas_operativo = atlas_zona,
    ruta_base       = glue::glue("Informes/Atlas_operativo/General"),
    nombre_archivo  = glue::glue("establecimientos_{zona}"),
    ancho_tipo      = 150,
    ancho_cierre    = 100,
    ancho_art       = 50,
    ancho_semana    = 70,
    ancho_mes       = 70,
    ancho_anio      = 70,
    titulo          ="Establecimiento Intervenido"
  )
}

#-----------PDF-----------------#

ruta_base   <- normalizePath(getwd(), winslash = "/")
ruta_salida <- file.path(ruta_base, "Resultados/Internos")

nombre_pdf <- glue::glue("Balance equipo operativo semana {semana_corte} {lubridate::year(fecha_final)}.pdf")

rmarkdown::render(
  "Informes/Atlas_operativo/Scripts/PDF_Semanal.Rmd",
  output_file = nombre_pdf,
  output_dir  = "Resultados/Internos",
  params      = list(
    fecha_corte   = fecha_final,
    semana_corte  = semana_corte,
    listado_zonas = listado_zonas
  )
)
