#Combinaciones

hurto_personas <- hurtos %>%
  filter(conducta == "Hurto a persona")

hurto_personas_atraco <- hurtos %>%
  filter(conducta == "Hurto a persona" & modalidad=="Atraco")

hurto_personas_nv <- hurtos %>%
  filter(conducta == "Hurto a persona" & modalidad %in% c("Cosquilleo","Descuido","Engaño","Halado"))

hurto_carros <- hurtos %>%
  filter(conducta == "Hurto de carro")

hurto_carros_atraco <- hurtos %>%
  filter(conducta == "Hurto de carro" & modalidad=="Atraco")

hurto_carros_halado <- hurtos %>%
  filter(conducta == "Hurto de carro" & modalidad=="Halado")

hurto_motos <- hurtos %>%
  filter(conducta == "Hurto de moto")

hurto_motos_atraco <- hurtos %>%
  filter(conducta == "Hurto de moto" & modalidad=="Atraco")

hurto_motos_halado <- hurtos %>%
  filter(conducta == "Hurto de moto" & modalidad=="Halado")

hurto_residencias <- hurtos %>%
  filter(conducta == "Hurto a residencia")

hurto_comercio <- hurtos %>%
  filter(conducta == "Hurto a establecimiento comercial")

hurto_celular <- hurtos %>%
  filter(conducta == "Hurto de celular cantidad")

combinaciones_hurtos <- c("hurto_personas","hurto_personas_atraco","hurto_personas_nv","hurto_carros",
                          "hurto_carros_atraco","hurto_carros_halado","hurto_motos","hurto_motos_atraco",
                          "hurto_motos_halado","hurto_residencias","hurto_comercio","hurto_celular")

# combinaciones_hurtos <- c("hurto_celular")

#-----------CALCULOS-----------------#


#-----------MAPAS-----------------#

lista_delitos <- mget(combinaciones_hurtos)

# Estos mapas son idénticos a los que NIA ya generó en esta misma corrida
# (mismo filtro sobre hurtos, mismas capas): se copian en vez de recalcularlos.
mapas_compartidos_nia <- c("hurto_personas", "hurto_carros", "hurto_motos",
                           "hurto_residencias", "hurto_comercio")

for (nombre_delito in names(lista_delitos)) {

  origen_nia <- file.path("Informes/NIA/Variacion",
                          paste0("Mapa_variacion_", nombre_delito, c(".jpg", ".pdf")))
  if (nombre_delito %in% mapas_compartidos_nia && exists("inicio_corrida") &&
      all(file.exists(origen_nia)) && all(file.mtime(origen_nia) >= inicio_corrida)) {
    file.copy(origen_nia, file.path("Informes/Hurtos/Variacion", basename(origen_nia)),
              overwrite = TRUE)
    next
  }

  tabla_var <- calcular_variacion_interanual(
    lista_delitos[[nombre_delito]],
    fecha_anio_actual
  )
  
  mapa <- construir_mapa_variacion(
    tabla_var, barrio, comuna, manzana
  )
  
  exportar_mapa(
    mapa,
    "Informes/Hurtos/Variacion",
    paste0("Mapa_variacion_", nombre_delito)
  )
}

tipos_hurto <- list(
  list(
    nombre = "hurto_calificado",
    tipos = c(
      "Hurto calificado",
      "Hurto calificado en taxi",
      "Hurto calificado con arma de fuego",
      "Hurto calificado con arma cortopunzante",
      "Hurto calificado con otro tipo de arma",
      "Hurto calificado con violencia sobre los bienes",
      "Hurto calificado con arma conundente"
    )
  ),
  list(nombre = "hurto_simple",            tipos = c("Hurto simple o raponazo")),
  list(nombre = "hurto_vehiculo_NV",       tipos = c("Vehiculo hurtado por halado", "Vehiculo taxi hurtado por halado", "Vehiculo hurtado por medio de engaño", "Vehiculo taxi hurtado por medio de engaño")),
  list(nombre = "hurto_vehiculo_violento", tipos = c("Vehiculo hurtado por atraco a mano armada", "Vehiculo taxi hurtado por atraco a mano armada")),
  list(nombre = "hurto_moto_NV",           tipos = c("Motocicleta hurtada por medio de engaño", "Motocicleta hurtada por halado"),          filtro_anio = TRUE),
  list(nombre = "hurto_moto_violento",     tipos = c("Motocicleta hurtada por atraco a mano armada"),                                       filtro_anio = TRUE),
  list(nombre = "hurto_residencia",        tipos = c("Hurto residencia")),
  list(nombre = "hurto_comercio",          tipos = c("Hurto entidad comercial"))
)

for (h in tipos_hurto) {
  datos <- llamadas %>%
    filter(ultima_semana == TRUE, tipo_caso %in% h$tipos)
  
  if (isTRUE(h$filtro_anio)) {
    datos <- datos %>% filter(year(fecha_hecho) == year(fecha_anio_actual))
  }
  
  crear_mapa_calor(datos, paste0("Informes/Hurtos/Ultima semana/", h$nombre, ".jpg"))
}

source("Informes/Hurtos/Scripts/Tablas_hurtos_reemplazo.R")

#-----------PDF-----------------#

ruta_base <- normalizePath(getwd(), winslash = "/")

# Nombre dinámico del archivo
nombre_pdf <- glue::glue("Dateos hurtos semana {semana_corte} 2026.pdf")

# Ruta de salida principal
ruta_salida <- file.path("Resultados/Dateos/Hurtos", nombre_pdf)

# Renderizar el Rmd
rmarkdown::render(
  "Informes/Hurtos/Scripts/PDF_Hurto_masivo.Rmd",
  output_file = nombre_pdf,
  output_dir = "Resultados/Dateos/Hurtos"
)

# Copiar a carpeta interna
file.copy(
  from = ruta_salida,
  to = file.path("Resultados/Internos", nombre_pdf),
  overwrite = TRUE
)

