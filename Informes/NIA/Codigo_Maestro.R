#Combinaciones denuncias

anio_actual <- as.integer(format(as.Date(fecha_final), "%Y"))

homicidios_casos<-homicidios_ajustada

violencia_intrafamiliar<-vif_ajustado

violencias_sexuales<-delitos_sexuales

ESCNNA<-delitos_sexuales %>%
  filter(articulo %in% c("219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con personas menores de 18 años",
                         "218. Pornografía con personas menores de 18 años",
                         "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad",
                         "213a. Proxenetismo con menor de edad",
                         "213. Inducción a la prostitución",
                         "214. Constreñimiento a la prostitución",
                         "217. Estimulo a la prostitución de menores"))

lesiones_personales<-lesiones


extorsion<-extorsion

hurto_personas <- hurtos %>%
  filter(conducta == "Hurto a persona")

hurto_carros <- hurtos %>%
  filter(conducta == "Hurto de carro")

hurto_motos <- hurtos %>%
  filter(conducta == "Hurto de moto")

hurto_residencias <- hurtos %>%
  filter(conducta == "Hurto a residencia")



hurto_comercio <- hurtos %>%
  filter(conducta == "Hurto a establecimiento comercial")

#combinaciones_delitos<- c("hurto_personas")

combinaciones_delitos<- c("homicidios_casos","violencia_intrafamiliar","violencias_sexuales","ESCNNA","lesiones_personales","extorsion",
                          "hurto_personas","hurto_carros","hurto_motos","hurto_residencias","hurto_comercio")

#-----------CALCULOS-----------------#

lista_delitos <- mget(combinaciones_delitos)

#-----------MAPAS-----------------#

for (nombre_delito in names(lista_delitos)) {
  
  tabla_var <- calcular_variacion_interanual(
    lista_delitos[[nombre_delito]],
    fecha_anio_actual
  )
  
  mapa <- construir_mapa_variacion(
    tabla_var, barrio, comuna, manzana
  )
  
  exportar_mapa(
    mapa,
    "Informes/NIA/Variacion",
    paste0("Mapa_variacion_", nombre_delito)
  )
}

#-----------TABLAS-----------------#

source("Informes/NIA/Scripts/Tablas_reemplazo.R")

#-----------TABLAS RESUMEN-----------------#

tabla_resumen_delitos <- generar_tabla_resumen_delitos(fecha_anio_actual)

tabla_gt <- estilizar_tabla_gt(
  fecha_corte = fecha_anio_actual,
  capturas_comunas = capturas_comunas,
  recuperaciones_carros_motos = recuperaciones_carros_motos,
  recuperaciones_celulares = recuperaciones_celulares,
  incautaciones = incautaciones,
  ruta_base = "Informes/NIA/General",
  nombre_archivo = "resumen_operatividad",
  tam_fuente = 14
)

#-----------PDF-----------------#

ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("Balance delictivo y operativo semana {semana_corte} 2026.pdf")
ruta_salida <- file.path("Resultados/Dateos/Medellin", nombre_pdf)
rmarkdown::render(
  "Informes/NIA/Scripts/PDF_Semanal.Rmd",
  output_file = nombre_pdf,
  output_dir = "Resultados/Dateos/Medellin"
)

# Copiar a carpeta interna 
file.copy( 
  from = ruta_salida, 
  to = file.path("Resultados/Internos", nombre_pdf), 
  overwrite = TRUE )
