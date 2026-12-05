listado_codigos_comunas<-c(as.character(1:16), "50", "60", "70", "80", "90")

capturas_comunas_base <- capturas_comunas
recuperaciones_carros_motos_base <- recuperaciones_carros_motos
recuperaciones_celulares_base <- recuperaciones_celulares
incautaciones_base <- incautaciones

for (comunas_ciudad in listado_codigos_comunas) {

homicidios_casos<-homicidios_ajustada%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

violencia_intrafamiliar<-vif_ajustado%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

violencias_sexuales<-delitos_sexuales%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

lesiones_personales<-lesiones%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

extorsion_comuna<-extorsion%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

hurto_personas <- hurtos %>%
  filter(conducta == "Hurto a persona",
         codigo_comuna_estimada==comunas_ciudad)

hurto_carros <- hurtos %>%
  filter(conducta == "Hurto de carro",
         codigo_comuna_estimada==comunas_ciudad)

hurto_motos <- hurtos %>%
  filter(conducta == "Hurto de moto",
         codigo_comuna_estimada==comunas_ciudad)

hurto_residencias <- hurtos %>%
  filter(conducta == "Hurto a residencia",
         codigo_comuna_estimada==comunas_ciudad)

hurto_comercio <- hurtos %>%
  filter(conducta == "Hurto a establecimiento comercial",
         codigo_comuna_estimada==comunas_ciudad)

combinaciones_delitos<- c("homicidios_casos","violencia_intrafamiliar","violencias_sexuales","lesiones_personales","extorsion_comuna",
                          "hurto_personas","hurto_carros","hurto_motos","hurto_residencias","hurto_comercio")

barrios_comuna<-barrio %>%
  filter(codigo_comuna_estimada==comunas_ciudad)

comuna_especifica<-comuna %>%
  filter(codigo_comuna_estimada==comunas_ciudad)

manzana_especifica<-manzana%>%
  filter(codigo_comuna_estimada==comunas_ciudad)

capturas_comunas_comuna <- capturas_comunas_base %>%
  filter(codigo_comuna_estimada == comunas_ciudad)

recuperaciones_carros_motos_comuna <- recuperaciones_carros_motos_base %>%
  filter(codigo_comuna_estimada == comunas_ciudad)

recuperaciones_celulares_comuna <- recuperaciones_celulares_base %>%
  filter(codigo_comuna_estimada == comunas_ciudad)

incautaciones_comuna <- incautaciones_base %>%
  filter(codigo_comuna_estimada == comunas_ciudad)

for (i in combinaciones_delitos) {
  
#-----------MAPAS-----------------#

denuncias_delito <- get(i)  
  
tabla_var <- calcular_variacion_interanual(
  denuncias_delito,
  fecha_anio_actual
)

mapa <- construir_mapa_variacion(
  tabla_var, barrios_comuna, comuna_especifica, manzana_especifica, xlim = NULL, ylim = NULL
)

exportar_mapa(
  mapa,
  "Informes/Comunas/Variacion",
  paste0("Mapa_variación_", ifelse(i == "extorsion_comuna", "extorsion", i), "_Comuna_", comunas_ciudad)
)

#-----------CALCULOS-----------------#

source("Informes/Comunas/Scripts/Tablas_reemplazo.R")

# Limpieza al final de cada delito
rm(list = intersect(ls(), c("tabla1","tabla_comunas","tabla_modalidad",
                            "tabla_armas","tabla_edad","tabla_sexo",
                            "tabla_operativa","mapa","tabla_var","denuncias_delito")))
gc()

}


#-----------TABLAS RESUMEN-----------------#

tabla_resumen_delitos <- generar_tabla_resumen_delitos(
  fecha_anio_actual,
  ruta_base = "Informes/Comunas/General",
  nombre_archivo = paste0("resumen_comuna_", comunas_ciudad),
  base_extorsion = extorsion_comuna
)

tabla_gt <- estilizar_tabla_gt(
  fecha_anio_actual,
  capturas_comunas = capturas_comunas_comuna,
  recuperaciones_carros_motos = recuperaciones_carros_motos_comuna,
  recuperaciones_celulares = recuperaciones_celulares_comuna,
  incautaciones = incautaciones_comuna,
  ruta_base      = "Informes/Comunas/General",
  nombre_archivo = paste0("resumen_operatividad_comuna_", comunas_ciudad),
  tam_fuente     = 14
)



#-----------PDF-----------------#
ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("C{comunas_ciudad}.pdf")
ruta_salida <- file.path("Resultados/Dateos/Comunas", nombre_pdf)
  
rmarkdown::render(
  input = glue::glue("Informes/Comunas/Scripts/C{comunas_ciudad}.Rmd"),
  output_file = nombre_pdf,
  output_dir = "Resultados/Dateos/Comunas"
)
  
rm(list = intersect(ls(), c("homicidios_casos","violencia_intrafamiliar",
                            "violencias_sexuales","lesiones_personales",
                            "extorsion_comuna","hurto_personas","hurto_carros",
                            "hurto_motos","hurto_residencias","hurto_comercio",
                            "barrios_comuna","comuna_especifica","manzana_especifica")))
gc()

}
