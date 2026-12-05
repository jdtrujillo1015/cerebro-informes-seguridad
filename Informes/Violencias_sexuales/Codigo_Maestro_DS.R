# Aplicar la función
sivigila_df<-sivigila_vs %>%
  mutate(tipo_caso=case_when(
    violencia_sexual=="Acoso sexual"~ "Acoso sexual",
    violencia_sexual=="Abuso sexual"~"Abuso sexual",
    violencia_sexual=="Violencia sexual"~"Violencia sexual",
    violencia_sexual=="Explotación sexual de niños. niñas y adolescentes -escnna"~ "ESCNNA",
    violencia_sexual=="Violencia sexual trata de personas"~"Violencia sexual trata de personas",
    violencia_sexual=="Induccion a la prostitucion"~"Induccion a la prostitucion",
    violencia_sexual=="Actos sexuales violentos"~ "Actos sexuales violentos",
    violencia_sexual=="Acceso carnal violento"~"Acceso carnal violento",
    violencia_sexual=="Asesoria para casos de violacion"~"Asesoria para casos de violacion",
    violencia_sexual=="Constrenimiento a la prostitucion"~"Constrenimiento a la prostitucion",
    TRUE ~ violencia_sexual
  ))%>%
  rename(fecha_hecho=fecha,
         codigo_barrio_estimado=codigo_barrio_hecho)


llamadas_ds<-llamadas %>%
  mutate(tipo_caso=case_when(
    tipo_caso=="Acoso sexual"~ "Acoso sexual",
    tipo_caso=="Abuso sexual"~"Abuso sexual",
    tipo_caso=="Violencia sexual"~"Violencia sexual no especificada",
    tipo_caso=="Explotación sexual de niños. niñas y adolescentes -escnna"~ "ESCNNA",
    tipo_caso=="Violencia sexual trata de personas"~"Violencia sexual trata de personas",
    tipo_caso=="Induccion a la prostitucion"~"Induccion a la prostitucion",
    tipo_caso=="Actos sexuales violentos"~ "Actos sexuales violentos",
    tipo_caso=="Acceso carnal violento"~"Acceso carnal violento",
    tipo_caso=="Asesoria para casos de violacion"~"Asesoria para casos de violacion",
    tipo_caso=="Constrenimiento a la prostitucion"~"Constrenimiento a la prostitucion",
    TRUE ~ tipo_caso
  )
)

ds_general <- llamadas_ds %>%
  filter(tipo_caso %in% c("Acoso sexual","Abuso sexual","Violencia sexual","ESCNNA","Violencia sexual trata de personas",
                          "Induccion a la prostitucion","Actos sexuales violentos","Acceso carnal violento","Asesoria para casos de violacion",
                          "Constrenimiento a la prostitucion"))

source("Informes/Violencias_sexuales/Scripts/tablas.R")

#-----------PDF-----------------#

ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("Informe violencias sexuales semana {semana_corte} 2026.pdf")

ruta_salida <- file.path("Resultados/Dateos/Violencias sexuales", nombre_pdf)

rmarkdown::render("Informes/Violencias_sexuales/Scripts/PDF_VS.Rmd",
                  output_file = nombre_pdf,
                  output_dir = "Resultados/Dateos/Violencias sexuales")

file.copy(from = ruta_salida,
          to = file.path("Resultados/Internos", nombre_pdf),
          overwrite = TRUE)
