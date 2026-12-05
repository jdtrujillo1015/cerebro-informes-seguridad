#-----------SISTEMA-----------
inicio_corrida <- Sys.time()
Sys.setlocale("LC_ALL", "Spanish_Spain.UTF-8")
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))
}
# Fuera de RStudio: ejecutar desde la carpeta del proyecto (Rscript Cerebro_2.0.R)
# y usar el pandoc que trae RStudio si no hay otro instalado.
pandoc_rstudio <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
if (!rmarkdown::pandoc_available() && dir.exists(pandoc_rstudio)) {
  Sys.setenv(RSTUDIO_PANDOC = pandoc_rstudio)
}

#-----------LIBRERÍAS-----------
librerias <- c(
  "sf","tidyverse","readxl","scales","writexl","magick","openxlsx","gt",
  "webshot2","lubridate","stringr","stringi","dplyr","glue","ggrepel",
  "countrycode","jsonlite","purrr","htmltools","DBI","tidyr","odbc",
  "bit64","httr","arrow"
)

invisible(lapply(librerias, library, character.only = TRUE))
source("Funciones.R")
source("Conexion.R")

#-----------FECHAS-----------
fecha_inicial <- "2025-01-01"
# Corte: viernes inmediatamente anterior a hoy (si hoy es viernes, el de la semana pasada)
hoy           <- Sys.Date()
dias_atras    <- (as.integer(format(hoy, "%u")) - 5) %% 7
fecha_final   <- format(hoy - ifelse(dias_atras == 0, 7, dias_atras), "%Y-%m-%d")
message("Fecha de corte: ", fecha_final)

corte_info        <- generar_corte(fecha_final)
fecha_anio_actual <- fecha_final
semana_corte      <- corte_info$semana_corte

con <- conectar_athena()

#-----------CARGUE DE BASES-----------
casos_anio      <- get_casos_anio(con)
casos_anio_todo <- readRDS("Bases de datos/Anuales/casos_anio.rds")

todas_las_comunas <- c("01","02","03","04","05","06","07","08","09","10",
                       "11","12","13","14","15","16","50","60","70","80","90")

casos_anio_comunas <- todas_las_comunas %>%
  set_names(paste0("casos_anio_C", as.integer(.))) %>%
  map(~ casos_anio_todo[[.x]])

list2env(casos_anio_comunas, envir = .GlobalEnv)

comuna     <- st_read("Shapes/Comuna/Comuna.shp")
cuadrantes <- st_read("Shapes/Cuadrantes/Cuadrantes.shp")
cts_ref    <- st_crs(cuadrantes)
manzana    <- st_read("Shapes/Manzanas_med/manzana.shp")
barrio     <- st_read("Shapes/Barrio/Barrio.shp")
distrito   <- st_read("Shapes/Distrito/Distrito.shp")

llamadas_parcial            <- consultar_llamadas(con, fecha_inicial, fecha_final)
medidas_parcial             <- consultar_medidas(con, fecha_inicial, fecha_final)
homicidios                  <- consultar_homicidios(con, fecha_inicial, fecha_final)
ctp                         <- consultar_ctp(con, fecha_inicial, fecha_final)
hurtos                      <- consultar_hurtos(con, fecha_inicial, fecha_final)
lesiones                    <- consultar_lesiones(con, fecha_inicial, fecha_final)
extorsion                   <- consultar_extorsion(con, fecha_inicial, fecha_final)
vif                         <- consultar_vif(con, fecha_inicial, fecha_final)
delitos_sexuales            <- consultar_delitos_sexuales(con, fecha_inicial, fecha_final)
capturas_comunas            <- consultar_capturas(con, fecha_inicial, fecha_final)
recuperaciones_carros_motos <- consultar_recuperaciones_carros_motos(con, fecha_inicial, fecha_final)
recuperaciones_celulares    <- consultar_recuperaciones_celulares(con, fecha_inicial, fecha_final)
incautaciones               <- consultar_incautaciones(con, fecha_inicial, fecha_final)
SIVIGILA                    <- consultar_sivigila(con, fecha_inicial, fecha_final)
ruido_parcial               <- consultar_ruido(con, fecha_inicial, fecha_final)
atlas_operativo_parcial     <- consultar_atlas_operativo(con, fecha_inicial, fecha_final)

camaras <- readxl::read_excel("Bases de datos/camaras.xlsx", sheet = "Camaras_CCTV_Ciudad")

#-----------GUARDAR BASES ORIGINALES-----------
# Copia en parquet de las bases consultadas (opcional: definir CEREBRO_DIR_KIT en .Renviron)
dir_kit <- Sys.getenv("CEREBRO_DIR_KIT")

if (nzchar(dir_kit)) {
  dir.create(dir_kit, recursive = TRUE, showWarnings = FALSE)

  bases_originales <- list(
    llamadas = llamadas_parcial, medidas = medidas_parcial, homicidios = homicidios,
    ctp = ctp, hurtos = hurtos, lesiones = lesiones, extorsion = extorsion, vif = vif,
    delitos_sexuales = delitos_sexuales, capturas = capturas_comunas,
    recuperaciones_carros_motos = recuperaciones_carros_motos,
    recuperaciones_celulares = recuperaciones_celulares, incautaciones = incautaciones,
    sivigila = SIVIGILA, ruido = ruido_parcial, atlas_operativo = atlas_operativo_parcial
  )

  iwalk(bases_originales, ~ guardar_parquet(.x, .y, dir_kit))

  saveRDS(casos_anio_todo, file.path(dir_kit, "casos_anio_todo.rds"))
  saveRDS(casos_anio,      file.path(dir_kit, "casos_anio.rds"))
}

#-----------PREPARACIÓN DE BASES-----------
homicidios_ajustada <- ajustar_homicidios(homicidios)

llamadas <- ajustar_eventos_llamadas(llamadas_parcial, fecha_anio_actual)
ruido    <- ajustar_eventos_llamadas(ruido_parcial, fecha_anio_actual)

ingresos     <- ajustar_ctp(ctp)
vif_ajustado <- ajustar_vif(vif)

comuna  <- ajustar_comuna(comuna)
barrio  <- ajustar_barrio(barrio)
manzana <- ajustar_manzana(manzana)

capturas_comunas            <- ajustar_capturas(capturas_comunas)
recuperaciones_carros_motos <- ajustar_recuperaciones_carros_motos(recuperaciones_carros_motos)
recuperaciones_celulares    <- ajustar_recuperaciones_celulares(recuperaciones_celulares)
incautaciones               <- ajustar_incautaciones(incautaciones)
sivigila_vs                 <- ajustar_sivigila_vs(SIVIGILA)

medidas         <- ajustar_medidas(medidas_parcial, barrio)
atlas_operativo <- ajustar_atlas_operativo(atlas_operativo_parcial, barrio, comuna)

#-----------INFORMES-----------
# Corre los informes y cada comuna en paralelo (ver Paralelo.R).
# n_procesos = 1 corre todo en orden en esta sesión, como antes.
# Avance en Resultados/progreso_informes.log
source("Paralelo.R")
resumen_informes <- correr_informes(tareas_cerebro(), n_procesos = 4)

# Cerrar Chrome y la conexión a Athena: si quedan abiertos, R no termina en Windows.
cerrar_chrome()
DBI::dbDisconnect(con)
