combinaciones_convivencia <- names(grupos_convivencia)

for (i in combinaciones_convivencia) {
  
  denuncias_delito <- grupos_convivencia[[i]]
  i_archivo <- gsub("ñ", "n", i)
  
  # ---------------------------------------TABLA 1:RESUMEN---------------------------------------#
  
  tabla1 <- generar_tabla_resumen_periodos(
    denuncias_delito,
    fecha_anio_actual,
    ruta_base      = "Informes/Convivencia/General",
    nombre_archivo = paste0("tabla", i_archivo)
  )

  #---------------------------------------TABLA 2:COMUNAS---------------------------------------#

  tabla_comunas <- generar_tabla_anual_completa(
    denuncias_delito,
    fecha_anio_actual,
    "codigo_comuna_estimada",
    modo_comunas       = 1,
    titulo_primera_col = "Comunas y corregimientos",
    ancho_primera      = 140,
    ancho_prev         = 45,
    ancho_actual       = 45,
    ancho_dif          = 45,
    ancho_var          = 45,
    ruta_base          = "Informes/Convivencia/Comunas",
    nombre_archivo     = paste0("tabla_comunas", i_archivo)
  )

  #---------------------------------------TABLA 3:MODALIDAD---------------------------------------#

  config_modalidad <- list(
    ruido_total           = list("tipo_caso",  18, "Modalidad",  180, 35, 35, 40, 40),
    medidas_ruido         = list("articulo_detalle",   25, "Artículo",   160, 50, 50, 50, 50),
    medidas_rinas         = list("articulo_detalle",   26, "Artículo",   160, 50, 50, 50, 50),
    medidas_consumo       = list("articulo_detalle",   27, "Artículo",   160, 50, 50, 50, 50),
    riña                  = list("tipo_caso",   0, "Modalidad",  180, 35, 35, 40, 40),
    consumo               = list("tipo_caso",   0, "Modalidad",  180, 35, 35, 40, 40),
    homicidio_convivencia = list("modalidad",   0, "Modalidad",  220, 50, 50, 50, 50)
  )

  if (i %in% names(config_modalidad)) {
    cfg <- config_modalidad[[i]]
    tabla_modalidad <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = cfg[[3]],
      ancho_primera      = cfg[[4]],
      ancho_prev         = cfg[[5]],
      ancho_actual       = cfg[[6]],
      ancho_dif          = cfg[[7]],
      ancho_var          = cfg[[8]],
      ruta_base          = "Informes/Convivencia/Modalidad",
      nombre_archivo     = paste0("tabla_modalidad", i_archivo)
    )
  }

  #---------------------------------------TABLA 4:ARMAS---------------------------------------#

  config_armas <- list(
    lesiones_rinas        = list("arma_medio", 13, 120, 40, 40, 40, 40),
    homicidio_convivencia = list("arma_medio", 13, 150, 40, 40, 40, 40)
  )

  if (i %in% names(config_armas)) {
    cfg <- config_armas[[i]]
    tabla_armas <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "Armas medio",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Convivencia/Armas",
      nombre_archivo     = paste0("tabla_armas", i_archivo)
    )
  }

  #---------------------------------------TABLA 5:EDAD---------------------------------------#

  config_edad <- list(
    lesiones_rinas        = list("rango_edad", 14, 80, 60, 60, 50, 50),
    homicidio_convivencia = list("rango_edad", 14, 120, 60, 60, 50, 50)
  )

  if (i %in% names(config_edad)) {
    cfg <- config_edad[[i]]
    tabla_edad <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "Edad",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Convivencia/Edad",
      nombre_archivo     = paste0("tabla_edad", i_archivo)
    )
  }

  #---------------------------------------TABLA 6:SEXO---------------------------------------#

  config_sexo <- list(
    lesiones_rinas        = list("sexo", 16, 120, 50, 50, 50, 50),
    homicidio_convivencia = list("sexo", 16, 130, 50, 50, 50, 50)
  )

  if (i %in% names(config_sexo)) {
    cfg <- config_sexo[[i]]
    tabla_sexo <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "Sexo",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Convivencia/Sexo",
      nombre_archivo     = paste0("tabla_sexo", i_archivo)
    )
  }

  #---------------------------------------TABLA 7:LUGAR---------------------------------------#

  config_lugar <- list(

    medidas_ruido   = list("grupo_lugar", 0, 150, 40, 40, 40, 40),
    medidas_rinas   = list("grupo_lugar", 0, 120, 40, 40, 40, 40),
    medidas_consumo = list("grupo_lugar", 0, 100, 40, 40, 40, 40)
  )


  if (i %in% names(config_lugar)) {
    cfg <- config_lugar[[i]]
    tabla_lugar <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "Lugar",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Convivencia/Lugar",
      nombre_archivo     = paste0("tabla_lugar", i_archivo)
    )
  }

  #---------------------------------------TABLA 8:TIPO DE CIERRE---------------------------------------#

  config_tipo_cierre <- list(
    ruido_total = list("cierre", 24, 180, 40, 40, 40, 40),
    riña        = list("cierre", 28, 150, 40, 40, 40, 40),
    consumo     = list("cierre", 28, 160, 40, 40, 40, 40)
  )

  if (i %in% names(config_tipo_cierre)) {
    cfg <- config_tipo_cierre[[i]]
    tabla_cierre <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "Tipo de cierre",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Convivencia/Cierre",
      nombre_archivo     = paste0("tabla_cierre", i_archivo)
    )
  }

  if (i == "ruido_total") {

    tabla_modalidad <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = "tipo_caso",
      modo_comunas = 18,
      titulo_primera_col = "Modalidad",
      ruta_base = "Informes/Convivencia/Tipos",
      nombre_archivo = paste0("tabla_modalidad", i_archivo),
      ancho_primera = 200, ancho_prev = 40, ancho_actual = 60, ancho_dif = 40, ancho_var = 40
    )
  }

  #---------------------------------------TABLA 9: JORNADA Y DÍA---------------------------------------#

  tabla_jornada <- generar_tabla_jornadas(
    denuncias_delito = denuncias_delito,
    fecha_corte      = fecha_anio_actual,
    ruta_base        = "Informes/Convivencia/Jornadas",
    nombre_archivo   = paste0("tabla_jornada", i_archivo)
  )

  #-------------------GRÁFICOS--------------------------------------#

  config_grafico_mensual <- list(
    ruido_total                 = list(),
    medidas_ruido         = list(),
    riña                  = list(),
    lesiones_rinas        = list(),
    medidas_rinas         = list(),
    consumo               = list(),
    medidas_consumo       = list(),
    homicidio_convivencia = list()
  )

  if (i %in% names(config_grafico_mensual)) {
    grafico_mensual(
      delito            = i,
      denuncias_delito  = denuncias_delito,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida       = "Informes/Convivencia/Mensual"
    )
  }
}
  