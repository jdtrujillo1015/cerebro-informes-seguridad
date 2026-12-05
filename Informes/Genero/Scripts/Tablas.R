combinaciones_genero <- names(grupos_genero)

for (i in combinaciones_genero) {
  
  denuncias_delito <- grupos_genero[[i]]
  i_archivo <- gsub("ñ", "n", i)
  
  
  #---------------------------------------TABLA 0: PARTICIPACIÓN---------------------------------------#
  
  config_participacion <- list(
    homicidios              = list(homicidios_ajustada, 180, 60, 60),
    feminicidios            = list(homicidios_ajustada, 180, 60, 60),
    violencia_intrafamiliar = list(vif_ajustado,        180, 60, 60),
    lesiones_personales     = list(lesiones,            180, 60, 60),
    delitos_sexuales        = list(delitos_sexuales,    180, 60, 60),
    ESCNNA                  = list(ESCNNA_total,        180, 60, 60)
  )
  
  cfg <- config_participacion[[i]]
  tabla_participacion <- generar_tabla_participacion(
    df_total       = cfg[[1]],
    df_mujeres     = denuncias_delito,
    fecha_corte    = fecha_anio_actual,
    ancho_primera  = cfg[[2]],
    ancho_ant      = cfg[[3]],
    ancho_act      = cfg[[4]],
    ruta_base      = "Informes/Genero/Participacion",
    nombre_archivo = paste0("tabla_participacion", i_archivo)
  )
  
  #---------------------------------------TABLA 1: RESUMEN---------------------------------------#
  
  tabla1 <- generar_tabla_resumen_periodos(
    denuncias_delito,
    fecha_anio_actual,
    ruta_base      = "Informes/Genero/General",
    nombre_archivo = paste0("tabla", i_archivo)
  )
  
  #---------------------------------------TABLA 2: COMUNAS---------------------------------------#
  
  config_comunas <- list(
    homicidios              = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45),
    feminicidios            = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45),
    violencia_intrafamiliar = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45),
    lesiones_personales     = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45),
    delitos_sexuales        = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45),
    ESCNNA                  = list("codigo_comuna_estimada", 1, "Comunas y corregimientos", 140, 45, 45, 45, 45)
  )
  
  cfg <- config_comunas[[i]]
  tabla_comunas <- generar_tabla_anual_completa(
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
    ruta_base          = "Informes/Genero/Comunas",
    nombre_archivo     = paste0("tabla_comunas", i_archivo)
  )
  
  #---------------------------------------TABLA 3: CARACTERIZACIÓN---------------------------------------#
  
  config_caracterizacion <- list(
    homicidios              = list("grupo_caracterizacion", 2, "Caracterización", 180, 40, 40, 40, 40),
    feminicidios            = list("grupo_caracterizacion", 2, "Caracterización", 180, 40, 40, 40, 40),
    violencia_intrafamiliar = list("conducta", 3, "Conducta",        220, 40, 40, 40, 40),
    lesiones_personales     = list("modalidad",4, "Modalidad",       180, 40, 40, 40, 40),
    delitos_sexuales        = list("articulo", 5, "Artículos", 200, 40, 40, 40, 40),
    ESCNNA                  = list("articulo", 6, "Artículos",180, 35, 35, 40, 40)
  )
  
  cfg <- config_caracterizacion[[i]]
  tabla_caracterizacion <- generar_tabla_anual_completa(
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
    ruta_base          = "Informes/Genero/Modalidad",
    nombre_archivo     = paste0("tabla_modalidad", i_archivo)
  )
  
  #---------------------------------------TABLA 4: ARMAS / MODALIDAD DEL HECHO---------------------------------------#
  
  config_armas <- list(
    homicidios              = list("modalidad",  13, "Modalidad del hecho", 160, 40, 40, 40, 40),
    feminicidios            = list("modalidad",  13, "Modalidad del hecho", 160, 40, 40, 40, 40),
    violencia_intrafamiliar = list("arma_medio", 13, "Arma o medio",        160, 40, 40, 40, 40),
    lesiones_personales     = list("arma_medio", 13, "Arma o medio",        160, 40, 40, 40, 40),
    delitos_sexuales        = list("arma_medio", 13, "Arma o medio",        160, 40, 40, 40, 40),
    ESCNNA                  = list("arma_medio", 13, "Arma o medio",        160, 40, 40, 40, 40)
  )
  
  cfg <- config_armas[[i]]
  tabla_armas <- generar_tabla_anual_completa(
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
    ruta_base          = "Informes/Genero/Armas",
    nombre_archivo     = paste0("tabla_armas", i_archivo)
  )
  
  #---------------------------------------TABLA 5: EDAD---------------------------------------#
  
  config_edad <- list(
    homicidios              = list("rango_edad",      17, 120, 60, 60, 50, 50),
    feminicidios            = list("rango_edad",      17, 120, 60, 60, 50, 50),
    violencia_intrafamiliar = list("rango_edad",      17, 120, 60, 60, 50, 50),
    lesiones_personales     = list("rango_edad",      17, 120, 60, 60, 50, 50),
    delitos_sexuales        = list("rango_edad",      17, 120, 60, 60, 50, 50),
    ESCNNA                  = list("rango_edad",      15, 120, 60, 60, 50, 50)
  )
  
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
    ruta_base          = "Informes/Genero/Edad",
    nombre_archivo     = paste0("tabla_edad", i_archivo)
  )
  
  #---------------------------------------TABLA 6: PAÍS---------------------------------------#
  
  config_pais <- list(
    homicidios          = list("pais",      19, 150, 40, 40, 40, 40),
    feminicidios        = list("pais",      19, 150, 40, 40, 40, 40),
    lesiones_personales = list("pais_nace", 19, 150, 40, 40, 40, 40),
    delitos_sexuales    = list("pais_nace", 19, 160, 45, 45, 45, 45),
    ESCNNA              = list("pais_nace", 19, 150, 40, 40, 40, 40)
  )
  
  if (i %in% names(config_pais)) {
    cfg <- config_pais[[i]]
    tabla_pais <- generar_tabla_anual_completa(
      df                 = denuncias_delito,
      fecha_corte        = fecha_anio_actual,
      primera_col        = cfg[[1]],
      modo_comunas       = cfg[[2]],
      titulo_primera_col = "País de nacimiento",
      ancho_primera      = cfg[[3]],
      ancho_prev         = cfg[[4]],
      ancho_actual       = cfg[[5]],
      ancho_dif          = cfg[[6]],
      ancho_var          = cfg[[7]],
      ruta_base          = "Informes/Genero/Pais",
      nombre_archivo     = paste0("tabla_pais", i_archivo)
    )
  }
  
  #---------------------------------------TABLA 7: LUGAR---------------------------------------#
  
  config_lugar <- list(
    homicidios              = list("lugar_hecho", 29, "Lugar", 150, 40, 40, 40, 40),
    feminicidios            = list("lugar_hecho", 29, "Lugar", 150, 40, 40, 40, 40),
    violencia_intrafamiliar = list("lugar",       29, "Lugar", 150, 40, 40, 40, 40),
    lesiones_personales     = list("lugar",       29, "Lugar", 150, 40, 40, 40, 40),
    delitos_sexuales        = list("lugar",       29, "Lugar", 150, 40, 40, 40, 40),
    ESCNNA                  = list("lugar",       29, "Lugar", 150, 40, 40, 40, 40)
  )
  
  cfg <- config_lugar[[i]]
  tabla_lugar <- generar_tabla_anual_completa(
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
    ruta_base          = "Informes/Genero/Lugar",
    nombre_archivo     = paste0("tabla_lugar", i_archivo)
  )
  
  # #---------------------------------------TABLA 8: JORNADA---------------------------------------#
  # 
  # config_jornada <- list(
  #   violencia_intrafamiliar = TRUE,
  #   lesiones_personales     = TRUE,
  #   delitos_sexuales        = TRUE,
  #   ESCNNA                  = TRUE
  # )
  # 
  # if (isTRUE(config_jornada[[i]])) {
  #   tabla_jornada <- generar_tabla_jornadas(
  #     denuncias_delito = denuncias_delito,
  #     fecha_corte      = fecha_anio_actual,
  #     ruta_base        = "Informes/Genero/Jornadas",
  #     nombre_archivo   = paste0("tabla_jornada", i_archivo)
  #   )
  # }
  
  
  
  #-------------------GRÁFICO MENSUAL--------------------------------------#
  
  config_grafico_mensual <- list(
    homicidios              = list(),
    feminicidios            = list(),
    violencia_intrafamiliar = list(),
    lesiones_personales     = list(),
    delitos_sexuales        = list(),
    ESCNNA                  = list()
  )
  
  if (i %in% names(config_grafico_mensual)) {
    grafico_mensual(
      delito            = i,
      denuncias_delito  = denuncias_delito,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida       = "Informes/Genero/Mensual"
    )
  }
  
}
