for (i in combinaciones_hurtos) {
  
  denuncias_delito <- get(i)
  
  #---------------------------------------TABLA 1:RESUMEN---------------------------------------#
  
  tabla1 <- generar_tabla_resumen_periodos(
    denuncias_delito,
    fecha_anio_actual,
    ruta_base = "Informes/Hurtos/General",
    nombre_archivo = paste0("tabla", i)
  )
  
  #---------------------------------------TABLA 2:COMUNAS---------------------------------------
  
  tabla_comunas <- generar_tabla_anual_completa(
    denuncias_delito,
    fecha_anio_actual,
    "codigo_comuna_estimada",
    modo_comunas = 1,
    titulo_primera_col = "Comunas y corregimientos",
    ancho_primera = 140,
    ancho_prev = 45,
    ancho_actual = 45,
    ancho_dif = 45,
    ancho_var = 45,
    ruta_base = "Informes/Hurtos/Comunas",
    nombre_archivo = paste0("tabla_comunas", i)
  )
  
  #---------------------------------------TABLA 3:MODALIDAD---------------------------------------
  
  config_modalidad <- list(
    hurto_personas          = list("modalidad", 8, 180, 35, 35, 40, 40),
    hurto_carros            = list("modalidad", 9, 180, 35, 35, 40, 40),
    hurto_motos             = list("modalidad", 10, 180, 35, 35, 40, 40),
    hurto_residencias       = list("modalidad", 11, 180, 35, 35, 40, 40),
    hurto_comercio          = list("modalidad", 12, 180, 35, 35, 40, 40),
    hurto_celular           = list("modalidad", 8, 180, 35, 35, 40, 40)
  )
  
  if (i %in% names(config_modalidad)) {
    cfg <- config_modalidad[[i]]
    
    tabla_modalidad <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = cfg[[1]],
      modo_comunas = cfg[[2]],
      titulo_primera_col = "Modalidad",
      ruta_base = "Informes/Hurtos/Modalidad",
      nombre_archivo = paste0("tabla_modalidad", i),
      ancho_primera = cfg[[3]],
      ancho_prev = cfg[[4]],
      ancho_actual = cfg[[5]],
      ancho_dif = cfg[[6]],
      ancho_var = cfg[[7]]
    )
  }
  
  #---------------------------------------TABLA 4:ARMAS---------------------------------------
  
  config_armas <- list(
    hurto_personas          = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_personas_atraco   = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_carros            = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_carros_atraco     = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_motos             = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_motos_atraco      = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_residencias       = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_comercio          = list("arma_medio", 13, 150, 40, 40, 40, 40),
    hurto_celular           = list("arma_medio", 13, 150, 40, 40, 40, 40)
  )
  
  if (i %in% names(config_armas)) {
    
    cfg <- config_armas[[i]]
    
    tabla_armas <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = cfg[[1]],
      modo_comunas = cfg[[2]],
      titulo_primera_col = "Armas medio",
      ruta_base = "Informes/Hurtos/Armas",
      nombre_archivo = paste0("tabla_armas", i),
      ancho_primera = cfg[[3]],
      ancho_prev = cfg[[4]],
      ancho_actual = cfg[[5]],
      ancho_dif = cfg[[6]],
      ancho_var = cfg[[7]]
    )
  }
  
  #---------------------------------------TABLA 5:HORARIOS---------------------------------------
  config_jornadas <- list(
    hurto_personas_atraco = list(),
    hurto_personas_nv = list(),
    hurto_carros_atraco   = list(),
    hurto_carros_halado   = list(),
    hurto_motos_atraco    = list(),
    hurto_motos_halado    = list(),
    hurto_celular         = list()
  )
  
  if (i %in% names(config_jornadas)) {
    tabla_jornadas <- generar_tabla_jornadas(
      denuncias_delito = denuncias_delito,
      fecha_corte      = fecha_anio_actual,
      ruta_base        = "Informes/Hurtos/Jornadas",
      nombre_archivo   = paste0("tabla_jornadas", i)
    )
  }
  
  #---------------------------------------TABLA 6:OPERATIVIDAD---------------------------------------#
  
  config_operatividad <- list(
    hurto_celular = list(12, 140, 50, 50, 35, 35)
  )
  
  if (i %in% names(config_operatividad)) {
    
    cfg <- config_operatividad[[i]]
    
    tabla_operativa <- generar_tabla_anual_completa_operativa(
      fecha_corte = fecha_anio_actual,
      modo = cfg[[1]],
      capturas_comunas = capturas_comunas,
      recuperaciones_carros_motos = recuperaciones_carros_motos,
      recuperaciones_celulares = recuperaciones_celulares,
      incautaciones = incautaciones,
      ancho_primera = cfg[[2]],
      ancho_prev = cfg[[3]],
      ancho_actual = cfg[[4]],
      ancho_dif = cfg[[5]],
      ancho_var = cfg[[6]],
      ruta_base = "Informes/Hurtos/Operatividad",
      nombre_archivo = paste0("tabla_operatividad", i)
    )
  }
  
  
  #-------------------GRÁFICOS--------------------------------------#  
  #---------MES------------#
  
  config_grafico_mensual <- list(
    hurto_personas          = list(),
    hurto_personas_atraco   = list(),
    hurto_personas_nv       = list(),
    hurto_carros            = list(),
    hurto_carros_atraco   = list(),
    hurto_carros_halado   = list(),
    hurto_motos             = list(),
    hurto_motos_atraco    = list(),
    hurto_motos_halado    = list(),
    hurto_residencias       = list(),
    hurto_comercio          = list(),
    hurto_celular           = list()
  )
  
  if (i %in% names(config_grafico_mensual)) {
    
    cfg <- config_grafico_mensual[[i]]
    
    grafico_mensual(
      delito = i,
      denuncias_delito = denuncias_delito,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida = "Informes/Hurtos/Mensual"
    )
  } 
  
  #---------ANUAL------------#
  
  config_grafico_anual <- list(
    hurto_celular = list(n_anios = 4)
  )
  
  if (i %in% names(config_grafico_anual)) {
    
    cfg <- config_grafico_anual[[i]]
    
    grafico_anual(
      delito = i,
      denuncias_delito = denuncias_delito,
      casos_anio = casos_anio,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida = "Informes/Hurtos/Anual",
      n_anios = cfg$n_anios
    )
  }
  
  
  
}