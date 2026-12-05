for (i in combinaciones_ruido) {
  
  denuncias_delito <- get(i)
  
  #---------------------------------------TABLA 1:RESUMEN---------------------------------------#
  
  tabla1 <- generar_tabla_resumen_periodos(
    denuncias_delito,
    fecha_anio_actual,
    ruta_base = "Informes/Ruido/General",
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
    ruta_base = "Informes/Ruido/Comunas",
    nombre_archivo = paste0("tabla_comunas", i)
  )
  
  #---------------------------------------TABLA 3:MODALIDAD---------------------------------------
  
  config_modalidad <- list(
    ruido_negativos     = list("tipo_caso", 18, 200, 40, 60, 40, 40),
    ruido_sin_recurso   = list("tipo_caso", 18, 200, 40, 60, 40, 40),
    ruido_general       = list("tipo_caso", 18, 200, 40, 60, 40, 40)
  )
  
  if (i == "ruido_todo") {
    
    tabla_modalidad <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = "tipo_caso",
      modo_comunas = 18,
      titulo_primera_col = "Modalidad",
      ruta_base = "Informes/Ruido/Tipos",
      nombre_archivo = paste0("tabla_modalidad", i),
      ancho_primera = 200, ancho_prev = 40, ancho_actual = 60, ancho_dif = 40, ancho_var = 40
    )
    
    tabla_cierre <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = "cierre",
      modo_comunas = 24,
      titulo_primera_col = "Tipo de cierre",
      ruta_base = "Informes/Ruido/Tipos",
      nombre_archivo = paste0("tabla_cierre", i),
      ancho_primera = 200, ancho_prev = 40, ancho_actual = 60, ancho_dif = 40, ancho_var = 40
    )
    
  } else if (i %in% names(config_modalidad)) {
    cfg <- config_modalidad[[i]]
    
    tabla_modalidad <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = cfg[[1]],
      modo_comunas = cfg[[2]],
      titulo_primera_col = "Modalidad",
      ruta_base = "Informes/Ruido/Tipos",
      nombre_archivo = paste0("tabla_modalidad", i),
      ancho_primera = cfg[[3]], ancho_prev = cfg[[4]], ancho_actual = cfg[[5]],
      ancho_dif = cfg[[6]], ancho_var = cfg[[7]]
    )
  }
  
  #-------------------GRÁFICOS--------------------------------------#  
  
  #---------ANUAL------------#
  
  config_grafico_anual <- list(
    ruido_todo        = list(n_anios = 8, margen_superior = 1.3),
    ruido_negativos   = list(n_anios = 3, margen_superior = 1.2),
    ruido_sin_recurso = list(n_anios = 3, margen_superior = 1.4),
    ruido_general     = list(n_anios = 3, margen_superior = 1.1),
    ruido_vivienda    = list(n_anios = 2, margen_superior = 1.2),
    ruido_comercio    = list(n_anios = 2, margen_superior = 1.2),
    ruido_ep          = list(n_anios = 2, margen_superior = 1.2)
  )
  if (i %in% names(config_grafico_anual)) {
    
    cfg <- config_grafico_anual[[i]]
    
    grafico_anual(
      delito = i,
      denuncias_delito = denuncias_delito,
      casos_anio = casos_anio,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida = "Informes/Ruido/Anual",
      n_anios = cfg$n_anios,
      margen_superior = cfg$margen_superior
    )
  }
  
  #---------MES------------#
  
  config_grafico_mensual <- list(
    ruido_todo          = list(),
    ruido_negativos     = list(),
    ruido_sin_recurso   = list(),
    ruido_general       = list(),
    ruido_vivienda      = list(),
    ruido_comercio      = list(),
    ruido_ep            = list()
  )
  
  if (i %in% names(config_grafico_mensual)) {
    
    cfg <- config_grafico_mensual[[i]]
    
    grafico_mensual(
      delito = i,
      denuncias_delito = denuncias_delito,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida = "Informes/Ruido/Mensual"
    )
  }   
  
  
  
}
