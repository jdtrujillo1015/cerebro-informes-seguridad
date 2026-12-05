combinacion_ds<-c("ds_general", "sivigila_df")

for (i in combinacion_ds) {
  
  denuncias_delito <- get(i)
  
  #---------------------------------------TABLA 1:RESUMEN---------------------------------------#
  
  tabla1 <- generar_tabla_resumen_periodos(
    denuncias_delito,
    fecha_anio_actual,
    ruta_base = "Informes/Violencias_sexuales/General",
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
    ruta_base = "Informes/Violencias_sexuales/Comunas",
    nombre_archivo = paste0("tabla_comunas", i)
  )

  #---------------------------------------TABLA 3:MODALIDAD---------------------------------------

  config_modalidad <- list(
    list("pais", 19, 200, 40, 60, 40, 40, "Pais de nacimiento"),
    list("violencia_sexual",  20, 200, 40, 60, 40, 40, "Naturaleza de la violencia"),
    list("identidad_genero",  21, 200, 40, 60, 40, 40, "Identidad de género"),
    list("sexo_agresor",  22, 200, 40, 60, 40, 40, "Sexo presunto agresor")
  )
  
  if (i == "sivigila_df") {
    for (cfg in config_modalidad) {
      tabla_modalidad <- generar_tabla_anual_completa(
        df                  = denuncias_delito,
        fecha_corte         = fecha_anio_actual,
        primera_col         = cfg[[1]],
        modo_comunas        = cfg[[2]],
        titulo_primera_col  = cfg[[8]],
        ruta_base           = "Informes/Violencias_sexuales/Tipos",
        nombre_archivo      = paste0("tabla_modalidad_", cfg[[1]]),
        ancho_primera       = cfg[[3]],
        ancho_prev          = cfg[[4]],
        ancho_actual        = cfg[[5]],
        ancho_dif           = cfg[[6]],
        ancho_var           = cfg[[7]]
      )
    }
  }
  
  #---------------------------------------TABLA 5:EDAD---------------------------------------
  
  config_edad <- list(
    sivigila_df = list("rango_edad", 17, 120, 60, 60, 50, 50)
  )
  
  if (i %in% names(config_edad)) {
    
    cfg <- config_edad[[i]]
    
    tabla_edad <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = cfg[[1]],
      modo_comunas = cfg[[2]],
      titulo_primera_col = "Edad",
      ruta_base = "Informes/Violencias_sexuales/General",
      nombre_archivo = paste0("tabla_edad", i),
      ancho_primera = cfg[[3]],
      ancho_prev = cfg[[4]],
      ancho_actual = cfg[[5]],
      ancho_dif = cfg[[6]],
      ancho_var = cfg[[7]]
    )
  }
  
  #---------------------------------------TABLA 6:HORARIOS---------------------------------------
  config_jornadas <- list(
    ds_general = list()
  )
  
  if (i %in% names(config_jornadas)) {
    tabla_jornadas <- generar_tabla_jornadas(
      denuncias_delito = denuncias_delito,
      fecha_corte      = fecha_anio_actual,
      ruta_base        = "Informes/Violencias_sexuales/Jornadas",
      nombre_archivo   = paste0("tabla_jornadas", i)
    )
  }
  
  #---------------------------------------TABLA 7:SEXO---------------------------------------
  
  config_sexo <- list(
    sivigila_df        = list("sexo", 16, 120, 50, 50, 50, 50)
  )
  
  if (i %in% names(config_sexo)) {
    
    cfg <- config_sexo[[i]]
    
    tabla_sexo <- generar_tabla_anual_completa(
      df = denuncias_delito,
      fecha_corte = fecha_anio_actual,
      primera_col = cfg[[1]],
      modo_comunas = cfg[[2]],
      titulo_primera_col = "Sexo",
      ruta_base = "Informes/Violencias_sexuales/General",
      nombre_archivo = paste0("tabla_sexo", i),
      ancho_primera = cfg[[3]],
      ancho_prev = cfg[[4]],
      ancho_actual = cfg[[5]],
      ancho_dif = cfg[[6]],
      ancho_var = cfg[[7]]
    )
  }
  
  #-------------------GRÁFICOS--------------------------------------#

  #---------ANUAL------------#

  config_grafico_anual <- list(
    sivigila_df = list(delito = "sivigila",    n_anios = 8),
    ds_general     = list(delito = "llamadas_ds", n_anios = 8)
  )
  
  if (i %in% names(config_grafico_anual)) {
    cfg <- config_grafico_anual[[i]]
    grafico_anual(
      delito            = cfg$delito,
      denuncias_delito  = denuncias_delito,
      casos_anio        = casos_anio,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida       = "Informes/Violencias_sexuales/Anual",
      n_anios           = cfg$n_anios
    )
  }

  #---------MES------------#

  config_grafico_mensual <- list(
    sivigila_df = list(delito = "sivigila"),
    ds_general     = list(delito = "llamadas_ds")
  )

  if (i %in% names(config_grafico_mensual)) {

    cfg <- config_grafico_mensual[[i]]

    grafico_mensual(
      delito = i,
      denuncias_delito = denuncias_delito,
      fecha_anio_actual = fecha_anio_actual,
      ruta_salida = "Informes/Violencias_sexuales/Mensual"
    )
  }
  
  #-----------MAPAS-----------------#
    
    tabla_var <- calcular_variacion_interanual(
      denuncias_delito,
      fecha_anio_actual
    )
    
    mapa <- construir_mapa_variacion(
      tabla_var, barrio, comuna, manzana
    )
    
    exportar_mapa(
      mapa,
      "Informes/Violencias_sexuales/Variacion",
      paste0("Mapa_variacion_", i)
    )
  
}
