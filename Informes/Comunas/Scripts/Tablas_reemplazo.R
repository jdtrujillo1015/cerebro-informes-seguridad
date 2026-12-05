denuncias_delito <- get(i)

#---------------------------------------TABLA 1:RESUMEN---------------------------------------#

tabla1 <- generar_tabla_resumen_periodos(
  denuncias_delito,
  fecha_anio_actual,
  ruta_base = "Informes/Comunas/General",
  nombre_archivo = paste0("tabla_", ifelse(i == "extorsion_comuna", "extorsion", i), "Comuna_", comunas_ciudad)
)

#---------------------------------------TABLA 2:BARRIOS---------------------------------------

tabla_comunas <- generar_tabla_anual_completa(
  denuncias_delito,
  fecha_anio_actual,
  "barrio_estimado",
  modo_comunas = 23,
  titulo_primera_col = "Barrios",
  ancho_primera = 140,
  ancho_prev = 40,
  ancho_actual = 40,
  ancho_dif = 30,
  ancho_var = 40,
  ruta_base = "Informes/Comunas/Comunas",
  nombre_archivo = paste0("tabla_comuna_", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i))
)

#---------------------------------------TABLA 3:MODALIDAD---------------------------------------

config_modalidad <- list(
  homicidios_casos        = list("grupo_caracterizacion", 2, 180, 35, 35, 40, 40),
  violencia_intrafamiliar = list("conducta", 3, 180, 35, 35, 40, 40),
  lesiones_personales     = list("modalidad", 4, 180, 35, 35, 40, 40),
  violencias_sexuales     = list("articulo", 5, 200, 40, 40, 40, 40),
  ESCNNA                  = list("articulo", 6, 180, 35, 35, 40, 40),
  extorsion_comuna        = list("modalidad", 7, 180, 35, 35, 40, 40),
  hurto_personas          = list("modalidad", 8, 180, 35, 35, 40, 40),
  hurto_carros            = list("modalidad", 9, 180, 35, 35, 40, 40),
  hurto_motos             = list("modalidad", 10, 180, 35, 35, 40, 40),
  hurto_residencias       = list("modalidad", 11, 180, 35, 35, 40, 40),
  hurto_comercio          = list("modalidad", 12, 180, 35, 35, 40, 40)
)

if (i %in% names(config_modalidad)) {
  cfg <- config_modalidad[[i]]
  tabla_modalidad <- generar_tabla_anual_completa(
    df = denuncias_delito,
    fecha_corte = fecha_anio_actual,
    primera_col = cfg[[1]],
    modo_comunas = cfg[[2]],
    titulo_primera_col = "Modalidad",
    ruta_base = "Informes/Comunas/Modalidad",
    nombre_archivo = paste0("tabla_modalidad_comuna", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i)),
    ancho_primera = cfg[[3]],
    ancho_prev = cfg[[4]],
    ancho_actual = cfg[[5]],
    ancho_dif = cfg[[6]],
    ancho_var = cfg[[7]]
  )
}

#---------------------------------------TABLA 4:ARMAS---------------------------------------

config_armas <- list(
  homicidios_casos        = list("arma_medio", 13, 150, 40, 40, 40, 40),
  violencia_intrafamiliar = list("arma_medio", 13, 150, 40, 40, 40, 40),
  lesiones_personales     = list("arma_medio", 13, 150, 40, 40, 40, 40),
  violencias_sexuales     = list("arma_medio", 13, 150, 40, 40, 40, 40),
  ESCNNA                  = list("arma_medio", 13, 150, 40, 40, 40, 40),
  hurto_personas          = list("arma_medio", 13, 150, 40, 40, 40, 40),
  hurto_carros            = list("arma_medio", 13, 150, 40, 40, 40, 40),
  hurto_motos             = list("arma_medio", 13, 150, 40, 40, 40, 40),
  hurto_residencias       = list("arma_medio", 13, 150, 40, 40, 40, 40),
  hurto_comercio          = list("arma_medio", 13, 150, 40, 40, 40, 40)
)

if (i %in% names(config_armas) && i != "extorsion") {
  cfg <- config_armas[[i]]
  tabla_armas <- generar_tabla_anual_completa(
    df = denuncias_delito,
    fecha_corte = fecha_anio_actual,
    primera_col = cfg[[1]],
    modo_comunas = cfg[[2]],
    titulo_primera_col = "Armas medio",
    ruta_base = "Informes/Comunas/Armas",
    nombre_archivo = paste0("tabla_armas_comuna", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i)),
    ancho_primera = cfg[[3]],
    ancho_prev = cfg[[4]],
    ancho_actual = cfg[[5]],
    ancho_dif = cfg[[6]],
    ancho_var = cfg[[7]]
  )
}

#---------------------------------------TABLA 5:EDAD---------------------------------------

config_edad <- list(
  homicidios_casos        = list("rango_edad", 14, 120, 60, 60, 50, 50),
  violencias_sexuales     = list("rango_edad", 17, 120, 60, 60, 50, 50),
  violencia_intrafamiliar = list("rango_edad", 17, 120, 60, 60, 50, 50),
  ESCNNA                  = list("rango_edad", 15, 120, 60, 60, 50, 50)
)

if (i %in% names(config_edad)) {
  cfg <- config_edad[[i]]
  tabla_edad <- generar_tabla_anual_completa(
    df = denuncias_delito,
    fecha_corte = fecha_anio_actual,
    primera_col = cfg[[1]],
    modo_comunas = cfg[[2]],
    titulo_primera_col = "Edad",
    ruta_base = "Informes/Comunas/General",
    nombre_archivo = paste0("edad_comuna_", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i)),
    ancho_primera = cfg[[3]],
    ancho_prev = cfg[[4]],
    ancho_actual = cfg[[5]],
    ancho_dif = cfg[[6]],
    ancho_var = cfg[[7]]
  )
}

#---------------------------------------TABLA 6:SEXO---------------------------------------

config_sexo <- list(
  homicidios_casos        = list("sexo", 16, 120, 50, 50, 50, 50),
  violencias_sexuales     = list("sexo", 16, 120, 50, 50, 50, 50),
  violencia_intrafamiliar = list("sexo", 16, 120, 50, 50, 50, 50),
  ESCNNA                  = list("sexo", 16, 120, 50, 50, 50, 50)
)

if (i %in% names(config_sexo)) {
  cfg <- config_sexo[[i]]
  tabla_sexo <- generar_tabla_anual_completa(
    df = denuncias_delito,
    fecha_corte = fecha_anio_actual,
    primera_col = cfg[[1]],
    modo_comunas = cfg[[2]],
    titulo_primera_col = "Sexo",
    ruta_base = "Informes/Comunas/General",
    nombre_archivo = paste0("sexo_comuna_", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i)),
    ancho_primera = cfg[[3]],
    ancho_prev = cfg[[4]],
    ancho_actual = cfg[[5]],
    ancho_dif = cfg[[6]],
    ancho_var = cfg[[7]]
  )
}

#---------------------------------------TABLA 7:OPERATIVIDAD---------------------------------------#

config_operatividad <- list(
  homicidios_casos        = list(1, 140, 50, 50, 35, 35),
  lesiones_personales     = list(2, 140, 50, 50, 35, 35),
  violencia_intrafamiliar = list(3, 140, 50, 50, 35, 35),
  extorsion_comuna        = list(4, 140, 50, 50, 35, 35),
  hurto_personas          = list(5, 140, 50, 50, 35, 35),
  hurto_carros            = list(6, 140, 50, 50, 35, 35),
  violencias_sexuales     = list(7, 140, 50, 50, 35, 35),
  hurto_motos             = list(8, 140, 50, 50, 35, 35),
  hurto_residencias       = list(9, 140, 50, 50, 35, 35),
  hurto_comercio          = list(10, 140, 50, 50, 35, 35),
  ESCNNA                  = list(11, 160, 55, 55, 50, 50)
)

if (i %in% names(config_operatividad)) {
  cfg <- config_operatividad[[i]]
  tabla_operativa <- generar_tabla_anual_completa_operativa(
    fecha_corte = fecha_anio_actual,
    modo = cfg[[1]],
    capturas_comunas = capturas_comunas_comuna,
    recuperaciones_carros_motos = recuperaciones_carros_motos_comuna,
    recuperaciones_celulares = recuperaciones_celulares_comuna,
    incautaciones = incautaciones_comuna,
    ancho_primera = cfg[[2]],
    ancho_prev = cfg[[3]],
    ancho_actual = cfg[[4]],
    ancho_dif = cfg[[5]],
    ancho_var = cfg[[6]],
    ruta_base = "Informes/Comunas/Operatividad",
    nombre_archivo = paste0("operatividad_comuna_", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i))
  )
}

#-------------------GRÁFICOS--------------------------------------#

#---------ANUAL------------#

config_grafico_anual <- list(
  hurto_personas          = list(n_anios = 8, col = 2),
  hurto_carros            = list(n_anios = 8, col = 3),
  hurto_motos             = list(n_anios = 8, col = 4),
  hurto_residencias       = list(n_anios = 8, col = 5),
  hurto_comercio          = list(n_anios = 8, col = 6),
  homicidios_casos        = list(n_anios = 8, col = 7),
  lesiones_personales     = list(n_anios = 8, col = 8),
  violencia_intrafamiliar = list(n_anios = 8, col = 9),
  extorsion_comuna        = list(n_anios = 8, col = 10),
  violencias_sexuales     = list(n_anios = 8, col = 11)
)

if (i %in% names(config_grafico_anual)) {
  cfg <- config_grafico_anual[[i]]
  grafico_anual(
    delito            = cfg$col,
    denuncias_delito  = denuncias_delito,
    casos_anio        = get(paste0("casos_anio_C", comunas_ciudad)),
    fecha_anio_actual = fecha_anio_actual,
    ruta_salida       = "Informes/Comunas/Anual",
    n_anios           = cfg$n_anios,
    nombre_archivo    = paste0("anual_", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i))
  )
}

#---------MES------------#

config_grafico_mensual <- list(
  homicidios_casos        = list(),
  lesiones_personales     = list(),
  violencia_intrafamiliar = list(),
  extorsion_comuna       = list(),
  hurto_personas          = list(),
  hurto_carros            = list(),
  violencias_sexuales     = list(),
  hurto_motos             = list(),
  hurto_residencias       = list(),
  hurto_comercio          = list(),
  ESCNNA                  = list()
)

if (i %in% names(config_grafico_mensual)) {
  grafico_mensual(
    delito            = i,
    denuncias_delito  = denuncias_delito,
    fecha_anio_actual = fecha_anio_actual,
    ruta_salida       = "Informes/Comunas/Mensual",
    nombre_archivo    = paste0("mensual_comuna", comunas_ciudad, "_", ifelse(i == "extorsion_comuna", "extorsion", i))
  )
}

