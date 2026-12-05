#-----------CONEXIÓN BASES DE DATOS-----------
#' @export
consultar_llamadas <- function(con, fecha_inicial, fecha_final) {

  query <- glue::glue("
  WITH total_data AS (
    SELECT *
    FROM seguridad.nuse123
    WHERE fecha BETWEEN
      TIMESTAMP '{fecha_inicial} 00:00:00 UTC'
      AND
      TIMESTAMP '{fecha_final} 23:59:59 UTC'

    UNION ALL

    SELECT *
    FROM seguridad.nuse123_ds
    WHERE fecha BETWEEN
      TIMESTAMP '{fecha_inicial} 00:00:00 UTC'
      AND
      TIMESTAMP '{fecha_final} 23:59:59 UTC'
  ),
  filtered_data AS (
    SELECT *,
           ROW_NUMBER() OVER (
             PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
             ORDER BY fecha DESC
           ) AS row_num
    FROM total_data
    WHERE agencia IN ('Ponal','Nan','Policia Metropolitana del Valle de Aburra','Positron')
      AND cierre IN (
        'Positivo',
        'Positivo - despachado atendido en el sitio',
        'Positivo - ciudadano desiste de la atención',
        'Positivo - orientación o asesoría telefónica',
        'CASO POSITIVO'
      )
      AND grupo_caso IN (
        'Narcoticos','Riña','Perturbacion','Disparos',
        'Hurto calificado','Hurto entidad comercial','Hurto simple o raponazo',
        'Danos en propiedad publica','Contaminacion','Violencia sexual',
        'Desvalijadores en accion','Dificultades familiares',
        'Persona tendida en la via','Violacion de domicilio',
        'Vehiculo hurtado','Homicidio','Extorsion',
        'Nina, nino o adolescente (nna) en calle',
        'Violencia contra la mujer ambito privado'
      )
      AND tipo_caso IN (
        'Contaminacion','Escombros','Danos en propiedad publica',
        'Desvalijadores en accion','Disparos',
        'Hurto calificado con arma de fuego',
        'Hurto calificado con arma cortopunzante',
        'Hurto entidad comercial',
        'Hurto calificado con otro tipo de arma',
        'Hurto residencia',
        'Hurto calificado con violencia sobre los bienes',
        'Hurto simple o raponazo',
        'Hurto calificado en taxi',
        'Hurto calificado con arma contundente',
        'Hurto calificado',
        'Consumo de estupefacientes','Expendio de estupefacientes',
        'Grafiti','Perturbacion tranq. publica',
        'Otros temas de convivencia','Piques ilegales',
        'Quema de polvora','Riña',
        'Riña con arma blanca','Riña con arma de fuego',
        'Violencia intrafamiliar',
        'Violencia intrafamiliar conyugal',
        'Violencia intrafamiliar fraternal',
        'Narcoticos',
        'Rina','Rina con arma blanca','Rina con arma de fuego',
        'Perturbacion tranq, publica',
        'Perturbacion tranq. publica  alto volume',
        'Perturbacion tranq. publica alto volume',
        'Llamadas reportando disparos',
        'Llamadas reportando perturbación pública',
        'Llamadas reportando riñas',
        'Llamadas reportando violencia intrafamiliar',
        'Llamadas reportando narcóticos',
        'Motocicleta hurtada','Vehiculo hurtado',
        'Perturbación por ruido en vivienda o unidad residencial',
        'Perturbación por ruido en establecimiento',
        'Perturbación por ruido en espacio público',
        'Homicidio','Extorsion',
        'Vehiculo taxi hurtado','Bicicleta hurtada',
        'Motocicleta hurtada por halado',
        'Motocicleta hurtada por atraco a mano armada',
        'Vehiculo taxi hurtado por atraco a mano armada',
        'Vehiculo hurtado por halado',
        'Vehiculo hurtado por atraco a mano armada',
        'Bicicleta hurtada por halado',
        'Bicicleta hurtada por atraco a mano armada',
        'Vehiculo hurtado por medio de engaño',
        'Vehiculo taxi hurtado por halado',
        'Motocicleta hurtada por medio de engaño',
        'Vehiculo taxi hurtado por medio de engaño',
        'Bicicleta hurtada por medio de engaño',
        'Explotación sexual de niños. niñas y adolescentes -escnna',
        'Violencia sexual','Abuso sexual','Acceso carnal violento',
        'Acoso sexual','Actos sexuales violentos',
        'Asesoria para casos de violacion',
        'Constrenimiento a la prostitucion',
        'Induccion a la prostitucion',
        'Trata de personas'
      )
  )
  SELECT *
  FROM filtered_data
  WHERE row_num = 1
  ORDER BY fecha ASC
  ")

  llamadas_completo <- DBI::dbGetQuery(con, query)

  return(llamadas_completo)
}

#-------CONSULTA LLAMADAS COMENTARIOS-------#


#' @export
consultar_ctp <- function(con, fecha_inicial = "2019-01-01", fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.ingreso_ctp
    WHERE fecha <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_homicidios <- function(con, fecha_inicial, fecha_final) {
  
  cols_comunes <- "
        barrio_hecho, barrio_levantamiento, caracterizacion, centro_asistencial,
        codigo_barrio_hecho, codigo_barrio_levantamiento, codigo_comuna_hecho,
        codigo_comuna_levantamiento, comuna_hecho, comuna_levantamiento, conducta,
        creador, created_on, departamento_hecho, departamento_levantamiento,
        descartado, descripcion_mesa, desmembrado, detencion, direccion_hecho,
        direccion_levantamiento, direccion_residencia, edad, embolsado, estado_civil,
        fecha_deceso, fecha_hallazgo, fecha_hecho, feminicidio, grupo_caracterizacion,
        grupo_feminicidio, homicidio_dbj, lugar_hecho, lugar_levantamiento, modalidad,
        municipio_hecho, municipio_levantamiento, municipio_residencia, nivel_academico,
        ocupacion, orientacion_sexual, punto_hecho, punto_levantamiento, punto_plano_hecho,
        punto_plano_levantamiento, punto_plano_residencia, punto_residencia, sicariato,
        updated_on, validacion_geografica"
  
  query <- glue::glue("
    SELECT *
    FROM (
      SELECT
        {cols_comunes},
        sexo,
        identidad_genero,
        pais,
        descripcion_larga,
        relato_corto,
        nombre_completo,
        CASE WHEN lower(grupo_especial) LIKE '%de calle%' THEN 'Si' ELSE 'No' END AS habitante_de_calle,
        nombre_grupo_armado
      FROM homicidio H
      LEFT JOIN (
        SELECT id_persona, sexo, pais, nombre_completo FROM persona
      ) ON H.id_victima = id_persona
      LEFT JOIN (
        SELECT CAST(id_noticia AS BIGINT) AS id_noticia_n, descripcion_larga, relato_corto
        FROM noticia
      ) N ON H.id_noticia = N.id_noticia_n
      WHERE H.fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
        AND H.fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      UNION
      SELECT
        {cols_comunes},
        sexo,
        sexo AS identidad_genero,
        pais,
        descripcion_larga,
        relato_corto,
        nombre_completo,
        CAST(habitante_de_calle AS VARCHAR) AS habitante_de_calle,
        NULL AS nombre_grupo_armado
      FROM homicidio_hades H2
      WHERE H2.fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
        AND H2.fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
    )
    WHERE
      (municipio_hecho = 'Medellín' OR municipio_hecho = 'MEDELLÍN')
      AND conducta = 'Homicidio'
      AND descartado = FALSE
      AND homicidio_dbj = FALSE
      AND grupo_caracterizacion <> 'En procedimiento de la fuerza pública'
  ")
  
  DBI::dbGetQuery(con, query)
}


#' @export
consultar_hurtos <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM hurtos
    WHERE fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND caso = 1
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_medidas <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM aseco
    WHERE fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_lesiones <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.lesiones_personales
    WHERE fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_extorsion <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.extorsion
    WHERE fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_vif <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.vif
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_delitos_sexuales <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.delito_sexual_rds
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_capturas <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.capturas
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_recuperaciones_carros_motos <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.rec_auto
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_recuperaciones_celulares <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.rec_mercancia
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND conducta = 'Recuperación de celular'
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_incautaciones <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.inc_arma
    WHERE fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hecho <= CAST('{fecha_final} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_sivigila <- function(con, fecha_inicial, fecha_final) {
  query <- glue::glue("
    SELECT *
    FROM seguridad.violencia_genero
    WHERE fecha_hecho <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
      AND fecha_hecho >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
  ")
  DBI::dbGetQuery(con, query)
}

#' @export
consultar_ruido <- function(con, fecha_inicial, fecha_final) {

  query <- glue::glue("
  WITH total_data AS (
    SELECT *
    FROM seguridad.nuse123
    WHERE fecha BETWEEN
      TIMESTAMP '{fecha_inicial} 00:00:00 UTC'
      AND
      TIMESTAMP '{fecha_final} 23:59:59 UTC'

    UNION ALL

    SELECT *
    FROM seguridad.nuse123_ds
    WHERE fecha BETWEEN
      TIMESTAMP '{fecha_inicial} 00:00:00 UTC'
      AND
      TIMESTAMP '{fecha_final} 23:59:59 UTC'
  ),
  filtered_data AS (
    SELECT *,
      ROW_NUMBER() OVER (
        PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
        ORDER BY fecha DESC
      ) AS row_num
    FROM total_data
    WHERE agencia IN ('Ponal','Nan','Policia Metropolitana del Valle de Aburra','Positron')
      AND grupo_caso = 'Perturbacion'
      AND tipo_caso IN (
        'Perturbacion tranq. publica',
        'Perturbacion tranq, publica',
        'Perturbacion tranq. publica  alto volume',
        'Perturbacion tranq. publica alto volume',
        'Llamadas reportando perturbación pública',
        'Perturbación por ruido en vivienda o unidad residencial',
        'Perturbación por ruido en establecimiento',
        'Perturbación por ruido en espacio público'
      )
  )
  SELECT *
  FROM filtered_data
  WHERE row_num = 1
  ORDER BY fecha ASC
  ")

  DBI::dbGetQuery(con, query)
}


consultar_atlas_operativo <- function(con, fecha_inicial, fecha_final) {
  
  query <- glue::glue("
    SELECT *
    FROM seguridad.atlas_rol_operativo
    WHERE fecha_hora_reporte >= CAST('{fecha_inicial} 00:00:00 UTC' AS TIMESTAMP)
      AND fecha_hora_reporte <= CAST('{fecha_final} 23:59:59 UTC' AS TIMESTAMP)
  ")
  
  DBI::dbGetQuery(con, query)
}


patron_nombre <- "\\b(([A-ZÁÉÍÓÚÑ][a-záéíóúñ]+|[A-ZÁÉÍÓÚÑ]{2,})(\\s([A-ZÁÉÍÓÚÑ][a-záéíóúñ]+|[A-ZÁÉÍÓÚÑ]{2,})){1,5})[,\\s]+((CC|CE|TI)[.\\s']?\\d{1,3}([.'\\s]?\\d{2,4}){1,3}|INDOCUMENTADO|INDOCUMENTADA|Indocumentado|Indocumentada|indocumentado|indocumentada)\\b"

finalizador <- c("MY.","TE.","IJ.","IT.","PT.","SI.","CT.",
                 " AG.","SV.","ST.")


get_casos_anio <- function(con, comunas = NULL) {

  todas_las_comunas <- c("01","02","03","04","05","06","07","08","09","10",
                         "11","12","13","14","15","16","50","60","70","80","90")

  comunas_a_procesar <- if (identical(comunas, "all")) todas_las_comunas else comunas

  consultas_medellin <- list(
    hurto_personas = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a persona'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_carros = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto de carro'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_motos = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto de moto'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_residencias = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a residencia'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_comercio = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a establecimiento comercial'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_celular = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto de celular cantidad'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    homicidios = "
      SELECT EXTRACT(YEAR FROM h.fecha_hecho) AS anio, COUNT(*) AS total
      FROM homicidio h
      LEFT JOIN persona p ON h.id_victima = p.id_persona
      WHERE h.fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND h.municipio_hecho = 'Medellín'
        AND h.conducta = 'Homicidio'
        AND h.descartado = FALSE
        AND homicidio_dbj = FALSE
        AND grupo_caracterizacion <> 'En procedimiento de la fuerza pública'
      GROUP BY EXTRACT(YEAR FROM h.fecha_hecho)
      ORDER BY anio
    ",
    lesiones = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.lesiones_personales
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    violencia_intrafamiliar = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, COUNT(*) AS total
      FROM seguridad.vif
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    extorsion = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.extorsion
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    Llamadas_ruido_general = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre IN (
            'Positivo',
            'Positivo - despachado atendido en el sitio',
            'Positivo - ciudadano desiste de la atención',
            'Positivo - orientación o asesoría telefónica',
            'CASO POSITIVO'
          )
          AND tipo_caso IN (
            'Perturbacion tranq. publica',
            'Perturbacion tranq, publica',
            'Perturbacion tranq. publica  alto volume',
            'Perturbacion tranq. publica alto volume',
            'Llamadas reportando perturbación pública',
            'Perturbación por ruido en vivienda o unidad residencial',
            'Perturbación por ruido en establecimiento',
            'Perturbación por ruido en espacio público'
          )
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    delitos_sexuales = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.delito_sexual_rds
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    escnna = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.delito_sexual_rds
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND articulo IN (
          '219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con personas menores de 18 años',
          '218. Pornografía con personas menores de 18 años',
          '217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad',
          '213a. Proxenetismo con menor de edad',
          '213. Inducción a la prostitución',
          '214. Constreñimiento a la prostitución',
          '217. Estimulo a la prostitución de menores'
        )
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
      ORDER BY anio
    ",
    sivigila = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, COUNT(*) AS total
      FROM seguridad.violencia_genero
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND violencia_no_sexual = 'Sin dato'
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    llamadas_ds = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND cierre IN (
            'Positivo',
            'Positivo - despachado atendido en el sitio',
            'Positivo - ciudadano desiste de la atención',
            'Positivo - orientación o asesoría telefónica',
            'CASO POSITIVO'
          )
          AND tipo_caso IN (
            'Abuso sexual','Acceso carnal violento','Acoso sexual','Actos sexuales',
            'Actos sexuales violentos','Asesoria para casos de violacion',
            'Explotación sexual de niños, niñas y adolescentes -escnna',
            'Induccion a la prostitucion','Otras formas de trata de personas',
            'Trata de personas','Violencia sexual','Violencia sexual trata de personas',
            'Violencia sexual abuso sexual'
          )
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_ruido_todo = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND (grupo_caso = 'Perturbacion' OR grupo_caso IS NULL OR grupo_caso = '')
          AND tipo_caso IN (
            'Perturbacion tranq. publica','Perturbacion tranq, publica',
            'Perturbacion tranq. publica  alto volumen','Perturbacion tranq. publica alto volumen',
            'Llamadas reportando perturbación pública',
            'Perturbación por ruido en vivienda o unidad residencial',
            'Perturbación por ruido en establecimiento',
            'Perturbación por ruido en espacio público'
          )
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_ruido_negativos = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre IN (
            'Caso negativo','Negativo - falsa alarma',
            'Negativo - no se encuentra la dirección registrada',
            'Negativo - no se logra contacto con el reportante'
          )
          AND tipo_caso IN (
            'Perturbacion tranq. publica','Perturbacion tranq, publica',
            'Perturbacion tranq. publica  alto volume','Perturbacion tranq. publica alto volume',
            'Llamadas reportando perturbación pública',
            'Perturbación por ruido en vivienda o unidad residencial',
            'Perturbación por ruido en establecimiento',
            'Perturbación por ruido en espacio público'
          )
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_ruido_sin_recurso = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre = 'Sin recurso disponible'
          AND tipo_caso IN (
            'Perturbacion tranq. publica','Perturbacion tranq, publica',
            'Perturbacion tranq. publica  alto volume','Perturbacion tranq. publica alto volume',
            'Llamadas reportando perturbación pública',
            'Perturbación por ruido en vivienda o unidad residencial',
            'Perturbación por ruido en establecimiento',
            'Perturbación por ruido en espacio público'
          )
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_hogares = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre IN (
            'Positivo','Positivo - despachado atendido en el sitio',
            'Positivo - ciudadano desiste de la atención',
            'Positivo - orientación o asesoría telefónica','CASO POSITIVO'
          )
          AND tipo_caso = 'Perturbación por ruido en vivienda o unidad residencial'
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_ep = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre IN (
            'Positivo','Positivo - despachado atendido en el sitio',
            'Positivo - ciudadano desiste de la atención',
            'Positivo - orientación o asesoría telefónica','CASO POSITIVO'
          )
          AND tipo_caso = 'Perturbación por ruido en espacio público'
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    Llamadas_comercio = "
      WITH total_data AS (
        SELECT * FROM seguridad.nuse123
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
        UNION ALL
        SELECT * FROM seguridad.nuse123_ds
        WHERE fecha >= CAST('2025-01-01 00:00:00 UTC' AS TIMESTAMP)
      ),
      filtered_data AS (
        SELECT *,
          ROW_NUMBER() OVER (
            PARTITION BY codigo_llamada, tipo_caso, CAST(fecha AS DATE)
            ORDER BY fecha DESC
          ) AS row_num
        FROM total_data
        WHERE agencia IN ('Ponal','Nan', 'Policia Metropolitana del Valle de Aburra', 'Positron')
          AND grupo_caso = 'Perturbacion'
          AND cierre IN (
            'Positivo','Positivo - despachado atendido en el sitio',
            'Positivo - ciudadano desiste de la atención',
            'Positivo - orientación o asesoría telefónica','CASO POSITIVO'
          )
          AND tipo_caso = 'Perturbación por ruido en establecimiento'
      )
      SELECT EXTRACT(YEAR FROM fecha) AS anio, COUNT(*) AS total
      FROM filtered_data
      WHERE row_num = 1
      GROUP BY EXTRACT(YEAR FROM fecha)
      ORDER BY anio
    ",
    hurto_atraco = "
  SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
  FROM seguridad.hurtos
  WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
    AND caso = 1
    AND conducta = 'Hurto a persona'
    AND modalidad = 'Atraco'
  GROUP BY EXTRACT(YEAR FROM fecha_hecho)
  "
    
  )

  consultas_comuna <- list(
    hurto_personas = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a persona'
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_carros = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto de carro'
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_motos = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto de moto'
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_residencias = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a residencia'
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_comercio = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.hurtos
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND caso = 1
        AND conducta = 'Hurto a establecimiento comercial'
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    homicidios = "
      SELECT EXTRACT(YEAR FROM h.fecha_hecho) AS anio, COUNT(*) AS total
      FROM homicidio h
      LEFT JOIN persona p ON h.id_victima = p.id_persona
      WHERE h.fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND h.municipio_hecho = 'Medellín'
        AND h.conducta = 'Homicidio'
        AND h.descartado = FALSE
        AND homicidio_dbj = FALSE
        AND grupo_caracterizacion <> 'En procedimiento de la fuerza pública'
        AND h.codigo_comuna_hecho = '{comuna}'
      GROUP BY EXTRACT(YEAR FROM h.fecha_hecho)
      ORDER BY anio
    ",
    lesiones = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.lesiones_personales
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    violencia_intrafamiliar = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, COUNT(*) AS total
      FROM seguridad.vif
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND TRY_CAST(codigo_comuna_hecho AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    extorsion = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.extorsion
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    delitos_sexuales = "
      SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
      FROM seguridad.delito_sexual_rds
      WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
        AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
      GROUP BY EXTRACT(YEAR FROM fecha_hecho)
    ",
    hurto_atraco = "
  SELECT EXTRACT(YEAR FROM fecha_hecho) AS anio, SUM(cantidad) AS total
  FROM seguridad.hurtos
  WHERE fecha_hecho >= CAST('2019-01-01 00:00:00 UTC' AS TIMESTAMP)
    AND caso = 1
    AND conducta = 'Hurto a persona'
    AND modalidad = 'Atraco'
    AND TRY_CAST(codigo_comuna_estimada AS INT) = {as.integer(comuna)}
  GROUP BY EXTRACT(YEAR FROM fecha_hecho)
"
  )

  procesar <- function(consultas, comuna = NULL) {
    qs <- if (!is.null(comuna)) {
      consultas %>% map(~ glue::glue(.x, .open = "{", .close = "}"))
    } else {
      consultas
    }
    qs %>%
      imap(~ dbGetQuery(con, .x) %>% rename(!!.y := total)) %>%
      reduce(full_join, by = "anio") %>%
      arrange(anio) %>%
      filter(anio != lubridate::year(Sys.Date())) %>%
      mutate(across(-anio, ~ tidyr::replace_na(as.numeric(.x), 0)))
    
  }
  
  medellin <- procesar(consultas_medellin) %>%
    mutate(
      Llamadas_ruido_general = case_when(
        anio == 2019 ~ 72577,
        anio == 2020 ~ 107699,
        TRUE ~ Llamadas_ruido_general
      ),
      llamadas_ds = case_when(
        anio == 2019 ~ 480,
        TRUE ~ llamadas_ds
      )
      # ,
      # Llamadas_ruido_negativos = case_when(
      #   anio == 2021 ~ as.integer64(14446),
      #   anio == 2022 ~ as.integer64(11367),
      #   anio == 2023 ~ as.integer64(11656),
      #   TRUE ~ Llamadas_ruido_negativos
      # ),
      # Llamadas_ruido_sin_recurso = case_when(
      #   anio == 2021 ~ as.integer64(61864),
      #   anio == 2022 ~ as.integer64(25678),
      #   anio == 2023 ~ as.integer64(9085),
      #   TRUE ~ Llamadas_ruido_sin_recurso
      # )
    )
  
  if (is.null(comunas_a_procesar)) return(medellin)
  
  por_comuna <- comunas_a_procesar %>%
    set_names() %>%
    map(~ procesar(consultas_comuna, comuna = .x))
  
  c(list(medellin = medellin), por_comuna)
}


#-----------AJUSTE FECHAS-----------
#' @export
generar_corte <- function(fecha_final,
                                  path_texto = "fecha_texto.tex",
                                  path_corte = "fecha_corte.tex") {

  fecha_final <- as.Date(fecha_final)

  semana_corte <- as.integer(strftime(fecha_final, "%V"))

  old_loc <- Sys.getlocale("LC_TIME")
  Sys.setlocale("LC_TIME", "Spanish")
  on.exit(Sys.setlocale("LC_TIME", old_loc), add = TRUE)

  fecha_formateada <- format(fecha_final, "%d de %B de %Y")
  writeLines(
    paste0("\\newcommand{\\fechatexto}{", fecha_formateada, "}"),
    path_texto
  )

  fecha_formateada_ddmmaa <- format(fecha_final, "%d/%m/%Y")
  writeLines(
    paste0("\\newcommand{\\fechaconsulta}{", fecha_formateada_ddmmaa, "}"),
    path_corte
  )

  return(list(
    fecha_anio_actual = fecha_final,
    semana_corte = semana_corte
  ))
}


#-----------PREPARACIÓN DE BASES-----------
#' @export
ajustar_homicidios <- function(homicidios) {
  homicidios_ajustada <- homicidios %>%
    dplyr::mutate(
      cantidad = 1,
      anio_hecho = lubridate::year(fecha_hecho),
      rango_edad = dplyr::case_when(
        edad >= 0  & edad <= 5   ~ "0-5",
        edad >= 6  & edad <= 11  ~ "6-11",
        edad >= 12 & edad <= 13  ~ "12-13",
        edad >= 14 & edad <= 17  ~ "14-17",
        edad >= 18 & edad <= 24  ~ "18-24",
        edad >= 25 & edad <= 28  ~ "25-28",
        edad >= 29 & edad <= 32  ~ "29-32",
        edad >= 33 & edad <= 38  ~ "33-38",
        edad >= 39 & edad <= 45  ~ "39-45",
        edad >= 46 & edad <= 52  ~ "46-52",
        edad >= 53 & edad <= 59  ~ "53-59",
        edad >= 60 & edad <= 66  ~ "60-66",
        edad >= 67               ~ "Mayor de 67",
        TRUE ~ NA_character_
      ),
      jornada = dplyr::case_when(
        lubridate::hour(fecha_hecho) >= 0  & lubridate::hour(fecha_hecho) < 6  ~ "Madrugada",
        lubridate::hour(fecha_hecho) >= 6  & lubridate::hour(fecha_hecho) < 12 ~ "Mañana",
        lubridate::hour(fecha_hecho) >= 12 & lubridate::hour(fecha_hecho) < 18 ~ "Tarde",
        lubridate::hour(fecha_hecho) >= 18 & lubridate::hour(fecha_hecho) <= 23 ~ "Noche",
        TRUE ~ "Sin dato"
      )
    ) %>%
    dplyr::rename(anio = anio_hecho) %>%
    dplyr::mutate(geo_coords = gsub("POINT \\(|\\)", "", punto_hecho)) %>%
    tidyr::separate(geo_coords, into = c("geo_lon", "geo_lat"), sep = " ") %>%
    dplyr::mutate(
      geo_lon = as.numeric(geo_lon),
      geo_lat = as.numeric(geo_lat)
    ) %>%
    dplyr::mutate(codigo_comuna_hecho = sub("^0", "", codigo_comuna_hecho)) %>%
    dplyr::rename(codigo_comuna_estimada = codigo_comuna_hecho) %>%
    dplyr::mutate(
      arma_medio = dplyr::case_when(
        modalidad == "Arma de fuego" ~ "Arma de fuego",
        modalidad == "Ahorcamiento o estrangulamiento" ~ "No",
        modalidad %in% c("Cortopunzante", "Arma blanca") ~ "Arma cortopunzante",  # "Arma blanca": etiqueta nueva desde mayo-2026
        modalidad == "Tóxico o agente químico" ~ "Escopolamina",
        modalidad == "Contundente" ~ "Objeto contundente",
        modalidad == "Sin dato" ~ "Sin dato",
        TRUE ~ "Otras"
      )
    ) %>%
    dplyr::rename(codigo_barrio_estimado = codigo_barrio_hecho) %>%
    dplyr::mutate(barrio_estimado = barrio_hecho)
  return(homicidios_ajustada)
}

#' @export
ajustar_eventos_llamadas <- function(df, fecha_anio_actual) {
  df %>%
    dplyr::mutate(
      cantidad = 1,
      anio = as.integer(format(as.Date(fecha), "%Y")),
      geo_lon = stringr::str_replace(stringr::str_sub(punto_geografico, 8, 27), "\\.", ",") %>% dplyr::na_if("-1,0000000000000000 "),
      geo_lat = stringr::str_replace(stringr::str_sub(punto_geografico, 29, 46), "\\.", ",") %>% dplyr::na_if("1,0000000000000000"),
      ultima_semana = as.Date(fecha) >= (as.Date(fecha_anio_actual) - 7) & as.Date(fecha) <= as.Date(fecha_anio_actual),
      mes= month(fecha),
      hora = lubridate::hour(fecha),
      jornada = dplyr::case_when(
        hora >= 0 & hora < 6  ~ "Madrugada",
        hora >= 6 & hora < 12 ~ "Mañana",
        hora >= 12 & hora < 18 ~ "Tarde",
        hora >= 18 ~ "Noche"
      ),
      codigo_comuna = stringr::str_remove(codigo_comuna, "\\.0$"),
      dia_semana = enc2utf8(weekdays(as.Date(fecha))),
      codigo_estacion_shape = dplyr::case_when(
        estacion == "Villa Hermosa" ~ "villahermosa",
        estacion == "Buenos Aires" ~ "buenosaires",
        estacion == "Laureles" ~ "laureles",
        estacion == "Doce de Octubre" ~ "docedeoctubre",
        estacion == "Poblado" ~ "poblado",
        estacion == "Belen" ~ "belen",
        estacion == "Candelaria" ~ "lacandelaria",
        estacion == "San Javier" ~ "sanjavier",
        estacion == "Aranjuez" ~ "aranjuez",
        estacion == "S.a Prado" ~ "sanantoniodeprado",
        estacion == "Castilla" ~ "castilla",
        estacion == "Popular" ~ "popular",
        estacion == "Manrique" ~ "manrique",
        estacion == "Santa Cruz" ~ "santacruz"
      ),
      cuadrante_codigo = stringr::str_sub(cuadrante, -2, -1),
      barrio_estimado = barrio
    ) %>%
    dplyr::mutate(
      dia_semana = stringr::str_replace_all(
        dia_semana,
        c("s�bado" = "sábado", "mi�rcoles" = "miércoles")
      )
    )%>%
    rename(codigo_barrio_estimado = codigo_barrio,
           codigo_comuna_estimada = codigo_comuna,
           fecha_hecho = fecha)
}

#' @export
ajustar_ctp <- function(ctp) {
  ctp %>%
    dplyr::mutate(
      cantidad = 1,
      fecha = as.Date(fecha),
      fc_actualizacion = as.Date(fc_actualizacion)
    ) %>%
    dplyr::rename(identificacion = numero_identificacion)
}

#' @export
ajustar_vif <- function(vif) {
  vif %>%
    dplyr::rename(codigo_comuna_estimada = codigo_comuna_sisc) %>%
    dplyr::mutate(
      arma_medio = dplyr::case_when(
        arma_medio == "Arma de fuego" ~ "Arma de fuego",
        arma_medio == "Arma cortopunzante" ~ "Arma cortopunzante",
        arma_medio == "Objeto contundente" ~ "Objeto contundente",
        arma_medio == "Sin dato" ~ "Sin dato",
        TRUE ~ "Otras"
      ),
      barrio_estimado = barrio_hecho,
      cantidad = 1
    ) %>%
    dplyr::rename(codigo_barrio_estimado = codigo_barrio_sisc)
}

#' @export
ajustar_medidas <- function(medidas, barrio) {
  medidas %>%
    dplyr::mutate(
      cantidad = 1,
      anio     = lubridate::year(fecha_hecho),
      mes      = lubridate::month(fecha_hecho),
      plana_x  = as.numeric(gsub(",", ".", plana_x)),
      plana_y  = as.numeric(gsub(",", ".", plana_y))
    ) %>%
    dplyr::filter(!is.na(plana_x), !is.na(plana_y)) %>%
    sf::st_as_sf(coords = c("plana_x", "plana_y"), crs = sf::st_crs(barrio)) %>%
    sf::st_join(
      barrio %>%
        sf::st_transform(sf::st_crs(barrio)) %>%
        dplyr::select(CODIGO, LIMITECOMU),
      join = sf::st_intersects
    ) %>%
    dplyr::rename(
      codigo_barrio_estimado = CODIGO,
      codigo_comuna_estimada = LIMITECOMU
    ) %>%
    dplyr::mutate(
      codigo_comuna_estimada = as.character(as.integer(codigo_comuna_estimada))
    ) %>%
    sf::st_drop_geometry()
}


#' @export
ajustar_comuna <- function(comuna) {
  comuna %>%
    dplyr::mutate(codigo_comuna_estimada = as.character(CODIGO))
}

#' @export
ajustar_barrio <- function(barrio) {
  barrio %>%
    dplyr::mutate(codigo_comuna_estimada = sub("^0", "", LIMITECOMU))
}

#' @export
ajustar_manzana <- function(manzana) {
  manzana %>%
    dplyr::mutate(codigo_comuna_estimada = sub("^0", "", CODIGO_COM))
}

#' @export
ajustar_capturas <- function(capturas_comunas) {
  capturas_comunas %>%
    dplyr::rename(cantidad = num_cantidad)
}

#' @export
ajustar_recuperaciones_carros_motos <- function(recuperaciones_carros_motos) {
  recuperaciones_carros_motos %>%
    dplyr::rename(cantidad = num_cantidad)
}

#' @export
ajustar_recuperaciones_celulares <- function(recuperaciones_celulares) {
  recuperaciones_celulares %>%
    dplyr::rename(cantidad = num_cantidad)
}

#' @export
ajustar_incautaciones <- function(incautaciones) {
  incautaciones %>%
    dplyr::rename(cantidad = num_cantidad) %>%
    dplyr::filter(conducta == "Incautación arma de fuego")
}

#' @export
ajustar_sivigila_vs <- function(SIVIGILA) {
  sivigila_vs <- SIVIGILA %>%
    dplyr::filter(violencia_no_sexual == "Sin dato") %>%
    dplyr::mutate(cantidad = 1) %>%
    dplyr::rename(fecha = fecha_hecho,
                  codigo_comuna_estimada = codigo_comuna_hecho)

  sivigila_vs$cd_nacionalidad <- as.numeric(gsub("\\.0$", "", sivigila_vs$cd_nacionalidad))

  sivigila_vs$pais <- countrycode::countrycode(
    sivigila_vs$cd_nacionalidad,
    origin = "iso3n",
    destination = "cldr.short.es"
  )

  return(sivigila_vs)
}

#' @export
ajustar_atlas_operativo <- function(atlas_operativo, barrio_shape, comuna_shape, cuadrantes_shape) {
  
  # 1. Parsear fechas y campos de texto
  df <- atlas_operativo %>%
    dplyr::mutate(
      fecha_actividad    = as.Date(as.POSIXct(fecha_actividad,    origin = "1970-01-01")),
      fecha_creacion     = as.Date(as.POSIXct(fecha_creacion,     origin = "1970-01-01")),
      fecha_hora_reporte = as.POSIXct(fecha_hora_reporte,         origin = "1970-01-01"),
      anio               = lubridate::year(fecha_actividad),
      cantidad           = 1L
    ) %>%
    # 2. Renombres para homologar con el resto de bases
    dplyr::rename(
      descripcion       = descripcion_reporte,
      tipo_intervencion = tipo_actividad,
      subtipo           = subtipo_actividad,
      entidades         = entidades_articuladas,
      geo_lat           = latitud,
      geo_lon           = longitud
    ) %>%
    dplyr::mutate(
      actividad = dplyr::case_when(
        tipo_intervencion == "Intervención"  & subtipo == "Establecimientos"                               ~ "Intervención a establecimientos",
        tipo_intervencion == "Plan"          & subtipo == "Prevención contra el hurto"                     ~ "Plan prevención hurto",
        tipo_intervencion == "Puesto de control"                                                           ~ "Puesto de control",
        tipo_intervencion == "Desmonte de cambuches y recolección de basuras"                              ~ "Desmonte de cambuches",
        tipo_intervencion == "Intervención"  & subtipo == "Especial"                                       ~ "Intervención especial",
        tipo_intervencion == "Plan"          & subtipo == "Parques"                                        ~ "Plan en parques",
        tipo_intervencion == "Intervención"  & subtipo %in% c("Interistitucional","Interinstitucional")    ~ "Intervención interinstitucional",
        tipo_intervencion == "Recorrido"     & subtipo == "Barrial"                                        ~ "Recorrido barrial",
        tipo_intervencion == "Operativo"     & subtipo == "Especial"                                       ~ "Operativo especial",
        tipo_intervencion == "Acción integral"                                                             ~ "Acción integral",
        tipo_intervencion == "Estupefacientes"                                                             ~ "Operativo estupefacientes",
        tipo_intervencion == "Verificación de queja"                                                       ~ "Verificación de queja",
        tipo_intervencion == "Operativo"     & subtipo == "Microterritorial"                               ~ "Operativo microterritorial",
        tipo_intervencion == "Comando situacional"                                                         ~ "Comando situacional",
        tipo_intervencion == "Plan"          & subtipo == "Piques ilegales"                                ~ "Plan piques ilegales",
        tipo_intervencion == "Plan"          & subtipo == "Entornos escolares"                             ~ "Plan entornos escolares",
        tipo_intervencion == "Plan"          & subtipo == "Chatarrerías"                                   ~ "Plan chatarrerías",
        tipo_intervencion == "Movilidad"     & subtipo == "Control estacionamiento"                        ~ "Control de estacionamiento",
        tipo_intervencion == "Loteo ilegal"  & subtipo == "Construcciónes ilegales"                        ~ "Loteo ilegal – construcciones",
        tipo_intervencion == "Loteo ilegal"  & subtipo == "Informe técnico y acciones preventivas"         ~ "Loteo ilegal – informe técnico",
        tipo_intervencion == "Evento ciudad" & subtipo == "Alumbrado"                                      ~ "Evento ciudad – alumbrado",
        tipo_intervencion == "Ruido"         & subtipo == "Medición de ruido"                              ~ "Medición de ruido",
        TRUE                                                                                               ~ "Otras"
      )
    )%>%
    # 3. Parsear JSON de problematicas como lista
    dplyr::mutate(
      problematicas_lista = purrr::map(problematicas, function(x) {
        tryCatch({
          parsed <- jsonlite::fromJSON(x)
          if (is.character(parsed)) {
            parsed
          } else if (is.list(parsed) && !is.null(parsed$problematicas)) {
            parsed$problematicas
          } else {
            unlist(parsed)
          }
        }, error = function(e) NA_character_)
      })
    )
  
  # 4. Convertir a sf
  df_sf <- df %>%
    dplyr::filter(!is.na(geo_lat) & !is.na(geo_lon)) %>%
    sf::st_as_sf(coords = c("geo_lon", "geo_lat"), crs = 4326, remove = FALSE)
  
  # 5. Join espacial con barrio
  barrio_join <- barrio_shape %>%
    sf::st_transform(4326) %>%
    dplyr::select(
      codigo_barrio_estimado = CODIGO,
      barrio_estimado        = NOMBRE
    )
  
  df_sf <- df_sf %>%
    sf::st_join(barrio_join, join = sf::st_within, left = TRUE)
  
  # 6. Join espacial con comuna
  comuna_join <- comuna_shape %>%
    sf::st_transform(4326) %>%
    dplyr::select(
      codigo_comuna_estimada = CODIGO,
      comuna_nombre          = NOMBRE
    ) %>%
    dplyr::mutate(
      codigo_comuna_estimada = as.character(sub("^0", "", codigo_comuna_estimada))
    )
  
  df_sf <- df_sf %>%
    sf::st_join(comuna_join, join = sf::st_within, left = TRUE)
  
  # 7. Join espacial con cuadrantes para obtener estación y distrito
  cuadrantes_join <- cuadrantes %>%
    sf::st_transform(4326) %>%
    dplyr::select(estacion = ESTACIO) %>%
    dplyr::mutate(
      distrito = dplyr::case_when(
        estacion %in% c("ARANJUEZ", "MANRIQUE", "POPULAR")                          ~ "D1",
        estacion %in% c("CASTILLA", "DOCE DE OCTUBRE")                              ~ "D2",
        estacion %in% c("LA CANDELARIA", "BUENOS AIRES","VILLA HERMOSA")           ~ "D3",
        estacion %in% c("LAURELES", "SAN JAVIER")                                   ~ "D4",
        estacion %in% c("POBLADO", "BELEN", "SAN ANTONIO DE PRADO", "ALTAVISTA")    ~ "D5",
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::filter(!is.na(distrito)) %>%
    dplyr::group_by(distrito) %>%
    dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
    sf::st_as_sf()
  
  df_sf <- df_sf %>%
    sf::st_join(cuadrantes_join, join = sf::st_within, left = TRUE)
  
  # 8. Quitar geometría y devolver data.frame plano
  resultado <- df_sf %>%
    sf::st_drop_geometry()
  
  return(resultado)
}

#-----------DICCIONARIO-----------

delitos_sexuales_articulos <- c(
  "138A. Acceso carnal abusivo en persona protegida menor de catorce años",
  "139. Actos sexuales violentos en persona protegida",
  "139A. Actos sexuales con persona protegida menor de catorce años",
  "205. Acceso carnal violento",
  "206. Acto sexual violento",
  "207. Acceso carnal o acto sexual en persona puesta en incapacidad de resistir",
  "208. Acceso carnal abusivo con menor de catorce años",
  "209. Actos sexuales con menor de catorce años",
  "210a. Acoso sexual",
  "210. Acceso carnal o acto sexual abusivos con incapaz de resistir",
  "211. Acceso carnal abusivo con menor de 14 años (circunstancias agravación)",
  "211. Acceso carnal o acto sexual abusivo con incapaz de resistir (circunstancias agravación)",
  "211. Acceso carnal o acto sexual en persona puesta en incapacidad de resistir  (circunstancias agravación)",
  "211. Acceso carnal violento (circunstancias agravación)",
  "211. Acto sexual violento (circunstancias de agravación)",
  "211. Actos sexuales con menor de 14 años (circunstancias de agravación)",
  "213. Inducción a la prostitución",
  "213a. Proxenetismo con menor de edad",
  "214. Constreñimiento a la prostitución",
  "217. Estimulo a la prostitución de menores",
  "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad",
  "218. Pornografía con personas menores de 18 años"
)

escnna_articulos <- c(
  "213. Inducción a la prostitución",
  "213a. Proxenetismo con menor de edad",
  "214. Constreñimiento a la prostitución",
  "217. Estimulo a la prostitución de menores",
  "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad",
  "218. Pornografía con personas menores de 18 años"
)

#-----------MAPAS-----------

#------------------------------------------
# 1. CÁLCULO DE VARIACIÓN INTERANUAL
#------------------------------------------
#' @export
calcular_variacion_interanual <- function(df, fecha_corte) {

  fecha_actual_fin  <- as.Date(fecha_corte)
  fecha_actual_ini  <- as.Date(paste0(format(fecha_actual_fin, "%Y"), "-01-01"))

  anio_anterior  <- as.integer(format(fecha_actual_fin, "%Y")) - 1
  fecha_prev_ini <- as.Date(paste0(anio_anterior, "-01-01"))
  fecha_prev_fin <- fecha_actual_fin - lubridate::years(1)

  df %>%
    dplyr::mutate(
      codigo_barrio_estimado = stringr::str_remove(codigo_barrio_estimado, "^#"),
      periodo = dplyr::case_when(
        fecha_hecho >= fecha_actual_ini & fecha_hecho <= fecha_actual_fin ~ "Periodo_1",
        fecha_hecho >= fecha_prev_ini   & fecha_hecho <= fecha_prev_fin   ~ "Periodo_2",
        TRUE ~ NA_character_
      ),
      periodo = factor(periodo, levels = c("Periodo_1", "Periodo_2"))
    ) %>%
    dplyr::filter(!is.na(periodo)) %>%
    dplyr::group_by(codigo_comuna_estimada, codigo_barrio_estimado, periodo) %>%
    dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from = periodo,
      values_from = total,
      values_fill = 0,
      names_expand = TRUE
    ) %>%
    dplyr::mutate(
      variacion = Periodo_1 - Periodo_2
    ) %>%
    dplyr::rename(CODIGO = codigo_barrio_estimado) %>%
    dplyr::select(CODIGO, variacion)
}


#------------------------------------------
# Capa de fondo: une todas las geometrías en un solo objeto para que
# ggplot la dibuje de una vez (mismo resultado visual, ~3x más rápido).
# Se guarda en caché para no recombinar la misma capa en cada mapa.
#------------------------------------------
.cache_geom <- new.env()

combinar_geometria <- function(x) {
  if (is.null(x) || nrow(x) <= 1) return(x)
  clave <- paste(nrow(x), paste(round(sf::st_bbox(x), 2), collapse = "_"),
                 sf::st_crs(x)$input)
  if (!is.null(.cache_geom[[clave]])) return(.cache_geom[[clave]])
  res <- sf::st_sf(geometry = sf::st_combine(sf::st_geometry(x)))
  assign(clave, res, envir = .cache_geom)
  res
}

#------------------------------------------
# 2. CONSTRUCCIÓN DEL MAPA
#------------------------------------------
#' @export
construir_mapa_variacion <- function(tabla_variacion, barrio_sf, comuna_sf, manzana_sf,
                                     xlim = c(819500, 845000),
                                     ylim = c(1170500, 1198000)) {
  barrios_map <- barrio_sf %>%
    dplyr::left_join(tabla_variacion, by = "CODIGO") %>%
    tidyr::replace_na(list(variacion = 0))
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = combinar_geometria(manzana_sf), color = "#e3e3e3", alpha = 0.5, size = 0.5) +
    ggplot2::geom_sf(data = barrios_map, ggplot2::aes(fill = variacion), alpha = 1) +
    ggplot2::geom_sf(data = comuna_sf, color = "black", size = 0.3, fill = "white", alpha = 0.2) +
    ggplot2::scale_fill_stepsn(
      colours = c("#1a9850", "#66bd63", "#a6d96a", "#c2e87b",
                  "#f46d43", "#e04a3b", "#d73027", "#b71c1c"),
      limits = c(-100, 100),
      values = scales::rescale(c(-100, 0, 100)),
      breaks = seq(-100, 100, by = 25)
    ) +
    ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = TRUE) +
    ggplot2::theme_void() +
    ggplot2::geom_sf_text(
      data = comuna_sf,
      ggplot2::aes(label = NOMBRE),
      check_overlap = TRUE,
      size = 2.5,
      color = "black"
    ) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(size = 12),
      legend.position = "bottom",
      legend.direction = "vertical",
      legend.title = ggplot2::element_text(size = 10, hjust = 0.5),
      legend.text = ggplot2::element_text(size = 10),
      legend.key.size = grid::unit(0.8, "cm"),
      legend.margin = ggplot2::margin(t = -10, r = 0, b = 0, l = 0),
      legend.box.margin = ggplot2::margin(t = -25, r = 0, b = 0, l = 0),
      plot.margin = ggplot2::margin(t = 10, r = 10, b = 10, l = 10),
      panel.spacing = grid::unit(0.2, "lines")
    ) +
    ggplot2::labs(
      fill = "Variación respecto al mismo periodo del año pasado"
    )
}

#------------------------------------------
# 3. EXPORTACIÓN
#------------------------------------------
#' @export
exportar_mapa <- function(plot_obj, ruta_base, nombre, width_cm = 21, height_cm = 21, dpi = 300, fuzz = 1) {

  if (!dir.exists(ruta_base)) dir.create(ruta_base, recursive = TRUE)

  ruta_jpg <- file.path(ruta_base, paste0(nombre, ".jpg"))
  ruta_pdf <- file.path(ruta_base, paste0(nombre, ".pdf"))

  ggplot2::ggsave(
    filename = ruta_jpg,
    plot = plot_obj,
    width = width_cm,
    height = height_cm,
    units = "cm",
    dpi = dpi
  )

  img <- magick::image_read(ruta_jpg)
  img_trim <- magick::image_trim(img, fuzz = fuzz)

  info <- magick::image_info(img_trim)
  if (is.na(info$width[1]) || is.na(info$height[1]) || info$width[1] < 10 || info$height[1] < 10) {
    magick::image_write(img, path = ruta_pdf, format = "pdf")
  } else {
    magick::image_write(img_trim, path = ruta_pdf, format = "pdf")
  }
}


#MAPA DE CALOR
crear_mapa_calor <- function(data_filtrada, nombre_archivo) {

  # Procesamiento geográfico (igual que el original)
  data_geo <- data_filtrada %>%
    mutate(geo_lat = as.numeric(gsub(",", ".", geo_lat)),
           geo_lon = as.numeric(gsub(",", ".", geo_lon))) %>%
    filter(!is.na(geo_lon)) %>%
    filter(!is.na(geo_lat)) %>%
    st_as_sf(coords = c("geo_lon", "geo_lat"), crs = 4326) %>%
    mutate(x = st_coordinates(geometry)[, 1],
           y = st_coordinates(geometry)[, 2]) %>%
    st_transform(crs = cts_ref)

  # Crear plot (exactamente como el original que funciona)
  plot <- ggplot() +
    geom_sf(data = combinar_geometria(manzana), fill = "white",color = "#cccccc",size = 0.05) +
    stat_density_2d(
      data = data_geo,
      mapping = aes(
        x = purrr::map_dbl(geometry, ~.[1]),
        y = purrr::map_dbl(geometry, ~.[2]),
        fill = ..level..
      ),
      bins = 100, h = c(1000, 1000), color = NA, binwidth = 2000, size = 0.5, n = 100,
      geom = "polygon", alpha = 0.2
    ) +
    geom_sf(data = barrio, color = "#b0b0b0", size = 0.10, fill = "transparent") +
    geom_sf(data = comuna, color = "#6e6e6e", size = 0.15, fill = "transparent") +
    scale_fill_stepsn(
      colours = c("#c6e7fd", "#b9fd85", "#ffff88", "#ef8783", "#9b1313"),
      n.breaks = 10
    ) +
    scale_y_continuous(limits = c(1173900, 1194000)) +
    scale_x_continuous(limits = c(821850, 842350)) +
    geom_sf_text(data = comuna, aes(label = NOMBRE), check_overlap = TRUE, size = 2, color = "#6e6e6e") +
    theme_void() +
    theme(
      legend.position = "none",
      panel.background = element_rect(fill = "white", color = NA)
    )

  # Guardar (igual que el original)
  ggsave(plot, filename = nombre_archivo, width = 21, units = "cm")

  expendio <- image_border(
    image_trim(image_read(nombre_archivo)),
    "white", "30x30"
  )

  image_write(expendio, path = nombre_archivo)
}

#' @export
generar_mapa_atlas_distrito <- function(
    fecha_corte,
    zona,
    atlas_operativo  = NULL,
    barrio_shape     = NULL,
    manzana_shape    = NULL,
    distrito_shape   = NULL,
    ruta_base        = NULL,
    nombre_archivo   = NULL
) {
  if (is.null(ruta_base)) ruta_base <- dirname(rstudioapi::getSourceEditorContext()$path)
  if (is.null(nombre_archivo)) nombre_archivo <- paste0("mapa_actividades_", zona)
  
  fecha_corte <- as.Date(fecha_corte)
  inicio_anio <- as.Date(paste0(lubridate::year(fecha_corte), "-01-01"))
  
  df_anio <- atlas_operativo %>%
    dplyr::filter(
      fecha_actividad >= inicio_anio,
      fecha_actividad <= fecha_corte,
      !is.na(geo_lat),
      !is.na(geo_lon)
    )
  
  # Polígono del distrito
  nro <- stringr::str_pad(stringr::str_remove(zona, "D"), 2, pad = "0")
  poligono_distrito <- distrito_shape %>%
    sf::st_transform(4326) %>%
    sf::st_make_valid() %>%
    dplyr::filter(NRO == nro)
  
  # Convertir a sf y filtrar puntos dentro del distrito
  expandir_puntos <- function(df) {
    filas <- lapply(seq_len(nrow(df)), function(i) {
      fila <- df[i, ]
      geom <- tryCatch(jsonlite::fromJSON(fila$geometria_reporte), error = function(e) NULL)
      if (is.null(geom)) return(fila %>% dplyr::select(-geometria_reporte))
      coords <- geom$geometry$coordinates
      if (geom$geometry$type == "MultiPoint" && is.matrix(coords)) {
        fila_exp <- fila[rep(1, nrow(coords)), ] %>%
          dplyr::mutate(geo_lon = coords[, 1], geo_lat = coords[, 2])
      } else {
        fila_exp <- fila
      }
      fila_exp %>% dplyr::select(-geometria_reporte)
    })
    dplyr::bind_rows(filas)
  }
  
  puntos_sf <- df_anio %>%
    expandir_puntos() %>%
    dplyr::filter(!is.na(geo_lat), !is.na(geo_lon)) %>%
    sf::st_as_sf(coords = c("geo_lon", "geo_lat"), crs = 4326) %>%
    sf::st_filter(poligono_distrito, .predicate = sf::st_within)  
  # Recortar barrios y manzanas al distrito
  barrios_recorte <- sf::st_intersection(
    barrio_shape %>% sf::st_transform(4326) %>% sf::st_make_valid(),
    poligono_distrito
  )
  
  manzanas_recorte <- sf::st_intersection(
    manzana_shape %>% sf::st_transform(4326) %>% sf::st_make_valid(),
    poligono_distrito
  )
  
  # Etiquetas de barrios
  etiquetas_barrios <- barrios_recorte %>%
    sf::st_transform(3116) %>%
    sf::st_point_on_surface() %>%
    sf::st_transform(4326) %>%
    dplyr::mutate(NOMBRE_CORTO = stringr::str_wrap(NOMBRE, width = 10))
  
  limites <- sf::st_bbox(poligono_distrito)
  
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = combinar_geometria(manzanas_recorte), fill = "white", color = "grey63", linewidth = 0.2) +
    ggplot2::geom_sf(data = barrios_recorte,  fill = NA,      color = "black",  linewidth = 0.4) +
    ggplot2::geom_sf_text(
      data = etiquetas_barrios,
      ggplot2::aes(label = NOMBRE_CORTO),
      size       = 1.8,
      color      = "black",
      fontface   = "bold",
      lineheight = 0.9,
      check_overlap = TRUE
    ) +
    ggplot2::geom_sf(data = poligono_distrito, fill = NA, color = "black", linewidth = 1.2) +
    ggplot2::geom_sf(
      data = puntos_sf,
      ggplot2::aes(fill = actividad),
      size = 4, shape = 21, color = "white", stroke = 0.5
    ) +
    ggplot2::scale_fill_viridis_d(option = "turbo", name = "Actividad") +
    ggplot2::coord_sf(
      xlim   = c(limites["xmin"], limites["xmax"]),
      ylim   = c(limites["ymin"], limites["ymax"]),
      expand = FALSE
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid      = ggplot2::element_blank(),
      axis.text       = ggplot2::element_blank(),
      axis.title      = ggplot2::element_blank(),
      legend.position = "right",
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )
  
  ggplot2::ggsave(
    plot     = p,
    filename = file.path(ruta_base, paste0(nombre_archivo, ".jpg")),
    width    = 12,
    height   = 10,
    units    = "in",
    dpi      = 300
  )
  
  invisible(p)
}


#-----------TABLAS DELITOS-----------

#' @export
generar_tabla_anual_simple <- function(df, fecha_corte, primera_col) {
  fecha_corte <- as.Date(fecha_corte)
  anio_actual   <- as.integer(format(fecha_corte, "%Y"))
  anio_anterior <- anio_actual - 1
  col_actual   <- as.character(anio_actual)
  col_anterior <- as.character(anio_anterior)
  inicio_actual <- as.Date(paste0(anio_actual, "-01-01"))
  inicio_prev   <- as.Date(paste0(anio_anterior, "-01-01"))
  fin_prev      <- fecha_corte - lubridate::years(1)
  tabla <- df %>%
    dplyr::filter(
      (as.Date(fecha_hecho) >= inicio_actual & as.Date(fecha_hecho) <= fecha_corte) |
        (as.Date(fecha_hecho) >= inicio_prev & as.Date(fecha_hecho) <= fin_prev)
    ) %>%
    dplyr::mutate(anio = as.double(format(fecha_hecho, "%Y")))%>%
    dplyr::group_by(.data[[primera_col]], anio) %>%
    dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from = anio,
      values_from = total,
      values_fill = 0
    )
  if (!col_anterior %in% names(tabla)) tabla[[col_anterior]] <- 0
  if (!col_actual   %in% names(tabla)) tabla[[col_actual]]   <- 0

  tabla <- tabla %>%
    dplyr::select(1, dplyr::all_of(c(col_anterior, col_actual)))

  tabla <- tabla %>%
    dplyr::mutate(
      Dif = .data[[col_actual]] - .data[[col_anterior]],
      `Var%` = dplyr::case_when(
        .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
        .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
        TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
      )
    )
  tabla
}

#' @export
agrupar_top_con_otras <- function(tabla, n,
                                  modo_comunas = 0) {

  primera_col  <- names(tabla)[1]
  col_anterior <- names(tabla)[2]
  col_actual   <- names(tabla)[3]

  if (modo_comunas == 0) {
    tabla <- tabla[order(-tabla[[col_actual]]), ]
  }

  if (modo_comunas == 1) {
    orden_comunas <- c("01 Popular", "02 Santa Cruz", "03 Manrique", "04 Aranjuez", "05 Castilla",
                       "06 Doce de Octubre", "07 Robledo", "08 Villa Hermosa", "09 Buenos Aires",
                       "10 La Candelaria", "11 Laureles Estadio", "12 La América", "13 San Javier",
                       "14 El Poblado", "15 Guayabal", "16 Belén", "50 San Sebastián de Palmitas",
                       "60 San Cristóbal", "70 Altavista", "80 San Antonio de Prado",
                       "90 Santa Elena", "Sin dato")
    
    tabla[[primera_col]] <- as.character(tabla[[primera_col]])
    
    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "1"  ~ "01 Popular",
      tabla[[primera_col]] == "2"  ~ "02 Santa Cruz",
      tabla[[primera_col]] == "3"  ~ "03 Manrique",
      tabla[[primera_col]] == "4"  ~ "04 Aranjuez",
      tabla[[primera_col]] == "5"  ~ "05 Castilla",
      tabla[[primera_col]] == "6"  ~ "06 Doce de Octubre",
      tabla[[primera_col]] == "7"  ~ "07 Robledo",
      tabla[[primera_col]] == "8"  ~ "08 Villa Hermosa",
      tabla[[primera_col]] == "9"  ~ "09 Buenos Aires",
      tabla[[primera_col]] == "10" ~ "10 La Candelaria",
      tabla[[primera_col]] == "11" ~ "11 Laureles Estadio",
      tabla[[primera_col]] == "12" ~ "12 La América",
      tabla[[primera_col]] == "13" ~ "13 San Javier",
      tabla[[primera_col]] == "14" ~ "14 El Poblado",
      tabla[[primera_col]] == "15" ~ "15 Guayabal",
      tabla[[primera_col]] == "16" ~ "16 Belén",
      tabla[[primera_col]] == "50" ~ "50 San Sebastián de Palmitas",
      tabla[[primera_col]] == "60" ~ "60 San Cristóbal",
      tabla[[primera_col]] == "70" ~ "70 Altavista",
      tabla[[primera_col]] == "80" ~ "80 San Antonio de Prado",
      tabla[[primera_col]] == "90" ~ "90 Santa Elena",
      TRUE ~ "Sin dato"
    )
    
    tabla <- tabla %>%
      dplyr::filter(!is.na(.data[[primera_col]])) %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        dplyr::across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )
    
    tabla <- tabla %>%
      tidyr::complete(!!rlang::sym(primera_col) := orden_comunas) %>%
      tidyr::replace_na(
        as.list(setNames(
          rep(0, length(c(col_anterior, col_actual, "Dif", "Var%"))),
          c(col_anterior, col_actual, "Dif", "Var%")
        ))
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_comunas)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }

  if (modo_comunas == 2) {

    orden_modalidad <- c("Grupos Delincuenciales Organizados","Convivencia","Violencia de género",
                         "Homicidios asociados a hurtos","En procedimiento de la fuerza pública",
                         "Violencia intrafamiliar","En proceso de categorización","Sin dato")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 3) {

    orden_modalidad <- c("Ley 1098","Solicitud de medidas de protección",
                         "Reindicencia en violencia intrafamiliar","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Ley1098" ~ "Ley 1098",
      tabla[[primera_col]] == "Solicitud de medidas de protección por violencia intrafamiliar" ~ "Solicitud de medidas de protección",
      tabla[[primera_col]] == "reincidencia violencia intrafamiliar" ~ "Reindicencia en violencia intrafamiliar",
      TRUE ~ "Sin dato"
    )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 4) {

    orden_modalidad <- c("Riña","Violencia intrafamiliar","Atraco","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Riña" ~ "Riña",
      tabla[[primera_col]] == "Violencia intrafamiliar" ~ "Violencia intrafamiliar",
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }

  if (modo_comunas == 5) {

    orden_articulos <- c("205. Acceso carnal violento",
                         "208. Acceso carnal abusivo con menor de catorce años",
                         "209. Actos sexuales con menor de catorce años",
                         "210. Acceso carnal o acto sexual abusivos con incapaz de resistir",
                         "210a. Acoso sexual",
                         "Otros delitos sexuales",
                         "Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "205. Acceso carnal violento" ~ "205. Acceso carnal violento",
      tabla[[primera_col]] == "208. Acceso carnal abusivo con menor de catorce años" ~ "208. Acceso carnal abusivo con menor de catorce años",
      tabla[[primera_col]] == "209. Actos sexuales con menor de catorce años" ~ "209. Actos sexuales con menor de catorce años",
      tabla[[primera_col]] == "210. Acceso carnal o acto sexual abusivos con incapaz de resistir" ~ "210. Acceso carnal o acto sexual abusivos con incapaz de resistir",
      tabla[[primera_col]] == "210a. Acoso sexual" ~ "210a. Acoso sexual",
      TRUE ~ "Otros delitos sexuales"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_articulos)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 6) {
    orden_articulos <- c("217a. Demanda de explotación sexual comercial de NNA",
                         "218. Pornografía con NNA",
                         "219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con NNA",
                         "213. Inducción a la prostitución",
                         "Otros delitos de ESCNNA",
                         "Sin dato")
    
    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "217a. Demanda de explotación sexual comercial de persona menor de 18 años de edad" ~ "217a. Demanda de explotación sexual comercial de NNA",
      tabla[[primera_col]] == "218. Pornografía con personas menores de 18 años" ~ "218. Pornografía con NNA",
      tabla[[primera_col]] == "219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con personas menores de 18 años" ~ "219a. Utilización o facilitación de medios de comunicación para ofrecer actividades sexuales con NNA",
      tabla[[primera_col]] == "213. Inducción a la prostitución" ~ "213. Inducción a la prostitución",
      tabla[[primera_col]] == "213a. Proxenetismo con menor de edad" ~ "Otros delitos de ESCNNA",
      tabla[[primera_col]] == "217. Estimulo a la prostitución de menores" ~ "Otros delitos de ESCNNA",
      tabla[[primera_col]] == "214. Constreñimiento a la prostitución" ~ "Otros delitos de ESCNNA",
      TRUE ~ "Otros delitos de ESCNNA"
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif   = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_articulos)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 7) {

    orden_modalidad <- c("Clásica","Ciber extorsión","Intima","Carcelaria",
                         "Devolución de bienes","Microextorsión","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Clásica" ~ "Clásica",
      tabla[[primera_col]] == "Ciber extorsión" ~ "Ciber extorsión",
      tabla[[primera_col]] == "Intima" ~ "Intima",
      tabla[[primera_col]] == "Carcelaria" ~ "Carcelaria",
      tabla[[primera_col]] == "Devolución de bienes" ~ "Devolución de bienes",
      tabla[[primera_col]] == "Microextorsión" ~ "Microextorsión",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 8) {

    orden_modalidad <- c("Atraco","Cosquilleo","Raponazo","Descuido",
                         "Escopolamina","Engaño","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Cosquilleo" ~ "Cosquilleo",
      tabla[[primera_col]] == "Raponazo" ~ "Raponazo",
      tabla[[primera_col]] == "Descuido" ~ "Descuido",
      tabla[[primera_col]] == "Escopolamina" ~ "Escopolamina",
      tabla[[primera_col]] == "Engaño" ~ "Engaño",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 9) {

    orden_modalidad <- c("Atraco","Halado","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Halado" ~ "Halado",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 10) {

    orden_modalidad <- c("Atraco","Halado","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Halado" ~ "Halado",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 11) {

    orden_modalidad <- c("Descuido","Rompimiento cerradura","Atraco","Engaño",
                         "Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Descuido" ~ "Descuido",
      tabla[[primera_col]] == "Rompimiento cerradura" ~ "Rompimiento cerradura",
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Engaño" ~ "Engaño",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 12) {

    orden_modalidad <- c("Descuido","Atraco","Rompimiento cerradura","Mechero",
                         "Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Descuido" ~ "Descuido",
      tabla[[primera_col]] == "Atraco" ~ "Atraco",
      tabla[[primera_col]] == "Rompimiento cerradura" ~ "Rompimiento cerradura",
      tabla[[primera_col]] == "Mechero" ~ "Mechero",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 13) {

    orden_arma <- c("Arma de fuego","Arma cortopunzante","Escopolamina",
                    "Objeto contundente","No","Otras","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Arma de fuego" ~ "Arma de fuego",
      tabla[[primera_col]] == "No" ~ "No",
      tabla[[primera_col]] == "Arma cortopunzante" ~ "Arma cortopunzante",
      tabla[[primera_col]] == "Escopolamina" ~ "Escopolamina",
      tabla[[primera_col]] == "Objeto contundente" ~ "Objeto contundente",
      tabla[[primera_col]] == "Sin dato" ~ "Sin dato",
      tabla[[primera_col]] %in% c("Palanca","Llave maestra") ~ "Otras",
      TRUE ~ "Otras"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        dplyr::across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_arma
      )

    tabla[[col_anterior]][is.na(tabla[[col_anterior]])] <- 0
    tabla[[col_actual]][is.na(tabla[[col_actual]])] <- 0
    tabla$Dif[is.na(tabla$Dif)] <- 0
    tabla$`Var%`[is.na(tabla$`Var%`)] <- 0

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_arma)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }

  if (modo_comunas == 14) {

    orden_edad <- c("Menor de edad","18-24","25-28","29-32",
                    "33-38","39-45","46-52","53-59",
                    "Mayor de 60","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] %in% c("0-5","6-11","12-13","14-17") ~ "Menor de edad",
      tabla[[primera_col]] == "18-24" ~ "18-24",
      tabla[[primera_col]] == "25-28" ~ "25-28",
      tabla[[primera_col]] == "29-32" ~ "29-32",
      tabla[[primera_col]] == "33-38" ~ "33-38",
      tabla[[primera_col]] == "39-45" ~ "39-45",
      tabla[[primera_col]] == "46-52" ~ "46-52",
      tabla[[primera_col]] == "53-59" ~ "53-59",
      tabla[[primera_col]] %in% c("60-66","Mayor de 67") ~ "Mayor de 60",
      TRUE ~ "Sin dato"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0 ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_edad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }
  if (modo_comunas == 15) {

    orden_edad <- c("0-5","6-11","12-13","14-17","Sin dato")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_edad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 16) {
    orden_sexo <- c("Hombre", "Mujer")
    
    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Masculino" ~ "Hombre",
      tabla[[primera_col]] == "Femenino"  ~ "Mujer",
      tabla[[primera_col]] == "Mujer trans" ~ "Mujer",    # mismo criterio del informe de Género
      tabla[[primera_col]] == "Hombre trans" ~ "Hombre",
      TRUE ~ tabla[[primera_col]]
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif   = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0 ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_sexo)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 17) {

    orden_edad <- c("0-5","6-11","12-13","14-17","18-24","25-28","29-32",
                    "33-38","39-45","46-52","53-59","60-66",
                    "Mayor de 67","Sin dato")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "0-5"       ~ "0-5",
      tabla[[primera_col]] == "6-11"      ~ "6-11",
      tabla[[primera_col]] == "12-13"     ~ "12-13",
      tabla[[primera_col]] == "14-17"     ~ "14-17",
      tabla[[primera_col]] == "18-24"     ~ "18-24",
      tabla[[primera_col]] == "25-28"     ~ "25-28",
      tabla[[primera_col]] == "29-32"     ~ "29-32",
      tabla[[primera_col]] == "33-38"     ~ "33-38",
      tabla[[primera_col]] == "39-45"     ~ "39-45",
      tabla[[primera_col]] == "46-52"     ~ "46-52",
      tabla[[primera_col]] == "53-59"     ~ "53-59",
      tabla[[primera_col]] == "60-66"     ~ "60-66",
      tabla[[primera_col]] == "Mayor de 67" ~ "Mayor de 67",
      TRUE ~ "Sin dato"
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0 ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_edad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 18) {
    orden_modalidad <- c("Llamadas por ruido en viviendas",
                         "Llamadas por ruido en comercios",
                         "Llamadas por ruido en espacio público")

    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Perturbación por ruido en vivienda o unidad residencial" ~ "Llamadas por ruido en viviendas",
      tabla[[primera_col]] == "Perturbación por ruido en establecimiento"               ~ "Llamadas por ruido en comercios",
      tabla[[primera_col]] == "Perturbación por ruido en espacio público"               ~ "Llamadas por ruido en espacio público",
      TRUE ~ NA_character_
    )

    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }
  if (modo_comunas == 19) {
    
    tabla[[primera_col]] <- dplyr::case_when(
      is.na(tabla[[primera_col]])                          ~ "Sin dato",
      trimws(tabla[[primera_col]]) %in% c("-", "", "NA", "Desconocido", "Sin dato", "SIN DATO") ~ "Sin dato",
      TRUE ~ stringr::str_to_title(tabla[[primera_col]])
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif   = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    orden_pais <- tabla %>%
      dplyr::filter(.data[[primera_col]] != "Sin dato") %>%
      dplyr::slice_max(order_by = .data[[col_actual]], n = 4, with_ties = FALSE) %>%
      dplyr::pull(.data[[primera_col]])
    
    orden_pais <- c(orden_pais, "Sin dato")
    
    tabla <- tabla %>%
      dplyr::filter(.data[[primera_col]] %in% orden_pais)
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_pais)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }
  if (modo_comunas == 20) {
    orden_modalidad <- c("Acoso sexual","Acceso carnal","Actos sexuales","Explotacion sexual",
                         "Mutilación genital","Trata de personas","Otras violencias sexuales")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }
  if (modo_comunas == 21) {
    orden_sexo <- c("Hombre","Hombre trans","Mujer","Mujer trans","Otra","Sin dato")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_sexo)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }
  if (modo_comunas == 22) {
    orden_sexo_agresor <- c("Hombre","Mujer")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_sexo_agresor)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }

  if (modo_comunas == 23) {
    top_barrios <- tabla %>%
      dplyr::slice_max(order_by = .data[[col_actual]], n = 10, with_ties = FALSE) %>%
      dplyr::pull(.data[[primera_col]])
    if (length(top_barrios) == 0) {
      top_barrios <- tabla %>%
        dplyr::slice_max(order_by = .data[[col_anterior]], n = 10, with_ties = FALSE) %>%
        dplyr::pull(.data[[primera_col]])
    }
    tabla <- tabla %>%
      dplyr::filter(.data[[primera_col]] %in% top_barrios)
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = top_barrios)
    tabla <- tabla[order(tabla[[primera_col]]), ]
  }
  
  if (modo_comunas == 24) {
    orden_modalidad <- c("Casos positivos", "Casos negativos", "Sin recurso disponible",
                         "No competencia", "Fuera de la jurisdicción")
    
    tabla[[primera_col]] <- dplyr::case_when(
      startsWith(tabla[[primera_col]], "Positivo")    ~ "Casos positivos",
      startsWith(tabla[[primera_col]], "Negativo")    ~ "Casos negativos",
      tabla[[primera_col]] == "Caso negativo"         ~ "Casos negativos",
      tabla[[primera_col]] == "Sin recurso disponible" ~ "Sin recurso disponible",
      tabla[[primera_col]] == "No competencia"        ~ "No competencia",
      startsWith(tabla[[primera_col]], "Fuera de")    ~ "Fuera de la jurisdicción",
      TRUE ~ NA_character_
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_modalidad,
        fill = setNames(list(0, 0), c(col_anterior, col_actual))
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          .data[[col_anterior]] == 0 & .data[[col_actual]] >  0 ~ 1,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }

  if (modo_comunas == 25) {
    orden_articulos <- c("Artículo 33°. Literal a", "Artículo 33°. Literal b", "Artículo 93°. Numeral 3")
    
    tabla <- tabla %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_articulos,
        fill = setNames(list(0, 0), c(col_anterior, col_actual))
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          .data[[col_anterior]] == 0 & .data[[col_actual]] >  0 ~ 1,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_articulos)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }
  
  if (modo_comunas == 26) {
    orden_articulos <- c("Artículo 27°. Numeral 1", "Artículo 27°. Numeral 2", "Artículo 27°. Numeral 3",
                         "Artículo 27°. Numeral 4", "Artículo 35°. Numeral 6", "Artículo 93°. Numeral 2")
    
    tabla <- tabla %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_articulos,
        fill = setNames(list(0, 0), c(col_anterior, col_actual))
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          .data[[col_anterior]] == 0 & .data[[col_actual]] >  0 ~ 1,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_articulos)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }
  
  if (modo_comunas == 27) {
    orden_articulos <- c("Artículo 140°. Numeral 7", "Artículo 140°. Numeral 8",
                         "Artículo 140°. Numeral 13", "Artículo 140°. Numeral 14")
    
    tabla <- tabla %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_articulos,
        fill = setNames(list(0, 0), c(col_anterior, col_actual))
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          .data[[col_anterior]] == 0 & .data[[col_actual]] >  0 ~ 1,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_articulos)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }
  
  if (modo_comunas == 28) {
    orden_modalidad <- c("Positivo", "Ciudadano desiste de la atención",
                         "Despachado atendido en el sitio", "Orientación o asesoría telefónica")
    
    tabla[[primera_col]] <- dplyr::case_when(
      tabla[[primera_col]] == "Positivo"                                                  ~ "Positivo",
      tabla[[primera_col]] == "Positivo - ciudadano desiste de la atención"                ~ "Ciudadano desiste de la atención",
      tabla[[primera_col]] == "Positivo - despachado atendido en el sitio"                 ~ "Despachado atendido en el sitio",
      tabla[[primera_col]] == "Positivo - orientación o asesoría telefónica"                ~ "Orientación o asesoría telefónica",
      TRUE ~ NA_character_
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      tidyr::complete(
        !!rlang::sym(primera_col) := orden_modalidad,
        fill = setNames(list(0, 0), c(col_anterior, col_actual))
      ) %>%
      dplyr::mutate(
        Dif = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          .data[[col_anterior]] == 0 & .data[[col_actual]] >  0 ~ 1,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_modalidad)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }
  
  if (modo_comunas == 29) {
    
    tabla[[primera_col]] <- dplyr::case_when(
      is.na(tabla[[primera_col]])                                                                ~ "Sin dato",
      trimws(tabla[[primera_col]]) %in% c("-", "", "NA", "Desconocido", "SIN DATO", "Sin dato") ~ "Sin dato",
      TRUE ~ stringr::str_to_title(tabla[[primera_col]])
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      )
    
    top_lugares <- tabla %>%
      dplyr::filter(.data[[primera_col]] != "Sin dato") %>%
      dplyr::slice_max(order_by = .data[[col_actual]], n = 5, with_ties = FALSE) %>%
      dplyr::pull(.data[[primera_col]])
    
    tabla[[primera_col]] <- dplyr::if_else(
      tabla[[primera_col]] %in% c(top_lugares, "Sin dato"),
      tabla[[primera_col]],
      "Otros"
    )
    
    tabla <- tabla %>%
      dplyr::group_by(.data[[primera_col]]) %>%
      dplyr::summarise(
        across(c(col_anterior, col_actual), sum, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Dif   = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
    
    orden_lugar <- c(top_lugares, "Otros", "Sin dato")

    tabla[[primera_col]] <- factor(tabla[[primera_col]], levels = orden_lugar)
    tabla <- dplyr::arrange(tabla, .data[[primera_col]])
  }


  tabla <- tabla[!is.na(tabla[[primera_col]]), , drop = FALSE]

  # Al agrupar categorías (p. ej. "Otras") los summarise suman todas las columnas
  # numéricas, incluida Var%, lo que daba valores imposibles (-625%). Dif y Var%
  # se recalculan aquí desde los totales, con la misma fórmula de la tabla base.
  if (all(c(col_anterior, col_actual) %in% names(tabla))) {
    tabla <- tabla %>%
      dplyr::mutate(
        Dif    = .data[[col_actual]] - .data[[col_anterior]],
        `Var%` = dplyr::case_when(
          .data[[col_anterior]] == 0 & .data[[col_actual]] > 0  ~ 1,
          .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
          TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
        )
      )
  }

  return(tabla)

}

#' @export
tabla_gt_estilo_simple <- function(tabla,
                                   titulo_primera_col = NULL,
                                   ancho_primera = 200,
                                   ancho_prev = 40,
                                   ancho_actual = 40,
                                   ancho_dif = 40,
                                   ancho_var = 40,
                                   tam_fuente = 9) {

  primera_col  <- names(tabla)[1]
  col_anterior <- names(tabla)[2]
  col_actual   <- names(tabla)[3]

  if (!is.null(titulo_primera_col)) {
    names(tabla)[1] <- titulo_primera_col
    primera_col <- titulo_primera_col
  }

  f1 <- rlang::new_formula(rlang::sym(primera_col),  gt::px(ancho_primera))
  f2 <- rlang::new_formula(rlang::sym(col_anterior), gt::px(ancho_prev))
  f3 <- rlang::new_formula(rlang::sym(col_actual),   gt::px(ancho_actual))
  f4 <- rlang::new_formula(rlang::sym("Dif"),        gt::px(ancho_dif))
  f5 <- rlang::new_formula(rlang::sym("Var%"),       gt::px(ancho_var))

  tabla %>%
    gt::gt() %>%

    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "center"),
      locations = gt::cells_column_labels(columns = c(col_anterior, col_actual, "Dif", "Var%"))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "left"),
      locations = gt::cells_column_labels(columns = primera_col)
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#002060"),
      locations = gt::cells_column_labels(columns = gt::everything())
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#E46C0A"),
      locations = gt::cells_column_labels(columns = col_anterior)
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#00B0F0"),
      locations = gt::cells_column_labels(columns = col_actual)
    ) %>%

    gt::tab_options(
      table.font.size = tam_fuente,
      column_labels.padding = gt::px(0),
      data_row.padding = gt::px(0),
      table.font.names = "Arial"
    ) %>%

    gt::fmt_number(
      columns = c(col_anterior, col_actual, "Dif"),
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%

    gt::fmt_percent(
      columns = "Var%",
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%

    gt::cols_width(f1, f2, f3, f4, f5) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#C6EFCE"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif < 0 | `Var%` < 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#006100"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif < 0 | `Var%` < 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#FFC7CE"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif > 0 | `Var%` > 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#9C0006"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif > 0 | `Var%` > 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#FFEB9C"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif == 0 | `Var%` == 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#9C5700"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif == 0 | `Var%` == 0))
    ) %>%
    tab_options(
      table.font.size                   = tam_fuente,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    gt::tab_style(
      style = gt::cell_text(align = "center"),
      locations = gt::cells_body()
    ) %>%

    gt::tab_style(
      style = gt::cell_text(align = "left"),
      locations = gt::cells_body(columns = primera_col)
    ) %>%

    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_body()
    ) %>%

    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_column_labels()
    )
}

#------------------------------------------
# Impresión HTML -> PDF reutilizando un solo Chrome durante toda la corrida.
# pagedown::chrome_print abre un Chrome nuevo por tabla y espera 2 s fijos
# (~5,7 s por tabla); así toma ~1 s con el mismo resultado visual.
# Si algo falla, vuelve a pagedown::chrome_print.
#------------------------------------------
.chrome <- new.env()

imprimir_html_pdf <- function(input, output, ...) {
  tryCatch({
    activa <- !is.null(.chrome$s) &&
      isTRUE(tryCatch(.chrome$s$is_active(), error = function(e) FALSE))
    if (!activa) .chrome$s <- chromote::ChromoteSession$new()
    s <- .chrome$s
    url <- paste0("file:///", normalizePath(input, winslash = "/"))
    cargado <- s$Page$loadEventFired(wait_ = FALSE)
    s$Page$navigate(url, wait_ = FALSE)
    s$wait_for(cargado)
    s$Runtime$evaluate("document.fonts.ready.then(() => true)", awaitPromise = TRUE)
    res <- s$Page$printToPDF(printBackground = TRUE, preferCSSPageSize = TRUE)
    writeBin(jsonlite::base64_dec(res$data), output)
    invisible(output)
  }, error = function(e) {
    message("imprimir_html_pdf: usando pagedown (", conditionMessage(e), ")")
    .chrome$s <- NULL
    pagedown::chrome_print(input, output = output, ...)
  })
}

# Cierra el Chrome reutilizado. Sin esto, R no termina en Windows al acabar la corrida.
cerrar_chrome <- function() {
  if (!is.null(.chrome$s)) try(.chrome$s$close(), silent = TRUE)
  .chrome$s <- NULL
  if (isTRUE(tryCatch(chromote::has_default_chromote_object(), error = function(e) FALSE)))
    try(chromote::default_chromote_object()$close(), silent = TRUE)
  invisible(TRUE)
}

# Las plantillas usan el PDF de cada tabla (vectorial, nítido al escalar).
# El PNG (~7 s por tabla con Chrome) queda desactivado por defecto.
#' @export
guardar_tabla_gt <- function(tabla_gt,
                             tabla_base,
                             ruta_base,
                             nombre_archivo,
                             guardar_png = FALSE,
                             guardar_html = TRUE,
                             guardar_pdf = TRUE,
                             guardar_xlsx = TRUE) {

  if (!dir.exists(ruta_base)) {
    dir.create(ruta_base, recursive = TRUE)
  }

  ruta_png  <- file.path(ruta_base, paste0(nombre_archivo, ".png"))
  ruta_html <- file.path(ruta_base, paste0(nombre_archivo, ".html"))
  ruta_pdf  <- file.path(ruta_base, paste0(nombre_archivo, ".pdf"))
  ruta_xlsx <- file.path(ruta_base, paste0(nombre_archivo, ".xlsx"))

  if (guardar_png) {
    gt::gtsave(tabla_gt, ruta_png,
               vwidth = 1000,
               vheight = 500,
               expand = 1,
               zoom = 2)
  }

  if (guardar_html) {
    gt::gtsave(tabla_gt, ruta_html)
  }

  if (guardar_pdf) {
    if (!guardar_html) {
      gt::gtsave(tabla_gt, ruta_html)
    }
    imprimir_html_pdf(ruta_html, output = ruta_pdf)
    system(paste0("pdfcrop ", shQuote(ruta_pdf), " ", shQuote(ruta_pdf)))
  }

  if (guardar_xlsx) {
    openxlsx::write.xlsx(tabla_base,
                         ruta_xlsx,
                         overwrite = TRUE)
  }

  invisible(TRUE)
}

#' @export
generar_tabla_anual_completa <- function(df,
                                         fecha_corte,
                                         primera_col,
                                         n_top = NULL,
                                         modo_comunas = 0,
                                         titulo_primera_col = NULL,
                                         ancho_primera = 200,
                                         ancho_prev = 40,
                                         ancho_actual = 40,
                                         ancho_dif = 40,
                                         ancho_var = 40,
                                         tam_fuente = 9,
                                         ruta_base = NULL,
                                         nombre_archivo = NULL,
                                         guardar = TRUE) {

  tabla <- generar_tabla_anual_simple(df, fecha_corte, primera_col)

  # APLICAR ORDEN / RECODIFICACIÓN SIEMPRE QUE modo_comunas != 0
  if (modo_comunas != 0) {
    n_orden <- if (is.null(n_top)) nrow(tabla) + 1 else n_top
    agrupar_orden <- if (is.null(n_top)) FALSE else agrupar_otras

    tabla <- agrupar_top_con_otras(
      tabla,
      n = n_orden,
      modo_comunas = modo_comunas
    )
  } else {
    # comportamiento original para modo_comunas = 0
    if (!is.null(n_top)) {
      tabla <- agrupar_top_con_otras(
        tabla,
        n_top,
        modo_comunas = modo_comunas
      )
    }
  }

  tabla_gt <- tabla_gt_estilo_simple(
    tabla,
    titulo_primera_col = titulo_primera_col,
    ancho_primera = ancho_primera,
    ancho_prev = ancho_prev,
    ancho_actual = ancho_actual,
    ancho_dif = ancho_dif,
    ancho_var = ancho_var
  )

  if (guardar && !is.null(ruta_base) && !is.null(nombre_archivo)) {
    guardar_tabla_gt(
      tabla_gt,
      tabla,
      ruta_base,
      nombre_archivo
    )
  }

  return(tabla_gt)
}


#' @export
generar_tabla_resumen_periodos <- function(df,
                                           fecha_anio_actual,
                                           ruta_base = NULL,
                                           nombre_archivo = NULL,
                                           guardar = TRUE,
                                           ancho_primera = 120,
                                           ancho_prev = 50,
                                           ancho_actual = 50,
                                           ancho_dif = 35,
                                           ancho_var = 35,
                                           tam_fuente = 9) {
  fecha_anio_actual <- as.Date(fecha_anio_actual)
  #------------------ FECHAS ------------------#
  fecha_anio_actual_inicio <- as.Date(paste0(format(fecha_anio_actual, "%Y"), "-01-01"))
  fecha_anio_previo <- seq.Date(fecha_anio_actual, length.out = 2, by = "-1 year")[2]
  fecha_anio_previo_inicio <- seq.Date(fecha_anio_actual_inicio, length.out = 2, by = "-1 year")[2]
  fecha_mes_actual_inicio <- as.Date(paste0(format(fecha_anio_actual, "%Y"), "-", format(fecha_anio_actual, "%m"), "-01"))
  fecha_mes_previo_inicio <- as.Date(paste0(format(fecha_anio_previo, "%Y"), "-", format(fecha_anio_actual, "%m"), "-01"))
  fecha_180_actual_inicio <- fecha_anio_actual - 90
  fecha_180_previo <- fecha_anio_actual - 91
  fecha_180_previo_inicio <- fecha_anio_actual - 181
  periodos_base <- tibble::tibble(
    Periodo = c("Mes corrido", "Año corrido", "Últimos tres meses")
  )
  #------------------ PREVIO ------------------#
  previo <- df %>%
    dplyr::mutate(
      mes = as.Date(fecha_hecho) >= fecha_mes_previo_inicio & as.Date(fecha_hecho) <= fecha_anio_previo,
      anio = as.Date(fecha_hecho) >= fecha_anio_previo_inicio & as.Date(fecha_hecho) <= fecha_anio_previo,
      ultimos = as.Date(fecha_hecho) >= fecha_180_previo_inicio & as.Date(fecha_hecho) <= fecha_180_previo
    ) %>%
    tidyr::pivot_longer(c(mes, anio, ultimos),
                        names_to = "Periodo",
                        values_to = "flag") %>%
    dplyr::filter(flag) %>%
    dplyr::mutate(
      Periodo = dplyr::recode(Periodo,
                              mes = "Mes corrido",
                              anio = "Año corrido",
                              ultimos = "Últimos tres meses")
    ) %>%
    dplyr::group_by(Periodo) %>%
    dplyr::summarise(Previo = sum(cantidad, na.rm = TRUE), .groups = "drop")
  previo <- periodos_base %>%
    dplyr::left_join(previo, by = "Periodo") %>%
    dplyr::mutate(Previo = dplyr::coalesce(Previo, 0))
  #------------------ ACTUAL ------------------#
  actual <- df %>%
    dplyr::mutate(
      mes = as.Date(fecha_hecho) >= fecha_mes_actual_inicio & as.Date(fecha_hecho) <= fecha_anio_actual,
      anio = as.Date(fecha_hecho) >= fecha_anio_actual_inicio & as.Date(fecha_hecho) <= fecha_anio_actual,
      ultimos = as.Date(fecha_hecho) >= fecha_180_actual_inicio & as.Date(fecha_hecho) <= fecha_anio_actual
    ) %>%
    tidyr::pivot_longer(c(mes, anio, ultimos),
                        names_to = "Periodo",
                        values_to = "flag") %>%
    dplyr::filter(flag) %>%
    dplyr::mutate(
      Periodo = dplyr::recode(Periodo,
                              mes = "Mes corrido",
                              anio = "Año corrido",
                              ultimos = "Últimos tres meses")
    ) %>%
    dplyr::group_by(Periodo) %>%
    dplyr::summarise(Actual = sum(cantidad, na.rm = TRUE), .groups = "drop")
  actual <- periodos_base %>%
    dplyr::left_join(actual, by = "Periodo") %>%
    dplyr::mutate(Actual = dplyr::coalesce(Actual, 0))
  #------------------ RESULTADO ------------------#
  resultado <- previo %>%
    dplyr::left_join(actual, by = "Periodo") %>%
    dplyr::mutate(
      Dif = Actual - Previo,
      `Var%` = dplyr::case_when(
        Previo == 0 & Actual == 0 ~ 0,
        Previo == 0 & Actual > 0 ~ 1,
        TRUE ~ (Actual / Previo) - 1
      )
    )
  tabla_gt <- tabla_gt_estilo_simple(
    resultado,
    titulo_primera_col = "Periodo",
    ancho_primera = ancho_primera,
    ancho_prev = ancho_prev,
    ancho_actual = ancho_actual,
    ancho_dif = ancho_dif,
    ancho_var = ancho_var,
    tam_fuente = tam_fuente
  )
  if (guardar && !is.null(ruta_base) && !is.null(nombre_archivo)) {
    guardar_tabla_gt(
      tabla_gt,
      resultado,
      ruta_base,
      nombre_archivo
    )
  }
  return(tabla_gt)
}

#-----------TABLAS OPERATIVIDAD-----------
#' @export
generar_tabla_anual_simple_operativa <- function(
    fecha_corte,
    modo = 1,
    capturas_comunas = NULL,
    recuperaciones_carros_motos = NULL,
    recuperaciones_celulares = NULL,
    incautaciones = NULL
) {
  
  fecha_corte <- as.Date(fecha_corte)
  anio_actual   <- as.integer(format(fecha_corte, "%Y"))
  anio_anterior <- anio_actual - 1
  
  col_actual   <- as.character(anio_actual)
  col_anterior <- as.character(anio_anterior)
  
  inicio_actual <- as.Date(paste0(anio_actual, "-01-01"))
  inicio_prev   <- as.Date(paste0(anio_anterior, "-01-01"))
  fin_prev      <- fecha_corte - lubridate::years(1)
  
  if (modo == 1) {
    
    capturas <- capturas_comunas %>%
      dplyr::filter(
        articulo %in% c("103. Homicidio","104A. Feminicidio"),
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(anio = as.integer(format(fecha_hecho, "%Y"))) %>%
      dplyr::group_by(anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop")
    
    armas <- incautaciones %>%
      dplyr::filter(
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(anio = as.integer(format(fecha_hecho, "%Y"))) %>%
      dplyr::group_by(anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop")
    
    tabla_capturas <- capturas %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      tidyr::pivot_wider(names_from = anio, values_from = total, values_fill = 0) %>%
      dplyr::mutate(Operatividad = "Capturas")
    
    tabla_armas <- armas %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      tidyr::pivot_wider(names_from = anio, values_from = total, values_fill = 0) %>%
      dplyr::mutate(Operatividad = "Incautación de armas de fuego")
    
    tabla <- dplyr::bind_rows(tabla_capturas, tabla_armas) %>%
      dplyr::select(Operatividad, dplyr::everything())
    
  }
  
  if (modo %in% c(2,3,4)) {
    
    articulo_objetivo <- dplyr::case_when(
      modo == 2 ~ "111. Lesiones",
      modo == 3 ~ "229. Violencia intrafamiliar",
      modo == 4 ~ "244. Extorsión"
    )
    
    tabla <- capturas_comunas %>%
      dplyr::filter(
        articulo == articulo_objetivo,
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas") %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo == 5) {
    
    capturas <- capturas_comunas %>%
      dplyr::filter(
        categoria_penal == "Hurto a persona",
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas")
    
    celulares <- recuperaciones_celulares %>%
      dplyr::filter(
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Celulares recuperados"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Celulares recuperados")
    
    tabla <- dplyr::bind_rows(capturas, celulares) %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo == 6) {
    
    capturas <- capturas_comunas %>%
      dplyr::filter(
        categoria_penal == "Hurto de vehículo",
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas")
    
    carros <- recuperaciones_carros_motos %>%
      dplyr::filter(
        bien == "Automóvil",
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Carros recuperados"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Carros recuperados")
    
    tabla <- dplyr::bind_rows(capturas, carros) %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo == 7) {
    
    capturas_total <- capturas_comunas %>%
      dplyr::filter(
        articulo %in% delitos_sexuales_articulos,
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas por delitos sexuales"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas por delitos sexuales")
    
    capturas_escnna <- capturas_comunas %>%
      dplyr::filter(
        articulo %in% escnna_articulos,
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas por ESCNNA"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas por ESCNNA")
    
    tabla <- dplyr::bind_rows(capturas_total, capturas_escnna) %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo == 8) {
    
    capturas <- capturas_comunas %>%
      dplyr::filter(
        categoria_penal == "Hurto de motocicleta",
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas")
    
    motos <- recuperaciones_carros_motos %>%  #FILTRAR PARA QUE SEA SOLO MOTOS
      dplyr::filter(
        bien == "Moto",
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Motocicletas recuperadas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Motocicletas recuperadas")
    
    tabla <- dplyr::bind_rows(capturas, motos) %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo %in% c(9,10)) {
    
    categoria_objetivo <- dplyr::case_when(
      modo == 9  ~ "Hurto a residencia",
      modo == 10 ~ "Hurto a establecimiento de comercio"
    )
    
    tabla <- capturas_comunas %>%
      dplyr::filter(
        categoria_penal == categoria_objetivo,
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Capturas"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Capturas") %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (modo == 11) {
    
    previo <- capturas_comunas %>%
      dplyr::filter(
        articulo %in% escnna_articulos,
        fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev
      ) %>%
      dplyr::mutate(pais_nace = stringr::str_to_title(stringr::str_to_lower(pais_nace))) %>%
      dplyr::group_by(pais_nace) %>%
      dplyr::summarise(!!col_anterior := sum(cantidad, na.rm = TRUE), .groups = "drop")
    
    actual <- capturas_comunas %>%
      dplyr::filter(
        articulo %in% escnna_articulos,
        fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte
      ) %>%
      dplyr::mutate(pais_nace = stringr::str_to_title(stringr::str_to_lower(pais_nace))) %>%
      dplyr::group_by(pais_nace) %>%
      dplyr::summarise(!!col_actual := sum(cantidad, na.rm = TRUE), .groups = "drop")
    
    tabla <- dplyr::full_join(previo, actual, by = "pais_nace") %>%
      tidyr::replace_na(setNames(list(0,0), c(col_anterior, col_actual))) %>%
      dplyr::filter(pais_nace != "-") %>%
      dplyr::slice_max(order_by = pmax(.data[[col_actual]], .data[[col_anterior]]), n = 7, with_ties = FALSE) %>%
      dplyr::rename(`País de nacimiento capturados` = pais_nace)
  }
  
  if (modo == 12) {
    
    celulares <- recuperaciones_celulares %>%
      dplyr::filter(
        (fecha_hecho >= inicio_actual & fecha_hecho <= fecha_corte) |
          (fecha_hecho >= inicio_prev & fecha_hecho <= fin_prev)
      ) %>%
      dplyr::mutate(
        anio = as.integer(format(fecha_hecho, "%Y")),
        Operatividad = "Celulares recuperados"
      ) %>%
      dplyr::group_by(Operatividad, anio) %>%
      dplyr::summarise(total = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
      tidyr::complete(anio = c(anio_anterior, anio_actual), fill = list(total = 0)) %>%
      dplyr::mutate(Operatividad = "Celulares recuperados")
    
    tabla <- celulares %>%
      tidyr::pivot_wider(
        names_from = anio,
        values_from = total,
        values_fill = 0
      )
  }
  
  if (!all(c(col_anterior, col_actual) %in% names(tabla))) {
    stop("No existen ambas columnas de año en la tabla resultante.")
  }
  
  tabla %>%
    dplyr::mutate(
      Dif = .data[[col_actual]] - .data[[col_anterior]],
      `Var%` = dplyr::case_when(
        .data[[col_anterior]] == 0 & .data[[col_actual]] > 0 ~ 1,
        .data[[col_anterior]] == 0 & .data[[col_actual]] == 0 ~ 0,
        TRUE ~ (.data[[col_actual]] / .data[[col_anterior]]) - 1
      )
    )
}

#' @export
tabla_gt_estilo_operativa <- function(tabla,
                                      titulo_primera_col = NULL,
                                      ancho_primera = 220,
                                      ancho_prev = 50,
                                      ancho_actual = 50,
                                      ancho_dif = 50,
                                      ancho_var = 50) {

  primera_col  <- names(tabla)[1]
  col_anterior <- names(tabla)[2]
  col_actual   <- names(tabla)[3]

  if (!is.null(titulo_primera_col)) {
    names(tabla)[1] <- titulo_primera_col
    primera_col <- titulo_primera_col
  }

  f1 <- rlang::new_formula(rlang::sym(primera_col),  gt::px(ancho_primera))
  f2 <- rlang::new_formula(rlang::sym(col_anterior), gt::px(ancho_prev))
  f3 <- rlang::new_formula(rlang::sym(col_actual),   gt::px(ancho_actual))
  f4 <- rlang::new_formula(rlang::sym("Dif"),        gt::px(ancho_dif))
  f5 <- rlang::new_formula(rlang::sym("Var%"),       gt::px(ancho_var))

  tabla %>%
    gt::gt() %>%

    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "center"),
      locations = gt::cells_column_labels(columns = c(col_anterior, col_actual, "Dif", "Var%"))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "left"),
      locations = gt::cells_column_labels(columns = primera_col)
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#002060"),
      locations = gt::cells_column_labels(columns = gt::everything())
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#E46C0A"),
      locations = gt::cells_column_labels(columns = col_anterior)
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#00B0F0"),
      locations = gt::cells_column_labels(columns = col_actual)
    ) %>%

    gt::tab_options(
      table.font.size = 9,
      column_labels.padding = gt::px(0),
      data_row.padding = gt::px(0),
      table.font.names = "Arial"
    ) %>%
    tab_options(
      table.font.size                   = 9,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    gt::fmt_number(
      columns = c(col_anterior, col_actual, "Dif"),
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%

    gt::fmt_percent(
      columns = "Var%",
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%

    gt::cols_width(f1, f2, f3, f4, f5) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#C6EFCE"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif > 0 | `Var%` > 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#006100"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif > 0 | `Var%` > 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#FFC7CE"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif < 0 | `Var%` < 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#9C0006"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif < 0 | `Var%` < 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_fill(color = "#FFEB9C"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif == 0 | `Var%` == 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(color = "#9C5700"),
      locations = gt::cells_body(columns = c("Dif","Var%"),
                                 rows = (Dif == 0 | `Var%` == 0))
    ) %>%

    gt::tab_style(
      style = gt::cell_text(align = "center"),
      locations = gt::cells_body()
    ) %>%

    gt::tab_style(
      style = gt::cell_text(align = "left"),
      locations = gt::cells_body(columns = primera_col)
    ) %>%

    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_body()
    ) %>%

    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_column_labels()
    )
}

#' @export
generar_tabla_anual_completa_operativa <- function(
    fecha_corte,
    modo = 1,
    capturas_comunas = NULL,
    recuperaciones_carros_motos = NULL,
    recuperaciones_celulares = NULL,
    incautaciones = NULL,
    ancho_primera = 200,
    ancho_prev = 40,
    ancho_actual = 40,
    ancho_dif = 40,
    ancho_var = 40,
    ruta_base = NULL,
    nombre_archivo = NULL,
    guardar = TRUE
) {

  tabla <- generar_tabla_anual_simple_operativa(
    fecha_corte = fecha_corte,
    modo = modo,
    capturas_comunas = capturas_comunas,
    recuperaciones_carros_motos = recuperaciones_carros_motos,
    recuperaciones_celulares = recuperaciones_celulares,
    incautaciones = incautaciones
  )

  tabla_gt <- tabla_gt_estilo_operativa(
    tabla,
    ancho_primera = ancho_primera,
    ancho_prev = ancho_prev,
    ancho_actual = ancho_actual,
    ancho_dif = ancho_dif,
    ancho_var = ancho_var
  )

  if (guardar && !is.null(ruta_base) && !is.null(nombre_archivo)) {
    guardar_tabla_gt(
      tabla_gt,
      tabla,
      ruta_base,
      nombre_archivo
    )
  }

  return(tabla_gt)
}

#-----------TABLAS ATLAS OPERATIVO-----------

#' @export
generar_tabla_simple_atlas <- function(
    fecha_corte,
    modo = 1,
    atlas_operativo = NULL,
    n_top = 20
) {
  
  fecha_corte   <- as.Date(fecha_corte)
  inicio_anio   <- as.Date(paste0(lubridate::year(fecha_corte), "-01-01"))
  inicio_mes    <- as.Date(format(fecha_corte, "%Y-%m-01"))
  dia_semana    <- lubridate::wday(fecha_corte, week_start = 6)
  inicio_semana <- fecha_corte - lubridate::days(dia_semana - 1)
  
  label_semana <- "Última semana"
  label_mes    <- "Mes corrido"
  label_anio   <- "Año corrido"
  
  df_semana <- atlas_operativo %>% dplyr::filter(fecha_actividad >= inicio_semana & fecha_actividad <= fecha_corte)
  df_mes    <- atlas_operativo %>% dplyr::filter(fecha_actividad >= inicio_mes    & fecha_actividad <= fecha_corte)
  df_anio   <- atlas_operativo %>% dplyr::filter(fecha_actividad >= inicio_anio   & fecha_actividad <= fecha_corte)
  
  # ---- MODO 1: Tipo de actividad ----
  if (modo == 1) {
    
    recodificar <- function(df) {
      df %>%
        dplyr::mutate(
          Actividad = dplyr::case_when(
            tipo_intervencion == "Intervención"  & subtipo == "Establecimientos"                               ~ "Intervención a establecimientos",
            tipo_intervencion == "Plan"          & subtipo == "Prevención contra el hurto"                     ~ "Plan prevención hurto",
            tipo_intervencion == "Puesto de control"                                                           ~ "Puesto de control",
            tipo_intervencion == "Desmonte de cambuches y recolección de basuras"                              ~ "Desmonte de cambuches",
            tipo_intervencion == "Intervención"  & subtipo == "Especial"                                       ~ "Intervención especial",
            tipo_intervencion == "Plan"          & subtipo == "Parques"                                        ~ "Plan en parques",
            tipo_intervencion == "Intervención"  & subtipo %in% c("Interistitucional","Interinstitucional")    ~ "Intervención interinstitucional",
            tipo_intervencion == "Recorrido"     & subtipo == "Barrial"                                        ~ "Recorrido barrial",
            tipo_intervencion == "Operativo"     & subtipo == "Especial"                                       ~ "Operativo especial",
            tipo_intervencion == "Acción integral"                                                             ~ "Acción integral",
            tipo_intervencion == "Estupefacientes"                                                             ~ "Operativo estupefacientes",
            tipo_intervencion == "Verificación de queja"                                                       ~ "Verificación de queja",
            tipo_intervencion == "Operativo"     & subtipo == "Microterritorial"                               ~ "Operativo microterritorial",
            tipo_intervencion == "Comando situacional"                                                         ~ "Comando situacional",
            tipo_intervencion == "Plan"          & subtipo == "Piques ilegales"                                ~ "Plan piques ilegales",
            tipo_intervencion == "Plan"          & subtipo == "Entornos escolares"                             ~ "Plan entornos escolares",
            tipo_intervencion == "Plan"          & subtipo == "Chatarrerías"                                   ~ "Plan chatarrerías",
            tipo_intervencion == "Movilidad"     & subtipo == "Control estacionamiento"                        ~ "Control de estacionamiento",
            tipo_intervencion == "Loteo ilegal"  & subtipo == "Construcciónes ilegales"                        ~ "Loteo ilegal – construcciones",
            tipo_intervencion == "Loteo ilegal"  & subtipo == "Informe técnico y acciones preventivas"         ~ "Loteo ilegal – informe técnico",
            tipo_intervencion == "Evento ciudad" & subtipo == "Alumbrado"                                      ~ "Evento ciudad – alumbrado",
            tipo_intervencion == "Ruido"         & subtipo == "Medición de ruido"                              ~ "Medición de ruido",
            TRUE ~ paste0(tipo_intervencion, ifelse(!is.na(subtipo), paste0(" – ", subtipo), ""))
          )
        ) %>%
        dplyr::group_by(Actividad) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop")
    }
    
    t_semana <- recodificar(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- recodificar(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- recodificar(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Actividad") %>%
      dplyr::full_join(t_anio, by = "Actividad") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::arrange(dplyr::desc(.data[[label_anio]]))
    
    if (!is.null(n_top) && nrow(tabla) > n_top) {
      otras <- tabla[(n_top + 1):nrow(tabla), ] %>%
        dplyr::summarise(
          Actividad      = "Otras",
          !!label_semana := sum(.data[[label_semana]], na.rm = TRUE),
          !!label_mes    := sum(.data[[label_mes]],    na.rm = TRUE),
          !!label_anio   := sum(.data[[label_anio]],   na.rm = TRUE)
        )
      tabla <- dplyr::bind_rows(tabla[1:n_top, ], otras)
    }
    
    return(tabla)
  }
  
  # ---- MODO 2: Problemáticas ----
  if (modo == 2) {
    
    explotar_probs <- function(df) {
      df %>%
        dplyr::filter(!is.na(problematicas_lista)) %>%
        tidyr::unnest(problematicas_lista) %>%
        dplyr::rename(item = problematicas_lista) %>%
        dplyr::mutate(item = trimws(item)) %>%
        dplyr::filter(item != "") %>%
        dplyr::mutate(
          item = dplyr::case_when(
            item == "Establecimientos de venta y consumo de licor problemáticos" ~ "Venta y consumo de licor problemático",
            item == "Concentración de escombros, basuras y residuos de gran volumen (colchones, muebles)" ~ "Concentración de escombros",
            item == "Cooptación de servicios públicos por grupos ilegales" ~ "Cooptación de servicios públicos",
            TRUE ~ item
          )
        ) %>%
        dplyr::group_by(Problemática = item) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop")
    }
    
    t_semana <- explotar_probs(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- explotar_probs(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- explotar_probs(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Problemática") %>%
      dplyr::full_join(t_anio, by = "Problemática") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::arrange(dplyr::desc(.data[[label_anio]]))
    
    if (!is.null(n_top) && nrow(tabla) > n_top) {
      otras <- tabla[(n_top + 1):nrow(tabla), ] %>%
        dplyr::summarise(
          `Problemática` = "Otras",
          !!label_semana := sum(.data[[label_semana]], na.rm = TRUE),
          !!label_mes    := sum(.data[[label_mes]],    na.rm = TRUE),
          !!label_anio   := sum(.data[[label_anio]],   na.rm = TRUE)
        )
      tabla <- dplyr::bind_rows(tabla[1:n_top, ], otras)
    }
    
    return(tabla)
  }
  # ---- MODO 3: Resultados ----
  if (modo == 3) {
    
    extraer_resultados <- function(df) {
      resultado <- df %>%
        dplyr::filter(!is.na(resultados_detalle)) %>%
        dplyr::mutate(
          res = purrr::map(resultados_detalle, function(x) {
            if (is.na(x)) return(NULL)
            tryCatch({
              d <- jsonlite::fromJSON(x)
              purrr::imap_dfr(d, function(subcats, cat) {
                if (is.list(subcats) || is.numeric(subcats)) {
                  tibble::tibble(
                    indicador = names(subcats),
                    valor     = as.numeric(unlist(subcats))
                  )
                }
              })
            }, error = function(e) NULL)
          })
        ) %>%
        tidyr::unnest(cols = res)
      
      if (nrow(resultado) == 0 || !"indicador" %in% names(resultado)) {
        return(tibble::tibble(Resultado = character(), n = numeric()))
      }
      
      resultado %>%
        dplyr::mutate(
          indicador = dplyr::case_when(
            indicador == "Comparendos de tránsito (movilidad)"                                             ~ "Comparendos de tránsito",
            indicador == "Comparendos a nacionales - CNSCC"                                                ~ "Comparendos a nacionales",
            indicador == "Comparendos a extranjeros - CNSCC"                                               ~ "Comparendos a extranjeros",
            indicador == "Actas de incautación - retiro de venta ambulante no autorizada y sensibilizados" ~ "Actas de incautación - retiro de venta ambulante",
            indicador == "Traslado de elementos por EMVARIAS - Toneladas"                                  ~ "Traslado de elementos por EMVARIAS",
            indicador == "Armas de fuego (traumáticas)"                                                    ~ "Armas de fuego incautadas",
            indicador == "Armas blancas"                                                    ~ "Armas blancas incautadas",
            indicador == "Botellas de licor incautado (fraudulento - contrabando)"                         ~ "Botellas de licor incautado",
            indicador == "Sustancias psicoactivas (SPA) - Gramos"                                          ~ "Sustancias psicoactivas - Gramos",
            indicador == "Control y requisa a extranjeros en busca de servicios sexuales"                  ~ "Control y requisa a extranjeros",
            indicador == "Traslados por prevención para verificación de derechos NNA"                      ~ "Traslados por prevención NNA",
            indicador == "Beneficiadas"                          ~ "Personas beneficiadas",
            indicador == "Registradas"                           ~ "Personas registradas",
            indicador == "Capturadas"                            ~ "Personas capturadas",
            indicador == "Sensibilizados"                        ~ "Habitantes de calle sensibilizados",
            indicador == "Sensibilización"                       ~ "Sensibilización espacio público",
            indicador == "Trasladas al centro día"               ~ "Traslados al centro día",
            indicador == "Otro (Campo abierto)"                                                            ~ "Otro",
            TRUE ~ indicador
          )
        ) %>%
        dplyr::filter(indicador != "Otro") %>%
        dplyr::group_by(Resultado = indicador) %>%
        dplyr::summarise(n = sum(valor, na.rm = TRUE), .groups = "drop")
    }
    
    t_semana <- extraer_resultados(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- extraer_resultados(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- extraer_resultados(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Resultado") %>%
      dplyr::full_join(t_anio, by = "Resultado") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::arrange(dplyr::desc(.data[[label_anio]]))
    
    return(tabla)
  }
  # ---- MODO 4: Comunas ----
  if (modo == 4) {
    
    contar_comunas <- function(df) {
      df %>%
        dplyr::mutate(
          Comuna = dplyr::case_when(
            codigo_comuna_estimada == "1"  ~ "01 Popular",
            codigo_comuna_estimada == "2"  ~ "02 Santa Cruz",
            codigo_comuna_estimada == "3"  ~ "03 Manrique",
            codigo_comuna_estimada == "4"  ~ "04 Aranjuez",
            codigo_comuna_estimada == "5"  ~ "05 Castilla",
            codigo_comuna_estimada == "6"  ~ "06 Doce de Octubre",
            codigo_comuna_estimada == "7"  ~ "07 Robledo",
            codigo_comuna_estimada == "8"  ~ "08 Villa Hermosa",
            codigo_comuna_estimada == "9"  ~ "09 Buenos Aires",
            codigo_comuna_estimada == "10" ~ "10 La Candelaria",
            codigo_comuna_estimada == "11" ~ "11 Laureles Estadio",
            codigo_comuna_estimada == "12" ~ "12 La América",
            codigo_comuna_estimada == "13" ~ "13 San Javier",
            codigo_comuna_estimada == "14" ~ "14 El Poblado",
            codigo_comuna_estimada == "15" ~ "15 Guayabal",
            codigo_comuna_estimada == "16" ~ "16 Belén",
            codigo_comuna_estimada == "50" ~ "50 San Sebastián de Palmitas",
            codigo_comuna_estimada == "60" ~ "60 San Cristóbal",
            codigo_comuna_estimada == "70" ~ "70 Altavista",
            codigo_comuna_estimada == "80" ~ "80 San Antonio de Prado",
            codigo_comuna_estimada == "90" ~ "90 Santa Elena",
            TRUE ~ "Sin dato"
          )
        ) %>%
        dplyr::group_by(Comuna) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
        dplyr::arrange(Comuna)
    }
    
    t_semana <- contar_comunas(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- contar_comunas(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- contar_comunas(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Comuna") %>%
      dplyr::full_join(t_anio, by = "Comuna") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::filter(.data[[label_anio]] > 0) %>%
      dplyr::arrange(Comuna)
    
    return(tabla)
  }
  # ---- MODO 5: Entidades articuladas ----
  if (modo == 5) {
    
    explotar_entidades <- function(df) {
      df %>%
        dplyr::filter(!is.na(entidades), entidades != "") %>%
        dplyr::mutate(item = strsplit(as.character(entidades), ",")) %>%
        tidyr::unnest(item) %>%
        dplyr::mutate(item = trimws(item)) %>%
        dplyr::filter(item != "") %>%
        dplyr::group_by(Entidad = item) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop")
    }
    
    t_semana <- explotar_entidades(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- explotar_entidades(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- explotar_entidades(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Entidad") %>%
      dplyr::full_join(t_anio, by = "Entidad") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::arrange(dplyr::desc(.data[[label_anio]]))
    
    if (!is.null(n_top) && nrow(tabla) > n_top) {
      otras <- tabla[(n_top + 1):nrow(tabla), ] %>%
        dplyr::summarise(
          Entidad        = "Otras",
          !!label_semana := sum(.data[[label_semana]], na.rm = TRUE),
          !!label_mes    := sum(.data[[label_mes]],    na.rm = TRUE),
          !!label_anio   := sum(.data[[label_anio]],   na.rm = TRUE)
        )
      tabla <- dplyr::bind_rows(tabla[1:n_top, ], otras)
    }
    
    return(tabla)
  }
  # ---- MODO 6: Establecimientos ----
  if (modo == 6) {
    
    preparar_establecimientos <- function(df) {
      df %>%
        dplyr::filter(!is.na(tipo_establecimiento) & tipo_establecimiento != "") %>%
        dplyr::mutate(
          motivo_corto = dplyr::case_when(
            is.na(motivo_cierre_articulo) | motivo_cierre_articulo == "" ~ "No aplica",
            TRUE ~ trimws(sub("\\s*-.*", "", motivo_cierre_articulo))
          ),
          tipo_cierre_clean = dplyr::case_when(
            is.na(tipo_cierre) | tipo_cierre == "" | tipo_cierre == "No aplica" ~ "Sin cierre",
            TRUE ~ tipo_cierre
          ),
          tipo_cierre_clean = stringr::str_remove(tipo_cierre_clean, " de Actividades$"),
          tipo_cierre_clean = stringr::str_remove(tipo_cierre_clean, " de la actividad$")
        ) %>%
        dplyr::group_by(
          `Tipo de establecimiento` = tipo_establecimiento,
          `Tipo de cierre`          = tipo_cierre_clean,
          `Artículo`                = motivo_corto
        ) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
        dplyr::arrange(`Tipo de establecimiento`, `Tipo de cierre`, `Artículo`)
    }
    
    t_semana <- preparar_establecimientos(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- preparar_establecimientos(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- preparar_establecimientos(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = c("Tipo de establecimiento", "Tipo de cierre", "Artículo")) %>%
      dplyr::full_join(t_anio, by = c("Tipo de establecimiento", "Tipo de cierre", "Artículo")) %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::arrange(`Tipo de establecimiento`, `Tipo de cierre`, `Artículo`)
    
    return(tabla)
  }
  # ---- MODO 7: Barrios ----
  if (modo == 7) {
    
    contar_barrios <- function(df) {
      df %>%
        dplyr::mutate(
          Barrio = dplyr::if_else(is.na(barrio_estimado) | barrio_estimado == "", "Sin dato", barrio_estimado)
        ) %>%
        dplyr::group_by(Barrio) %>%
        dplyr::summarise(n = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
        dplyr::arrange(Barrio)
    }
    
    t_semana <- contar_barrios(df_semana) %>% dplyr::rename(!!label_semana := n)
    t_mes    <- contar_barrios(df_mes)    %>% dplyr::rename(!!label_mes    := n)
    t_anio   <- contar_barrios(df_anio)   %>% dplyr::rename(!!label_anio   := n)
    
    tabla <- t_semana %>%
      dplyr::full_join(t_mes,  by = "Barrio") %>%
      dplyr::full_join(t_anio, by = "Barrio") %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~dplyr::coalesce(.x, 0L))) %>%
      dplyr::filter(.data[[label_anio]] > 0) %>%
      dplyr::arrange(Barrio)
    
    return(tabla)
  }  
}

#' @export
tabla_gt_estilo_atlas <- function(tabla,
                                  ancho_primera = 220,
                                  ancho_semana  = 60,
                                  ancho_mes     = 60,
                                  ancho_anio    = 60,
                                  titulo        = NULL) {
  
  if (!is.null(titulo)) {
    names(tabla)[1] <- titulo
  }
  
  primera_col <- names(tabla)[1]
  col_semana  <- names(tabla)[2]
  col_mes     <- names(tabla)[3]
  col_anio    <- names(tabla)[4]
  
  f1 <- rlang::new_formula(rlang::sym(primera_col), gt::px(ancho_primera))
  f2 <- rlang::new_formula(rlang::sym(col_semana),  gt::px(ancho_semana))
  f3 <- rlang::new_formula(rlang::sym(col_mes),     gt::px(ancho_mes))
  f4 <- rlang::new_formula(rlang::sym(col_anio),    gt::px(ancho_anio))
  
  tabla %>%
    gt::gt() %>%
    
    gt::tab_style(
      style = gt::cell_fill(color = "#002060"),
      locations = gt::cells_column_labels(columns = gt::everything())
    ) %>%
    
    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "left"),
      locations = gt::cells_column_labels(columns = primera_col)
    ) %>%
    
    gt::tab_style(
      style = gt::cell_text(weight = "bold", color = "white", align = "center"),
      locations = gt::cells_column_labels(columns = c(col_semana, col_mes, col_anio))
    ) %>%
    
    gt::tab_style(
      style = gt::cell_fill(color = "#E46C0A"),
      locations = gt::cells_column_labels(columns = col_semana)
    ) %>%
    
    gt::tab_style(
      style = gt::cell_fill(color = "#00B0F0"),
      locations = gt::cells_column_labels(columns = col_mes)
    ) %>%
    
    gt::tab_style(
      style = gt::cell_fill(color = "#70AD47"),
      locations = gt::cells_column_labels(columns = col_anio)
    ) %>%
    
    gt::tab_options(
      table.font.size                   = 9,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    
    gt::fmt_number(
      columns = c(col_semana, col_mes, col_anio),
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%
    
    gt::tab_style(
      style = gt::cell_text(align = "left"),
      locations = gt::cells_body(columns = primera_col)
    ) %>%
    
    gt::tab_style(
      style = gt::cell_text(align = "center"),
      locations = gt::cells_body(columns = c(col_semana, col_mes, col_anio))
    ) %>%
    
    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black", weight = gt::px(1)
      ),
      locations = gt::cells_body()
    ) %>%
    
    gt::tab_style(
      style = gt::cell_borders(
        sides = c("top","bottom","left","right"),
        color = "black", weight = gt::px(1)
      ),
      locations = gt::cells_column_labels()
    ) %>%
    
    gt::cols_width(f1, f2, f3, f4)
}

#' @export
generar_tabla_html_atlas_establecimientos <- function(
    fecha_corte,
    atlas_operativo = NULL,
    ruta_base       = NULL,
    nombre_archivo  = "atlas_establecimientos",
    ancho_tipo      = 130,
    ancho_cierre    = 100,
    ancho_art       = 60,
    ancho_semana    = 60,
    ancho_mes       = 60,
    ancho_anio      = 60,
    titulo          = "Tipo de establecimiento"
) {
  if (is.null(ruta_base)) ruta_base <- dirname(rstudioapi::getSourceEditorContext()$path)
  
  tabla <- generar_tabla_simple_atlas(
    fecha_corte     = fecha_corte,
    modo            = 6,
    atlas_operativo = atlas_operativo
  )
  
  col_semana  <- names(tabla)[4]
  col_mes     <- names(tabla)[5]
  col_anio    <- names(tabla)[6]
  ancho_total <- ancho_tipo + ancho_cierre + ancho_art + ancho_semana + ancho_mes + ancho_anio
  
  fmt_num <- function(x) format(round(as.numeric(x)), big.mark = ".", scientific = FALSE)
  
  tabla <- tabla %>%
    dplyr::mutate(
      tipo_est_orig    = `Tipo de establecimiento`,
      tipo_cierre_orig = `Tipo de cierre`
    ) %>%
    dplyr::group_by(tipo_est_orig) %>%
    dplyr::mutate(
      rowspan_tipo = dplyr::n(),
      idx_tipo     = dplyr::row_number()
    ) %>%
    dplyr::group_by(tipo_est_orig, tipo_cierre_orig) %>%
    dplyr::mutate(
      rowspan_cierre = dplyr::n(),
      idx_cierre     = dplyr::row_number()
    ) %>%
    dplyr::ungroup()
  
  filas_html <- purrr::pmap_chr(tabla, function(tipo_est_orig, tipo_cierre_orig,
                                                rowspan_tipo, idx_tipo,
                                                rowspan_cierre, idx_cierre,
                                                `Artículo`, ...) {
    extra  <- list(...)
    semana <- fmt_num(extra[[col_semana]])
    mes    <- fmt_num(extra[[col_mes]])
    anio   <- fmt_num(extra[[col_anio]])
    
    td_tipo <- if (idx_tipo == 1) {
      paste0("<td rowspan='", rowspan_tipo, "' style='text-align:left;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_tipo, "px;max-width:", ancho_tipo, "px;overflow:hidden;'>", tipo_est_orig, "</td>")
    } else ""
    
    td_cierre <- if (idx_cierre == 1) {
      paste0("<td rowspan='", rowspan_cierre, "' style='text-align:left;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_cierre, "px;max-width:", ancho_cierre, "px;overflow:hidden;'>", tipo_cierre_orig, "</td>")
    } else ""
    
    paste0(
      "<tr>",
      td_tipo,
      td_cierre,
      "<td style='text-align:center;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_art,    "px;'>", `Artículo`, "</td>",
      "<td style='text-align:center;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_semana, "px;'>", semana,     "</td>",
      "<td style='text-align:center;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_mes,    "px;'>", mes,        "</td>",
      "<td style='text-align:center;vertical-align:middle;padding:1px 5px;border:1px solid black;width:", ancho_anio,   "px;'>", anio,       "</td>",
      "</tr>"
    )
  })
  
  html <- paste0('
<!DOCTYPE html>
<html>
<head>
<meta charset="UTF-8">
<style>
  body { font-family: Arial, sans-serif; font-size: 8pt; margin: 10px; }
  table { border-collapse: collapse; table-layout: fixed; width: ', ancho_total, 'px; }
  td, th { white-space: nowrap; line-height: 1; }
  th { padding: 3px 8px; border: 1px solid black; font-weight: bold; color: white; text-align: center; }
</style>
</head>
<body>
<table>
  <thead>
    <tr>
      <th style="background:#002060; text-align:left; width:', ancho_tipo,   'px;">', titulo,     '</th>
      <th style="background:#002060; width:',            ancho_cierre, 'px;">Tipo de cierre</th>
      <th style="background:#002060; width:',            ancho_art,    'px;">Artículo</th>
      <th style="background:#70AD47; width:',            ancho_semana, 'px;">', col_semana, '</th>
      <th style="background:#00B0F0; width:',            ancho_mes,    'px;">', col_mes,    '</th>
      <th style="background:#E46C0A; width:',            ancho_anio,   'px;">', col_anio,   '</th>
    </tr>
  </thead>
  <tbody>
  ', paste(filas_html, collapse = "\n"), '
  </tbody>
</table>
</body>
</html>
')
  
  ruta_html <- file.path(ruta_base, paste0(nombre_archivo, ".html"))
  ruta_pdf  <- file.path(ruta_base, paste0(nombre_archivo, ".pdf"))
  
  writeLines(html, ruta_html, useBytes = TRUE)
  imprimir_html_pdf(ruta_html, output = ruta_pdf, timeout = 120)
  
  ruta_tmp <- file.path(ruta_base, paste0(nombre_archivo, "_tmp.pdf"))
  system(paste("pdfcrop", shQuote(ruta_pdf), shQuote(ruta_tmp)))
  file.copy(ruta_tmp, ruta_pdf, overwrite = TRUE)
  file.remove(ruta_tmp)
  
  invisible(html)
}

#' @export
generar_tabla_completa_atlas <- function(
    fecha_corte,
    modo = 1,
    atlas_operativo = NULL,
    n_top = 20,
    ancho_primera = 240,
    ancho_semana  = 65,
    ancho_mes     = 65,
    ancho_anio    = 65,
    ruta_base      = NULL,
    nombre_archivo = NULL,
    guardar        = TRUE,
    titulo         = NULL
) {
  
  tabla <- generar_tabla_simple_atlas(
    fecha_corte     = fecha_corte,
    modo            = modo,
    atlas_operativo = atlas_operativo,
    n_top           = n_top
  )
  
  tabla_gt <- tabla_gt_estilo_atlas(
    tabla,
    ancho_primera = ancho_primera,
    ancho_semana  = ancho_semana,
    ancho_mes     = ancho_mes,
    ancho_anio    = ancho_anio,
    titulo        = titulo
  )
  
  if (guardar && !is.null(ruta_base) && !is.null(nombre_archivo)) {
    guardar_tabla_gt(tabla_gt, tabla, ruta_base, nombre_archivo)
  }
  
  return(tabla_gt)
}

#' @export
generar_mapa_atlas <- function(
    fecha_corte,
    atlas_operativo = NULL,
    barrio_shape    = NULL,
    comuna_shape    = NULL,
    ruta_base       = NULL,
    nombre_archivo  = "mapa_actividades"
) {
  if (is.null(ruta_base)) ruta_base <- dirname(rstudioapi::getSourceEditorContext()$path)
  
  fecha_corte <- as.Date(fecha_corte)
  inicio_anio <- as.Date(paste0(lubridate::year(fecha_corte), "-01-01"))
  
  df_anio <- atlas_operativo %>%
    dplyr::filter(fecha_actividad >= inicio_anio & fecha_actividad <= fecha_corte)
  
  conteo_barrio <- df_anio %>%
    dplyr::filter(!is.na(codigo_barrio_estimado)) %>%
    dplyr::group_by(CODIGO = codigo_barrio_estimado) %>%
    dplyr::summarise(actividades = sum(cantidad, na.rm = TRUE), .groups = "drop")
  
  mapa <- barrio_shape %>%
    dplyr::left_join(conteo_barrio, by = "CODIGO")
  
  plot <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = mapa,
      ggplot2::aes(fill = actividades),
      alpha = 1
    ) +
    ggplot2::geom_sf(
      data = comuna_shape,
      color = "black", linewidth = 0.4, fill = NA
    ) +
    ggplot2::geom_sf_text(
      data = comuna_shape,
      ggplot2::aes(label = NOMBRE),
      check_overlap = TRUE, size = 2, color = "black"
    ) +
    ggplot2::scale_fill_gradientn(
      name     = "Actividades",
      colours  = c("#c7e9c0", "#74c476", "#41ab5d", "#238b45", "#00441b"),
      trans    = "log1p",
      breaks   = c(1, 2, 4, 7, 12),
      labels   = c("1", "2", "4", "7", "12"),
      na.value = "#d9d9d9"
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "white", color = NA))
  
  ggplot2::ggsave(
    plot,
    filename = file.path(ruta_base, paste0(nombre_archivo, ".jpg")),
    width  = 21,
    height = 21,
    units  = "cm",
    dpi    = 300
  )
  
  invisible(plot)
}


#-----------GRÁFICO ANUAL-----------
#' @export
calcular_predicciones <- function(df, fecha_anio_actual){

  fecha_anio_actual <- as.Date(fecha_anio_actual)

  fecha_anio_actual_inicio <- as.Date(paste0(format(fecha_anio_actual, "%Y"), "-01-01"))
  fecha_mes_actual_inicio  <- as.Date(paste0(format(fecha_anio_actual, "%Y"), "-", format(fecha_anio_actual, "%m"), "-01"))

  actual_anio <- df %>%
    dplyr::filter(as.Date(fecha_hecho) >= fecha_anio_actual_inicio,
                  as.Date(fecha_hecho) <= fecha_anio_actual) %>%
    dplyr::summarise(total = sum(cantidad, na.rm = TRUE)) %>%
    dplyr::pull(total)

  actual_mes <- df %>%
    dplyr::filter(as.Date(fecha_hecho) >= fecha_mes_actual_inicio,
                  as.Date(fecha_hecho) <= fecha_anio_actual) %>%
    dplyr::summarise(total = sum(cantidad, na.rm = TRUE)) %>%
    dplyr::pull(total)

  dias_anio <- as.numeric(fecha_anio_actual - fecha_anio_actual_inicio + 1)
  dias_mes  <- as.numeric(fecha_anio_actual - fecha_mes_actual_inicio + 1)

  prediccion_anio <- round(actual_anio * (365 / dias_anio))
  prediccion_mes  <- round(actual_mes * (30 / dias_mes))

  list(
    prediccion_anio = prediccion_anio,
    prediccion_mes  = prediccion_mes
  )
}

#' @export
grafico_anual <- function(
    delito,
    denuncias_delito,
    casos_anio,
    fecha_anio_actual,
    ruta_salida,
    n_anios = 7,
    nombre_archivo = NULL,
    margen_superior = 1.05
){
  #---------------- PREDICCIÓN ----------------#
  pred <- calcular_predicciones(
    df = denuncias_delito,
    fecha_anio_actual = fecha_anio_actual
  )
  prediccion <- pred$prediccion_anio
  #---------------- PARÁMETROS ----------------#
  mapa_columnas <- c(
    hurto_personas          = 2,
    hurto_carros            = 3,
    hurto_motos             = 4,
    hurto_residencias       = 5,
    hurto_comercio          = 6,
    hurto_celular           = 7,
    homicidios_casos        = 8,
    lesiones_personales     = 9,
    violencia_intrafamiliar = 10,
    extorsion               = 11,
    ruido_general           = 12,
    violencias_sexuales     = 13,
    ESCNNA                  = 14,
    sivigila                = 15,
    llamadas_ds             = 16,
    ruido_todo              = 17,
    ruido_negativos         = 18,
    ruido_sin_recurso       = 19,
    ruido_vivienda          = 20,
    ruido_ep                = 21,
    ruido_comercio          = 22
  )
  anio_actual_num <- lubridate::year(as.Date(fecha_anio_actual))
  anio_real <- anio_actual_num - 1
  anio_inicio <- anio_actual_num - n_anios + 1
  col_sel <- if (is.numeric(delito)) delito else mapa_columnas[[delito]]
  nombre_salida <- if (!is.null(nombre_archivo)) nombre_archivo else paste0("anual_", delito)
  #---------------- DATOS ----------------#
  denuncias_por_anio <- casos_anio %>%
    dplyr::filter(anio >= anio_inicio & anio <= anio_real) %>%
    dplyr::select(anio, !!col_sel) %>%
    dplyr::rename(cantidad = 2) %>%
    dplyr::mutate(
      anio = as.numeric(anio),
      cantidad = as.numeric(cantidad)
    ) %>%
    dplyr::bind_rows(
      data.frame(anio = anio_actual_num, cantidad = prediccion)
    )
  denuncias_continua <- denuncias_por_anio %>%
    dplyr::filter(anio <= anio_real)
  denuncias_punteada <- denuncias_por_anio %>%
    dplyr::filter(anio >= anio_real)
  #---------------- GRÁFICO ----------------#
  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = denuncias_continua,
      ggplot2::aes(x = anio, y = cantidad),
      color = "darkblue",
      size = 0.7
    ) +
    ggplot2::geom_line(
      data = denuncias_punteada,
      ggplot2::aes(x = anio, y = cantidad),
      color = "darkblue",
      size = 0.5,
      linetype = "dashed"
    ) +
    ggplot2::geom_point(
      data = denuncias_por_anio,
      ggplot2::aes(x = anio, y = cantidad),
      color = "darkblue",
      size = 6
    ) +
    ggplot2::geom_label(
      data = denuncias_por_anio,
      ggplot2::aes(
        x = anio,
        y = cantidad,
        label = scales::label_number(big.mark = ".", decimal.mark = ",")(cantidad)
      ),
      vjust = -1,
      family = "Arial",
      size = 6,
      fill = "white",
      fontface = "bold",
      label.padding = grid::unit(0.2, "lines"),
      label.r = grid::unit(0, "lines"),
      label.size = 0,
      color = "darkblue"
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq(anio_inicio, anio_actual_num, by = 1)
    ) +
    ggplot2::expand_limits(
      y = max(denuncias_por_anio$cantidad) * margen_superior
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(family = "Arial", size = 14),
      axis.ticks.x = ggplot2::element_line(),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_line(color = "gray", size = 0.5),
      panel.grid = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = "white"),
      plot.background = ggplot2::element_rect(fill = "white", color = "white"),
      legend.position = "none"
    )
  #---------------- GUARDAR ----------------#
  ggplot2::ggsave(
    file.path(ruta_salida, paste0(nombre_salida, ".pdf")),
    p,
    width = 10,
    height = 6,
    device = cairo_pdf
  )
  return(p)
}

#' @export
grafico_mensual <- function(
    delito,
    denuncias_delito,
    fecha_anio_actual,
    ruta_salida,
    nombre_archivo = NULL
){
  fecha_anio_actual <- as.Date(fecha_anio_actual)
  #---------------- PREDICCIÓN ----------------#
  pred <- calcular_predicciones(
    df = denuncias_delito,
    fecha_anio_actual = fecha_anio_actual
  )
  prediccion_mes <- pred$prediccion_mes
  #---------------- FECHAS ----------------#
  anio_actual_num <- as.numeric(format(fecha_anio_actual, "%Y"))
  anio_previo_num <- anio_actual_num - 1
  anio_actual_lbl <- as.character(anio_actual_num)
  anio_previo_lbl <- as.character(anio_previo_num)
  fecha_anio_actual_inicio <- as.Date(paste0(anio_actual_lbl, "-01-01"))
  fecha_anio_previo_inicio <- as.Date(paste0(anio_previo_lbl, "-01-01"))
  fecha_mes_actual_inicio <- as.Date(paste0(format(fecha_anio_actual, "%Y"), "-", format(fecha_anio_actual, "%m"), "-01"))
  mes_anterior            <- seq.Date(fecha_mes_actual_inicio, length.out = 2, by = "-1 month")[2]
  mes_dic_previo          <- seq.Date(fecha_anio_actual_inicio, length.out = 2, by = "-1 month")[2]
  #---------------- DATOS ----------------#
  denuncias_mes <- denuncias_delito %>%
    dplyr::filter(as.Date(fecha_hecho) >= fecha_anio_previo_inicio) %>%
    dplyr::mutate(Mes = lubridate::floor_date(as.Date(fecha_hecho), "month")) %>%
    dplyr::group_by(Mes) %>%
    dplyr::summarise(Cantidad = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
    tidyr::complete(
      Mes = seq(fecha_anio_previo_inicio, fecha_anio_actual, by = "month"),
      fill = list(Cantidad = 0)
    ) %>%
    dplyr::arrange(Mes) %>%
    dplyr::ungroup()
  denuncias_mes$Cantidad[nrow(denuncias_mes)] <- prediccion_mes
  #---------------- SUBCONJUNTOS ----------------#
  denuncias_continua_prev <- denuncias_mes %>%
    dplyr::filter(Mes < fecha_anio_actual_inicio)
  denuncias_continua_curr <- denuncias_mes %>%
    dplyr::filter(Mes >= mes_dic_previo & Mes <= mes_anterior)
  denuncias_punteada <- denuncias_mes %>%
    dplyr::filter(Mes >= mes_anterior)
  #---------------- GRÁFICO ----------------#
  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = denuncias_continua_prev,
      ggplot2::aes(x = Mes, y = Cantidad, color = anio_previo_lbl),
      size = 0.7
    ) +
    ggplot2::geom_line(
      data = denuncias_continua_curr,
      ggplot2::aes(x = Mes, y = Cantidad, color = anio_actual_lbl),
      size = 0.7
    ) +
    ggplot2::geom_line(
      data = denuncias_punteada,
      ggplot2::aes(x = Mes, y = Cantidad, color = anio_actual_lbl),
      size = 0.7,
      linetype = "dashed"
    ) +
    ggplot2::geom_point(
      data = denuncias_mes,
      ggplot2::aes(x = Mes, y = Cantidad, color = anio_actual_lbl),
      size = 3
    ) +
    ggplot2::geom_point(
      data = denuncias_continua_prev,
      ggplot2::aes(x = Mes, y = Cantidad, color = anio_previo_lbl),
      size = 3
    ) +
    ggplot2::geom_label(
      data = denuncias_mes,
      ggplot2::aes(
        x = Mes, y = Cantidad,
        label = scales::label_number(big.mark = ".", decimal.mark = ",")(Cantidad)
      ),
      vjust = -1, family = "Arial Narrow", size = 5,
      fill = "white", fontface = "bold",
      label.padding = grid::unit(0, "lines"),
      label.r = grid::unit(0, "lines"),
      label.size = 0,
      color = "#00B0F0"
    ) +
    ggplot2::geom_label(
      data = denuncias_continua_prev,
      ggplot2::aes(
        x = Mes, y = Cantidad,
        label = scales::label_number(big.mark = ".", decimal.mark = ",")(Cantidad)
      ),
      vjust = -1, family = "Arial Narrow", size = 5,
      fill = "white", fontface = "bold",
      label.padding = grid::unit(0, "lines"),
      label.r = grid::unit(0, "lines"),
      label.size = 0,
      color = "#E46C0A"
    ) +
    ggplot2::scale_x_date(
      labels = scales::date_format("%B", locale = "es_ES"),
      breaks = "1 month"
    ) +
    ggplot2::scale_color_manual(
      values = stats::setNames(c("#E46C0A", "#00B0F0"), c(anio_previo_lbl, anio_actual_lbl)),
      breaks = c(anio_previo_lbl, anio_actual_lbl),
      labels = c(anio_previo_lbl, anio_actual_lbl)
    ) +
    ggplot2::expand_limits(y = max(denuncias_mes$Cantidad) * 1.1) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(family = "Arial", size = 18, angle = 45, hjust = 1),
      axis.ticks.x = ggplot2::element_line(),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_line(color = "gray", size = 0.5),
      panel.grid = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = "white"),
      plot.background = ggplot2::element_rect(fill = "white", color = "white"),
      plot.margin = ggplot2::margin(t = 10, r = 10, b = 10, l = 10),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 20)
    )
  #---------------- GUARDAR ----------------#
  nombre_salida <- if (!is.null(nombre_archivo)) nombre_archivo else paste0("mensual_", delito)
  ggplot2::ggsave(
    file.path(ruta_salida, paste0(nombre_salida, ".pdf")),
    p,
    width = 10,
    height = 6,
    device = cairo_pdf
  )
  return(p)
}

#' @export
# base_extorsion: en comunas se pasa extorsion_comuna; si no, usa la de la ciudad.
generar_resumen_delitos <- function(fecha_corte, base_extorsion = extorsion){

  calcular <- function(df, nombre){
    df %>%
      dplyr::mutate(Indicador = nombre) %>%
      generar_tabla_anual_simple(fecha_corte = fecha_corte,
                                 primera_col = "Indicador")
  }

  dplyr::bind_rows(
    calcular(homicidios_casos, "Homicidio"),
    calcular(hurto_personas, "Hurto a persona"),
    calcular(dplyr::filter(hurto_personas, modalidad == "Atraco"), "Total atraco"),
    calcular(hurto_motos, "Hurto de moto"),
    calcular(hurto_carros, "Hurto de carro"),
    calcular(hurto_residencias, "Hurto de residencia"),
    calcular(hurto_comercio, "Hurto a establecimiento comercial"),
    calcular(base_extorsion, "Extorsión"),
    calcular(lesiones_personales, "Lesiones personales"),
    calcular(violencia_intrafamiliar, "Violencia intrafamiliar")
  )
}

#' @export
generar_tabla_resumen_delitos <- function(
    fecha_corte,
    ruta_base = "Informes/NIA/General",
    nombre_archivo = "resumen",
    base_extorsion = extorsion
){

  tabla_resumen <- generar_resumen_delitos(fecha_corte, base_extorsion)

  tabla_gt <- tabla_gt_estilo_simple(
    tabla_resumen %>%
      dplyr::mutate(
        Indicador = dplyr::case_when(
          Indicador == "Total atraco" ~ paste0("\u00A0\u00A0\u00A0", "Total atraco"),
          TRUE ~ Indicador
        )
      ),
    titulo_primera_col = "Indicador",
    ancho_primera = 300, ancho_prev = 80, ancho_actual = 80, ancho_dif = 80, ancho_var = 80,
    tam_fuente = 14
  ) %>%
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(
        columns = "Indicador",
        rows = Indicador %in% c(
          "Homicidio",
          "Hurto a persona",
          "Hurto de moto",
          "Hurto de carro",
          "Hurto de residencia",
          "Hurto a establecimiento comercial",
          "Extorsión",
          "Lesiones personales",
          "Violencia intrafamiliar"
        )
      )
    )

  print(tabla_gt)

  ruta_html <- file.path(ruta_base, paste0(nombre_archivo, ".html"))
  ruta_pdf  <- file.path(ruta_base, paste0(nombre_archivo, ".pdf"))

  gt::gtsave(tabla_gt, ruta_html)

  imprimir_html_pdf(
    ruta_html,
    output = ruta_pdf
  )

  system(paste("pdfcrop", ruta_pdf, ruta_pdf))

  invisible(tabla_gt)
}

#' @export
generar_tabla_resumen_operatividad <- function(
    fecha_corte,
    capturas_comunas,
    recuperaciones_carros_motos,
    recuperaciones_celulares,
    incautaciones
){

  coerce_anio <- function(df) {
    dplyr::mutate(df, dplyr::across(dplyr::where(bit64::is.integer64), as.double))
  }
  
  capturas_comunas            <- coerce_anio(capturas_comunas)
  recuperaciones_carros_motos <- coerce_anio(recuperaciones_carros_motos)
  recuperaciones_celulares    <- coerce_anio(recuperaciones_celulares)
  incautaciones               <- coerce_anio(incautaciones)
  
  df_total <- dplyr::bind_rows(
    
    capturas_comunas %>%
      dplyr::mutate(Indicador = "Capturas total"),

    capturas_comunas %>%
      dplyr::filter(articulo %in% c("103. Homicidio","104A. Feminicidio")) %>%
      dplyr::mutate(Indicador = "Homicidio"),

    capturas_comunas %>%
      dplyr::filter(articulo %in% "239. Hurto") %>%
      dplyr::mutate(Indicador = "Hurto"),

    capturas_comunas %>%
      dplyr::filter(articulo %in% "244. Extorsión") %>%
      dplyr::mutate(Indicador = "Extorsión"),

    capturas_comunas %>%
      dplyr::filter(articulo %in% delitos_sexuales_articulos) %>%
      dplyr::mutate(Indicador = "Delitos sexuales"),

    capturas_comunas %>%
      dplyr::filter(articulo %in% escnna_articulos) %>%
      dplyr::mutate(Indicador = "ESCNNA"),

    recuperaciones_carros_motos %>%
      dplyr::filter(bien == "Moto") %>%
      dplyr::mutate(Indicador = "Recuperación de motos"),

    recuperaciones_carros_motos %>%
      dplyr::filter(bien == "Automóvil") %>%
      dplyr::mutate(Indicador = "Recuperación de carros"),

    recuperaciones_celulares %>%
      dplyr::mutate(Indicador = "Recuperación de celulares"),

    incautaciones %>%
      dplyr::mutate(Indicador = "Incautacion de armas de fuego"),

    capturas_comunas %>%
      dplyr::filter(!pais_nace %in% c("COLOMBIA","-")) %>%
      dplyr::mutate(Indicador = "Capturas total extranjeros"),

    capturas_comunas %>%
      dplyr::filter(!pais_nace %in% c("COLOMBIA","-"),
                    articulo %in% delitos_sexuales_articulos) %>%
      dplyr::mutate(Indicador = "Delitos sexuales "),

    capturas_comunas %>%
      dplyr::filter(!pais_nace %in% c("COLOMBIA","-"),
                    articulo %in% escnna_articulos) %>%
      dplyr::mutate(Indicador = "ESCNNA ")
  )

  tabla <- generar_tabla_anual_simple(
    df_total,
    fecha_corte = fecha_corte,
    primera_col = "Indicador"
  )

  orden <- c(
    "Capturas total",
    "Homicidio",
    "Hurto",
    "Extorsión",
    "Delitos sexuales",
    "ESCNNA",
    "Recuperación de motos",
    "Recuperación de carros",
    "Recuperación de celulares",
    "Incautacion de armas de fuego",
    "Capturas total extranjeros",
    "Delitos sexuales ",
    "ESCNNA "
  )

  tabla <- tabla %>%
    dplyr::mutate(Indicador = factor(Indicador, levels = orden)) %>%
    dplyr::arrange(Indicador)

  tabla
}

#' @export
estilizar_tabla_gt <- function(fecha_corte,
                               capturas_comunas = NULL,
                               recuperaciones_carros_motos = NULL,
                               recuperaciones_celulares = NULL,
                               incautaciones = NULL,
                               ruta_base = "Informes/NIA/General",
                               nombre_archivo = "resumen_operatividad",
                               tam_fuente=9) {
  
  resultado_final <- generar_tabla_resumen_operatividad(
    fecha_corte,
    capturas_comunas,
    recuperaciones_carros_motos,
    recuperaciones_celulares,
    incautaciones
  )
  
  
  anio_actual   <- lubridate::year(fecha_corte)
  anio_anterior <- anio_actual - 1
  
  col_anterior <- as.character(anio_anterior)
  col_actual   <- as.character(anio_actual)
  
  tabla_gt <- resultado_final %>%
    gt() %>%
    tab_style(
      style = cell_text(weight = "bold", color = "white"),
      locations = cells_column_labels(
        columns = c("Indicador", col_anterior, col_actual, "Dif", "Var%")
      )
    ) %>%
    tab_style(
      style = cell_fill(color = "#002060"),
      locations = cells_column_labels(
        columns = c("Indicador", col_anterior, col_actual, "Dif", "Var%")
      )
    ) %>%
    tab_style(
      style = cell_text(align = "center"),
      locations = cells_column_labels(
        columns = c(col_anterior, col_actual, "Dif", "Var%")
      )
    ) %>%
    tab_style(
      style = cell_fill(color = "#E46C0A"),
      locations = cells_column_labels(columns = all_of(col_anterior))
    ) %>%
    tab_style(
      style = cell_fill(color = "#00B0F0"),
      locations = cells_column_labels(columns = all_of(col_actual))
    ) %>%
    tab_options(
      table.font.size                   = tam_fuente,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_body(columns = "Indicador")
    ) %>%
    tab_style(
      style = cell_text(indent = px(10), weight = "normal"),
      locations = cells_body(
        columns = "Indicador",
        rows = Indicador %in% c(
          "Homicidio","Hurto","Extorsión",
          "Delitos sexuales","ESCNNA",
          "Delitos sexuales ","ESCNNA "
        )
      )
    ) %>%
    fmt_number(
      columns  = c(all_of(col_anterior), all_of(col_actual), "Dif"),
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%
    fmt_percent(
      columns  = "Var%",
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%
    tab_style(
      style = cell_fill(color = "#C6EFCE"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif > 0 | `Var%` > 0)
    ) %>%
    tab_style(
      style = cell_text(color = "#006100"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif > 0 | `Var%` > 0)
    ) %>%
    tab_style(
      style = cell_fill(color = "#FFC7CE"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif < 0 | `Var%` < 0)
    ) %>%
    tab_style(
      style = cell_text(color = "#9C0006"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif < 0 | `Var%` < 0)
    ) %>%
    tab_style(
      style = cell_fill(color = "#FFEB9C"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif == 0 | `Var%` == 0)
    ) %>%
    tab_style(
      style = cell_text(color = "#9C5700"),
      locations = cells_body(columns = c("Dif", "Var%"), rows = Dif == 0 | `Var%` == 0)
    ) %>%
    tab_style(
      style = cell_text(align = "center"),
      locations = cells_body()
    ) %>%
    tab_style(
      style = cell_text(align = "left"),
      locations = cells_body(columns = "Indicador")
    ) %>%
    tab_style(
      style = cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = px(1)),
      locations = cells_body()
    ) %>%
    tab_style(
      style = cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = px(1)),
      locations = cells_column_labels()
    )
  
  formulas_anchos <- list(
    as.formula("`Indicador` ~ px(300)"),
    as.formula(paste0("`", col_anterior, "` ~ px(80)")),
    as.formula(paste0("`", col_actual, "` ~ px(80)")),
    as.formula("`Dif` ~ px(80)"),
    as.formula("`Var%` ~ px(80)")
  )
  
  tabla_gt <- do.call(cols_width, c(list(.data = tabla_gt), formulas_anchos))
  
  ruta_html <- file.path(ruta_base, paste0(nombre_archivo, ".html"))
  ruta_pdf  <- file.path(ruta_base, paste0(nombre_archivo, ".pdf"))
  
  print(tabla_gt)
  
  gtsave(tabla_gt, ruta_html)
  
  imprimir_html_pdf(
    ruta_html,
    output = ruta_pdf
  )
  
  system(paste("pdfcrop", ruta_pdf, ruta_pdf))
  
  invisible(tabla_gt)
}

generar_tabla_jornadas <- function(
    denuncias_delito,
    fecha_corte,
    ruta_base = "Informes/Hurtos/Jornadas",
    nombre_archivo = "tabla_jornadas",
    guardar = TRUE
) {
  
  anio_actual        <- as.integer(format(as.Date(fecha_corte), "%Y"))
  inicio_anio_actual <- as.Date(paste0(anio_actual, "-01-01"))
  
  denuncias_agrupadas <- denuncias_delito %>%
    dplyr::filter(fecha_hecho >= inicio_anio_actual & fecha_hecho <= fecha_corte) %>%
    dplyr::filter(!is.na(jornada), jornada != "Sin dato") %>%
    dplyr::mutate(
      dia_semana = factor(
        c("Domingo","Lunes","Martes","Miércoles","Jueves","Viernes","Sábado")[lubridate::wday(fecha_hecho)],
        levels = c("Lunes","Martes","Miércoles","Jueves","Viernes","Sábado","Domingo")
      ),
      jornada = factor(jornada, levels = c("Madrugada","Mañana","Tarde","Noche"))
    ) %>%
    dplyr::group_by(dia_semana, jornada) %>%
    dplyr::summarise(cantidad = sum(cantidad, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from   = jornada,
      values_from  = cantidad,
      values_fill  = 0,
      names_expand = TRUE
    ) %>%
    dplyr::arrange(dia_semana) %>%
    dplyr::rename("Casos por día y jornada" = dia_semana)
  
  jornadas <- c("Madrugada", "Mañana", "Tarde", "Noche")
  todas    <- c("Casos por día y jornada", jornadas)
  
  tabla_gt <- denuncias_agrupadas %>%
    gt::gt() %>%
    gt::tab_style(
      style     = gt::cell_text(weight = "bold", color = "white", align = "center"),
      locations = gt::cells_column_labels(columns = jornadas)
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(weight = "bold", color = "white", align = "left"),
      locations = gt::cells_column_labels(columns = "Casos por día y jornada")
    ) %>%
    gt::tab_style(
      style     = gt::cell_fill(color = "#002060"),
      locations = gt::cells_column_labels(columns = gt::everything())
    ) %>%
    gt::cols_width(
      "Casos por día y jornada" ~ gt::px(120),
      "Madrugada"               ~ gt::px(55),
      "Mañana"                  ~ gt::px(45),
      "Tarde"                   ~ gt::px(45),
      "Noche"                   ~ gt::px(45)
    ) %>%
    gt::tab_options(
      table.font.size                   = 9,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    gt::fmt_number(
      columns  = jornadas,
      decimals = 0,
      use_seps = TRUE,
      sep_mark = ".",
      dec_mark = ","
    ) %>%
    gt::data_color(
      columns = jornadas,
      colors  = scales::col_numeric(
        palette = c("#1a9850","#66bd63","#a6d96a","#d9ef8b","#fee08b","#fdae61","#f46d43","#d73027"),
        domain  = range(denuncias_agrupadas[, jornadas], na.rm = TRUE)
      )
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(color = "black"),
      locations = gt::cells_body(columns = todas)
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(align = "center"),
      locations = gt::cells_body()
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(align = "left"),
      locations = gt::cells_body(columns = "Casos por día y jornada")
    ) %>%
    gt::tab_style(
      style     = gt::cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = gt::px(1)),
      locations = gt::cells_body()
    ) %>%
    gt::tab_style(
      style     = gt::cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = gt::px(1)),
      locations = gt::cells_column_labels()
    )
  
  if (guardar) {
    guardar_tabla_gt(tabla_gt, denuncias_agrupadas, ruta_base, nombre_archivo)
  }
  
  return(tabla_gt)
}

#-----------COMO VAMOS-----------


#-----------PAT-----------

#' @export
clasificar_problematicas <- function(llamadas, ruido, homicidios, medidas, lesiones = NULL) {
  grupos <- list(
    hurto_personas = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Hurto calificado", "Hurto simple o raponazo", "Hurto calificado en taxi",
        "Hurto calificado con arma de fuego", "Hurto calificado con arma cortopunzante",
        "Hurto calificado con otro tipo de arma", "Hurto calificado con violencia sobre los bienes",
        "Hurto calificado con arma contundente"
      )),
    
    hurto_residencia = llamadas %>%
      dplyr::filter(tipo_caso %in% c("Hurto residencia")),
    
    delito_sexual = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Violencia sexual", "Abuso sexual", "Acoso sexual",
        "Violencia sexual trata de personas", "Acceso carnal violento",
        "Trata de personas", "Induccion a la prostitucion", "Actos sexuales violentos",
        "Explotación sexual de niños. niñas y adolescentes -escnna",
        "Constrenimiento a la prostitucion", "Asesoria para casos de violacion"
      )),
    
    riña = llamadas %>%
      dplyr::filter(tipo_caso %in% c("Riña", "Riña con arma blanca", "Riña con arma de fuego")),
    
    ruido_parcial = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Perturbacion tranq. publica", "Perturbación por ruido en vivienda o unidad residencial",
        "Perturbación por ruido en establecimiento", "Perturbación por ruido en espacio público"
      )),
    ruido_total = ruido %>%
      dplyr::filter(
        tipo_caso %in% c(
          "Perturbacion tranq. publica", "Perturbación por ruido en vivienda o unidad residencial",
          "Perturbación por ruido en establecimiento", "Perturbación por ruido en espacio público"
        )
      ),
    ruido_no_atendido = ruido %>%
      dplyr::filter(
        tipo_caso %in% c(
          "Perturbacion tranq. publica", "Perturbación por ruido en vivienda o unidad residencial",
          "Perturbación por ruido en establecimiento", "Perturbación por ruido en espacio público"
        ),
        cierre == "Sin recurso disponible"
      ),
    
    vif = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Violencia intrafamiliar", "Violencia intrafamiliar conyugal",
        "Violencia intrafamiliar fraternal"
      )),
    
    hurto_motos = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Motocicleta hurtada", "Motocicleta hurtada por halado",
        "Motocicleta hurtada por atraco a mano armada", "Motocicleta hurtada por medio de engaño"
      )),
    
    consumo = llamadas %>%
      dplyr::filter(tipo_caso %in% c("Consumo de estupefacientes", "Expendio de estupefacientes")),
    
    hurto_vehiculo = llamadas %>%
      dplyr::filter(tipo_caso %in% c(
        "Vehiculo hurtado", "Vehiculo taxi hurtado", "Desvalijadores en accion",
        "Vehiculo hurtado por halado", "Vehiculo hurtado por medio de engaño",
        "Vehiculo taxi hurtado por medio de engaño"
      )),
    
    hurto_comercio = llamadas %>%
      dplyr::filter(tipo_caso %in% c("Hurto entidad comercial")),
    
    extorsion = llamadas %>%
      dplyr::filter(tipo_caso %in% c("Extorsion")),
    
    homicidio_convivencia = homicidios %>%
      dplyr::filter(grupo_caracterizacion == "Convivencia") %>%
      dplyr::mutate(
        anio = lubridate::year(fecha_hecho),
        mes  = lubridate::month(fecha_hecho)
      ),
    
    porte_armas = medidas %>%
      dplyr::filter(articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad."),
    
    tenencia_mascotas = medidas %>%
      dplyr::filter(articulo %in% c(
        "Artículo 124. Comportamientos que ponen en riesgo la convivencia por la tenencia de animales.",
        "Artículo 134. Comportamientos en la tenencia de caninos potencialmente peligrosos que afectan la seguridad de las personas y la convivencia."
      )),
    
    infracciones_urbanisticas = medidas %>%
      dplyr::filter(comportamiento2 == "Infracción urbanistica"),
    
    basuras = medidas %>%
      dplyr::filter(articulo == "Artículo 111. Comportamientos contrarios a la limpieza y recolección de residuos y escombros y malas prácticas habitacionales."),
    
    medidas_ruido = medidas %>%
      dplyr::filter(
        (articulo %in% c(
          "Artículo 33°. Comportamientos que afectan la tranquilidad y relaciones respetuosas de las personas.",
          "Artículo 33. Comportamientos que afectan la tranquilidad y relaciones respetuosas de las personas."
        ) & numeral %in% c("Lit. a", "Lit. b")) |
          (articulo == "Artículo 93°. Comportamientos relacionados con la seguridad y tranquilidad que afectan la actividad económica." & numeral == "Num. 3")
      ) %>%
      dplyr::mutate(
        articulo_detalle = dplyr::case_when(
          numeral == "Lit. a" ~ "Artículo 33°. Literal a",
          numeral == "Lit. b" ~ "Artículo 33°. Literal b",
          numeral == "Num. 3" ~ "Artículo 93°. Numeral 3",
          TRUE ~ NA_character_
        )
      ),
    
    medidas_rinas = medidas %>%
      dplyr::filter(
        (articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad." & numeral %in% c("Num. 1", "Num. 2", "Num. 3", "Num. 4")) |
          (articulo == "Artículo 35°. Comportamientos que afectan las relaciones entre las personas y las autoridades." & numeral == "Num. 6") |
          (articulo == "Artículo 93°. Comportamientos relacionados con la seguridad y tranquilidad que afectan la actividad económica." & numeral == "Num. 2")
      ) %>%
      dplyr::mutate(
        articulo_detalle = dplyr::case_when(
          articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad." & numeral == "Num. 1" ~ "Artículo 27°. Numeral 1",
          articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad." & numeral == "Num. 2" ~ "Artículo 27°. Numeral 2",
          articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad." & numeral == "Num. 3" ~ "Artículo 27°. Numeral 3",
          articulo == "Artículo 27°. Comportamientos que ponen en riesgo la vida e integridad." & numeral == "Num. 4" ~ "Artículo 27°. Numeral 4",
          numeral == "Num. 6" ~ "Artículo 35°. Numeral 6",
          numeral == "Num. 2" ~ "Artículo 93°. Numeral 2",
          TRUE ~ NA_character_
        )
      ),
    
    medidas_consumo = medidas %>%
      dplyr::filter(
        articulo == "Artículo 140. Comportamientos contrarios al cuidado e integridad del espacio público." &
          numeral %in% c("Num. 7", "Num. 8", "Num. 13", "Num. 14")
      ) %>%
      dplyr::mutate(
        articulo_detalle = dplyr::case_when(
          numeral == "Num. 7"  ~ "Artículo 140°. Numeral 7",
          numeral == "Num. 8"  ~ "Artículo 140°. Numeral 8",
          numeral == "Num. 13" ~ "Artículo 140°. Numeral 13",
          numeral == "Num. 14" ~ "Artículo 140°. Numeral 14",
          TRUE ~ NA_character_
        )
      )
  )
  
  if (!is.null(lesiones)) {
    grupos$lesiones_rinas <- lesiones %>%
      dplyr::filter(modalidad == "Riña")
  }
  
  grupos
}

generar_tabla_participacion <- function(
    df_total,
    df_mujeres,
    fecha_corte,
    ancho_primera  = 160,
    ancho_ant      = 50,
    ancho_act      = 50,
    ruta_base      = "Informes/Genero/Participacion",
    nombre_archivo = "tabla_participacion",
    guardar        = TRUE
) {
  fecha_corte   <- as.Date(fecha_corte)
  anio_actual   <- lubridate::year(fecha_corte)
  anio_anterior <- anio_actual - 1
  
  inicio_actual   <- as.Date(paste0(anio_actual,   "-01-01"))
  inicio_anterior <- as.Date(paste0(anio_anterior, "-01-01"))
  fin_anterior    <- as.Date(paste0(anio_anterior, format(fecha_corte, "-%m-%d")))
  
  contar <- function(df, desde, hasta) {
    df %>%
      dplyr::filter(as.Date(fecha_hecho) >= desde,
                    as.Date(fecha_hecho) <= hasta) %>%
      dplyr::summarise(n = sum(cantidad, na.rm = TRUE)) %>%
      dplyr::pull(n)
  }
  
  total_ant   <- contar(df_total,   inicio_anterior, fin_anterior)
  total_act   <- contar(df_total,   inicio_actual,   fecha_corte)
  mujeres_ant <- contar(df_mujeres, inicio_anterior, fin_anterior)
  mujeres_act <- contar(df_mujeres, inicio_actual,   fecha_corte)
  
  col_ant <- as.character(anio_anterior)
  col_act <- as.character(anio_actual)
  
  tabla <- tibble::tibble(
    `Participación` = c("Total Casos (Ciudad)", "Casos Mujeres", "% Participación"),
    !!col_ant       := c(total_ant,  mujeres_ant,  mujeres_ant / total_ant),
    !!col_act       := c(total_act,  mujeres_act,  mujeres_act / total_act)
  )
  
  f1 <- rlang::new_formula(rlang::sym("Participación"), gt::px(ancho_primera))
  f2 <- rlang::new_formula(rlang::sym(col_ant),         gt::px(ancho_ant))
  f3 <- rlang::new_formula(rlang::sym(col_act),         gt::px(ancho_act))
  
  tabla_gt <- tabla %>%
    gt::gt() %>%
    gt::fmt_number(
      columns  = c(col_ant, col_act),
      rows     = `Participación` != "% Participación",
      decimals = 0,
      sep_mark = ".",
      dec_mark = ","
    ) %>%
    gt::fmt_percent(
      columns  = c(col_ant, col_act),
      rows     = `Participación` == "% Participación",
      decimals = 1,
      dec_mark = ","
    ) %>%
    gt::tab_style(
      style     = gt::cell_fill(color = "#002060"),
      locations = gt::cells_column_labels(columns = "Participación")
    ) %>%
    gt::tab_style(
      style     = gt::cell_fill(color = "#FF6600"),
      locations = gt::cells_column_labels(columns = col_ant)
    ) %>%
    gt::tab_style(
      style     = gt::cell_fill(color = "#00B0F0"),
      locations = gt::cells_column_labels(columns = col_act)
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(weight = "bold", color = "white", align = "left"),
      locations = gt::cells_column_labels(columns = "Participación")
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(weight = "bold", color = "white", align = "center"),
      locations = gt::cells_column_labels(columns = c(col_ant, col_act))
    ) %>%
    gt::cols_width(f1, f2, f3) %>%
    gt::tab_options(
      table.font.size                   = 9,
      column_labels.padding             = gt::px(0),
      data_row.padding                  = gt::px(0),
      table.border.top.color            = "black",
      table.border.top.width            = gt::px(1),
      table.border.bottom.color         = "black",
      table.border.bottom.width         = gt::px(1),
      column_labels.border.top.color    = "black",
      column_labels.border.top.width    = gt::px(1),
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(1),
      table_body.border.bottom.color    = "black",
      table.font.names                  = "Arial"
    ) %>%
    gt::tab_style(
      style     = gt::cell_borders(
        sides  = c("top", "bottom", "left", "right"),
        color  = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_body()
    ) %>%
    gt::tab_style(
      style     = gt::cell_borders(
        sides  = c("top", "bottom", "left", "right"),
        color  = "black",
        weight = gt::px(1)
      ),
      locations = gt::cells_column_labels()
    ) %>%
    gt::tab_style(
      style     = gt::cell_text(align = "center"),
      locations = gt::cells_body(columns = c(col_ant, col_act))
    )
  
  if (guardar) {
    guardar_tabla_gt(tabla_gt, tabla, ruta_base, nombre_archivo)
  }
  
  return(tabla_gt)
}

guardar_parquet <- function(df, nm, dir_kit, max_mb = 8) {
  if (inherits(df, "sf")) df <- st_drop_geometry(df)
  file.remove(list.files(dir_kit, pattern = paste0("^", nm, "(_parte\\d+)?\\.parquet$"),
                         full.names = TRUE))
  ruta <- file.path(dir_kit, paste0(nm, ".parquet"))
  write_parquet(df, ruta, compression = "zstd")
  mb <- file.size(ruta) / 1024^2
  if (mb > max_mb) {
    file.remove(ruta)
    n <- ceiling(mb / max_mb) + 1
    grupos <- split(seq_len(nrow(df)), cut(seq_len(nrow(df)), n, labels = FALSE))
    iwalk(grupos, ~ write_parquet(df[.x, ],
                                  file.path(dir_kit, sprintf("%s_parte%02d.parquet", nm, as.integer(.y))),
                                  compression = "zstd"))
  }
  message(nm, ": ", nrow(df), " filas")
}
