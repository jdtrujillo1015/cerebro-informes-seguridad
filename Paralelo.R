#==============================================================================
# EJECUCIÓN PARALELA DE INFORMES
#
# Cada informe (y cada comuna) es una "tarea". Un grupo de procesos de R toma
# las tareas de una cola: cuando uno termina, toma la siguiente. Cada proceso
# carga solo los datos que su tarea usa, leídos de una copia en disco que se
# hace una vez al inicio.
#
# Uso (en Cerebro_2.0.R, después de preparar las bases):
#   correr_informes(tareas_cerebro(), n_procesos = 4)
# Con n_procesos = 1 corre todo en orden, como antes.
#==============================================================================

# Lista de tareas de la corrida semanal, de la más larga a la más corta.
tareas_cerebro <- function(comunas = c(as.character(1:16), "50", "60", "70", "80", "90")) {
  informes <- list(
    list(nombre = "NIA + Hurtos",       scripts = c("Informes/NIA/Codigo_Maestro.R",
                                                    "Informes/Hurtos/Codigo_Maestro.R")),
    list(nombre = "Convivencia",        scripts = "Informes/Convivencia/Codigo_Maestro.R"),
    list(nombre = "Genero",             scripts = "Informes/Genero/Codigo_Maestro.R"),
    list(nombre = "Ruido",              scripts = "Informes/Ruido/Codigo_Maestro.R"),
    list(nombre = "Atlas operativo",    scripts = "Informes/Atlas_operativo/Codigo_Maestro.R"),
    list(nombre = "Visualizadores",     scripts = "Informes/Plan_Visualizacion/Visualizadores.R"),
    list(nombre = "Violencias sexuales", scripts = "Informes/Violencias_sexuales/Codigo_Maestro_DS.R")
  )
  por_comuna <- lapply(comunas, function(cm) list(
    nombre     = paste("Comuna", cm),
    scripts    = "Informes/Comunas/Codigo_Maestro.R",
    reemplazos = c("^listado_codigos_comunas" =
                     sprintf('listado_codigos_comunas <- c("%s")', cm))
  ))
  c(informes, por_comuna)
}

# Código de un script, aplicando reemplazos de líneas (para correr una sola comuna).
.codigo_tarea <- function(script, reemplazos = NULL) {
  lin <- readLines(script, encoding = "UTF-8", warn = FALSE)
  for (patron in names(reemplazos)) lin[grepl(patron, lin)] <- reemplazos[[patron]]
  lin
}

# Archivos que toca una tarea: sus scripts, los que estos llaman con source()
# y las plantillas .Rmd que renderizan.
.archivos_tarea <- function(scripts) {
  vistos <- character(0); cola <- scripts
  while (length(cola)) {
    f <- cola[1]; cola <- cola[-1]
    if (f %in% vistos || !file.exists(f)) next
    vistos <- c(vistos, f)
    txt <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    refs <- regmatches(txt, gregexpr('Informes/[^"\n]+?\\.(R|Rmd)\\b', txt))[[1]]
    refs <- unique(unlist(lapply(refs, function(r) {
      if (grepl("\\{", r)) Sys.glob(gsub("\\{[^}]*\\}", "*", r)) else r
    })))
    cola <- c(cola, setdiff(refs, vistos))
  }
  vistos
}

# Objetos del entorno global que una tarea puede necesitar: todo nombre que
# aparezca en sus archivos o en el cuerpo de las funciones que usa (de forma
# transitiva). Incluir de más no daña; faltar sí.
.globales_tarea <- function(archivos, entorno = globalenv()) {
  # Ignora textos entre comillas que no son un nombre suelto (frases, SQL, rutas),
  # pero conserva "hurto_personas" y similares, que pueden usarse con get()/mget().
  sin_frases <- function(txt) gsub("(\"[^\"\n]*[^A-Za-z0-9._\"\n][^\"\n]*\")|('[^'\n]*[^A-Za-z0-9._'\n][^'\n]*')", "", txt)
  tokens_de <- function(txt) {
    # Variables dentro de textos glue: "semana {semana_corte}"
    llaves <- unlist(regmatches(txt, gregexpr("\\{[^{}\n]*\\}", txt)))
    txt <- c(sin_frases(txt), llaves)
    unique(unlist(regmatches(txt, gregexpr("[A-Za-z.][A-Za-z0-9._]*", txt))))
  }
  txt <- unlist(lapply(archivos, readLines, encoding = "UTF-8", warn = FALSE))
  tokens <- tokens_de(txt)
  objetos <- ls(entorno, all.names = FALSE)
  es_fun <- vapply(objetos, function(o) is.function(get(o, envir = entorno)), TRUE)
  funciones <- objetos[es_fun]; datos <- objetos[!es_fun]
  revisadas <- character(0)
  repeat {
    nuevas <- setdiff(intersect(tokens, funciones), revisadas)
    if (!length(nuevas)) break
    revisadas <- c(revisadas, nuevas)
    for (fn in nuevas) {
      f <- get(fn, envir = entorno)
      # Variables libres de la función (sin argumentos ni locales) + nombres sueltos entre comillas
      libres <- tryCatch(codetools::findGlobals(f, merge = TRUE), error = function(e) tokens_de(deparse(f)))
      lits <- unlist(regmatches(deparse(f), gregexpr('"[A-Za-z.][A-Za-z0-9._]*"', deparse(f))))
      tokens <- union(tokens, c(libres, gsub('"', "", lits)))
    }
  }
  # Nombres armados con paste0 (p. ej. "casos_anio_C" + número): coincidencia por
  # prefijo, solo para textos entre comillas que terminan en _ o en mayúscula.
  literales <- unique(unlist(regmatches(txt, gregexpr('"[A-Za-z.][A-Za-z0-9._]*"', txt))))
  prefijos <- gsub('"', "", literales)
  prefijos <- prefijos[nchar(prefijos) >= 6 & grepl("(_|[A-Z])$", prefijos)]
  por_prefijo <- datos[vapply(datos, function(o) any(startsWith(o, prefijos) & o != prefijos), TRUE)]
  setdiff(union(intersect(tokens, datos), por_prefijo), c("con", "con_os"))
}

# Corre una tarea en el proceso actual y devuelve tiempo y estado.
.ejecutar_tarea <- function(tarea) {
  t0 <- Sys.time()
  error <- tryCatch({
    for (s in tarea$scripts) {
      reemplazos <- if (identical(s, tarea$scripts[1])) tarea$reemplazos else NULL
      eval(parse(text = .codigo_tarea(s, reemplazos), encoding = "UTF-8"), envir = globalenv())
    }
    NA_character_
  }, error = function(e) conditionMessage(e))
  list(nombre = tarea$nombre,
       minutos = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
       error = error, proceso = Sys.getpid())
}

correr_informes <- function(tareas = tareas_cerebro(),
                            n_procesos = getOption("cerebro.procesos", 4),
                            librerias = get0("librerias", envir = globalenv()),
                            log = "Resultados/progreso_informes.log") {
  dir.create(dirname(log), showWarnings = FALSE, recursive = TRUE)
  cat(format(Sys.time(), "%H:%M:%S"), "Inicio:", length(tareas), "tareas con",
      n_procesos, "procesos\n", file = log)
  registrar <- function(r) cat(sprintf("%s  %-22s %5.1f min  %s\n", format(Sys.time(), "%H:%M:%S"),
                                       r$nombre, r$minutos, if (is.na(r$error)) "OK" else paste("ERROR:", r$error)),
                               file = log, append = TRUE)

  # Modo secuencial: igual que antes, todo en este proceso.
  if (n_procesos <= 1) {
    on.exit(cerrar_chrome(), add = TRUE)
    res <- lapply(tareas, function(t) { r <- .ejecutar_tarea(t); registrar(r); r })
    return(invisible(.resumen_tareas(res, log)))
  }

  # 1. Copia en disco de los datos que alguna tarea necesita (una vez).
  globales <- lapply(tareas, function(t) .globales_tarea(.archivos_tarea(t$scripts)))
  todas <- unique(unlist(globales))
  dir_datos <- file.path(tempdir(), "cerebro_datos")
  dir.create(dir_datos, showWarnings = FALSE)
  for (o in todas) saveRDS(get(o, envir = globalenv()), file.path(dir_datos, paste0(o, ".rds")), compress = FALSE)
  for (i in seq_along(tareas)) tareas[[i]]$globales <- globales[[i]]
  on.exit(unlink(dir_datos, recursive = TRUE), add = TRUE)

  # 2. Procesos de trabajo: mismo directorio, librerías, funciones y opciones.
  cl <- parallel::makePSOCKcluster(n_procesos)
  on.exit({
    # Cerrar Chrome y la conexión a Athena de cada proceso antes de apagarlos;
    # si quedan abiertos, R no termina en Windows y el proceso queda colgado.
    try(parallel::clusterCall(cl, function() {
      cerrar_chrome()
      if (exists("con", envir = globalenv())) try(DBI::dbDisconnect(get("con", envir = globalenv())), silent = TRUE)
      TRUE
    }), silent = TRUE)
    try(parallel::stopCluster(cl), silent = TRUE)
  }, add = TRUE)
  config <- list(wd = getwd(), librerias = librerias, pandoc = Sys.getenv("RSTUDIO_PANDOC"),
                 opciones = options()[grep("^cerebro\\.", names(options()))], dir_datos = dir_datos)
  parallel::clusterCall(cl, function(cfg) {
    setwd(cfg$wd)
    if (nzchar(cfg$pandoc)) Sys.setenv(RSTUDIO_PANDOC = cfg$pandoc)
    suppressWarnings(Sys.setlocale("LC_ALL", "Spanish_Spain.UTF-8"))
    options(cfg$opciones)
    suppressPackageStartupMessages(invisible(lapply(cfg$librerias, library, character.only = TRUE)))
    source("Funciones.R", encoding = "UTF-8")
    source("Paralelo.R", encoding = "UTF-8")
    source("Conexion.R", encoding = "UTF-8")
    assign(".dir_datos", cfg$dir_datos, envir = globalenv())
    assign("con", conectar_athena(), envir = globalenv())
    TRUE
  }, config)

  # 3. Cola de tareas: cada proceso carga los datos que le faltan y corre la tarea.
  correr_en_proceso <- function(tarea, log) {
    for (o in tarea$globales) {
      if (!exists(o, envir = globalenv(), inherits = FALSE))
        assign(o, readRDS(file.path(.dir_datos, paste0(o, ".rds"))), envir = globalenv())
    }
    r <- .ejecutar_tarea(tarea)
    cat(sprintf("%s  %-22s %5.1f min  %s\n", format(Sys.time(), "%H:%M:%S"), r$nombre, r$minutos,
                if (is.na(r$error)) "OK" else paste("ERROR:", r$error)), file = log, append = TRUE)
    r
  }
  res <- parallel::clusterApplyLB(cl, tareas, correr_en_proceso, log = log)
  invisible(.resumen_tareas(res, log))
}

.resumen_tareas <- function(res, log) {
  tabla <- data.frame(
    tarea   = vapply(res, `[[`, "", "nombre"),
    minutos = vapply(res, `[[`, 0, "minutos"),
    estado  = vapply(res, function(r) if (is.na(r$error)) "OK" else r$error, "")
  )
  fallas <- sum(tabla$estado != "OK")
  cat(format(Sys.time(), "%H:%M:%S"), "Fin.", nrow(tabla) - fallas, "OK,", fallas, "con error\n",
      file = log, append = TRUE)
  if (fallas) warning(fallas, " tareas con error; ver ", log)
  print(tabla, row.names = FALSE)
  tabla
}
