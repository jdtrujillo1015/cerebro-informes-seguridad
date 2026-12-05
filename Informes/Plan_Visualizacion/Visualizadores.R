dir.create("Informes/Plan_Visualizacion/Insumos", recursive = TRUE, showWarnings = FALSE)

fecha_inicial_CCTV <- "2024-01-01"

# Las llamadas desde fecha_inicial ya se consultaron al inicio: solo se trae
# el tramo anterior y se une (la consulta deduplica por día, así que es equivalente).
if (exists("llamadas_parcial") && as.Date(fecha_inicial_CCTV) < as.Date(fecha_inicial)) {
  llamadas_previas_CCTV <- consultar_llamadas(
    con, fecha_inicial_CCTV, format(as.Date(fecha_inicial) - 1)
  )
  llamadas_parcial_CCTV <- dplyr::bind_rows(llamadas_previas_CCTV, llamadas_parcial)
} else {
  llamadas_parcial_CCTV <- consultar_llamadas(con, fecha_inicial_CCTV, fecha_final)
}
llamadas_CCTV <- ajustar_eventos_llamadas(llamadas_parcial_CCTV, fecha_anio_actual)

radio_metros <- 100
dias_entre_semana <- c("lunes","martes","miércoles","jueves","viernes")
vida_media_dias <- 180
fecha_corte <- as.Date(fecha_final)

comunas <- c("Laureles Estadio", "La Candelaria", "El Poblado")
problematicas <- c("Riña", "Hurto simple o raponazo")
codigos_comuna <- c("Laureles Estadio" = "11", "La Candelaria" = "10", "El Poblado" = "14")

# comunas <- c("La Candelaria")
# problematicas <- c("Riña")
# codigos_comuna <- c("La Candelaria" = "10")

resultados <- list()

for (com in comunas) {
  
  cod_com <- codigos_comuna[[com]]
  
  camaras_com <- camaras %>%
    filter(Comuna == com) %>%
    mutate(Longitud_orig = Longitud, Latitud_orig = Latitud) %>%
    st_as_sf(coords = c("Longitud", "Latitud"), crs = 4326) %>%
    st_transform(3116) %>%
    st_buffer(radio_metros)
  
  barrios_com  <- barrio %>% filter(LIMITECOMU == cod_com) %>% st_transform(st_crs(camaras_com))
  manzanas_com <- manzana %>% filter(CODIGO_COM == cod_com) %>% st_transform(st_crs(camaras_com))
  
  for (prob in problematicas) {
    
    llamadas_filtradas <- llamadas_CCTV %>%
      filter(comuna == com, grupo_caso == prob) %>%
      mutate(
        geo_lon = as.numeric(gsub(",", ".", geo_lon)),
        geo_lat = as.numeric(gsub(",", ".", geo_lat)),
        fecha_hecho = as.Date(fecha_hecho)
      ) %>%
      filter(!is.na(geo_lon), !is.na(geo_lat)) %>%
      mutate(
        dia_tipo = if_else(dia_semana %in% dias_entre_semana, "Entre semana", "Fin de semana"),
        franja_horaria = case_when(
          hora >= 0 & hora < 6 ~ "00:00-05:59",
          hora >= 6 & hora < 12 ~ "06:00-11:59",
          hora >= 12 & hora < 18 ~ "12:00-17:59",
          TRUE ~ "18:00-23:59"
        ),
        dias_desde_hecho = as.numeric(fecha_corte - fecha_hecho),
        peso = exp(-log(2)/vida_media_dias * dias_desde_hecho),
        ultimo_anio = dias_desde_hecho <= 365
      ) %>%
      st_as_sf(coords = c("geo_lon", "geo_lat"), crs = 4326) %>%
      st_transform(3116)
    
    llamadas_camara <- st_join(llamadas_filtradas, camaras_com, join = st_within, left = FALSE)
    
    resumen <- llamadas_camara %>%
      st_drop_geometry() %>%
      mutate(lon_round = round(Longitud_orig, 5), lat_round = round(Latitud_orig, 5)) %>%
      group_by(lon_round, lat_round, dia_tipo, franja_horaria) %>%
      summarise(
        camaras = paste(unique(Etiqueta_de_inventario), collapse = ", "),
        peso_total = sum(peso),
        n_ultimo_anio = n_distinct(codigo_llamada[ultimo_anio]),
        tiene_actividad_reciente = any(ultimo_anio),
        .groups = "drop"
      ) %>%
      filter(tiene_actividad_reciente) %>%
      arrange(dia_tipo, franja_horaria, desc(peso_total))
    
    key <- paste0(gsub(" ", "_", com), "_", gsub(" ", "_", gsub("ñ", "n", prob)))
    
    tabla_entre_semana <- resumen %>%
      filter(dia_tipo == "Entre semana") %>%
      group_by(franja_horaria) %>%
      slice_max(peso_total, n = 5, with_ties = FALSE) %>%
      ungroup() %>%
      mutate(celda = paste0(camaras, " (", n_ultimo_anio, ")")) %>%
      group_by(franja_horaria) %>%
      summarise(`Entre semana (L-V)` = paste(celda, collapse = "; "), .groups = "drop") %>%
      arrange(franja_horaria) %>%
      rename(`Franja Horaria` = franja_horaria)
    
    tabla_fin_semana <- resumen %>%
      filter(dia_tipo == "Fin de semana") %>%
      group_by(franja_horaria) %>%
      slice_max(peso_total, n = 5, with_ties = FALSE) %>%
      ungroup() %>%
      mutate(celda = paste0(camaras, " (", n_ultimo_anio, ")")) %>%
      group_by(franja_horaria) %>%
      summarise(`Fin de semana (S-D)` = paste(celda, collapse = "; "), .groups = "drop") %>%
      arrange(franja_horaria) %>%
      rename(`Franja Horaria` = franja_horaria)
    
    estilo_tabla <- function(tabla) {
      tabla %>%
        gt::gt() %>%
        gt::tab_style(style = gt::cell_text(weight = "bold", color = "white", align = "center"), locations = gt::cells_column_labels(columns = gt::everything())) %>%
        gt::tab_style(style = gt::cell_fill(color = "#002060"), locations = gt::cells_column_labels(columns = gt::everything())) %>%
        gt::tab_options(table.font.size = 12, column_labels.padding = gt::px(0), data_row.padding = gt::px(0), table.font.names = "Arial", table.border.top.color = "black", table.border.top.width = gt::px(1), table.border.bottom.color = "black", table.border.bottom.width = gt::px(1), column_labels.border.top.color = "black", column_labels.border.top.width = gt::px(1), column_labels.border.bottom.color = "black", column_labels.border.bottom.width = gt::px(1), table_body.border.bottom.color = "black") %>%
        gt::tab_style(style = gt::cell_text(align = "center"), locations = gt::cells_body()) %>%
        gt::tab_style(style = gt::cell_text(align = "left"), locations = gt::cells_body(columns = `Franja Horaria`)) %>%
        gt::tab_style(style = gt::cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = gt::px(1)), locations = gt::cells_body()) %>%
        gt::tab_style(style = gt::cell_borders(sides = c("top","bottom","left","right"), color = "black", weight = gt::px(1)), locations = gt::cells_column_labels()) %>%
        gt::opt_css(css = "td, th { white-space: nowrap; }")
    }
    
    tabla_gt_es <- estilo_tabla(tabla_entre_semana)
    tabla_gt_fs <- estilo_tabla(tabla_fin_semana)
    
    resultados[[key]] <- list(tabla_es = tabla_entre_semana, tabla_gt_es = tabla_gt_es, tabla_fs = tabla_fin_semana, tabla_gt_fs = tabla_gt_fs)
    
    guardar_tabla_gt(tabla_gt = tabla_gt_es, tabla_base = tabla_entre_semana, ruta_base = "Informes/Plan_Visualizacion/Insumos", nombre_archivo = paste0(key, "_EntreSemana"))
    guardar_tabla_gt(tabla_gt = tabla_gt_fs, tabla_base = tabla_fin_semana, ruta_base = "Informes/Plan_Visualizacion/Insumos", nombre_archivo = paste0(key, "_FinSemana"))
    
    # ---- Mapas por día/franja ----
    for (dt in unique(resumen$dia_tipo)) {
      for (fh in unique(resumen$franja_horaria[resumen$dia_tipo == dt])) {
        
        top_camaras_franja <- resumen %>%
          filter(dia_tipo == dt, franja_horaria == fh) %>%
          arrange(desc(peso_total)) %>%
          slice_head(n = 5) %>%
          mutate(clave = paste(lon_round, lat_round)) %>%
          pull(clave)
        
        camaras_con_actividad <- resumen %>%
          filter(dia_tipo == dt, franja_horaria == fh) %>%
          mutate(clave = paste(lon_round, lat_round)) %>%
          pull(clave)
        
        camaras_com_mapa <- camaras_com %>%
          mutate(
            lon_round = round(Longitud_orig, 5),
            lat_round = round(Latitud_orig, 5),
            clave = paste(lon_round, lat_round),
            seleccionada = clave %in% top_camaras_franja
          ) %>%
          filter(clave %in% camaras_con_actividad)
        
        llamadas_plot_jitter <- llamadas_filtradas %>%
          filter(dia_tipo == dt, franja_horaria == fh, ultimo_anio) %>%
          sf::st_jitter(amount = 15)
        
        plot_mapa <- ggplot() +
          geom_sf(data = manzanas_com, fill = "#f2f2f2", color = "#cccccc", size = 0.05) +
          geom_sf(data = barrios_com, color = "#b0b0b0", size = 0.10, fill = "transparent") +
          geom_sf(data = camaras_com_mapa, aes(fill = seleccionada, color = seleccionada), alpha = 0.25) +
          scale_fill_manual(values = c("TRUE" = "red", "FALSE" = "steelblue"), guide = "none") +
          scale_color_manual(values = c("TRUE" = "red", "FALSE" = "steelblue"), guide = "none") +
          geom_sf(data = llamadas_plot_jitter, color = "black", size = 0.4) +
          geom_sf_text(data = barrios_com, aes(label = NOMBRE), check_overlap = TRUE, size = 2.2, color = "black") +
          ggrepel::geom_label_repel(
            data = camaras_com_mapa %>% filter(seleccionada),
            aes(label = Etiqueta_de_inventario, geometry = geometry),
            stat = "sf_coordinates", size = 2.5, color = "black", fontface = "bold", max.overlaps = Inf
          ) +
          theme_void() +
          labs(title = fh) +
          theme(plot.background = element_rect(fill = "white", color = NA), plot.title = element_text(size = 40, face = "bold", hjust = 0.5))
        
        nombre_mapa <- paste0(key, "_", gsub(" ", "_", dt), "_", gsub(":", "", fh))
        ggsave(file.path("Informes/Plan_Visualizacion/Insumos", paste0("mapa_", nombre_mapa, ".jpg")), plot_mapa, width = 21, height = 17, units = "cm", dpi = 300)
      }
    }
    
    fh_orden <- c("00:00-05:59","06:00-11:59","12:00-17:59","18:00-23:59")
    
    rutas_entre_semana <- file.path("Informes/Plan_Visualizacion/Insumos", paste0("mapa_", key, "_Entre_semana_", gsub(":", "", fh_orden), ".jpg"))
    imgs_es <- magick::image_read(rutas_entre_semana[file.exists(rutas_entre_semana)]) %>% magick::image_trim()
    grid_es <- magick::image_append(c(magick::image_append(imgs_es[1:2]), magick::image_append(imgs_es[3:4])), stack = TRUE)
    magick::image_write(grid_es, file.path("Informes/Plan_Visualizacion/Insumos", paste0("grid_", key, "_EntreSemana.jpg")))
    
    rutas_fin_semana <- file.path("Informes/Plan_Visualizacion/Insumos", paste0("mapa_", key, "_Fin_de_semana_", gsub(":", "", fh_orden), ".jpg"))
    imgs_fs <- magick::image_read(rutas_fin_semana[file.exists(rutas_fin_semana)]) %>% magick::image_trim()
    grid_fs <- magick::image_append(c(magick::image_append(imgs_fs[1:2]), magick::image_append(imgs_fs[3:4])), stack = TRUE)
    magick::image_write(grid_fs, file.path("Informes/Plan_Visualizacion/Insumos", paste0("grid_", key, "_FinSemana.jpg")))
  }
}

#-----------PDF-----------------#
ruta_base <- normalizePath(getwd(), winslash = "/")
nombre_pdf <- glue::glue("Plan de Priorizacion de Camaras CCTV para el 123 Semana {semana_corte + 1} 2026.pdf")
ruta_salida <- file.path("Informes/Plan_Visualizacion", nombre_pdf)

rmarkdown::render(
  "Informes/Plan_Visualizacion/Plan_Visualizacion.Rmd",
  output_file = nombre_pdf,
  output_dir = "Resultados/Internos"
)