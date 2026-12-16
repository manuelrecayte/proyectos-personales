source("scripts/00_config.R", encoding = "UTF-8", local=TRUE)
source("scripts/funciones_comunes.R", encoding="UTF-8", local=TRUE)
sha_datos <- verificar_datos()
umbral_jugador_kmh <- 43.2       # 12 m/s: bandera conservadora para saltos a 0,1 s
umbral_balon_kmh <- 126         # 35 m/s: bandera exploratoria para el balon, plano XY
umbral_ausencia_seg <- 5       # bloque global sin deteccion >= 5 s para el grafico
umbral_proximidad_evento_seg <- 30
umbral_ratio_voronoi <- 0.5    # deteccion directa minima en CADA equipo

salida <- file.path(carpeta_resultados, "EDA_Auckland_7_partidos")
dir.create(salida, showWarnings = FALSE, recursive = TRUE)
unlink(file.path(salida,"00_eda_completado.txt"))

# Complementos auxiliares sin modificar el bloque original de carga.
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

segundos_timestamp <- function(x) {
  x <- as.character(x)
  partes <- strsplit(x, ":", fixed = TRUE)
  vapply(partes, function(p) {
    if (length(p) != 3L) return(NA_real_)
    h <- suppressWarnings(as.numeric(p[1])); m <- suppressWarnings(as.numeric(p[2]))
    s <- suppressWarnings(as.numeric(p[3]))
    if (!all(is.finite(c(h,m,s)))) return(NA_real_)
    3600*h + 60*m + s
  }, numeric(1))
}

q_segura <- function(x, prob = 0.95) {
  x <- x[is.finite(x)]
  if (!length(x)) NA_real_ else as.numeric(stats::quantile(x, prob, names = FALSE))
}
max_seguro <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) NA_real_ else max(x)
}
media_segura <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) NA_real_ else mean(x)
}
porc <- function(a, b) ifelse(b > 0, 100*a/b, NA_real_)

salvar_tabla <- function(x, archivo) {
  readr::write_csv(x, file.path(salida, archivo), na = "")
  invisible(x)
}
salvar_grafico <- function(g, archivo, ancho = 12, alto = 7) {
  ggplot2::ggsave(file.path(salida, archivo), plot = g, width = ancho,
                  height = alto, dpi = 180, limitsize = FALSE)
  invisible(g)
}

# sf no es necesario para la grilla rectangular, pero se conserva en las
# librerias iniciales para futuras operaciones geometricas de Voronoi.
dibujar_cancha <- function(L, W) {
  circulo <- tibble(
    x = 9.15*cos(seq(0, 2*pi, length.out = 200)),
    y = 9.15*sin(seq(0, 2*pi, length.out = 200))
  )
  list(
    annotate("rect", xmin = -L/2, xmax = L/2, ymin = -W/2,
             ymax = W/2, fill = NA, colour = "grey40"),
    annotate("segment", x = 0, xend = 0, y = -W/2, yend = W/2,
             colour = "grey40"),
    geom_path(data = circulo, aes(x, y), inherit.aes = FALSE,
              colour = "grey40"),
    annotate("rect", xmin = -L/2, xmax = -L/2+16.5,
             ymin = -20.16, ymax = 20.16, fill = NA, colour = "grey40"),
    annotate("rect", xmin = L/2-16.5, xmax = L/2,
             ymin = -20.16, ymax = 20.16, fill = NA, colour = "grey40"),
    annotate("rect", xmin = -L/2, xmax = -L/2+5.5,
             ymin = -9.16, ymax = 9.16, fill = NA, colour = "grey40"),
    annotate("rect", xmin = L/2-5.5, xmax = L/2,
             ymin = -9.16, ymax = 9.16, fill = NA, colour = "grey40"),
    coord_fixed(xlim = c(-L/2, L/2), ylim = c(-W/2, W/2), expand = FALSE)
  )
}

# Metadatos anidados: simplifyVector=FALSE solo para interpretar con seguridad
# las secuencias (las versiones antiguas pueden carecer de 'sequences').
extraer_metadatos <- function(meta) {
  
  jugadores <- tibble(
    player_id = as.integer(meta$players$id),
    team_id = as.integer(meta$players$team_id),
    nombre = as.character(meta$players$short_name),
    posicion = as.character(meta$players$player_role$name),
    grupo_posicion = as.character(meta$players$player_role$position_group),
    rol = as.character(meta$players$player_role$acronym),
    rojo = as.integer(meta$players$red_card)
  ) %>%
    mutate(
      arquero = rol %in% "GK",
      rojo = coalesce(rojo, 0L),
      equipo = if_else(
        team_id == as.integer(meta$home_team$id),
        as.character(meta$home_team$name),
        as.character(meta$away_team$name)
      ),
      es_auckland = team_id == id_auckland,
      grupo_tactico = case_when(
        arquero ~ "Arquero",
        grupo_posicion %in% c("Full Back", "Central Defender") ~ "Defensas",
        grupo_posicion == "Midfield" ~ "Mediocampistas",
        grupo_posicion %in% c("Wide Attacker", "Center Forward") ~ "Delanteros",
        TRUE ~ "Otros"
      )
    )
  
  # Periodos del partido
  periodos <- tibble(
    period = as.integer(meta$match_periods$period),
    inicio = as.integer(meta$match_periods$start_frame),
    fin_exclusivo = as.integer(meta$match_periods$end_frame)
  )
  
  # Secuencias de participacion de cada jugador
  secuencias <- purrr::map_dfr(
    seq_along(meta$players$id),
    function(i) {
      
      tiempo <- meta$players$playing_time
      
      s <- NULL
      
      # Intentar utilizar sequences
      if (!is.null(tiempo$sequences)) {
        s <- tiempo$sequences[[i]]
      }
      
      # Alternativa para partidos sin sequences
      if (!is.data.frame(s) || nrow(s) == 0) {
        if (!is.null(tiempo$by_period)) {
          s <- tiempo$by_period[[i]]
        }
      }
      
      # Suplentes que nunca ingresaron
      if (!is.data.frame(s) || nrow(s) == 0) {
        return(tibble(
          player_id = integer(),
          period = integer(),
          frame_inicio = integer(),
          frame_fin = integer()
        ))
      }
      
      pe <- if ("period" %in% names(s)) {
        s$period
      } else {
        s$name
      }
      
      tibble(
        player_id = as.integer(meta$players$id[i]),
        period = as.integer(gsub("period_", "", as.character(pe))),
        frame_inicio = as.integer(s$start_frame),
        frame_fin = as.integer(s$end_frame)
      )
    }
  ) %>%
    filter(
      is.finite(frame_inicio),
      is.finite(frame_fin),
      is.finite(period),
      frame_fin >= frame_inicio
    ) %>%
    inner_join(periodos, by = "period") %>%
    mutate(
      frame_inicio = pmax(frame_inicio, inicio),
      frame_fin = pmin(frame_fin, fin_exclusivo - 1L)
    ) %>%
    filter(frame_fin >= frame_inicio) %>%
    select(player_id, period, frame_inicio, frame_fin) %>%
    distinct()
  
  list(
    jugadores = jugadores,
    periodos = periodos,
    secuencias = secuencias
  )
}

# Extrae los registros de jugador con las 4 columnas relevantes.
extraer_jugadores_tracking <- function(trk) {
  vacio <- tibble(player_id = integer(), x = double(), y = double(),
                  is_detected = logical())
  trk %>%
    select(period, frame, player_data) %>%
    mutate(player_data = purrr::map(player_data, function(p) {
      if (is.null(p) || NROW(p) == 0L) return(vacio)
      p <- as_tibble(p)
      if (!all(c("player_id", "x", "y", "is_detected") %in% names(p)))
        stop("Columnas faltantes dentro de player_data")
      p %>% transmute(player_id = as.integer(player_id),
                      x = as.numeric(x), y = as.numeric(y),
                      is_detected = as.logical(is_detected))
    })) %>%
    tidyr::unnest(player_data) %>%
    filter(!is.na(period), !is.na(player_id)) %>%
    mutate(period = as.integer(period), frame = as.integer(frame))
}

extraer_balon <- function(trk, frames) {
  b <- trk$ball_data
  if (is.data.frame(b)) {
    balls <- tibble(frame = as.integer(trk$frame),
                    period = as.integer(trk$period),
                    ball_x = as.numeric(b$x), ball_y = as.numeric(b$y),
                    ball_z = as.numeric(b$z),
                    ball_detected = as.logical(b$is_detected))
  } else {
    bolas <- purrr::map(b, function(v) {
      if (is.null(v)) return(c(x = NA_real_, y = NA_real_,
                               z = NA_real_, detected = NA_real_))
      c(x = as.numeric(v$x %||% NA_real_),
        y = as.numeric(v$y %||% NA_real_),
        z = as.numeric(v$z %||% NA_real_),
        detected = as.numeric(v$is_detected %||% NA_real_))
    })
    bm <- do.call(rbind, bolas)
    balls <- tibble(frame = as.integer(trk$frame), period = as.integer(trk$period),
                    ball_x = bm[, 1], ball_y = bm[, 2], ball_z = bm[, 3],
                    ball_detected = as.logical(bm[, 4]))
  }
  balls %>% filter(!is.na(period)) %>% distinct(period, frame, .keep_all = TRUE) %>%
    left_join(frames %>% select(period, frame, tiempo_seg),
              by = c("period", "frame")) %>%
    arrange(period, frame) %>%
    group_by(period) %>%
    mutate(dt = (frame - lag(frame))/fps_nominal,
           consecutivo = coalesce(frame - lag(frame) == 1, FALSE),
           tiene_coords = is.finite(ball_x) & is.finite(ball_y),
           anterior_coords = lag(tiene_coords),
           vel_kmh = if_else(consecutivo & tiene_coords &
                               coalesce(anterior_coords, FALSE),
                             3.6*sqrt((ball_x-lag(ball_x))^2 +
                                      (ball_y-lag(ball_y))^2)/dt, NA_real_),
           transicion = case_when(
             !consecutivo | !is.finite(vel_kmh) ~ NA_character_,
             ball_detected %in% TRUE & lag(ball_detected) %in% TRUE ~ "D-D",
             ball_detected %in% FALSE & lag(ball_detected) %in% FALSE ~ "E-E",
             TRUE ~ "Mixta/desconocida"),
           vel_anomala = is.finite(vel_kmh) & vel_kmh > umbral_balon_kmh) %>%
    ungroup()
}

# No interpreta un intervalo extrapolado como trayectoria real observada.
# 'tracklet roto' = tramo consecutivo sin deteccion directa de un jugador
# que deberia estar en cancha; distingue su estado interno.
extraer_tracklets <- function(datos) {
  datos %>%
    group_by(period, player_id) %>% arrange(frame, .by_group = TRUE) %>%
    mutate(sin_deteccion = estado != "Detectado",
           corte = row_number() == 1L |
             coalesce(frame - lag(frame) != 1L, TRUE) |
             coalesce(sin_deteccion != lag(sin_deteccion), TRUE),
           id_bloque = cumsum(corte)) %>%
    ungroup() %>% filter(sin_deteccion) %>%
    group_by(match_id, period, player_id, equipo, nombre, grupo_posicion,
             id_bloque) %>%
    summarise(frame_inicio = min(frame), frame_fin = max(frame),
              n_frames = n(), duracion_seg = n_frames/fps_nominal,
              pct_con_coords = 100*mean(tiene_coords),
              pct_extrapolado = 100*mean(estado == "Extrapolado"),
              .groups = "drop")
}

# Una fase solo se define cuando el balon esta en juego (SkillCorner).
# Se usa [frame_start,frame_end) para evitar duplicar limites compartidos.
marcar_fases <- function(frames, fases) {
  fases <- fases %>%
    filter(is.finite(frame_start), is.finite(frame_end), frame_end > frame_start) %>%
    arrange(period, frame_start)
  frames %>% group_by(period) %>%
    group_modify(function(d, key) {
      f <- fases %>% filter(period == key$period[1])
      if (!nrow(f)) return(mutate(d, en_fase = FALSE))
      ix <- findInterval(d$frame, f$frame_start)
      dentro <- ix > 0 & d$frame < f$frame_end[pmax(ix, 1)]
      mutate(d, en_fase = dentro)
    }) %>% ungroup()
}

# Encuentra la interrupcion mas cercana SOLO en las columnas pertinentes de
# player_possession (no confunde cada fila de passing_option con una interrupcion).
interrupciones_eventos <- function(eventos) {
  ep <- eventos %>% filter(event_type == "player_possession")
  bind_rows(
    ep %>% transmute(period = as.integer(period),
                     frame_ref = as.integer(frame_end),
                     interrupcion = as.character(game_interruption_after),
                     limite = "antes_del_hueco"),
    ep %>% transmute(period = as.integer(period),
                     frame_ref = as.integer(frame_start),
                     interrupcion = as.character(game_interruption_before),
                     limite = "despues_del_hueco")
  ) %>%
    filter(!is.na(interrupcion), nzchar(interrupcion),
           !is.na(frame_ref), !is.na(period)) %>%
    distinct(period, frame_ref, interrupcion, limite)
}

contexto_huecos <- function(huecos, fases, interrupciones) {
  if (!nrow(huecos)) return(huecos %>%
    mutate(cobertura_fase_pct = numeric(), interrupcion_pre = character(),
           interrupcion_post = character(), distancia_pre_s = numeric(),
           distancia_post_s = numeric(), evidencia = character()))
  ventana <- umbral_proximidad_evento_seg * fps_nominal
  resultados <- purrr::pmap_dfr(
    list(huecos$period, huecos$frame_inicio, huecos$frame_fin),
    function(p, a, b) {
      f <- fases %>% filter(period == p,
                            frame_start <= b, frame_end > a)
      solapamiento <- if (nrow(f))
        sum(pmax(0, pmin(b+1L, f$frame_end) - pmax(a, f$frame_start)))
      else 0
      pct <- 100*min(1, solapamiento/(b-a+1))
      pre <- interrupciones %>%
        filter(period == p, limite == "antes_del_hueco",
               frame_ref <= a, a-frame_ref <= ventana) %>%
        arrange(desc(frame_ref))
      post <- interrupciones %>%
        filter(period == p, limite == "despues_del_hueco",
               frame_ref >= b, frame_ref-b <= ventana) %>%
        arrange(frame_ref)
      tibble(cobertura_fase_pct = pct,
             interrupcion_pre = if (nrow(pre)) pre$interrupcion[1] else NA_character_,
             interrupcion_post = if (nrow(post)) post$interrupcion[1] else NA_character_,
             distancia_pre_s = if (nrow(pre)) (a-pre$frame_ref[1])/fps_nominal else NA_real_,
             distancia_post_s = if (nrow(post)) (post$frame_ref[1]-b)/fps_nominal else NA_real_)
    }
  )
  bind_cols(huecos, resultados) %>%
    mutate(evidencia = case_when(
      !is.na(interrupcion_pre) | !is.na(interrupcion_post) ~
        "Interrupcion proxima documentada",
      cobertura_fase_pct == 0 ~ "Sin fase registrada: indicio, no prueba",
      TRUE ~ "No concluyente: existe fase en juego"))
}

procesar_partido <- function(id) {
  
  message("\n===== ANALIZANDO PARTIDO ", id, " =====")
  
  partido <- cargar_partido(id, incluir_tracking = TRUE)
  
  meta <- partido$match_info
  
  trk <- partido$tracking
  eventos <- partido$dynamic_events
  fases <- partido$phases_of_play %>%
    mutate(period = as.integer(period), frame_start = as.integer(frame_start),
           frame_end = as.integer(frame_end))
  L <- as.numeric(meta$pitch_length); W <- as.numeric(meta$pitch_width)
  if (!is.finite(L) || !is.finite(W)) stop("Dimensiones desconocidas: ", id)
  if (!(as.integer(meta$home_team$id) == id_auckland ||
        as.integer(meta$away_team$id) == id_auckland)) stop("Sin Auckland: ", id)
  rival <- if (as.integer(meta$home_team$id) == id_auckland)
    meta$away_team$short_name else meta$home_team$short_name
  etiqueta <- paste0("Auckland FC vs ", rival, " (", id, ")")

  info <- extraer_metadatos(meta)
  jugadores <- info$jugadores
  frames_brutos <- trk %>% transmute(period = as.integer(period),
                                    frame = as.integer(frame),
                                    timestamp = as.character(timestamp)) %>%
    filter(!is.na(period), !is.na(frame))
  duplicados_frame <- sum(duplicated(frames_brutos[c("period", "frame")]))
  frames <- frames_brutos %>% distinct(period, frame, .keep_all = TRUE) %>%
    mutate(tiempo_seg = segundos_timestamp(timestamp)) %>%
    arrange(period, frame) %>% group_by(period) %>%
    mutate(delta_frame = frame - lag(frame),
           delta_t = tiempo_seg - lag(tiempo_seg),
           fps_estimado = if_else(delta_t > 0 & delta_frame > 0,
                                 delta_frame/delta_t, NA_real_),
           tiempo_inconsistente = !is.na(delta_frame) &
             (!is.finite(delta_t) | delta_t <= 0 |
                abs(delta_t - delta_frame/fps_nominal) > 0.11),
           frames_omitidos = pmax(0L, coalesce(delta_frame, 1L) - 1L)) %>%
    ungroup()
  resumen_temporal <- frames %>% summarise(
    match_id = id, rival = rival,
    fps_nominal = fps_nominal, fps_estimado_mediana = median(fps_estimado, na.rm = TRUE),
    frames_con_salto = sum(frames_omitidos > 0),
    frames_omitidos = sum(frames_omitidos),
    duplicados_frame = duplicados_frame,
    timestamps_anomalos = sum(tiempo_inconsistente, na.rm = TRUE),
    .groups = "drop")

  raw <- extraer_jugadores_tracking(trk)
  duplicados_jugadores <- sum(duplicated(raw[c("period", "frame", "player_id")]))
  raw <- raw %>% distinct(period, frame, player_id, .keep_all = TRUE) %>%
    mutate(registro_presente = TRUE)
  sec <- info$secuencias
  esperados <- sec %>% mutate(frame = purrr::map2(frame_inicio, frame_fin, seq.int)) %>%
    select(period, frame, player_id) %>% unnest(frame) %>% distinct()
  extras_tracking <- nrow(anti_join(raw, esperados,
                                     by = c("period", "frame", "player_id")))

  datos <- esperados %>%
    inner_join(frames %>% select(period, frame, tiempo_seg),
               by = c("period", "frame")) %>%
    left_join(raw, by = c("period", "frame", "player_id")) %>%
    left_join(jugadores, by = "player_id") %>%
    mutate(match_id = id,
           registro_disponible = coalesce(registro_presente, FALSE),
           tiene_coords = is.finite(x) & is.finite(y),
           estado = case_when(
             !registro_disponible ~ "Registro ausente",
             !tiene_coords ~ "Sin coordenadas",
             is_detected %in% TRUE ~ "Detectado",
             is_detected %in% FALSE ~ "Extrapolado",
             TRUE ~ "Estado desconocido"),
           fuera_cancha = tiene_coords &
             (abs(x) > L/2 | abs(y) > W/2)) %>%
    arrange(period, player_id, frame) %>%
    group_by(period, player_id) %>%
    mutate(consecutivo = coalesce(frame-lag(frame) == 1, FALSE),
           vel_kmh = if_else(consecutivo & tiene_coords &
                               coalesce(lag(tiene_coords), FALSE),
                             sqrt((x-lag(x))^2+(y-lag(y))^2)*fps_nominal*3.6,
                             NA_real_),
           transicion = case_when(
             !is.finite(vel_kmh) ~ NA_character_,
             estado == "Detectado" & lag(estado) == "Detectado" ~ "D-D",
             estado == "Extrapolado" & lag(estado) == "Extrapolado" ~ "E-E",
             TRUE ~ "Mixta/otra"),
           salto_vel = is.finite(vel_kmh) & vel_kmh > umbral_jugador_kmh) %>%
    ungroup()

  balon <- extraer_balon(trk, frames)
  # Metadatos de posicion y goles, sin suponer que el balon se detecta siempre.
  resumen_balon <- balon %>% summarise(
    n_frames_balon = n(),
    pct_balon_detectado = porc(sum(ball_detected %in% TRUE), n()),
    pct_balon_extrapolado = porc(sum(ball_detected %in% FALSE & tiene_coords), n()),
    pct_balon_sin_coords = porc(sum(!tiene_coords), n()),
    n_vel_balon_anom = sum(vel_anomala),
    n_vel_balon_DD_anom = sum(vel_anomala & transicion == "D-D"),
    vel_max_balon_kmh = max_seguro(vel_kmh), .groups = "drop")

  # --------------------------------------------------------------------------
  # A. CALIDAD: velocidades, huecos (tracklets) y anomalias temporales.
  # --------------------------------------------------------------------------
  tracklets <- extraer_tracklets(datos)
  resumen_tracklets <- tracklets %>% summarise(
    n_tracklets_rotos = n(),
    tracklet_mediana_seg = q_segura(duracion_seg, .5),
    tracklet_p95_seg = q_segura(duracion_seg, .95),
    tracklet_max_seg = max_seguro(duracion_seg),
    n_tracklets_mayor_5s = sum(duracion_seg > 5),
    .groups = "drop")
  resumen_vel <- datos %>% summarise(
    n_vel_jugador_anom = sum(salto_vel),
    n_vel_jugador_DD_anom = sum(salto_vel & transicion == "D-D"),
    n_vel_jugador_EE_anom = sum(salto_vel & transicion == "E-E"),
    vel_max_jugador_kmh = max_seguro(vel_kmh),
    pct_coords_fuera_cancha = porc(sum(fuera_cancha), sum(tiene_coords)),
    pct_jugador_detectado = porc(sum(estado == "Detectado"), n()),
    pct_jugador_extrapolado = porc(sum(estado == "Extrapolado"), n()),
    pct_jugador_sin_coords = porc(sum(!tiene_coords), n()),
    pct_jugador_estado_desconocido = porc(sum(estado == "Estado desconocido"), n()),
    .groups = "drop")
  resumen_calidad <- bind_cols(
    resumen_temporal, resumen_vel, resumen_balon, resumen_tracklets,
    tibble(duplicados_jugador = duplicados_jugadores,
           registros_extra_fuera_de_secuencias = extras_tracking)
  )
  salvar_tabla(
    datos %>% filter(salto_vel) %>%
      select(match_id, period, frame, tiempo_seg, equipo, player_id, nombre,
             estado, transicion, vel_kmh) %>% arrange(desc(vel_kmh)),
    paste0(id, "_alertas_vel_jugadores.csv"))
  salvar_tabla(
    balon %>% filter(vel_anomala) %>%
      mutate(match_id = id) %>%
      select(match_id, period, frame, tiempo_seg, ball_detected, transicion,
             vel_kmh, ball_x, ball_y, ball_z),
    paste0(id, "_alertas_vel_balon.csv"))
  salvar_tabla(tracklets, paste0(id, "_tracklets_rotos.csv"))

  # --------------------------------------------------------------------------
  # B. DISPONIBILIDAD Y DETECCION POR FRAME, POR EQUIPO Y POR MINUTO.
  # --------------------------------------------------------------------------
  deteccion_frame <- datos %>% group_by(match_id, period, frame, equipo, team_id) %>%
    summarise(n_esperados = n(), n_registrados = sum(registro_disponible),
              n_con_coords = sum(tiene_coords),
              n_detectados = sum(estado == "Detectado"),
              n_extrapolados = sum(estado == "Extrapolado"),
              n_sin_coords = sum(estado == "Sin coordenadas"),
              n_ausentes = sum(estado == "Registro ausente"),
              n_arqueros_con_coords = sum(arquero & tiene_coords),
              n_fuera = sum(fuera_cancha), .groups = "drop") %>%
    mutate(prop_deteccion = n_detectados/n_esperados,
           prop_disponibilidad = n_con_coords/n_esperados)
  # Incluye un frame aunque ambos equipos tengan cero detectados.
  global <- deteccion_frame %>% group_by(match_id, period, frame) %>%
    summarise(n_equipos = n_distinct(team_id),
              n_esperados = sum(n_esperados), n_detectados = sum(n_detectados),
              n_con_coords = sum(n_con_coords),
              n_registrados = sum(n_registrados), .groups = "drop") %>%
    left_join(frames %>% select(period, frame, tiempo_seg),
              by = c("period", "frame")) %>%
    mutate(sin_deteccion_global = n_equipos == 2 & n_esperados >= 18 &
             n_detectados == 0)
  resumen_equipos <- deteccion_frame %>% group_by(match_id, equipo, team_id) %>%
    summarise(n_frames = n(), mediana_esperados = median(n_esperados),
              mediana_registrados = median(n_registrados),
              mediana_con_coords = median(n_con_coords),
              pct_deteccion = porc(sum(n_detectados), sum(n_esperados)),
              pct_extrapolacion = porc(sum(n_extrapolados), sum(n_esperados)),
              pct_sin_coords = porc(sum(n_sin_coords+n_ausentes), sum(n_esperados)),
              pct_frames_11_esperados = 100*mean(n_esperados == 11),
              pct_frames_11_con_coords = 100*mean(n_con_coords == 11),
              pct_frames_con_arquero = 100*mean(n_arqueros_con_coords >= 1),
              pct_frames_0_detectados = 100*mean(n_detectados == 0),
              .groups = "drop")

  salvar_tabla(resumen_equipos, paste0(id, "_calidad_por_equipo.csv"))
  # Submuestreo para las tablas grandes de control (1 Hz).
  salvar_tabla(deteccion_frame %>% filter(frame %% fps_nominal == 0),
                paste0(id, "_deteccion_frame_1Hz.csv"))

  min_frames <- frames %>% transmute(period, frame,
                                    minuto = floor(tiempo_seg/60))
  deteccion_minuto <- deteccion_frame %>%
    left_join(min_frames, by = c("period", "frame")) %>%
    filter(is.finite(minuto)) %>%
    group_by(match_id, period, minuto, equipo) %>%
    summarise(n_frames = n(), n_esperados = sum(n_esperados),
              n_detectados = sum(n_detectados),
              n_con_coords = sum(n_con_coords),
              n_extrapolados = sum(n_extrapolados),
              deteccion = n_detectados/n_esperados,
              disponibilidad = n_con_coords/n_esperados,
              .groups = "drop")
  salvar_tabla(deteccion_minuto, paste0(id, "_deteccion_minuto.csv"))

  # Intervalos consecutivos sin NINGUN jugador detectado de los dos equipos.
  huecos <- global %>% group_by(period) %>% arrange(frame, .by_group = TRUE) %>%
    mutate(corte = row_number() == 1L |
             coalesce(frame-lag(frame) != 1L, TRUE) |
             coalesce(sin_deteccion_global != lag(sin_deteccion_global), TRUE),
           id_hueco = cumsum(corte)) %>% ungroup() %>%
    filter(sin_deteccion_global) %>%
    group_by(match_id, period, id_hueco) %>%
    summarise(frame_inicio = min(frame), frame_fin = max(frame),
              t_inicio_seg = min(tiempo_seg, na.rm = TRUE),
              t_fin_seg = max(tiempo_seg, na.rm = TRUE),
              duracion_seg = n()/fps_nominal,
              n_esperados_med = median(n_esperados),
              pct_con_coords = 100*sum(n_con_coords)/sum(n_esperados),
              .groups = "drop")
  interrupciones <- interrupciones_eventos(eventos)
  huecos_contexto <- contexto_huecos(huecos, fases, interrupciones)
  salvar_tabla(huecos_contexto, paste0(id, "_intervalos_0_deteccion_eventos.csv"))
  resumen_huecos <- huecos_contexto %>% summarise(
    n_intervalos_0det = n(),
    segundos_totales_0det = sum(duracion_seg),
    mayor_intervalo_0det_seg = max_seguro(duracion_seg),
    n_0det_con_interrupcion = sum(evidencia == "Interrupcion proxima documentada"),
    n_0det_sin_fase = sum(cobertura_fase_pct == 0),
    .groups = "drop")

  frames_fase <- marcar_fases(frames %>% select(period, frame), fases)
  # Periodos sin fase: candidatos a pausas o balon fuera de juego.
  # Incluye tambien huecos de anotacion; no se igualan automaticamente a pausas.
  pausas <- frames_fase %>%
    left_join(frames %>% select(period, frame, tiempo_seg),
              by = c("period", "frame")) %>%
    group_by(period) %>% arrange(frame, .by_group = TRUE) %>%
    mutate(corte = row_number() == 1L |
             coalesce(frame - lag(frame) != 1L, TRUE) |
             coalesce(en_fase != lag(en_fase), TRUE),
           bloque = cumsum(corte)) %>% ungroup() %>%
    filter(!en_fase) %>% group_by(period, bloque) %>%
    summarise(frame_inicio = min(frame), frame_fin = max(frame),
              t_inicio_seg = min(tiempo_seg, na.rm = TRUE),
              t_fin_seg = max(tiempo_seg, na.rm = TRUE),
              duracion_seg = n()/fps_nominal, .groups = "drop") %>%
    mutate(match_id = id)
  pausas <- contexto_huecos(pausas, fases, interrupciones)
  salvar_tabla(pausas, paste0(id, "_intervalos_sin_fase_pausas.csv"))

  # Cronologia observacional de interrupciones y menciones de goles.
  # 'goal_for'/'goal_against' son relativos al evento, no a Auckland.
  cronologia <- interrupciones %>%
    left_join(frames %>% select(period, frame, tiempo_seg) %>%
                rename(frame_ref = frame), by = c("period", "frame_ref")) %>%
    mutate(match_id = id, minuto_juego = tiempo_seg/60) %>%
    arrange(period, frame_ref)
  salvar_tabla(cronologia, paste0(id, "_cronologia_interrupciones_goles.csv"))
  goles_mencionados <- cronologia %>%
    filter(grepl("^goal_", interrupcion))
  salvar_tabla(goles_mencionados, paste0(id, "_menciones_de_goles.csv"))

  global <- global %>% left_join(frames_fase,
                                by = c("period", "frame"))
  resumen_fase <- global %>% summarise(
    n_frames_en_fase = sum(en_fase, na.rm = TRUE),
    n_frames_fuera_fase = sum(!en_fase, na.rm = TRUE),
    pct_0det_en_fase = porc(sum(sin_deteccion_global & en_fase, na.rm = TRUE),
                            sum(en_fase, na.rm = TRUE)),
    pct_0det_fuera_fase = porc(sum(sin_deteccion_global & !en_fase, na.rm = TRUE),
                               sum(!en_fase, na.rm = TRUE)),
    .groups = "drop")
  # Cruce de probabilidad descriptiva de deteccion con presencia/ausencia de fase.
  fase_det <- global %>% group_by(match_id, en_fase) %>%
    summarise(n_frames = n(), n_esperados = sum(n_esperados),
              n_detectados = sum(n_detectados),
              prop_deteccion = n_detectados/n_esperados,
              pct_frames_0det = 100*mean(sin_deteccion_global),
              .groups = "drop")
  salvar_tabla(fase_det, paste0(id, "_deteccion_segun_fase.csv"))

  g <- ggplot(deteccion_minuto %>%
                pivot_longer(c(deteccion, disponibilidad),
                             names_to = "variable", values_to = "proporcion"),
              aes(minuto, proporcion, colour = variable,
                  group = interaction(variable, period))) +
    geom_line(linewidth = .75) +
    facet_grid(equipo ~ period, scales = "free_x") +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent_format()) +
    scale_colour_manual(values = c(deteccion = "#266caa",
                                   disponibilidad = "#e58c33"),
                        labels = c(deteccion = "Deteccion directa",
                                   disponibilidad = "Coordenadas disponibles")) +
    labs(title = paste("Calidad temporal -", etiqueta),
         subtitle = "Promedio ponderado por jugadores esperados; segundo tiempo comienza en minuto 45",
         x = "Minuto de juego", y = "Porcentaje de jugadores", colour = "Indicador") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_deteccion_por_minuto.png"), 13, 8)

  # Rectangulos para huecos prolongados, sobre una serie por segundo.
  serie_seg <- global %>% filter(is.finite(tiempo_seg)) %>%
    mutate(segundo = floor(tiempo_seg)) %>%
    group_by(period, segundo) %>%
    summarise(deteccion = sum(n_detectados)/sum(n_esperados),
              disponibilidad = sum(n_con_coords)/sum(n_esperados),
              .groups = "drop")
  g <- ggplot(serie_seg, aes(segundo/60, deteccion)) +
    geom_rect(data = huecos_contexto %>%
                filter(duracion_seg >= umbral_ausencia_seg),
              aes(xmin = t_inicio_seg/60, xmax = (t_fin_seg+.1)/60,
                  ymin = -Inf, ymax = Inf), inherit.aes = FALSE,
              fill = "#de7348", alpha = .22) +
    geom_line(colour = "#285e94", linewidth = .6) +
    facet_wrap(~ period, scales = "free_x", ncol = 1) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent_format()) +
    labs(title = paste("Intervalos sin deteccion -", etiqueta),
         subtitle = "Franja naranja: cero jugadores detectados durante >= 5 s",
         x = "Minuto de juego", y = "Deteccion directa en ambos equipos") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_huecos_globales_serie_1s.png"), 12, 6)

  # --------------------------------------------------------------------------
  # C. PRESENCIA, CONTEXTO TEMPORAL, ROLES Y SESGOS DE MUESTREO ESPACIAL.
  # --------------------------------------------------------------------------
  # Metadatos de goles: no se inventan minutos de gol sin eventos de goles.
  # Para verificar inicio y fin de cada periodo, se comparan los frames del
  # fichero con los periodos declarados en match.json.
  extremos_periodo <- frames %>% group_by(period) %>% summarise(
    primer_frame_observado = min(frame), ultimo_frame_observado = max(frame),
    primer_segundo = min(tiempo_seg, na.rm = TRUE),
    ultimo_segundo = max(tiempo_seg, na.rm = TRUE),
    .groups = "drop") %>%
    left_join(info$periodos, by = "period") %>%
    mutate(match_id = id,
           diferencia_inicio_frames = primer_frame_observado - inicio,
           diferencia_fin_frames = (fin_exclusivo-1L) - ultimo_frame_observado)
  salvar_tabla(extremos_periodo, paste0(id, "_alineacion_periodos.csv"))

  # En algunos encuentros hay 21 jugadores si hubo expulsion; se registra
  # primero el numero ESPERADO en la planilla y luego los que tienen coords.
  distribucion_presencia <- deteccion_frame %>%
    group_by(match_id, equipo, n_esperados, n_registrados, n_con_coords) %>%
    summarise(n_frames = n(), .groups = "drop") %>%
    arrange(equipo, desc(n_frames))
  salvar_tabla(distribucion_presencia, paste0(id, "_jugadores_por_frame.csv"))
  g <- deteccion_frame %>%
    select(equipo, n_esperados, n_con_coords, n_detectados) %>%
    pivot_longer(c(n_esperados, n_con_coords, n_detectados),
                 names_to = "criterio", values_to = "n") %>%
    ggplot(aes(n, fill = criterio)) +
    geom_bar(position = "dodge") + facet_wrap(~ equipo, ncol = 1, scales = "free_y") +
    scale_x_continuous(breaks = 0:11) +
    labs(title = paste("Jugadores por frame -", etiqueta),
         x = "Numero de jugadores", y = "Numero de frames", fill = "Medida") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_jugadores_por_frame.png"), 12, 7)

  # El campo esta centrado en (0,0) y x sigue la longitud (SkillCorner).
  # ATAQUE POSITIVO: se voltea x para que CADA equipo ataque a la derecha.
  # Nunca se voltean ambos equipos en el mismo sentido al calcular distancias.
  sentidos <- tibble(period = seq_along(meta$home_team_side),
                    home_hacia_derecha = purrr::map_lgl(meta$home_team_side,
                                      ~ identical(.x, "left_to_right")))
  # En la muestra de SC, home_team_side indica direccion de ataque local.
  datos <- datos %>% left_join(sentidos, by = "period") %>%
    mutate(ataque_derecha = if_else(team_id == as.integer(meta$home_team$id),
                                   home_hacia_derecha, !home_hacia_derecha),
           x_ataque = if_else(ataque_derecha, x, -x),
           y_ataque = if_else(ataque_derecha, y, -y))

  # Submuestreo sistematico a 1 Hz: evita que el mapa dependa de 10 registros
  # casi identicos por segundo y reduce el costo de memoria.
  espacial <- datos %>% filter(frame %% fps_nominal == 0,
                              tiene_coords, !fuera_cancha,
                              estado %in% c("Detectado", "Extrapolado"))
  nx <- ceiling(L/5); ny <- ceiling(W/5)
  dx <- L/nx; dy <- W/ny
  espacial <- espacial %>%
    mutate(ix = pmax(0L, pmin(nx-1L, floor((x_ataque+L/2)/dx))),
           iy = pmax(0L, pmin(ny-1L, floor((y_ataque+W/2)/dy))),
           cx = -L/2 + (ix+.5)*dx,
           cy = -W/2 + (iy+.5)*dy)
  n_1hz <- frames %>% filter(frame %% fps_nominal == 0) %>% nrow()
  mapa <- espacial %>% group_by(match_id, equipo, cx, cy) %>%
    summarise(n_total = n(), n_detectados = sum(estado == "Detectado"),
              n_extrapolados = sum(estado == "Extrapolado"),
              prop_deteccion = n_detectados/n_total,
              ocupacion_total = n_total/n_1hz,
              ocupacion_detectada = n_detectados/n_1hz,
              .groups = "drop")
  salvar_tabla(mapa, paste0(id, "_grilla_densidad_deteccion.csv"))

  g <- ggplot(mapa, aes(cx, cy, fill = ocupacion_detectada)) +
    geom_tile(width = dx, height = dy) +
    scale_fill_viridis_c(option = "C", na.value = "white") +
    dibujar_cancha(L, W) + facet_wrap(~ equipo, ncol = 1) +
    labs(title = paste("Densidad de observaciones directas -", etiqueta),
         subtitle = "Escala: jugadores detectados por frame muestreado (1 Hz); ataque a la derecha",
         x = "Longitud (m)", y = "Anchura (m)", fill = "Jug./frame") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_mapa_densidad_detectada.png"), 12, 8)

  g <- ggplot(mapa %>% filter(n_total >= 30),
              aes(cx, cy, fill = prop_deteccion)) +
    geom_tile(width = dx, height = dy) +
    scale_fill_viridis_c(option = "D", limits = c(0, 1),
                         labels = scales::percent_format(), na.value = "white") +
    dibujar_cancha(L, W) + facet_wrap(~ equipo, ncol = 1) +
    labs(title = paste("Sesgo espacial de deteccion -", etiqueta),
         subtitle = "Detectados / (detectados + extrapolados). Zonas con <30 observaciones omitidas",
         x = "Longitud (m)", y = "Anchura (m)", fill = "Deteccion") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_mapa_prob_deteccion_zona.png"), 12, 8)

  # Descripcion, NO validacion automatica estricta de posicion nominal:
  # los jugadores cambian de rol durante una jugada.
  posiciones <- espacial %>% filter(estado == "Detectado") %>%
    group_by(match_id, equipo, player_id, nombre, grupo_tactico, posicion) %>%
    summarise(n_detectados_1Hz = n(),
              x_mediana_ataque = median(x_ataque),
              y_mediana_ataque = median(y_ataque),
              x_p10 = q_segura(x_ataque, .10), x_p90 = q_segura(x_ataque, .90),
              y_p10 = q_segura(y_ataque, .10), y_p90 = q_segura(y_ataque, .90),
              .groups = "drop") %>%
    mutate(alerta_rol = case_when(
      n_detectados_1Hz < 60 ~ "Muestra directa insuficiente",
      grupo_tactico == "Arquero" & x_mediana_ataque > -L/4 ~
        "Revisar: arquero lejos de su arco habitual",
      grupo_tactico == "Defensas" & x_mediana_ataque > L/4 ~
        "Revisar: defensor muy adelantado",
      TRUE ~ "Sin alerta automatica"))
  salvar_tabla(posiciones, paste0(id, "_posiciones_por_rol.csv"))
  g <- ggplot(posiciones,
              aes(x_mediana_ataque, reorder(nombre, x_mediana_ataque),
                  colour = grupo_tactico)) +
    geom_point(size = 2) + geom_vline(xintercept = 0, linetype = 3) +
    facet_wrap(~ equipo, ncol = 2, scales = "free_y") +
    labs(title = paste("Ubicacion longitudinal por rol -", etiqueta),
         subtitle = "Posicion mediana de las observaciones directas a 1 Hz",
         x = "Coordenada longitudinal normalizada (m)", y = "Jugador",
         colour = "Grupo") + theme_minimal()
  salvar_grafico(g, paste0(id, "_posicion_mediana_por_rol.png"), 13, 9)

  # Densidad por linea funcional de Auckland; datos solo detectados, a 1 Hz.
  rol_mapa <- espacial %>% filter(es_auckland, estado == "Detectado") %>%
    count(grupo_tactico, cx, cy, name = "n")
  g <- ggplot(rol_mapa, aes(cx, cy, fill = n/n_1hz)) +
    geom_tile(width = dx, height = dy) +
    scale_fill_viridis_c(option = "C") + dibujar_cancha(L, W) +
    facet_wrap(~ grupo_tactico, ncol = 2) +
    labs(title = paste("Distribucion por roles de Auckland -", id),
         subtitle = "Solo detecciones directas, 1 Hz; ataque a la derecha",
         x = "Longitud (m)", y = "Anchura (m)", fill = "Jug./frame") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_mapa_roles_auckland.png"), 12, 8)

  # Trayectorias AGREGADAS por jugador: punto medio cada 15 segundos de juego.
  # No unir huecos ni extrapolaciones: segmentos separados si falta >30 segundos.
  trayectorias <- espacial %>% filter(es_auckland, estado == "Detectado") %>%
    mutate(bloque_15s = floor(tiempo_seg/15)) %>%
    group_by(match_id, period, player_id, nombre, grupo_tactico, bloque_15s) %>%
    summarise(x = median(x_ataque), y = median(y_ataque),
              n_directos = n(), .groups = "drop") %>%
    filter(n_directos >= 4) %>%
    arrange(period, player_id, bloque_15s) %>%
    group_by(period, player_id) %>%
    mutate(corte = row_number() == 1L |
             coalesce(bloque_15s-lag(bloque_15s) > 2L, TRUE),
           segmento = cumsum(corte)) %>% ungroup()
  salvar_tabla(trayectorias, paste0(id, "_trayectorias_15seg_auckland.csv"))
  g <- ggplot(trayectorias, aes(x, y,
              group = interaction(period, player_id, segmento))) +
    geom_path(alpha = .48, linewidth = .45, colour = "#173d8a") +
    dibujar_cancha(L, W) + facet_wrap(~ grupo_tactico, ncol = 2) +
    labs(title = paste("Trayectorias agregadas Auckland -", id),
         subtitle = "Medianas cada 15s de detecciones directas. Cortes cuando faltan >30s",
         x = "Longitud (m)", y = "Anchura (m)") +
    theme_minimal()
  salvar_grafico(g, paste0(id, "_trayectorias_auckland.png"), 12, 8)

  # Distancia a la pelota: sesgo del tracking broadcast por encuadre.
  # Solo cuando el balon tiene deteccion DIRECTA y posicion valida.
  dist_balon <- datos %>% filter(frame %% fps_nominal == 0) %>%
    left_join(balon %>% select(period, frame, ball_x, ball_y, ball_detected),
              by = c("period", "frame")) %>%
    filter(tiene_coords, is.finite(ball_x), is.finite(ball_y),
           ball_detected %in% TRUE,
           estado %in% c("Detectado", "Extrapolado")) %>%
    mutate(distancia_balon = sqrt((x-ball_x)^2+(y-ball_y)^2),
           tramo = 5*floor(distancia_balon/5)) %>%
    group_by(match_id, equipo, tramo) %>%
    summarise(n = n(), prop_detectados = mean(estado == "Detectado"),
              .groups = "drop")
  salvar_tabla(dist_balon, paste0(id, "_deteccion_distancia_balon.csv"))
  g <- ggplot(dist_balon %>% filter(n >= 30),
              aes(tramo+2.5, prop_detectados, colour = equipo)) +
    geom_line(linewidth = .9) + geom_point(size = 1.4) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent_format()) +
    labs(title = paste("Deteccion segun distancia al balon -", etiqueta),
         x = "Distancia al balon (m)", y = "Fraccion detectada",
         colour = "Equipo") + theme_minimal()
  salvar_grafico(g, paste0(id, "_deteccion_distancia_balon.png"), 10, 6)

  # Criterios preparatorios para Voronoi: SOLO diagnostico de elegibilidad.
  # No afirmar aun que 50% de deteccion es suficiente para inferencia tactica.
  elegibilidad <- deteccion_frame %>% group_by(match_id, period, frame) %>%
    summarise(n_equipos = n_distinct(team_id),
              n_esperados = sum(n_esperados),
              n_validos = sum(n_con_coords-n_fuera),
              min_prop_detectados = min(prop_deteccion), .groups = "drop") %>%
    left_join(frames_fase, by = c("period", "frame")) %>%
    mutate(completo = n_equipos == 2 & n_esperados >= 18 &
             n_validos == n_esperados,
           apto_exploratorio = completo & en_fase &
             min_prop_detectados >= umbral_ratio_voronoi)
  resumen_voronoi <- elegibilidad %>% summarise(
    frames_evaluados = n(), frames_completos = sum(completo),
    pct_frames_completos = 100*mean(completo),
    frames_aptos_exploratorios = sum(apto_exploratorio),
    pct_aptos_exploratorios = 100*mean(apto_exploratorio),
    .groups = "drop")
  salvar_tabla(elegibilidad %>% filter(frame %% fps_nominal == 0),
                paste0(id, "_elegibilidad_voronoi_1Hz.csv"))

  message("Partido ", id, " procesado; exportados CSV y PNG.")
  # Se liberan los objetos pesados al salir de la funcion (no se acumulan).
  list(calidad = resumen_calidad,
       equipos = resumen_equipos,
       huecos = resumen_huecos %>% mutate(match_id = id, rival = rival),
       fases = resumen_fase %>% mutate(match_id = id, rival = rival),
       voronoi = resumen_voronoi %>% mutate(match_id = id, rival = rival),
       posiciones = posiciones)
}

# ==============================================================================
# 5. EJECUCION DE LOS SIETE PARTIDOS, CON RESULTADOS CONSOLIDADOS
# ==============================================================================
# Se procesan los 7 IDs aunque esta conversacion no tenga todos los archivos.
# El bloque inicial los descargara desde el repositorio si se ejecuta online.
# Se usa tryCatch por partido para que una ausencia puntual no borre lo anterior.
resultados <- list()
fallos <- tibble(match_id = character(), detalle = character())
for (id in ids_interes) {
  res <- tryCatch(procesar_partido(id), error = function(e) {
    message("ERROR EN ", id, ": ", conditionMessage(e))
    fallos <<- bind_rows(fallos,
                         tibble(match_id = id, detalle = conditionMessage(e)))
    NULL
  })
  if (!is.null(res)) resultados[[id]] <- res
  gc(verbose = FALSE)
}
salvar_tabla(fallos, "00_fallos_de_procesamiento.csv")
if (!setequal(names(resultados), ids_interes)) stop("EDA incompleto: revisar 00_fallos_de_procesamiento.csv antes de consolidar.")

resumen_calidad_7 <- purrr::map_dfr(resultados, "calidad") %>%
  arrange(match(match_id, ids_interes))
resumen_equipos_7 <- purrr::map_dfr(resultados, "equipos")
resumen_huecos_7 <- purrr::map_dfr(resultados, "huecos")
resumen_fases_7 <- purrr::map_dfr(resultados, "fases")
resumen_voronoi_7 <- purrr::map_dfr(resultados, "voronoi")
posiciones_7 <- purrr::map_dfr(resultados, "posiciones")

salvar_tabla(resumen_calidad_7, "00_resumen_calidad_7_partidos.csv")
salvar_tabla(resumen_equipos_7, "00_resumen_deteccion_equipos_7_partidos.csv")
salvar_tabla(resumen_huecos_7, "00_resumen_huecos_0det_7_partidos.csv")
salvar_tabla(resumen_fases_7, "00_resumen_deteccion_en_fases_7_partidos.csv")
salvar_tabla(resumen_voronoi_7, "00_resumen_elegibilidad_voronoi_7_partidos.csv")
salvar_tabla(posiciones_7, "00_resumen_posiciones_jugadores_7_partidos.csv")

# Tabla panoramica mas corta y directamente util para el texto del informe.
tabla_sintesis_7 <- resumen_calidad_7 %>%
  left_join(resumen_huecos_7 %>%
              select(match_id, n_intervalos_0det, segundos_totales_0det,
                     mayor_intervalo_0det_seg, n_0det_con_interrupcion,
                     n_0det_sin_fase), by = "match_id") %>%
  left_join(resumen_voronoi_7 %>%
              select(match_id, pct_aptos_exploratorios), by = "match_id") %>%
  select(match_id, rival, fps_estimado_mediana, frames_omitidos,
         duplicados_frame, timestamps_anomalos,
         n_vel_jugador_anom, n_vel_jugador_DD_anom, n_vel_jugador_EE_anom,
         n_vel_balon_anom, n_vel_balon_DD_anom, pct_jugador_detectado,
         pct_jugador_extrapolado, n_tracklets_rotos,
         tracklet_p95_seg, tracklet_max_seg,
         n_intervalos_0det, segundos_totales_0det,
         mayor_intervalo_0det_seg, n_0det_con_interrupcion,
         n_0det_sin_fase, pct_aptos_exploratorios)
salvar_tabla(tabla_sintesis_7, "00_TABLA_SINTESIS_PARA_INFORME.csv")

print(tabla_sintesis_7, width = Inf, n = Inf)
print(resumen_equipos_7, width = Inf, n = Inf)

# Graficos comparativos entre partidos.
g <- ggplot(resumen_equipos_7,
            aes(factor(match_id, levels = ids_interes), pct_deteccion,
                fill = equipo == "Auckland FC")) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("TRUE" = "#2659ad", "FALSE" = "#dc9345"),
                    labels = c("TRUE" = "Auckland", "FALSE" = "Rival")) +
  labs(title = "Calidad de deteccion por partido y equipo",
       x = "ID partido", y = "Deteccion directa (%)", fill = "Equipo") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 35, hjust = 1))
salvar_grafico(g, "00_comparacion_deteccion_7.png", 12, 6)

g <- ggplot(resumen_calidad_7,
            aes(factor(match_id, levels = ids_interes), tracklet_p95_seg)) +
  geom_col(fill = "#3e76ac") +
  labs(title = "Percentil 95 de duracion sin deteccion por jugador",
       subtitle = "Tracklet roto = bloque continuo sin observacion directa",
       x = "ID partido", y = "P95 (segundos)") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 35, hjust = 1))
salvar_grafico(g, "00_comparacion_tracklets_p95_7.png", 11, 6)

g <- resumen_fases_7 %>%
  select(match_id, pct_0det_en_fase, pct_0det_fuera_fase) %>%
  pivot_longer(-match_id, names_to = "contexto", values_to = "pct_0det") %>%
  ggplot(aes(factor(match_id, levels = ids_interes), pct_0det, fill = contexto)) +
  geom_col(position = "dodge") +
  labs(title = "Frames con cero deteccion: juego vs sin fase",
       subtitle = "Fuera de fase no prueba por si solo que el balon estaba detenido",
       x = "Partido", y = "Frames con 0 deteccion (%)", fill = "Contexto") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 35, hjust = 1))
salvar_grafico(g, "00_comparacion_cero_deteccion_fases_7.png", 12, 6)

message("\nFIN: tablas y figuras en ", salida)
# Objetos principales en el entorno: tabla_sintesis_7, resumen_calidad_7,
# resumen_equipos_7, resumen_huecos_7, resumen_fases_7,
# resumen_voronoi_7, posiciones_7. La funcion cargar_partido() permanece.


# ==============================================================================
# DETECCION SEGUN DISTANCIA AL BALON - SIETE PARTIDOS
# ==============================================================================

ids_interes <- c(
  "2017461", "2015213", "2007721",
  "1996436", "1986691", "1899585",
  "1886347"
)

# Carpeta general de resultados

salida <- file.path(
  carpeta_resultados,
  "EDA_Auckland_7_partidos"
)

# Cargar las tablas de cada partido desde la carpeta de salida del EDA

distancia_balon_7 <- map_dfr(
  ids_interes,
  function(id) {
    
    ruta <- file.path(
      salida,
      paste0(id, "_deteccion_distancia_balon.csv")
    )
    
    if (!file.exists(ruta)) {
      stop(paste("No se encuentra el archivo:", ruta))
    }
    
    read_csv(ruta, show_col_types = FALSE)
  }
)

# Diferenciar Auckland FC de sus rivales

distancia_balon_7 <- distancia_balon_7 %>%
  mutate(
    equipo_grupo = if_else(
      equipo == "Auckland FC",
      "Auckland FC",
      "Rival"
    )
  )

# Calcular la proporcion de deteccion conjunta
# ponderada por la cantidad de observaciones

resumen_distancia_balon_7 <- distancia_balon_7 %>%
  group_by(equipo_grupo, tramo) %>%
  summarise(
    n_observaciones = sum(n),
    n_detectados = sum(n * prop_detectados),
    prop_detectados = n_detectados / n_observaciones,
    .groups = "drop"
  ) %>%
  mutate(
    distancia_media_tramo = tramo + 2.5
  )

# Guardar tabla general

write_csv(
  resumen_distancia_balon_7,
  file.path(
    salida,
    "00_resumen_deteccion_distancia_balon_7.csv"
  )
)

# Generar grafico general

grafico_distancia_balon_7 <- ggplot(
  resumen_distancia_balon_7 %>%
    filter(n_observaciones >= 30),
  aes(
    x = distancia_media_tramo,
    y = prop_detectados,
    colour = equipo_grupo
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(
    values = c(
      "Auckland FC" = "#2554A4",
      "Rival" = "#DE9845"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = percent_format(accuracy = 1)
  ) +
  scale_x_continuous(
    breaks = seq(0, 130, by = 10)
  ) +
  labs(
    title = "Detección según distancia al balón",
    subtitle = "Resultados agregados de los siete partidos",
    x = "Distancia al balón (m)",
    y = "Proporción de detección directa",
    colour = "Equipo",
    caption = paste(
      "Balón detectado directamente.",
      "Intervalos con al menos 30 observaciones."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16),
    legend.position = "right"
  )

# Mostrar grafico

print(grafico_distancia_balon_7)

# Guardar grafico en la carpeta general

ggsave(
  filename = file.path(
    salida,
    "00_deteccion_distancia_balon_7.png"
  ),
  plot = grafico_distancia_balon_7,
  width = 12,
  height = 6,
  dpi = 300
)


# Tabla 4: mediana de medianas jugador-partido (sin excluir alertas de escasez,
# coherente con la descripción del PDF); guardar explícitamente.
roles_auckland <- posiciones_7 %>% filter(equipo=="Auckland FC") %>% group_by(grupo_tactico) %>% summarise(n_auckland=n(),auckland=median(x_mediana_ataque,na.rm=TRUE),.groups="drop")
roles_todos <- posiciones_7 %>% group_by(grupo_tactico) %>% summarise(n_ambos=n(),ambos=median(x_mediana_ataque,na.rm=TRUE),.groups="drop")
salvar_tabla(full_join(roles_auckland,roles_todos,by="grupo_tactico"),"00_tabla_posiciones_por_rol.csv")
registrar_sesion("02_eda")

writeLines(sha_datos,file.path(salida,"00_eda_completado.txt"))
