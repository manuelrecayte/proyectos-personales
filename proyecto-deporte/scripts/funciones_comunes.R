# Funciones sin ejecución de análisis. Requiere 00_config.R.
cargar_partido <- function(match_id, ruta_base = carpeta_destino, incluir_tracking = TRUE) {
  match_id <- as.character(match_id)
  dir_partido <- file.path(ruta_base, match_id)
  
  datos <- list(
    match_info     = fromJSON(file.path(dir_partido, paste0(match_id, "_match.json"))),
    dynamic_events = read_csv(file.path(dir_partido, paste0(match_id, "_dynamic_events.csv")), show_col_types = FALSE),
    phases_of_play = read_csv(file.path(dir_partido, paste0(match_id, "_phases_of_play.csv")), show_col_types = FALSE)
  )
  
  # El tracking ocupa mucha memoria RAM; permite cargarlo opcionalmente
  if (incluir_tracking) {
    con <- gzfile(file.path(dir_partido, paste0(match_id, "_tracking_extrapolated.jsonl.gz")), open = "rt")
    on.exit(close(con), add = TRUE)
    datos$tracking <- stream_in(con, verbose = FALSE)
  }
  
  return(datos)
}

v_scalar <- function(x, defecto = NA) if (length(x) == 1L && is.atomic(x)) x else defecto
v_num <- function(x) as.numeric(v_scalar(x, NA_real_))
v_chr <- function(x) as.character(v_scalar(x, NA_character_))
v_periodo <- function(x) as.integer(sub("^period_", "", v_chr(x)))

# Se lee JSON sin simplificar SOLO para metadatos: evita los errores anteriores
# al recorrer data.frames anidados. Acepta sequences y by_period.
v_meta <- function(id) {
  ruta <- file.path(carpeta_destino, id, paste0(id, "_match.json"))
  m <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
  per <- map_dfr(m$match_periods, function(p) tibble(
    period = as.integer(p$period), inicio = as.integer(p$start_frame),
    fin = as.integer(p$end_frame)))
  jug <- map_dfr(m$players, function(p) tibble(
    player_id = as.integer(p$id), team_id = as.integer(p$team_id),
    nombre = v_chr(p$short_name), numero = v_num(p$number),
    rol = v_chr(p$player_role$acronym), grupo = v_chr(p$player_role$position_group),
    minutos = v_num(p$playing_time$total$minutes_played))) %>%
    mutate(es_auc = team_id == id_auc_v)
  # minutos nulos corresponden a suplentes sin participacion SOLO si no hay secuencias.
  sec <- map_dfr(m$players, function(p) {
    s <- p$playing_time$sequences
    if (!length(s)) s <- p$playing_time$by_period
    if (!length(s)) return(tibble(player_id=integer(), period=integer(), a=integer(), b=integer()))
    map_dfr(s, function(q) tibble(player_id = as.integer(p$id),
                                  period = v_periodo(if (is.null(q$period)) q$name else q$period),
                                  a = as.integer(v_num(q$start_frame)), b = as.integer(v_num(q$end_frame))))
  })
  if (!nrow(sec) || anyNA(sec) || any(sec$b < sec$a)) stop("Secuencias invalidas: ", id)
  sec <- sec %>% inner_join(per, by = "period") %>%
    mutate(a = pmax(a, inicio), b = pmin(b, fin - 1L)) %>%
    filter(a <= b) %>% select(player_id, period, a, b) %>% distinct()
  if (any(is.na(jug$minutos) & jug$player_id %in% sec$player_id)) stop("Minutos faltantes: ", id)
  if (any(jug$minutos > 0 & !jug$player_id %in% sec$player_id, na.rm = TRUE)) stop("Jugador activo sin secuencia: ", id)
  jug$minutos[is.na(jug$minutos)] <- 0
  stopifnot(!anyDuplicated(jug$player_id), id_auc_v %in% jug$team_id)
  L <- as.numeric(m$pitch_length); W <- as.numeric(m$pitch_width)
  stopifnot(length(L)==1L, length(W)==1L, is.finite(L), is.finite(W), L>0, W>0)
  list(jug = jug, sec = sec, per = per, L = L, W = W,
       home = as.integer(m$home_team$id), away = as.integer(m$away_team$id),
       sentidos = unlist(m$home_team_side),
       rival = if (m$home_team$id == id_auc_v) m$away_team$short_name else m$home_team$short_name)
}

# Extraer tracking y respetar la estructura de lista de player_data.
# No se usa is_detected en ninguna seleccion de frames ni en el peso.
v_tracking <- function(trk) {
  trk %>% select(period, frame, player_data) %>%
    filter(!is.na(period), !is.na(frame)) %>%
    mutate(player_data = map(player_data, function(p) {
      if (is.null(p) || NROW(p)==0L) return(tibble(player_id=integer(),x=double(),y=double()))
      as_tibble(p) %>% transmute(player_id=as.integer(player_id),x=as.numeric(x),y=as.numeric(y))
    })) %>% unnest(player_data) %>%
    transmute(period=as.integer(period),frame=as.integer(frame),player_id,x,y)
}

