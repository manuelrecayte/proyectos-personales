source("scripts/00_config.R", encoding = "UTF-8", local=TRUE)
source("scripts/funciones_comunes.R", encoding="UTF-8", local=TRUE)
sha_datos <- verificar_datos()
if (!file.exists(file.path(carpeta_resultados, "voronoi","00_voronoi_completado.txt"))) stop("Ejecutar 03_voronoi.R completo")
stopifnot(exists('v_meta'), exists('v_tracking'), exists('cargar_partido'))
ids_ge <- ids_interes
base_ge <- file.path(carpeta_resultados, "voronoi")
salida_ge <- file.path(
  base_ge,
  paste0("generacion_espacios_",modo_ge)
)

dir.create(
  salida_ge,
  recursive = TRUE,
  showWarnings = FALSE
)
unlink(file.path(salida_ge,"00_ge_completado.txt"))
par_ge <- read_csv(
  file.path(base_ge, "00_parametros.csv"),
  col_types = cols(partidos = col_character(), revision=col_character(), manifest_md5=col_character()),
  show_col_types = FALSE
)

stopifnot(
  nrow(par_ge) == 1,
  par_ge$fps == 10,
  par_ge$paso == 10,
  par_ge$nx == 54, par_ge$ny == 34,
  identical(as.character(par_ge$revision),sha_datos),
  identical(as.character(par_ge$manifest_md5),unname(tools::md5sum(archivo_manifest))),
  setequal(
    strsplit(as.character(par_ge$partidos), ",", fixed = TRUE)[[1]],
    ids_ge
  )
)
objetivos_ge <- read_csv(file.path(base_ge,'00_seleccion_jugadores.csv'),show_col_types=FALSE) %>% filter(seleccionado)
# Parametros exploratorios, no umbrales validados.
quieto_ge <- 5       # recorrido maximo (m) en 3 s, medido a 1 Hz
solape_ge <- 15     # al menos 1,5 s de desmarque anotado (10 Hz)
radio_ge <- 25       # distancia maxima entre posiciones iniciales (m)
area_c_ge <- 400     # diferencia maxima inicial de area propia clasica (m2)
area_a_ge <- 1000     # idem Apolonio
area_equipo_ge <- 1250 # diferencia maxima inicial de area colectiva en cada modelo
# Limite original: 180000 frames / 10 Hz = 300 min.
# En la muestra equivale a buscar controles en todo el mismo periodo.
ventana_control_ge <- 180000L
save_ge <- function(x,n) write_csv(x,file.path(salida_ge,n),na='')
plot_ge <- function(g,n) ggsave(file.path(salida_ge,n),g,width=12,height=7,dpi=250,bg='white')
# Solapamiento positivo de intervalos [inicio,fin) con [t,t+30).
# Se excluyen tambien contactos en los extremos para posesion individual.
solapa_ge <- function(t,a,b,extremos=FALSE) {
  if (!length(a)) return(rep(FALSE,length(t)))
  if(extremos) return(findInterval(t+30,sort(a))-findInterval(t-1,sort(b))>0)
  findInterval(t+29,sort(a))-findInterval(t,sort(b))>0
}
# Firma de los jugadores activos en los cuatro instantes y ausencia de cambios
# de planilla dentro de la ventana, incluidos rivales.
plantilla_ge <- function(t,sec) {
  vapply(t,function(f) {
    if(any((sec$a>f & sec$a<=f+30) | (sec$b>=f & sec$b<f+30))) return(NA_character_)
    paste(sort(unique(sec$player_id[sec$a<=f & sec$b>=f+30])),collapse=':')
  },character(1))
}
procesar_ge <- function(id) {
  message('Generacion de espacios: ',id)
  dir <- file.path(base_ge,paste0('Analisis_',id))
  a <- read_csv(file.path(dir,'02_areas_jugador_frame.csv'),show_col_types=FALSE) %>% mutate(match_id=as.character(match_id))
  eq <- read_csv(file.path(dir,'03_areas_equipo_frame.csv'),show_col_types=FALSE) %>% mutate(match_id=as.character(match_id))
  stopifnot(!anyDuplicated(a[c('period','frame','player_id')]),!anyDuplicated(eq[c('period','frame')]))
  m <- v_meta(id)
  p <- cargar_partido(id,ruta_base=carpeta_destino,incluir_tracking=TRUE)
  # Solo necesitamos posiciones a 1 Hz; no se filtra por is_detected.
  tr <- p$tracking %>% filter(!is.na(period),!is.na(frame),frame %% 10L==0L)
  p$tracking <- NULL
  stopifnot(is.data.frame(tr$ball_data))
  ball <- tibble(period=as.integer(tr$period),frame=as.integer(tr$frame),
                 bx=as.numeric(tr$ball_data$x),by=as.numeric(tr$ball_data$y))
  xy <- v_tracking(tr) %>% filter(player_id %in% objetivos_ge$player_id)
  rm(tr); gc(verbose=FALSE)
  stopifnot(!anyDuplicated(xy[c('period','frame','player_id')]))
  # Identificar una fase UNICA y su tipo para comparar contextos similares.
  f <- p$phases_of_play %>% transmute(period=as.integer(period),inicio=as.integer(frame_start),
                                      fin=as.integer(frame_end),posesion=as.integer(team_in_possession_id),
                                      tipo=as.character(team_in_possession_phase_type),fase=row_number()) %>%
    filter(is.finite(inicio),is.finite(fin),fin>inicio)
  ef <- eq %>% select(period,frame,contexto) %>% inner_join(f,
                                                            by=join_by(period,frame>=inicio,frame<fin),relationship='many-to-many') %>%
    group_by(period,frame) %>% filter(n()==1L) %>% ungroup() %>%
    filter(posesion==4177L,contexto=='Con posesion',!is.na(tipo)) %>%
    select(period,frame,fase,tipo,fin)
  # Superficie de TODOS los companeros = superficie colectiva menos la propia.
  # Asi incluye tambien a quienes no alcanzaron los 315 minutos.
  d <- a %>% filter(contexto=='Con posesion',player_id %in% objetivos_ge$player_id) %>%
    select(period,frame,player_id,nombre,area_clasico,area_apolonio) %>%
    inner_join(eq %>% transmute(period,frame,eq_c=pct_clasico*m$L*m$W/100,
                                eq_a=pct_apolonio*m$L*m$W/100),by=c('period','frame')) %>%
    inner_join(ef,by=c('period','frame')) %>% inner_join(xy,by=c('period','frame','player_id')) %>%
    inner_join(ball,by=c('period','frame')) %>%
    filter(if_all(c(x,y,bx,by,area_clasico,area_apolonio,eq_c,eq_a),is.finite)) %>%
    arrange(period,player_id,frame) %>% group_by(period,player_id) %>%
    mutate(comp_c=eq_c-area_clasico,comp_a=eq_a-area_apolonio,
           paso_dist=sqrt((lead(x)-x)^2+(lead(y)-y)^2),
           recorrido=paso_dist+lead(paso_dist)+lead(paso_dist,2),
           ventana_ok=lead(frame)==frame+10L & lead(frame,2)==frame+20L &
             lead(frame,3)==frame+30L & lead(fase)==fase & lead(fase,2)==fase & lead(fase,3)==fase & frame+30L<fin,
           G_c=lead(comp_c,3)-comp_c,G_a=lead(comp_a,3)-comp_a,
           propio_c=lead(area_clasico,3)-area_clasico,propio_a=lead(area_apolonio,3)-area_apolonio,
           equipo_c=lead(eq_c,3)-eq_c,equipo_a=lead(eq_a,3)-eq_a) %>%
    ungroup() %>% filter(ventana_ok,is.finite(recorrido))
  stopifnot(all(abs(d$G_c+d$propio_c-d$equipo_c)<1e-6),all(abs(d$G_a+d$propio_a-d$equipo_a)<1e-6))
  d <- d %>% group_by(period) %>% group_modify(~mutate(.x,plantilla=plantilla_ge(frame,m$sec %>% filter(period==.y$period)))) %>%
    ungroup() %>% filter(!is.na(plantilla))
  ev <- p$dynamic_events %>% transmute(period=as.integer(period),player_id=as.integer(player_id),
                                       equipo=as.integer(team_id),tipo_evento=as.character(event_type),subtipo=as.character(event_subtype),
                                       a=as.integer(frame_start),b=as.integer(frame_end)) %>% filter(equipo==4177L,is.finite(a),is.finite(b),b>=a)
  # Ventanas de tratamiento: primer segundo entero desde el inicio de cada
  # carrera sin balon, con >=1,5 s de solapamiento. No se exige que dure 3 s.
  # Control: sin carrera anotada, sin posesion individual anotada, recorrido <=5 m a 1 Hz.
  d <- d %>% group_by(period,player_id) %>% group_modify(function(z,key) {
    e <- ev %>% filter(period==key$period,player_id==key$player_id)
    r <- e %>% filter(tipo_evento=='off_ball_run')
    b <- e %>% filter(tipo_evento=='player_possession')
    z$con_balon <- solapa_ge(z$frame,b$a,b$b,TRUE)
    z$hay_carrera <- solapa_ge(z$frame,r$a,r$b)
    z$carrera <- FALSE; z$subtipo <- NA_character_
    for(k in seq_len(nrow(r))) {
      t <- ceiling(r$a[k]/10)*10
      if(min(t+30,r$b[k])-max(t,r$a[k])<solape_ge) next
      j <- which(z$frame==t)
      if(length(j)) { z$carrera[j] <- TRUE; z$subtipo[j] <- r$subtipo[k] }
    }
    z
  }) %>% ungroup() %>% filter(!con_balon)
  # Emparejar dentro del mismo partido, periodo, jugador, tipo de fase y
  # misma alineacion. Cercania inicial de jugador, balon y superficies.
  # Sin reemplazo ni ventanas superpuestas dentro de cada jugador/periodo.
  candidatos <- d %>% filter(carrera) %>% arrange(period,player_id,frame)
  controles <- d %>% filter(!hay_carrera,!carrera,recorrido<=quieto_ge)
  pares <- list(); usados <- tibble(period=integer(),player_id=integer(),frame=integer())
  ult <- tibble(period=integer(),player_id=integer(),frame=integer())
  for(k in seq_len(nrow(candidatos))) {
    z <- candidatos[k,]
    if(any(ult$period==z$period & ult$player_id==z$player_id & abs(ult$frame-z$frame)<30)) next
    ult <- bind_rows(ult,z %>% select(period,player_id,frame))
    c <- controles %>% filter(period==z$period,player_id==z$player_id,tipo==z$tipo,plantilla==z$plantilla,
                              abs(frame-z$frame)<=ventana_control_ge,
                              abs(area_clasico-z$area_clasico)<=area_c_ge,abs(area_apolonio-z$area_apolonio)<=area_a_ge,
                              abs(eq_c-z$eq_c)<=area_equipo_ge,abs(eq_a-z$eq_a)<=area_equipo_ge) %>%
      mutate(dist_j=sqrt((x-z$x)^2+(y-z$y)^2),dist_b=sqrt((bx-z$bx)^2+(by-z$by)^2)) %>%
      filter(dist_j<=radio_ge,dist_b<=radio_ge)
    u <- usados %>% filter(period==z$period,player_id==z$player_id)
    if(nrow(u) && nrow(c)) c <- c[!vapply(c$frame,function(t) any(abs(t-u$frame)<30),logical(1)),]
    if(!nrow(c)) next
    c <- c %>% mutate(score=(dist_j/radio_ge)^2+(dist_b/radio_ge)^2+
                        ((area_clasico-z$area_clasico)/area_c_ge)^2+((area_apolonio-z$area_apolonio)/area_a_ge)^2+
                        ((eq_c-z$eq_c)/area_equipo_ge)^2+((eq_a-z$eq_a)/area_equipo_ge)^2) %>%
      arrange(score,abs(frame-z$frame),frame) %>% slice(1)
    usados <- bind_rows(usados,c %>% select(period,player_id,frame))
    pares[[length(pares)+1L]] <- tibble(match_id=id,period=z$period,player_id=z$player_id,nombre=z$nombre,
                                        tipo=z$tipo,subtipo=z$subtipo,t_carrera=z$frame,t_control=c$frame,
                                        recorrido_carrera=z$recorrido,recorrido_control=c$recorrido,dist_j=c$dist_j,dist_b=c$dist_b,score=c$score,
                                        G_c_carrera=z$G_c,G_a_carrera=z$G_a,G_c_control=c$G_c,G_a_control=c$G_a,
                                        propio_c_carrera=z$propio_c,propio_a_carrera=z$propio_a,propio_c_control=c$propio_c,propio_a_control=c$propio_a,
                                        equipo_c_carrera=z$equipo_c,equipo_a_carrera=z$equipo_a,equipo_c_control=c$equipo_c,equipo_a_control=c$equipo_a)
  }
  pares <- bind_rows(pares)
  conteo <- objetivos_ge %>% select(player_id,nombre) %>%
    left_join(candidatos %>% count(player_id,name='candidatos'),by='player_id') %>%
    left_join(ult %>% count(player_id,name='carreras_no_solapadas'),by='player_id') %>%
    mutate(match_id=id,across(c(candidatos,carreras_no_solapadas),~coalesce(.x,0L)))
  if(!nrow(pares)) return(list(pares=pares,conteo=mutate(conteo,emparejados=0L),benef= tibble()))
  conteo <- conteo %>% left_join(pares %>% count(player_id,name='emparejados'),by='player_id') %>% mutate(emparejados=coalesce(emparejados,0L))
  # Beneficiarios individuales: solo seleccionados (el G colectivo incluye a todos).
  # Comparar mismo companero presente en ambos escenarios y extremos.
  benef <- map_dfr(seq_len(nrow(pares)),function(k) {
    z <- pares[k,]
    s <- a %>% filter(period==z$period,player_id!=z$player_id,
                      frame %in% c(z$t_carrera,z$t_carrera+30,z$t_control,z$t_control+30))
    get_delta <- function(t) {
      ini <- s %>% filter(frame==t) %>% select(player_id,nombre,area_clasico,area_apolonio)
      fin <- s %>% filter(frame==t+30) %>% select(player_id,area_clasico,area_apolonio)
      inner_join(ini,fin,by='player_id',suffix=c('_0','_1')) %>%
        transmute(benef_id=player_id,beneficiario=nombre,dc=area_clasico_1-area_clasico_0,da=area_apolonio_1-area_apolonio_0)
    }
    inner_join(get_delta(z$t_carrera),get_delta(z$t_control),by=c('benef_id','beneficiario'),suffix=c('_run','_ctrl')) %>%
      mutate(match_id=id,period=z$period,t_carrera=z$t_carrera,player_id=z$player_id,nombre=z$nombre,
             contraste_clasico=dc_run-dc_ctrl,contraste_apolonio=da_run-da_ctrl)
  })
  list(pares=pares,conteo=conteo,benef=benef)
}
res_ge <- map(ids_ge,procesar_ge)
pares_ge <- map_dfr(res_ge,'pares'); conteo_ge <- map_dfr(res_ge,'conteo'); benef_ge <- map_dfr(res_ge,'benef')
save_ge(conteo_ge,'01_cobertura_emparejamiento.csv')
if(!nrow(pares_ge)) stop('No se encontraron pares. Revisar cobertura y umbrales; no interpretar como efecto cero.')
save_ge(pares_ge,'02_pares_ventanas.csv'); save_ge(benef_ge,'03_beneficiarios_pares.csv')
long_ge <- bind_rows(pares_ge %>% transmute(match_id,player_id,nombre,modelo='clasico',G_carrera=G_c_carrera,G_control=G_c_control,propio=propio_c_carrera-propio_c_control,equipo=equipo_c_carrera-equipo_c_control),
                     pares_ge %>% transmute(match_id,player_id,nombre,modelo='apolonio',G_carrera=G_a_carrera,G_control=G_a_control,propio=propio_a_carrera-propio_a_control,equipo=equipo_a_carrera-equipo_a_control)) %>%
  mutate(contraste=G_carrera-G_control)
resumen_ge <- long_ge %>% group_by(player_id,nombre,modelo) %>% summarise(n_pares=n(),n_partidos=n_distinct(match_id),
                                                                          G_medio_carrera=mean(G_carrera),G_medio_control=mean(G_control),contraste_medio=mean(contraste),
                                                                          contraste_mediano=median(contraste),pct_positivo=100*mean(contraste>0),
                                                                          contraste_propio=mean(propio),contraste_equipo=mean(equipo),.groups='drop') %>%
  left_join(conteo_ge %>% group_by(player_id) %>% summarise(n_candidatos=sum(carreras_no_solapadas),.groups='drop'),by='player_id') %>%
  mutate(pct_emparejado=100*n_pares/n_candidatos)
save_ge(resumen_ge,'04_resumen_generacion_espacios.csv')
save_ge(long_ge %>% group_by(match_id,player_id,nombre,modelo) %>% summarise(n_pares=n(),contraste_medio=mean(contraste),.groups='drop'),'05_resumen_por_partido.csv')
g <- ggplot(resumen_ge,aes(contraste_medio,reorder(nombre,contraste_medio),fill=modelo)) + geom_col(position='dodge') + geom_vline(xintercept=0) +
  labs(title='Cambio de espacio de los companeros: desmarque menos control',subtitle='Ventanas de 3 s, Auckland con posesion; comparacion descriptiva emparejada',x='Contraste medio (m²)',y=NULL,fill='Modelo')+theme_minimal()
plot_ge(g,'06_generacion_espacios.png')
g <- resumen_ge %>% select(nombre,modelo,G_medio_carrera,G_medio_control) %>% pivot_longer(starts_with('G_'),names_to='situacion',values_to='G') %>%
  ggplot(aes(G,nombre,fill=situacion))+geom_col(position='dodge')+facet_wrap(~modelo)+geom_vline(xintercept=0)+labs(title='Variacion del espacio de los companeros',x='Cambio medio en 3 s (m²)',y=NULL,fill='Situacion')+theme_minimal()
plot_ge(g,'07_carreras_vs_controles.png')
if (nrow(benef_ge) > 0) {
  
  rb <- benef_ge %>%
    group_by(player_id, nombre, benef_id, beneficiario) %>%
    summarise(
      n_pares = n(),
      clasico = mean(contraste_clasico, na.rm = TRUE),
      apolonio = mean(contraste_apolonio, na.rm = TRUE),
      .groups = "drop"
    )
  
  save_ge(rb, "08_resumen_beneficiarios.csv")
  
  # Seleccionar combinaciones con al menos 10 observaciones
  
  rb_grafico <- rb %>%
    filter(n_pares >= 10)
  
  if (nrow(rb_grafico) > 0) {
    
    g <- rb_grafico %>%
      pivot_longer(
        c(clasico, apolonio),
        names_to = "modelo",
        values_to = "delta"
      ) %>%
      ggplot(aes(beneficiario, nombre, fill = delta)) +
      geom_tile() +
      facet_wrap(~ modelo) +
      scale_fill_gradient2(
        low = "#C65D38",
        mid = "white",
        high = "#168575",
        midpoint = 0
      ) +
      labs(
        title = "Beneficiarios individuales de los desmarques",
        subtitle = "Solo combinaciones con al menos 10 pares",
        x = "Companero beneficiado",
        y = "Jugador que realiza el desmarque",
        fill = "Diferencia (m²)"
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    
    plot_ge(g, "09_mapa_beneficiarios.png")
    
  } else {
    
    message("No hay combinaciones con al menos 10 pares.")
    
  }
}

print(resumen_ge, n = Inf)
message("Resultados en ", salida_ge)





save_ge(tibble(modo=modo_ge, fps=fps_nominal, ventana_seg=3, solape_seg=solape_ge/fps_nominal, recorrido_control_m=quieto_ge, distancia_posicion_m=radio_ge, area_propia_clasico_m2=area_c_ge, area_propia_apolonio_m2=area_a_ge, area_equipo_m2=area_equipo_ge, control_max_distancia_min=ventana_control_ge/fps_nominal/60, revision=sha_datos),"00_parametros_emparejamiento.csv")
registrar_sesion(paste0("04_",modo_ge))

writeLines(sha_datos,file.path(salida_ge,"00_ge_completado.txt"))
