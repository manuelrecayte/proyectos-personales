source("scripts/00_config.R", encoding = "UTF-8", local=TRUE)
source("scripts/funciones_comunes.R", encoding="UTF-8", local=TRUE)
sha_datos <- verificar_datos()
ids_v <- ids_interes
fps_v <- 10L
paso_v <- 10L                  # 1 Hz: un frame cada 10 frames originales
minutos_min_v <- 315
ventana_v <- 5L                # media de 5 velocidades consecutivas (0,5 s previos)
vel_min_v <- 1                 # m/s: piso de ponderacion, no velocidad observada
vel_max_v <- 12                # m/s: umbral EDA; no sustituir saltos por velocidades altas
nx_v <- 54L; ny_v <- 34L        # aprox. 2 x 2 m; para sensibilidad: 108 y 68
salida_v <- file.path(carpeta_resultados, "voronoi")
dir.create(salida_v, recursive = TRUE, showWarnings = FALSE)
# Si se desea probar un solo partido, cambiar SOLO ids_procesar_v (no ids_v).
# La seleccion de 315 minutos siempre se hace con los siete partidos.
ids_procesar_v <- ids_v
# Las pruebas no pisan las salidas definitivas.
if (!setequal(ids_procesar_v, ids_v)) {
  salida_v <- file.path(salida_v, paste0("prueba_", paste(ids_procesar_v, collapse="_")))
  dir.create(salida_v, recursive=TRUE, showWarnings=FALSE)
}
if (nx_v != 54L || ny_v != 34L) {
  salida_v <- file.path(salida_v, paste0("grilla_",nx_v,"x",ny_v))
  dir.create(salida_v, recursive=TRUE, showWarnings=FALSE)
}

unlink(file.path(salida_v,"00_voronoi_completado.txt"))
v_csv <- function(x, nombre, dir = salida_v) write_csv(x, file.path(dir, nombre), na = "")
v_png <- function(g, nombre, dir = salida_v, ancho = 11, alto = 7) {
  ggsave(file.path(dir, nombre), g, width = ancho, height = alto, dpi = 180, bg = "white")
}
# 6.1 Seleccion por minutos reales acumulados (incluye descuento).
meta_v <- setNames(map(ids_v, v_meta), ids_v)
minutos_v <- map_dfr(ids_v, function(id) {
  meta_v[[id]]$jug %>% filter(es_auc) %>% mutate(match_id = id)
})
seleccion_v <- minutos_v %>% group_by(player_id) %>%
  summarise(nombre = first(nombre), minutos_total = sum(minutos),
            partidos_jugados = sum(minutos > 0), .groups = "drop") %>%
  mutate(seleccionado = minutos_total >= minutos_min_v) %>% arrange(desc(minutos_total))
v_csv(minutos_v, "00_minutos_por_partido.csv")
v_csv(seleccion_v, "00_seleccion_jugadores.csv")
objetivos_v <- seleccion_v %>% filter(seleccionado)
if (!nrow(objetivos_v)) stop("Ningun jugador alcanza el minimo de minutos.")
print(objetivos_v, n = Inf)

# 6.2 Grilla comun en coordenadas relativas; area real segun cancha de cada partido.
# Ataque de Auckland hacia +x, ROTANDO a todos los jugadores juntos.
v_grilla <- function(L, W) {
  expand_grid(ix = seq_len(nx_v), iy = seq_len(ny_v)) %>%
    mutate(gx = (ix - .5)/nx_v - .5, gy = (iy - .5)/ny_v - .5,
           x = gx*L, y = gy*W, ofensiva = gx > 0)
}

# El minimo de d^2 equivale al minimo de d; el de d^2/w^2 al de d/w.
# Primero clasico; luego Apolonio. No es un power diagram (ponderacion aditiva).
v_asignar <- function(g, x, y, w) {
  d2 <- outer(g$x, x, "-")^2 + outer(g$y, y, "-")^2
  c <- max.col(-d2, ties.method = "first")
  a <- max.col(-sweep(d2, 2L, w^2, "/"), ties.method = "first")
  list(clasico = c, apolonio = a)
}
# Autocontrol matematico: pesos iguales -> misma asignacion; mayor peso amplía region.
local({
  g <- tibble(x = seq(-5, 15, by=.1), y=0)
  r <- v_asignar(g, c(0,10), c(0,0), c(1,1))
  stopifnot(identical(r$clasico, r$apolonio))
  r <- v_asignar(g, c(0,10), c(0,0), c(2,1))
  stopifnot(sum(r$apolonio == 1L) > sum(r$clasico == 1L))
})

# Dibujo de cancha independiente del EDA (evita cambiar la carpeta salida previa).
v_cancha <- function(L, W) {
  ang <- seq(0, 2*pi, length.out=180)
  list(annotate("rect", xmin=-L/2,xmax=L/2,ymin=-W/2,ymax=W/2,fill=NA,colour="grey25"),
       annotate("segment",x=0,xend=0,y=-W/2,yend=W/2,colour="grey25"),
       geom_path(data=tibble(x=9.15*cos(ang),y=9.15*sin(ang)),aes(x,y),inherit.aes=FALSE,colour="grey25"),
       annotate("rect",xmin=-L/2,xmax=-L/2+16.5,ymin=-20.16,ymax=20.16,fill=NA,colour="grey25"),
       annotate("rect",xmin=L/2-16.5,xmax=L/2,ymin=-20.16,ymax=20.16,fill=NA,colour="grey25"),
       coord_fixed(xlim=c(-L/2,L/2),ylim=c(-W/2,W/2),expand=FALSE))
}

# Fase y posesion, sin confundir minuto televisivo con frame.
# Intervalos [inicio, fin), igual que EDA. Si hay fases solapadas, se avisa
# y se excluyen frames con equipos de posesion incompatibles.
v_fases <- function(frames, fases, m) {
  f <- fases %>% transmute(period=as.integer(period), a=as.integer(frame_start),
                           b=as.integer(frame_end), posesion=as.integer(team_in_possession_id)) %>%
    filter(!is.na(period),is.finite(a),is.finite(b),b>a)
  frames$en_fase <- FALSE; frames$posesion <- NA_integer_; frames$fase_conflicto <- FALSE
  for (k in seq_len(nrow(f))) {
    ix <- which(frames$period == f$period[k] & frames$frame >= f$a[k] & frames$frame < f$b[k])
    if (!length(ix)) next
    p <- f$posesion[k]
    conflict <- !is.na(frames$posesion[ix]) & !is.na(p) & frames$posesion[ix] != p
    frames$fase_conflicto[ix] <- frames$fase_conflicto[ix] | conflict
    frames$en_fase[ix] <- TRUE
    if (!is.na(p)) frames$posesion[ix] <- p
  }
  frames %>% mutate(contexto = case_when(
    fase_conflicto ~ "Desconocida", posesion==id_auc_v ~ "Con posesion",
    posesion %in% c(m$home,m$away) ~ "Sin posesion", TRUE ~ "Desconocida"))
}

# 6.3 Procesar partido: ambos modelos sobre los MISMOS frames.
procesar_voronoi <- function(id) {
  message("\n===== VORONOI: ", id, " =====")
  m <- meta_v[[id]]; L <- m$L; W <- m$W
  dir <- file.path(salida_v, paste0("Analisis_",id)); dir.create(dir,showWarnings=FALSE,recursive=TRUE)
  p <- cargar_partido(id, ruta_base=carpeta_destino, incluir_tracking=TRUE)
  trk <- p$tracking
  frames <- trk %>% transmute(period=as.integer(period),frame=as.integer(frame)) %>%
    filter(!is.na(period), !is.na(frame))
  if (anyDuplicated(frames)) stop("Frames duplicados: ",id)
  frames <- frames %>% inner_join(m$per,by="period") %>% filter(frame>=inicio,frame<fin) %>%
    select(period,frame) %>% arrange(period,frame)
  candidatos <- frames %>% filter(frame %% paso_v == 0L) %>% v_fases(p$phases_of_play,m)
  raw <- v_tracking(trk)
  rm(trk); p$tracking <- NULL; gc(verbose=FALSE)
  if (anyDuplicated(raw[c("period","frame","player_id")])) stop("Registros de jugador duplicados: ",id)
  # Planilla esperada completa a 10 Hz, incluyendo suplentes activos y expulsiones.
  esperados <- m$sec %>% mutate(frame=map2(a,b,seq.int)) %>%
    select(period,player_id,frame) %>% unnest(frame) %>% distinct() %>%
    semi_join(frames,by=c("period","frame"))
  d <- esperados %>% left_join(raw,by=c("period","frame","player_id")) %>%
    left_join(m$jug %>% select(-minutos),by="player_id") %>%
    arrange(period,player_id,frame) %>% group_by(period,player_id) %>%
    mutate(coord_ok=is.finite(x)&is.finite(y)&abs(x)<=L/2&abs(y)<=W/2,
           v0=if_else(coalesce(frame-lag(frame)==1L & coord_ok & lag(coord_ok),FALSE),
                      fps_v*sqrt((x-lag(x))^2+(y-lag(y))^2),NA_real_),
           v0=if_else(is.finite(v0)&v0<=vel_max_v,v0,NA_real_),
           # Ventana retrospectiva: cinco intervalos sin huecos ni saltos anormales.
           v_suave= Reduce(`+`,lapply(0:(ventana_v-1L),function(k) dplyr::lag(v0,n=k)))/ventana_v,
           peso=pmax(vel_min_v,v_suave)) %>% ungroup() %>%
    inner_join(candidatos,by=c("period","frame"))
  rm(raw,esperados,p); gc(verbose=FALSE)
  # Misma muestra: completa, en fase, posesion no ambigua, pesos finitos.
  # No es necesario que sean exactamente 22 si hubo expulsion; se respeta planilla.
  control <- d %>% group_by(period,frame) %>% summarise(
    n_auc=sum(team_id==id_auc_v),n_rival=sum(team_id!=id_auc_v),
    n_coord=sum(coord_ok),n_jug=n(),
    coords_completas=all(coord_ok),pesos_completos=all(is.finite(peso)),
    sitios_distintos=!anyDuplicated(data.frame(x,y)),
    .groups="drop")
  control <- candidatos %>% left_join(control,by=c("period","frame")) %>%
    mutate(estado=case_when(!en_fase ~ "Fuera de fase",
                            contexto=="Desconocida" ~ "Posesion ambigua o desconocida",
                            is.na(n_jug) | n_auc<7 | n_rival<7 | n_auc>11 | n_rival>11 ~ "Planilla invalida",
                            !coords_completas ~ "Coordenadas incompletas o fuera de cancha",
                            !sitios_distintos ~ "Posiciones identicas",
                            !pesos_completos ~ "Velocidad no valida",
                            TRUE ~ "Utilizado"))
  v_csv(control,"01_control_frames.csv",dir)
  cobertura <- d %>% semi_join(control %>% filter(en_fase),by=c("period","frame")) %>%
    filter(player_id %in% objetivos_v$player_id) %>%
    left_join(control %>% select(period,frame,estado),by=c("period","frame")) %>%
    group_by(player_id) %>% summarise(n_en_fase=n(),n_utilizados=sum(estado=="Utilizado"),.groups="drop") %>%
    mutate(match_id=id)
  d <- d %>% semi_join(control %>% filter(estado=="Utilizado"),by=c("period","frame"))
  if (!nrow(d)) stop("Sin frames elegibles: ",id)
  # Verificacion del sentido de ataque. No normalizar por separado a cada equipo.
  s <- m$sentidos[d$period]
  if (anyNA(s) || any(!s %in% c("left_to_right","right_to_left"))) stop("Sentido desconocido: ",id)
  signo <- ifelse((s=="left_to_right")== (m$home==id_auc_v),1,-1)
  d$x <- d$x*signo; d$y <- d$y*signo
  d <- d %>% arrange(period,frame,player_id)
  g <- v_grilla(L,W); ng <- nrow(g); area_celda <- L*W/ng
  ids_obj <- objetivos_v$player_id; np <- length(ids_obj)
  # Acumulacion de mapas de frecuencia por jugador; denominador: frames usados
  # en los que ese jugador estaba en cancha, no todos los frames del partido.
  mc <- matrix(0L,ng,np); ma <- mc; denom <- integer(np)
  grupos <- split(seq_len(nrow(d)), interaction(d$period,d$frame,drop=TRUE,lex.order=TRUE))
  # Orden explicito de frames, no orden alfabetico de etiquetas de split.
  grupos <- grupos[order(vapply(grupos,function(ix) d$period[ix[1]],integer(1)),
                         vapply(grupos,function(ix) d$frame[ix[1]],integer(1)))]
  filas <- vector("list",length(grupos)); equipo_f <- filas
  ejemplo_i <- ceiling(length(grupos)/2); ejemplo <- NULL
  for (k in seq_along(grupos)) {
    ix <- grupos[[k]]; z <- d[ix,]; nj <- nrow(z)
    r <- v_asignar(g,z$x,z$y,z$peso)
    c <- r$clasico; a <- r$apolonio
    nc <- tabulate(c,nbins=nj); na <- tabulate(a,nbins=nj)
    oc <- tabulate(c[g$ofensiva],nbins=nj); oa <- tabulate(a[g$ofensiva],nbins=nj)
    stopifnot(sum(nc)==ng,sum(na)==ng)
    # Atribucion de diferencias ENTRE modelos en el mismo frame, no efecto causal.
    # De que equipo provienen / a que equipo pasan las celdas reasignadas.
    j <- which(z$player_id %in% ids_obj)
    col <- match(z$player_id[j],ids_obj)
    for (h in seq_along(j)) {
      mc[,col[h]] <- mc[,col[h]] + as.integer(c==j[h])
      ma[,col[h]] <- ma[,col[h]] + as.integer(a==j[h])
    }
    denom[col] <- denom[col]+1L
    gana_comp <- vapply(j,function(i) sum(a==i & c!=i & z$es_auc[c]),integer(1))
    gana_riv <- vapply(j,function(i) sum(a==i & !z$es_auc[c]),integer(1))
    pierde_comp <- vapply(j,function(i) sum(c==i & a!=i & z$es_auc[a]),integer(1))
    pierde_riv <- vapply(j,function(i) sum(c==i & !z$es_auc[a]),integer(1))
    if (length(j)) filas[[k]] <- tibble(match_id=id,period=z$period[1],frame=z$frame[1],
                                        contexto=z$contexto[1],player_id=z$player_id[j],nombre=z$nombre[j],rol=z$rol[j],
                                        v_suave=z$v_suave[j],peso=z$peso[j],
                                        area_clasico=nc[j]*area_celda,area_apolonio=na[j]*area_celda,
                                        pct_clasico=100*nc[j]/ng,pct_apolonio=100*na[j]/ng,
                                        ofensiva_clasico=oc[j]*area_celda,ofensiva_apolonio=oa[j]*area_celda,
                                        defensiva_clasico=(nc[j]-oc[j])*area_celda,defensiva_apolonio=(na[j]-oa[j])*area_celda,
                                        gana_comp=gana_comp*area_celda,gana_rival=gana_riv*area_celda,
                                        pierde_comp=pierde_comp*area_celda,pierde_rival=pierde_riv*area_celda)
    equipo_f[[k]] <- tibble(match_id=id,period=z$period[1],frame=z$frame[1],contexto=z$contexto[1],
                            pct_clasico=100*sum(z$es_auc[c])/ng,pct_apolonio=100*sum(z$es_auc[a])/ng)
    if (k==ejemplo_i) ejemplo <- list(z=z,c=c,a=a)
    if (k %% 1000L==0L) message("Frames calculados: ",k," / ",length(grupos))
  }
  areas <- bind_rows(filas) %>% mutate(delta_area=area_apolonio-area_clasico,
                                       delta_pct=pct_apolonio-pct_clasico)
  if (!nrow(areas)) stop("No hay jugadores seleccionados en los frames utilizados: ",id)
  stopifnot(max(abs(areas$delta_area-(areas$gana_comp+areas$gana_rival-areas$pierde_comp-areas$pierde_rival)))<1e-7)
  eq <- bind_rows(equipo_f)
  v_csv(areas,"02_areas_jugador_frame.csv",dir); v_csv(eq,"03_areas_equipo_frame.csv",dir)
  # Ejemplo comun, elegido mecanicamente (frame central de los elegibles).
  z <- ejemplo$z
  # Colores por jugador con distinta familia por equipo; fronteras de celdas visibles.
  pal <- setNames(character(nrow(z)),as.character(z$player_id))
  pal[z$es_auc] <- colorRampPalette(c("#173b80","#a5d5ff"))(sum(z$es_auc))
  pal[!z$es_auc] <- colorRampPalette(c("#9d3c10","#ffe0a3"))(sum(!z$es_auc))
  for (modelo in c("clasico","apolonio")) {
    dueno <- if (modelo=="clasico") ejemplo$c else ejemplo$a
    mapa <- g %>% mutate(jugador=as.character(z$player_id[dueno]))
    fig <- ggplot(mapa,aes(x,y,fill=jugador)) + geom_tile(width=L/nx_v,height=W/ny_v) +
      scale_fill_manual(values=pal,guide="none") +
      geom_point(data=z,aes(x,y),inherit.aes=FALSE,shape=21,fill="white",size=4) +
      geom_text(data=z,aes(x,y,label=numero),inherit.aes=FALSE,size=2.5) + v_cancha(L,W) +
      labs(title=paste("Voronoi",modelo,"- Auckland vs",m$rival),
           subtitle=paste("Periodo",z$period[1],"| frame",z$frame[1],"| Auckland azul, rival naranja"),
           x="Ataque Auckland hacia la derecha (m)",y="Anchura (m)") + theme_minimal()
    v_png(fig,paste0("04_ejemplo_",modelo,".png"),dir)
  }
  v_csv(z %>% select(player_id,nombre,team_id,numero,x,y,v_suave,peso),"04_ejemplo_jugadores.csv",dir)
  list(areas=areas,equipo=eq,control=control %>% count(estado,name="n_frames") %>% mutate(match_id=id),
       cobertura=cobertura,mc=mc,ma=ma,denom=denom)
}

# 6.4 Ejecucion: no oculta errores ni produce un agregado de siete incompleto.
# Cada partido deja sus archivos guardados antes de pasar al siguiente.
res_v <- list()
for (id in ids_procesar_v) {
  res_v[[id]] <- procesar_voronoi(id)
  gc(verbose=FALSE)
}
areas_v <- map_dfr(res_v,"areas")
equipo_v <- map_dfr(res_v,"equipo")
control_v <- map_dfr(res_v,"control")
cobertura_v <- map_dfr(res_v,"cobertura") %>% group_by(player_id) %>%
  summarise(n_en_fase=sum(n_en_fase),n_utilizados=sum(n_utilizados),.groups="drop") %>%
  left_join(objetivos_v,by="player_id") %>% mutate(pct_utilizados=100*n_utilizados/n_en_fase)
v_csv(control_v,"00_control_frames.csv"); v_csv(cobertura_v,"00_cobertura_jugadores.csv")
v_csv(tibble(fps=fps_v,paso=paso_v,ventana=ventana_v,vel_min=vel_min_v,vel_max=vel_max_v,
             nx=nx_v,ny=ny_v,revision=sha_datos,manifest_md5=unname(tools::md5sum(archivo_manifest)),partidos=paste(ids_procesar_v,collapse=",")),"00_parametros.csv")

# 6.5 Resumen individual: cada frame usado pesa lo mismo (no media de medias).
# General y por posesion, por partido y total.
long_v <- bind_rows(areas_v, mutate(areas_v,contexto="General")) %>%
  pivot_longer(cols=c(area_clasico,area_apolonio),names_to="modelo",values_to="area") %>%
  mutate(modelo=sub("area_","",modelo),
         pct=if_else(modelo=="clasico",pct_clasico,pct_apolonio),
         ofensiva=if_else(modelo=="clasico",ofensiva_clasico,ofensiva_apolonio),
         defensiva=if_else(modelo=="clasico",defensiva_clasico,defensiva_apolonio))
v_resumen <- function(d, por_partido=FALSE) {
  cols <- c(if(por_partido) "match_id", "player_id","contexto","modelo")
  d %>% group_by(across(all_of(cols))) %>% summarise(
    n_frames=n(),area_media=mean(area),area_mediana=median(area),area_sd=sd(area),
    area_p10=quantile(area,.1),area_p90=quantile(area,.9),pct_medio=mean(pct),
    area_ofensiva_media=mean(ofensiva),area_defensiva_media=mean(defensiva),.groups="drop") %>%
    left_join(objetivos_v,by="player_id")
}
resumen_v <- v_resumen(long_v)
resumen_partido_v <- v_resumen(long_v,TRUE)
v_csv(resumen_v,"00_resumen_jugadores_modelos.csv")
v_csv(resumen_partido_v,"00_resumen_jugadores_por_partido.csv")
comparacion_v <- bind_rows(areas_v,mutate(areas_v,contexto="General")) %>%
  group_by(player_id,contexto) %>% summarise(n_frames=n(),delta_medio_m2=mean(delta_area),
                                             delta_mediano_m2=median(delta_area),delta_pct_medio=mean(delta_pct),
                                             pct_frames_gana=100*mean(delta_area>0),vel_media_ms=mean(v_suave),
                                             gana_de_companeros_m2=mean(gana_comp),gana_de_rivales_m2=mean(gana_rival),
                                             pierde_a_companeros_m2=mean(pierde_comp),pierde_a_rivales_m2=mean(pierde_rival),.groups="drop") %>%
  left_join(objetivos_v,by="player_id")
v_csv(comparacion_v,"00_comparacion_apolonio_clasico.csv")
res_eq <- bind_rows(equipo_v,mutate(equipo_v,contexto="General")) %>%
  group_by(contexto) %>% summarise(n_frames=n(),pct_clasico=mean(pct_clasico),pct_apolonio=mean(pct_apolonio),.groups="drop")
v_csv(res_eq,"00_dominancia_equipo.csv")

# 6.6 Graficos generales: ranking, dispersion y contexto, y diferencia pareada.
for (mod in c("clasico","apolonio")) {
  tab <- resumen_v %>% filter(contexto=="General",modelo==mod)
  fig <- ggplot(tab,aes(area_media,reorder(nombre,area_media))) +
    geom_col(fill=if(mod=="clasico") "#2554A4" else "#178878") +
    labs(title=paste("Dominancia individual -",mod),subtitle="Media de frames elegibles a 1 Hz",x="Superficie media (m²)",y=NULL) + theme_minimal()
  v_png(fig,paste0("00_ranking_",mod,".png"))
  fig <- long_v %>% filter(contexto=="General",modelo==mod) %>%
    ggplot(aes(reorder(nombre,area,median),area)) + geom_boxplot(outlier.shape=NA,fill="#dbe7f1") + coord_flip() +
    labs(title=paste("Distribucion de superficies -",mod),x=NULL,y="Superficie (m²)",subtitle="Valores extremos omitidos solo del dibujo de puntos") + theme_minimal()
  v_png(fig,paste0("00_distribucion_",mod,".png"))
}
fig <- resumen_v %>% filter(contexto!="General") %>%
  ggplot(aes(area_media,reorder(nombre,area_media),fill=modelo)) + geom_col(position="dodge") +
  facet_wrap(~contexto) + labs(title="Dominancia segun posesion",x="Superficie media (m²)",y=NULL,fill="Modelo") + theme_minimal()
v_png(fig,"00_comparacion_posesion.png",ancho=13)
fig <- comparacion_v %>% filter(contexto=="General") %>%
  ggplot(aes(delta_medio_m2,reorder(nombre,delta_medio_m2),fill=delta_medio_m2>=0)) +
  geom_col(show.legend=FALSE) + geom_vline(xintercept=0) +
  scale_fill_manual(values=c("TRUE"="#178878","FALSE"="#cb7148")) +
  labs(title="Cambio de dominancia: Apolonio menos clasico",x="Diferencia media pareada (m²)",y=NULL) + theme_minimal()
v_png(fig,"00_diferencia_modelos.png")
fig <- resumen_v %>% filter(contexto=="General") %>%
  select(nombre,modelo,area_ofensiva_media,area_defensiva_media) %>%
  pivot_longer(starts_with("area_"),names_to="mitad",values_to="area") %>%
  mutate(mitad=if_else(mitad=="area_ofensiva_media","Ofensiva","Defensiva")) %>%
  ggplot(aes(area,nombre,fill=mitad)) + geom_col() + facet_wrap(~modelo) +
  labs(title="Dominancia por mitad del campo",x="Superficie media (m²)",y=NULL,fill="Mitad") + theme_minimal()
v_png(fig,"00_dominancia_mitades.png",ancho=13)

# Evolucion: medias por minuto y periodo, solo frames elegibles, sin unir huecos.
serie_v <- long_v %>% filter(contexto=="General") %>%
  group_by(match_id,period,player_id,nombre,modelo) %>%
  mutate(minuto_tracking=floor(frame/(fps_v*60))) %>%
  group_by(match_id,period,player_id,nombre,modelo,minuto_tracking) %>%
  summarise(area_media=mean(area),n_frames=n(),.groups="drop")
v_csv(serie_v,"00_evolucion_por_minuto.csv")
for (id in ids_procesar_v) {
  fig <- serie_v %>% filter(match_id==id) %>%
    ggplot(aes(minuto_tracking,area_media,colour=modelo,group=interaction(modelo,period))) +
    geom_point(size=.9,alpha=.8) + facet_wrap(~nombre,scales="free_y") +
    labs(title=paste("Dominancia por minuto de tracking -",id),x="Minuto acumulado de tracking",y="Area media (m²)",colour="Modelo") + theme_minimal()
  v_png(fig,"05_evolucion_jugadores.png",file.path(salida_v,paste0("Analisis_",id)),ancho=14,alto=10)
}

# 6.7 Mapas de frecuencia de dominancia (NO son mapas de posicion del jugador).
# Agregacion en cancha relativa comun, representada en 105 x 68 m.
# Denominador por jugador: solo frames en los que estaba presente y fueron usados.
mc_v <- Reduce(`+`,map(res_v,"mc")); ma_v <- Reduce(`+`,map(res_v,"ma")); den_v <- Reduce(`+`,map(res_v,"denom"))
g_ref <- v_grilla(105,68)
mapas_v <- map_dfr(which(den_v>0),function(j) bind_rows(
  g_ref %>% mutate(modelo="clasico",frecuencia=mc_v[,j]/den_v[j]),
  g_ref %>% mutate(modelo="apolonio",frecuencia=ma_v[,j]/den_v[j])) %>%
    mutate(player_id=objetivos_v$player_id[j],nombre=objetivos_v$nombre[j],n_frames=den_v[j]))
v_csv(mapas_v,"00_mapas_frecuencia_dominancia.csv")
for (j in unique(mapas_v$player_id)) {
  z <- mapas_v %>% filter(player_id==j)
  fig <- ggplot(z,aes(x,y,fill=frecuencia)) + geom_tile(width=105/nx_v,height=68/ny_v) +
    scale_fill_viridis_c(limits=c(0,1),labels=percent_format()) + v_cancha(105,68) +
    facet_wrap(~modelo) + labs(title=paste("Frecuencia de dominancia -",z$nombre[1]),
                               subtitle=paste("Frames utilizados con jugador presente:",z$n_frames[1]),
                               x="Ataque Auckland hacia la derecha",y="Anchura",fill="Frecuencia") + theme_minimal()
  v_png(fig,paste0("00_mapa_dominancia_",j,".png"),ancho=12,alto=5)
}
message("FIN. Resultados en: ",salida_v)
print(resumen_v %>% filter(contexto=="General"), width = Inf)

registrar_sesion("03_voronoi")
writeLines(sha_datos,file.path(salida_v,"00_voronoi_completado.txt"))
