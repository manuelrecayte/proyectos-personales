# Compara las cifras publicadas con salidas de la ejecución. No modifica resultados.
source("scripts/00_config.R", encoding="UTF-8", local=TRUE)
sha_datos <- verificar_datos()
eda <- file.path(carpeta_resultados, "EDA_Auckland_7_partidos")
vor <- file.path(carpeta_resultados, "voronoi")
ge <- file.path(vor,paste0("generacion_espacios_",modo_ge))
marcadores <- c(file.path(eda,"00_eda_completado.txt"),file.path(vor,"00_voronoi_completado.txt"),file.path(ge,"00_ge_completado.txt"))
if (!all(file.exists(marcadores)) || !all(vapply(marcadores, function(p) identical(readLines(p,warn=FALSE),sha_datos), logical(1)))) stop("Resultados ausentes o de otra version de datos: volver a ejecutar las etapas")
leer <- function(dir,n) read_csv(file.path(dir,n),show_col_types=FALSE)
q <- leer(eda,"00_resumen_calidad_7_partidos.csv")
h <- leer(eda,"00_resumen_huecos_0det_7_partidos.csv")
v <- leer(vor,"00_control_frames.csv")
c <- leer(ge,"01_cobertura_emparejamiento.csv")
r <- leer(vor,"00_seleccion_jugadores.csv")
stopifnot(setequal(as.character(q$match_id),ids_interes),setequal(as.character(h$match_id),ids_interes),setequal(as.character(v$match_id),ids_interes),setequal(as.character(c$match_id),ids_interes))
num_v <- sum(v$n_frames[v$estado=="Utilizado"])
den_v <- sum(v$n_frames[v$estado!="Fuera de fase"])
audit <- tibble(indicador=c("Anomalias jugadores","Anomalias balon","Huecos individuales","Anomalias jugadores DD","Anomalias jugadores EE","Anomalias balon DD","Huecos globales","Huecos con interrupcion proxima","Huecos sin fase","Jugadores seleccionados","Frames utilizados Voronoi","Cobertura Voronoi (%)","Candidatos no solapados","Emparejamientos"),
  PDF=c(176,14,34489,73,93,13,1208,996,653,12,19367,91.1,440,169),
  ejecucion=c(sum(q$n_vel_jugador_anom),sum(q$n_vel_balon_anom),sum(q$n_tracklets_rotos),sum(q$n_vel_jugador_DD_anom),sum(q$n_vel_jugador_EE_anom),sum(q$n_vel_balon_DD_anom),sum(h$n_intervalos_0det),sum(h$n_0det_con_interrupcion),sum(h$n_0det_sin_fase),sum(r$seleccionado),num_v,round(100*num_v/den_v,1),sum(c$carreras_no_solapadas),sum(c$emparejados))) %>%
  mutate(coincide=PDF==ejecucion,modo=modo_ge)
print(audit,n=Inf)
dir.create(file.path(raiz,"reproducibilidad"),showWarnings=FALSE)
write_csv(audit,file.path(raiz,"reproducibilidad",paste0("comparacion_PDF_",modo_ge,".csv")))
# Coincidencia parcial no garantiza reproducibilidad de todas las tablas.
if(any(!audit$coincide)) message("Hay diferencias respecto al PDF. En modo corregido, el numero de pares puede cambiar; revisar el resto.")
registrar_sesion(paste0("05_",modo_ge))
