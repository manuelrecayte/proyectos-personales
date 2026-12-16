# Desde la raiz. Los lectores solo verifican los datos ya incluidos en el repositorio.
# El autor puede importarlos UNA SOLA VEZ con AUCKLAND_ORIGEN_DATOS (ver README).
source("scripts/00_config.R", encoding="UTF-8", local=TRUE)

comprimir_tracking <- function(origen, destino) {
  entrada <- file(origen,"rb"); on.exit(close(entrada),add=TRUE)
  salida <- gzfile(destino,"wb",compression=6); on.exit(close(salida),add=TRUE)
  repeat {
    bloque <- readBin(entrada,"raw",n=1048576L)
    if (!length(bloque)) break
    writeBin(bloque,salida)
  }
  invisible(NULL)
}
comprobar_compresion <- function(origen,destino) {
  a <- file(origen,"rb"); on.exit(close(a),add=TRUE)
  b <- gzfile(destino,"rb"); on.exit(close(b),add=TRUE)
  repeat {
    x <- readBin(a,"raw",n=1048576L); y <- readBin(b,"raw",n=1048576L)
    if (!identical(x,y)) stop("La compresion no conserva los bytes: ",origen)
    if (!length(x)) break
  }
}
validar_estructura <- function(base) {
  catalogo <- jsonlite::fromJSON(file.path(base,"matches.json"))
  if (anyDuplicated(catalogo$id) || !all(ids_interes %in% as.character(catalogo$id))) stop("Catalogo incompatible")
  for (id in ids_interes) {
    pref <- file.path(base,id,id)
    m <- jsonlite::fromJSON(paste0(pref,"_match.json"),simplifyVector=FALSE)
    if (!identical(as.character(m$id),id) || !id_auckland %in% c(m$home_team$id,m$away_team$id)) stop("Metadatos incompatibles: ",id)
    for (suf in c("_dynamic_events.csv","_phases_of_play.csv")) {
      z <- read_csv(paste0(pref,suf),n_max=1,show_col_types=FALSE)
      if (!nrow(z) || !all(c("period","frame_start","frame_end") %in% names(z))) stop("CSV incompatible: ",pref,suf)
    }
    con <- gzfile(paste0(pref,"_tracking_extrapolated.jsonl.gz"),"rt")
    linea <- tryCatch(readLines(con,n=1,warn=FALSE),finally=close(con))
    if (length(linea)!=1L || grepl("git-lfs.github.com/spec",linea,fixed=TRUE)) stop("Tracking no valido: ",id)
    z <- jsonlite::fromJSON(linea,simplifyVector=FALSE)
    if (!all(c("frame","period","player_data","ball_data") %in% names(z))) stop("JSONL incompatible: ",id)
  }
  invisible(TRUE)
}
preparar_datos <- function(origen) {
  origen <- normalizePath(origen,mustWork=TRUE)
  if (file.exists(archivo_manifest) || any(file.exists(file.path(carpeta_destino,archivos_esperados)))) stop("Ya hay datos publicados en el destino; no se sobrescriben")
  rutas_originales <- sub("\\.gz$","",archivos_esperados)
  # Admite una carpeta con subcarpetas por ID o archivos sueltos en la raiz.
  originales <- file.path(origen,rutas_originales)
  faltan <- !file.exists(originales)
  originales[faltan] <- file.path(origen,basename(rutas_originales[faltan]))
  if (!all(file.exists(originales))) stop("Faltan insumos originales: ",paste(rutas_originales[!file.exists(originales)],collapse=", "))
  if (any(file.size(originales)<=0)) stop("Hay archivos originales vacios")
  staging <- tempfile("datos-preparacion-",tmpdir=raiz)
  dir.create(staging); on.exit(unlink(staging,recursive=TRUE),add=TRUE)
  for (i in seq_along(archivos_esperados)) {
    d <- file.path(staging,archivos_esperados[i]); dir.create(dirname(d),recursive=TRUE,showWarnings=FALSE)
    message("Preparando ",archivos_esperados[i])
    if (endsWith(d,".gz")) {
      comprimir_tracking(originales[i],d); comprobar_compresion(originales[i],d)
    } else if (!file.copy(originales[i],d) || !identical(unname(tools::md5sum(originales[i])),unname(tools::md5sum(d)))) stop("Fallo copiando: ",originales[i])
  }
  validar_estructura(staging)
  rutas <- file.path(staging,archivos_esperados)
  m <- tibble(archivo=archivos_esperados,bytes=as.character(file.size(rutas)),md5=unname(tools::md5sum(rutas)),md5_original=unname(tools::md5sum(originales)))
  write_csv(m,file.path(staging,"manifest.csv"))
  dir.create(carpeta_destino,showWarnings=FALSE,recursive=TRUE)
  for (rel in c(archivos_esperados,"manifest.csv")) {
    d <- file.path(carpeta_destino,rel); dir.create(dirname(d),recursive=TRUE,showWarnings=FALSE)
    if (!file.copy(file.path(staging,rel),d,overwrite=FALSE)) stop("No se pudo publicar ",rel,"; revisar copia parcial")
  }
  if (any(as.numeric(m$bytes)>25*1024^2)) message("Hay archivos de mas de 25 MiB; usar Git/GitHub Desktop, no navegador.")
  if (any(as.numeric(m$bytes)>100*1024^2)) warning("Hay archivos de mas de 100 MiB; no publicar con Git normal; evaluar Git LFS.")
  invisible(m)
}
origen <- Sys.getenv("AUCKLAND_ORIGEN_DATOS",unset="")
if (nzchar(origen)) preparar_datos(origen)
revision_local <- verificar_datos()
validar_estructura(carpeta_destino)
registrar_sesion("01_verificacion")
message("Datos verificados: ",length(archivos_esperados)," archivos. Identificador local: ",revision_local)
