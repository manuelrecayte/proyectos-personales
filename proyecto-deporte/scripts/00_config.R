# Ejecutar desde la raíz de este proyecto. No depende del Global Environment previo.
if (getRversion() < "4.1.0") stop("Se requiere R >= 4.1.0")
paquetes <- c("readr", "jsonlite", "dplyr", "tidyr", "purrr", "ggplot2", "scales")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly=TRUE)]
if (length(faltan)) stop("Instalar paquetes: ", paste(faltan, collapse=", "), ". Ejecutar scripts/00_instalar_paquetes.R")
if (packageVersion("dplyr") < "1.1.0") stop("Actualizar dplyr a >= 1.1.0")
for (pkg in paquetes) suppressPackageStartupMessages(library(pkg, character.only=TRUE))
options(timeout=1800)
raiz <- normalizePath(".", mustWork=TRUE)
if (!file.exists(file.path(raiz,"scripts","00_config.R"))) stop("Abrir proyecto-deporte.Rproj y ejecutar desde la raiz")
carpeta_destino <- file.path(raiz,"datos")
carpeta_resultados <- file.path(raiz,"resultados")
dir.create(carpeta_resultados, recursive=TRUE, showWarnings=FALSE)
ids_interes <- c("2017461", "2015213", "2007721", "1996436", "1986691", "1899585", "1886347")
id_auckland <- 4177L
id_auc_v <- id_auckland
fps_nominal <- 10L
modo_ge <- Sys.getenv("AUCKLAND_MODO_GE", unset="corregido")
if (!modo_ge %in% c("corregido", "historico")) stop("AUCKLAND_MODO_GE debe ser corregido o historico")
archivo_manifest <- file.path(carpeta_destino,"manifest.csv")
sufijos_datos <- c("_match.json", "_dynamic_events.csv", "_phases_of_play.csv", "_tracking_extrapolated.jsonl.gz")
archivos_esperados <- c("matches.json", unlist(lapply(ids_interes, function(id) paste(id,paste0(id,sufijos_datos),sep="/"))))
verificar_datos <- function() {
  if (!file.exists(archivo_manifest)) stop("Falta datos/manifest.csv. Descargar el repositorio completo o preparar los datos originales según README.")
  m <- read_csv(archivo_manifest, col_types=cols(.default=col_character()), show_col_types=FALSE)
  if (!all(c("archivo","bytes","md5") %in% names(m)) || !setequal(m$archivo,archivos_esperados) || anyDuplicated(m$archivo) || anyNA(m$md5)) stop("Manifest incompleto o inconsistente")
  rutas <- file.path(carpeta_destino,m$archivo)
  if (!all(file.exists(rutas))) stop("Faltan datos: ",paste(m$archivo[!file.exists(rutas)],collapse=", "))
  if (anyNA(suppressWarnings(as.numeric(m$bytes))) || any(file.size(rutas)!=as.numeric(m$bytes))) stop("Tamanos de datos distintos al manifest")
  hashes <- unname(tools::md5sum(rutas))
  if (anyNA(hashes) || !identical(hashes,m$md5)) stop("Datos modificados o corruptos; descargar la version publicada sin modificaciones")
  # Identificador del conjunto local, no un commit atribuido a SkillCorner.
  invisible(unname(tools::md5sum(archivo_manifest)))
}
registrar_sesion <- function(etapa) {
  dir <- file.path(raiz,"reproducibilidad"); dir.create(dir,showWarnings=FALSE)
  writeLines(capture.output(sessionInfo()),file.path(dir,paste0(etapa,"_sessionInfo.txt")))
}
