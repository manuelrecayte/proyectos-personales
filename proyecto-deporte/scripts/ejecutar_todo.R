# Desde la subcarpeta proyecto-deporte (raiz del proyecto de R): source("scripts/ejecutar_todo.R").
if (nzchar(Sys.getenv("AUCKLAND_ORIGEN_DATOS",unset=""))) stop("Quitar AUCKLAND_ORIGEN_DATOS antes de ejecutar el analisis")
for (script in c("01_verificar_datos.R","02_eda.R","03_voronoi.R","04_generacion_espacios.R","05_comprobar_resultados.R")) {
  message("\n>>>> ",script)
  source(file.path("scripts",script),local=new.env(parent=globalenv()),encoding="UTF-8",keep.source=TRUE)
  gc()
}
