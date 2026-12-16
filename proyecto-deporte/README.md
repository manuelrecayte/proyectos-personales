# Dominancia espacial y movimientos sin balón en Auckland FC

Proyecto final de Estadística en el Deporte. Análisis exploratorio de tracking y eventos, Voronoi clásico, Voronoi de Apolonio y variación del espacio asignado a compañeros durante movimientos sin balón. Muestra: siete partidos de la A-League 2024/2025.

Autor: Manuel Recayte. [Carpeta del proyecto en GitHub](https://github.com/manuelrecayte/proyectos-personales/tree/main/proyecto-deporte).

## Datos y procedencia

Datos de [SkillCorner Open Data](https://github.com/SkillCorner/opendata), distribuidos bajo su licencia MIT, incluida en [`datos/LICENSE_SkillCorner.txt`](datos/LICENSE_SkillCorner.txt). Se utilizan copias de los archivos descargados por el autor; el commit de origen exacto de aquellas descargas no está documentado. Los siete IDs son `2017461`, `2015213`, `2007721`, `1996436`, `1986691`, `1899585`, `1886347`. Cada carpeta contiene metadatos JSON, eventos CSV, fases CSV y tracking JSONL comprimido con gzip sin pérdida de información. `matches.json` es el catálogo original (20 partidos; solo se analizan los siete indicados). `manifest.csv` contiene las huellas MD5 y tamaños de los 29 archivos de entrada, incluidas las huellas de sus originales. No es una certificación de exactitud de las observaciones deportivas. No se descargan datos de SkillCorner durante la ejecución.

## Requisitos y descarga

- R >= 4.1.0 y dplyr >= 1.1.0; recomendable RStudio. Se recomienda memoria suficiente para procesar un partido de tracking por vez y espacio para los CSV de resultados.
- Descargar el repositorio [proyectos-personales](https://github.com/manuelrecayte/proyectos-personales) (Code > Download ZIP y descomprimir), o clonar `https://github.com/manuelrecayte/proyectos-personales.git` mediante Git o GitHub Desktop. No descargar los scripts por separado.
- Entrar en la subcarpeta `proyecto-deporte/` y abrir `proyecto-deporte.Rproj`. Todas las rutas del código son relativas a esta subcarpeta (raíz del proyecto de R, no raíz del repositorio Git). En terminal, situarse en `proyecto-deporte/`.
- Si existe `renv.lock` en la versión descargada, ejecutar `renv::restore()` (instalar `renv` si todavía no está disponible). Si no existe, usar `source("scripts/00_instalar_paquetes.R")`; en este caso no quedan fijadas las versiones exactas de las dependencias. La instalación/restauración de paquetes requiere acceso a internet.

## Ejecución completa

```r
# Para reproducir las cifras del informe original.
# Cambiar a "corregido" si el PDF definitivo se actualiza con ese modo.
Sys.setenv(AUCKLAND_MODO_GE = "historico")
source("scripts/ejecutar_todo.R", encoding = "UTF-8")
```

El modo predeterminado `corregido` limita los controles a ±15 minutos. El modo `historico` reproduce el límite del script original (180000 frames; en la práctica todo el mismo período), no garantiza por sí solo que coincidan los números publicados. Para repetir solo la última etapa con el otro modo, una vez ejecutado Voronoi:

```r
Sys.setenv(AUCKLAND_MODO_GE = "corregido")
source("scripts/04_generacion_espacios.R", encoding = "UTF-8")
source("scripts/05_comprobar_resultados.R", encoding = "UTF-8")
```

Para reproducir el PDF original usar `historico`; si el informe definitivo usa resultados corregidos, utilizar `corregido`. La comprobación actual compara 14 indicadores del PDF original, no todas las tablas ni las figuras. Actualizar esas referencias de comprobación si cambian las cifras definitivas.

## Scripts

| Script | Función |
|---|---|
| 00_instalar_paquetes.R | Instala dependencias si no se restaura renv. |
| 00_config.R | Rutas relativas, parámetros y verificación de integridad. |
| funciones_comunes.R | Lectura de datos (incluido gzip) y funciones reutilizables. |
| 01_verificar_datos.R | Verifica los 29 archivos locales y permite al autor importar una sola vez. |
| 02_eda.R | Análisis exploratorio. |
| 03_voronoi.R | Superficies clásica y de Apolonio. |
| 04_generacion_espacios.R | Emparejamiento y beneficiarios. Requiere 03. |
| 05_comprobar_resultados.R | Compara indicadores con el PDF original. Requiere 02–04. |
| ejecutar_todo.R | Ejecuta 01–05 en orden. |

## Salidas

- `resultados/EDA_Auckland_7_partidos/`: tablas y figuras del EDA.
- `resultados/voronoi/`: dominancia y salidas intermedias.
- `resultados/voronoi/generacion_espacios_corregido/` o `generacion_espacios_historico/`: contrastes y mapa de beneficiarios.
- `reproducibilidad/`: comparación y versiones de R y paquetes (`sessionInfo`).

Estas carpetas son regenerables y no se versionan por defecto. No se requiere un `.RData` previo.

## Preparación inicial (solo el autor, antes de publicar)

Si se está preparando el repositorio por primera vez, importar los 29 insumos desde las copias originales mediante el siguiente procedimiento. Ejecutar una sola vez, desde la subcarpeta `proyecto-deporte/`. Si los datos y el manifest ya están presentes, omitir esta sección. Se esperan siete subcarpetas por ID con los cuatro archivos originales, y `matches.json` en la raíz de la carpeta de origen. También se aceptan archivos sueltos con los mismos nombres. No usar la propia carpeta `datos/` como origen.

```r
source("scripts/00_instalar_paquetes.R", encoding = "UTF-8")
Sys.setenv(AUCKLAND_ORIGEN_DATOS = "C:/ruta/a/datos_skillcorner")
tryCatch(source("scripts/01_verificar_datos.R", encoding = "UTF-8"),
         finally = Sys.unsetenv("AUCKLAND_ORIGEN_DATOS"))
```

La importación valida la existencia de todos los originales antes de copiar, conserva los archivos pequeños byte por byte, comprime y compara el tracking descomprimido byte por byte y crea el manifest. No sobrescribe un conjunto existente. Añadir el PDF definitivo en `informe/`, revisar que no incluya datos personales que no se quieran publicar y comprobar la licencia de los datos. La rama final del repositorio debe contener los siete partidos completos y el manifest.

### Fijar dependencias (autor)

Inicializar una sola vez desde `proyecto-deporte/` (no desde `proyectos-personales/`):

```r
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
renv::init(project = getwd(), bare = TRUE)
```

Tras reiniciar RStudio, instalar las dependencias mediante `source("scripts/00_instalar_paquetes.R", encoding = "UTF-8")`, preparar los datos y ejecutar el análisis dentro del entorno del proyecto. Después de comprobarlo, registrar las dependencias con `renv::snapshot(type = "all")`. Se usa `type = "all"` porque algunos paquetes se cargan dinámicamente desde un vector y la detección estática podría omitirlos. Versionar `renv.lock`, `.Rprofile` y los archivos de infraestructura de renv (por ejemplo `renv/activate.R`, `renv/settings.json` y `renv/.gitignore`), no la biblioteca local `renv/library/`. Registrar la versión de R utilizada. Ver [renv](https://rstudio.github.io/renv/).

Antes de la entrega, probar una descarga/clon limpio en otra computadora, comparar resultados con el PDF definitivo y crear una etiqueta o release para identificar la versión evaluada. Este proyecto base fue adaptado mediante revisión estática; no se ha validado todavía una ejecución integral con los siete partidos.
