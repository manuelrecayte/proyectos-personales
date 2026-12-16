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
source("scripts/ejecutar_todo.R", encoding = "UTF-8")
```

El análisis utiliza la metodología original del informe: la separación máxima entre el inicio del desmarque y el inicio de su control es de 180000 frames (300 minutos a 10 Hz). En esta muestra, ello equivale a permitir controles de cualquier instante del mismo período, sujetos a los restantes criterios de emparejamiento. No se aplica una restricción temporal adicional de ±15 minutos.

Para repetir únicamente la generación de espacios, una vez completado el cálculo de Voronoi y conservadas sus salidas:

```r
source("scripts/04_generacion_espacios.R", encoding = "UTF-8")
```

Los scripts conservan las comprobaciones de integridad de los datos y de finalización de etapas. La correspondencia con las cifras del informe puede comprobarse consultando las tablas y figuras generadas.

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
| ejecutar_todo.R | Ejecuta 01–04 en orden. |

## Salidas

- `resultados/EDA_Auckland_7_partidos/`: tablas y figuras del EDA.
- `resultados/voronoi/`: dominancia y salidas intermedias.
- `resultados/voronoi/generacion_espacios_historico/`: contrastes y mapa de beneficiarios.
- `reproducibilidad/`: versiones de R y paquetes (`sessionInfo`).

Estas carpetas son regenerables y no se versionan por defecto. No se requiere un `.RData` previo.
