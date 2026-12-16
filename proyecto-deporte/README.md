# Proyecto Final, Estadistica en el Deporte

Proyecto final de Estadística en el Deporte. Análisis exploratorio de tracking y eventos, Voronoi clásico, Voronoi de Apolonio y variación del espacio asignado a compañeros durante movimientos sin balón. Muestra: siete partidos de la A-League 2024/2025.

Autor: Manuel Recayte.

## Datos y procedencia

Datos de [SkillCorner Open Data](https://github.com/SkillCorner/opendata). Se utilizan copias de los archivos descargados. El commit de origen exacto de aquellas descargas no está documentado. Los siete IDs son `2017461`, `2015213`, `2007721`, `1996436`, `1986691`, `1899585`, `1886347`. Cada carpeta contiene metadatos JSON, eventos CSV, fases CSV y tracking JSONL comprimido con gzip. `matches.json` es el catálogo original (20 partidos).

## Requisitos y descarga

- R >= 4.1.0. Se recomienda memoria suficiente para procesar un partido de tracking por vez y espacio para los CSV de resultados.
- Descargar el repositorio [proyectos-personales](https://github.com/manuelrecayte/proyectos-personales) (Code > Download ZIP y descomprimir), o clonar `https://github.com/manuelrecayte/proyectos-personales.git` mediante Git o GitHub Desktop. No descargar los scripts por separado.
- Entrar en la subcarpeta `proyecto-deporte/` y abrir `proyecto-deporte.Rproj`. Todas las rutas del código son relativas a esta subcarpeta (raíz del proyecto de R, no raíz del repositorio Git). En terminal, situarse en `proyecto-deporte/`.
- El proyecto incluye el archivo `renv.lock`, que registra las versiones exactas de las dependencias utilizadas. Para restaurar el entorno de trabajo, ejecutar los siguientes comandos en R:

```r
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

renv::restore()
```

La restauración de paquetes requiere acceso a internet. Este procedimiento permite reconstruir el entorno de dependencias utilizado en el proyecto.

## Ejecución completa

```r
source("scripts/ejecutar_todo.R", encoding = "UTF-8")
```

El análisis utiliza la metodología original del informe: la separación máxima entre el inicio del desmarque y el inicio de su control es de 180000 frames (300 minutos a 10 Hz). En esta muestra, ello equivale a permitir controles de cualquier instante del mismo período, sujetos a los restantes criterios de emparejamiento.
Para repetir únicamente la generación de espacios, una vez completado el cálculo de Voronoi y conservadas sus salidas:

```r
source("scripts/04_generacion_espacios.R", encoding = "UTF-8")
```

Los scripts conservan las comprobaciones de integridad de los datos y de finalización de etapas. La correspondencia con las cifras del informe puede comprobarse viendo las tablas y figuras generadas.

## Scripts

| Script | Función |
|---|---|
| 00_instalar_paquetes.R | Instalación alternativa de dependencias sin restaurar las versiones registradas en renv.lock. |
| 00_config.R | Rutas y parámetro. |
| funciones_comunes.R | Lectura de datos (incluido gzip) y funciones. |
| 01_verificar_datos.R | Verifica los 29 archivos locales y permite importar una sola vez. |
| 02_eda.R | Análisis exploratorio. |
| 03_voronoi.R | Superficies clásica y de Apolonio. |
| 04_generacion_espacios.R | Emparejamiento y beneficiarios. Requiere 03. |
| ejecutar_todo.R | Ejecuta 01–04 en orden. |

## Salidas

- `resultados/EDA_Auckland_7_partidos/`: tablas y figuras del EDA.
- `resultados/voronoi/`: dominancia y salidas intermedias.
- `resultados/voronoi/generacion_espacios_historico/`: contrastes y mapa de beneficiarios.
- `reproducibilidad/`: versiones de R y paquetes (`sessionInfo`).

No se requiere un `.RData` previo.
