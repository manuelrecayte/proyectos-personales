# Ejecutar desde la raiz una sola vez en una instalación nueva de R (>= 4.1).
paquetes <- c("readr", "jsonlite", "dplyr", "tidyr", "purrr", "ggplot2", "scales", "renv")
instalados <- rownames(installed.packages())
faltan <- setdiff(paquetes, instalados)
if (length(faltan)) install.packages(faltan, repos="https://cloud.r-project.org")
if (packageVersion("dplyr") < "1.1.0") install.packages("dplyr", repos="https://cloud.r-project.org")
