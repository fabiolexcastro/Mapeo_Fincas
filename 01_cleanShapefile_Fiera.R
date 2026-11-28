
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

## Root de interés:
## C:\Users\chern\OneDrive\ALIA2\Proyectos\Banano\Clientes\FINCABENE_VincentDurin\Fertilizacion\Fiera_Nutricion_GIS\Fiera_Automatizacion_Nutricion_gis

