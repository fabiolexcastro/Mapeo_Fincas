
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Paths -------------------------------------------------------------------
path <- './Bdatos_Suerte01_Automatizacion_v3.xlsx'
shpe <- './data/Suerte1_Shapefile/Suerte01_UM_2026.shp'
dout <- './output'
dir.create(dout, showWarnings = F)
