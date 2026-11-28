
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

## Root de interés:
## C:\Users\chern\OneDrive\ALIA2\Proyectos\Banano\Clientes\FINCABENE_VincentDurin\Fertilizacion\Fiera_Nutricion_GIS\Fiera_Automatizacion_Nutricion_gis

# Paths -------------------------------------------------------------------
path <- './Bdatos_Fiera_Automatizacion_v3.xlsx'
shpe <- './data/Fiera_Shapefile/Fiera_UM_2026.shp'
dout <- './output'
dir.create(dout, showWarnings = F)

# Functions ---------------------------------------------------------------

## Normalize names (accents, spaces, case)
nrml.name <- function(text){
  # text <- 'Raíces Vivas totales'
  rsl <- text %>% stringi::stri_trans_general('Latin-ASCII') %>% str_squish() %>% str_replace_all(' ', '_') %>% tolower()
  return(rsl)
}

## Join key: the Excel writes 'A3,A4' and the shapefile 'A3_A4' (field Name)
nrml.keyy <- function(text){
  # text <- c('A3,A4', 'B11_B12', 'C2')
  rsl <- text %>% as.character() %>% str_squish() %>% str_replace_all('\\s*,\\s*', '_') %>% toupper()
  return(rsl)
}

