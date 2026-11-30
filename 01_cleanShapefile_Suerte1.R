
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

st_read(shpe)

# Functions ---------------------------------------------------------------

## Normalize names (accents, spaces, case)
nrml.name <- function(text){
  # text <- 'Raíces Vivas totales'
  rsl <- text %>% stringi::stri_trans_general('Latin-ASCII') %>% str_squish() %>% str_replace_all(' ', '_') %>% tolower()
  return(rsl)
}

## Join key: the Excel UM is numeric (1, 2, ...) and the shapefile Name is text ('1', '2', ...)
nrml.keyy <- function(text){
  # text <- c(1, '2', ' 3 ', 'A3,A4')
  rsl <- text %>% as.character() %>% str_squish() %>% str_replace_all('\\s*,\\s*', '_') %>% toupper()
  return(rsl)
}
