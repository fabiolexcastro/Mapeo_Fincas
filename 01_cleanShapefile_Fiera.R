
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

## Reclassify one variable: each class starts at its lower limit
rcls.vctr <- function(vctr, vrbl){
  # vctr <- c(2.1, 2.6, NA) ; vrbl <- 'N'
  tbl <- rnge[rnge$keyy == nrml.name(vrbl), ]
  rsl <- tbl$ctgr[findInterval(vctr, tbl$lwr)]
  return(rsl)
}

## La Fiera: lab values (foliar, soil, roots, nematodes) come from the Excel;
## the shapefile only brings the geometry (Name). It has no ID field, so the Excel order is kept
make.rcls.fera <- function(name, shpe, shet){
  # name <- 'Fiera' ; shpe <- './data/Fiera_Shapefile/Fiera_UM_2026.shp' ; shet <- 'Datos_F'
  cat('Processing: ', name, '\n')
  
  ### Excel table (header in row 2; readxl skips the empty first row)
  tbl <- readxl::read_excel(path, sheet = shet, .name_repair = 'minimal')
  names(tbl) <- make.unique(str_squish(names(tbl)), sep = '_')
  tbl <- tbl %>%
    drop_na(UM) %>%
    mutate(Hacienda = str_squish(as.character(Hacienda)),
           Lote = str_squish(as.character(Lote)),
           UM = str_squish(as.character(UM)),
           keyy = nrml.keyy(UM),
           ordn = row_number())
  dpl <- tbl$keyy[duplicated(tbl$keyy)]
  if(length(dpl) > 0){stop('Duplicated UM in the Excel: ', paste(dpl, collapse = ', '))}
  
  ### Shapefile + join (the shapefile UM is dropped: the Excel UM is the one kept)
  shp <- sf::st_read(shpe, quiet = T) %>%
    sf::st_zm() %>%
    dplyr::select(NameUM = Name) %>%
    mutate(keyy = nrml.keyy(NameUM)) %>%
    left_join(tbl, by = 'keyy')
  
  ### Checks: polygons without data, Excel rows without polygon
  mss <- shp$NameUM[is.na(shp$UM)]
  if(length(mss) > 0){cat('UM in the shapefile without data in the Excel: ', paste(mss, collapse = ', '), '\n')}
  nsh <- setdiff(tbl$keyy, shp$keyy)
  if(length(nsh) > 0){cat('UM in the Excel without polygon: ', paste(nsh, collapse = ', '), '\n')}
  
  ### Reclassify
  vrs <- names(tbl)[nrml.name(names(tbl)) %in% rnge$keyy]
  cat('Variables to reclassify: ', length(vrs), '\n')
  for(v in vrs){shp[[paste0(v, '_rcl')]] <- rcls.vctr(vctr = shp[[v]], vrbl = v)}
  shp <- shp %>%
    arrange(ordn) %>%
    dplyr::select(Hacienda, Lote, UM, all_of(as.vector(rbind(vrs, paste0(vrs, '_rcl')))), everything(), -keyy, -ordn)
  names(shp) <- str_replace_all(names(shp), c('Raices_Vivas_totales' = 'RVT', 'Raices_totales' = 'RT', 'Raices_vivas' = 'RV', 'Radopholus_Similis' = 'RS', 'PSI_sue_rcl' = 'PSI_s_rcl'))
  sf::st_write(shp, glue('{dout}/{name}_rcl.shp'), append = F, quiet = T, layer_options = 'ENCODING=UTF-8')
  cat('Done!\n')
  return(shp)
}

# Ranges ------------------------------------------------------------------
shts <- grep('^Rango_', readxl::excel_sheets(path), value = T) %>% setdiff('Rango_3vbajo')
print(shts)


## Rangos proceso básico 
rnge <- map_dfr(.x = shts, .f = function(s){
  readxl::read_excel(path, sheet = s, col_types = 'text') %>%
    dplyr::select(ctgr = 1, 4:last_col()) %>%
    pivot_longer(-ctgr, names_to = 'vrbl', values_to = 'rnge') %>%
    drop_na() %>%
    mutate(vrbl = if(s %in% c('Rango_pH', 'Rango_CE', 'Rango_PSI')) paste0(vrbl, '_sue') else vrbl)
}) %>%
  mutate(ctgr = str_squish(ctgr),
         keyy = nrml.name(vrbl),
         lwr = ifelse(str_detect(rnge, '<'), -Inf, parse_number(rnge)) / ifelse(str_detect(rnge, '%'), 100, 1))
rnge

library(ggplot2)

# Graph of the ranges -----------------------------------------------------

## Colors per variable and category (the same name can change color by sheet:
## 'Adecuado' is Light Apple in Rango_Foliar and Leaf Green in Rango_Raices)
clrs <- map_dfr(.x = shts, .f = function(s){
  readxl::read_excel(path, sheet = s, col_types = 'text') %>%
    dplyr::select(ctgr = 1, hexa = 3, 4:last_col()) %>%
    pivot_longer(-c(ctgr, hexa), names_to = 'vrbl', values_to = 'rnge') %>%
    drop_na(rnge) %>%
    mutate(vrbl = if(s %in% c('Rango_pH', 'Rango_CE', 'Rango_PSI')) paste0(vrbl, '_sue') else vrbl)
}) %>%
  mutate(ctgr = str_squish(ctgr),
         keyy = nrml.name(vrbl),
         hexa = paste0('#', str_remove(str_squish(hexa), '^#'))) %>%
  dplyr::select(keyy, ctgr, hexa)

## Effective limits: each class goes from its lower limit to the next one (what findInterval does)
tble <- rnge %>%
  inner_join(clrs, by = c('keyy', 'ctgr')) %>%
  group_by(keyy) %>%
  mutate(upr = lead(lwr),
         chck = !is.na(upr) & upr <= lwr) %>%
  ungroup() %>%
  mutate(vrbl = factor(vrbl, levels = unique(vrbl)))

## Classes that can never be reached (upper limit <= lower limit): check the Excel
tble %>% filter(chck) %>% dplyr::select(vrbl, ctgr, rnge, lwr, upr)

## To apply the function (only the ranges)
gg.rnge <- make.grph(tble = tble, ttle = 'Rangos de reclasificación por variable', fout = glue('{dout}/rangos_variables.png'))
gg.rnge

# To apply the function ---------------------------------------------------
fera <- make.rcls.fera(name = 'Fiera', shpe = shpe, shet = 'Datos_F')

# Check -------------------------------------------------------------------

## Values with no category (should be empty)
fera %>%
  sf::st_drop_geometry() %>%
  dplyr::select(UM, ends_with('_rcl')) %>%
  pivot_longer(-UM, names_to = 'vrbl', values_to = 'ctgr') %>%
  filter(is.na(ctgr))

## Categories per variable
fera %>%
  sf::st_drop_geometry() %>%
  dplyr::select(ends_with('_rcl')) %>%
  pivot_longer(everything(), names_to = 'vrbl', values_to = 'ctgr') %>%
  count(vrbl, ctgr) %>%
  print(n = Inf)

fera
