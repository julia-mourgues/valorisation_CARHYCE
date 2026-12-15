#' Script permettant de charger l'ensemble des données nécessaires pour générer 
#' les rapports de valorisation à l'échelle de la région
#' 
#' Tables préparées dans le script 1
data_valo_operation <- base::readRDS(here::here("Data/clean_data", "data_valo_operation.rds"))
data_valo_last_ope <- base::readRDS(here::here("Data/clean_data", "data_valo_last_ope.rds"))
base::load(here::here("Data/clean_data", "tables_valo_region.rda"))
base::load(here::here("Data/clean_data", "tables_IHC_region.rda"))
base::load(here::here("Data/clean_data", "tables_IMG_region.rda"))
base::load(here::here("Data/clean_data", "tables_valo_HER2.rda"))
base::load(here::here("Data/clean_data", "predictions_modeles.rda"))

#' Données de pression PRHYMO
base::load(here::here("Data/clean_data", "tables_stations_PRHYMO_usra.rda"))
base::load(here::here("Data/clean_data", "tables_stations_PRHYMO_usra_amont.rda"))

#' Données d'occupation du sol (Corine Land Cover)
stations_CLC <- sf::st_read(here::here("Data/clean_data",  
                                   "stations_CARHYCE_CLC.gpkg"),
                        quiet = TRUE) %>% 
  sf::st_drop_geometry()

bornes_pressions_PRHYMO <- readxl::read_excel(here("Data","bornes_pressions_PRHYMO.xlsx"))
bornes_params_hydromorpho <- readxl::read_excel(here("Data","bornes_params_hydromorpho.xlsx"))

