data_valo_operation <- readRDS(here::here("Data/clean_data", "data_valo_operation.rds"))

data_valo_last_ope <- readRDS(here::here("Data/clean_data", "data_valo_last_ope.rds"))


load(here::here("Data/clean_data", "tables_valo_region.rda"))

load(here::here("Data/clean_data", "tables_IHC_region.rda"))

load(here::here("Data/clean_data", "tables_IMG_region.rda"))

load(here::here("Data/clean_data", "tables_valo_HER2.rda"))

load(here::here("Data/clean_data", "tables_stations_PRHYMO_usra.rda"))
load(here::here("Data/clean_data", "tables_stations_PRHYMO_usra_amont.rda"))


stations_CLC <- st_read(here::here("Data/clean_data",  "stations_CARHYCE_CLC.gpkg"),
                        quiet = TRUE) %>% 
  sf::st_drop_geometry()

bornes_pressions_PRHYMO <- readxl::read_excel(here("Data","bornes_pressions_PRHYMO.xlsx"))

