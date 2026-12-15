#' Script permettant de charger les données géographiques utilisées dans les fonctions
#' ce qui permet d'alléger le chargement des fonctions et le .Rmd

#définir le système de coordonnées
crs_lambert93 <- sf::st_crs(2154)

#Départements de Normandie
dept_normandie <- sf::st_read(here::here("Data/raw_data/qgis", "Normandie_DEPARTEMENT.gpkg"),
                              quiet = TRUE)%>%
  sf::st_transform(crs_lambert93)

#fond de carte
background <-
  rnaturalearth::ne_countries(country = "France", scale = 50) %>%
  sf::st_as_sf() %>%
  sf::st_transform(crs_lambert93)

#couche contenant les données des hydroécorégions de niveau 1
HER1 <- sf::read_sf(here::here("Data/raw_data/qgis", "Hydroecoregion1.gpkg")) %>%
  sf::st_transform(crs = crs_lambert93) %>%
  sf::st_intersection(dept_normandie) #sélection par intersection

#couche contenant les données des hydroécorégions de niveau 2
HER2 <- sf::read_sf(here::here("Data/raw_data/qgis", "Hydroecoregion2.gpkg"))  %>%
  sf::st_transform(crs = crs_lambert93) %>%
  sf::st_intersection(dept_normandie) #sélection par intersection

#table permettant de tracer les cours d'eau
cours_eau <-
  sf::read_sf(
    "\\\\ad.intra\\dfs\\COMMUNS\\REGIONS\\nor\\DR\\OFB\\SIG\\DR\\REFERENTIEL\\BD CARTHAGE\\NOR_COURS_D_EAU.gpkg"
  ) %>%
  sf::st_transform(crs_lambert93) %>% 
  sf::st_intersection(dept_normandie) #sélection par intersection


#couche contenant les données des hydroécorégions de niveau 2 regroupées pour l'étude
HER2_regroup <- sf::read_sf(here::here("Data/clean_data", "HER2_regroup.gpkg")) 
