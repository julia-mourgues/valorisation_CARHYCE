#' Créer un tableau présentant la longueur des USRA associées aux stations
#' CARHYCE sélectionnées dans une HER2, ainsi que la distance de chaque
#' station à l'origine de la géométrie de son USRA.
#'
#' @param data : table contenant les informations des USRA associées aux stations.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param obj_sta : vecteur contenant les codes des stations à représenter.
#
table_distance_amont <- function(data,
                                 nom_HER2,
                                 obj_sta){
  
  
  data_distance <- data %>% 
    # Sélectionner les stations appartenant à l'HER2 étudiée
    # et présentes dans le vecteur des stations à représenter
    filter(NomHER2_modif==nom_HER2,
           Code_station_SANDRE %in% obj_sta) %>% 
    
    select(
      SME_CD_DEPARTEMENT,
      SME_LB_STATION_MESURE_EAUX_SURFACE,
      longueur,
      distance_amont_m) %>% 
    st_drop_geometry() %>% 
    distinct() %>% 
    arrange(SME_CD_DEPARTEMENT,SME_LB_STATION_MESURE_EAUX_SURFACE)
  
  # Créer un tableau flextable à partir des données sélectionnées
  table<- flextable::flextable(data_distance) %>% 
    
    # Formater les valeurs numériques des longueurs et distances :
    # - séparateur des milliers : espace
    # - séparateur décimal : virgule
    # - deux chiffres après la virgule
    # - valeurs manquantes représentées par un tiret
    flextable::colformat_num(
      j = c("longueur", "distance_amont_m"),
      big.mark = " ",
      decimal.mark = ",",
      digits = 2,
      na_str = " - "
    ) %>%
    # Renommer les en-têtes des colonnes pour faciliter leur lecture
    flextable::set_header_labels(values = c(SME_LB_STATION_MESURE_EAUX_SURFACE = "Station",
                                            SME_CD_DEPARTEMENT= "Dept",
                                            longueur= "Longueur USRA",
                                            distance_amont_m = "Distance à l'amont (m)")) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize( size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>%
    flextable::width(j = "SME_LB_STATION_MESURE_EAUX_SURFACE", width = 3) %>%
    flextable::width(j = c("longueur","distance_amont_m"), width = 1.2) %>%
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table)
}