table_distance_amont <- function(data,
                                 nom_HER2){
  
  
  data_distance <- data %>% 
    filter(NomHER2_modif==nom_HER2) %>% 
    select(
      SME_CD_DEPARTEMENT,
      SME_LB_STATION_MESURE_EAUX_SURFACE,
      longueur,
      distance_amont_m) %>% 
    st_drop_geometry() %>% 
    distinct() %>% 
    arrange(SME_CD_DEPARTEMENT,SME_LB_STATION_MESURE_EAUX_SURFACE)
  
  
  table<- flextable::flextable(data_distance) %>% 
    flextable::colformat_num(
      j = c("longueur", "distance_amont_m"),
      big.mark = " ",
      decimal.mark = ",",
      digits = 2,
      na_str = " - "
    ) %>%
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