#' Mettre en forme la table contenant les résultats des 6 métriques de l'IHC
#' @param data : table contenant les résultats d'IHC et ses métriques
#' @param nom_HER2 : nom de l'HER2 étudiée
#' @importFrom magrittr  %>%  
#'
mef_table_stations_note <- function(data,
                                    nom_HER2){
  
  data_filtre <- data %>% 
    select(
      NomHER2_modif,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Modèle référence IMG`,
      IHC,
      `Classe IHC`,
      GH,
      Dfor,
      Dsub,
      Rip,
      Hab,
      Art,
      Station_ref
    ) %>% 
    filter(NomHER2_modif==nom_HER2) %>% 
    arrange(SME_CD_DEPARTEMENT,
            IHC) %>% 
    select(-NomHER2_modif)
  
  couleur_niveau_IHC <- dplyr::case_when(
    data_filtre$`Classe IHC` == "tres faible" ~ "darkgreen",
    data_filtre$`Classe IHC` == "faible" ~ "#44a611",
    data_filtre$`Classe IHC` == "moyen" ~ "orange",
    data_filtre$`Classe IHC` == "fort" ~ "red",
    data_filtre$`Classe IHC` == "tres fort" ~  "#7F0000",
    TRUE ~ "black"
  )
  
  table <- flextable::flextable(data_filtre) %>% 
    flextable::set_header_labels(
      SME_CD_DEPARTEMENT= "Dept",
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence modèle",
      `Modèle référence IMG`= "Modèle HER1",
      GH= "Géométrie",
      Dfor= "Formes",
      Dsub = "Substrat",
      Hab="Habitats",
      Rip= "Ripisylve",
      Art= "Artificialité berges"
    ) %>% 
    color(
      j = "Classe IHC",
      color = couleur_niveau_IHC
    ) %>% 
    colformat_num(
      na_str = " - ") %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2) %>% 
    flextable::width(j = "Station_ref", width = 0.6) %>% 
    flextable::width(j = c("SME_CD_DEPARTEMENT", "IHC"), width = 0.4) %>%
    flextable::width(j = "Classe IHC", width = 0.6) %>%
    width(j = c("Dfor", "Dsub", "Hab", "Rip"), width = 0.45) %>% 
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
