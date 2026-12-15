#' Mettre en forme la table contenant les résultats des 6 métriques de l'IHC
#' @param data : table contenant les résultats d'IHC et ses métriques
#' @importFrom magrittr  %>%  
#'
mef_table_stations_note_dept <- function(data ){
  
  data_filtre <- data %>% 
    select(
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
    arrange(desc(IHC))
  
  #définir les couleurs associées aux classes IHC pour la mise en forme du tableau
  couleur_niveau_IHC <- dplyr::case_when(
    data_filtre$`Classe IHC` == "tres faible" ~ "darkgreen",
    data_filtre$`Classe IHC` == "faible" ~ "#44a611",
    data_filtre$`Classe IHC` == "moyen" ~ "orange",
    data_filtre$`Classe IHC` == "fort" ~ "red",
    data_filtre$`Classe IHC` == "tres fort" ~  "#7F0000",
    TRUE ~ "black"
  )

  table <- flextable::flextable(data_filtre) %>% 
    
    # Renommer les en-têtes de colonnes
    flextable::set_header_labels(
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
    
    # colorer le texte de la variable "calsse IHC" en fonction des couleurs définies
    color(
      j = "Classe IHC",
      color = couleur_niveau_IHC
    ) %>% 
    
    # mettre un "  " lorsqu'il y a un NA
    colformat_num(
      na_str = " - ") %>% 
    
    # taille du texte
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    
    # Définir l'espacement entre les lignes
    flextable::line_spacing(space = 1, part = "all") %>% 
    
    # définir les largeurs des colonnes
    flextable::width(j = "Localisation station de mesure", width = 2) %>% 
    flextable::width(j = "Station_ref", width = 0.6) %>% 
    flextable::width(j = c( "IHC"), width = 0.4) %>%
    flextable::width(j = "Classe IHC", width = 0.6) %>%
    width(j = c("Dfor", "Dsub", "Hab", "Rip"), width = 0.45) %>% 
    
    # Définir les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
    
    
  # retourner le graphique
  return(table)
}