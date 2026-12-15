#' Créer un tableau présentant les résultats de six paramètres
#' hydromorphologiques pour les stations CARHYCE étudiées.
#'
#' Les résultats sont organisés par station et mis en forme dans
#' un tableau flextable destiné à être intégré au rapport Word.
#'
#' @param data : table contenant les paramètres hydromorphologiques des stations.
#'
flextable_params<- function(data){
  
  # Définir les six paramètres hydromorphologiques à présenter
  var_hydromorpho <- c(
    "Score ripisylve",
    "Pente ligne d'eau (‰)",
    "Rapport largeur/Profondeur Qb",
    "Débit plein bord (m3/s)",
    "Coefficient de sinuosité",
    "Puissance spécifique Qb (w/m2)"
  )
  
  dept_hydromorpho <- data %>% 
    select(
      `Localisation station de mesure`,
      all_of(var_hydromorpho)
    ) %>% 
    distinct() %>% 
    # Convertir les paramètres hydromorphologiques au format numérique
    mutate(
      across(
        all_of(var_hydromorpho),
        as.numeric
      )
    ) %>% 
    # Trier les résultats par nom de station
    arrange(`Localisation station de mesure`)
  
  annexe_params <- flextable::flextable(dept_hydromorpho) %>%
    # Renommer l'en-tête de la colonne contenant les noms des stations
    flextable::set_header_labels(
      `Localisation station de mesure`= "Libelle station"
    ) %>% 
    
    # Définir la taille des textes 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 8, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    
    # Définir l'espacement entre les lignes
    flextable::line_spacing(space = 1, part = "all") %>% 
    
    # Adapter la largeur des colonnes
    flextable::width(j = "Localisation station de mesure", width = 2.5)  %>%
    flextable::width(j = c(
      "Score ripisylve",
      "Pente ligne d'eau (‰)",
      "Rapport largeur/Profondeur Qb",
      "Débit plein bord (m3/s)",
      "Coefficient de sinuosité",
      "Puissance spécifique Qb (w/m2)"
    ), width = 0.8)  %>%
    set_table_properties(layout = "fixed") %>% 
    
    # Définir les marges internes des cellules
    flextable::padding(
      padding = 1.2,
      part = "all"
    )%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
  
  # retourner la table mise en forme
  return(annexe_params)
}