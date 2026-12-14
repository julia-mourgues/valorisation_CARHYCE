#' Créer un histogramme présentant la distribution des longueurs des USRA
#' associées aux stations CARHYCE sélectionnées dans une HER2.
#'
#' @param data : table contenant les longueurs des USRA associées aux stations.
#' @param Nom_HER2 : nom de l'HER2 étudiée.
#' @param obj_sta : vecteur contenant les codes des stations à représenter.
#'

graph_longueur_USRA <- function(data,
                                Nom_HER2,
                                obj_sta){
  
  # Sélectionner les stations appartenant à l'HER2 étudiée
  # et présentes dans le vecteur de stations à représenter
  data_filtre <- data %>%
    filter(
      NomHER2_modif == Nom_HER2,
      Code_station_SANDRE %in% obj_sta
    ) %>%
    
    # Supprimer les doublons
    distinct()
  
  # Créer un histogramme représentant la distribution
  # des longueurs des USRA associées aux stations sélectionnées
  graph_longueur_TGH <- ggplot2::ggplot(
    data_filtre,
    ggplot2::aes(
      x = longueur
    )
  ) +
    
    # Répartir les longueurs des USRA en 15 classes
    # et représenter leurs effectifs sous forme de bâtons
    geom_histogram(
      bins = 15,
      fill = "steelblue", # Couleur de remplissage
      color = "black"     # Couleur des contours
    ) +
    
    # Appliquer un thème à fond blanc
    ggplot2::theme_bw() +
    
    # Définir les titres des axes
    ggplot2::labs(
      x = "Longueur de l'USRA (m)",
      y = "Nombre de stations"
    ) +
    
    # Personnaliser la taille et l'apparence des textes des axes
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 9, face = "bold"),
      axis.text = ggplot2::element_text(size = 8)
    )
  
  # Retourner le graphique
  return(graph_longueur_TGH)
}