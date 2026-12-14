#' Créer un diagramme ternaire présentant la composition granulométrique
#' des stations CARHYCE d'une HER2, en comparaison avec les données régionales.
#'
#' Le graphique représente les proportions de fines, de blocs-rochers
#' et de graviers-cailloux. Les stations de l'HER2 étudiée sont mises
#' en évidence par rapport à l'ensemble des stations de la région.
#'
#' @param data : table contenant les proportions granulométriques des stations
#'        CARHYCE de la région.
#' @param Nom_HER2 : nom de l'HER2 à représenter.
#'

graph_granulo_HER2 <- function(data, Nom_HER2){
  
  # Sélectionner les stations appartenant à l'HER2 étudiée
  data_HER2 <- data %>%
    filter(NomHER2_modif == Nom_HER2)
  
  # Initialiser le diagramme ternaire avec les trois fractions granulométriques
  plot <- ggtern(
    data = data,
    aes(
      x = `% fines`,
      y = `% blocs-rochers`,
      z = `% graviers-cailloux`
    )
  ) +
    
    # Représenter l'ensemble des stations de la région
    # par des cercles noirs semi-transparents
    geom_point(
      aes(
        color = "Données région",
        fill = "Données région"
      ),
      size = 5,
      stroke = 0.7,
      shape = 21,
      alpha = 0.5
    ) +
    
    # Superposer les stations de l'HER2 étudiée sous forme de losanges bleus
    geom_point(
      data = data_HER2,
      aes(
        color = "Données HER 2",
        fill = "Données HER 2"
      ),
      size = 2.5,
      shape = 23
    ) +
    
    # Définir les couleurs des contours des points
    scale_color_manual(
      values = c(
        "Données région" = "black",
        "Données HER 2" = "#81C9FA"
      )
    ) +
    
    # Définir les couleurs de remplissage des points
    scale_fill_manual(
      values = c(
        "Données région" = "black",
        "Données HER 2" = "#81C9FA"
      )
    ) +
    
    # Définir les titres des légendes et les libellés des axes ternaires
    labs(
      color = "Données représentées",
      fill = "Données représentées",
      Tarrow = "% blocs-rochers (> 128 mm)",       # Sommet supérieur
      Larrow = "% fines (< 2 mm)",                 # Sommet inférieur gauche
      Rarrow = "% graviers-cailloux (2 - 128 mm)"  # Sommet inférieur droit
    ) +
    
    # Appliquer un thème à fond blanc
    theme_bw() +
    
    # Ajouter des flèches indiquant le sens de lecture des axes
    theme_arrowlong() +
    
    # Supprimer le masque des axes ternaires
    theme_nomask() +
    
    # Orienter les axes ternaires dans le sens horaire
    tern_clockwise() +
    
    # Supprimer les titres affichés aux sommets du diagramme
    theme_notitles() +
    
    # Personnaliser l'apparence générale du diagramme
    theme(
      # Taille des libellés des flèches des axes ternaires
      tern.axis.arrow.text = element_text(size = 14),
      
      # Taille des graduations des axes
      axis.text = element_text(size = 12),
      
      # Positionner la légende à droite
      legend.position = "right",
      
      # Personnaliser les textes de la légende
      legend.title = element_text(size = 13),
      legend.text = element_text(size = 12),
      
      # Supprimer les marges extérieures du graphique
      plot.margin = margin(0, 0, 0, 0),
      
      # Supprimer les marges internes du diagramme ternaire
      tern.plot.padding = unit(c(0, 0, 0, 0), "mm")
    )
  
  # Retourner le diagramme ternaire
  return(plot)
}

