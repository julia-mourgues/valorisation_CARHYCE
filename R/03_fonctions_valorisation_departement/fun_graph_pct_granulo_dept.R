#' Créer un diagramme ternaire présentant la composition granulométrique
#' des stations CARHYCE d'un département, en comparaison avec les données régionales.
#'
#' Le graphique représente les proportions de fines, de blocs-rochers
#' et de graviers-cailloux. Les stations du département étudié sont mises
#' en évidence par rapport à l'ensemble des stations de la région.
#'
#' @param data : table contenant les proportions granulométriques des stations
#'        CARHYCE de la région.
#' @param cd_dept : code du département à représenter
#'

graph_granulo_dept <- function (data_region,
                                cd_dept){
  
  # Sélectionner les stations appartenant au département étudié
  data_dept <- data_region %>% 
    filter(SME_CD_DEPARTEMENT==cd_dept)
  
  # Initialiser le diagramme ternaire avec les trois fractions granulométriques
  plot <- ggtern(
    data = data_region,
      aes(
        x = `% fines`,
        y = `% blocs-rochers`,
        z = `% graviers-cailloux`
      )
    ) +
    #points de toute la région
    geom_point(
      aes(color = "Données région",
          fill = "Données région"),
      size = 5.2,
      stroke = 0.7,
      shape = 21,
      alpha=0.5
    ) +
    #points du département étudié
    geom_point(
      data = data_dept ,
      aes(color = "Données département",
          fill = "Données département"),
      size = 3,
      shape = 23
    )+
    # Définir les couleurs des contours des points
    scale_color_manual(
      values= c(
        "Données région" = "black",
        "Données département" = "darkblue"
      )
    )+
    # Définir les couleurs de remplissage des points
    scale_fill_manual(
      values= c(
        "Données région" = "darkgrey",
        "Données département" = "darkblue"
      )
    )+
    # Définir les titres des légendes et les libellés des axes ternaires
    labs(
      color= "Données représentées",
      fill= "Données représentées",
      Tarrow="% blocs-rochers (> 128 mm)", #sommet
      Larrow="% fines (< 2 mm)",#coin bas à gauche
      Rarrow="% graviers-cailloux (2 - 128 mm)"  #coin bas à droite
    )+
    
    # Apparence
    theme_bw() +
    theme_arrowlong()+ #ajouter des fleches le long des axes
    theme_nomask()+
    tern_clockwise()+ #dans le sens horraire
    theme_notitles()+ #enlever les titres aux sommets
    theme(
      tern.axis.arrow.text= element_text(size = 15),
      axis.text= element_text(size=14),
      legend.position = "right",
      legend.title=element_text(size=14),
      legend.text=element_text(size=13),
      plot.margin = margin(0, 0, 0, 0),
      tern.plot.padding = unit(c(0, 0, 0, 0), "mm")
    )
  
  # retourner le graphique
  return(plot)
}