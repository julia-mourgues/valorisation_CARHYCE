#' Créer un graphique comparant les paramètres de géométrie du lit
#' des stations d'une HER2 aux tendances des modèles de référence IMG.
#'
#' Les valeurs des paramètres sont représentées en fonction de la surface
#' du bassin versant. Les stations sont distinguées selon leur département,
#' leur modèle de référence IMG et leur statut de référence.
#'
#' @param data_long : table contenant les paramètres IMG des stations au format long.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param data_prediction_armoricain : table contenant les valeurs prédites
#'                              par le modèle de référence armoricain.
#' @param data_prediction_TC : table contenant les valeurs prédites
#'                      par le modèle de référence des tables calcaires.
#'

graph_IMG_metriques_HER2 <- function(data_long,
                                nom_HER2,
                                data_prediction_armoricain,
                                data_prediction_TC){
  
  # Préparer les données et créer une variable distinguant les stations
  # utilisées comme références de celles qui ne le sont pas
  data_filtre <- data_long %>%
    mutate(
      type_station = factor(
        ifelse(
          Station_ref_lib == "ref_modele",
          "Référence",
          "Non référence"
        ),
        levels = c("Non référence", "Référence")
      )
    ) %>%
    
    # Sélectionner les stations appartenant à l'HER2 étudiée
    filter(NomHER2_modif == nom_HER2)
  
  # Identifier les modèles de référence IMG présents dans l'HER2 étudiée
  modele_used <- data_filtre %>%
    select(`Modèle référence IMG`) %>%
    distinct() %>%
    pull()
  
  # Initialiser un graphique vide
  graphique <- ggplot()
  
  # Ajouter la courbe de tendance du modèle des tables calcaires
  # uniquement si ce modèle est utilisé par les stations de l'HER2
  if("TABLES CALCAIRES" %in% modele_used){
    
    graphique <- graphique +
      geom_line(
        data = data_prediction_TC,
        aes(
          x = x,
          y = y,
          colour = "TABLES CALCAIRES"
        ),
        linewidth = 1,
        alpha = 0.5
      )
  }
  
  # Ajouter la courbe de tendance du modèle armoricain
  # uniquement si ce modèle est utilisé par les stations de l'HER2
  if("ARMORICAIN" %in% modele_used){
    
    graphique <- graphique +
      geom_line(
        data = data_prediction_armoricain,
        aes(
          x = x,
          y = y,
          colour = "ARMORICAIN"
        ),
        linewidth = 1,
        alpha = 0.5
      )
  }
  
  # Ajouter les données des stations et personnaliser le graphique
  graphique <- graphique +
    
    # Définir les couleurs des courbes de tendance des modèles IMG
    scale_colour_manual(
      name = "Tendance de l'HER 1",
      values = c(
        "ARMORICAIN" = "#5C3A28",
        "TABLES CALCAIRES" = "steelblue"
      )
    ) +
    
    # Représenter les stations non utilisées comme références
    # avec un contour noir fin
    geom_point(
      data = data_filtre %>%
        filter(Station_ref_lib == "non_ref_modele"),
      aes(
        x = `Surface BV (km2)`,
        y = valeur_parametre,
        fill = `Modèle référence IMG`,
        shape = SME_CD_DEPARTEMENT,
        alpha = type_station
      ),
      colour = "black",
      stroke = 0.3,
      size = 3
    ) +
    
    # Représenter les stations utilisées comme références
    # avec un contour noir plus épais
    geom_point(
      data = data_filtre %>%
        filter(Station_ref_lib == "ref_modele"),
      aes(
        x = `Surface BV (km2)`,
        y = valeur_parametre,
        fill = `Modèle référence IMG`,
        shape = SME_CD_DEPARTEMENT,
        alpha = type_station
      ),
      colour = "black",
      size = 3,
      stroke = 1
    ) +
    
    # Définir les couleurs de remplissage selon le modèle de référence IMG
    scale_fill_manual(
      values = c(
        "ARMORICAIN" = "#c57d56",
        "TABLES CALCAIRES" = "#8CC3E8"
      )
    ) +
    
    # Associer une forme de point à chaque département
    scale_shape_manual(
      values = c(21, 22, 24, 25)
    ) +
    
    # Créer une légende distinguant les stations de référence
    # des autres stations, sans modifier leur transparence
    scale_alpha_manual(
      name = "Type de station",
      values = c(
        "Non référence" = 1,
        "Référence" = 1
      ),
      limits = c(
        "Non référence",
        "Référence"
      ),
      drop = FALSE
    ) +
    
    # Personnaliser les légendes et leur ordre d'affichage
    ggplot2::guides(
      
      # Légende des départements : uniformiser l'épaisseur des contours
      shape = ggplot2::guide_legend(
        order = 1,
        override.aes = list(
          stroke = 0.6
        )
      ),
      
      # Légende du statut de référence : différencier les stations
      # par l'épaisseur de leur contour
      alpha = guide_legend(
        order = 2,
        override.aes = list(
          shape = 21,
          fill = "white",
          colour = "black",
          size = 4,
          stroke = c(0.3, 1)
        )
      ),
      
      # Légende des modèles IMG : afficher les couleurs de remplissage
      fill = ggplot2::guide_legend(
        order = 3,
        override.aes = list(
          shape = 21,
          colour = "black",
          size = 4.5,
          stroke = 0
        )
      ),
      
      # Positionner la légende des courbes de tendance après les autres
      colour = ggplot2::guide_legend(order = 4),
      linewidth = ggplot2::guide_legend(order = 5)
    ) +
    
    # Créer un panneau par paramètre IMG
    # avec une échelle verticale adaptée à chaque paramètre
    facet_wrap(
      ~parametre,
      ncol = 3,
      scales = "free_y"
    ) +
    
    # Appliquer une échelle logarithmique aux deux axes
    scale_x_log10() +
    scale_y_log10() +
    
    # Appliquer un thème à fond blanc
    theme_bw() +
    
    # Définir les titres des axes et des légendes
    labs(
      x = "Surface bassin versant (km²)",
      y = "Valeur métrique",
      fill = "Modèle de référence utilisé",
      shape = "Département"
    ) +
    
    # Personnaliser l'apparence générale du graphique
    theme(
      # Titres des axes
      axis.title = ggplot2::element_text(
        size = 11,
        face = "bold"
      ),
      
      # Graduations des axes
      axis.text = ggplot2::element_text(size = 10),
      
      # Mise en forme des titres des panneaux
      strip.text = ggtext::element_textbox_simple(
        size = 9,
        margin = margin(t = 8, b = 8, r = 2, l = 2)
      ),
      
      # Taille des textes des légendes
      legend.text = element_text(size = 11),
      legend.title = element_text(size = 12),
      
      # Positionner les légendes à droite du graphique
      legend.position = "right",
      
      # Placer les titres au-dessus des éléments de légende
      legend.title.position = "top",
      
      # Taille des titres des panneaux
      strip.text.x = element_text(size = 11)
    )
  
  # Retourner le graphique
  return(graphique)
}