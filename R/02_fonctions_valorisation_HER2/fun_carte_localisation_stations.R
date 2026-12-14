#'Script contenant 2 fonctions pour représenter la localisation des stations 
#'
#'Fonction permettant de créer la carte présentant la localisation des stations 
#'avec en fond les délimitations des hydro-écorégions de niveau 1 (HER1)
#' @param data table contenant les stations et leur localisation
#' @param data_departements couche sf contenant les départements
#' @param data_HER1 couche sf contenant les hydroécorégions de niveau 1
#' @param data_background couche sf contenant le fond de carte
#' @param data_CE couche sf contenant les cours d'eau
#' 
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#' 
#' @examples 
#' \dontrun{
#' carte_HER1 <- carte_sta_HER1(
#'    data=data_valo_operation,
#'    data_departements = dept_normandie,
#'    data_HER1= HER1,
#'    data_background= background,
#'    data_CE = cours_eau)
#'        }

carte_sta_HER1 <- function(data,
                           data_departements,
                           data_HER1,
                           data_background,
                           data_CE){
  
  # Préparation des données
  data_carte_region <- data %>% 
    dplyr::select(`Code station`,
           `Cours d'eau`,
           reseau,
           geom) %>% 
    dplyr::distinct() %>% 
    sf::st_as_sf(sf_column_name = "geom") #transformer le tableau en objet sf
  
  #emprise de la carte
  bbox <- sf::st_bbox(data_departements)
  marge_x <- (bbox$xmax - bbox$xmin) * 0
  marge_y <- (bbox$ymax - bbox$ymin) * 0
  
  
  #définir les couleurs utilisées pour les points
  palette_col <- stats::setNames(
    c("#2D0084", "#CD6839", "#009E73FF"),
    c("RRP", "RCS", "RCS + RRP")
  )

  #modifier la position des étiquettes "Manche" et "Calvados" pour ne pas masquer 
  #les stations
  dept_labels <- data_departements %>%
    sf::st_centroid() %>%
    cbind(sf::st_coordinates(.)) %>%
    dplyr::mutate(
      X = dplyr::case_when(
        NOM == "Calvados" ~ X + 15000,
        NOM == "Manche" ~ X + 15000,
        TRUE ~ X
      ),
      Y = dplyr::case_when(
        NOM == "Calvados" ~ Y - 10000,
        TRUE ~ Y
      )
    )
  
  # 2. Création de la carte
  carte_HER1 <- ggplot2::ggplot() +
    
    #fond de carte
    ggplot2::geom_sf(
      data = data_background,
      fill = "grey95",
      color = "grey75",
      linewidth = 0.2
    ) +

    #périmètre des HER1
    ggplot2::geom_sf(
      data = data_HER1,
      ggplot2::aes(fill= .data$NomHER1)
    ) +
    ggplot2::labs(fill = "HER 1")+
    #définir les couleurs de remplissage 
    ggplot2::scale_fill_manual(
      values = c(
        "ARMORICAIN" = "#EED6D3",
        "TABLES CALCAIRES" = "#D6E8E5"
      ))+
    ggnewscale::new_scale_fill() +
    
    #cours d'eau
    ggplot2::geom_sf(
      data = data_CE%>% 
        dplyr::filter(.data$CLASSE <= 4), #sélection sur le rang du cours d'eau pour simplifier la carte  
      colour = "steelblue",
      linewidth = 0.5
    ) +
    #contours du département en noir
    ggplot2::geom_sf(
      data = data_departements,
      fill = NA, 
      size = 0.6,
      col = "black"
    ) +
    #ajouter les points des stations, dont la mise en forme dépend du réseau
    ggplot2::geom_sf(
      data = data_carte_region,
      ggplot2::aes(
        shape=.data$reseau, #forme des points en fonction du réseau
        fill=.data$reseau), #remplissage des points en fonction du réseau
      size = 4.5
    ) +
    ggplot2::scale_fill_manual(values = palette_col)+ #appliquer la palette de couleurs définie précédemment
    #définir la forme des points
    ggplot2::scale_shape_manual(
      values = c(
        "RRP" = 21,
        "RCS" = 22,
        "RCS + RRP" = 24
      ))+
    #ajouter des étiquettes contenant le nom des départements
    ggplot2::geom_label(
      data = dept_labels,
      aes(X, Y, label = NOM),
      size = 4,
      color="black",
      fill="white",
      alpha=0.8 #transparence
    )+
    #imposer l'emprise de la carte
    ggplot2::coord_sf(
      xlim = c(bbox$xmin - marge_x,
               bbox$xmax + marge_x),
      ylim = c(bbox$ymin - marge_y,
               bbox$ymax + marge_y),
      expand = FALSE
    )+
    #ajouter l'échelle
    ggspatial::annotation_scale(
      location = "br",
      line_width = 0.2,
      height = grid::unit(0.1, "cm"),
      width_hint = 0.15
    )+
    #ajouter le nord
    ggspatial::annotation_north_arrow(
      which_north = "true",
      style = ggspatial::north_arrow_orienteering(),
      width = grid::unit(0.5, "cm"),
      height = grid::unit(0.6, "cm")
    )+
    #mise en page générale
    ggplot2::labs(
      x="",
      y="",
      fill="Réseau",
      shape="Réseau")+
    ggplot2::theme(
      legend.title= ggplot2::element_text(size=12, face="bold"),
      legend.text= ggplot2::element_text(size=10),
      
      legend.background = ggplot2::element_blank(),
      legend.box.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(
        fill = "aliceblue",
        colour = NA
      ),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(0, 0, 0, 0),
      panel.spacing = grid::unit(0, "pt"))
  
  #afficher la carte 
  return(carte_HER1)
}



#'Fonction permettant de créer la carte présentant la localisation des stations 
#'avec en fond les délimitations des hydroécorégions de niveau 2 (HER2).
#' @param data table contenant les stations et leur localisation
#' @param data_departements couche sf contenant les départements
#' @param data_HER2 couche sf contenant les hydroécorégions de niveau 2
#' @param data_background couche sf contenant le fond de carte
#' @param data_CE couche sf contenant les cours d'eau
#' 
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#' 
#' @examples 
#' \dontrun{
#' carte_HER2 <- carte_sta_HER2(
#'    data=data_valo_operation,
#'    data_departements = dept_normandie,
#'    data_HER2= HER2,
#'    data_background= background,
#'    data_CE = cours_eau)
#'        }
carte_sta_HER2 <- function(data,
                           data_departements,
                           data_HER2,
                           data_background,
                           data_CE){
  
  #1 Préparation des données
  data_carte_region <- data %>% 
    dplyr::select(`Code station`,
           `Cours d'eau`,
           reseau,
           geom) %>% 
    dplyr::distinct() %>% 
    sf::st_as_sf(sf_column_name = "geom") #transformer le tableau en objet sf
  
  #emprise de la carte
  bbox <- sf::st_bbox(data_departements)
  marge_x <- (bbox$xmax - bbox$xmin) * 0
  marge_y <- (bbox$ymax - bbox$ymin) * 0
  
  
  #définir les couleurs utilisées pour les points
  palette_col <- stats::setNames(
    c("#2D0084", "#CD6839", "#009E73FF"),
    c("RRP", "RCS", "RCS + RRP")
  )
  
  #modifier la position des étiquettes "Manche" et "Calvados" pour ne pas masquer 
  #les stations
  dept_labels <- data_departements %>%
    sf::st_centroid() %>%
    cbind(sf::st_coordinates(.)) %>%
    dplyr::mutate(
      X = dplyr::case_when(
        NOM == "Calvados" ~ X + 15000,
        NOM == "Manche" ~ X + 15000,
        TRUE ~ X
      ),
      Y = dplyr::case_when(
        NOM == "Calvados" ~ Y - 10000,
        TRUE ~ Y
      )
    )
  
  
  # 2. Création de la carte
  carte_HER2 <- ggplot2::ggplot() +
    #fond de carte
    ggplot2::geom_sf(
      data = data_background,
      fill = "grey95",
      color = "grey75",
      linewidth = 0.2
    ) +
    #délimitation des HER2
    ggplot2::geom_sf(
      data = data_HER2,
      ggplot2::aes(fill=.data$NomHER2),
      alpha=0.35
    ) +
    ggplot2::labs(fill = "HER 2")+
    #créer une nouvelle légende utilisant "fill"
    ggnewscale::new_scale_fill() +
    
    #faire apparaître les cours d'eau dont le rang de Strahler est inférieur ou égal à 4
    ggplot2::geom_sf(
      data = data_CE%>% 
        dplyr::filter(.data$CLASSE <= 4), #sélection sur le rang du cours d'eau pour simplifier la carte  
      colour = "steelblue",
      linewidth = 0.5
    ) +
    #contours du département en noir
    ggplot2::geom_sf(
      data = data_departements,
      fill = NA, 
      size = 0.6,
      col = "black"
    ) +
    #ajouter les points des stations, dont le mise en forme dépend du réseau
    ggplot2::geom_sf(
      data = data_carte_region,
      ggplot2::aes(
        shape=.data$reseau, 
        fill=.data$reseau),
      size = 4.5
    ) +
    ggplot2::scale_fill_manual(values = palette_col)+
    ggplot2::scale_shape_manual(
      values = c(
        "RRP" = 21,
        "RCS" = 22,
        "RCS + RRP" = 24
      ))+
    #etiquettes avec le nom des départements
    ggplot2::geom_label(
      data = dept_labels,
      aes(X, Y, label = NOM),
      size = 4,
      color="black",
      fill="white",
      alpha=0.8 #transparence
    )+
    
    #imposer l'emprise de la carte
    ggplot2::coord_sf(
      xlim = c(bbox$xmin - marge_x,
               bbox$xmax + marge_x),
      ylim = c(bbox$ymin - marge_y,
               bbox$ymax + marge_y),
      expand = FALSE
    )+
    #ajouter l'échelle
    ggspatial::annotation_scale(
      location = "br",
      line_width = 0.2,
      height = grid::unit(0.1, "cm"),
      width_hint = 0.15
    )+
    #ajouter le nord
    ggspatial::annotation_north_arrow(
      which_north = "true",
      style = ggspatial::north_arrow_orienteering(),
      width = grid::unit(0.5, "cm"),
      height = grid::unit(0.6, "cm")
    )+
    #Mise en forme générale
    ggplot2::labs(
      x="",
      y="",
      fill="Réseau",
      shape="Réseau")+
    ggplot2::theme(
      legend.title=ggplot2::element_text(size=12, face="bold"),
      legend.text=ggplot2::element_text(size=10),
      legend.background = ggplot2::element_blank(),
      legend.box.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(
        fill = "aliceblue",
        colour = NA
      ),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(0, 0, 0, 0),
      panel.spacing = grid::unit(0, "pt"))
  
  #afficher la carte
  return(carte_HER2)
}