#' Fonction permettant de créer une carte de la Normandie sur laquelle figurent 
#' les stations étudiées et leur note (IHC ou IMG selon l'indice choisi)
#' @param data_valo : table contenant les valeurs d'indices et la localisation des stations
#' @param var_indice : indice étudié
#' @param var_classe_indice : variable contenant les classes de notes d'écart aux références
#' @param lib_classe : texte utilisé pour la légende
#' @param data_departement couche sf contenant les départements
#' @importFrom rlang .data
#' @importFrom magrittr  %>%  
#' 
#' @examples 
#' \dontrun{
#' carte_IHC <- creer_carte_indice(data_valo = valo_last_ope_clean_IHC,
#'        var_indice= "IHC",
#'        var_classe_indice= "Classe IHC",
#'        lib_classe= "Classe d'écart IHC")
#'        }

creer_carte_indice_dept <- function(data_valo,
                            var_indice,
                            var_classe_indice,
                            lib_classe,
                            data_departement,
                            cd_dept){
  
  #arrangement des données
  data_carte <- data_valo %>% 
    dplyr::select(
      `Identifiant opération`,
      `Localisation station de mesure`,
      `Code station`,
      `Code du point de prélèvement`,
      `Date réalisation`,
      tidyselect::all_of(var_indice),
      tidyselect::all_of(var_classe_indice),
      SME_CD_DEPARTEMENT,
      Libelle_departement,
      reseau,
      geom
    ) %>%
    #transformer la variable `Classe IHC` en facteur et ordonner les niveaux
    dplyr::mutate(!!var_classe_indice := factor(
      .data[[var_classe_indice]],
      levels = c("tres faible", "faible", "moyen", "fort", "tres fort")
    ),
    annee = year(`Date réalisation`),
    etiquettes = paste0(`Localisation station de mesure`, " (", annee, ")")) %>% 
    #transformer la table en objet sf()
    sf::st_as_sf(sf_column_name = "geom")
  
  #définir les couleurs associées aux classes d'IHC
  palette_col<- stats::setNames(
    c("darkgreen", "green", "orange", "red", "darkred"),
    c("tres faible", "faible", "moyen", "fort", "tres fort")
  )
  
  #1 Préparation des données

  #modifier la position des étiquettes "Manche" et "Calvados" pour ne pas masquer 
  #les stations
  
  stations_labels <- data_carte %>%
    cbind(sf::st_coordinates(.))
  
  data_departement <- data_departement %>% 
    filter(INSEE_DEP==cd_dept)
  
  #objet qui sera utilisé comme fond de carte, zoomé sur le dept étudié
  fond_sat <- maptiles::get_tiles(
    data_departement,
    provider = "Esri.WorldImagery",
    crop = FALSE,
    zoom = 10
  )
  
  #objet permettant de masquer ce qui est en dehors du département
  fond_sat_mask <- terra::mask(
    fond_sat,
    terra::vect(data_departement)
  )
  
  #définir l'emprise de la carte
  bbox <- sf::st_bbox(data_departement)
  
  marge_x <- (bbox$xmax - bbox$xmin) * 0.03
  marge_y <- (bbox$ymax - bbox$ymin) * 0.03
  
  
  # 2. Création de la carte
  carte <- ggplot2::ggplot() +
    # fond satellite complet estompé
    tidyterra::geom_spatraster_rgb(
      data = fond_sat,
      alpha = 0.2
    ) +
    
    # fond satellite du département
    tidyterra::geom_spatraster_rgb(
      data = fond_sat_mask,
      alpha = 0.5
    ) +
    
    #contours du département en noir
    ggplot2::geom_sf(
      data = data_departement,
      fill = NA, 
      size = 0.6,
      col = "black"
    ) +
    
    #faire apparaître les cours d'eau dont le rang de strahler est inférieur ou égal à 4
    ggplot2::geom_sf(
      data = cours_eau%>% 
        dplyr::filter(CLASSE <= 4), #sélection sur le rang du cours d'eau pour simplifier la carte  
      colour = "lightblue",
      linewidth = 0.5
    ) +
    #ajouter les points des stations, dont le mise en forme dépend de la classe IHC
    ggplot2::geom_sf(
      data = data_carte,
      ggplot2::aes(fill= .data[[var_classe_indice]], #couleur selon valeur IHC
          shape= reseau), #forme selon le réseau de suivi
      size = 4
    ) +
    ggplot2::scale_fill_manual(values = palette_col,
                               na.value = "grey50",
                               drop=TRUE)+ #associer la palette de couleurs
    ggplot2::scale_shape_manual(
      values = c(
        "RRP" = 21,
        "RCS" = 22,
        "RCS + RRP" = 24
      ))+
    #guide pour organiser les deux niveaux de la légende
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        override.aes = list(
          shape = 21,
          colour = "black",
          size = 6
        )),
      shape = ggplot2::guide_legend(order = 2)
    )+
    #ajouter le label des stations
    ggrepel::geom_label_repel(
      data = stations_labels,
      aes(
        X,
        Y,
        label = stringr::str_wrap(etiquettes, 
                                  width = 34) #permet de maîtriser les retours à la ligne
      ),
      size = 1.5,
      color = "black",
      fill = scales::alpha("white", 0.7), #fond blanc dans les étiquettes
      label.size = 0.5,
      box.padding = 0.3,
      point.padding = 0.3,
      force=10,
      min.segment.length = 0,
      segment.color = "black",
      segment.size = 0.4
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
    ggplot2::labs(
      x="",
      y="",
      fill= lib_classe,
      shape="Réseau")+
    ggplot2::theme_bw()+
    ggplot2::theme(
      legend.title=ggplot2::element_text(size=9, face="bold"),
      legend.text=ggplot2::element_text(size=8),
      legend.background = ggplot2::element_blank(),
      legend.box.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      plot.caption.position = "panel",
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(0, 0, 0, 0),
      panel.spacing = grid::unit(0, "pt"))
  
  return(carte)
}