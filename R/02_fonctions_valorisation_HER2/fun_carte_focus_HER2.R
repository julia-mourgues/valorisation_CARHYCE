#' Fonction permettant de générer une carte présentant la localisation des stations, 
#' en zoomant sur une seule HER2
#' 
#' @param data : table contenant les informations et géométries des stations.
#' @param table_HER2_regroup : couche spatiale contenant les limites des HER2 regroupées.
#' @param nom_HER2 : nom de l'HER2 à cartographier.
creer_carte_HER2_modif <- function(data,
                                   table_HER2_regroup,
                                   nom_HER2){
  
  # Préparation des données de l'HER2 étudiée
  data_HER2 <- data %>% 
    dplyr::select(`Code station`,
                  
                  NomHER2_modif,
                  reseau,
                  geom) %>% 
    dplyr::distinct() %>% 
    filter(NomHER2_modif == nom_HER2) %>% 
    sf::st_as_sf(sf_column_name = "geom") #transformer le tableau en objet sf
  
  #filtrer sur l'HER2 étudié
  HER2_regroup_filtre <- table_HER2_regroup %>% 
    filter(NomHER2_modif== nom_HER2)
  
  #emprise de la carte
  bbox <- sf::st_bbox(HER2_regroup_filtre)
  marge_x <- (bbox$xmax - bbox$xmin) * 0.05
  marge_y <- (bbox$ymax - bbox$ymin) * 0.025
  
  
  #définir les couleurs utilisées pour les points
  palette_col <- stats::setNames(
    c("#2D0084", "#CD6839", "#009E73FF"),
    c("RRP", "RCS", "RCS + RRP")
  )
  
  #définir la position des labels des HER2
  labels_HER2 <- HER2_regroup_filtre %>%
    st_centroid() %>%
    cbind(st_coordinates(.))%>%
    dplyr::mutate(
      Y = dplyr::case_when(
        NomHER2_modif == "MA-nord est" ~ Y - 2500,
        TRUE ~ Y
      )
    )
  
  #objet qui sera utilisé comme fond de carte, zoomé sur l'HER2 étudié
  fond_sat <- maptiles::get_tiles(
    HER2_regroup_filtre,
    provider = "Esri.WorldImagery"
  )
  
  
  # 2. Création de la carte
  carte <- ggplot2::ggplot() +
    # fond satellite complet estompé
    geom_spatraster_rgb(
      data = fond_sat,
      alpha = 0.1
    ) +
    #contours du département en noir
    ggplot2::geom_sf(
      data = dept_normandie,
      fill = NA, 
      size = 0.4,
      col = "black"
    ) +
    #délimitation des HER2
    ggplot2::geom_sf(
      data = HER2_regroup_filtre,
      ggplot2::aes(fill=.data$NomHER2_modif),
      alpha=0.35,
      color="black",
      size=0.8
    ) +
    ggplot2::labs(fill = "HER 2 étudié")+
    #créer une nouvelle légende utilisant "fill"
    ggnewscale::new_scale_fill() +
    
    
    
    #faire apparaître les cours d'eau don le rang de strahler est inférieur ou égal à 4
    ggplot2::geom_sf(
      data = cours_eau%>% 
        dplyr::filter(CLASSE <= 4), #sélection sur le rang du cours d'eau pour simplifier la carte  
      colour = "steelblue",
      linewidth = 0.4
    ) +
    #ajouter les points des stations, dont le mise en forme dépend de la classe IHC
    ggplot2::geom_sf(
      data = data_HER2,
      aes(fill= reseau,
          shape= reseau), #couleur selon valeur IHC
      size = 4.5
    ) +
    ggplot2::scale_fill_manual(values = palette_col)+ #associer la palette de couleurs
    scale_shape_manual(
      values = c(
        "RRP" = 21,
        "RCS" = 22,
        "RCS + RRP" = 24
      ))+
    #etiquettes avec le nom des HER2
    ggplot2::geom_label(
      data = labels_HER2,
      aes(X,
          Y,
          label = NomHER2_modif),
      size = 3,
      color="black",
      fill="white",
      alpha=0.8 #transparence
    )+
    
    #imposer l'emprise de la carte
    coord_sf(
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
    labs(
      x="",
      y="",
      fill="Réseau",
      shape="Réseau")+
    theme_bw()+
    theme(plot.title=ggtext::element_textbox_simple(size=11, 
                                                    face="bold",
                                                    margin=margin(b=5,t=5)),
          plot.caption=ggtext::element_textbox_simple(size=9,
                                                      margin=margin(b=5,t=0)),
          legend.title=element_text(size=11, face="bold"),
          legend.text=element_text(size=10),
          legend.background = element_blank(),
          legend.box.background = element_blank(),
          legend.key = element_blank(),
          plot.caption.position = "panel",
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank())
  
  return(carte)
  
}