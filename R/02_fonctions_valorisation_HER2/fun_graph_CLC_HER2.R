#' Créer un diagramme en barres horizontales présentant la répartition
#' des classes d'occupation du sol Corine Land Cover (CLC) de niveau 2
#' autour des stations CARHYCE sélectionnées dans une HER2.
#
#' Les surfaces sont cumulées par classe d'occupation du sol, puis
#' converties en pourcentages de la surface totale étudiée.
#'
#' @param data : table contenant les surfaces des classes CLC associées aux stations.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param obj_sta : vecteur contenant les codes des stations à représenter.
#

graph_CLC <- function(data,
                      nom_HER2,
                      obj_sta){
  
  # Sélectionner les données des stations appartenant à l'HER2 étudiée
  # et présentes dans le vecteur des stations à représenter
  HER2_clc <- data %>% 
    filter(NomHER2_modif==nom_HER2,
           Code_station_SANDRE %in% obj_sta) %>% 
    ungroup() %>% 
    group_by(NomHER2_modif, LABEL2, label2_fr, couleur) %>% 
    
    # Calculer la surface totale de chaque classe CLC en hectares
    summarise(
      surface_totale_ha = round(sum(surface_ha),3),
      .groups = "drop"
    ) %>% 
    
    # Calculer la proportion de chaque classe CLC
    # par rapport à la surface totale étudiée
    mutate(
      pct_surface = 100 * surface_totale_ha / sum(surface_totale_ha)
    ) 
  
  # Créer un diagramme en barres horizontales représentant
  # les proportions des différentes classes d'occupation du sol
  plot <- ggplot(
      HER2_clc %>% 
        # Trier les classes selon leur proportion de surface
        arrange(pct_surface),
      aes(
        x = pct_surface,
        y = reorder(label2_fr, pct_surface)
      )
    ) +
    # Représenter les proportions sous forme de barres horizontales
    # avec une couleur propre à chaque classe CLC
      geom_col(aes(fill = label2_fr),
               show.legend = FALSE) +
    
    # Associer à chaque classe CLC sa couleur prédéfinie
      scale_fill_manual(
        values = setNames(HER2_clc$couleur, HER2_clc$label2_fr)
      )+
    
    # Afficher le pourcentage de surface à l'extrémité de chaque barre
      geom_text(
        aes(label = paste0(round(pct_surface, 1), " %")),
        hjust = -0.1,
        size=3
      )+
    
    # Ajouter une marge de 15 % à droite de l'axe horizontal
    # pour permettre l'affichage des pourcentages
      scale_x_continuous(
        expand = expansion(mult = c(0, 0.15))
      )+
    
    # Apparence du graphique
      labs(
        x = "Surface (%)",
        y = NULL
      ) +
      theme_bw()+
      theme(
        axis.text=element_text(size=9),
        axis.title= element_text(size=10)
      )
  
  # Retourner le graphique
  return(plot)
}