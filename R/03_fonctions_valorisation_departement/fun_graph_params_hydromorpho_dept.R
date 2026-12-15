#' Créer des histogrammes présentant la distribution de six paramètres
#' hydromorphologiques des stations CARHYCE.
#'
#' Les graphiques permettent de visualiser la répartition des valeurs
#' observées ainsi que les bornes des classes définies pour certains paramètres.
#'
#' Argument :
#' @param data : table contenant les paramètres hydromorphologiques des stations.
#' 
graph_params_hydromorpho <- function(data){
  
  # Définir les six paramètres hydromorphologiques à représenter
  var_hydromorpho <- c(
    "Score ripisylve",
    "Pente ligne d'eau (‰)",
    "Rapport largeur/Profondeur Qb",
    "Débit plein bord (m3/s)",
    "Coefficient de sinuosité",
    "Puissance spécifique Qb (w/m2)"
  )
  
  # Préparer les données nécessaires à la création des histogrammes
  dept_hydromorpho <- data %>% 
    select(
      1:11,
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
    # Passer les données au format long afin de représenter
    # les différents paramètres dans un même graphique
    pivot_longer(
      cols = all_of(var_hydromorpho),
      values_to= "val_metrique_hydromorpho",
      names_to = "metrique_hydromorpho"
    ) 
  
  # Sélectionner les classes dont les intervalles recoupent
  # les valeurs observées pour chaque paramètre hydromorphologique
  bornes_affichees <- bornes_params_hydromorpho %>%
    
    # Associer à chaque paramètre ses valeurs minimale et maximale observées
    left_join(
      dept_hydromorpho %>%
        group_by(metrique_hydromorpho) %>%
        summarise(max_obs = max(val_metrique_hydromorpho, na.rm = TRUE),
                  min_obs = min(val_metrique_hydromorpho, na.rm = TRUE)),
      by = "metrique_hydromorpho"
    ) %>%
    # Conserver uniquement les classes dont les bornes
    # correspondent à l'étendue des valeurs observées
    filter(
      borne_inf <= max_obs &
        (is.na(borne_sup) | borne_sup >= min_obs)
    )
  
  
  # Créer les histogrammes des paramètres hydromorphologiques
  histo <-ggplot(dept_hydromorpho,
                 aes(x = val_metrique_hydromorpho)) +
    # Ajouter les lignes verticales matérialisant les bornes des classes
    geom_vline(
      data = bornes_params_hydromorpho,
      aes(
        xintercept = borne_inf
      ),
      color="brown",
      linewidth = 0.6,
      show.legend = FALSE,
      inherit.aes = FALSE
    ) +
    
    # Afficher les libellés des classes à proximité des bornes
    # correspondant aux valeurs observées
    geom_text(
      data = bornes_affichees,
      aes(
        x = borne_inf,
        label = classe
      ),
      y = Inf,
      
      vjust = 1.5,
      hjust=-0.1,
      size = 4,
      show.legend = FALSE,
      inherit.aes = FALSE
    ) +
    geom_histogram(bins = 15,
                   fill="steelblue",
                   color="black") +
    
    # Ajouter une marge supérieure à l'axe vertical
    # pour faciliter l'affichage des libellés
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.3))
    )+
    
    # Créer un histogramme par paramètre hydromorphologique
    # avec des échelles indépendantes pour chaque panneau
    facet_wrap(
      ~ metrique_hydromorpho,
      ncol = 2,
      scales = "free")+
    
    # Apparence
    theme_bw()+
    labs(
      x= "Valeur métrique",
      y= "Nombre de stations"
    )+
    coord_cartesian(clip = "off")+
    theme(
      strip.text = element_text(
        size = 13,
        face="bold"),
      axis.text=element_text(size=13),
      axis.title=element_text(size=14, face="bold"))
  
  # retourner le graphique
  return(histo)
}