#' Créer des histogrammes présentant la distribution des indicateurs
#' de pression PRHYMO pour les stations sélectionnées d'une HER2.
#'
#' Les histogrammes permettent de visualiser la répartition des valeurs
#' de chaque indicateur, ainsi que les bornes des classes de pression.
#'
#' @param data : table contenant les indicateurs de pression PRHYMO associés aux stations.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param obj_sta : vecteur contenant les codes des stations à représenter.
#'

graph_pression_HER2 <- function(data,
                           nom_HER2,
                           obj_sta){
  
  # Définir les indicateurs de pression PRHYMO à représenter
  var_pression <- c(
    "agribv_v",
    "dobs2_v",
    "haies_v",
    "imper_v",
    "obsmax2_v",
    "rectitud_v",
    "sensisol_v",
    "txamg_v",
    "veget10_v",
    "veget60_v"
  )
  
  # Préparer les données des stations sélectionnées dans l'HER2 étudiée
  HER2_pressions <- data %>% 
    filter(NomHER2_modif==nom_HER2,
           Code_station_SANDRE %in% obj_sta) %>%  
    
    # Conserver les 11 premières colonnes et les indicateurs de pression
    select(
      1:11,
      all_of(var_pression)
    ) %>% 
    distinct() %>% 
    # Convertir les indicateurs de pression au format numérique
    mutate(
      across(
        all_of(var_pression),
        as.numeric
      )
    ) %>% 
    #  Passer les données au format long pour faciliter leur représentation
    pivot_longer(
      cols = all_of(var_pression),
      values_to= "val_metrique_pression",
      names_to = "metrique_pression"
    ) 
  
  # Associer un libellé explicite à chaque indicateur de pression
  # pour l'affichage des titres des histogrammes
  pression_labels <- c(
    "agribv_v"  = "Taux agriculture intensive BV (%)",
    "dobs2_v"  = "Densité d'obstacle autour de l'USRA (km-1)",
    "haies_v" = "Densité de haies dans le BV (km/km²)",
    "imper_v"  = "Taux d'imperméabilisation du BV (%)",
    "obsmax2_v"  = "Hauteur max obstacles autour USRA (m)",
    "rectitud_v" = "Rectitude du tracé en plan du CE (%)",
    "sensisol_v" = "Sensibilité des sols à l'érosion",
    "txamg_v"="Taux d'aménagement à \ncôté du lit mineur (%)",
    "veget10_v"= "Taux de boisement à 10 m (%)",
    "veget60_v"= "Taux de boisement à 60 m (%)"
  )
  
  # Sélectionner les bornes des classes de pression comprises
  # dans l'étendue des valeurs observées pour chaque indicateur
  bornes_affichees <- bornes_pressions_PRHYMO %>%
    
    # Associer à chaque indicateur ses valeurs minimale et maximale observées
    left_join(
      HER2_pressions %>%
        group_by(metrique_pression) %>%
        summarise(max_obs = max(val_metrique_pression, na.rm = TRUE),
                  min_obs = min(val_metrique_pression, na.rm = TRUE)),
      by = "metrique_pression"
    ) %>%
    
    # Conserver uniquement les classes dont les intervalles
    # recoupent les valeurs observées
    filter(
      borne_inf <= max_obs &
        (is.na(borne_sup) | borne_sup >= min_obs)
    )
  
  # Préparer le positionnement des libellés des classes de pression
  bornes_labels <- bornes_affichees %>%
    
    # Calculer la position centrale de chaque intervalle de classe
    mutate(
      x_label = (borne_inf + borne_sup) / 2
    ) %>% 
    # Regrouper les données par indicateur de pression
    group_by(metrique_pression) %>%
    
    # Ordonner les étiquettes selon leur position horizontale
    arrange(x_label) %>%
    
    # Calculer la distance entre deux étiquettes successives
    mutate(
      ecart = x_label - lag(x_label, default = -Inf)
    ) %>%
    
    # Limiter le chevauchement des étiquettes en conservant celles
    # suffisamment espacées (plus de 5 % du maximum observé)
    # ainsi que la première étiquette
    filter(ecart > 0.05 * max_obs | row_number() == 1)
  
  # histogrammes de distribution des indicateurs de pression
  histo <-ggplot(HER2_pressions,
                 aes(x = val_metrique_pression)) +
    
    # Ajouter les lignes verticales matérialisant les bornes des classes
    geom_vline(
      data = bornes_affichees,
      aes(
        xintercept = borne_inf
      ),
      color="brown",
      linewidth = 0.6,
      show.legend = FALSE,
      inherit.aes = FALSE
    ) +
    # Afficher les libellés des classes de pression
    # en haut de chaque histogramme
    geom_text(
      data = bornes_labels,
      aes(
        x = x_label,
        label = classe
      ),
      y = Inf,
      vjust = 1.5,
      hjust=0.5,
      size = 3.8,
      show.legend = FALSE,
      inherit.aes = FALSE
    ) +
    
    # Représenter la distribution des valeurs à l'aide de 15 classes
    geom_histogram(bins = 15,
                   fill="steelblue",
                   color="black") +
    
    # Ajouter une marge supérieure à l'axe vertical
    # pour faciliter l'affichage des libellés
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.3))
    )+
    
    # Créer un histogramme par indicateur de pression
    # avec des échelles indépendantes
    facet_wrap(
      ~ metrique_pression,
      labeller = labeller(
        metrique_pression = pression_labels),
      ncol = 4,
      scales = "free")+
    
    # Apparence du graphique
    theme_bw()+
    labs(
      x= "Valeur métrique",
      y= "Nombre de stations"
    )+
    coord_cartesian(clip = "off")+
    theme(
      strip.text = element_text(
        size = 10),
      axis.text=element_text(size=11),
      axis.title=element_text(size=12, face="bold"),
      plot.margin = margin(t = 25))
  
  # retourner le graphique
  return(histo)
}