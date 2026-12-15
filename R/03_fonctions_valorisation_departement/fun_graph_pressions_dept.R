#' Créer des histogrammes présentant la distribution des indicateurs
#' de pression PRHYMO pour les stations sélectionnées d'un département
#'
#' Les histogrammes permettent de visualiser la répartition des valeurs
#' de chaque indicateur, ainsi que les bornes des classes de pression.
#'
#' @param data : table contenant les indicateurs de pression PRHYMO associés aux stations.
#'

graph_pression_dept <- function(data){
  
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
  
  # Préparer les données des stations sélectionnées du département étudié
  dept_pressions <- data %>% 
    select(
      1:11,
      all_of(var_pression)
    ) %>% 
    distinct() %>% 
    mutate(
      across(
        all_of(var_pression),
        as.numeric
      )
    ) %>% 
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
    left_join(
      dept_pressions %>%
        group_by(metrique_pression) %>%
        summarise(max_obs = max(val_metrique_pression, na.rm = TRUE),
                  min_obs = min(val_metrique_pression, na.rm = TRUE)),
      by = "metrique_pression"
    ) %>%
    filter(
      borne_inf <= max_obs &
        (is.na(borne_sup) | borne_sup >= min_obs)
    )
  
  # Conserver uniquement les classes dont les intervalles
  # recoupent les valeurs observées
  bornes_labels <- bornes_affichees %>%
    mutate(
      x_label = (borne_inf + borne_sup) / 2
    ) %>% 
    group_by(metrique_pression) %>%
    arrange(x_label) %>%
    mutate(
      ecart = x_label - lag(x_label, default = -Inf)
    ) %>%
    filter(ecart > 0.05 * max_obs | row_number() == 1)
  
  # histogrammes de distribution des indicateurs de pression
  histo <-ggplot(dept_pressions,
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
      ncol = 3,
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
        size = 11),
      axis.text=element_text(size=12),
      axis.title=element_text(size=13, face="bold"),
      plot.margin = margin(t = 25))
  
  # retourner le graphique
  return(histo)
}