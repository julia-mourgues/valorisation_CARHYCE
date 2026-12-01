graph_pression <- function(data,
                           nom_HER2){
  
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
  
  HER2_pressions <- data %>% 
    filter(NomHER2_modif==nom_HER2) %>% 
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
  
  pression_labels <- c(
    "agribv_v"  = "Taux agriculture intensive BV (%)",
    "dobs2_v"  = "Densité d'obstacle autour de l'USRA (km-1)",
    "haies_v" = "Densité de haies dans le BV (km/km²)",
    "imper_v"  = "Taux d'imperméabilisation du BV (%)",
    "obsmax2_v"  = "Hauteur max obstacles autour USRA (m)",
    "rectitud_v" = "Rectitude du tracé en plan du CE (%)",
    "sensisol_v" = "Sensibilité des sols à l'érosion",
    "txamg_v"="Taux d'amménagement à \ncoté du lit mineur (%)",
    "veget10_v"= "Taux de boisement à 10 m (%)",
    "veget60_v"= "Taux de boisement à 60 m (%)"
  )
  
  bornes_affichees <- bornes_pressions_PRHYMO %>%
    left_join(
      HER2_pressions %>%
        group_by(metrique_pression) %>%
        summarise(max_obs = max(val_metrique_pression, na.rm = TRUE),
                  min_obs = min(val_metrique_pression, na.rm = TRUE)),
      by = "metrique_pression"
    ) %>%
    filter(
      borne_inf <= max_obs &
        (is.na(borne_sup) | borne_sup >= min_obs)
    )
  
  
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
  
  histo <-ggplot(HER2_pressions,
                 aes(x = val_metrique_pression)) +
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
    
    geom_text(
      data = bornes_labels,
      aes(
        x = x_label,
        label = classe
      ),
      y = Inf,
 
      vjust = 1,
      hjust=0.5,
      size = 3,
      show.legend = FALSE,
      inherit.aes = FALSE
    ) +
    
    geom_histogram(bins = 15,
                   fill="steelblue",
                   color="black") +
    facet_wrap(
      ~ metrique_pression,
      labeller = labeller(
        metrique_pression = pression_labels),
      ncol = 4,
      scales = "free")+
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
  
  return(histo)
}