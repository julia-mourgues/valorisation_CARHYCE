graph_params_hydromorpho <- function(data){
  
  var_hydromorpho <- c(
    "Score ripisylve",
    "Pente ligne d'eau (‰)",
    "Rapport largeur/Profondeur Qb",
    "Débit plein bord (m3/s)",
    "Coefficient de sinuosité",
    "Puissance spécifique Qb (w/m2)"
  )
  
  dept_hydromorpho <- data %>% 
    select(
      1:11,
      all_of(var_hydromorpho)
    ) %>% 
    distinct() %>% 
    mutate(
      across(
        all_of(var_hydromorpho),
        as.numeric
      )
    ) %>% 
    pivot_longer(
      cols = all_of(var_hydromorpho),
      values_to= "val_metrique_hydromorpho",
      names_to = "metrique_hydromorpho"
    ) 
  
  bornes_affichees <- bornes_params_hydromorpho %>%
    left_join(
      dept_hydromorpho %>%
        group_by(metrique_hydromorpho) %>%
        summarise(max_obs = max(val_metrique_hydromorpho, na.rm = TRUE),
                  min_obs = min(val_metrique_hydromorpho, na.rm = TRUE)),
      by = "metrique_hydromorpho"
    ) %>%
    filter(
      borne_inf <= max_obs &
        (is.na(borne_sup) | borne_sup >= min_obs)
    )
  
  histo <-ggplot(dept_hydromorpho,
                 aes(x = val_metrique_hydromorpho)) +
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
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.3))
    )+
    facet_wrap(
      ~ metrique_hydromorpho,
      ncol = 2,
      scales = "free")+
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
  
  return(histo)
}