graph_metriques_Rip <- function(data_long,
                                 nom_HER2,
                                 bornes_indice){
  
  source(here::here("R/figures_valorisation","001_bornes_et_palettes.R"))
  
  rip_labels <- c(
    "Score ripisylve",
    "Tx vnat"  = "Taux de végétation naturelle"
  )
  
  data_filtre <- data_long %>%
    filter(NomHER2_modif == nom_HER2) %>%
    distinct()
    
  data_stat <- data_filtre %>%
    group_by(
      metrique_rip
    ) %>%
    mutate(ymax= max(valeur_metrique_rip, na.rm = TRUE)) %>% 
    ungroup() %>%
    group_by(
      metrique_rip,
      Station_ref_lib,
      ymax
    ) %>%
    summarise(
      n_value = sum(!is.na(valeur_metrique_rip)),
      .groups = "drop"
    ) %>%
    mutate(
      y_text = ymax * 1.2
    )
  
  
    plot <- ggplot() +
      theme_bw() +
      geom_hline(
        data = bornes_indice,
        aes(
          yintercept = borne_inf,
          colour = classe_libelle
        ),
        linewidth = 0.6,
        show.legend = FALSE
      ) +
      
      geom_text(
        data = bornes_indice,
        aes(
          x = Inf,
          y = borne_inf,
          label = classe_libelle
        ),
        hjust = 1.5,
        vjust = -0.2,
        size = 3,
        show.legend = FALSE
      ) +
      
      scale_colour_manual(
        values = stats::setNames(
          bornes_indice$couleurs,
          bornes_indice$classe_libelle
        )
      ) +
      
      geom_text(
        data = data_stat,
        aes(
          x = Station_ref_lib,
          y = y_text,
          label = paste0("n = ", n_value)
        ),
        size = 4,
        show.legend = FALSE
      ) +
      
      geom_jitter(
        data = data_filtre,
        aes(
          x = Station_ref_lib,
          y = valeur_metrique_rip,
          fill=`Modèle référence IMG`
        ),
        size=3,
        shape=21,
        width=0.1,
        height=0.1,
        alpha = 0.7,
        colour = "black"
      ) +
      scale_fill_manual(
        values = c(
          "ARMORICAIN" = "#c57d56",
          "TABLES CALCAIRES" = "#8CC3E8"
        )
      )+
      scale_y_continuous(
        expand = expansion(mult = c(0.05, 0.10))
      ) +
      
      facet_wrap(
        ~metrique_rip,
        labeller = labeller(
          metrique_rip = rip_labels
        ),
        ncol = 3,
        scales = "free_y"
      ) +
      
      labs(
        x = nom_HER2,
        y = "Valeur métrique"
      ) +
      
      theme(
        plot.title = element_text(
          size = 14,
          face = "bold"
        ),
        plot.margin = margin(
          5.5, 72, 5.5, 5.5
        ),
        axis.title = element_text(
          size = 12,
          face = "bold"
        ),
        axis.text.x = ggtext::element_markdown(
          size = 11
        ),
        axis.text.y = element_text(
          size = 11
        ),
        legend.position = "right",
        strip.text.x = element_text(
          size = 11
        ),
        legend.title=element_text(size=12),
        legend.text=element_text(size=11)
      )
    
    return(plot)

}