graph_metriques_Dfor <- function(data_long,
                                 nom_HER2,
                                 bornes_indice){
  
  source(here::here("R/figures_valorisation","001_bornes_et_palettes.R"))
  
  dfor_labels <- c(
    "Dfor"    = "Diversité des formes",
    "Nb alt"  = "Nombre d'alternances de faciès",
    "Nb s/m"  = "Nombre de couples seuil-mouille",
    "Sub rel" = "Submergence relative",
    "Tx rap"  = "Taux de rapides",
    "Tx chu"  = "Taux de chutes"
  )
  
  data_filtre <- data_long %>%
    filter(NomHER2_modif == nom_HER2) %>%
    distinct()
  
  creer_graph <- function(data_cas,
                          metriques_selection,
                          titre){
    
    data_filtre_graph <- data_cas %>%
      filter(metriques_Dfor %in% metriques_selection)
    
    if (nrow(data_filtre_graph) == 0) {
      return(NULL)
    }
    
    data_stat <- data_filtre_graph %>%
      group_by(
        metriques_Dfor
      ) %>%
      mutate(ymax= max(valeurs_metriques_Dfor, na.rm = TRUE)) %>% 
      ungroup() %>%
      group_by(
        metriques_Dfor,
        Station_ref_lib,
        ymax
      ) %>%
      summarise(
        n_value = sum(!is.na(valeurs_metriques_Dfor)),
        .groups = "drop"
      ) %>%
      mutate(
        y_text = ymax * 1.5
      )
    
    bornes_filtre <- bornes_indice %>%
      filter(
        metriques_Dfor %in% metriques_selection
      )
    
    ggplot() +
      theme_bw() +
      
      geom_hline(
        data = bornes_filtre,
        aes(
          yintercept = borne_inf,
          colour = classe_libelle
        ),
        linewidth = 0.6,
        show.legend = FALSE
      ) +
      
      geom_text(
        data = bornes_filtre,
        aes(
          x = Inf,
          y = borne_inf,
          label = classe_libelle
        ),
        hjust = 1.5,
        vjust = -0.5,
        size = 3.5,
        show.legend = FALSE
      ) +
      
      scale_colour_manual(
        values = stats::setNames(
          bornes_filtre$couleurs,
          bornes_filtre$classe_libelle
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
      ggplot2::geom_jitter(data= data_filtre_graph ,              
                           ggplot2::aes(
                             x=Station_ref_lib,
                             y=valeurs_metriques_Dfor,
                             fill=`Modèle référence IMG`),              
                           width = 0.2, 
                           height = 0,
                           color="black",              
                           shape=21,              
                           size=3)+
      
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
        ~metriques_Dfor,
        labeller = labeller(
          metriques_Dfor = dfor_labels
        ),
        ncol = 3,
        scales = "free_y"
      ) +
      
      labs(
        title= titre,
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
  }
  
  graphes <- list()
  
  graphes[["cas1"]] <- creer_graph(
    data_cas = data_filtre %>% 
      filter(condition_pente == "Cas 1"),
    metriques_selection = c("Nb alt", "Nb s/m"),
    titre = "Pente < 0,02 m/m"
  )
  
  graphes[["cas2"]] <- creer_graph(
    data_cas = data_filtre %>% filter(condition_pente == "Cas 2"),
    metriques_selection = c("Sub rel", "Tx rap"),
    titre = "0.02 m/m <= Pente < 0,05 m/m"
  )
  
  graphes[["cas3"]] <- creer_graph(
    data_cas = data_filtre %>% filter(condition_pente == "Cas 3"),
    metriques_selection = c("Sub rel", "Tx chu"),
    titre = "0.05 m/m <= Pente"
  )
  
  graphes <- graphes[!vapply(graphes, is.null, logical(1))]
  
  if (length(graphes) == 0) {
    return(NULL)
  }
  
  if (length(graphes) == 1) {
    return(graphes[[1]])
  }
  
  patchwork::wrap_plots(
    graphes,
    ncol = 1
  )
}