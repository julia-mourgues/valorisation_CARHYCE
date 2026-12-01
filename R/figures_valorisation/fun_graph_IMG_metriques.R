graph_IMG_metriques <- function(data_long,
                                nom_HER2,
                                data_prediction_armoricain,
                                data_prediction_TC){
  
  data_filtre <- data_long %>% 
    mutate(
      type_station = factor(
        ifelse(
          Station_ref_lib == "ref_modele",
          "Référence",
          "Non référence"
        ),
        levels = c("Non référence", "Référence")
      )
    ) %>% 
    filter(NomHER2_modif == nom_HER2) 

  modele_used <-data_filtre %>% 
    select(`Modèle référence IMG`) %>% 
    distinct() %>% 
    pull()
  
  #initialiser le graph
  graphique <- ggplot()
  
  if("TABLES CALCAIRES" %in% modele_used){
    
    graphique <- graphique +
      geom_line(
        data = data_prediction_TC,
        aes(x = x, 
            y = y,
            colour = "TABLES CALCAIRES"),
        linewidth = 1,
        alpha=0.5
      )
  }
  
  if("ARMORICAIN" %in% modele_used){
    
    graphique <- graphique +
      geom_line(
        data = data_prediction_armoricain,
        aes(x = x, 
            y = y,
            colour = "ARMORICAIN"),
        linewidth = 1,
        alpha=0.5
      )
  }
  
  
  graphique <- graphique+
    scale_colour_manual(
      name = "Tendance de l'HER 1",
      values = c(
        "ARMORICAIN" = "#5C3A28",
        "TABLES CALCAIRES" = "steelblue"
      )
    ) +
    # stations non référence
    geom_point(
      data = data_filtre %>%
        filter(
          Station_ref_lib == "non_ref_modele"
        ),
      aes(
        x = `Surface BV (km2)`,
        y = valeur_parametre,
        fill = `Modèle référence IMG`,
        shape = SME_CD_DEPARTEMENT,
        alpha = type_station
      ),
      colour = "black",
      stroke = 0.3,
      size = 3
    ) +
    
    # stations référence
    geom_point(
      data = data_filtre %>%
        filter(
          Station_ref_lib == "ref_modele"
        ),
      aes(
        x = `Surface BV (km2)`,
        y = valeur_parametre,
        fill = `Modèle référence IMG`,
        shape = SME_CD_DEPARTEMENT,
        alpha = type_station
      ),
      colour = "black",
      size = 3,
      stroke = 1
    )+
    scale_fill_manual(
      values= c(
        "ARMORICAIN" = "#c57d56",
        "TABLES CALCAIRES" = "#8CC3E8"
      )
    )+
    scale_shape_manual(
      values= c(21, 22, 24, 25)
    )+
    scale_alpha_manual(
      name = "Type de station",
      values = c(
        "Non référence" = 1,
        "Référence" = 1
      ),
      limits = c(
        "Non référence",
        "Référence"
      ),
      drop = FALSE
    )+
    ggplot2::guides(
      shape = ggplot2::guide_legend(order = 1,
                                    override.aes = list(
                                      stroke = 0.6
                                    )),
      alpha = guide_legend(
        order = 2,
        override.aes = list(
          shape = 21,
          fill = "white",
          colour = "black",
          size = 4,
          stroke = c(0.3, 1)
        )
      ),
      fill = ggplot2::guide_legend(
        order=3,
        override.aes = list(
          shape = 21,
          colour = "black",
          size = 4.5,
          stroke = 0
        )),
      colour = ggplot2::guide_legend(order = 4),
      linewidth = ggplot2::guide_legend(order = 5)
    )+
    facet_wrap(~parametre,
               ncol=3,
               scales="free_y") +
    
    
    scale_x_log10() +
    scale_y_log10()+
    theme_bw()+
    labs(
      x= "Surface bassin versant (km²)",
      y= "Valeur métrique",
      fill = "Modèle de référence utilisé",
      shape= "Département"
    )+
    theme(
      axis.title= ggplot2::element_text(size=11, face="bold"),
      axis.text= ggplot2::element_text(size=10),
      strip.text=ggtext::element_textbox_simple(size=9,
                                                margin=margin(t=8,b=8, r=2, l=2)),
      legend.text=element_text(size=11),
      legend.title=element_text(size=12),
      legend.position="right",
      legend.title.position="top",
      strip.text.x = element_text(size=11)
    )
  
  return(graphique)
  
}
