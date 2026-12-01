graph_alteration <- function(data, nom_HER2){
  
  var_alteration <- c(
    "hyd_dyn_cl",
    "hyd_qte_cl",
    "hyd_mes_cl",
    "con_lat_cl",
    "con_amp_cl",
    "con_pro_cl",
    "con_sed_cl",
    "mor_pll_cl",
    "mor_riv_cl",
    "mor_ssl_cl"
  )
  
  HER2_alteration<- data %>% 
    filter(NomHER2_modif==nom_HER2) %>% 
    select(
      1:11,
      all_of(var_alteration)
    ) %>% 
    distinct() %>% 
    mutate(
      across(
        all_of(var_alteration),
        ~ factor(
          .x,
          levels = c(
            "Très faible",
            "Faible",
            "Moyenne",
            "Forte",
            "Très forte"
          ),
          ordered = TRUE
        )
      )
    ) %>% 
    pivot_longer(
      cols = all_of(var_alteration),
      values_to= "val_metrique_alteration",
      names_to = "metrique_alteration"
    )
  
  alteration_labels <- c(
    "hyd_dyn_cl" = "Hydrologie-Dynamique",
    "hyd_qte_cl" = "Hydrologie-Quantité",
    "hyd_mes_cl" = "Hydrologie-Connexion aux ME souterraines",
    "con_lat_cl" = "Continuité latérale",
    "con_amp_cl" = "Continuité biologique pour les amphihalins",
    "con_pro_cl" = "Continuité biologique de proximité",
    "con_sed_cl" = "Continuité sédimentaire",
    "mor_pll_cl" = "Morphologie-Variation \nprofondeur et largeur du lit",
    "mor_riv_cl" = "Morphologie structure de la rive",
    "mor_ssl_cl" = "Morphologie-Structure et substrat du lit"
  )
  
  plot <-ggplot(HER2_alteration,
                aes(x = val_metrique_alteration)) +
    geom_bar(
      aes(
        fill=val_metrique_alteration),
      alpha=0.5,
      color="black",
      show.legend = FALSE) +
    scale_fill_manual(
      values=c(
        "Très faible"="darkgreen",
        "Faible" = "#44a611",
        "Moyenne" = "orange",
        "Forte" = "red",
        "Très forte" = "#7F0000"
      )
    )+
    facet_wrap(
      ~ metrique_alteration,
      labeller = labeller(
        metrique_alteration = alteration_labels),
      ncol = 4,
      scales = "free_y")+
    theme_bw()+
    labs(
      x= "Valeur métrique",
      y= "Nombre de stations"
    )+
    theme(
      strip.text = element_text(
        size = 10),
      axis.text.x=element_text(size=11,
                               angle=15),
      axis.title=element_text(size=12, face="bold"))
  
  return(plot)
}