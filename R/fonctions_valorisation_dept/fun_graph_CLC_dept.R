graph_CLC <- function(data){
  
  dept_clc <- data %>% 
    ungroup() %>% 
    group_by(SME_CD_DEPARTEMENT, LABEL2, label2_fr, couleur) %>% 
    summarise(
      surface_totale_ha = round(sum(surface_ha),3),
      .groups = "drop"
    ) %>% 
    mutate(
      pct_surface = 100 * surface_totale_ha / sum(surface_totale_ha)
    ) 
  
  plot <- ggplot(
    dept_clc %>% arrange(pct_surface),
      aes(
        x = pct_surface,
        y = reorder(label2_fr, pct_surface)
      )
    ) +
      geom_col(aes(fill = label2_fr),
               show.legend = FALSE) +
      scale_fill_manual(
        values = setNames(dept_clc$couleur, dept_clc$label2_fr)
      )+
      geom_text(
        aes(label = paste0(round(pct_surface, 1), " %")),
        hjust = -0.1,
        size=3
      )+
      scale_x_continuous(
        expand = expansion(mult = c(0, 0.15))
      )+
      labs(
        x = "Surface (%)",
        y = NULL
      ) +
      theme_bw()+
      theme(
        axis.text=element_text(size=9),
        axis.title= element_text(size=10)
      )
  
  return(plot)
}