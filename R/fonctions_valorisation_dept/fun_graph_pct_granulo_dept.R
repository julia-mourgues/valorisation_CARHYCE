graph_granulo_dept <- function (data_region,
                                cd_dept){
  
  data_dept <- data_region %>% 
    filter(SME_CD_DEPARTEMENT==cd_dept)
  
  
  plot <- ggtern(
    data = data_region,
      aes(
        x = `% fines`,
        y = `% blocs-rochers`,
        z = `% graviers-cailloux`
      )
    ) +
    #points de toute la région
    geom_point(
      aes(color = "Données région",
          fill = "Données région"),
      size = 5,
      stroke = 0.7,
      shape = 21,
      alpha=0.5
    ) +
    #points de l'HER2 étudié
    geom_point(
      data = data_dept ,
      aes(color = "Données département",
          fill = "Données département"),
      size = 2.5,
      shape = 23
    )+
    scale_color_manual(
      values= c(
        "Données région" = "black",
        "Données département" = "#81C9FA"
      )
    )+
    scale_fill_manual(
      values= c(
        "Données région" = "black",
        "Données département" = "#81C9FA"
      )
    )+
    labs(
      color= "Données représentées",
      fill= "Données représentées",
      Tarrow="% blocs-rochers (> 128 mm)", #sommet
      Larrow="% fines (< 2 mm)",#coin bas à gauche
      Rarrow="% graviers-cailloux (2 - 128 mm)"  #coin bas à droite
    )+
    theme_bw() +
    theme_arrowlong()+ #ajouter des fleches le long des axes
    theme_nomask()+
    tern_clockwise()+ #dans le sens horraire
    theme_notitles()+ #enlever les titres aux sommets
    theme(
      tern.axis.arrow.text= element_text(size = 15),
      axis.text= element_text(size=14),
      legend.position = "right",
      legend.title=element_text(size=14),
      legend.text=element_text(size=13),
      plot.margin = margin(0, 0, 0, 0),
      tern.plot.padding = unit(c(0, 0, 0, 0), "mm")
    )
  
  return(plot)
}