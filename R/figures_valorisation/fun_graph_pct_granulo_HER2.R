graph_granulo_HER2 <- function (data,
                                Nom_HER2){
  
  data_HER2 <- data %>% 
    filter(NomHER2_modif==Nom_HER2)
  
  
  plot <- ggtern(
    data = data,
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
      data = data_HER2 ,
      aes(color = "Données HER 2",
          fill = "Données HER 2"),
      size = 2.5,
      shape = 23
    )+
    scale_color_manual(
      values= c(
        "Données région" = "black",
        "Données HER 2" = "#81C9FA"
      )
    )+
    scale_fill_manual(
      values= c(
        "Données région" = "black",
        "Données HER 2" = "#81C9FA"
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
      tern.axis.arrow.text= element_text(size = 14),
      axis.text= element_text(size=12),
      legend.position = "right",
      legend.title=element_text(size=13),
      legend.text=element_text(size=12),
      plot.margin = margin(0, 0, 0, 0),
      tern.plot.padding = unit(c(0, 0, 0, 0), "mm")
    )
  
  return(plot)
}