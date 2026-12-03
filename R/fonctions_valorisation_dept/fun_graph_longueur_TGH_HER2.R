graph_longueur_TGH<- function(data,
                               Nom_HER2){
  
  data_filtre <- data %>% 
    filter(NomHER2_modif== Nom_HER2) %>% 
    distinct()
  
  graph_longueur_TGH <- ggplot2::ggplot(data_filtre,
                                        ggplot2::aes(
                                          x = longueur)) +
    #diagramme bâton
    geom_histogram(bins = 15,
                   fill="steelblue",
                   color="black") +
    
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      x = "Longueur de l'USRA (m)",
      y = "Nombre de stations"
    )+
    ggplot2::theme(
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text = ggplot2::element_text(size=8))
  
  #retourner le graphique
  return(graph_longueur_TGH)
}