#' Fonction permettant de tracer le diagramme bâton présentant le nombre de 
#' stations par rangs de Strahler 
#' @param data table contenant le nombre de station par rang de Strahler
#' @param Nom_HER2 nom de l'HER2 étudié
#' @importFrom rlang .data
#' 
#' @examples
#' \dontrun{
#' graph_sta_strahler <- graph_rang_str_region(data= sta_strahler)
#' }
#' 
graph_rang_str_HER2<- function(data,
                               Nom_HER2){
  
  data_filtre <- data %>% 
    filter(NomHER2_modif== Nom_HER2) %>% 
    distinct()
  
  graph_sta_strahler <- ggplot2::ggplot(data_filtre,
                                        ggplot2::aes(
                                          x = STRA_CORR, 
                                          y= n_station)) +
    #diagramme bâton
    ggplot2::geom_col(
      fill="steelblue", #couleur de remplisage
      color = "black", #couleur des contours
      alpha=0.7)+ #transparence
    ggplot2::scale_y_continuous(
      breaks = seq(
        0,
        max(data_filtre$n_station),
        by = 2
      )
    )+
    
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      x = "Rang de Strahler",
      y = "Nombre de stations"
    )+
    ggplot2::theme(
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text = ggplot2::element_text(size=8))
  
  #retourner le graphique
  return(graph_sta_strahler)
}