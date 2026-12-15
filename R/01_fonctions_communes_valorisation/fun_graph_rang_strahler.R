#' Fonction permettant de tracer le diagramme bâton présentant le nombre de 
#' stations par rangs de Strahler 
#' @param data table contenant le nombre de station par rang de Strahler
#' @importFrom rlang .data
#' 
#' @examples
#' \dontrun{
#' graph_sta_strahler <- graph_rang_str_region(data= sta_strahler)
#' }
#' 
graph_rang_str <- function(data){
  
  # Créer un diagramme en bâtons représentant le nombre de stations
  # pour chaque rang de Strahler
  graph_sta_strahler <- ggplot2::ggplot(data,
                                        ggplot2::aes(
                                          x = .data$STRA_CORR, 
                                          y=.data$n_station)) +
    # définir l'apparence des bâtons
    ggplot2::geom_col(
      fill="steelblue", #couleur de remplisage
      color = "black", #couleur des contours
      alpha=0.7)+ #transparence
    
    # Définir l'intervalle de graduation de l'axe y
    ggplot2::scale_y_continuous(
      breaks = seq(
        0,
        max(data$n_station),
        by = 2
      )
    )+
    
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      x = "Rang de Strahler",
      y = "Nombre de stations"
    )+
    #personnaliser l'apparence du texte
    ggplot2::theme(
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text = ggplot2::element_text(size=8))
  
  #retourner le graphique
  return(graph_sta_strahler)
}

