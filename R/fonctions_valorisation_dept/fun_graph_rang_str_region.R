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
graph_rang_str_region <- function(data){
  
  graph_sta_strahler <- ggplot2::ggplot(data,
                                        ggplot2::aes(
                                          x = .data$STRA_CORR, 
                                          y=.data$n_station)) +
    #diagramme bâton
    ggplot2::geom_col(
      fill="steelblue", #couleur de remplisage
      color = "black", #couleur des contours
      alpha=0.7)+ #transparence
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
      subtitle="b)",
      x = "Rang de Strahler",
      y = "Nombre de stations"
    )+
    ggplot2::theme(
      plot.subtitle = element_text(size=12, face="bold"),
      axis.title=ggplot2::element_text(size=10, face="bold"),
      axis.text = ggplot2::element_text(size=9))
  
  #retourner le graphique
  return(graph_sta_strahler)
}