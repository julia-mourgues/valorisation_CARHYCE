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
                                          x = .data$GIGE_Sthr, 
                                          y=.data$n_station)) +
    #diagramme bâton
    ggplot2::geom_col(
      fill="steelblue", #couleur de remplisage
      color = "black", #couleur des contours
      alpha=0.7)+ #transparence
    
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      x = "Rang de Strahler",
      y = "Nombre de stations"
    )+
    ggplot2::theme(
      axis.title=ggplot2::element_text(size=10, face="bold"),
      axis.text = ggplot2::element_text(size=9))
  
  #retourner le graphique
  return(graph_sta_strahler)
}