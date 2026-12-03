#' Fonction permettant de tracer le diagramme bâton présentant le nombre 
#' d'opérations CARHYCE par an, en distinguant les réseau de stations.
#' @param data table contenant le nombre d'opérations par années
#' @importFrom rlang .data
#' 
#' @examples
#' \dontrun{
#' ope_annee <- graph_ope_annee(data = resume_region_annee)
#'}
#'


graph_ope_annee <- function(data){
  
  #définir les couleurs associées aux réseaux de  suivis
  palette_col <- stats::setNames(
    c("#2D0084", "#CD6839", "#009E73FF"),
    c("RRP", "RCS", "RCS + RRP")
  )
  
  #graphique
  graph <- ggplot2::ggplot(data,
                           ggplot2::aes(
                             x = .data$annee,
                             y= .data$n_ope)) +
    ggplot2::geom_col(
      ggplot2::aes(
        fill= .data$reseau), #distinguer les réseaux
      position="stack",
      color = "black",
      alpha=0.7)+
    #appliquer la palette
    ggplot2::scale_fill_manual(
      values=palette_col
    )+
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      subtitle="a)",
      x = "Année",
      y = "Nombre d'opérations",
      fill="Réseau"
    )+
    ggplot2::theme(
      plot.subtitle = element_text(size=12, face="bold"),
      axis.title= ggplot2::element_text(size=10, face="bold"),
      axis.text = ggplot2::element_text(size=10),
      legend.text = element_text(size=9),
      legend.title=element_text(size=9))
  
  #retourner le graphique
  return(graph) 
}