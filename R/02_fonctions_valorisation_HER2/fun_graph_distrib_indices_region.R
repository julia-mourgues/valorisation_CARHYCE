#' Script contenant 4 principales fonctions permettant de tracer 4 types de graphiques différents:
#' Fonction permettant de créer le graphique de distribution des données d'indice (IMG ou IHC) 
#'  l'échelle de la région en distinguant les stations de références pour les 
#' modèles et celles qui ne le sont pas
#' @param data : table contenant les données d'indice,
#' @param table_stat_region : table contenant les statistiques de l'indice à l'échelle de la région
#' @param var_indice : indice étudié
#' @param table_bornes : table contenant les bornes de l'indice
#' @param lib_axe_y : titre de l'axe y
#' @importFrom rlang .data
#' 
#' @examples 
#' \dontrun{
#' distrib_IMG<-graph_distrib_indices_total(
#'        data = valo_last_ope_clean_IMG,
#'        table_stat_region=stat_IMG_region,
#'        table_bornes= bornes_IMG,
#'        var_indice="IMG",
#'        lib_axe_y="Note d'écart IMG")
#'}
#'
graph_distrib_indices_total <- function(data,
                                    table_stat_region,
                                    var_indice,
                                    table_bornes,
                                    lib_axe_y){
  
  #définir les limites de l'axe y en fonction de l'indice étudié
  if(var_indice == "IHC"){
    y_label <- 0.98
    ylim <- c(0,1)
  }
  
  if(var_indice == "IMG"){
    y_label <- 10.5
    ylim <- c(0,11)
  }
  
  #graphique
  distrib_indice <- ggplot2::ggplot(data)+
    #afficher les bornes des classes d'écart 
    ggplot2::geom_hline(
      data = table_bornes,
      ggplot2::aes(
        yintercept = .data$borne_inf,
        colour = .data$classe_libelle
      ),
      linewidth = 0.5,
      show.legend = FALSE
    )+
    #définir les couleurs utilisées 
    ggplot2:: scale_colour_manual(
      values = stats::setNames(
        table_bornes$couleurs,
        table_bornes$classe_libelle
      ))+
    #ajouter les labels des classes d'écart
    ggplot2::geom_text(
      data = table_bornes,
      ggplot2::aes(
        x = Inf,
        y = .data$borne_inf,
        label = .data$classe_libelle,
        colour = .data$classe_libelle
      ),
      hjust = 0,
      vjust = -1.5,
      size = 3.5,
      show.legend = FALSE
    )+
    #afficher le nombre de valeurs prises en compte
    ggplot2::geom_text(
      data = table_stat_region ,
      ggplot2::aes(
        x=.data$Station_ref_lib,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=3,
      show.legend = FALSE
    )+
    #boite à moustache
    ggplot2::geom_boxplot(data= data,              
                          ggplot2::aes(
                            x=.data$Station_ref_lib,
                            y=.data[[var_indice]]),               
                 notch = TRUE,
                 outlier.shape = NA)+  
    #visualiser les valeurs
    ggplot2::geom_jitter(data= data,              
                         ggplot2::aes(
                           x=.data$Station_ref_lib,
                           y=.data[[var_indice]]),              
                width = 0.2,              
                color="black",              
                fill="darkgrey",              
                shape=21,              
                size=1.5)+ 
    #mise en forme générale
    ggplot2::theme_bw()+  
    ggplot2::labs(x= "Stations utilisées comme références pour les modèles?",       
         y= lib_axe_y)+  
    ggplot2::theme(    
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),    
      axis.title= ggplot2::element_text(size=10, face="bold"),    
      axis.text= ggplot2::element_text(size=9)  
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )
  
  return(distrib_indice)
}


#' Fonction permettant de créer le graphique de distribution des données IHC 
#' à l'échelle de la région en distinguant les stations de références pour les 
#' modèles et celles qui ne le sont pas, et en facettant par HER1
#' @param data : table contenant les données d'indice,
#' @param table_stat_HER1 : table contenant les statistiques de l'indice à l'HER1
#' @param var_indice : indice étudié
#' @param table_bornes : table contenant les bornes de l'indice
#' @param lib_axe_y : titre de l'axe y
#' @importFrom rlang .data
#' 
#'@examples 
#' \dontrun{
#' distrib_IMG_HER<-graph_distrib_indices_HER1(
#'        data = valo_last_ope_clean_IMG,
#'        table_stat_HER1=stat_IMG_HER1,
#'        table_bornes= bornes_IMG,
#'        var_indice="IMG",
#'        lib_axe_y="Note d'écart IMG")
#'}
#'

graph_distrib_indices_HER1 <- function(data,
                                   table_stat_HER1,
                                   var_indice,
                                   table_bornes,
                                   lib_axe_y){
  
  #définir les limites de l'axe y en fonction de l'indice étudié
  if(var_indice == "IHC"){
    y_label <- 0.98
    ylim <- c(0,1)
  }
  
  if(var_indice == "IMG"){
    y_label <- 10.5
    ylim <- c(0,11)
  }
  
  #graphique
  distrib_HER <- ggplot2::ggplot(data= data)+
    #faire apparaitre les bornes des classes d'écart
    ggplot2::geom_hline(
      data = table_bornes,
      ggplot2::aes(
        yintercept = .data$borne_inf,
        colour = .data$classe_libelle),
      linewidth = 0.5,
      show.legend = FALSE
    )+
    #définir les couleurs utilisées
    ggplot2::scale_colour_manual(
      values = stats::setNames(
        table_bornes$couleurs,
        table_bornes$classe_libelle
      )
    )+
    #ajouter les labels des classes
    ggplot2::geom_text(
      data = table_bornes %>% 
        dplyr::mutate(`Modèle référence IMG` = "TABLES CALCAIRES"),
      ggplot2::aes(
        x = Inf,
        y = .data$borne_inf,
        label = .data$classe_libelle,
        colour = .data$classe_libelle
      ),
      hjust = 0,
      vjust=-1.5,
      size=3,
      show.legend = FALSE
    )+
    #ajouter le nombre de valeurs prises en compte
    ggplot2::geom_text(
      data = table_stat_HER1 ,
      ggplot2::aes(
        x=.data$Station_ref_lib,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=3,
      show.legend = FALSE
    )+
    #boites à moustaches
    ggplot2::geom_boxplot(data= data,
                          ggplot2::aes(
                            x=.data$Station_ref_lib,
                            y=.data[[var_indice]]),
                 notch = FALSE,
                 outlier.shape = NA)+
    #visualiser les valeurs d'indice
    ggplot2::geom_jitter(data= data,
                         ggplot2::aes(
                           x=.data$Station_ref_lib,
                           y=.data[[var_indice]]),
                width = 0.2,
                color="black",
                fill="darkgrey",
                shape=21,
                size=1.5)+
    #faceter par HER1
    ggplot2::facet_wrap(
      ggplot2::vars(.data$`Modèle référence IMG`))+
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(x= "Stations utilisées comme références pour les modèles?",
         y= lib_axe_y)+
    ggplot2::theme(
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text=ggplot2::element_text(size=8.5),
      strip.text = element-text(size=11)
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )

  return(distrib_HER)
}


#' Fonction permettant de créer le graphique de distribution des données des indices (IHC et IMG) 
#' à l'échelle de la région en distinguant les stations de références pour les 
#' modèles de celles qui ne le sont pas et des stations RRP
#' @param data : table contenant les données d'indice,
#' @param table_stat_reseau_region : table contenant les statistiques de l'indice par réseau à l'échelle de la région
#' @param var_indice : indice étudié
#' @param table_bornes : table contenant les bornes de l'indice
#' @param lib_axe_y : titre de l'axe y
#' @importFrom rlang .data
#' 
#'@examples 
#' \dontrun{
#' distrib_IMG_reseaux <- graph_distrib_indices_reseaux_region(
#'    data = valo_last_ope_IMG_long,
#'    table_stat_reseau_region = stat_IMG_region_reseaux,
#'    var_indice = "IMG",
#'    table_bornes = bornes_IMG,
#'    lib_axe_y = "Note d'écart IMG" )
#'}
#'

graph_distrib_indices_reseaux_region <- function(data,
                                                table_stat_reseau_region,
                                                var_indice,
                                                table_bornes,
                                                lib_axe_y ){
  
  #définir les limites de l'axe y en fonction de l'indice étudié
  if(var_indice == "IHC"){
    y_label <- 0.98
    ylim <- c(0,1)
  }
  
  if(var_indice == "IMG"){
    y_label <- 10.5
    ylim <- c(0,11)
  }
  
  #graphique
  distrib_indice_reseaux <- ggplot2::ggplot(data)+  
    #afficher les bornes des classes d'écart
    ggplot2::geom_hline(
      data = table_bornes,
      ggplot2::aes(
        yintercept = .data$borne_inf,
        colour = .data$classe_libelle
      ),
      linewidth = 0.5,
      show.legend = FALSE
    )+
    #associer les couleurs
    ggplot2::scale_colour_manual(
      values = stats::setNames(
        table_bornes$couleurs,
        table_bornes$classe_libelle
      ))+
    #ajouter le label des classes
    ggplot2::geom_text(
      data = table_bornes,
      ggplot2::aes(
        x = Inf,
        y = .data$borne_inf,
        label = .data$classe_libelle,
        colour = .data$classe_libelle
      ),
      hjust = 0,
      vjust = -1.5,
      size = 3,
      show.legend = FALSE
    )+
    #afficher le nombre de valeurs prises en compte
    ggplot2::geom_text(
      data = table_stat_reseau_region ,
      ggplot2::aes(
        x=.data$val_Appartenance,
        y=y_label,
        label=paste0("n = ",.data$ n_value)),
      size=4,
      show.legend = FALSE
    )+
    #boite à moustaches
    ggplot2::geom_boxplot(data= data,              
                          ggplot2::aes(
                            x=.data$val_Appartenance, 
                            y=.data[[var_indice]]),               
                 notch = TRUE,
                 outlier.shape = NA)+  
    #visualiser les valeurs
    ggplot2::geom_jitter(data= data,              
                         ggplot2::aes(
                           x=.data$val_Appartenance, 
                           y=.data[[var_indice]]),              
                width = 0.2,              
                color="black",              
                fill="darkgrey",              
                shape=21,              
                size=1.5)+  
    #mise en forme générale
    ggplot2::theme_bw()+  
    ggplot2::labs(
      x= "Type de station",  
      y= lib_axe_y)+  
    ggplot2::theme(    
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),    
      axis.title=ggplot2::element_text(size=9, face="bold"),    
      axis.text=ggplot2::element_text(size=8.5)  
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )
  
  return(distrib_indice_reseaux)

}


#' Fonction permettant de créer le graphique de distribution des données des indices (IHC et IMG) 
#' à l'échelle des HER1 en distinguant les stations de références pour les 
#' modèles de celles qui ne le sont pas et des stations RRP
#' @param data : table contenant les données d'indice,
#' @param table_stat_reseau_HER : table contenant les statistiques de l'indice par réseau à l'échelle de l'HER1
#' @param var_indice : indice étudié
#' @param table_bornes : table contenant les bornes de l'indice
#' @param lib_axe_y : titre de l'axe y
#' @importFrom rlang .data
#' 
#' @examples 
#' \dontrun{
#' distrib_IMG_HER_reseaux <- graph_distrib_indices_reseaux_HER1(
#'    data= valo_last_ope_IMG_long,
#'    table_stat_reseau_HER= stat_IMG_HER1_reseaux,
#'    var_indice= "IMG",
#'    table_bornes = bornes_IMG,
#'    lib_axe_y = "Note d'écart IMG")
#'}
#'

graph_distrib_indices_reseaux_HER1 <- function(data,
                                              table_stat_reseau_HER,
                                              var_indice,
                                              table_bornes,
                                              lib_axe_y ){
  #définir les limites de l'axe y en fonction de l'indice étudié
  if(var_indice == "IHC"){
    y_label <- 0.98
    ylim <- c(0,1)
  }
  
  if(var_indice == "IMG"){
    y_label <- 10.5
    ylim <- c(0,11)
  }
  
  #graphique
  distrib_HER_reseaux <- ggplot2::ggplot(data= data)+
    #afficher les bornes des classes
    ggplot2::geom_hline(
      data = table_bornes,
      ggplot2::aes(
        yintercept = .data$borne_inf,
        colour = .data$classe_libelle),
      linewidth = 0.5,
      show.legend = FALSE
    )+
    #associer les couleurs des classes
    ggplot2::scale_colour_manual(
      values = stats::setNames(
        table_bornes$couleurs,
        table_bornes$classe_libelle
      )
    )+
    #ajouter les labels des classes
    ggplot2::geom_text(
      data = table_bornes %>% 
        dplyr::mutate(`Modèle référence IMG` = "TABLES CALCAIRES"),
      ggplot2::aes(
        x = Inf,
        y = .data$borne_inf,
        label = .data$classe_libelle,
        colour = .data$classe_libelle
      ),
      hjust = 0,
      vjust=-1.5,
      size=3,
      show.legend = FALSE
    )+
    #ajouter le nombre de valeurs prises en compte
    ggplot2::geom_text(
      data = table_stat_reseau_HER ,
      ggplot2::aes(
        x=.data$val_Appartenance,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=3,
      show.legend = FALSE
    )+
    #boite à moustaches
    ggplot2::geom_boxplot(data= data,
                          ggplot2::aes(
                            x=.data$val_Appartenance,
                            y=.data[[var_indice]]),
                 notch = FALSE,
                 outlier.shape = NA)+
    #visualiser les valeurs
    ggplot2::geom_jitter(data= data,
                         ggplot2::aes(
                           x=.data$val_Appartenance,
                           y=.data[[var_indice]]),
                width = 0.2,
                color="black",
                fill="darkgrey",
                shape=21,
                size=1.5)+
    #faceter par HER1
    ggplot2::facet_wrap(
      ggplot2::vars(.data$`Modèle référence IMG`))+
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(
      x= "Type de stations",
      y= lib_axe_y)+
    ggplot2::theme(
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text=ggplot2::element_text(size=8.5)
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )

  return(distrib_HER_reseaux)
}