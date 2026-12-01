#' Fonction permettant de créer le graphique de distribution des données d'indice (IMG ou IHC) 
#'  l'échelle de l'HER2 
#' @param data : table contenant les données d'indice,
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
graph_distrib_indices_HER2_tout <- function(data,
                                       var_indice,
                                       stat_indice,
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
      data = stat_indice ,
      ggplot2::aes(
        x=.data$NomHER2,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=4,
      show.legend = FALSE
    )+
    #visualiser les valeurs
    ggplot2::geom_jitter(data= data,              
                         ggplot2::aes(
                           x=.data$NomHER2,
                           y=.data[[var_indice]],
                           fill= .data$`Modèle référence IMG`),              
                         width = 0.2,              
                         color="black",              
                         shape=21,              
                         size=3)+ 
    #mise en forme générale
    ggplot2::theme_bw()+  
    ggplot2::labs(x= "HER 2",       
                  y= lib_axe_y,
                  fill= "Modèle de référence IMG")+  
    scale_x_discrete(
      labels = c(
        "Pays de Caen"="Pays de <br>Caen",
        "TC-Nord Loire-Perche" = "TC-Nord <br>Loire-Perche",
        "TC-aureole cretace"="TC-aureole <br>cretace",
        "TC - Hte Normandie Picardie"="TC - Hte <br>Normandie <br>Picardie",
        "MA-nord est"="MA-nord est",
        "Cotentin est"="Cotentin est",
        "Pays de Bray"= "Pays de <br>Bray"
      )) +
    ggplot2::theme(    
      plot.title= ggplot2::element_text (size=13, face="bold"),
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),    
      axis.title= ggplot2::element_text(size=12, face="bold"),    
      axis.text.x= ggtext::element_markdown(size=9.5),
      axis.text.y= element_text(size=10),
      legend.position = "bottom",
      legend.title.position = "top"
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )
  
  return(distrib_indice)
}


#' Fonction permettant de créer le graphique de distribution des données d'indice (IMG ou IHC) 
#'  l'échelle de l'HER2 en distinguant les stations de références pour les 
#' modèles et celles qui ne le sont pas
#' @param data : table contenant les données d'indice,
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
graph_distrib_indices_HER2 <- function(data,
                                        var_indice,
                                        nom_HER2,
                                        stat_indice,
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
  
  stat_indice_filtre <- stat_indice %>% 
    filter(NomHER2_modif==nom_HER2)
  
  data_filtre <- data %>% 
    filter(NomHER2_modif==nom_HER2)
  
  #graphique
distrib_indice <- ggplot2::ggplot()+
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
      data = stat_indice_filtre ,
      ggplot2::aes(
        x=.data$NomHER2,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=4,
      show.legend = FALSE
    )+
    #visualiser les valeurs
    ggplot2::geom_jitter(data= data_filtre,              
                         ggplot2::aes(
                           x=.data$NomHER2_modif,
                           y=.data[[var_indice]]),              
                         width = 0.2,              
                         color="black",              
                         fill="darkgrey",              
                         shape=21,              
                         size=3)+ 
    #mise en forme générale
    ggplot2::theme_bw()+  
    ggplot2::labs(x= "HER 2",
                  y= lib_axe_y)+  
    ggplot2::theme(    
      plot.title= ggplot2::element_text (size=13, face="bold"),
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),    
      axis.title= ggplot2::element_text(size=12, face="bold"),    
      axis.text.x= ggtext::element_markdown(size=9.5),
      axis.text.y= element_text(size=10),
      legend.position = "bottom",
      legend.title.position = "top" 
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

graph_distrib_indices_HER2_reseaux <- function(data,
                                       var_indice,
                                       nom_HER2,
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
  
  data_filtre <-data %>% 
    filter(NomHER2_modif==nom_HER2)
    
  stat_indice_HER2_reseau <- data_filtre %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(.data[[var_indice]]))) %>% #retirer les NA
    #grouper par type de station et par HER1
    dplyr::group_by(
      Station_ref_lib,
      NomHER2_modif) %>% 
    dplyr::summarise(
      med = round(median(.data[[var_indice]]),3), #médiane
      mean = round(mean(.data[[var_indice]]),3), #moyenne
      sd = round(sd(.data[[var_indice]]),3), #écart-type
      Q1 = round(quantile(.data[[var_indice]], 0.25),3), # 1er quartile
      Q3 = round(quantile(.data[[var_indice]], 0.75),3), #3eme quartile
      n_value = dplyr::n(),
      .groups = "drop") %>% #nombre de valeurs prises en compte
    dplyr::ungroup() 
  
  #graphique
  d <- ggplot2::ggplot()+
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
      data = stat_indice_HER2_reseau ,
      ggplot2::aes(
        x=.data$Station_ref_lib,
        y=y_label,
        label=paste0("n = ", .data$n_value)),
      size=3.5,
      show.legend = FALSE
    )+

    #faceter par HER1
    ggplot2::facet_wrap(
      ggplot2::vars(.data$NomHER2_modif))+
    #mise en forme générale
    ggplot2::theme_bw()+
    ggplot2::labs(x= "Stations utilisées comme références pour les modèles?",
                  y= lib_axe_y)+
    ggplot2::theme(
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),
      axis.title=ggplot2::element_text(size=9, face="bold"),
      axis.text=ggplot2::element_text(size=8),
      legend.position = "left",
      legend.title.position = "top",
      legend.title=element_text(size=9),
      legend.text=element_text(size=7)
    )+
    ggplot2::scale_y_continuous(limits=ylim)+  
    ggplot2::coord_cartesian(    
      ylim = ylim,    
      clip = "off"  )
  
  if(nom_HER2 == "Pays de Bray"){
    distrib_HER <- d + 
      ggplot2::geom_point(data= data_filtre,
                           ggplot2::aes(
                             x=.data$Station_ref_lib,
                             y=.data[[var_indice]],
                             fill=`Modèle référence IMG`),
                           color="black",
                           shape=21,
                           size=3)+
      scale_fill_manual(
        values = c(
          "ARMORICAIN" = "#c57d56",
          "TABLES CALCAIRES" = "#8CC3E8"
        ))
  }
  if(nom_HER2 != "Pays de Bray"){
    
  #visualiser les valeurs d'indice
    distrib_HER <- d + 
    ggplot2::geom_jitter(data= data_filtre,
                         ggplot2::aes(
                           x=.data$Station_ref_lib,
                           y=.data[[var_indice]],
                           fill=`Modèle référence IMG`),
                         position = position_jitter(
                           width = 0.2,
                           seed = 123
                         ),
                         color="black",
                         shape=21,
                         size=3)+
      scale_fill_manual(
        values = c(
          "ARMORICAIN" = "#c57d56",
          "TABLES CALCAIRES" = "#8CC3E8"
        )
      )}
  
  return(distrib_HER)
}
