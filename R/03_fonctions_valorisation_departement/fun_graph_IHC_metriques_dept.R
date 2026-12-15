#' Créer un graphique présentant les résultats des six métriques de l'IHC
#' pour les stations CARHYCE d''une HER2.'un département
#'
#' Les valeurs des métriques sont représentées selon le statut de référence
#' des stations et leur modèle de référence IMG.
#' Les valeurs maximales théoriques des métriques sont également affichées.
#'
#' @param data_long : table contenant les métriques IHC des stations au format long.
#' @param bornes_indice : table contenant les valeurs maximales des métriques IHC.
#
graph_metriques_IHC_dept <-function(
    data,
    bornes_indice) {
  
  data_long <- data %>%
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           geom,
           reseau,
           `Modèle référence IMG`,
           `Station référence modèle`,
           Station_ref_lib,
           STRA_CORR,
           `Date réalisation`,
           IHC,
           `Classe IHC`,
           GH,
           Dfor,
           Dsub,
           Hab,
           Rip,
           Art) %>% 
    distinct() %>% 
    #passer les données au format long
    pivot_longer(
      cols = c(
        "GH",
        "Dfor",
        "Dsub",
        "Hab",
        "Rip",
        "Art"
      ),
      names_to = "metrique",
      values_to = "valeur_metrique"
    )  
  
  # Définir les libellés des six métriques de l'IHC
   metriques_labels <- c(
      "GH"    = "Géométrie du lit",
      "Dfor"  = "Diversité des formes",
      "Dsub"  = "Diversité du substrat",
      "Rip"  = "Ripisylve",
      "Hab" = "Présence d'habitats caractéristiques",
      "Art"  = "Artificialité des berges"
    )
  
  metriques_IHC_dept<- data_long %>% 
    # Définir l'ordre d'affichage des six métriques
    mutate(metrique=
             factor(
               metrique,
               levels =c("GH", "Dfor","Dsub", "Rip", "Hab",  "Art")))
  
  
  bornes_indice<-bornes_indice %>% 
    # Définir l'ordre d'affichage des six métriques
    mutate(metrique=
             factor(
               metrique,
               levels =c("GH", "Dfor","Dsub", "Rip", "Hab",  "Art")))
  
  # Calculer le nombre de valeurs disponibles pour chaque métrique
  # en distinguant les stations de référence des autres stations
  data_stat <- metriques_IHC_dept %>%
    ungroup() %>%
    group_by(
      metrique,
      Station_ref_lib
    ) %>%
    summarise(
      n_value = sum(!is.na(valeur_metrique)),
      .groups = "drop"
    ) %>% 
    mutate(metrique=
             factor(
               metrique,
               levels =c("GH", "Dfor","Dsub", "Rip", "Hab",  "Art")))


  graph_metriques_IHC <- ggplot()+
    # Ajouter une ligne horizontale pointillée indiquant
    # la valeur maximale théorique de chaque métrique
    ggplot2::geom_hline(
      data = bornes_indice ,
      ggplot2::aes(
        yintercept = max,
        color="Valeur maximale"),
      linewidth = 1,
      linetype="dashed"
    )+
    # Définir la couleur des lignes représentant les valeurs maximales
    scale_color_manual(
      values=c(
        "Valeur maximale"="red"
      )
    )+
    
    # Afficher le nombre de valeurs disponibles pour chaque métrique
    # et chaque statut de référence à une hauteur fixe
    geom_text(
      data = data_stat,
      aes(
        x = Station_ref_lib,
        y = 27,
        label = paste0("n = ", n_value)
      ),
      size = 4,
      show.legend = FALSE
    ) +
    # Représenter les valeurs individuelles des métriques IHC
    ggplot2::geom_jitter(data= metriques_IHC_dept ,              
                         ggplot2::aes(
                           x=Station_ref_lib,
                           y=valeur_metrique,
                           fill=`Modèle référence IMG`),              
                         width = 0.2, 
                         height = 0,
                         color="black",              
                         shape=21,              
                         size=3.5)+
    
    # Définir les couleurs des points selon le modèle de référence IMG
    scale_fill_manual(
      values = c(
        "ARMORICAIN" = "#c57d56",
        "TABLES CALCAIRES" = "#8CC3E8"
      )
    )+
    # Définir des graduations de l'axe vertical espacées de 5 unités
    scale_y_continuous(
      breaks = scales::breaks_width(5)
    )+
    
    # apparence
    ggplot2::theme_bw()+
    facet_wrap(~metrique,
               labeller = labeller(
                 metrique = metriques_labels),)+
    ggplot2::labs(x= "Type de station",
                  y= "Valeur métrique",
                  fill="Modèle référence",
                  color="")+ 
    ggplot2::theme(    
      plot.margin = ggplot2::margin(5.5, 72, 5.5, 5.5),    
      axis.title= ggplot2::element_text(size=13, face="bold"),    
      axis.text= ggtext::element_markdown(size=12),
      legend.text=element_text(size=11),
      legend.position = "right",
      legend.title=element_text(face="bold", size=12),
      strip.text=element_text(size=12)
    )
  
  return(graph_metriques_IHC)
}