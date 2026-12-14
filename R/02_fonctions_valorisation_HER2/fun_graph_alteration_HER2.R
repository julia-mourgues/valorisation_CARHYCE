#' Créer des diagrammes en barres présentant la répartition des classes
#' de probabilité d'altération PRHYMO pour les stations d'une HER2.
#
#' Les graphiques représentent le nombre de stations par classe d'altération
#' pour les différentes composantes hydrologiques, morphologiques
#' et de continuité écologique.
#'
#' @param data : table contenant les classes de probabilité d'altération
#'        PRHYMO associées aux stations.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param obj_sta : vecteur contenant les codes des stations à représenter.
#'

graph_alteration_HER2 <- function(data, 
                             nom_HER2,
                             obj_sta){
  
  # Définir les variables correspondant aux différentes composantes
  # des probabilités d'altération PRHYMO
  var_alteration <- c(
    "hyd_dyn_cl",
    "hyd_qte_cl",
    "hyd_mes_cl",
    "con_lat_cl",
    "con_amp_cl",
    "con_pro_cl",
    "con_sed_cl",
    "mor_pll_cl",
    "mor_riv_cl",
    "mor_ssl_cl"
  )
  
  # Préparer les données des stations sélectionnées dans l'HER2 étudiée
  HER2_alteration<- data %>% 
    # Filtrer les données selon l'HER2 et les codes des stations
    filter(NomHER2_modif==nom_HER2,
           Code_station_SANDRE %in% obj_sta) %>% 
    # Conserver les 11 premières colonnes et les variables d'altération
    select(
      1:11,
      all_of(var_alteration)
    ) %>% 
    distinct() %>% 
    # Convertir les classes d'altération en facteurs ordonnés
    # de la probabilité d'altération la plus faible à la plus forte
    mutate(
      across(
        all_of(var_alteration),
        ~ factor(
          .x,
          levels = c(
            "Très faible",
            "Faible",
            "Moyenne",
            "Forte",
            "Très forte"
          ),
          ordered = TRUE
        )
      )
    ) %>% 
    # Passer les données au format long afin de représenter
    # les différentes composantes d'altération dans un même graphique
    pivot_longer(
      cols = all_of(var_alteration),
      values_to= "val_metrique_alteration",
      names_to = "metrique_alteration"
    )
  
  # Définir les libellés des différentes composantes d'altération
  # pour l'affichage des titres des graphiques
  alteration_labels <- c(
    "hyd_dyn_cl" = "Hydrologie-Dynamique",
    "hyd_qte_cl" = "Hydrologie-Quantité",
    "hyd_mes_cl" = "Hydrologie-Connexion aux ME souterraines",
    "con_lat_cl" = "Continuité latérale",
    "con_amp_cl" = "Continuité biologique pour les amphihalins",
    "con_pro_cl" = "Continuité biologique de proximité",
    "con_sed_cl" = "Continuité sédimentaire",
    "mor_pll_cl" = "Morphologie-Variation \nprofondeur et largeur du lit",
    "mor_riv_cl" = "Morphologie structure de la rive",
    "mor_ssl_cl" = "Morphologie-Structure et substrat du lit"
  )
  
  # Créer les diagrammes en barres présentant la distribution
  # des classes d'altération pour chaque composante PRHYMO
  plot <-ggplot(HER2_alteration,
                aes(x = val_metrique_alteration)) +
    # Compter et représenter le nombre de stations par classe d'altération
    # avec une couleur correspondant à chaque niveau d'altération
    geom_bar(
      aes(
        fill=val_metrique_alteration),
      alpha=0.5,
      color="black",
      show.legend = FALSE) +
    scale_fill_manual(
      values=c(
        "Très faible"="darkgreen",
        "Faible" = "#44a611",
        "Moyenne" = "orange",
        "Forte" = "red",
        "Très forte" = "#7F0000"
      )
    )+
    # Créer un graphique par composante d'altération
    # avec une échelle verticale indépendante
    facet_wrap(
      ~ metrique_alteration,
      labeller = labeller(
        metrique_alteration = alteration_labels),
      ncol = 4,
      scales = "free_y")+
    
    # apparence du graphique
    theme_bw()+
    labs(
      x= "Valeur métrique",
      y= "Nombre de stations"
    )+
    theme(
      strip.text = element_text(
        size = 10),
      axis.text.x=element_text(size=11,
                               angle=15),
      axis.title=element_text(size=12, face="bold"))
  
  #retourner le graphique
  return(plot)
}