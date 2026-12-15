#' Créer un graphique présentant les résultats des métriques de ripisylve
#' (score ripisylve et taux de végétation naturelle) pour une HER2 donnée.
#'
#' Les résultats sont distingués selon le statut de référence des stations
#' et colorés selon leur modèle de référence IMG.
#' Les bornes des classes d'écart sont représentées par des lignes horizontales.
#'
#' @param data_long : table contenant les métriques de ripisylve au format long.
#' @param nom_HER2 : nom de l'HER2 à représenter.
#' @param bornes_indice : table contenant les bornes et les couleurs des classes d'écart.
#'
#' Retourne un graphique ggplot.
graph_metriques_Rip <- function(data_long,
                                 nom_HER2,
                                 bornes_indice){
  
  # Charger les bornes et palettes de couleurs utilisées pour les graphiques
  source(here::here("R/01_fonctions_communes_valorisation","001_bornes_et_palettes.R"))
  
  # Définir les libellés des métriques de ripisylve
  rip_labels <- c(
    "Score ripisylve",
    "Tx vnat"  = "Taux de végétation naturelle"
  )
  
  # Sélectionner les données de l'HER2 étudiée et supprimer les doublons
  data_filtre <- data_long %>%
    filter(NomHER2_modif == nom_HER2) %>%
    distinct()
  
  # Préparer les données nécessaires à l'affichage des effectifs sur le graphique  
  data_stat <- data_filtre %>%
    group_by(
      metrique_rip
    ) %>%
    # Déterminer la valeur maximale de chaque métrique
    mutate(ymax= max(valeur_metrique_rip, na.rm = TRUE)) %>% 
    ungroup() %>%
    group_by(
      metrique_rip,
      Station_ref_lib,
      ymax
    ) %>%
    # Compter le nombre de valeurs disponibles dans chaque groupe
    summarise(
      n_value = sum(!is.na(valeur_metrique_rip)),
      .groups = "drop"
    ) %>%
    # Définir la position verticale des étiquettes d'effectifs
    mutate(
      y_text = ymax * 1.2
    )
  
  # Graphique
    plot <- ggplot() +
      theme_bw() +
      # Ajouter les lignes horizontales correspondant aux bornes des classes
      geom_hline(
        data = bornes_indice,
        aes(
          yintercept = borne_inf,
          colour = classe_libelle
        ),
        linewidth = 0.6,
        show.legend = FALSE
      ) +
      # Afficher le libellé des classes d'écart à proximité des lignes
      geom_text(
        data = bornes_indice,
        aes(
          x = Inf,
          y = borne_inf,
          label = classe_libelle
        ),
        hjust = 1.5,
        vjust = -0.2,
        size = 3,
        show.legend = FALSE
      ) +
      # Associer une couleur à chaque classe d'écart
      scale_colour_manual(
        values = stats::setNames(
          bornes_indice$couleurs,
          bornes_indice$classe_libelle
        )
      ) +
      # Afficher le nombre de valeurs disponibles pour 
      # chaque groupe de stations
      geom_text(
        data = data_stat,
        aes(
          x = Station_ref_lib,
          y = y_text,
          label = paste0("n = ", n_value)
        ),
        size = 4,
        show.legend = FALSE
      ) +
      # Représenter les valeurs individuelles des stations
      geom_jitter(
        data = data_filtre,
        aes(
          x = Station_ref_lib,
          y = valeur_metrique_rip,
          fill=`Modèle référence IMG`
        ),
        size=3,
        shape=21,
        width=0.1,
        height=0.1,
        alpha = 0.7,
        colour = "black"
      ) +
      # Définir les couleurs des points selon le modèle de référence IMG
      scale_fill_manual(
        values = c(
          "ARMORICAIN" = "#c57d56",
          "TABLES CALCAIRES" = "#8CC3E8"
        )
      )+
      # Ajouter des marges à l'axe vertical pour améliorer la lisibilité
      scale_y_continuous(
        expand = expansion(mult = c(0.05, 0.10))
      ) +
      # Créer un panneau par métrique avec une échelle verticale indépendante
      facet_wrap(
        ~metrique_rip,
        labeller = labeller(
          metrique_rip = rip_labels
        ),
        ncol = 3,
        scales = "free_y"
      ) +
      labs(
        x = nom_HER2,
        y = "Valeur métrique"
      ) +
      #Modifier l'apparence du graphique
      theme(
        plot.title = element_text(
          size = 14,
          face = "bold"
        ),
        plot.margin = margin(
          5.5, 72, 5.5, 5.5
        ),
        axis.title = element_text(
          size = 12,
          face = "bold"
        ),
        axis.text.x = ggtext::element_markdown(
          size = 11
        ),
        axis.text.y = element_text(
          size = 11
        ),
        legend.position = "right",
        strip.text.x = element_text(
          size = 11
        ),
        legend.title=element_text(size=12),
        legend.text=element_text(size=11)
      )
      
    #retourner le graphique
    return(plot)

}