#' Créer des graphiques présentant les métriques de diversité des formes (Dfor)
#' pour les stations d'une HER2, en distinguant les conditions de pente.
#'
#' Les métriques représentées dépendent de la pente du cours d'eau.
#' Les résultats sont distingués selon le statut de référence des stations
#' et colorés selon leur modèle de référence IMG.
#' Les bornes des classes d'écart sont également représentées.
#'
#' @param data_long : table contenant les métriques Dfor au format long.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param bornes_indice : table contenant les bornes et les couleurs des classes d'écart.
#'
#' Retourne un graphique ggplot, un assemblage de graphiques patchwork
#' ou NULL si aucune donnée ne correspond aux conditions étudiées.

graph_metriques_Dfor <- function(data_long,
                                 nom_HER2,
                                 bornes_indice){
  
  # Charger les bornes et palettes de couleurs utilisées pour les graphiques
  source(here::here("R/01_fonctions_communes_valorisation","001_bornes_et_palettes.R"))
  
  # Définir les libellés des métriques de diversité des formes
  dfor_labels <- c(
    "Dfor"    = "Diversité des formes",
    "Nb alt"  = "Nombre d'alternances de faciès",
    "Nb s/m"  = "Nombre de couples seuil-mouille",
    "Sub rel" = "Submergence relative",
    "Tx rap"  = "Taux de rapides",
    "Tx chu"  = "Taux de chutes"
  )
  
  # Sélectionner les données de l'HER2 étudiée et supprimer les doublons
  data_filtre <- data_long %>%
    filter(NomHER2_modif == nom_HER2) %>%
    distinct()
  
  # Fonction interne permettant de créer un graphique pour une condition
  # de pente donnée, à partir des métriques correspondantes
  creer_graph <- function(data_cas,
                          metriques_selection,
                          titre){
    
    # Sélectionner uniquement les métriques à représenter
    data_filtre_graph <- data_cas %>%
      filter(metriques_Dfor %in% metriques_selection)
    
    # Ne pas créer de graphique si aucune donnée n'est disponible
    if (nrow(data_filtre_graph) == 0) {
      return(NULL)
    }
    
    # Préparer les données nécessaires à l'affichage des effectifs
    data_stat <- data_filtre_graph %>%
      group_by(
        metriques_Dfor
      ) %>%
      # Déterminer la valeur maximale observée pour chaque métrique
      mutate(ymax= max(valeurs_metriques_Dfor, na.rm = TRUE)) %>% 
      ungroup() %>%
      group_by(
        metriques_Dfor,
        Station_ref_lib,
        ymax
      ) %>%
      # Compter le nombre de valeurs disponibles dans chaque groupe
      summarise(
        n_value = sum(!is.na(valeurs_metriques_Dfor)),
        .groups = "drop"
      ) %>%
      # Définir la position verticale des étiquettes
      mutate(
        y_text = ymax * 1.5
      )
    
    # Sélectionner les bornes des classes d'écart
    # correspondant aux métriques représentées
    bornes_filtre <- bornes_indice %>%
      filter(
        metriques_Dfor %in% metriques_selection
      )
    
    # Création du graphique
    ggplot() +
      theme_bw() +
      # Ajouter les lignes horizontales correspondant aux bornes
      # des classes d'écart
      geom_hline(
        data = bornes_filtre,
        aes(
          yintercept = borne_inf,
          colour = classe_libelle
        ),
        linewidth = 0.6,
        show.legend = FALSE
      ) +
      # Afficher les libellés des classes d'écart
      # à proximité des lignes horizontales
      geom_text(
        data = bornes_filtre,
        aes(
          x = Inf,
          y = borne_inf,
          label = classe_libelle
        ),
        hjust = 1.5,
        vjust = -0.5,
        size = 3.5,
        show.legend = FALSE
      ) +
      # Associer une couleur à chaque classe d'écart
      scale_colour_manual(
        values = stats::setNames(
          bornes_filtre$couleurs,
          bornes_filtre$classe_libelle
        )
      ) +
      # Afficher le nombre de valeurs disponibles pour chaque groupe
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
      ggplot2::geom_jitter(data= data_filtre_graph ,              
                           ggplot2::aes(
                             x=Station_ref_lib,
                             y=valeurs_metriques_Dfor,
                             fill=`Modèle référence IMG`),              
                           width = 0.2, 
                           height = 0,
                           color="black",              
                           shape=21,              
                           size=3)+
      # Définir les couleurs des points selon le modèle de référence IMG utilisé
      scale_fill_manual(
        values = c(
          "ARMORICAIN" = "#c57d56",
          "TABLES CALCAIRES" = "#8CC3E8"
        )
      )+
      # Ajouter des marges à l'axe vertical
      # pour faciliter l'affichage des effectifs
      scale_y_continuous(
        expand = expansion(mult = c(0.05, 0.10))
      ) +
      # Créer un panneau par métrique avec une échelle verticale indépendante
      facet_wrap(
        ~metriques_Dfor,
        labeller = labeller(
          metriques_Dfor = dfor_labels
        ),
        ncol = 3,
        scales = "free_y"
      ) +
      
      # Apparence du graphique
      labs(
        title= titre,
        x = nom_HER2,
        y = "Valeur métrique"
      ) +
      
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
  }
  
  
  # Initialiser une liste destinée à contenir les graphiques
  # correspondant aux différentes conditions de pente
  graphes <- list()
  
  # Cas 1 : pente inférieure à 0,02 m/m
  # Représenter le nombre d'alternances de faciès
  # et le nombre de couples seuil-mouille
  graphes[["cas1"]] <- creer_graph(
    data_cas = data_filtre %>% 
      filter(condition_pente == "Cas 1"),
    metriques_selection = c("Nb alt", "Nb s/m"),
    titre = "Pente < 0,02 m/m"
  )
  
  
  # Cas 2 : pente comprise entre 0,02 et 0,05 m/m
  # Représenter la submergence relative et le taux de rapides
  graphes[["cas2"]] <- creer_graph(
    data_cas = data_filtre %>% filter(condition_pente == "Cas 2"),
    metriques_selection = c("Sub rel", "Tx rap"),
    titre = "0.02 m/m <= Pente < 0,05 m/m"
  )
  
  # Cas 3 : pente supérieure ou égale à 0,05 m/m
  # Représenter la submergence relative et le taux de chutes
  graphes[["cas3"]] <- creer_graph(
    data_cas = data_filtre %>% filter(condition_pente == "Cas 3"),
    metriques_selection = c("Sub rel", "Tx chu"),
    titre = "0.05 m/m <= Pente"
  )
  
  # Supprimer de la liste les graphiques non créés (NULL)
  graphes <- graphes[!vapply(graphes, is.null, logical(1))]
  
  
  # Ne rien retourner si aucun graphique n'a pu être créé
  if (length(graphes) == 0) {
    return(NULL)
  }
  
  # Retourner directement le graphique si un seul cas de pente est présent
  if (length(graphes) == 1) {
    return(graphes[[1]])
  }
  
  # Assembler verticalement les graphiques des différentes
  # conditions de pente lorsqu'il y en a plusieurs
  patchwork::wrap_plots(
    graphes,
    ncol = 1
  )
}