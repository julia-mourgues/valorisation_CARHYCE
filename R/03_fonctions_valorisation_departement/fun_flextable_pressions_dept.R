#' Créer un tableau présentant les indicateurs de pression PRHYMO
#' associés aux stations CARHYCE d'un département.
#'
#' Les indicateurs sont renommés pour faciliter leur lecture, convertis
#' au format numérique puis organisés au format long.
#' Les résultats sont regroupés par station dans un tableau flextable.
#'
#' @param data : table contenant les indicateurs de pression PRHYMO
#        associés aux stations du département étudié.

flextable_pression_dept <- function(data){
  
  # Définir les variables correspondant aux indicateurs de pression PRHYMO
  var_pression <- c(
    "agribv_v",
    "dobs2_v",
    "haies_v",
    "imper_v",
    "obsmax2_v",
    "rectitud_v",
    "sensisol_v",
    "txamg_v",
    "veget10_v",
    "veget60_v"
  )
  
  # Définir les libellés des indicateurs de pression
  # pour faciliter leur lecture dans le tableau
  var_pression_renomme <- c(
    "Taux agriculture intensive BV (%)",
    "Densité d'obstacle autour de l'USRA (km-1)",
    "Densité de haies dans le BV (km/km²)",
    "Taux d'imperméabilisation du BV (%)",
    "Hauteur max obstacles autour USRA (m)",
    "Rectitude du tracé en plan du CE (%)",
    "Sensibilité des sols à l'érosion",
    "Taux d'aménagement à côté du lit mineur (%)",
    "Taux de boisement à 10 m (%)",
    "Taux de boisement à 60 m (%)"
  )
  
  # Préparer les données de pression des stations
  dept_pressions <- data %>% 
    select(
      SME_LB_STATION_MESURE_EAUX_SURFACE,
      all_of(var_pression)
    ) %>% 
    sf::st_drop_geometry() %>% 
    distinct() %>% 
    # Renommer les indicateurs de pression avec des libellés explicites
    rename(
      `Taux agriculture intensive BV (%)`=agribv_v,
      `Densité d'obstacle autour de l'USRA (km-1)`=dobs2_v,
      `Densité de haies dans le BV (km/km²)`=haies_v,
      `Taux d'imperméabilisation du BV (%)`=imper_v,
      `Hauteur max obstacles autour USRA (m)`=obsmax2_v,
      `Rectitude du tracé en plan du CE (%)`=rectitud_v,
      `Sensibilité des sols à l'érosion`=sensisol_v,
      `Taux d'aménagement à côté du lit mineur (%)`=txamg_v,
      `Taux de boisement à 10 m (%)`=veget10_v,
      `Taux de boisement à 60 m (%)`=veget60_v
    ) %>% 
    
    # Convertir les indicateurs de pression au format numérique
    mutate(
      across(
        all_of(var_pression_renomme),
        as.numeric
      )
    ) %>% 
    
    # Passer les données au format long afin d'obtenir
    # une ligne par station et par indicateur de pression
    pivot_longer(
      cols = all_of(var_pression_renomme),
      values_to= "val_metrique_pression",
      names_to = "metrique_pression"
    ) %>% 
    
    mutate(
      # Arrondir les valeurs des indicateurs à deux décimales
      val_metrique_pression = round(val_metrique_pression,2),
      # Remplacer les valeurs NaN par des valeurs manquantes NA
      val_metrique_pression = ifelse(
        is.nan(val_metrique_pression),
        NA,
        val_metrique_pression
      )
    )%>% 
    # Trier les résultats par nom de station
    arrange(SME_LB_STATION_MESURE_EAUX_SURFACE)
  
  # Définir les libellés des colonnes du tableau final
  header_labs <- list(
    SME_LB_STATION_MESURE_EAUX_SURFACE = "Libellé station",
    val_metrique_pression= "Valeur",
    metrique_pression  = "Pression PRHYMO"
  )
  
  # Regrouper les résultats par station en ajoutant
  # une ligne d'en-tête pour chaque groupe
  grouped_data <- flextable::as_grouped_data(
    dept_pressions,
    groups = "SME_LB_STATION_MESURE_EAUX_SURFACE"
  )
  
  # Identifier les lignes correspondant aux en-têtes des stations
  # afin de leur appliquer une mise en forme spécifique
  lignes_groupe <- which(grouped_data$SME_LB_STATION_MESURE_EAUX_SURFACE != "")
  
  
  # Identifier les lignes contenant les valeurs des indicateurs
  # en excluant les lignes d'en-tête des stations
  lignes_donnees <- setdiff(
    seq_len(nrow(grouped_data)),
    lignes_groupe
  )
  
  # Créer le tableau flextable à partir des données regroupées
  table<- flextable::flextable(grouped_data) %>% 
    
    # Appliquer un fond gris aux lignes d'en-tête des stations
    flextable::bg(
      i = lignes_groupe,
      bg = "#F2F2F2",
      part = "body"
    ) %>%
    
    # Mettre en gras le nom des stations sur les lignes de groupe
    flextable::bold(
      i = lignes_groupe,
      j = "SME_LB_STATION_MESURE_EAUX_SURFACE",
      bold = TRUE,
      part = "body"
    ) %>%
    
    # Renommer les en-têtes des colonnes
    flextable::set_header_labels(values = header_labs) %>% 
    
    # Définir la taille et l'apparence des textes
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(i = lignes_groupe, size = 7.5, part="body") %>%
    flextable::fontsize( size = 8, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    
    # Formater les valeurs numériques uniquement sur les lignes
    # de données, sans modifier les lignes d'en-tête des stations
    # Les valeurs manquantes sont représentées par un tiret
    flextable::colformat_num(
      i = lignes_donnees,
      j = "val_metrique_pression",
      na_str = " - "
    ) %>%  
    
    # Réduire l'espacement entre les lignes
    flextable::line_spacing(space = 0.9, part = "all") %>% 
    
    # Définir la largeur des colonnes
    flextable::width(j = "SME_LB_STATION_MESURE_EAUX_SURFACE", width = 3.5)  %>%
    flextable::width(j = "metrique_pression", width = 2.2)  %>%
    set_table_properties(layout = "fixed") %>% 
    
    # Réduire les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
  
  # retourner le tableau
  return(table)
}