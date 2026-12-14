#' Créer un tableau présentant les stations dont les paramètres de géométrie
#' du lit s'écartent le plus des tendances des modèles de référence IMG.
#'
#' Pour chacun des six paramètres IMG, la fonction sélectionne les stations
#' présentant les résidus standardisés les plus élevés en valeur absolue.
#' Les résultats sont regroupés par paramètre dans un tableau flextable.
#'
#' @param data : table contenant les paramètres IMG et leurs résidus standardisés.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#' @param nb_extreme : nombre de valeurs extrêmes à sélectionner par paramètre.
#'

table_extreme_parametre <- function( data,
                                     nom_HER2,
                                     nb_extreme){
  
  # Sélectionner les données des stations appartenant à l'HER2 étudiée
  data_filtre<- data %>%
    filter(NomHER2_modif == nom_HER2) 
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour la largeur mouillée à plein bord
  data_LM <- data_filtre%>%
    select(`Largeur mouillée Qb (m)`,
           `Résidu standardisé modèle largeur mouillée Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref, 
           `Modèle référence IMG`
           ) %>% 
    distinct() %>% 
    
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle largeur mouillée Qb`) %>%
    
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Largeur mouillée Qb (m)",
      valeur_param = `Largeur mouillée Qb (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour la pente de la ligne d'eau
  data_pente <- data_filtre%>%
    select(`Pente ligne d'eau (‰)`,
           `Résidu standardisé modèle pente ligne d'eau`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle pente ligne d'eau`) %>% 
    
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Pente ligne d'eau (‰)",
      valeur_param = `Pente ligne d'eau (‰)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour la profondeur maximale à plein bord
  data_prof_max<- data_filtre%>%
    select(`Profondeur maximum Qb (m)`,
           `Résidu standardisé modèle profondeur Qb`,,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle profondeur Qb`) %>%
    
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Profondeur maximum Qb (m)",
      valeur_param = `Profondeur maximum Qb (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour la profondeur moyenne des mouilles
  data_prof_mouilles<- data_filtre%>%
    select(`Profondeur moyenne des mouilles (m)`,
           `Résidu standardisé modèle profondeur mouilles`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle profondeur mouilles`) %>%
    
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Profondeur moyenne des mouilles (m)",
      valeur_param = `Profondeur moyenne des mouilles (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour le rapport largeur/profondeur à plein bord
  data_rapport_LP<- data_filtre%>%
    select(`Rapport largeur/Profondeur Qb`,
           `Résidu standardisé modèle rapport largeur/profondeur Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle rapport largeur/profondeur Qb`) %>% 
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Rapport largeur/Profondeur Qb",
      valeur_param = `Rapport largeur/Profondeur Qb`,
      residu_abs = abs(valeur_residu)
    ) %>%
    
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Identifier les stations présentant les écarts les plus importants
  # à la tendance du modèle pour la surface mouillée à plein bord
  data_surf_mouillee<- data_filtre%>%
    select(`Surface mouillée Qb (m2)`,
           `Résidu standardisé modèle surface mouillée Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Renommer le résidu standardisé pour harmoniser les tables
    rename(valeur_residu = `Résidu standardisé modèle surface mouillée Qb`) %>%
    # Identifier le paramètre étudié, conserver sa valeur
    # et calculer la valeur absolue du résidu standardisé
    mutate(
      parametre = "Surface mouillée Qb (m2)",
      valeur_param = `Surface mouillée Qb (m2)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    # Sélectionner les nb_extreme résidus les plus élevés
    # en valeur absolue, indépendamment de leur signe
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    # Trier les résidus standardisés par ordre décroissant
    arrange(desc(valeur_residu))
  
  
  # Regrouper les stations sélectionnées pour les six paramètres IMG
  # dans une table unique
  table_finale <- bind_rows(
    data_LM,
    data_pente,
    data_prof_max,
    data_prof_mouilles,
    data_rapport_LP,
    data_surf_mouillee
  )
  
  
  # Définir les libellés des colonnes du tableau final
  header_labs <- list(
    SME_CD_DEPARTEMENT = "Dept",
    `Localisation station de mesure` = "Station",
    Station_ref = "Référence modèle",
    `Modèle référence IMG`= "Modèle HER1",
    valeur_residu = "Ecart tendance",
    valeur_param = "Valeur parametre",
    parametre = "Paramètre"
  )
  
  
  # Organiser les données par paramètre IMG
  # en ajoutant une ligne d'en-tête pour chaque groupe
  grouped_data <- flextable::as_grouped_data(
    table_finale,
    groups = "parametre"
  )
  
  # Identifier les lignes correspondant aux en-têtes des groupes
  # afin de leur appliquer une mise en forme spécifique
  lignes_groupe <- which(grouped_data$parametre != "")
  
  # Créer le tableau flextable à partir des données regroupées
  table<- flextable::flextable(grouped_data) %>% 
    
    # Appliquer un fond gris aux lignes d'en-tête des groupes
    flextable::bg(
      i = lignes_groupe,
      bg = "#F2F2F2",
      part = "body"
    ) %>%
    
    # Mettre en gras le nom du paramètre sur les lignes de groupe
    flextable::bold(
      i = lignes_groupe,
      j = "parametre",
      bold = TRUE,
      part = "body"
    ) %>%
    
    # Renommer les en-têtes des colonnes
    flextable::set_header_labels(values = header_labs) %>% 
    
    # Définir la taille du texte dans le corps du tableau
    flextable::fontsize(size = 7, part="body") %>%
    
    # Définir la taille du texte des lignes de groupe
    flextable::fontsize(i = lignes_groupe, size = 7.5, part="body") %>%
    
    # Définir la taille du texte des en-têtes
    flextable::fontsize( size = 7, part = "header") %>% 
    
    # Mettre les en-têtes en gras
    flextable::bold(part = "header") %>% 
    
    # Définir l'espacement entre les lignes
    flextable::line_spacing(space = 1, part = "all") %>% 
    
    # Adapter la largeur des colonnes 
    flextable::width(j = "Localisation station de mesure", width = 2.7) %>% 
    flextable::width(j = c("Station_ref","valeur_residu", "valeur_param"), width = 0.6) %>% 
    flextable::width(j = "parametre", width = 1.5) %>%   
    flextable::width(j = "Modèle référence IMG", width = 1) %>%   
    flextable::width(j = "SME_CD_DEPARTEMENT", width = 0.6) %>% 
    
    # Réduire les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all" )%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all")
    
  # retourner la table mise en forme
  return(table)
  
}
