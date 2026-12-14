#' Créer un tableau présentant les résultats de diversité des formes (Dfor)
#' pour les stations CARHYCE d'une HER2.
#'
#' Le tableau présente le nombre d'alternances de faciès, le nombre
#' de couples seuil-mouille et la note Dfor de chaque station.
#'
#' @param data : table contenant les résultats des métriques Dfor des stations.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#'

flextable_Dfor <- function(data,
                           nom_HER2){
  
  # Sélectionner les données des stations appartenant à l'HER2 étudiée
  res_Dfor <-  data %>%
    filter(NomHER2_modif==nom_HER2) %>% 
    # Conserver les informations des stations et les métriques Dfor
    select(
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Nb alt`,
      `Nb s/m`,
      Dfor,
      Station_ref,
      `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    arrange(SME_CD_DEPARTEMENT, `Nb alt`)
  
  
  # Créer un tableau flextable à partir des données sélectionnées
  table_res_Dfor<- flextable::flextable(res_Dfor) %>% 
    
    # Renommer les en-têtes des colonnes pour faciliter leur lecture
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      Dfor = "Dfor",
      `Nb alt`= "Nb alternance faciès",
      `Nb s/m`= "Nb couple seuil-mouilles",
      `Modèle référence IMG`= "Modèle HER1"
    ) %>% 
    
    # Remplacer les valeurs numériques manquantes par un tiret
    colformat_num(
      na_str = " - ") %>% 
    
    # Définir la taille du texte dans le corps du tableau
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    
    # Mettre les en-têtes en gras
    flextable::bold(part = "header") %>% 
    
    # Réduire l'espacement entre les lignes
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    
    # Définir la largeur des colonnes
    flextable::width(j = "Localisation station de mesure", width = 3) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = "Station_ref", width = 0.8) %>% 
    
    # Réduire les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all")%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
  
  # Retourner le tableau mis en forme
  return(table_res_Dfor)
}


#' Créer un tableau présentant les résultats relatifs au pourcentage
#' de fines et à la diversité du substrat (Dsub) des stations d'une HER2.
#'
#' Une note est attribuée selon le pourcentage de fines observé.
#' Le tableau présente également la mobilité du substrat, la note Dsub
#' et les informations relatives aux stations.
#'
#' @param data : table contenant les résultats granulométriques et les métriques Dsub.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#

flextable_fines<- function(data,
                           nom_HER2){
  
  data_filtre <-  data %>%
    filter(NomHER2_modif==nom_HER2) %>% 
    distinct() %>% 
    mutate(
      # Calculer la note associée au pourcentage de fines :
      note_tx_fine = case_when(
        is.na(`% fines`) ~ NA_real_,
        `% fines` >= 80 ~ 0, # - 80 % et plus : note de 0
        `% fines` >= 40 ~ 5, # - de 40 % à moins de 80 % : note de 5
        `% fines` >= 20 ~ 2, # - de 20 % à moins de 40 % : note de 2
        TRUE ~ 0 # - moins de 20 % : note de 0
      )
    )%>% 
    select(
      `% fines`,
      note_tx_fine,
      MobSub,
      Dsub,
      `Localisation station de mesure`,
      SME_CD_DEPARTEMENT,
      Station_ref,
      `Modèle référence IMG`
    ) 
  
  # Créer un tableau flextable à partir des données préparées
  table_pct_fines_max <- flextable::flextable(data_filtre) %>% 
    
    # Renommer les en-têtes des colonnes
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      `Modèle référence IMG` = "Modèle HER1",
      note_tx_fine = "Note % fines"
    ) %>% 
    
    # Remplacer les valeurs numériques manquantes par un tiret
    flextable::colformat_num(
      na_str = " - "
    ) %>%
    
    # Définir la taille du texte dans le corps du tableau et dans les en-tetes
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    
    # Mettre les en-têtes en gras
    flextable::bold(part = "header") %>% 
    
    # Réduire l'espacement entre les lignes
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    
    # Adapter la largeur des colonnes 
    flextable::width(j = "Localisation station de mesure", width = 2.5) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = c("Station_ref","note_tx_fine"), width = 0.8) %>% 
    
    # Réduire les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all")%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
  
  #retourner la table mise en forme
  return(table_pct_fines_max)
}

#' Créer un tableau présentant les résultats des métriques de ripisylve
#' pour les stations CARHYCE d'une HER2.
#'
#' Le tableau présente le score ripisylve, le taux de végétation naturelle
#' et la note Rip, ainsi que les informations relatives aux stations.
#'
#' @param data : table contenant les résultats des métriques de ripisylve.
#' @param nom_HER2 : nom de l'HER2 étudiée.
#'

flextable_Rip <- function(data,
                          nom_HER2){
  
  
  res_rip <-  data %>%
    # Sélectionner les données des stations appartenant à l'HER2 étudiée
    filter(NomHER2_modif==nom_HER2) %>% 
    select(
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Score ripisylve`,
      `Tx vnat`,
      Rip,
      Station_ref,
      `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    # Trier les stations par département puis par score ripisylve croissant
    arrange(SME_CD_DEPARTEMENT, `Score ripisylve`)
  
  # Créer un tableau flextable à partir des données sélectionnées
  table_res_rip<- flextable::flextable(res_rip) %>% 
    
    # Renommer les en-têtes des colonnes
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      Rip = "Ripisylve",
      `Tx vnat`= "Taux végétation naturelle",
      `Modèle référence IMG` = "Modèle HER1"
    ) %>% 
    
    # Remplacer les valeurs numériques manquantes par un tiret
    colformat_num(
      na_str = " - ") %>% 
    
    # Définir la taille du texte dans le corps du tableau et dans l'en-tête
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    
    # Mettre les en-têtes en gras
    flextable::bold(part = "header") %>% 
    
    # Réduire l'espacement entre les lignes
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    
    # Adapter la largeur des colonnes
    flextable::width(j = "Localisation station de mesure", width = 3) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = "Station_ref", width = 0.8) %>% 
    
    # Réduire les marges internes des cellules
    flextable::padding(
      padding = 1.1,
      part = "all" )%>% 
    
    # Aligner le contenu des cellules à gauche
    flextable::align(
      align = "left",
      part = "all"
    )
  
  # retourner la table mise en forme
  return(table_res_rip)
 
}
