#' Fonctions permettant de préparer les tables utilisées en partie 
#' "Etude à l'échelle de la région"
#' 
#' Tables utilisées en partie a- IHC
#' @param data table contenant les données d'IHC de dernière opération par station à l'échelle de la région
#' @param table_ref_IHC table créée précédemment contenant les classes IHC
#' @importFrom  magrittr %>%
#' 
#' @examples
#' \dontrun{
#' tables_IHC_region(data= IHC_metriques_last_ope,
#'   table_ref_IHC = ref_IHC)}
#' 
tables_IHC_region <- function(data,
                              table_ref_IHC){
  
  #arrangement de la table initiale
  valo_last_ope_clean_IHC <- data %>% 
    dplyr::mutate(
      #mettre la variable IHC au format numérique
      IHC=as.numeric(gsub(",", ".", IHC)),
      #création d'une variable contenant les libelles de `Station référence modèle`
      Station_ref_lib = dplyr::case_when(
        `Station référence modèle`=="1" ~ "OUI",
        TRUE ~ "NON"
           ))
  
  #compter le nombre de na dans les données d'IHC
  na_IHC <- valo_last_ope_clean_IHC %>%
    dplyr::ungroup() %>% 
    dplyr::summarise(
      n_na=sum(is.na(IHC)), #compter le nombre de na
      n_valeurs=sum(!is.na(IHC)),
      .groups = "drop") #compter le nombre de valeurs d'IHC
  
  #calcul des statistiques sur les données IHC à l'échelle de la région, en 
  #différenciant les stations utilisées comme référence de celles qui ne le sont pas
  stat_IHC_region <- valo_last_ope_clean_IHC %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IHC))) %>% #retirer les NA
    dplyr::group_by(Station_ref_lib) %>% #grouper par type de station
    dplyr::summarise(
      med = round(median(IHC),3), #médiane
      mean = round(mean(IHC),3), #moyenne
      sd = round(sd(IHC),3), #écart-type
      Q1 = round(quantile(IHC, 0.25),3), #1er quartile
      Q3 = round(quantile(IHC, 0.75),3), # 3eme quartile
      n_value = dplyr::n(),
      .groups = "drop")  #nombre de valeurs prises en compte
  
  #calcul du nombre de station par classe de note d'écart IHC
  n_sta_note_IHC <- valo_last_ope_clean_IHC %>% 
    dplyr::ungroup() %>% 
    dplyr::group_by(`Classe IHC`) %>% #grouper par classe d'écart
    dplyr::summarise(n_station = dplyr::n_distinct(`Code station`),
                     .groups = "drop") %>% #compter le nombre de stations
    dplyr::mutate(
      #renommer les classes des notes IHC
      ecart= dplyr::case_when(
        `Classe IHC`=="tres faible" ~ "Ecart très faible",
        `Classe IHC`=="faible" ~ "Ecart faible",
        `Classe IHC`=="moyen" ~ "Ecart moyen",
        `Classe IHC`=="fort" ~ "Ecart fort",
        `Classe IHC`=="tres fort" ~ "Ecart très fort",
        TRUE ~ `Classe IHC`),
      #si on a un NA, associer la classe "Non calculé"
      ecart = ifelse(
        is.na(ecart),
        "Non calculé",
        as.character(ecart)
      ),
      #ordonner les niveaux de classes IHC
      ecart = factor(
        ecart,
        levels=c(
          "Ecart très faible", 
          "Ecart faible", 
          "Ecart moyen", 
          "Ecart fort", 
          "Ecart très fort",
          "Non calculé"))) %>%
    #faire une jointure avec la table ref_IHC créée précédemment
    dplyr::left_join(table_ref_IHC,
              by="ecart") %>% 
    dplyr::mutate(
      note = ifelse(
        is.na(note),
        "Non calculé",
        as.character(note)
      )
    ) %>% 
    dplyr::arrange(ecart) %>% #ordonner les niveaux du facteur ecart
    dplyr::select(note, ecart, n_station)
  
  #calcul des statistiques sur les données IHC par HER1, et en différenciant les 
  #stations utilisées comme référence de celles qui ne le sont pas
  stat_IHC_HER1 <- valo_last_ope_clean_IHC %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IHC))) %>% #retirer les NA
    #grouper par type de station et par HER1
    dplyr::group_by(
      Station_ref_lib,
      `Modèle référence IMG` ) %>% 
    dplyr::summarise(
      med = round(median(IHC),3), #médiane
      mean = round(mean(IHC),3), #moyenne
      sd = round(sd(IHC),3), #écart-type
      Q1 = round(quantile(IHC, 0.25),3), # 1er quartile
      Q3 = round(quantile(IHC, 0.75),3), #3eme quartile
      n_value = dplyr::n(),
      .groups = "drop") %>% #nombre de valeurs prises en compte
    dplyr::ungroup() %>% 
    dplyr::arrange(`Modèle référence IMG`)
  
  #passage au format long afin de pouvoir comparer les résultats des station 
  # utilisées comme références ou non à ceux des stations RRP
  valo_last_ope_IHC_long <- valo_last_ope_clean_IHC %>% 
    dplyr::select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           geom,
           reseau,
           `Modèle référence IMG`,
           Station_ref_lib,
           IHC
    ) %>% 
    #renommer les réseaux
    #!! à modifier selon les cas
    dplyr::mutate(
      lib_reseau = dplyr::case_when(
        reseau=="RCS + RRP" ~ "RRP",
        TRUE ~ reseau
        ),
      Station_ref_lib= dplyr::case_when(
        Station_ref_lib=="OUI" ~"ref",
        Station_ref_lib=="NON" ~"non_ref",
        TRUE ~Station_ref_lib
        )) %>% 
    #passer au format long
    tidyr::pivot_longer(
      cols = c("lib_reseau", "Station_ref_lib"),
      values_to = "val_Appartenance",
      names_to = "Appartenance"
    ) %>% 
    dplyr::filter(!(Appartenance == "lib_reseau" & val_Appartenance=="RCS"))
  
  #statistiques calculées e fonction des réseaux 
  stat_IHC_region_reseaux <- valo_last_ope_IHC_long %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IHC))) %>% 
    dplyr::group_by(val_Appartenance) %>% 
    dplyr::summarise(
      med = round(median(IHC),3), #médiane
      mean = round(mean(IHC),3), #moyenne
      sd = round(sd(IHC),3), #écart-type
      Q1 = round(quantile(IHC, 0.25),3), #1er quartile
      Q3 = round(quantile(IHC, 0.75),3), # 3eme quartile
      n_value = dplyr::n(),
      .groups = "drop")  #nombre de valeurs prises en compte
  
  stat_IHC_HER1_reseaux <- valo_last_ope_IHC_long %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IHC))) %>% 
    dplyr::group_by(val_Appartenance,`Modèle référence IMG`) %>% 
    dplyr::summarise(
      med = round(median(IHC, na.rm=TRUE),3), #médiane
      mean = round(mean(IHC, na.rm=TRUE),3), #moyenne
      sd = round(sd(IHC),3), #écart-type
      Q1 = round(quantile(IHC, 0.25, na.rm = TRUE),3), #1er quartile
      Q3 = round(quantile(IHC, 0.75, na.rm = TRUE),3), # 3eme quartile
      n_value = dplyr::n())  #nombre de valeurs prises en compte
  
  # créer une liste contenant les nouvelles tables
  list(
    valo_last_ope_clean_IHC = valo_last_ope_clean_IHC,
    na_IHC = na_IHC,
    stat_IHC_region = stat_IHC_region,
    n_sta_note_IHC = n_sta_note_IHC,
    stat_IHC_HER1 = stat_IHC_HER1,
    valo_last_ope_IHC_long= valo_last_ope_IHC_long,
    stat_IHC_region_reseaux=stat_IHC_region_reseaux,
    stat_IHC_HER1_reseaux = stat_IHC_HER1_reseaux
  )
}



#' Tables utilisées en partie b- IMG
#' @param data table contenant les données d'IMG de dernière opération par station à l'échelle de la région
#' @param table_ref_IMG table créée précédemment contenant les classes IMG
#' @importFrom  magrittr %>%
#'
#' @examples
#' \dontrun{
#' tables_IMG_region(data= IMG_metriques_last_ope,
#' table_ref_IMG = ref_IMG)}
#' 

tables_IMG_region <- function(data,
                              table_ref_IMG){
  
  #arrangement de la table initiale
  valo_last_ope_clean_IMG <- data %>% 
    dplyr::mutate(
      #passer la variable IMG au format numérique
      IMG=as.numeric(gsub(",", ".", IMG)),
      Station_ref_lib = dplyr::case_when(
        `Station référence modèle`=="1" ~ "OUI",
        TRUE ~ "NON"
        ))
  
  #compter le nombre de na dans les données d'IMG
  na_IMG <- valo_last_ope_clean_IMG %>%
    dplyr::ungroup() %>% 
    dplyr::summarise(
      n_na=sum(is.na(IMG)), #compter le nombre de NA
      n_valeurs=sum(!is.na(IMG)),
      .groups = "drop") #compter le nombre de valeurs IMG
  
  #calcul des statistiques sur les données IMG
  stat_IMG_region <- valo_last_ope_clean_IMG %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IMG))) %>% #retirer les NA
    dplyr::group_by(Station_ref_lib) %>% 
    dplyr::summarise(
      med = round(median(IMG),3), #médiane
      mean = round(mean(IMG),3), #moyenne
      sd = round(sd(IMG),3), #écart-type
      Q1 = round(quantile(IMG, 0.25),3), #1er quartile
      Q3 = round(quantile(IMG, 0.75),3), # 3eme quartile
      n_value = dplyr::n(),
      .groups = "drop")  #nombre de valeurs prises en compte
  
  n_sta_note_IMG <- valo_last_ope_clean_IMG %>% 
    dplyr::ungroup() %>% 
    dplyr::group_by(`Classe écart IMG`) %>% 
    dplyr::summarise(
      n_station = dplyr::n_distinct(`Code station`),
      .groups = "drop") %>%  #compter le nombre de stations
    dplyr::mutate(
      #renommer les classes des notes IMG
      ecart = dplyr::case_when(
        `Classe écart IMG`=="tres faible" ~ "Ecart très faible",
        `Classe écart IMG`=="faible" ~ "Ecart faible",
        `Classe écart IMG`=="moyen" ~ "Ecart moyen",
        `Classe écart IMG`=="fort" ~ "Ecart fort",
        `Classe écart IMG`=="tres fort" ~ "Ecart très fort",
        TRUE ~ `Classe écart IMG`)) %>% 
    #jointure avec la table ref_IMG créée précedemment
    dplyr::left_join(table_ref_IMG,
              by="ecart") %>% 
    dplyr::mutate(
      ecart = ifelse(
        is.na(ecart),
        "Non calculé",
        as.character(ecart)
      ),
      #ordonner les niveaux de classes IMG
      ecart= factor(
        ecart,
        levels=c(
          "Ecart très faible", 
          "Ecart faible", 
          "Ecart moyen", 
          "Ecart fort", 
          "Ecart très fort",
          "Non calculé")),
      note = ifelse(
        is.na(note),
        "Non calculé",
        as.character(note)
      )
    ) %>% 
    dplyr::arrange(ecart) %>% 
    dplyr::select(note, ecart, n_station)
  
  
  stat_IMG_HER1 <- valo_last_ope_clean_IMG %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IMG))) %>% #retirer les NA
    dplyr::group_by(Station_ref_lib, 
             `Modèle référence IMG` ) %>% 
    dplyr::summarise(
      med = round(median(IMG),3), #médiane
      mean = round(mean(IMG),3), #moyenne
      sd = round(sd(IMG),3), #écart-type
      Q1 = round(quantile(IMG, 0.25),3), #1er quartile
      Q3 = round(quantile(IMG, 0.75),3), #3eme quartile
      n_value = dplyr::n(),
      .groups = "drop") %>% #nombre de valeurs prises en compte
    dplyr::ungroup() 

  #passage au format long afin de pouvoir comparer les résultats des station 
  # utilisées comme références ou non à ceux des stations RRP
  valo_last_ope_IMG_long <- valo_last_ope_clean_IMG%>% 
    dplyr::select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           geom,
           reseau,
           `Modèle référence IMG`,
           Station_ref_lib,
           IMG
    ) %>% 
    dplyr::mutate(
      lib_reseau = dplyr::case_when(
        reseau=="RCS + RRP" ~ "RRP",
        TRUE ~ reseau
        ),
      Station_ref_lib= dplyr::case_when(
        Station_ref_lib=="OUI" ~"ref",
        Station_ref_lib=="NON" ~"non_ref",
        TRUE ~Station_ref_lib
        )) %>% 
    tidyr::pivot_longer(
      cols = c("lib_reseau", "Station_ref_lib"),
      values_to = "val_Appartenance",
      names_to = "Appartenance"
    ) %>% 
    dplyr::filter(!(Appartenance == "lib_reseau" & val_Appartenance=="RCS"))
  
  stat_IMG_region_reseaux <- valo_last_ope_IMG_long %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IMG))) %>% 
    dplyr::group_by(val_Appartenance) %>% 
    dplyr::summarise(
      med = median(IMG, na.rm=TRUE), #médiane
      mean = mean(IMG, na.rm=TRUE), #moyenne
      sd = round(sd(IMG),3), #écart-type
      Q1 = quantile(IMG, 0.25, na.rm = TRUE), #1er quartile
      Q3 = quantile(IMG, 0.75, na.rm = TRUE), # 3eme quartile
      n_value = dplyr::n(),
      .groups = "drop")  #nombre de valeurs prises en compte
  
  stat_IMG_HER1_reseaux <- valo_last_ope_IMG_long %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IMG))) %>% 
    dplyr::group_by(val_Appartenance,
                    `Modèle référence IMG`) %>% 
    summarise(
      med = round(median(IMG),3), #médiane
      mean= round(mean(IMG),3), #moyenne
      sd = round(sd(IMG),3), #écart-type
      Q1= round(quantile(IMG, 0.25),3), #1er quartile
      Q3= round(quantile(IMG, 0.75),3), # 3eme quartile
      n_value = dplyr::n())  #nombre de valeurs prises en compte
  
  # créer une liste contenant les nouvelles tables
  list(
    valo_last_ope_clean_IMG = valo_last_ope_clean_IMG,
    na_IMG = na_IMG,
    stat_IMG_region = stat_IMG_region,
    n_sta_note_IMG = n_sta_note_IMG,
    stat_IMG_HER1 = stat_IMG_HER1,
    valo_last_ope_IMG_long=valo_last_ope_IMG_long,
    stat_IMG_region_reseaux=stat_IMG_region_reseaux,
    stat_IMG_HER1_reseaux=stat_IMG_HER1_reseaux
  )
}

