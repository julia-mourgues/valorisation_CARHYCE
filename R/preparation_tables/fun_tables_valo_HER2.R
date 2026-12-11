#' Préparer les tables de valorisation par HER2
#'
#' Génère les tables descriptives et les jeux de données nécessaires à
#' l'analyse et à la valorisation des résultats par HER2. La fonction
#' calcule notamment les statistiques IHC et IMG, prépare les données
#' relatives aux métriques et paramètres hydromorphologiques au format
#' long, ainsi que les données nécessaires aux représentations graphiques
#' des modèles de référence.
#'
#' @param data Table contenant les données de dernière opération des
#'   stations à valoriser.
#' @param data_coef_armoricain Table contenant les coefficients du modèle
#'   de référence armoricain.
#' @param data_coef_tables_calcaires Table contenant les coefficients du
#'   modèle de référence des tables calcaires.
#'
#' @return Une liste contenant les tables statistiques, jeux de données
#'   préparés pour la valorisation par HER2 et tables nécessaires aux
#'   représentations graphiques.
#'
#' @examples
#' \dontrun{
#' tables_valo_HER2(
#'   data = data_valo_last_ope,
#'   data_coef_armoricain = coef_armoricain,
#'   data_coef_tables_calcaires = coef_tables_calcaires
#' )
#' }
tables_valo_HER2 <- function(data,
                             data_coef_armoricain,
                             data_coef_tables_calcaires){
  
  nombre_HER2 <- data %>% 
    ungroup() %>% 
    distinct(CdHER2,
             NomHER2) %>% 
    summarise( n_HER2 = n_distinct(CdHER2),
               .groups = "drop")
  
  table_noms_HER2 <- data %>% 
    ungroup() %>% 
    select(CdHER2,
           NomHER2,
           `Code station`) %>% 
    group_by(CdHER2,
             NomHER2) %>% 
    summarise(n_station = n_distinct(`Code station`),
              .groups = "drop")
  
  
  stat_IHC_HER2 <- data %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IHC))) %>% #retirer les NA
    #grouper par type de station et par HER1
    dplyr::group_by(NomHER2, CdHER2) %>% 
    dplyr::summarise(
      med = round(median(IHC),3), #médiane
      mean = round(mean(IHC),3), #moyenne
      sd = round(sd(IHC),3), #écart-type
      Q1 = round(quantile(IHC, 0.25),3), # 1er quartile
      Q3 = round(quantile(IHC, 0.75),3), #3eme quartile
      n_value = dplyr::n(),
      .groups = "drop") %>% #nombre de valeurs prises en compte
    dplyr::ungroup() 
  
  stat_IMG_HER2 <- data %>% 
    dplyr::ungroup() %>% 
    dplyr::filter(!(is.na(IMG))) %>% #retirer les NA
    #grouper par type de station et par HER1
    dplyr::group_by(NomHER2, CdHER2) %>% 
    dplyr::summarise(
      med = round(median(IMG),3), #médiane
      mean = round(mean(IMG),3), #moyenne
      sd = round(sd(IMG),3), #écart-type
      Q1 = round(quantile(IMG, 0.25),3), # 1er quartile
      Q3 = round(quantile(IMG, 0.75),3), #3eme quartile
      n_value = dplyr::n(),
      .groups = "drop") %>% #nombre de valeurs prises en compte
    dplyr::ungroup() 
  
  data_valo_HER2_modif <- data %>% 
    mutate(
      NomHER2_modif = case_when(
        NomHER2 =="Pays de Caen" ~ "Nord Manche-Calvados",
        NomHER2 =="Cotentin est" ~ "Nord Manche-Calvados",
        NomHER2 =="TC-aureole cretace" ~ "TC-Eure-Seine Maritime",
        NomHER2 =="TC - Hte Normandie Picardie" ~ "TC-Eure-Seine Maritime",
        TRUE ~ NomHER2
      ))
  
  residus_IMG_HER2 <- data_valo_HER2_modif %>% 
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           NomHER2_modif,
           geom,
           reseau,
           `Modèle référence IMG`,
           Station_ref_lib,
           Station_ref,
           `Station référence modèle`,
           STRA_CORR,
           `Date réalisation`,
           IMG,
           `Classe écart IMG`,
           `Surface mouillée Qb (m2)`,
           `Pente ligne d'eau (‰)`,
           `Largeur mouillée Qb (m)`,
           `Profondeur maximum Qb (m)`,
           `Rapport largeur/Profondeur Qb`,
           `Profondeur moyenne des mouilles (m)`,
           `Résidu standardisé modèle largeur mouillée Qb`,
           `Résidu standardisé modèle rapport largeur/profondeur Qb`,
           `Résidu standardisé modèle profondeur mouilles`,
           `Résidu standardisé modèle profondeur Qb`,
           `Résidu standardisé modèle pente ligne d'eau`,
           `Résidu standardisé modèle surface mouillée Qb`
           ) %>% 
    distinct()
  
  
  #résumé par rang de Strahler des cours d'eau
  sta_strahler_HER2 <- data_valo_HER2_modif %>% 
    group_by(NomHER2_modif, STRA_CORR) %>% 
    summarise (n_station=n_distinct(`Code station`),
               .groups = "drop") %>%  #nombre de station par rang de Strahler
    mutate(
      STRA_CORR = factor(
        STRA_CORR,
        levels = sort(unique(STRA_CORR))
      )
    )
  
  table_armoricain <-data_valo_HER2_modif %>% 
    filter(`Modèle référence IMG`=="ARMORICAIN") %>% 
    distinct()
  
  x_max_armoricain <- max(table_armoricain$`Surface BV (km2)`) + 100
  
  table_TC <-data_valo_HER2_modif %>% 
    filter(`Modèle référence IMG`=="TABLES CALCAIRES") %>% 
    distinct()
  
  x_max_TC <- max(table_TC$`Surface BV (km2)`) + 100
  
  #prédire les valeurs des modèles de référence, par HER1
  pred_armoricain <- data_coef_armoricain %>%
    tidyr::expand_grid(
      x = seq(1, x_max_armoricain, length.out = 200)
    ) %>%
    mutate(
      y = a * x^b
    )
  
  pred_tables_calcaires <- data_coef_tables_calcaires %>%
    tidyr::expand_grid(
      x = seq(1, x_max_TC, length.out = 200)
    ) %>%
    mutate(
      y = a * x^b
    )
  
  metriques_IHC_HER2_long <- data_valo_HER2_modif %>%
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           NomHER2_modif,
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
  
  metriques_IMG_HER2_long <- data_valo_HER2_modif %>%
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           NomHER2_modif,
           geom,
           reseau,
           `Modèle référence IMG`,
           `Station référence modèle`,
           Station_ref_lib,
           STRA_CORR,
           `Date réalisation`,
           IHC,
           `Classe IHC`,
           `Surface BV (km2)`,
           `Pente ligne d'eau (‰)`,
           `Surface mouillée Qb (m2)`, #Surface mouillée à plein bord
           `Largeur mouillée Qb (m)`, #Largeur mouillée à plein bord
           `Profondeur maximum Qb (m)`, #Profondeur maximum à plein bord
           `Rapport largeur/Profondeur Qb`, # Rapport L/P à plein bord 
           `Profondeur moyenne des mouilles (m)`) %>% 
    distinct() %>%
    pivot_longer(
      cols = c(
        "Largeur mouillée Qb (m)",
        "Profondeur maximum Qb (m)",
        "Surface mouillée Qb (m2)",
        "Rapport largeur/Profondeur Qb",
        "Profondeur moyenne des mouilles (m)",
        "Pente ligne d'eau (‰)"
      ),
      names_to = "parametre",
      values_to = "valeur_parametre"
    )  
  
  metriques_Dfor_HER2_long <- data_valo_HER2_modif %>% 
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           NomHER2_modif,
           geom,
           reseau,
           `Modèle référence IMG`,
           Station_ref_lib,
           STRA_CORR,
           `Date réalisation`,
           `Surface BV (km2)`,
           `Pente ligne d'eau (‰)`,
           `Nb alt`,
           `Nb s/m`,
           `Sub rel`,
           `Tx rap`,
           `Tx chu`,
           Dfor) %>% 
    distinct() %>%
    mutate(
      pente_mm = `Pente ligne d'eau (‰)`/ 1000,
      condition_pente = case_when(
        pente_mm > 0.05 ~ "Cas 3",
        pente_mm >= 0.02 ~ "Cas 2",
        TRUE ~ "Cas 1"
      )
    ) %>% 
    pivot_longer(
      cols=c(`Nb alt`,
             `Nb s/m`,
             `Sub rel`,
             `Tx rap`,
             `Tx chu`,
             Dfor),
      names_to = "metriques_Dfor",
      values_to="valeurs_metriques_Dfor"
    ) %>% 
    distinct()
    
  
  metriques_Rip_HER2_long <- data_valo_HER2_modif %>%
    select(`Identifiant opération`,
           `Code station`,
           `Localisation station de mesure`, 
           `Code du point de prélèvement`,
           SME_CD_DEPARTEMENT,
           Libelle_departement,
           CdHER2,
           NomHER2,
           NomHER2_modif,
           geom,
           reseau,
           `Modèle référence IMG`,
           `Station référence modèle`,
           Station_ref_lib,
           STRA_CORR,
           `Date réalisation`,
           IHC,
           `Classe IHC`,
           Rip,
           `Score ripisylve`,
           `Tx vnat`) %>% 
    distinct() %>% 
    pivot_longer(
      cols = c(
        "Score ripisylve",
        "Tx vnat"
      ),
      names_to = "metrique_rip",
      values_to = "valeur_metrique_rip"
    )  
  
    list(
    nombre_HER2 = nombre_HER2,
    table_noms_HER2 = table_noms_HER2,
    stat_IHC_HER2 =stat_IHC_HER2,
    stat_IMG_HER2 =stat_IMG_HER2,
    data_valo_HER2_modif = data_valo_HER2_modif,
    sta_strahler_HER2 = sta_strahler_HER2,
    pred_armoricain =pred_armoricain,
    pred_tables_calcaires =pred_tables_calcaires,
    residus_IMG_HER2=residus_IMG_HER2,
    metriques_IHC_HER2_long = metriques_IHC_HER2_long,
    metriques_IMG_HER2_long= metriques_IMG_HER2_long,
    metriques_Dfor_HER2_long= metriques_Dfor_HER2_long,
    metriques_Rip_HER2_long=metriques_Rip_HER2_long
    )
}
