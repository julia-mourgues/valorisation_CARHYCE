#' Préparer la table contenant les données de la dernière opération
#' CARHYCE réalisée sur chaque station.
#'
#' La fonction identifie la dernière opération à partir de sa date,
#' conserve les variables nécessaires aux analyses, crée des variables
#' indiquant le statut de référence des stations et convertit les
#' paramètres et indicateurs hydromorphologiques au format numérique.
#'
#' @param data : table contenant les données des opérations CARHYCE.
#'

table_last_ope <- function(data){
  
  # Définir les variables à convertir au format numérique
  # (indicateurs IHC et IMG, métriques et paramètres hydromorphologiques)
  cols_num <- c(
    "IHC",
    "Surface BV (km2)",
    "GH",
    "Dfor",
    "Dsub",
    "Hab",
    "Rip",
    "Art",
    "Pente ligne d'eau (‰)",
    "Débit plein bord (m3/s)",
    "Coefficient de sinuosité",
    "Puissance spécifique Qb (w/m2)",
    "Nb alt",
    "Nb s/m",
    "Sub rel",
    "Tx rap",
    "Tx chu",
    "MobSub",
    "% fines",
    "Tx vnat",
    "Score ripisylve",
    "Tx art",
    "% graviers-cailloux",
    "% blocs-rochers",
    "D50 (mm)",
    "IMG",
    "Surface mouillée Qb (m2)",
    "Largeur mouillée Qb (m)",
    "Profondeur maximum Qb (m)",
    "Rapport largeur/Profondeur Qb",
    "Profondeur moyenne des mouilles (m)",
    "Résidu standardisé modèle largeur mouillée Qb",
    "Résidu standardisé modèle pente ligne d'eau",
    "Résidu standardisé modèle profondeur Qb",
    "Résidu standardisé modèle profondeur mouilles",
    "Résidu standardisé modèle rapport largeur/profondeur Qb",
    "Résidu standardisé modèle surface mouillée Qb"
  )
  
  
  # Préparer les données de la dernière opération de chaque station
  data_valo_last_ope <- data %>% 
    # Convertir la date de réalisation des opérations au format Date
    mutate(
      `Date réalisation` = base::as.Date(
        `Date réalisation`)) %>%
    group_by(`Code station`) %>% 
    filter(`Date réalisation`== max(`Date réalisation`)) %>% #pour chaque code station , garder la dernière opération 
    ungroup() %>% 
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
           STRA_CORR,
           `Date réalisation`,
           `Classe IHC`,
           `Classe écart IMG`,
           all_of(cols_num)) %>% 
    distinct() %>% 
    # Créer les variables indiquant si les stations ont été
    # utilisées comme références dans les modèles
    mutate(
      Station_ref = dplyr::case_when(
        `Station référence modèle`=="1" ~ "OUI",
        TRUE ~ "NON"
      ),
      Station_ref_lib = dplyr::case_when(
        `Station référence modèle`=="1" ~ "ref_modele",
        TRUE ~ "non_ref_modele"
      ),
      # Convertir les variables sélectionnées au format numérique
      # en remplaçant les virgules décimales par des points
      across(
        all_of(cols_num),
        ~ as.numeric(gsub(",", ".", .x))
      ))
  
  # retourner la table 
  return(data_valo_last_ope)
}
