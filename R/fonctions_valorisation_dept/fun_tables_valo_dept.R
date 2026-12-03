table_last_ope <- function(data){
  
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
    "Profondeur moyenne des mouilles (m)"
  )
  
  data_valo_last_ope <- data %>% 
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
    mutate(
      Station_ref = dplyr::case_when(
        `Station référence modèle`=="1" ~ "OUI",
        TRUE ~ "NON"
      ),
      Station_ref_lib = dplyr::case_when(
        `Station référence modèle`=="1" ~ "ref_modele",
        TRUE ~ "non_ref_modele"
      ),
      across(
        all_of(cols_num),
        ~ as.numeric(gsub(",", ".", .x))
      ))
  
  return(data_valo_last_ope)
}
