# Préparer les tables utilisées dans la partie
# "1. Informations générales sur les suivis CARHYCE en Normandie"
#
# À partir des données CARHYCE régionales, calcule les effectifs de stations
# et d'opérations selon différentes échelles : région, département, HER1,
# rang de Strahler, année, station et version du protocole.
#
# Argument :
# data : table contenant l'ensemble des opérations CARHYCE réalisées
#        sur les stations de Normandie.
#
# Retourne une liste contenant 7 tables récapitulatives.

tables_valo_region <- function(data){
  
  #résumé global
  resume_region_total <- data %>% 
    summarise(n_station= n_distinct(`Code station`), #nombre de stations suivies
              n_ope = n_distinct(`Identifiant opération`), #nombre d'opérations réalisées
              n_departement=n_distinct(SME_CD_DEPARTEMENT), #nombre de départements
              n_CE = n_distinct(`Cours d'eau`), #nombre de cours d'eau suivis
              n_protocole=n_distinct(`Version protocole`), #nombre de versions de protocoles différentes
              .groups = "drop") 
  
  #résumé par département
  n_sta_dept <- data %>% 
    group_by(SME_CD_DEPARTEMENT, Libelle_departement) %>% 
    summarise(n_station = n_distinct(`Code station`),#nombre de stations par département
              n_ope= n_distinct(`Identifiant opération`),
              .groups = "drop") #nombre d'opérations par département
  
  #résumé par HER1
  n_sta_HER1 <- data %>% 
    group_by(`Nom HER ou DROM dominant`) %>% 
    summarise(n_station = n_distinct(`Code station`),#nombre de stations par HER1
              n_ope= n_distinct(`Identifiant opération`),#nombre d'opérations par HER1
              .groups = "drop") 
  
  #résumé par rang de Strahler des cours d'eau
  sta_strahler <- data %>% 
    group_by(STRA_CORR) %>% 
    summarise (n_station=n_distinct(`Code station`),
               .groups = "drop") %>%  #nombre de station par rang de Strahler
    mutate(
      STRA_CORR = factor(
        STRA_CORR,
        levels = sort(unique(STRA_CORR))
      )
    )
  
  #Compter le nombre d'opérations par année à l'échelle de la région
  resume_region_annee  <- data %>% 
    mutate(`Date réalisation` = base::as.Date(
      `Date réalisation`),
      annee = format(`Date réalisation`, "%Y")) %>% #créer une variable contenant les années
    group_by(annee, reseau) %>% 
    summarise(n_ope= n_distinct(`Identifiant opération`),
              .groups = "drop") %>% 
    mutate(annee= as.numeric(annee))
  
  #compter le nombre d'opération par station
  n_ope_sta <- data %>% 
    group_by(`Code station`, `Localisation station de mesure`) %>% 
    summarise(n_ope = n_distinct(`Identifiant opération`),
              .groups = "drop")
  
  #compter le nombre d'opérations par protocoles
  n_ope_protocole <- data %>% 
    group_by(`Version protocole`) %>% 
    summarise(n_ope = n_distinct(`Identifiant opération`),
              .groups = "drop")
  
  #créer une liste contenant les nouvelles tables 
  list(
    resume_region_total = resume_region_total,
    n_sta_dept = n_sta_dept,
    n_sta_HER1 = n_sta_HER1,
    sta_strahler = sta_strahler,
    resume_region_annee = resume_region_annee,
    n_ope_sta = n_ope_sta,
    n_ope_protocole = n_ope_protocole
  )
}