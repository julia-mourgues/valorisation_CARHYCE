#' Script permettant de créer les tables contenant les paramètres des modèles 
#' pour les HER "ARMORICAIN" et TABLES CALACAIRES
#' Ces valeurs proviennent de l'article: 
#' "Gob F., Thommeret N., Bilodeau C., Tamisier V., Rivière R., Kreutzenberger K., 
#' 2025. Assessing the morphological alteration of river reaches from 15 years 
#' of measurements: French hydromorphological database and indicators (Carhyce), 
#' Geomorphology, 479, 109737" doi: 10.1016/j.geomorph.2025.109737
#' 

coef_armoricain <- data.frame(
  parametre = c(
    "Largeur mouillée Qb (m)",
    "Profondeur maximum Qb (m)",
    "Surface mouillée Qb (m2)",
    "Rapport largeur/Profondeur Qb",
    "Profondeur moyenne des mouilles (m)",
    "Pente ligne d'eau (‰)"
  ),
  a = c(1.52, 0.41, 0.41, 3.83, 0.07, 23.65),
  b = c(0.42, 0.26, 0.69, 0.15, 0.18, -0.53)
)

coef_tables_calcaires <- data.frame(
  parametre = c(
    "Largeur mouillée Qb (m)",
    "Profondeur maximum Qb (m)",
    "Surface mouillée Qb (m2)",
    "Rapport largeur/Profondeur Qb",
    "Profondeur moyenne des mouilles (m)",
    "Pente ligne d'eau (‰)"
  ),
  a = c(2.16, 0.49, 0.66, 4.55, 0.12, 16.97),
  b = c(0.31, 0.21, 0.53, 0.1, 0.11, -0.43)
)