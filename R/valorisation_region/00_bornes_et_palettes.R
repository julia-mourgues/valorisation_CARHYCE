#' Ce script permet de définir les bornes des classes de notes IHC et IMG et
#' d'associer les palettes de couleurs qui seront utilisées
#' @importFrom magrittr %>% 

#création d'une table contenant les bornes IHC et les couleurs associées
bornes_IHC <- data.frame(
  borne_inf = c(0, 0.20, 0.35, 0.50, 0.65),
  borne_sup = c(0.20, 0.35, 0.50, 0.65, 1),
  couleurs  = c("darkgreen", "#44a611", "orange", "red", "#7F0000"),
  classe_libelle = c(
    "Ecart très faible",
    "Ecart faible",
    "Ecart moyen",
    "Ecart fort",
    "Ecart très fort"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "Ecart très faible",
      "Ecart faible",
      "Ecart moyen",
      "Ecart fort",
      "Ecart très fort")
  ))

#Création de la palette de couleurs IHC
palette_ecart_IHC <- c(setNames(bornes_IHC$couleurs, bornes_IHC$classe_libelle),
                       "Non calculé" = "black")

#création d'une table contenant les bornes IMG et les couleurs associées
bornes_IMG <- data.frame(
  borne_inf = c(0, 4.5, 6, 7.5, 9),
  borne_sup = c(4.5, 6, 7.5, 9, 10),
  couleurs  = c("darkgreen", "#44a611", "orange", "red", "#7F0000"),
  classe_libelle = c(
    "Ecart très faible",
    "Ecart faible",
    "Ecart moyen",
    "Ecart fort",
    "Ecart très fort"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "Ecart très faible",
      "Ecart faible",
      "Ecart moyen",
      "Ecart fort",
      "Ecart très fort")
  ))


#Création de la palette de couleurs IMG
palette_ecart_IMG <- c(setNames(bornes_IMG$couleurs, bornes_IMG$classe_libelle),
                       "Non calculé" = "black")
