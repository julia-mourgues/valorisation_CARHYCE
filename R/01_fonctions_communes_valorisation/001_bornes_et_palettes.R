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

bornes_metriques_IHC <- data.frame(
  metrique=c("GH", "Dfor","Dsub", "Hab", "Rip", "Art"),
  max=c(25,20,20,10,15,10),
  min=c(0,0,0,0,0,0)
) %>% 
  mutate(
    metrique=factor(
      metrique,
      levels =c("GH", "Dfor","Dsub", "Hab", "Rip", "Art"))
  )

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


# création d'une table contenant les bornes des métriques constitutives de la 
# métrique Dfor et les couleurs associées

##Nombre d'alternance de faciès
bornes_Nb_alt <- data.frame(
  metriques_Dfor= "Nb alt",
  borne_inf = c(0,1, 3, 5, 7, 9),
  borne_sup = c(1,3, 5, 7, 9, 20),
  couleurs  = c("#822300", "red", "#FF7E38", "orange", "#44a611","blue"),
  classe_libelle = c(
    "15 pts",
    "10 pts",
    "8 pts",
    "5 pts",
    "2 pts",
    "0 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "15 pts",
      "10 pts",
      "8 pts",
      "5 pts",
      "2 pts",
      "0 pts")
  ))

##Nombre d'alternance de couple seuil_mouilles
bornes_Nb_sm <- data.frame(
  metriques_Dfor= "Nb s/m",
  borne_inf = c(0,1, 2, 3),
  borne_sup = c(1,2, 3, 6),
  couleurs  = c("#7F0000", "red", "orange", "#44a611"),
  classe_libelle = c(
    "5 pts ",
    "3 pts ",
    "1 pts ",
    "0 pts "),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "5 pts ",
      "3 pts ",
      "1 pts ",
      "0 pts ")
  ))

##Submergence relative
bornes_Sub_rel <- data.frame(
  metriques_Dfor= "Sub rel",
  borne_inf = c(0,5, 10, 15),
  borne_sup = c(5,10, 15, 60),
  couleurs  = c("#44a611", "orange","#FF7E38", "red"),
  classe_libelle = c(
    " 0 pts",
    " 2 pts",
    " 8 pts",
    " 10 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      " 0 pts",
      " 2 pts",
      " 8 pts",
      " 10 pts")
  ))

## Taux de rapides
bornes_Tx_rap <- data.frame(
  metriques_Dfor= "Tx rap",
  borne_inf = c(0,0.25, 0.50, 0.75),
  borne_sup = c(0.25,0.50, 0.75, 1),
  couleurs  = c("red","#FF7E38",  "orange", "#44a611" ),
  classe_libelle = c(
    " 10 pts",
    " 8 pts",
    " 2 pts",
    " 0 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      " 10 pts",
      " 8 pts",
      " 2 pts",
      " 0 pts")
  ))

## Taux de chutes
bornes_Tx_chu <- data.frame(
  metriques_Dfor= "Tx chu",
  borne_inf = c(0,0.06, 0.14, 0.27),
  borne_sup = c(0.06,0.14, 0.27, 1),
  couleurs  = c("red","#FF7E38",  "orange", "#44a611" ),
  classe_libelle = c(
    " 10 pts",
    " 8 pts",
    " 2 pts",
    " 0 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      " 10 pts",
      " 8 pts",
      " 2 pts",
      " 0 pts")
  ))


bornes_Dfor <- bind_rows(bornes_Nb_alt,
                         bornes_Nb_sm,
                         bornes_Sub_rel,
                         bornes_Tx_rap,
                         bornes_Tx_chu)

 

## Taux de végétation naturelle
bornes_Tx_vnat <- data.frame(
  metrique_rip= "Tx vnat",
  borne_inf = c(0,0.8, 0.95, 1),
  borne_sup = c(0.8,0.95, 0.95, 1),
  couleurs  = c("red","#FF7E38", "#44a611", "darkgreen" ),
  classe_libelle = c(
    "  3 pts",
    "  2 pts",
    "  1 pts",
    "  0 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "  3 pts",
      "  2 pts",
      "  1 pts",
      "  0 pts")
  ))

## Score ripisylve
bornes_sco_rip <- data.frame(
  metrique_rip= "Score ripisylve",
  borne_inf = c(0,0.1, 0.3,0.5,0.7),
  borne_sup = c(0.1,0.3, 0.5, 0.7,1.5),
  couleurs  = c("#7F0000","red", "#FF7E38", "#44a611", "darkgreen" ),
  classe_libelle = c(
    "12 pts",
    "9 pts",
    "6 pts",
    "3 pts",
    "0 pts"),
  stringsAsFactors = FALSE) %>%
  dplyr::mutate(classe_libelle = factor(
    classe_libelle,
    levels = c(
      "12 pts",
      "9 pts",
      "6 pts",
      "3 pts",
      "0 pts")
  ))

bornes_Rip <- bind_rows(bornes_Tx_vnat,
                        bornes_sco_rip)
