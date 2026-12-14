#' Ensemble de fonctions permettant de mettre en forme les tables en utilisant la fonction
#'  {flextable}
#'  
#'créer la table contenant les bornes des classes des indices
#' @param bornes : table contenant les bornes des classes des indices
#' @param note : vecteur contenant les classes des indices
#' @importFrom magrittr  %>% 
#' 
#' @examples 
#' \dontrun{
#' ref_IHC <- creation_table_ref(
#'    bornes_IHC,
#'    note = c(
#'    "IHC < 0.20",
#'    "0.20 ≤ IHC < 0.35",
#'    "0.35 ≤ IHC < 0.50",
#'    "0.50 ≤ IHC < 0.65",
#'    "0.65 ≤ IHC"))
#'        }
creation_table_ref <- function(bornes, 
                               note){
  
  ref_indice <- data.frame(
    note = note,
    ecart = bornes$classe_libelle,
    stringsAsFactors = FALSE) %>% 
    dplyr::arrange(ecart)
  
}

#' Mettre en forme la grille de référence
#' @param palette : table contenant les couleurs associées aux classes d'écart
#' @param data : table contenant les bornes des classes des indices
#' @importFrom magrittr  %>%  
#' 
#' @examples 
#' \dontrun{
#' table_IHC <- mef_table_ref(data=ref_IHC,
#'    palette = palette_ecart_IHC)
#'        }
mef_table_ref<- function(palette,
                        data){
  
  table_ref <- flextable::flextable(data) %>% 
    flextable::set_header_labels(
      note = "Note",
      ecart = "Écart à la référence"
    ) %>% 
    flextable::fontsize(size = 9, part="body") %>%
    flextable::fontsize(size = 9, 
             part = "header") %>% 
    flextable::bold(part = "header") %>%
    flextable::width(j = "note", width = 1.5) %>%
    flextable::width(j = "ecart", width = 2) %>% 
    flextable::line_spacing(space = 0.8, part = "all")%>%
    flextable::color(
      j = "ecart",
      color = palette[as.character(data$ecart)]
    )
  
  return(table_ref)
  
}

#'mettre en forme la table contenant la grille de référence et le nombre de station
#'par classe
#' @param palette : table contenant les couleurs associées aux classes d'écart
#' @param data : table contenant les bornes des classes des indices
#' @param lib_note : chaine de charactère permettant de renommer la variable note
#' @importFrom magrittr  %>%  
#' 
#' @examples 
#' \dontrun{
#' table_n_sta_note <- mef_n_sta_note(data = n_sta_note_IMG,
#'    palette= palette_ecart_IMG,
#'    lib_note= "Note IMG")
#'}
#'
mef_n_sta_note <- function(data,
                           palette,
                           lib_note){
  
  table<-flextable::flextable(data) %>% 
    flextable::set_header_labels(
      note = lib_note,
      ecart = "Classe",
      n_station= "Nombre stations"
    ) %>% 
    flextable::fontsize(size = 8, part="body") %>%
    flextable::fontsize(size = 9, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "ecart", width = 1)%>% 
    flextable::width(j = "note", width = 1.3)%>%
    flextable::width(j = "n_station", width = 1.3)%>%
    flextable::color(
      j = "ecart",
      color = palette[as.character(data$ecart)]
    )
  
  return(table)
}

#'Mettre en forme la table contenant les statistiques de l'indice par hydroécorégion 
#' @param data : table contenant les statistiques déjà calculées pour l'indice
#' @importFrom magrittr  %>%  
#' 
#' @examples 
#' \dontrun{
#' table_stat_IMG_HER <- mef_stat_HER1(data=stat_IMG_HER1)
#' }
#'
mef_stat_HER1 <- function(data){
  
  table <- flextable::flextable(data) %>% 
    flextable::set_header_labels(
      Station_ref_lib = "Référence modèle",
      `Modèle référence IMG`= "HER1",
      med = "Médiane",
      mean = "Moyenne",
      sd= "Ecart-type",
      Q1 = "1er quartile",
      Q3 = "3eme quartile",
      n_value = "Nombre valeurs"
    ) %>% 
    flextable::fontsize(size = 8, part="body") %>%
    flextable::fontsize(size = 9, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    ) %>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table)
}

#' Mettre en forme la table contenant les statistiques de l'IHC par hydroécorégion 
#' et par réseau de station
#' @param data : table contenant les statistiques déjà calculées pour l'indice
#' @importFrom magrittr  %>%  
#' 
#' @examples 
#' \dontrun{
#'table_stat_IMG_HER_reseaux <- mef_stat_HER1_reseaux(data=stat_IMG_HER1_reseaux)
#'}
#'
mef_stat_HER1_reseaux <- function(data){
  
  data2 <- data %>% 
    dplyr::arrange(
      `Modèle référence IMG`,
      val_Appartenance)
  
  grouped_data <- flextable::as_grouped_data(
    data2,
    groups = "Modèle référence IMG"
  )
  
  lignes_groupe <- which(grouped_data$`Modèle référence IMG` != "")

  table <- flextable::flextable(grouped_data) %>%
    flextable::bg(
      i = lignes_groupe,
      bg = "#F2F2F2",
      part = "body"
    ) %>%
    flextable::bold(
      i = lignes_groupe,
      j = "Modèle référence IMG",
      bold = TRUE,
      part = "body"
    ) %>%
    flextable::set_header_labels(
      val_Appartenance = "Référence modèle",
      `Modèle référence IMG`= "HER1",
      med = "Médiane",
      mean = "Moyenne",
      sd= "Ecart-type",
      Q1 = "1er quartile",
      Q3 = "3eme quartile",
      n_value = "Nombre valeurs"
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(i = lignes_groupe, size = 7.5, part="body") %>%
    flextable::fontsize(size = 8, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Modèle référence IMG", width = 1.5) %>% 
    flextable::width(j = "val_Appartenance", width = 1)  %>%
    width(j = c("med", "mean", "sd", "Q1", "Q3"), width = 0.7) %>%
    width(j = "n_value", width = 0.9) %>%
    set_table_properties(layout = "fixed") %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table)
}

#' Mettre en forme la table contenant les résultats des 6 métriques de l'IHC
#' @param data : table contenant les résultats d'IHC et ses métriques
#' @param nom_HER2 : nom de l'HER2 étudiée
#' @importFrom magrittr  %>%  
#'
mef_table_stations_note <- function(data,
                                    nom_HER2){
  
  data_filtre <- data %>% 
    select(
      NomHER2_modif,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Modèle référence IMG`,
      IHC,
      `Classe IHC`,
      GH,
      Dfor,
      Dsub,
      Rip,
      Hab,
      Art,
      Station_ref
      ) %>% 
    filter(NomHER2_modif==nom_HER2) %>% 
    arrange(SME_CD_DEPARTEMENT,
            IHC) %>% 
    select(-NomHER2_modif)
  
  couleur_niveau_IHC <- dplyr::case_when(
    data_filtre$`Classe IHC` == "tres faible" ~ "darkgreen",
    data_filtre$`Classe IHC` == "faible" ~ "#44a611",
    data_filtre$`Classe IHC` == "moyen" ~ "orange",
    data_filtre$`Classe IHC` == "fort" ~ "red",
    data_filtre$`Classe IHC` == "tres fort" ~  "#7F0000",
    TRUE ~ "black"
  )

  table <- flextable::flextable(data_filtre) %>% 
    flextable::set_header_labels(
      SME_CD_DEPARTEMENT= "Dept",
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence modèle",
      `Modèle référence IMG`= "Modèle HER1",
      GH= "Géométrie",
      Dfor= "Formes",
      Dsub = "Substrat",
      Hab="Habitats",
      Rip= "Ripisylve",
      Art= "Artificialité berges"
    ) %>% 
    color(
      j = "Classe IHC",
      color = couleur_niveau_IHC
    ) %>% 
    colformat_num(
      na_str = " - ") %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2) %>% 
    flextable::width(j = "Station_ref", width = 0.6) %>% 
    flextable::width(j = c("SME_CD_DEPARTEMENT", "IHC"), width = 0.4) %>%
    flextable::width(j = "Classe IHC", width = 0.6) %>%
    width(j = c("Dfor", "Dsub", "Hab", "Rip"), width = 0.45) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
    
    
  
  return(table)
}



#' Mettre en forme la table contenant les stations dont la classe d'écart IHC 
#' est "moyen", "fort" ou "tres fort"
#' @param data : table contenant les résultats d'IHC et ses métriques
#' @param nom_HER2 : nom de l'HER2 étudiée
#' @param var_indice : indice étudié (IMG ou IHC)
#' @param var_classe_indice : nom de la variable contenant les classes de l'indice étudié
#' @importFrom magrittr  %>%  
#'
mef_table_sta_extremes_indice<- function(data,
                                    nom_HER2,
                                    var_indice,
                                    var_classe_indice){
  
  data_filtre <- data %>%
    select(
      all_of(var_classe_indice),
      all_of(var_indice),
      NomHER2_modif,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    distinct() %>%
    filter(
      NomHER2_modif == nom_HER2,
      .data[[var_classe_indice]] %in% c("moyen", "fort", "tres fort")
    ) %>%
    arrange(desc(.data[[var_indice]])) %>%
    select(-NomHER2_modif)
  
  couleur_niveau <- dplyr::case_when(
    data_filtre[[var_classe_indice]] == "moyen" ~ "orange",
    data_filtre[[var_classe_indice]] == "fort" ~ "red",
    data_filtre[[var_classe_indice]] == "tres fort" ~  "#7F0000"
  )
  
  table <- flextable::flextable(data_filtre) %>% 
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence modèle",
      SME_CD_DEPARTEMENT = "Département",
      `Modèle référence IMG`= "Modèle HER1"
    ) %>% 
    color(
      j = var_classe_indice,
      color = couleur_niveau
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 3) %>% 
    flextable::width(j = "Station_ref", width = 0.8) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = var_classe_indice, width = 0.6) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  
  return(table)
}