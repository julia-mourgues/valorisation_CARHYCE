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

#'Mettre en forme la grille de référence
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
      Station_ref_lib = "Référence modèle ?",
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
    flextable::width(j = "Modèle référence IMG", width = 1)
  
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

  table <- flextable::flextable(grouped_data) %>%
    flextable::set_header_labels(
      val_Appartenance = "Référence modèle ?",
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
    flextable::line_spacing(space = 0.6, part = "all") %>% 
    flextable::width(j = "Modèle référence IMG", width = 1.5)
  
  return(table)
}