#' Créer un tableau présentant les proportions des fractions granulométriques
#' pour les stations CARHYCE étudiées.
#'
#' Les résultats sont organisés par station et mis en forme dans
#' un tableau flextable destiné à être intégré au rapport Word.
#'
#' @param data : table contenant les valeurs de fractions granulométriques.
#'
flextable_granulo_dept<- function(data){
  
  data_filtre <-  data %>%
    distinct() %>% 
    select(
      `Localisation station de mesure`,
      `Modèle référence IMG`,
      `% fines`,
      `% graviers-cailloux`,
      `% blocs-rochers`,
      Station_ref
    ) %>% 
    arrange(desc( `% fines`))
  
  table_pct_fines_max <- flextable::flextable(data_filtre) %>% 
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      `Modèle référence IMG` = "Modèle HER1"
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2.5) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1.2) %>% 
    flextable::width(j = c("Station_ref"), width = 0.8) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table_pct_fines_max)
}