#' Créer un tableau présentant les proportions des classes Corine Land Cover
#' pour les stations CARHYCE étudiées.
#'
#' Les résultats sont organisés par station et mis en forme dans
#' un tableau flextable destiné à être intégré au rapport Word.
#'
#' @param data : table contenant les proportions de classes
#'
flextable_CLC <- function(data_dept) {
  
  detail_CLC <- data_dept %>% 
    select(
      SME_LB_STATION_MESURE_EAUX_SURFACE,
      label2_fr,
      pct
    ) %>% 
    mutate(pct=round(pct,2)) %>% 
    group_by(
             SME_LB_STATION_MESURE_EAUX_SURFACE) %>% 
    dplyr::slice_max(
      order_by = pct,
      n = 3,
      with_ties = FALSE
    ) %>% 
    dplyr::ungroup() %>% 
    arrange(SME_LB_STATION_MESURE_EAUX_SURFACE)
  
  grouped_data <- flextable::as_grouped_data(
    detail_CLC,
    groups = "SME_LB_STATION_MESURE_EAUX_SURFACE"
  )
  
  lignes_groupe <- which(grouped_data$SME_LB_STATION_MESURE_EAUX_SURFACE != "")
  
  
  annexe_CLC <- flextable::flextable(grouped_data) %>%
    flextable::bg(
      i = lignes_groupe,
      bg = "#F2F2F2",
      part = "body"
    ) %>%
    flextable::bold(
      i = lignes_groupe,
      j = "SME_LB_STATION_MESURE_EAUX_SURFACE",
      bold = TRUE,
      part = "body"
    ) %>%
    flextable::set_header_labels(
      SME_LB_STATION_MESURE_EAUX_SURFACE= "Libelle station",
      label2_fr = "Classe d'occupation du sol",
      pct = "Pourcentage"
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(i = lignes_groupe, size = 7.5, part="body") %>%
    flextable::fontsize( size = 8, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.9, part = "all") %>% 
    flextable::width(j = "SME_LB_STATION_MESURE_EAUX_SURFACE", width = 3.5)  %>%
    flextable::width(j = "label2_fr", width = 2.2)  %>%
    set_table_properties(layout = "fixed") %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(annexe_CLC)
}