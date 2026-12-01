flextable_Dfor <- function(data,
                           nom_HER2){
  
  res_Dfor <-  data %>%
    filter(NomHER2_modif==nom_HER2) %>% 
    select(
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Nb alt`,
      `Nb s/m`,
      Dfor,
      Station_ref,
      `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    arrange(SME_CD_DEPARTEMENT, `Nb alt`)
  
  table_res_Dfor<- flextable::flextable(res_Dfor) %>% 
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      Dfor = "Dfor",
      `Nb alt`= "Nb alternance faciès",
      `Nb s/m`= "Nb couple seuil-mouilles",
      `Modèle référence IMG`= "Modèle HER1"
    ) %>% 
    colformat_num(
      na_str = " - ") %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 3) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = "Station_ref", width = 0.8) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table_res_Dfor)
}

flextable_fines<- function(data,
                           nom_HER2){
  
  data_filtre <-  data %>%
    filter(NomHER2_modif==nom_HER2) %>% 
    distinct() %>% 
    mutate(
      note_tx_fine = case_when(
        `% fines` >= 80 ~ 0,
        `% fines` >= 40 ~ 5,
        `% fines` >= 20 ~ 2,
        TRUE ~ 0
      )
    )%>% 
    select(
      `% fines`,
      note_tx_fine,
      MobSub,
      Dsub,
      `Localisation station de mesure`,
      SME_CD_DEPARTEMENT,
      Station_ref,
      `Modèle référence IMG`
    ) 
  
  table_pct_fines_max <- flextable::flextable(data_filtre) %>% 
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      `Modèle référence IMG` = "Modèle HER1",
      note_tx_fine = "Note % fines"
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2.5) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = c("Station_ref","note_tx_fine"), width = 0.8) %>% 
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


flextable_Rip <- function(data,
                          nom_HER2){
  
  res_rip <-  data %>%
    filter(NomHER2_modif==nom_HER2) %>% 
    select(
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      `Score ripisylve`,
      `Tx vnat`,
      Rip,
      Station_ref,
      `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    arrange(SME_CD_DEPARTEMENT, `Score ripisylve`)
  
  
  table_res_rip<- flextable::flextable(res_rip) %>% 
    flextable::set_header_labels(
      `Localisation station de mesure` = "Station",
      Station_ref = "Référence ?",
      SME_CD_DEPARTEMENT = "Département",
      Rip = "Ripisylve",
      `Tx vnat`= "Taux végétation naturelle",
      `Modèle référence IMG` = "Modèle HER1"
    ) %>% 
    colformat_num(
      na_str = " - ") %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 0.8, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 3) %>% 
    flextable::width(j = "Modèle référence IMG", width = 1) %>% 
    flextable::width(j = "Station_ref", width = 0.8) %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(table_res_rip)
 
}
