table_extreme_parametre <- function( data,
                                     nom_HER2,
                                     nb_extreme){
  
  data_filtre<- data %>%
    filter(NomHER2_modif == nom_HER2) 
  
  
  data_LM <- data_filtre%>%
    select(`Largeur mouillée Qb (m)`,
           `Résidu standardisé modèle largeur mouillée Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref, 
           `Modèle référence IMG`
           ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle largeur mouillée Qb`) %>% 
    mutate(
      parametre = "Largeur mouillée Qb (m)",
      valeur_param = `Largeur mouillée Qb (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  data_pente <- data_filtre%>%
    select(`Pente ligne d'eau (‰)`,
           `Résidu standardisé modèle pente ligne d'eau`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle pente ligne d'eau`) %>% 
    mutate(
      parametre = "Pente ligne d'eau (‰)",
      valeur_param = `Pente ligne d'eau (‰)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  data_prof_max<- data_filtre%>%
    select(`Profondeur maximum Qb (m)`,
           `Résidu standardisé modèle profondeur Qb`,,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle profondeur Qb`) %>% 
    mutate(
      parametre = "Profondeur maximum Qb (m)",
      valeur_param = `Profondeur maximum Qb (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  data_prof_mouilles<- data_filtre%>%
    select(`Profondeur moyenne des mouilles (m)`,
           `Résidu standardisé modèle profondeur mouilles`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle profondeur mouilles`) %>% 
    mutate(
      parametre = "Profondeur moyenne des mouilles (m)",
      valeur_param = `Profondeur moyenne des mouilles (m)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  data_rapport_LP<- data_filtre%>%
    select(`Rapport largeur/Profondeur Qb`,
           `Résidu standardisé modèle rapport largeur/profondeur Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle rapport largeur/profondeur Qb`) %>% 
    mutate(
      parametre = "Rapport largeur/Profondeur Qb",
      valeur_param = `Rapport largeur/Profondeur Qb`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  data_surf_mouillee<- data_filtre%>%
    select(`Surface mouillée Qb (m2)`,
           `Résidu standardisé modèle surface mouillée Qb`,
           SME_CD_DEPARTEMENT,
           `Localisation station de mesure`,
           Station_ref,
           `Modèle référence IMG`
    ) %>% 
    distinct() %>% 
    rename(valeur_residu = `Résidu standardisé modèle surface mouillée Qb`) %>% 
    mutate(
      parametre = "Surface mouillée Qb (m2)",
      valeur_param = `Surface mouillée Qb (m2)`,
      residu_abs = abs(valeur_residu)
    ) %>%
    slice_max(residu_abs, n = nb_extreme)%>%
    select(
      parametre,
      valeur_residu,
      valeur_param,
      SME_CD_DEPARTEMENT,
      `Localisation station de mesure`,
      Station_ref,
      `Modèle référence IMG`
    ) %>%
    arrange(desc(valeur_residu))
  
  table_finale <- bind_rows(
    data_LM,
    data_pente,
    data_prof_max,
    data_prof_mouilles,
    data_rapport_LP,
    data_surf_mouillee
  )
  
  header_labs <- list(
    SME_CD_DEPARTEMENT = "Dept",
    `Localisation station de mesure` = "Station",
    Station_ref = "Référence modèle",
    `Modèle référence IMG`= "Modèle HER1",
    valeur_residu = "Ecart tendance",
    valeur_param = "Valeur parametre",
    parametre = "Paramètre"
  )
  
  grouped_data <- flextable::as_grouped_data(
    table_finale,
    groups = "parametre"
  )
  
  lignes_groupe <- which(grouped_data$parametre != "")
  
  table<- flextable::flextable(grouped_data) %>% 
    flextable::bg(
      i = lignes_groupe,
      bg = "#F2F2F2",
      part = "body"
    ) %>%
    flextable::bold(
      i = lignes_groupe,
      j = "parametre",
      bold = TRUE,
      part = "body"
    ) %>%
    flextable::set_header_labels(values = header_labs) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(i = lignes_groupe, size = 7.5, part="body") %>%
    flextable::fontsize( size = 7, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2.7) %>% 
    flextable::width(j = c("Station_ref","valeur_residu", "valeur_param"), width = 0.6) %>% 
    flextable::width(j = "parametre", width = 1.5) %>%   
    flextable::width(j = "Modèle référence IMG", width = 1) %>%   
    flextable::width(j = "SME_CD_DEPARTEMENT", width = 0.6) %>% 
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
