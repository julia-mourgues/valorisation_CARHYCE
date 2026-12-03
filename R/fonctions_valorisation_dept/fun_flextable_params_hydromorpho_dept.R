flextable_params<- function(data){
  
  var_hydromorpho <- c(
    "Score ripisylve",
    "Pente ligne d'eau (‰)",
    "Rapport largeur/Profondeur Qb",
    "Débit plein bord (m3/s)",
    "Coefficient de sinuosité",
    "Puissance spécifique Qb (w/m2)"
  )
  
  dept_hydromorpho <- data %>% 
    select(
      `Localisation station de mesure`,
      all_of(var_hydromorpho)
    ) %>% 
    distinct() %>% 
    mutate(
      across(
        all_of(var_hydromorpho),
        as.numeric
      )
    ) %>% 
    arrange(`Localisation station de mesure`)
  
  annexe_params <- flextable::flextable(dept_hydromorpho) %>%
    flextable::set_header_labels(
      `Localisation station de mesure`= "Libelle station"
    ) %>% 
    flextable::fontsize(size = 7, part="body") %>%
    flextable::fontsize(size = 8, part = "header") %>% 
    flextable::bold(part = "header") %>% 
    flextable::line_spacing(space = 1, part = "all") %>% 
    flextable::width(j = "Localisation station de mesure", width = 2.2)  %>%
    flextable::width(j = c(
      "Score ripisylve",
      "Pente ligne d'eau (‰)",
      "Rapport largeur/Profondeur Qb",
      "Débit plein bord (m3/s)",
      "Coefficient de sinuosité",
      "Puissance spécifique Qb (w/m2)"
    ), width = 0.8)  %>%
    set_table_properties(layout = "fixed") %>% 
    flextable::padding(
      padding = 1.1,
      part = "all"
    )%>% 
    flextable::align(
      align = "left",
      part = "all"
    )
  
  return(annexe_params)
}