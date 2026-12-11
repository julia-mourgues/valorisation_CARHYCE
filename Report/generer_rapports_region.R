#'Script permettant de générer les rapports de valorisation pour la région en 
#'précisant le dossier de sortie
#'
library(rmarkdown)

#'Rapport 1: données PRHYMO de l'USRA la plus proche
rmarkdown::render(
  here::here(
    "Report",
    "Valorisation_region_HER2_usra_seul.Rmd"
  ),
  output_file = file.path(
    "R:/Public/04_SRC/CARHYCE/CDD/4_Valorisation/5_Rapports/Région_HER2",
    "Valorisation_region_HER2_usra_seul_a_completer.docx"
  )
)


#'Rapport 2: données PRHYMO de l'USRA la plus proche + USRA amont
rmarkdown::render(
  here::here(
    "Report",
    "Valorisation_region_HER2_usra_amont.Rmd"
  ),
  output_file = file.path(
    "R:/Public/04_SRC/CARHYCE/CDD/4_Valorisation/5_Rapports/Région_HER2",
    "Valorisation_region_HER2_usra_amont_a_completer.docx"
  )
)

