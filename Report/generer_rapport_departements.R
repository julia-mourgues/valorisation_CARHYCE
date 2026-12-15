#'Script permettant de générer les rapport de valorisation par département en 
#'une seule fois
#'
library(rmarkdown)

#liste des départements
departements <- tibble::tribble(
  ~code, ~libelle,
  "14", "Calvados",
  "27", "Eure",
  "50", "Manche",
  "61", "Orne",
  "76", "Seine-Maritime"
)

#boucle pour générer un rapport pour chaque département de la liste
for(i in seq_len(nrow(departements))){
  
  dep <- departements$code[i]
  lib <- departements$libelle[i]
  
  rmarkdown::render(
    input = here::here(
      "Report",
      "Valorisation_departement.Rmd"
    ),
    params = list(
      code_departement = dep,
      libelle_departement = lib
    ),
    output_file = file.path(
      #dossier dans lequel le rapport sera générer
      "R:/Public/04_SRC/CARHYCE/CDD/4_Valorisation/5_Rapports/Départements",
      #nom du fichier .docx contenant le code du département
      paste0(
        "rapport_a_completer_",
        dep,
        ".docx"
      )
    ),
    envir = new.env()
  )
}