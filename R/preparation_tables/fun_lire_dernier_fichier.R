#' Importer le fichier Operations le plus récent
#'
#' Recherche dans un répertoire le fichier de données Operations le plus
#' récent, identifié à partir de sa date présente dans le nom du fichier
#' (format `Operations_YYYY-MM-DD.csv`), puis l'importe sous forme de
#' tableau.
#'
#' Les colonnes sont importées au format caractère afin de préserver
#' les valeurs d'origine et d'éviter les conversions automatiques de type.
#'
#' @param chemin Chemin vers le répertoire contenant les fichiers
#'   `Operations_YYYY-MM-DD.csv`.
#'
#' @return Un tibble contenant les données du fichier Operations le plus
#'   récent.
#'
#' @examples
#' \dontrun{
#' operations <- lecture_dernier_fichier("C:/donnees/operations")
#' }
#' 
lecture_dernier_fichier <- function (chemin){
  
  #lister les fichiers Opérations qui sont dans le dossier
  fichiers <- list.files(
    chemin,
    pattern = "^Operations_\\d{4}-\\d{2}-\\d{2}\\.csv$",
    full.names = TRUE
  )
  
  #extraire les dates contenues dans le nom de fichier
  dates <- as.Date(
    stringr::str_extract(basename(fichiers), "\\d{4}-\\d{2}-\\d{2}")
  )
  
  #identifier le fichier le plus récent
  fichier_recent <- fichiers[which.max(dates)]
  
  #importer le fichier en mettant toutes les colonnes en character
  export <- readr::read_delim(
    fichier_recent,
    delim = ";",
    escape_double = FALSE,
    trim_ws = TRUE,
    col_types = cols(.default = col_character()))
  
  message("Fichier importé : ", basename(fichier_recent))
  
  return(export)
}