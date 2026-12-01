lecture_dernier_fichier <- function (chemin){
  
  
  fichiers <- list.files(
    chemin,
    pattern = "^Operations_\\d{4}-\\d{2}-\\d{2}\\.csv$",
    full.names = TRUE
  )
  
  dates <- as.Date(
    stringr::str_extract(basename(fichiers), "\\d{4}-\\d{2}-\\d{2}")
  )
  
  fichier_recent <- fichiers[which.max(dates)]
  
  export <- readr::read_delim(
    fichier_recent,
    delim = ";",
    escape_double = FALSE,
    trim_ws = TRUE,
    col_types = cols(.default = col_character()))
  
  message("Fichier importé : ", basename(fichier_recent))
  
  return(export)
}