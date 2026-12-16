#' Duplication de lignes dans un dataframe
#'
#' Cette fonction permet de dupliquer des lignes au sein d'un dataframe, en modifiant une valeur clé
#' @name df_duplication
#' @param data Jeu de données à travailler
#' @param champ Champ/colonne à analyser
#' @param valeur_source Valeur de \code{champ} à dupliquer
#' @param valeur_cible Valeur de \code{champ} de remplacement
#' @import dplyr
#' @import glue
#' @import tibble
#' @keywords Données
#' @export
#' @examples
#' df_duplication(expertises_generalites_v2, "num_polygone", "25042AR002-1", "25042AR002-2")
#' df_duplication(expertises_generalites_v2, "num_polygone", "25042AR002", "25042AR002-2")

df_duplication <- function(data, 
                           champ = NA_character_, 
                           valeur_source = NA_character_, 
                           valeur_cible = NA_character_
                           ){
  
  #### Évaluation des choix ####
  # format <- match.arg(format)
  
  #### Test de cohérence ####
  if(!(any(class(data) %in% c("data.frame", "sf", "tibble")))) stop("Le jeu de données fourni doit être au format data.frame, tibble ou sf")
  if(champ %>% formatage_parametre() %>% is.na()) stop("Le paramètre 'champ' doit contenir une valeur")
  if(champ %in% names(data) == FALSE) stop(glue("Le champ '{champ}' doit exister dans le jeu de données fourni"))
  if(valeur_source %>% formatage_parametre() %>% is.na()) stop("Le paramètre 'valeur_source' doit contenir une valeur")
  if(valeur_cible %>% formatage_parametre() %>% is.na()) stop("Le paramètre 'valeur_cible' doit contenir une valeur")
  
  #### Extraction ####
  lignes_a_dupliquer <-
    data %>% 
    rowid_to_column("position") %>%
    filter(.data[[champ]] == valeur_source)
  
  #### Vérification ####
  if(lignes_a_dupliquer %>% nrow() == 0) message("Pas de ligne correspondante")
  if(lignes_a_dupliquer %>% nrow() > 1) message("Plusieurs lignes correspondantes")
  
  #### Calcul ####
  if(lignes_a_dupliquer %>% nrow() == 0){data_modif <- data}
  if(lignes_a_dupliquer %>% nrow() > 0){
  position <- min(lignes_a_dupliquer$position)
  
  lignes_a_dupliquer_modif <- 
    lignes_a_dupliquer %>% 
    select(-position) %>% 
    # mutate(.data[[champ]] = valeur_cible)
    mutate(!!champ := valeur_cible)
  
  data_modif <-
    data %>% 
    add_row(lignes_a_dupliquer_modif, .after = position) # %>% 
    # rowid_to_column("position") %>% # outil temporaire de vérification
    # filter(.data[[champ]] %in% c(valeur_source, valeur_cible)) # outil temporaire de vérification
  }

  #### Sortie ####
  return(data_modif)
}