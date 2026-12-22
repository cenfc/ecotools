#' Recherche de doublons de lignes sur un champ particulier dans un dataframe
#'
#' Cette fonction permet de rechercher les éventuels doublons liés à une colonne dans un dataframe/sf, en optimisant les temps de calculs en cas d'objet géométrique
#' @name df_doublons
#' @param data Jeu de données à travailler
#' @param champ Champ/colonne à analyser
#' @import dplyr
#' @import glue
#' @import sf
#' @keywords Données
#' @export
#' @examples
#' df_doublons(expertises_generalites_v2, "num_polygone")

df_doublons <- function(data, 
                           champ = NA_character_
                           ){
  
  #### Évaluation des choix ####
  # format <- match.arg(format)
  
  #### Test de cohérence ####
  if(!(any(class(data) %in% c("data.frame", "sf", "tibble")))) stop("Le jeu de données fourni doit être au format data.frame, tibble ou sf")
  if(champ %>% formatage_parametre() %>% is.na()) stop("Le paramètre 'champ' doit contenir une valeur")
  if(champ %in% names(data) == FALSE) stop(glue("Le champ '{champ}' doit exister dans le jeu de données fourni"))
  
  #### Extraction ####
  # On repère les valeurs dupliquées SANS la géométrie
  cles_doublons <- 
    data %>%
    sf::st_drop_geometry() %>%   # no-op sur un data.frame classique
    count(across(all_of(champ))) %>%
    filter(n > 1) %>% 
    select(-n)
  
  # On récupère les lignes d'origine (géométrie conservée)
  data_modif <-
    data %>%
    inner_join(cles_doublons, by = champ)

  #### Sortie ####
  return(data_modif)
}