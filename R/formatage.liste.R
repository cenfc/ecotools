#' Reformatage sous forme d'une liste propre de valeurs
#'
#' Reformate les valeurs d'une colonne sous la forme d'une liste propre
#' @name formatage.liste
#' @param data Jeu de données à traiter
#' @param colonne Colonne à traiter
#' @param format Format de sortie : sous forme d'une liste alphabétique simple (\code{liste_alph}) ou avec les effectifs (\code{liste_alph_n} - par défaut), sous forme d'une liste triée de manière décroissante simple (\code{liste_decroiss}) ou avec les effectifs (\code{liste_decroiss_n}), sous forme d'un tableau (\code{tableau})
#' @keywords donnees
#' @import glue
#' @import tidyverse
#' @export
#' @examples
#' data %>% formatage.liste("colonne")
#' starwars %>% formatage.liste("name")
#' starwars %>% names() %>% formatage.liste()
#' stations_exemple %>% formatage.liste("chsta_mo")

formatage.liste <- function(
    data,
    colonne = NA_character_,
    format = c("liste_alph_n", "liste_alph", "liste_decroiss", "liste_decroiss_n", "tableau"))
  {
  
  #### Évaluation des choix ####
  format <- match.arg(format)
  # denombrement <- FALSE
  # if(format %in% c("liste_alph_n", "liste_decroiss_n")) denombrement <- TRUE
  
  #### Test de cohérence ####
  if(!(any(class(data) %in% c("character", "data.frame", "numeric", "sf", "tibble")))) stop("Le jeu de données fourni doit être au format vecteur, data.frame, tibble ou sf")
  
  ##### Vérification du format de data #####
  format_entree <- "tableau"
  if(any(class(data) %in% c("character", "numeric"))) format_entree <- "vecteur"
  
  ##### Vérifications si dataframe en entrée #####
  if(format_entree == "tableau"){
    colonne <- formatage_parametre(colonne)
    if(is.na(colonne)) stop("Un nom de colonne doit être fourni")
    if(!(colonne %in% colnames(data))) stop(glue("Colonne '{colonne}' absente de l'objet fourni"))
  }
  
  #### Calculs ####
  ##### Mise en tableau si nécessaire #####
  if(format_entree == "vecteur"){
    data <- tibble(col = data)
    colonne = "col"
  }
  
  ##### Dédoublonnage et dénombrement #####
  # if(denombrement == TRUE){
    data <- 
      data %>% 
      group_by(.data[[colonne]]) %>% 
      count()
  # }
  
  ##### Tri #####
  data <- 
    data %>% 
    {if(format %in% c("tableau", "liste_alph", "liste_alph_n")) arrange(., .data[[colonne]]) else .} %>% 
    {if(format %in% c("liste_decroiss", "liste_decroiss_n")) arrange(., desc(n)) else .}

  ##### Éventuelle mise en liste #####
  if(format %in% c("tableau")){
    liste <- data
  }
  
  if(format %in% c("liste_alph", "liste_alph_n", "liste_decroiss", "liste_decroiss_n")){
    # Mise en forme de l'étiquette
    data <-
      data %>% 
      {if(format %in% c("liste_alph", "liste_decroiss")) mutate(., etiquette = .data[[colonne]]) else .} %>% 
      {if(format %in% c("liste_alph_n", "liste_decroiss_n")) mutate(., etiquette = glue("{.data[[colonne]]} ({n})")) else .}
    
    # Création de la liste à proprement parler
    liste <-
      data %>%
      pull(etiquette) %>% 
      glue_collapse(., sep = ', ', last = ' et ')
  }
  
  #### Sortie ####
  return(liste)

} # Fin de la fonction
