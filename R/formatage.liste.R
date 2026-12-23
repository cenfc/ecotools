#' Reformatage sous forme d'une liste propre de valeurs
#'
#' Reformate les valeurs d'une colonne sous la forme d'une liste propre
#' @name formatage.liste
#' @param data Jeu de données à traiter
#' @param colonne Colonne à traiter
#' @param format Format de sortie : sous forme d'une liste alphabétique simple (\code{liste_alph}) ou avec les effectifs (\code{liste_alph_n} - par défaut), sous forme d'une liste triée de manière décroissante simple (\code{liste_decroiss}) ou avec les effectifs (\code{liste_decroiss_n}), \code{aléatoire}, ou sous forme d'un tableau (\code{tableau})
#' @param n_max Nombre maximal de valeurs affichées (\code{250} par défaut)
#' @keywords donnees
#' @import glue
#' @import sf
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
    format = c("liste_alph_n", "liste_alph", "liste_decroiss", "liste_decroiss_n", "aléatoire", "tableau"),
    n_max = 250
    )
  {
  
  #### Évaluation des choix ####
  format <- match.arg(format)

  #### Test de cohérence ####
  if(n_max < 1) stop("n_max doit être positif")
  if(!(any(class(data) %in% c("character", "data.frame", "numeric", "sf", "tibble")))) stop("Le jeu de données fourni doit être au format vecteur, data.frame, tibble ou sf")
  if(data %>% length() == 0) stop("Absence de données en entrée")

  ##### Vérification du format de data #####
  format_entree <- "tableau"
  if(any(class(data) %in% c("character", "numeric"))) format_entree <- "vecteur"
  
  ##### Vérifications si dataframe en entrée #####
  if(format_entree == "tableau"){
    colonne <- formatage_parametre(colonne)
    if(is.na(colonne)) stop("Un nom de colonne doit être fourni")
    if(!(colonne %in% colnames(data))) stop(glue("Colonne '{colonne}' absente de l'objet fourni"))
  }
  
  #### Calculs ####
  ##### Mise en tableau si nécessaire #####
  if(format_entree == "vecteur"){
    data <- tibble(col = data)
    colonne <- "col"
  }
  
  ##### Éventuel retrait de la géométrie #####
    data <- 
      data %>% 
      st_drop_geometry()
    
  ##### Dédoublonnage et dénombrement #####
    data <- 
      data %>% 
      filter_out(is.na(.data[[colonne]])) %>% 
      group_by(.data[[colonne]]) %>% 
      count() %>% 
      ungroup()
  
  ##### Tri #####
  data <- 
    data %>% 
    {if(format %in% c("tableau", "liste_alph", "liste_alph_n")) arrange(., .data[[colonne]]) else .} %>% 
    {if(format %in% c("liste_decroiss", "liste_decroiss_n")) arrange(., desc(n)) else .}
  
  ##### Filtrage #####
  data_v2 <- 
    data %>% 
    {if(format %in% c("liste_alph_n", "liste_alph", "liste_decroiss", "liste_decroiss_n", "tableau")) filter(., row_number() <= n_max) else .} %>% 
    {if(format %in% c("aléatoire")) slice_sample(., n = n_max) else .}

  ##### Éventuelle mise en liste #####
  if(format %in% c("tableau")){
    liste <- data_v2
  }
  
  if(format %in% c("liste_alph", "liste_alph_n", "liste_decroiss", "liste_decroiss_n", "aléatoire")){
    # Mise en forme de l'étiquette
    data_v2 <-
      data_v2 %>% 
      {if(format %in% c("liste_alph", "liste_decroiss", "aléatoire")) mutate(., etiquette = .[[colonne]]) else .} %>% 
      {if(format %in% c("liste_alph_n", "liste_decroiss_n")) mutate(., etiquette = glue("{.[[colonne]]} ({n})")) else .}
    
    # Création de la liste à proprement parler
    liste <-
      data_v2 %>%
      pull(etiquette) %>% 
      glue_collapse(., sep = ', ', last = ' et ')
    
    if(data_v2 %>% nrow() == 0) liste <- glue("aucun identifiant disponible dans la colonne {colonne} : uniquement des NA")
  }
  
  if(data %>% nrow() > n_max & format %in% c("liste_alph", "liste_alph_n")) message(glue("Attention, seules les {n_max} premières valeurs sont affichées de manière alphabétique (total de {data %>% nrow()}) :"))
  if(data %>% nrow() > n_max & format %in% c("liste_decroiss", "liste_decroiss_n")) message(glue("Attention, seules les {n_max} premières valeurs sont affichées de manière décroissante (total de {data %>% nrow()}) :"))
  if(data %>% nrow() > n_max & format %in% c("aléatoire")) message(glue("Attention, seules les {n_max} premières valeurs sont affichées de manière aléatoire (total de {data %>% nrow()}) :"))
    
  #### Sortie ####
  return(liste)

} # Fin de la fonction
