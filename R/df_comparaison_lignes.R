#' Comparaison de lignes entre deux dataframes
#'
#' Cette fonction permet de comparer les lignes au sein de deux dataframes, ainsi que de dénombrer les éventuels doublons au sein de chaque table
#' @name df_comparaison_lignes
#' @param data_1 Jeu de données 1 à comparer
#' @param champ_1 Nom du champ concerné dans le jeu de données 1
#' @param table_2 Nom de la table 2 concernée, sans le schéma
#' @param champ_2 Nom du champ concerné dans le jeu de données 2
#' @param data_2 Jeu de données 2 à comparer
#' @param n_max Nombre maximal de valeurs affichées (\code{250} par défaut)
#' @param na_dans_1 Lignes contenant des NA dans le champ du jeu de données 1
#' @param na_dans_2 Lignes contenant des NA dans le champ du jeu de données 2
#' @param doublons_dans_1 Lignes contenant des doublons dans le champ du jeu de données 1
#' @param doublons_dans_2 Lignes contenant des doublons dans le champ du jeu de données 2
#' @param communs Lignes communes entre les 2 jeux de données pour les champs 1 et 2
#' @param lignes_de_1_absentes_de_2 Lignes présentes dans le jeu de données 1 et absentes du jeu de données 2
#' @param lignes_de_2_absentes_de_1 Lignes présentes dans le jeu de données 2 et absentes du jeu de données 1
#' @import cli
#' @import dplyr
#' @import glue
#' @import purrr
#' @import rlang
#' @keywords Données
#' @export
#' @examples
#' df_comparaison_lignes(expertises_generalites_v2, "num_polygone", zh_v2, "id_zh")

df_comparaison_lignes <- function(
                           table_1 = NA_character_,
                           champ_1 = NA_character_,
                           table_2 = NA_character_,
                           champ_2 = NA_character_,
                           n_max = 250,
                           na_dans_1 = TRUE,
                           na_dans_2 = TRUE,
                           doublons_dans_1 = TRUE,
                           doublons_dans_2 = TRUE,
                           communs = TRUE,
                           lignes_de_1_absentes_de_2 = TRUE,
                           lignes_de_2_absentes_de_1 = TRUE
                           ){
  
  #### Évaluation des choix ####
  # format <- match.arg(format)
  
  #### Préparation des données ####
  # table_1 <- table_1 %>% formatage_parametre()
  champ_1 <- champ_1 %>% formatage_parametre()
  # table_2 <- table_2 %>% formatage_parametre()
  champ_2 <- champ_2 %>% formatage_parametre()
  
  #### Test de cohérence ####
  if(!(any(class(table_1) %in% c("data.frame", "sf", "tibble")))) stop("Le jeu de données table_1 fourni doit être au format data.frame, tibble ou sf")
  if(!(any(class(table_2) %in% c("data.frame", "sf", "tibble")))) stop("Le jeu de données table_2 fourni doit être au format data.frame, tibble ou sf")
  # if(is.na(table_1) == TRUE) stop("Un nom de table_1 non vide doit être fourni")
  if(is.na(champ_1) == TRUE) stop("Un nom de champ_1 non vide doit être fourni")
  # if(is.na(table_2) == TRUE) stop("Un nom de table_2 non vide doit être fourni")
  if(is.na(champ_2) == TRUE) stop("Un nom de champ_2 non vide doit être fourni")
  
  if(champ_1 %in% names(table_1) == FALSE) stop(glue("Le champ {champ_1} est absent de la table_1"))
  if(champ_2 %in% names(table_2) == FALSE) stop(glue("Le champ {champ_2} est absent de la table_2"))
  
  #### Contexte ####
  table_1_n <- table_1 %>% st_drop_geometry() %>% nrow()
  table_2_n <- table_2 %>% st_drop_geometry() %>% nrow()
  table_1_distinct_n <- table_1 %>% st_drop_geometry() %>% pull(champ_1) %>% n_distinct()
  table_2_distinct_n <- table_2 %>% st_drop_geometry() %>% pull(champ_2) %>% n_distinct()
  
  #### na_dans_1 ####
  if(na_dans_1 == TRUE){
    lignes_na_1 <- table_1 %>% filter(is.na(.data[[champ_1]]))
    lignes_na_1_n <- lignes_na_1 %>% nrow()
    
    if(lignes_na_1_n == 0) cli_alert_info("Présence de 0 ligne de table_1 contenant des NA (/{table_1_distinct_n} valeurs distinctes)")
    if(lignes_na_1_n != 0) cli_alert_warning("Présence de {lignes_na_1_n} ligne{qty(if(lignes_na_1_n == 0) 1 else lignes_na_1_n)}{?s} de table_1 contenant des NA (/{table_1_distinct_n} valeurs distinctes)")
  }  
  
  #### na_dans_2 ####
  if(na_dans_2 == TRUE){
    lignes_na_2 <- table_2 %>% filter(is.na(.data[[champ_2]]))
    lignes_na_2_n <- lignes_na_2 %>% nrow()
    
    if(lignes_na_2_n == 0) cli_alert_info("Présence de 0 ligne de table_2 contenant des NA (/{table_2_distinct_n} valeurs distinctes)")
    if(lignes_na_2_n != 0) cli_alert_warning("Présence de {lignes_na_2_n} ligne{qty(if(lignes_na_2_n == 0) 1 else lignes_na_2_n)}{?s} de table_2 contenant des NA (/{table_2_distinct_n} valeurs distinctes)")
  }  
  
  #### doublons_dans_1 ####
  if(doublons_dans_1 == TRUE){
    lignes_dupliquees_1 <- table_1 %>% df_doublons(champ_1)
    lignes_dupliquees_1_n <- lignes_dupliquees_1 %>% st_drop_geometry() %>% count() %>% pull(n)
    
    if(lignes_dupliquees_1_n != 0) cli_alert_warning("Présence de {lignes_dupliquees_1_n}/{table_1_n} lignes dupliquées dans table_1 : {formatage.liste(lignes_dupliquees_1 %>% distinct(across(all_of(champ_1))) %>% pull(1), champ_1, 'liste_alph', n_max = n_max)}")
  }
  
  #### doublons_dans_2 ####
  if(doublons_dans_2 == TRUE){
    lignes_dupliquees_2 <- table_2 %>% df_doublons(champ_2)
    lignes_dupliquees_2_n <- lignes_dupliquees_2 %>% st_drop_geometry() %>% count() %>% pull(n)
    
    if(lignes_dupliquees_2_n != 0) cli_alert_warning("Présence de {lignes_dupliquees_2_n}/{table_2_n} lignes dupliquées dans table_2 : {formatage.liste(lignes_dupliquees_2 %>% distinct(across(all_of(champ_2))) %>% pull(1), champ_2, 'liste_alph', n_max = n_max)}")
  }
  
  #### communs ####
  if(communs == TRUE){
    lignes_communes <-
      table_1 %>% 
      filter(.data[[champ_1]] %in% table_2[[champ_2]])
    lignes_communes_n <- lignes_communes %>% st_drop_geometry() %>% nrow()
    lignes_communes_distinct_n <- lignes_communes %>% st_drop_geometry() %>% pull(champ_1) %>% n_distinct()
    
    if(lignes_communes_n == 0) cli_alert_info("Absence de lignes communes entre table_1 (/{table_1_distinct_n} valeurs distinctes) et table_2 (/{table_2_distinct_n} valeurs distinctes)")
    if(lignes_communes_n != 0 & lignes_communes_n <= n_max) cli_alert_warning("Présence de {lignes_communes_n} lignes communes entre table_1 (/{table_1_distinct_n} valeurs distinctes) et table_2 (/{table_2_distinct_n} valeurs distinctes) : {formatage.liste(lignes_communes, champ_1, 'liste_alph', n_max = n_max)}")
    if(lignes_communes_n != 0 & lignes_communes_n > n_max) cli_alert_warning("Présence de {lignes_communes_n} lignes communes entre table_1 (/{table_1_distinct_n} valeurs distinctes) et table_2 (/{table_2_distinct_n} valeurs distinctes) : {formatage.liste(lignes_communes, champ_1, 'aléatoire', n_max = n_max)}")
  }
  
  #### lignes_de_1_absentes_de_2 ####
  if(lignes_de_1_absentes_de_2 == TRUE){
    lignes_manquantes_sens_1 <-
      table_1 %>% 
      filter_out(.data[[champ_1]] %in% table_2[[champ_2]])
    lignes_manquantes_sens_1_n <- lignes_manquantes_sens_1 %>% nrow()

    if(lignes_manquantes_sens_1_n == 0) cli_alert_info("Absence de lignes de table_1 (/{table_1_distinct_n} valeurs distinctes) absentes de table_2 (/{table_2_distinct_n} valeurs distinctes)")
    if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_1_n <= n_max) cli_alert_warning("Présence de {lignes_manquantes_sens_1_n}/{table_1_n} lignes dans table_1 absentes de table_2 : {formatage.liste(lignes_manquantes_sens_1, champ_1, 'liste_alph', n_max = n_max)}")
    if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_1_n > n_max) cli_alert_warning("Présence de {lignes_manquantes_sens_1_n}/{table_1_n} lignes dans table_1 absentes de table_2 : {formatage.liste(lignes_manquantes_sens_1, champ_1, 'aléatoire', n_max = n_max)}")
  }
  
  #### lignes_de_2_absentes_de_1 ####
  if(lignes_de_2_absentes_de_1 == TRUE){
    lignes_manquantes_sens_2 <-
    table_2 %>% 
    filter_out(.data[[champ_2]] %in% table_1[[champ_1]])
    lignes_manquantes_sens_2_n <- lignes_manquantes_sens_2 %>% nrow()
    
    if(lignes_manquantes_sens_2_n == 0) cli_alert_info("Absence de lignes de table_2 (/{table_2_distinct_n} valeurs distinctes) absentes de table_1 (/{table_1_distinct_n} valeurs distinctes)")
    if(lignes_manquantes_sens_2_n != 0 & lignes_manquantes_sens_2_n <= n_max) cli_alert_warning("Présence de {lignes_manquantes_sens_2_n}/{table_2_n} lignes dans table_2 absentes de table_1 : {formatage.liste(lignes_manquantes_sens_2, champ_2, 'liste_alph', n_max = n_max)}")
    if(lignes_manquantes_sens_2_n != 0 & lignes_manquantes_sens_2_n > n_max) cli_alert_warning("Présence de {lignes_manquantes_sens_2_n}/{table_2_n} lignes dans table_2 absentes de table_1 : {formatage.liste(lignes_manquantes_sens_2, champ_2, 'aléatoire', n_max = n_max)}")
  }
  
  #### Test de vérification ####
  if(communs & lignes_de_1_absentes_de_2) {
    valeurs_manquantes_1_n <- lignes_manquantes_sens_1 %>% st_drop_geometry() %>% pull(champ_1) %>% n_distinct()
    if(lignes_communes_distinct_n + valeurs_manquantes_1_n != table_1_distinct_n) stop("Incohérence dans les sous-totaux")
  }
  #### Mise en forme ####
  correspondance <- c(
    na_dans_1 = "lignes_na_1",
    na_dans_2 = "lignes_na_2",
    doublons_dans_1 = "lignes_dupliquees_1",
    doublons_dans_2 = "lignes_dupliquees_2",
    communs = "lignes_communes",
    lignes_de_1_absentes_de_2 = "lignes_manquantes_sens_1",
    lignes_de_2_absentes_de_1 = "lignes_manquantes_sens_2"
  )
  
  env_fonction <- environment()
  
  data_modif <-
    correspondance %>%
    keep_at(\(parametre) map_lgl(parametre, \(p) isTRUE(get(p, envir = env_fonction)))) %>%
    map(\(objet) get(objet, envir = env_fonction))

  #### Sortie ####
  return(data_modif)
}