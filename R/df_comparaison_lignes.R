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
#' @import cli
#' @import dplyr
#' @import glue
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
                           n_max = 250
                           ){
  
  #### Évaluation des choix ####
  # format <- match.arg(format)
  
  #### Contexte ####
  # table_1 <- table_1 %>% formatage_parametre()
  champ_1 <- champ_1 %>% formatage_parametre()
  # table_2 <- table_2 %>% formatage_parametre()
  champ_2 <- champ_2 %>% formatage_parametre()
  
  #### Test de cohérence ####
  if(!(any(class(data) %in% c("data.frame", "sf", "tibble")))) stop("Le jeu de données fourni doit être au format data.frame, tibble ou sf")
  # if(is.na(table_1) == TRUE) stop("Un nom de table_1 non vide doit être fourni")
  if(is.na(champ_1) == TRUE) stop("Un nom de champ_1 non vide doit être fourni")
  # if(is.na(table_2) == TRUE) stop("Un nom de table_2 non vide doit être fourni")
  if(is.na(champ_2) == TRUE) stop("Un nom de champ_2 non vide doit être fourni")
  
  if(champ_1 %in% names(table_1) == FALSE) stop(glue("Le champ {champ_1} est absent de la table_1"))
  if(champ_2 %in% names(table_2) == FALSE) stop(glue("Le champ {champ_2} est absent de la table_2"))
  
  #### Extraction ####
  lignes_manquantes_sens_1 <-
    table_1 %>% 
    filter_out(.data[[champ_1]] %in% table_2[[champ_2]])
  lignes_manquantes_sens_2 <-
    table_2 %>% 
    filter_out(.data[[champ_2]] %in% table_1[[champ_1]])
  lignes_communes <-
    table_1 %>% 
    filter(.data[[champ_1]] %in% table_2[[champ_2]])
  
  table_1_n <- table_1 %>% st_drop_geometry() %>% nrow()
  table_2_n <- table_2 %>% st_drop_geometry() %>% nrow()
  lignes_manquantes_sens_1_n <- lignes_manquantes_sens_1 %>% nrow()
  lignes_manquantes_sens_2_n <- lignes_manquantes_sens_2 %>% nrow()
  lignes_communes_n <- lignes_communes %>% st_drop_geometry() %>% nrow()
  lignes_dupliquees_1 <- table_1 %>% df_doublons(champ_1)
  lignes_dupliquees_2 <- table_2 %>% df_doublons(champ_2)
  lignes_dupliquees_1_n <- lignes_dupliquees_1 %>% st_drop_geometry() %>% count() %>% pull(n)
  lignes_dupliquees_2_n <- lignes_dupliquees_2 %>% st_drop_geometry() %>% count() %>% pull(n)
  if(lignes_manquantes_sens_1_n == 0) cli_alert_info("Absence de lignes de table_1 (/{table_1_n}) absentes de table_2 (/{table_2_n})")
  if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_1_n <= 250) cli_alert_warning("Présence de {lignes_manquantes_sens_1_n}/{table_1_n} lignes dans table_1 absentes de table_2 : {formatage.liste(lignes_manquantes_sens_1, champ_1, 'liste_alph', n_max = n_max)}")
  if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_1_n > 250) cli_alert_warning("Présence de {lignes_manquantes_sens_1_n}/{table_1_n} lignes dans table_1 absentes de table_2 : {formatage.liste(lignes_manquantes_sens_1, champ_1, 'aléatoire', n_max = n_max)}")
  if(lignes_manquantes_sens_2_n == 0) cli_alert_info("Absence de lignes de table_2 (/{table_2_n}) absentes de table_1 (/{table_1_n})")
  if(lignes_manquantes_sens_2_n != 0 & lignes_manquantes_sens_2_n <= 250) cli_alert_warning("Présence de {lignes_manquantes_sens_2_n}/{table_2_n} lignes dans table_2 absentes de table_1 : {formatage.liste(lignes_manquantes_sens_2, champ_2, 'liste_alph', n_max = n_max)}")
  if(lignes_manquantes_sens_2_n != 0 & lignes_manquantes_sens_2_n > 250) cli_alert_warning("Présence de {lignes_manquantes_sens_2_n}/{table_2_n} lignes dans table_2 absentes de table_1 : {formatage.liste(lignes_manquantes_sens_2, champ_2, 'aléatoire', n_max = n_max)}")
  if(lignes_communes_n == 0) cli_alert_info("Absence de lignes communes entre table_1 (/{table_1_n}) et table_2 (/{table_2_n})")
  if(lignes_communes_n != 0 & lignes_manquantes_sens_2_n <= 250) cli_alert_warning("Présence de {lignes_communes_n} lignes communes entre table_1 (/{table_1_n}) et table_2 (/{table_2_n}) : {formatage.liste(lignes_communes, champ_1, 'liste_alph', n_max = n_max)}")
  if(lignes_communes_n != 0 & lignes_manquantes_sens_2_n > 250) cli_alert_warning("Présence de {lignes_communes_n} lignes communes entre table_1 (/{table_1_n}) et table_2 (/{table_2_n}) : {formatage.liste(lignes_communes, champ_1, 'aléatoire', n_max = n_max)}")
  if(lignes_dupliquees_1_n != 0) cli_alert_warning("Présence de {lignes_dupliquees_1_n}/{table_1_n} lignes dupliquées dans table_1 : {formatage.liste(lignes_dupliquees_1 %>% distinct(across(all_of(champ_1))) %>% pull(1), champ_1, 'liste_alph', n_max = n_max)}")
  if(lignes_dupliquees_2_n != 0) cli_alert_warning("Présence de {lignes_dupliquees_2_n}/{table_2_n} lignes dupliquées dans table_2 : {formatage.liste(lignes_dupliquees_2 %>% distinct(across(all_of(champ_2))) %>% pull(1), champ_2, 'liste_alph', n_max = n_max)}")

  #### Mise en forme ####
  # if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_2_n == 0) data_modif <- lignes_manquantes_sens_1
  # if(lignes_manquantes_sens_1_n == 0 & lignes_manquantes_sens_2_n != 0) data_modif <- lignes_manquantes_sens_2
  if(lignes_manquantes_sens_1_n != 0 & lignes_manquantes_sens_2_n != 0) data_modif <- list(lignes_manquantes_sens_1, lignes_manquantes_sens_2, lignes_communes) %>% set_names(c("lignes_manquantes_de_1_dans_2", "lignes_manquantes_de_2_dans_1", "lignes_communes"))

  #### Sortie ####
  return(data_modif)
}