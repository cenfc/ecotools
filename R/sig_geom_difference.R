#' Différence des objets de deux couches
#'
#' Cette fonction permet de découper les éventuelles intersections des objets de deux couches (hors base de données PostGIS)
#' @name sig_geom_difference
#' @param table_1 Nom de la table 1 concernée, qui sera la table de référence
#' @param champ_1 Nom du champ concerné dans la table 1
#' @param table_2 Nom de la table 2 concernée, qui sera la table à découper
#' @param champ_2 Nom du champ concerné dans la table 2
#' @keywords cartographie
#' @import glue
#' @import rlang
#' @import sf
#' @export
#' @examples
#' sig_geom_difference("secteur_apphn", "numero_ps", "bfc_pelouses_sigogne", "code_ps")
#' 

sig_geom_difference <- function(
    table_1 = NA_character_,
    champ_1 = NA_character_,
    table_2 = NA_character_,
    champ_2 = NA_character_
)
{
  #### Évaluation des choix ####
  # base <- match.arg(base)
  
  #### Test de cohérence ####
  stopifnot(
    inherits(table_1, "sf"), inherits(table_2, "sf"),
    champ_1 %in% names(table_1), champ_2 %in% names(table_2)
  )
  
  # if(is.na(formatage_parametre(table_1)) == TRUE) stop("Un nom de table_1 non vide doit être fourni")
  if(is.na(formatage_parametre(champ_1)) == TRUE) stop("Un nom de champ_1 non vide doit être fourni")
  # if(is.na(formatage_parametre(table_2)) == TRUE) stop("Un nom de table_2 non vide doit être fourni")
  if(is.na(formatage_parametre(champ_2)) == TRUE) stop("Un nom de champ_2 non vide doit être fourni")
  if(is.na(formatage_parametre(tol_ratio)) == TRUE) stop("Une valeur de tol_ratio non vide doit être fournie")
  if(is.na(formatage_parametre(tol_dist)) == TRUE) stop("Une valeur de tol_dist non vide doit être fournie")
  if (st_crs(table_1) != st_crs(table_2)) {
    message("SCR différents : table_1 reprojetée dans le SCR de table_2")
    table_1 <- table_1 %>% st_transform(st_crs(table_2))
  }
  crs <- sf::st_crs(table_1)
  
  #### Calculs ####
  ##### Création de couples #####
  couples <- 
    sf::st_intersects(table_1, table_2) %>%
    as.data.frame() %>%
    dplyr::rename(index_1 = row.id, index_2 = col.id)
  
  ##### Fonction utilitaire : ST_CoveredBy(x, ST_Buffer(y, tol_dist)) #####
  couvert_par <- function(x, y) {
    sf::st_covered_by(
      sf::st_sfc(x, crs = crs),
      sf::st_buffer(sf::st_sfc(y, crs = crs), tol_dist),
      sparse = FALSE
    )[1, 1]
  }
  
  ##### Extraction des géométries #####
  geom_1 <- sf::st_geometry(table_1)
  geom_2 <- sf::st_geometry(table_2)
  
  ##### Calcul à proprement parler #####
  resultat <- 
    couples %>%
    dplyr::mutate(
      id_table1 = table_1[[champ_1]][index_1],
      id_table2 = table_2[[champ_2]][index_2],
      geom_a = geom_1[index_1],
      geom_b = geom_2[index_2],
      geom = purrr::map2(geom_a, geom_b, sf::st_intersection) %>% sf::st_sfc(crs = crs), # CROSS JOIN LATERAL ST_Intersection
      aire_a = as.numeric(sf::st_area(geom_a)),
      aire_b = as.numeric(sf::st_area(geom_b)),
      aire_i = as.numeric(sf::st_area(geom))
    ) %>%
    dplyr::filter(aire_i > 0) %>% # WHERE ST_Area(i.g) > 0
    dplyr::mutate(
      ratio_a = aire_i / dplyr::na_if(aire_a, 0), # NULLIF(..., 0)
      ratio_b = aire_i / dplyr::na_if(aire_b, 0),
      surface_table1 = round(aire_a, 1),
      surface_table2 = round(aire_b, 1),
      superficie_intersection = round(aire_i, 1),
      pourc_table1_dans_2 = round(100 * ratio_a, 1),
      pourc_table2_dans_1 = round(100 * ratio_b, 1),
      inclus = ratio_a >= tol_ratio & purrr::map2_lgl(geom_a, geom_b, couvert_par),
      inclus_inverse = ratio_b >= tol_ratio & purrr::map2_lgl(geom_b, geom_a, couvert_par)
    ) %>%
    dplyr::select(
      id_table1, surface_table1,
      id_table2, surface_table2,
      superficie_intersection,
      pourc_table1_dans_2, pourc_table2_dans_1,
      inclus, inclus_inverse,
      geom
    ) %>%
    sf::st_as_sf(sf_column_name = "geom")
  
  #### Sortie ####
  return(resultat)

} # Fin de la fonction
