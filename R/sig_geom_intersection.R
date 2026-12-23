#' Intersection des objets de deux couches
#'
#' Cette fonction permet de rechercher les éventuelles intersections des objets de deux couches (hors base de données PostGIS)
#' @name sig_geom_intersection
#' @param table_1 Nom de la table 1 concernée
#' @param champ_1 Nom du champ concerné dans la table 1
#' @param table_2 Nom de la table 2 concernée
#' @param champ_2 Nom du champ concerné dans la table 2
#' @param tol_ratio Part minimale de la géométrie dans l'autre (\code{0.99} par défaut)
#' @param tol_dist Dépassement maximal autorisé (unités du SRID) (\code{2} par défaut)
#' @keywords cartographie
#' @import glue
#' @import rlang
#' @import sf
#' @importFrom purrr keep map pluck
#' @export
#' @examples
#' sig_geom_intersection("secteur_apphn", "numero_ps", "bfc_pelouses_sigogne", "code_ps")
sig_geom_intersection <- function(
    
    table_1,
    champ_1,
    table_2,
    champ_2,
    tol_ratio = 0.99,
    tol_dist = 2
) {
  #### Tests de cohérence ####
  stopifnot(
    inherits(table_1, "sf"), inherits(table_2, "sf"),
    champ_1 %in% names(table_1), champ_2 %in% names(table_2)
  )
  if (is.na(formatage_parametre(champ_1))) stop("Un nom de champ_1 non vide doit être fourni")
  if (is.na(formatage_parametre(champ_2))) stop("Un nom de champ_2 non vide doit être fourni")
  if (is.na(formatage_parametre(tol_ratio))) stop("Une valeur de tol_ratio non vide doit être fournie")
  if (is.na(formatage_parametre(tol_dist))) stop("Une valeur de tol_dist non vide doit être fournie")
  
  if (sf::st_crs(table_1) != sf::st_crs(table_2)) {
    message("SCR différents : table_1 reprojetée dans le SCR de table_2")
    table_1 <- sf::st_transform(table_1, sf::st_crs(table_2))
  }
  crs <- sf::st_crs(table_1)
  
  geom_1 <- sf::st_geometry(table_1)
  geom_2 <- sf::st_geometry(table_2)
  
  #### Détection automatique d'une auto-intersection ####
  auto_intersection <-
    length(geom_1) == length(geom_2) &&
    identical(table_1[[champ_1]], table_2[[champ_2]]) &&
    identical(sf::st_as_binary(geom_1), sf::st_as_binary(geom_2))
  
  if (auto_intersection) {
    message("Auto-intersection détectée : auto-couples et doublons (i,j)/(j,i) exclus")
  }
  
  #### Création des couples ####
  couples <- 
    sf::st_intersects(geom_1, geom_2) %>%
    as.data.frame() %>%
    dplyr::rename(index_1 = row.id, index_2 = col.id)
  
  if (auto_intersection) {
    couples <- couples %>% dplyr::filter(index_1 < index_2)
  }
  
  if (nrow(couples) == 0) {
    message("Aucune intersection trouvée")
    return(sf::st_sf(
      id_table1 = table_1[[champ_1]][0], surface_table1 = numeric(0),
      id_table2 = table_2[[champ_2]][0], surface_table2 = numeric(0),
      superficie_intersection = numeric(0),
      pourc_table1_dans_2 = numeric(0), pourc_table2_dans_1 = numeric(0),
      inclus = logical(0), inclus_inverse = logical(0),
      geom = sf::st_sfc(crs = crs)
    ))
  }
  
  #### Intersection par paire, normalisée en polygones ####
  ga <- geom_1[couples$index_1]
  gb <- geom_2[couples$index_2]
  
  geom_inter <- sf::st_intersection(ga, gb, by_element = TRUE)
  
  ##### Réduction des GEOMETRYCOLLECTION à leurs seuls polygones #####
  # Traitement élément par élément : une géométrie en entrée => une géométrie en sortie
  extraire_polygones <- function(g) {
    polygones <- 
      g %>%
      purrr::keep(~ inherits(.x, c("POLYGON", "MULTIPOLYGON")))
    
    if (length(polygones) == 0) return(sf::st_multipolygon())
    
    polygones %>%
      sf::st_sfc() %>%
      sf::st_union() %>%
      sf::st_cast("MULTIPOLYGON") %>%
      purrr::pluck(1)
  }
  
  est_collection <- sf::st_geometry_type(geom_inter) == "GEOMETRYCOLLECTION"
  if (any(est_collection)) {
    geom_inter[est_collection] <- 
      geom_inter[est_collection] %>%
      purrr::map(extraire_polygones) %>%
      sf::st_sfc(crs = crs)
  }
  
  ##### Écartement des intersections sans polygone (lignes, points, vides) #####
  a_conserver <- sf::st_geometry_type(geom_inter) %in% c("POLYGON", "MULTIPOLYGON") &
    !sf::st_is_empty(geom_inter)
  
  couples    <- couples[a_conserver, ]
  ga         <- ga[a_conserver]
  gb         <- gb[a_conserver]
  geom_inter <- geom_inter[a_conserver] %>% sf::st_cast("MULTIPOLYGON")
  
  #### Aires, ratios et inclusion ####
  # Vectorisé : équivalent de ST_CoveredBy(x, ST_Buffer(y, tol_dist))
  couvert_par <- function(x, y) {
    as.numeric(sf::st_area(
      sf::st_difference(x, sf::st_buffer(y, tol_dist), by_element = TRUE)
    )) == 0
  }
  
  resultat <- 
    couples %>%
    dplyr::mutate(
      id_table1 = table_1[[champ_1]][index_1],
      id_table2 = table_2[[champ_2]][index_2],
      aire_a = as.numeric(sf::st_area(ga)),
      aire_b = as.numeric(sf::st_area(gb)),
      aire_i = as.numeric(sf::st_area(geom_inter)),
      ratio_a = aire_i / dplyr::na_if(aire_a, 0),
      ratio_b = aire_i / dplyr::na_if(aire_b, 0),
      surface_table1 = round(aire_a, 1),
      surface_table2 = round(aire_b, 1),
      superficie_intersection = round(aire_i, 1),
      pourc_table1_dans_2 = round(100 * ratio_a, 1),
      pourc_table2_dans_1 = round(100 * ratio_b, 1),
      inclus = ratio_a >= tol_ratio & couvert_par(ga, gb),
      inclus_inverse = ratio_b >= tol_ratio & couvert_par(gb, ga),
      geom = geom_inter
    ) %>%
    dplyr::filter(aire_i > 0) %>%
    dplyr::select(
      id_table1, surface_table1,
      id_table2, surface_table2,
      superficie_intersection,
      pourc_table1_dans_2, pourc_table2_dans_1,
      inclus, inclus_inverse,
      geom
    ) %>%
    sf::st_as_sf(sf_column_name = "geom", crs = crs)
  
  #### Sortie ####
  return(resultat)

}