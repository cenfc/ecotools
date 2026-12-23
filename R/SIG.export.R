#' Export de données en shp
#'
#' Cette fonction permet d'exporter un dataframe (avec deux colonnes X et Y) ou un sf en Lambert 93 dans un shapefile/geojson/kml/excel
#' @name SIG.export
#' @param data Dataframe à exporter
#' @param nomfichier Nom du fichier de sortie
#' @param shp Export au format shapefile (\code{TRUE} par défaut)
#' @param kml Export au format kml (\code{FALSE} par défaut)
#' @param geojson Export au format geojson (\code{TRUE} par défaut)
#' @param excel Export au format excel (\code{TRUE} par défaut)
#' @param rds Export au format rds (\code{FALSE} par défaut)
#' @keywords stations
#' @import glue
#' @import openxlsx
#' @import sf
#' @import tidyverse 
#' @export
#' @examples
#' SIG.export(stations, glue("{today()}_Export_stations"))
#' stations %>% SIG.export("stations", shp = F, kml = F, excel = F)
#' resultats %>% SIG.export(glue("{today()}_Suivi_MI_BV_Bienne"), shp = F, kml = F, excel = F)
#' stations %>% SIG.export(glue("{today()}_{str_replace_all(titre, ' ', '_')}"))
#' data_to_add %>% st_as_sf(coords = c("XLong", "YLat"), crs = 4269) %>% st_transform(2154) %>% SIG.export("GCL_Bathy_points_bruts")

SIG.export <- function(
  data = stations,
  nomfichier = glue("{today()}_Export_stations"),
  shp = TRUE,
  kml = FALSE,
  geojson = TRUE, 
  excel = TRUE, 
  rds = FALSE)
{

#### Détection du format d'entrée ####
if("sf" %in% class(data) == TRUE) datatype <- "sf"
if("sf" %in% class(data) == FALSE) datatype <- "tbl_df"

#### Transformations ####
if(datatype == "tbl_df"){
  if("X" %in% colnames(data) == TRUE) data <- data %>% st_as_sf(coords = c("X", "Y"), crs = 2154) # Cas général
  if("xlambert" %in% colnames(data) == TRUE) data <- data %>% st_as_sf(coords = c("xlambert", "ylambert"), crs = 2154) # pour la table issue de Multifish
}

if(datatype == "sf"){data <- data %>% st_transform(2154)}

#### Vérifications ####
if("sf" %in% class(data) == FALSE) stop(glue("Impossible de spatialiser le jeu de données en entrée"))

##### Exportation #####
# Export en geojson #
if(geojson == TRUE){
  data %>% st_write(dsn = glue("{nomfichier}.geojson"), driver='GeoJSON', overwrite = TRUE, append = FALSE)
}

# Export en excel #
if(excel == TRUE){
  data %>% st_set_geometry(NULL) %>% write.xlsx(glue("{nomfichier}.xlsx"), sheetName = "Feuille1", row.names = FALSE, showNA = FALSE, overwrite = TRUE)
  #st_write(data, dsn = glue("{nomfichier}.xlsx"), layer = str_replace(nomfichier, "-", "_"), driver = "XLSX", layer_options = "OVERWRITE=true") # Pratique mais génère un message d'avertissement à l'ouverture du fichier dans excel
}

# Export en kml #
if(kml == TRUE){
data %>% 
  mutate(name = ifelse("chsta_coderhj" %in% names(.), chsta_coderhj, NA)) %>% 
  mutate(name = ifelse("nom" %in% names(.), nom, NA)) %>% # pour la table de multifish
  mutate(description = ifelse("description" %in% names(.), nom, NA)) %>% # pour la table de multifish
  st_transform(4326) %>% 
  st_write(dsn = glue("{nomfichier}.kml"), driver = 'kml', layer_options = "NAME=name,DESCRIPTION=description", overwrite = TRUE, append = FALSE)
}

# Export en shp #
if(shp == TRUE){
  data %>% st_write(glue("{nomfichier}.shp"), overwrite = TRUE, append = FALSE)
}

# Export en rds #
if(rds == TRUE){
  data %>% saveRDS(glue("{nomfichier}.rds"))
}

} # Fin de la fonction