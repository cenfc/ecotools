#' Collecte de l'OS courant
#'
#' Cette fonction permet de collecter le nom de l'OS de la session en cours (Unix et Windows)
#' @name session_os
#' @export
#' @examples
#' utilisateur <- session_os()

session_os <- function(
)
{
  
  #### Collecte ####
  # os <- .Platform$OS.type # "unix" ou "windows"
  os <- Sys.info()[["sysname"]] # "Linux", "Windows" ou "Darwin" (pour MacOS)
  
  #### Sortie ####
  return(os)
  
} # Fin de la fonction
