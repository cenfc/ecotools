library(testthat)
library(ecotools)
library(ggplot2)

test_that("df_duplication gère les différents cas sans erreur", {
  # Formats en entrée
  starwars %>% df_duplication("", "", "") %>% expect_error() # valeurs vides
  starwars %>% df_duplication("name_", "aa", "bb") %>% expect_error() # colonne qui n'existe pas
  
  # Fonctionnement basique
  starwars %>% df_duplication("name", "aa", "bb") %>% expect_message() # valeur_source qui n'existe pas
  starwars %>% df_duplication("name", "Luke Skywalker", "Luke Skywalkeraaa") %>% expect_no_message()
})