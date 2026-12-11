library(testthat)
library(ecotools)
library(ggplot2)
data(starwars)

test_that("formatage.liste gère les différents cas sans erreur", {
  # Formats en entrée
  starwars %>% formatage.liste() %>% expect_error()
  starwars %>% formatage.liste("") %>% expect_error()
  starwars %>% formatage.liste(NA) %>% expect_error()
  starwars %>% formatage.liste("m") %>% expect_error()
  starwars %>% as_tibble() %>% formatage.liste("m") %>% expect_error()
  
  
  # Fonctionnement basique
  c("b", "a") %>% formatage.liste() %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste() %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste(format = "liste_alph") %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste(format = "liste_alph_n") %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste(format = "liste_decroiss") %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste(format = "liste_decroiss_n") %>% expect_no_message()
  c("b", "a", "b") %>% formatage.liste(format = "tableau") %>% expect_no_message()
  
  starwars %>% formatage.liste("eye_color") %>% expect_no_message()
  starwars %>% formatage.liste("eye_color", format = "tableau") %>% expect_no_message()
  starwars %>% formatage.liste("eye_color", format = "liste_alph") %>% expect_no_message()
  starwars %>% formatage.liste("eye_color", format = "liste_alph_n") %>% expect_no_message()
  starwars %>% formatage.liste("eye_color", format = "liste_decroiss") %>% expect_no_message()
  starwars %>% formatage.liste("eye_color", format = "liste_decroiss_n") %>% expect_no_message()
})