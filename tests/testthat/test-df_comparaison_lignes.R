library(dplyr)
library(ecotools)
library(sf)
library(testthat)

data("chronique_exemple")

test_that("df_comparaison_lignes format données", {
  df_comparaison_lignes(stations_exemple, "chsta_coderhj", mesures_exemple, "fyufuyf") %>% expect_error()
  df_comparaison_lignes(stations_exemple, "chmes_coderhj", mesures_exemple, "chsta_coderhj") %>% expect_error()
})

test_that("df_comparaison_lignes bon fonctionnement", {
  df_comparaison_lignes(stations_exemple, "chsta_coderhj", mesures_exemple, "chmes_coderhj") %>% expect_no_error()
  df_comparaison_lignes(stations_exemple %>% filter_out(chsta_coderhj == "DRO11-6"), "chsta_coderhj", mesures_exemple, "chmes_coderhj") %>% expect_no_error()
  df_comparaison_lignes(stations_exemple %>% df_duplication("chsta_coderhj", "DRO11-6", "DRO11-6"), "chsta_coderhj", mesures_exemple, "chmes_coderhj") %>% expect_no_error() # recherche d'éventuels doublons
  
})
