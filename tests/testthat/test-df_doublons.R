library(dplyr)
library(ecotools)
library(sf)
library(testthat)

data("chronique_exemple")

test_that("df_doublons format données", {
  df_doublons(stations_exemp, "chmes_coderhj") %>% expect_error()
  df_doublons(stations_exemple, "chsta_coder") %>% expect_error()
})

test_that("df_doublons bon fonctionnement", {
  df_doublons(stations_exemple, "chsta_coderhj") %>% expect_no_error()
  stations_exemple %>% df_duplication("chsta_coderhj", "DRO11-6", "DRO11-6") %>% df_doublons("chsta_coderhj") %>% expect_no_error() # recherche d'éventuels doublons
  stations_exemple %>% df_duplication("chsta_coderhj", "DRO11-6", "DRO11-6") %>% st_drop_geometry() %>% df_doublons("chsta_coderhj") %>% expect_no_error() # gestion de l'absence de géométrie
  
})
