# Volet Maintenant : la tendance des produits sur plusieurs semaines.
suppressMessages({library(dplyr); library(tibble); library(lubridate)
                  library(tidyr); library(stringr)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
tronque_nom <- function(x, ...) x
source("R/maintenant.R", encoding = "UTF-8", local = TRUE)

# Un mercredi : la semaine calendaire est entamée, donc incomplète.
veille <- as.Date("2026-12-23")
jours <- seq(veille - 55, veille, by = "day")
# Le samedi vend trois fois plus : un bloc mal calé se verrait tout de suite.
poids <- ifelse(wday(jours, week_start = 1) == 6, 3, 1)
recent <- jours > veille - 28

produit <- function(nom, q, garde = TRUE, categorie = "SALÉ")
  tibble(DATE = jours, CATEGORIE = categorie, PRODUIT = nom,
         QUANTITE = q)[rep_len(garde, length(jours)), ]

db <- bind_rows(
  produit("Stable", poids),
  produit("Monte",  poids * ifelse(recent, 2, 1)),
  produit("Baisse", poids * ifelse(recent, 1, 3)),
  produit("Nouveau", 50, jours > veille - 35),
  produit("Retiré",  50, jours < veille - 20),
  produit("Bière",  poids * ifelse(recent, 9, 1), categorie = "BIÈRES"),
  produit("Sans catégorie", poids * ifelse(recent, 1.5, 1), categorie = NA))

f <- fenetre_tendance(veille)
ok("deux blocs de 28 jours", f$fin - f$debut == 27 && f$fin_avant - f$debut_avant == 27)
ok("les blocs se suivent sans trou", f$debut == f$fin_avant + 1)

h <- tendance_produits(db, veille, sens = "hausse")
b <- tendance_produits(db, veille, sens = "baisse")
ok("en hausse, la plus forte d'abord", identical(h$Produit, c("Monte", "Sans catégorie")))
ok("en baisse, la seule qui baisse", identical(b$Produit, "Baisse"))
ok("moyenne par semaine", h$`Par sem.`[1] == 18 && h$Avant[1] == 9 && h$`Δ`[1] == 9)
ok("la baisse est négative", b$`Δ` == -18)
ok("n limite la liste", nrow(tendance_produits(db, veille, n = 1)) == 1)

# Le défaut d'origine : une vente régulière passait en baisse en début de
# semaine. Elle doit rester stable tous les jours de la semaine.
long <- tibble(DATE = seq(veille - 80, veille, by = "day"), CATEGORIE = "SALÉ",
               PRODUIT = "Régulier") %>%
  mutate(QUANTITE = ifelse(wday(DATE, week_start = 1) == 6, 3, 1))
bouge <- vapply(0:6, function(k)
  nrow(tendance_produits(long, veille - k, sens = "baisse")) +
  nrow(tendance_produits(long, veille - k, sens = "hausse")), 0)
ok("une vente régulière est stable chaque jour de la semaine", all(bouge == 0))

ferme <- db %>% filter(DATE <= veille - 7)
ok("une semaine de fermeture ne vide pas la liste",
   "Baisse" %in% tendance_produits(ferme, veille, sens = "baisse")$Produit)
ok("aucune vente : tableau vide", nrow(tendance_produits(db[0, ], veille)) == 0)
