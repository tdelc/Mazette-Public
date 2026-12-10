# Le volet Brassins : lecture de l'onglet IMPORT BRASSINS, bilan de chaque
# brassin, contrôles croisés avec la caisse, et le bloc RÉEL d'import.R.
#
# Le piège qui a motivé la lecture : le classeur rend des dates « fantômes ».
# 30/12/1899 est une cellule vide, 03/01/1900 est le nombre 4 mis au format
# date. Une colonne de volumes peut donc arriver en POSIXct.
suppressMessages({library(dplyr); library(tibble); library(tidyr)
                  library(lubridate); library(stringr); library(purrr)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")

COUL_VERT <- "#5B7B5A"; COUL_AMBRE <- "#d98236"; COUL_ROUGE <- "#c0392b"
COUL_BRUN <- "#732c02"
vecteur_jours <- c("lundi","mardi","mercredi","jeudi","vendredi","samedi",
                   "dimanche")
source("R/date.R", encoding = "UTF-8", local = TRUE)
source("R/theme.R", encoding = "UTF-8", local = TRUE)
source("R/kpi.R", encoding = "UTF-8", local = TRUE)
source("R/brassins_historique.R", encoding = "UTF-8", local = TRUE)

AUJ <- as.Date("2026-12-10")
fantome <- function(n) as.POSIXct("1899-12-30", tz = "UTC") + n * 86400

#### Les cellules ####

ok("une date fantôme 03/01/1900 vaut 4", nombre_brassin(fantome(4)) == 4)
ok("30/12/1899 vaut 0", nombre_brassin(fantome(0)) == 0)
ok("une Date fantôme aussi", nombre_brassin(as.Date("1900-01-08")) == 9)
ok("la même, en texte", nombre_brassin("03/01/1900") == 4)
ok("la virgule décimale", nombre_brassin("1,066") == 1.066)
ok("un pourcentage en texte", nombre_brassin("2500,00%") == 25)
ok("les vides humains rendent NA",
   all(is.na(nombre_brassin(c("", "/", "N/A", NA)))))
ok("un nombre reste un nombre", nombre_brassin(4.9) == 4.9)
ok("une heure fantôme a une partie décimale",
   abs(nombre_brassin(fantome(0) + 6 * 3600) - 0.25) < 1e-9)

ok("une date fantôme n'est pas une date",
   all(is.na(date_brassin(c(fantome(0), fantome(16))))))
ok("une vraie date passe", date_brassin(as.POSIXct("2026-10-19", tz = "UTC")) ==
     as.Date("2026-10-19"))
ok("une date belge en texte", date_brassin("19/10/2026") == as.Date("2026-10-19"))
ok("« / » est une date vide", is.na(date_brassin("/")))

ok("les cases à cocher",
   identical(logique_brassin(c("TRUE", "FALSE", "VRAI", "", NA)),
             c(TRUE, FALSE, TRUE, FALSE, FALSE)))
ok("le % d'alcool en fraction devient un pourcent",
   abs(pct_alcool(0.0764) - 7.64) < 1e-9 && pct_alcool(7.6) == 7.6)

#### construit_brassins ####

d <- function(x) as.POSIXct(x, tz = "UTC")
IMPORT <- tibble(
  `Année` = c(2023, 2026, 2026, 2026, 2026, 2026),
  `Numéro de brassin` = c(4, 146, 147, 148, 149, NA),
  `Nom commercial` = c("Suur de Bruxelles", "Trublion", "Inconnue",
                       "Perfect 27", "Godzilla", "ligne vide"),
  ...4 = NA,
  `Date de brassage` = d(c("2023-02-21", "2026-10-19", "2026-10-26",
                           "2026-11-02", "2026-11-30", NA)),
  `Numéro de déclaration` = fantome(c(17, 141, 142, 143, 144, 0)),
  `Densité du moût` = c(1.04, 1.066, 1.046, 1.046, 1.05, NA),
  `Volume de moût (hL)` = c(5.17, 5, 5, 5, 5, NA),
  `Sucre (kg)` = c(0, 25, 0, 0, 0, NA),
  Style = c(NA, "Triple", "Sour", "Espresso stout", "Neipa", NA),
  OG = c(NA, 1.066, 1.046, 1.046, 1.05, NA),
  FG = c(NA, 1.01, 1.02, 1.01, NA, NA),
  `% alc.` = c(NA, 0.0764, 0.0349, 0.0478, NA, NA),
  `IBU visé` = c(NA, 59, 0, 37, 11, NA),
  Houblonnage = c(NA, "Pilgrim", "/", "Chinook", "Chinook", NA),
  `Dry Hop ?` = c(NA, "Pilgrim", "/", "/", "Nelson Sauvin", NA),
  `Date de conditionnement` = d(c("2023-04-12", "2026-11-12", "2026-11-20",
                                  "2026-12-07", NA, NA)),
  Tank = c("ST3", "ST7", "ST2", "ST8", NA, NA),
  # Le piège : le volume du brassin 4 est une date fantôme (4 hL).
  `Volume ST (hL)` = c(fantome(4), d("1899-12-30") + 5 * 86400,
                       fantome(4.9), fantome(4.9), NA, NA),
  `Volume Fûts (hL)` = fantome(c(0, 0, 0, 0, 0, 0)),
  `Volume Bouteilles (hL)` = fantome(c(0, 0, 0, 0, 0, 0)),
  `°Plato final` = fantome(c(9, 16, 11, 11, 12, 0)),
  `Date de fin de bière` = d(c("2023-07-04", NA, NA, NA, NA, NA)),
  `Date de déclaration` = d(c(NA, NA, NA, NA, NA, NA)),
  `Bière finie?` = c(TRUE, FALSE, FALSE, FALSE, FALSE, NA)
)

B <- construit_brassins(IMPORT, AUJ)
ok("la ligne sans numéro est écartée", nrow(B) == 5)
ok("les identifiants sont du texte sans « .0 »",
   identical(B$ID_BRASSIN, c("4", "146", "147", "148", "149")))
ok("le volume fantôme est relu : 4 hL -> 400 L", B$VOLUME_BRASSIN[1] == 400)
ok("les volumes en litres, ST + fûts", all(B$VOLUME_BRASSIN[2:4] == c(500, 490, 490)))
ok("pas encore conditionné : pas de volume", is.na(B$VOLUME_BRASSIN[5]))
ok("°Plato relu depuis sa date fantôme", B$PLATO[2] == 16)
ok("l'alcool en pourcent", abs(B$ALC[2] - 7.64) < 1e-9)
ok("« / » n'est pas un houblon", is.na(B$HOUBLON[3]) && is.na(B$DRY_HOP[3]))
ok("fin = date du classeur, sinon aujourd'hui",
   B$DT_FIN[1] == as.Date("2023-07-04") && B$DT_FIN[2] == AUJ)
ok("« Bière finie? » est la valeur du classeur",
   identical(B$BIERE_FINIE, c(TRUE, FALSE, FALSE, FALSE, FALSE)))
ok("une colonne absente devient NA sans tomber",
   all(is.na(B$TEMP_FERM)) && all(is.na(B$COMMENTAIRE_BIERE)))

#### Le bloc RÉEL d'import.R ####

src <- readLines("import.R", encoding = "UTF-8", warn = FALSE)
i <- grep("^##### DB_BRASSINS ####", src)
j <- grep("^##### DB_COUTS_TRAVAIL ####", src)
stopifnot(length(i) == 1, length(j) == 1, j > i)
BLOC <- parse(text = paste(src[(i + 1):(j - 1)], collapse = "\n"),
              encoding = "UTF-8")

NOMEN <- tibble(NOM_BRASSIN = c("Suur de Bruxelles", "Trublion",
                                "Perfect 27", "Godzilla"),
                BOISSON = c("Suur de BXL", "Trublion", "Perfect 27", "Godzilla"),
                LOGO = NA_character_)

# Ventes : Trublion coule depuis le 14/11 mais plus rien depuis le 25/11 ;
# Perfect 27 conditionnée le 07/12, jamais vendue ; Godzilla vendue alors
# qu'aucun brassin n'est conditionné ; Suur, fini en 2023, a bien vendu.
vente <- function(date, boisson, litres)
  tibble(DATE = as.Date(date), CATEGORIE = "BIÈRES", PRODUIT_FULL = boisson,
         PRODUIT = boisson, BOISSON = boisson, VOLUME_CL = 50,
         PRIX = 6, QUANTITE = litres * 2, CA_TVAC = litres * 12,
         CA_HTVA = litres * 10, TAUX_TVA = 0.21)
PRODUITS <- bind_rows(
  vente(seq(as.Date("2023-04-15"), as.Date("2023-06-30"), by = "day"),
        "Suur de BXL", 4),
  vente(seq(as.Date("2026-11-14"), as.Date("2026-11-25"), by = "day"),
        "Trublion", 35),
  vente(c("2026-12-05", "2026-12-06"), "Godzilla", 10))

joue <- function() {
  env <- new.env(parent = environment())
  env$DB_BRASSINS <- B
  env$NOMEN_BIERES <- NOMEN
  env$DB_PRODUITS <- PRODUITS
  env$DB_DATE <- tibble(DATE = seq(as.Date("2023-01-01"), AUJ, by = "day"))
  env$today <- function() AUJ
  res <- try(suppressMessages(utils::capture.output(
    for (e in as.list(BLOC)) eval(e, envir = env))), silent = TRUE)
  if (inherits(res, "try-error")) { cat("        ", res, "\n"); return(NULL) }
  env
}
E <- joue()
ok("le bloc d'import tourne", !is.null(E))
if (!is.null(E)) {
  DB <- E$DB_BRASSINS
  CTRL <- E$CONTROLE_BRASSINS
  get <- function(id, col) DB[[col]][DB$ID_BRASSIN == id]

  ok("DB_PRODUITS ne reçoit pas la fiche technique",
     !any(c("OG", "STYLE", "HOUBLON") %in% names(E$DB_PRODUITS)) &&
       "VOLUME_BRASSIN_AJUST" %in% names(E$DB_PRODUITS))
  ok("les ventes sont rattachées : Trublion 12 j × 35 L",
     get("146", "LITRES_VENDUS") == 420)
  ok("Suur : 400 L conditionnés, tout vendu ou presque",
     get("4", "LITRES_VENDUS") == 4 * 77)
  ok("les statuts", identical(
    DB$STATUT[match(c("4", "146", "147", "148", "149"), DB$ID_BRASSIN)],
    c("Fini", "En vente", "En garde", "En garde", "En fermentation")))
  ok("Trublion reste « non fini » : le classeur fait foi",
     !get("146", "BIERE_FINIE"))
  ok("mais les fûts, eux, le retirent (10 j sans vente)",
     all(E$DB_BIERES$BIERE_FINIE[E$DB_BIERES$ID_BRASSIN %in% "146"]))
  ok("la garde en jours", get("146", "JOURS_GARDE") == 24)
  ok("durée de vie d'un brassin fini : première -> dernière vente",
     get("4", "DUREE_VENTE") == 77)
  ok("le bilan matière se referme sur le moût",
     with(DB[DB$ID_BRASSIN == "4", ],
          abs(LITRES_PERTE_PROD + LITRES_HORS_COMPTOIR + LITRES_COMPTOIR -
                LITRES_MOUT) < 1e-9))

  a <- function(controle, biere) any(CTRL$CONTROLE == controle & CTRL$BIERE == biere)
  ok("alerte : plus de vente depuis 10 jours",
     a("Plus de vente depuis 10 jours", "Trublion"))
  ok("alerte : vide en caisse, pas marqué fini",
     a("Vide en caisse, pas marqué fini", "Trublion"))
  ok("alerte : nom absent de la correspondance",
     a("Nom non relié à la caisse", "Inconnue"))
  ok("à vérifier : conditionné, jamais vendu",
     a("Conditionné, jamais vendu", "Perfect 27"))
  ok("vendue sans brassin en cours (Godzilla pas conditionnée)",
     a("Vendue sans brassin en cours", "Godzilla"))
  ok("un brassin fini et propre ne remonte pas",
     !any(CTRL$BIERE == "Suur de BXL"))
  ok("une bière en fermentation récente ne remonte pas",
     !any(CTRL$ID_BRASSIN %in% "149"))
  ok("les alertes d'abord",
     CTRL$GRAVITE[1] == "Alerte" && !is.unsorted(CTRL$GRAVITE != "Alerte"))

  #### Ce que le serveur appelle ####
  F <- filtre_brassins(DB, annees = 2026, statuts = c("En vente", "En garde"))
  ok("filtres année + statut", setequal(F$ID_BRASSIN, c("146", "147", "148")))
  ok("filtre bière", nrow(filtre_brassins(DB, bieres = "Trublion")) == 1)

  t <- table_brassins(DB)
  ok("le tableau : une ligne par brassin, jumelles de tri",
     nrow(t) == 5 && col_tri("Vendu") %in% names(t))
  ok("le tableau des contrôles", nrow(table_controles_brassins(CTRL)) == nrow(CTRL))
  ok("contrôles vides : un tableau vide, pas une erreur",
     nrow(table_controles_brassins(CTRL[0, ])) == 0)

  courbes <- courbes_ecoulement(E$DB_BIERES, DB, "Trublion")
  ok("courbe d'écoulement : du jour 0 à 11, cumul croissant",
     nrow(courbes) == 12 && min(courbes$JOUR) == 0 &&
       !is.unsorted(courbes$LITRES) && max(courbes$PCT) == 84)

  pc <- production_conso_mois(DB, E$DB_BIERES)
  ok("production : 5 hL brassés en novembre 2026 (2 brassins)",
     pc$HL_BRASSES[pc$MOIS == as.Date("2026-11-01")] == 10)
  ok("consommation : 420 L de Trublion en novembre",
     pc$HL_VENDUS[pc$MOIS == as.Date("2026-11-01")] == 4.2)

  if (all(vapply(c("plotly", "htmltools", "shiny"), requireNamespace,
                 logical(1), quietly = TRUE))) {
    suppressMessages({library(plotly); library(shiny)})
    construit <- function(expr) !inherits(try(expr, silent = TRUE), "try-error")
    ok("chronologie", construit(plotly_build(graph_chronologie_brassins(DB, AUJ))))
    ok("écoulement", construit(plotly_build(graph_ecoulement_brassins(courbes))))
    ok("bilan matière", construit(plotly_build(graph_bilan_matiere(DB))))
    ok("production / conso", construit(plotly_build(graph_production_conso(pc))))
    ok("carte des recettes", construit(plotly_build(graph_recettes(DB))))
    ok("graphes sur une sélection vide",
       construit(plotly_build(graph_chronologie_brassins(DB[0, ]))) &&
         construit(plotly_build(graph_recettes(DB[0, ]))) &&
         construit(plotly_build(graph_bilan_matiere(DB[0, ]))))
    ok("tuiles", construit(kpi_brassins_tiles(DB)))
    ok("fiche technique",
       construit(htmltools::renderTags(fiche_technique_brassin(DB, "146"))))
    ok("fiche d'un brassin sans vente ni recette",
       construit(htmltools::renderTags(fiche_technique_brassin(DB, "149"))))
  } else cat("  ok   graphes ignorés : plotly absent\n")
}
