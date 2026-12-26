# Fonctions des analyses de budget (bilan de l'année, budget de la suivante).
#
# Rien ici n'est chargé par le dashboard : ces fichiers se sourcent à la main,
# depuis la racine du dépôt, par 01_ratios_semaine.R et 02_projection_ca.R.
# Toutes les fonctions sont pures (une table entre, une table sort) : elles se
# testent sur des données simulées (tests/test_budget.R).
#
# Une seule source de CA : DB_KPI_SIMPLE (CA HTVA par jour, recalé sur
# DB_JOURS, réparti Jour / Soir). « Jour » = tickets de 8 h à 16 h, « Soir » =
# le reste (cf. hydrate_donnees(), R/donnees.R).

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

JOURS_SEMAINE <- c("lundi", "mardi", "mercredi", "jeudi",
                   "vendredi", "samedi", "dimanche")

#### Chargement ####

# Les tables viennent de l'environnement courant (dashboard ouvert, ou cache
# déjà chargé). À défaut, on charge le cache local le plus récent.
charge_tables_budget <- function(tables = c("DB_KPI_SIMPLE", "DB_OBJECTIFS"),
                                 dossier = "outputs", envir = globalenv()) {
  manquantes <- tables[!vapply(tables, exists, logical(1), envir = envir)]
  if (!length(manquantes)) return(invisible(FALSE))
  caches <- sort(list.files(dossier, "^R_new_env_.*\\.RData$",
                            full.names = TRUE))
  if (!length(caches))
    stop("Tables absentes (", paste(manquantes, collapse = ", "),
         ") et aucun cache dans ", dossier, "/ : ouvre le dashboard ou ",
         "lance connexion_ou_creation() d'abord.")
  message("Chargement de ", basename(tail(caches, 1)))
  load(tail(caches, 1), envir = envir)
  invisible(TRUE)
}

#### Préparation ####

# Une ligne par jour calendaire, de date_min à date_max : un jour sans ligne
# dans DB_KPI_SIMPLE est un jour fermé (CA 0). Jour / Soir manquants (jour
# sans ticket mais avec CA, une facture par exemple) : on reprend la part du
# midi moyenne du même mois x jour de semaine. Jour + Soir vaut toujours
# CA_HTVA en sortie.
prepare_jours <- function(kpi, date_min = min(kpi$DATE),
                          date_max = max(kpi$DATE)) {
  base <- kpi |>
    transmute(DATE = as.Date(DATE), CA_HTVA = coalesce(CA_HTVA, 0),
              Jour = as.numeric(Jour), Soir = as.numeric(Soir)) |>
    filter(DATE >= date_min, DATE <= date_max)

  jours <- tibble(DATE = seq(as.Date(date_min), as.Date(date_max), by = "day")) |>
    left_join(base, by = "DATE") |>
    mutate(CA_HTVA = coalesce(CA_HTVA, 0),
           ANNEE = year(DATE), MOIS = month(DATE),
           JOUR_SEMAINE = wday(DATE, week_start = 1),
           OUVERT = CA_HTVA > 0)

  part <- jours |>
    filter(OUVERT, !is.na(Jour), !is.na(Soir), Jour + Soir > 0) |>
    group_by(MOIS, JOUR_SEMAINE) |>
    summarise(PART_JOUR = sum(Jour) / sum(Jour + Soir), .groups = "drop")
  part_globale <- with(jours |> filter(OUVERT, !is.na(Jour), !is.na(Soir)),
                       if (sum(Jour + Soir) > 0) sum(Jour) / sum(Jour + Soir)
                       else 0.5)

  jours |>
    left_join(part, by = c("MOIS", "JOUR_SEMAINE")) |>
    mutate(PART_JOUR = coalesce(PART_JOUR, part_globale),
           a_refaire = is.na(Jour) | is.na(Soir) | (OUVERT & Jour + Soir <= 0),
           Jour = if_else(a_refaire, CA_HTVA * PART_JOUR, Jour),
           Soir = if_else(a_refaire, CA_HTVA - Jour, Soir),
           # Règle de trois : Jour + Soir = CA_HTVA, quoi que vaille la
           # source. Un cache fait par l'import de main recale Jour / Soir sur
           # le CA TVAC (corrigé dans dev, cf. recaler_repartitions()) : sans
           # ceci, les cellules sommeraient au TVAC.
           TOTAL = Jour + Soir,
           Jour = if_else(TOTAL > 0, CA_HTVA * Jour / TOTAL, CA_HTVA * 0.5),
           Soir = CA_HTVA - Jour) |>
    select(-PART_JOUR, -a_refaire, -TOTAL)
}

# Le jour de semaine en facteur lisible, pour les tableaux.
libelle_jour <- function(j) factor(JOURS_SEMAINE[j], levels = JOURS_SEMAINE)


#### 1. Les ratios de la semaine ####

# Poids observés de chaque jour de la semaine : CA moyen d'un jour OUVERT,
# normalisé pour sommer à 1 sur la semaine, par groupe (année, saison...).
# Un jour ouvert moins de `seuil_ouverture` du temps (le lundi) pèse 0 : ses
# rares ouvertures (privatisation, férié) ne doivent pas lui donner un poids.
# `stat` : "moyenne" ou "mediane" (la médiane ignore les soirs exceptionnels).
poids_observes <- function(jours, par = character(), stat = "moyenne",
                           seuil_ouverture = 0.2) {
  f <- switch(stat, moyenne = mean, mediane = stats::median,
              stop("stat : 'moyenne' ou 'mediane'"))
  jours |>
    group_by(across(all_of(c(par, "JOUR_SEMAINE")))) |>
    summarise(N_JOURS = n(), N_OUVERTS = sum(OUVERT),
              TAUX_OUVERTURE = N_OUVERTS / N_JOURS,
              CA_MOYEN = if (any(OUVERT)) f(CA_HTVA[OUVERT]) else 0,
              .groups = "drop") |>
    mutate(CA_MOYEN = if_else(TAUX_OUVERTURE < seuil_ouverture, 0, CA_MOYEN)) |>
    group_by(across(all_of(par))) |>
    mutate(POIDS = CA_MOYEN / sum(CA_MOYEN)) |>
    ungroup()
}

# Les poids en colonnes (un jour par colonne), plus lisible à l'écran.
poids_en_colonnes <- function(poids, par = character()) {
  poids |>
    mutate(JOUR = libelle_jour(JOUR_SEMAINE), POIDS = round(100 * POIDS, 1)) |>
    select(all_of(par), JOUR, POIDS) |>
    pivot_wider(names_from = JOUR, values_from = POIDS)
}

# Ratios arrondis, prêts à coller dans RATIOS_OBJECTIF_SEMAINE (R/objectifs.R).
# L'arrondi se fait au pas donné (0.5 point par défaut) puis l'écart d'arrondi
# va au plus gros jour, pour que la somme fasse exactement 1.
arrondit_ratios <- function(poids, pas = 0.005) {
  r <- round(poids / pas) * pas
  i <- which.max(r)
  r[i] <- r[i] + (1 - sum(r))
  round(r, 4)
}

# Répartit le CA réel de chaque mois selon des ratios, comme le fait
# calculer_objectifs_journaliers() : c'est l'objectif qu'on aurait eu si
# l'objectif du mois avait été exactement atteint. `ratios` : un vecteur de 7
# (mêmes ratios toute l'année) ou une table MOIS x JOUR_SEMAINE x RATIO
# (ratios par mois / saison).
repartit_selon_ratios <- function(jours, ratios) {
  if (is.numeric(ratios)) {
    stopifnot(length(ratios) == 7)
    r <- tibble(JOUR_SEMAINE = 1:7, RATIO = ratios)
    jours <- left_join(jours, r, by = "JOUR_SEMAINE")
  } else {
    jours <- left_join(jours, ratios, by = c("MOIS", "JOUR_SEMAINE"))
  }
  jours |>
    group_by(ANNEE, MOIS) |>
    mutate(PREVU = sum(CA_HTVA) * RATIO / sum(RATIO)) |>
    ungroup() |>
    select(-RATIO)
}

# Qualité d'un jeu de ratios sur une période : à CA mensuel connu, de combien
# l'objectif journalier se trompe-t-il ?
#   ERREUR_JOUR : erreur absolue moyenne par jour ouvert, en euros
#   ERREUR_PCT  : somme des erreurs / CA total (0 = parfait)
#   BIAIS_<jour>: CA réel / objectif réparti, cumulé sur la période, par jour
#                 de semaine (100 % = le ratio est juste en moyenne ; 110 % =
#                 ce jour fait 10 % de plus que ce qu'on lui demande)
evalue_ratios <- function(jours, ratios, nom = "ratios") {
  p <- repartit_selon_ratios(jours, ratios)
  global <- p |>
    filter(OUVERT | PREVU > 0) |>
    summarise(ERREUR_JOUR = mean(abs(CA_HTVA - PREVU)),
              ERREUR_PCT = sum(abs(CA_HTVA - PREVU)) / sum(CA_HTVA))
  biais <- p |>
    group_by(JOUR_SEMAINE) |>
    summarise(B = if (sum(PREVU) > 0) sum(CA_HTVA) / sum(PREVU) else NA_real_,
              .groups = "drop") |>
    mutate(JOUR = paste0("BIAIS_", JOURS_SEMAINE[JOUR_SEMAINE])) |>
    select(JOUR, B) |>
    pivot_wider(names_from = JOUR, values_from = B)
  bind_cols(tibble(RATIOS = nom), global, biais)
}

# Atteinte des objectifs réels (DB_OBJECTIFS) par jour de semaine. Le chiffre
# utile est ATTEINTE_RELATIVE : l'atteinte du jour rapportée à celle de son
# mois. Elle neutralise un objectif mensuel trop haut ou trop bas et ne
# garde que la répartition dans la semaine : un jour durablement au-dessus de
# 100 % est sous-pondéré, un jour en dessous est sur-pondéré.
atteinte_par_jour <- function(jours, objectifs, annee) {
  obj <- objectifs |>
    transmute(DATE = as.Date(DATE), OBJECTIF = CA_HTVA)
  jours |>
    filter(ANNEE == annee) |>
    inner_join(obj, by = "DATE") |>
    group_by(ANNEE, MOIS) |>
    mutate(ATTEINTE_MOIS = sum(CA_HTVA) / sum(OBJECTIF)) |>
    ungroup() |>
    filter(OBJECTIF > 0) |>
    mutate(OBJECTIF_AJUSTE = OBJECTIF * ATTEINTE_MOIS,
           ATTEINT = CA_HTVA >= OBJECTIF) |>
    group_by(JOUR_SEMAINE) |>
    summarise(REEL = sum(CA_HTVA),
              ATTEINTE_RELATIVE = REEL / sum(OBJECTIF_AJUSTE),
              JOURS_ATTEINTS = mean(ATTEINT),
              OBJECTIF = sum(OBJECTIF),
              ATTEINTE = REEL / OBJECTIF,
              .groups = "drop") |>
    relocate(OBJECTIF, ATTEINTE, .after = REEL) |>
    mutate(JOUR = libelle_jour(JOUR_SEMAINE), .before = 1)
}

# Saison par défaut : la terrasse (avril -> septembre) contre le reste.
saison_terrasse <- function(mois) if_else(mois %in% 4:9, "été", "hiver")

# Les poids d'une table MOIS x JOUR_SEMAINE, pour repartit_selon_ratios(),
# à partir de poids estimés par saison.
ratios_par_saison <- function(poids_saison, saison = saison_terrasse) {
  tidyr::expand_grid(MOIS = 1:12, JOUR_SEMAINE = 1:7) |>
    mutate(SAISON = saison(MOIS)) |>
    left_join(poids_saison |> select(SAISON, JOUR_SEMAINE, RATIO = POIDS),
              by = c("SAISON", "JOUR_SEMAINE")) |>
    select(-SAISON)
}


#### 2. La projection du CA ####

# Complète l'année de base jusqu'au 31/12 : chaque jour pas encore vécu prend
# le CA du même mois x jour de semaine de l'année précédente, multiplié par
# l'évolution de l'année en cours (CA depuis le 1er janvier contre la même
# période de l'année précédente). Les jours ajoutés sont marqués ESTIME.
complete_annee <- function(jours, annee) {
  fin_obs <- max(jours$DATE[jours$ANNEE == annee])
  fin_annee <- as.Date(paste0(annee, "-12-31"))
  obs <- jours |> filter(ANNEE == annee) |> mutate(ESTIME = FALSE)
  if (fin_obs >= fin_annee) return(obs)

  prec <- jours |> filter(ANNEE == annee - 1)
  if (!nrow(prec)) stop("Pas de données ", annee - 1, " pour compléter ", annee)
  meme_periode <- prec |> filter(DATE <= fin_obs - years(1))
  evolution <- sum(obs$CA_HTVA) / sum(meme_periode$CA_HTVA)

  ref <- prec |>
    group_by(MOIS, JOUR_SEMAINE) |>
    summarise(across(c(CA_HTVA, Jour, Soir), mean), OUV = mean(OUVERT),
              .groups = "drop")
  ajout <- tibble(DATE = seq(fin_obs + 1, fin_annee, by = "day")) |>
    mutate(ANNEE = annee, MOIS = month(DATE),
           JOUR_SEMAINE = wday(DATE, week_start = 1)) |>
    left_join(ref, by = c("MOIS", "JOUR_SEMAINE")) |>
    mutate(across(c(CA_HTVA, Jour, Soir), \(x) coalesce(x, 0) * evolution),
           OUVERT = coalesce(OUV, 0) >= 0.5, ESTIME = TRUE) |>
    select(-OUV)
  attr_ <- list(evolution = evolution, fin_observee = fin_obs)
  res <- bind_rows(obs, ajout) |> arrange(DATE)
  attr(res, "completion") <- attr_
  res
}

# La base de projection : une cellule par mois x jour de semaine x service
# (Jour / Soir), avec le CA moyen d'un jour CALENDAIRE de cette cellule
# (fermetures comprises : une fermeture récurrente, le lundi, des congés au
# même mois, se reporte d'elle-même sur l'année projetée).
base_cellules <- function(jours_annee) {
  jours_annee |>
    pivot_longer(c(Jour, Soir), names_to = "SERVICE", values_to = "CA") |>
    group_by(MOIS, JOUR_SEMAINE, SERVICE) |>
    summarise(N_JOURS_BASE = n(), CA_BASE = sum(CA),
              CA_MOYEN = CA_BASE / N_JOURS_BASE, .groups = "drop")
}

# Combien de lundis, mardis... chaque mois de l'année cible. `fermetures` :
# des dates de fermeture connues d'avance (congés), retirées du compte.
calendrier_cible <- function(annee, fermetures = as.Date(character())) {
  tibble(DATE = seq(as.Date(paste0(annee, "-01-01")),
                    as.Date(paste0(annee, "-12-31")), by = "day")) |>
    filter(!DATE %in% as.Date(fermetures)) |>
    count(MOIS = month(DATE), JOUR_SEMAINE = wday(DATE, week_start = 1),
          name = "N_JOURS_CIBLE")
}

# Taux de remplissage relatif d'une cellule : son CA moyen rapporté à la
# meilleure cellule du même mois et du même service (le samedi midi en
# général). 1 = la cellule la plus pleine du mois ; 0.3 = un creux.
remplissage_relatif <- function(cellules) {
  cellules |>
    group_by(MOIS, SERVICE) |>
    mutate(REMPLISSAGE = if (max(CA_MOYEN) > 0) CA_MOYEN / max(CA_MOYEN) else 0) |>
    ungroup()
}

# Les cellules réputées pleines : samedi et dimanche midi par défaut.
CELLULES_PLEINES <- tibble(JOUR_SEMAINE = c(6L, 7L), SERVICE = "Jour")

# Un scénario de croissance, appliqué cellule par cellule :
#   prix          hausse appliquée partout (l'inflation de la carte)
#   volume        hausse de fréquentation sur les cellules non pleines
#   mode          "uniforme" : `volume` sur toute cellule non pleine
#                 "gradue"   : `volume` x (1 - remplissage) : plein gaz sur
#                              les creux, presque rien sur ce qui est presque
#                              plein
#   pleines       les cellules qui ne gagnent que le prix
#   mois_pleins   restreint « pleines » à certains mois (NULL = toute l'année)
# Le facteur total est (1 + prix) x (1 + volume de la cellule).
scenario <- function(nom, prix = 0, volume = 0, mode = "uniforme",
                     pleines = CELLULES_PLEINES, mois_pleins = NULL) {
  stopifnot(mode %in% c("uniforme", "gradue"))
  list(nom = nom, prix = prix, volume = volume, mode = mode,
       pleines = pleines, mois_pleins = mois_pleins)
}

applique_scenario <- function(cellules, sc) {
  pleines <- sc$pleines |>
    mutate(JOUR_SEMAINE = as.integer(JOUR_SEMAINE), PLEINE = TRUE)
  cellules |>
    mutate(JOUR_SEMAINE = as.integer(JOUR_SEMAINE)) |>
    remplissage_relatif() |>
    left_join(pleines, by = c("JOUR_SEMAINE", "SERVICE")) |>
    mutate(PLEINE = coalesce(PLEINE, FALSE) &
             (is.null(sc$mois_pleins) | MOIS %in% sc$mois_pleins),
           HAUSSE_VOLUME = case_when(
             PLEINE                 ~ 0,
             sc$mode == "uniforme"  ~ sc$volume,
             TRUE                   ~ sc$volume * (1 - REMPLISSAGE)),
           FACTEUR = (1 + sc$prix) * (1 + HAUSSE_VOLUME),
           SCENARIO = sc$nom)
}

# La projection : CA moyen de la cellule x nombre de jours dans l'année
# cible x facteur du scénario. Une ligne par mois x jour x service.
projette_ca <- function(cellules, calendrier, sc) {
  applique_scenario(cellules, sc) |>
    left_join(calendrier, by = c("MOIS", "JOUR_SEMAINE")) |>
    mutate(N_JOURS_CIBLE = coalesce(N_JOURS_CIBLE, 0L),
           CA_BASE_CAL = CA_MOYEN * N_JOURS_CIBLE,   # base, calendrier cible
           CA_PROJETE = CA_BASE_CAL * FACTEUR)
}

# Résumés d'une ou plusieurs projections (bind_rows de projette_ca()).
resume_par <- function(proj, par) {
  proj |>
    group_by(across(all_of(c("SCENARIO", par)))) |>
    summarise(CA_BASE = sum(CA_BASE), CA_BASE_CAL = sum(CA_BASE_CAL),
              CA_PROJETE = sum(CA_PROJETE), .groups = "drop") |>
    mutate(EVOLUTION = CA_PROJETE / CA_BASE - 1)
}

# Les ratios de semaine qu'implique la projection : la part de chaque jour
# dans le CA moyen d'un jour calendaire. À comparer aux ratios du script 1.
ratios_implicites <- function(proj) {
  proj |>
    group_by(SCENARIO, JOUR_SEMAINE) |>
    summarise(CA = sum(CA_PROJETE) / sum(N_JOURS_CIBLE), .groups = "drop_last") |>
    mutate(POIDS = CA / sum(CA)) |>
    ungroup()
}

# Part de chaque taux de TVA dans le CA HTVA, par mois, pour ventiler le CA
# projeté comme le classeur d'objectifs (6 %, 12 %, 21 %). Depuis les tickets
# hydratés (DB_TICKET complet : CA_HTVA et TAUX_TVA).
parts_tva_mensuelles <- function(ticket, annee) {
  ticket |>
    filter(year(DATE) == annee, !is.na(TAUX_TVA), !is.na(CA_HTVA)) |>
    mutate(MOIS = month(DATE),
           TAUX = case_when(abs(TAUX_TVA - 0.06) < 1e-6 ~ "CA_HTVA_NOURRITURE_6",
                            abs(TAUX_TVA - 0.12) < 1e-6 ~ "CA_HTVA_NOURRITURE_12",
                            TRUE                        ~ "CA_HTVA_BOISSON_21")) |>
    group_by(MOIS, TAUX) |>
    summarise(CA = sum(CA_HTVA), .groups = "drop_last") |>
    mutate(PART = CA / sum(CA)) |>
    ungroup() |>
    select(MOIS, TAUX, PART)
}

# Le CA mensuel projeté au format du classeur d'objectifs : HTVA total,
# ventilé par taux, et TVAC (même formule que transmute_objectifs()).
format_objectifs <- function(mensuel, parts) {
  res <- mensuel |>
    select(SCENARIO, MOIS, CA_HTVA = CA_PROJETE) |>
    left_join(parts, by = "MOIS", relationship = "many-to-many") |>
    mutate(V = CA_HTVA * PART) |>
    select(-PART) |>
    pivot_wider(names_from = TAUX, values_from = V, values_fill = 0)
  # Un mois sans part connue laisse une colonne NA ; un taux jamais vu, rien.
  for (col in c("CA_HTVA_NOURRITURE_6", "CA_HTVA_NOURRITURE_12",
                "CA_HTVA_BOISSON_21"))
    if (!col %in% names(res)) res[[col]] <- 0
  res |>
    select(-any_of("NA")) |>
    mutate(CA_TVAC = 1.06 * CA_HTVA_NOURRITURE_6 +
             1.12 * CA_HTVA_NOURRITURE_12 + 1.21 * CA_HTVA_BOISSON_21)
}
