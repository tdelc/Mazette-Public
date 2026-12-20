# Projection du CA HTVA de l'année prochaine, par scénarios, pour le budget.
#
# Principe : on part de l'année de base (2026, complétée jusqu'au 31/12 si
# elle n'est pas finie), découpée en cellules mois x jour de semaine x
# service (Jour = 8 h-16 h, Soir). Chaque cellule donne un CA moyen par jour
# calendaire ; on le multiplie par le nombre de ces jours dans l'année cible
# (2027 n'a pas le même nombre de samedis par mois que 2026), puis par la
# croissance du scénario.
#
# La croissance se décompose en deux :
#   prix    : partout, y compris là où on est plein (l'inflation de la carte)
#   volume  : seulement là où il reste de la place. Samedi et dimanche midi
#             sont réputés pleins et ne gagnent que le prix.
#
# Scénarios fournis (à modifier dans la section Paramètres) :
#   A. « +7 % sauf week-end midi » : la première idée
#   B. « 3 % prix + X % volume sur les creux », X de 0 à 10 %
#   C. comme B, mais gradué : le volume va surtout aux cellules les plus
#      creuses (mardi soir) et presque pas à celles qui sont presque pleines
#      (vendredi soir)
#
# À lancer depuis la racine du dépôt, tables chargées (cf. 01_ratios_semaine.R).

source("analyses/budget/fonctions_budget.R")
suppressPackageStartupMessages(library(ggplot2))
charge_tables_budget(c("DB_KPI_SIMPLE"))

#### Paramètres ####

ANNEE_BASE  <- 2026
ANNEE_CIBLE <- ANNEE_BASE + 1
DOSSIER_SORTIE <- "outputs/budget"
dir.create(DOSSIER_SORTIE, showWarnings = FALSE, recursive = TRUE)

# Les cellules pleines : samedi (6) et dimanche (7) midi. Ajouter une ligne
# pour en déclarer d'autres, p. ex. tibble(JOUR_SEMAINE = 5L, SERVICE = "Soir").
PLEINES <- CELLULES_PLEINES
# Pleines toute l'année (NULL) ou seulement certains mois, p. ex. 4:9.
MOIS_PLEINS <- NULL

# Fermetures déjà connues pour l'année cible, en plus de celles qui se
# répètent d'elles-mêmes (cf. base_cellules()). Exemple :
# FERMETURES <- seq(as.Date("2027-08-02"), as.Date("2027-08-15"), by = "day")
FERMETURES <- as.Date(character())

HAUSSE_PRIX <- 0.03
VOLUMES_TESTES <- c(0, 0.02, 0.04, 0.06, 0.08, 0.10)
VOLUME_RETENU  <- 0.04      # pour les tableaux détaillés des scénarios B et C

scenarios <- list(
  scenario("A. +7 % sauf WE midi", prix = 0, volume = 0.07,
           pleines = PLEINES, mois_pleins = MOIS_PLEINS),
  scenario(sprintf("B. %g %% prix + %g %% creux", 100 * HAUSSE_PRIX,
                   100 * VOLUME_RETENU),
           prix = HAUSSE_PRIX, volume = VOLUME_RETENU,
           pleines = PLEINES, mois_pleins = MOIS_PLEINS),
  scenario(sprintf("C. %g %% prix + jusqu'à %g %% gradué", 100 * HAUSSE_PRIX,
                   100 * 2 * VOLUME_RETENU),
           prix = HAUSSE_PRIX, volume = 2 * VOLUME_RETENU, mode = "gradue",
           pleines = PLEINES, mois_pleins = MOIS_PLEINS),
  scenario("Z. 3 % prix seul", prix = HAUSSE_PRIX, volume = 0,
           pleines = PLEINES, mois_pleins = MOIS_PLEINS))

#### La base ####

jours <- prepare_jours(DB_KPI_SIMPLE,
                       date_min = as.Date(paste0(ANNEE_BASE - 1, "-01-01")))
base <- complete_annee(jours, ANNEE_BASE)
compl <- attr(base, "completion")
if (!is.null(compl)) {
  cat(sprintf(paste0("%d complétée : observée jusqu'au %s, le reste estimé sur ",
                     "%d x %.3f (évolution depuis le 1er janvier) = %s € HTVA ",
                     "ajoutés sur %s au total\n"),
              ANNEE_BASE, format(compl$fin_observee, "%d/%m/%Y"), ANNEE_BASE - 1,
              compl$evolution,
              format(round(sum(base$CA_HTVA[base$ESTIME])), big.mark = " "),
              format(round(sum(base$CA_HTVA)), big.mark = " ")))
}

cellules <- base_cellules(base)
calendrier <- calendrier_cible(ANNEE_CIBLE, FERMETURES)

# Effet calendrier seul : la base rejouée sur le calendrier cible, sans
# croissance. Un mois avec un samedi de plus en 2027 gagne déjà ici.
effet_cal <- projette_ca(cellules, calendrier, scenario("calendrier seul"))
cat(sprintf("Effet calendrier %d -> %d : %+.1f %%\n", ANNEE_BASE, ANNEE_CIBLE,
            100 * (sum(effet_cal$CA_BASE_CAL) / sum(effet_cal$CA_BASE) - 1)))

# Remplissage relatif des cellules : où reste-t-il de la place ?
cat("\nRemplissage relatif moyen (1 = la meilleure cellule du mois)\n")
print(remplissage_relatif(cellules) |>
        group_by(JOUR = libelle_jour(JOUR_SEMAINE), SERVICE) |>
        summarise(R = round(mean(REMPLISSAGE), 2), .groups = "drop") |>
        pivot_wider(names_from = SERVICE, values_from = R))

#### Les scénarios ####

proj <- bind_rows(lapply(scenarios, \(sc) projette_ca(cellules, calendrier, sc)))

annuel <- resume_par(proj, character())
cat("\nCA HTVA", ANNEE_CIBLE, "par scénario\n")
print(annuel |>
        transmute(SCENARIO,
                  BASE = format(round(CA_BASE), big.mark = " "),
                  PROJETE = format(round(CA_PROJETE), big.mark = " "),
                  EVOLUTION = sprintf("%+.1f %%", 100 * EVOLUTION)))

mensuel <- resume_par(proj, "MOIS")
cat("\nPar mois\n")
print(mensuel |>
        select(SCENARIO, MOIS, CA_PROJETE) |>
        mutate(CA_PROJETE = round(CA_PROJETE)) |>
        pivot_wider(names_from = SCENARIO, values_from = CA_PROJETE) |>
        left_join(mensuel |> distinct(MOIS, BASE = round(CA_BASE),
                                      BASE_CAL = round(CA_BASE_CAL)),
                  by = "MOIS") |>
        relocate(BASE, BASE_CAL, .after = MOIS), width = Inf)
cat("(BASE_CAL : la base rejouée sur le calendrier", ANNEE_CIBLE,
    "; un mois avec un samedi de moins y perd déjà)\n")

cat("\nPar jour de semaine et service (évolution vs base)\n")
print(resume_par(proj, c("JOUR_SEMAINE", "SERVICE")) |>
        filter(CA_BASE > 0) |>
        mutate(JOUR = libelle_jour(JOUR_SEMAINE),
               EVOLUTION = sprintf("%+.1f %%", 100 * EVOLUTION)) |>
        select(SCENARIO, JOUR, SERVICE, EVOLUTION) |>
        pivot_wider(names_from = SCENARIO, values_from = EVOLUTION), width = Inf)

#### Sensibilité : 3 % prix + volume variable sur les creux ####

sensib <- bind_rows(lapply(VOLUMES_TESTES, \(v) bind_rows(
  resume_par(projette_ca(cellules, calendrier,
                         scenario("uniforme", HAUSSE_PRIX, v, "uniforme",
                                  PLEINES, MOIS_PLEINS)), character()),
  resume_par(projette_ca(cellules, calendrier,
                         scenario("gradué", HAUSSE_PRIX, v, "gradue",
                                  PLEINES, MOIS_PLEINS)), character())) |>
    mutate(VOLUME = v)))

cat(sprintf("\nSensibilité : %g %% de prix partout + volume sur les creux\n",
            100 * HAUSSE_PRIX))
print(sensib |>
        transmute(VOLUME = paste0(100 * VOLUME, " %"), SCENARIO,
                  CA = round(CA_PROJETE)) |>
        pivot_wider(names_from = SCENARIO, values_from = CA))

g1 <- ggplot(sensib, aes(VOLUME, CA_PROJETE, colour = SCENARIO)) +
  geom_line(linewidth = 1) + geom_point() +
  geom_hline(yintercept = annuel$CA_PROJETE[startsWith(annuel$SCENARIO, "A.")],
             linetype = "dashed") +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::label_number(big.mark = " ", suffix = " €")) +
  labs(x = "Hausse de volume sur les creux", y = paste("CA HTVA", ANNEE_CIBLE),
       colour = NULL,
       title = sprintf("CA %d : %g %% de prix + volume sur les creux",
                       ANNEE_CIBLE, 100 * HAUSSE_PRIX),
       subtitle = "Pointillés : scénario A (+7 % sauf week-end midi)") +
  theme_minimal()
print(g1)
ggsave(file.path(DOSSIER_SORTIE, "sensibilite_ca.png"), g1,
       width = 9, height = 5, dpi = 150)

g2 <- mensuel |>
  ggplot(aes(factor(MOIS), CA_PROJETE, fill = SCENARIO)) +
  geom_col(position = "dodge") +
  geom_point(data = mensuel |> distinct(MOIS, CA_BASE),
             aes(factor(MOIS), CA_BASE), inherit.aes = FALSE,
             shape = 95, size = 10) +
  scale_y_continuous(labels = scales::label_number(big.mark = " ", suffix = " €")) +
  labs(x = "Mois", y = "CA HTVA", fill = NULL,
       title = paste("CA mensuel projeté", ANNEE_CIBLE),
       subtitle = paste("Trait noir :", ANNEE_BASE)) +
  theme_minimal() + theme(legend.position = "bottom")
print(g2)
ggsave(file.path(DOSSIER_SORTIE, "ca_mensuel_projete.png"), g2,
       width = 10, height = 5, dpi = 150)

#### Les ratios de semaine qu'implique la projection ####

# Si on veut que les objectifs journaliers suivent la projection, voilà les
# poids qu'elle suppose (à comparer à 01_ratios_semaine.R).
cat("\nRatios de semaine implicites (%)\n")
print(ratios_implicites(proj) |>
        mutate(JOUR = libelle_jour(JOUR_SEMAINE), POIDS = round(100 * POIDS, 1)) |>
        select(SCENARIO, JOUR, POIDS) |>
        pivot_wider(names_from = JOUR, values_from = POIDS), width = Inf)

#### Au format du classeur d'objectifs ####

# Ventilation par taux de TVA selon les parts de l'année de base, mois par
# mois, depuis les tickets (il faut DB_TICKET complet : le dashboard le
# reconstruit au chargement, hydrate_dans() sinon).
if (exists("DB_TICKET") && !"TAUX_TVA" %in% names(DB_TICKET) &&
    exists("hydrate_dans")) hydrate_dans(globalenv())
if (exists("DB_TICKET") && all(c("TAUX_TVA", "CA_HTVA") %in% names(DB_TICKET))) {
  parts <- parts_tva_mensuelles(DB_TICKET, ANNEE_BASE)
  objectifs <- format_objectifs(mensuel, parts) |>
    mutate(across(starts_with("CA_"), round))
  cat("\nObjectifs mensuels", ANNEE_CIBLE, "au format du classeur\n")
  print(objectifs, n = Inf, width = Inf)
  write.csv(objectifs, file.path(DOSSIER_SORTIE,
                                 paste0("objectifs_", ANNEE_CIBLE, ".csv")),
            row.names = FALSE)
} else {
  cat("\nDB_TICKET complet absent : pas de ventilation par taux de TVA.\n")
}

write.csv(proj, file.path(DOSSIER_SORTIE,
                          paste0("projection_", ANNEE_CIBLE, "_cellules.csv")),
          row.names = FALSE)
write.csv(mensuel, file.path(DOSSIER_SORTIE,
                             paste0("projection_", ANNEE_CIBLE, "_mensuel.csv")),
          row.names = FALSE)
write.csv(sensib, file.path(DOSSIER_SORTIE,
                            paste0("sensibilite_", ANNEE_CIBLE, ".csv")),
          row.names = FALSE)
