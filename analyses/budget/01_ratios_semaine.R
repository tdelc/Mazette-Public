# Faut-il changer les ratios de la semaine d'objectif journalier ?
#
# L'objectif d'un mois se répartit sur ses jours selon un poids par jour de
# semaine (RATIOS_OBJECTIF_SEMAINE, R/objectifs.R : lundi 0, mardi 6,5 %,
# mercredi 10 %, jeudi 12,5 %, vendredi 21 %, samedi 29 %, dimanche 21 %).
# Ce script dit si ces poids collent encore aux ventes, et en propose d'autres.
#
# À lancer depuis la racine du dépôt, ligne par ligne dans RStudio, avec les
# tables déjà chargées (dashboard ouvert ou cache chargé). Sinon le cache
# local le plus récent est chargé.
#
# Ce qu'il produit (console + outputs/budget/) :
#   1. les poids observés, année par année, contre les ratios actuels
#   2. l'atteinte des objectifs de l'année par jour de semaine
#   3. les poids par saison et par mois : faut-il des ratios d'été ?
#   4. un test honnête : ratios estimés sur l'an passé, jugés sur cette année
#   5. une proposition, prête à coller dans R/objectifs.R

source("analyses/budget/fonctions_budget.R")
if (!exists("RATIOS_OBJECTIF_SEMAINE")) source("R/objectifs.R")
suppressPackageStartupMessages(library(ggplot2))
charge_tables_budget(c("DB_KPI_SIMPLE", "DB_OBJECTIFS"))

#### Paramètres ####

ANNEE_BILAN   <- 2026
ANNEE_PREC    <- ANNEE_BILAN - 1
# Les poids proposés s'estiment sur les 12 derniers mois complets : assez
# pour couvrir une saison entière, assez court pour suivre les habitudes.
MOIS_ESTIMATION <- 12
DOSSIER_SORTIE <- "outputs/budget"
dir.create(DOSSIER_SORTIE, showWarnings = FALSE, recursive = TRUE)

ratios_actuels <- RATIOS_OBJECTIF_SEMAINE / sum(RATIOS_OBJECTIF_SEMAINE)

# Les jours depuis le début de la plus ancienne année utile. Le mois en
# cours, incomplet, est écarté : sa répartition n'est pas encore faite.
jours <- prepare_jours(DB_KPI_SIMPLE, date_min = as.Date("2023-01-01"))
fin_mois_complet <- floor_date(max(jours$DATE) + 1, "month") - 1
jours <- jours |> filter(DATE <= fin_mois_complet)
cat("Données jusqu'au", format(fin_mois_complet, "%d/%m/%Y"),
    "(dernier mois complet)\n")

#### 1. Poids observés par année ####

poids_annee <- poids_observes(jours, par = "ANNEE")
cat("\nPoids observés (CA moyen d'un jour ouvert, en % de la semaine)\n")
print(poids_en_colonnes(poids_annee, "ANNEE") |>
        bind_rows(tibble(ANNEE = 0, !!!setNames(as.list(round(100 * ratios_actuels, 1)),
                                                JOURS_SEMAINE))) |>
        mutate(ANNEE = if_else(ANNEE == 0, "actuels", as.character(ANNEE))))

cat("\nTaux d'ouverture par jour (", ANNEE_BILAN, ")\n", sep = "")
print(poids_annee |> filter(ANNEE == ANNEE_BILAN) |>
        transmute(JOUR = libelle_jour(JOUR_SEMAINE), N_OUVERTS, N_JOURS,
                  TAUX_OUVERTURE = round(100 * TAUX_OUVERTURE),
                  CA_MOYEN = round(CA_MOYEN)))

# La médiane, pour voir si quelques soirées exceptionnelles tirent un jour.
cat("\nMême chose à la médiane (insensible aux soirées exceptionnelles)\n")
print(poids_en_colonnes(poids_observes(jours, "ANNEE", stat = "mediane"), "ANNEE"))

g1 <- poids_annee |>
  mutate(JOUR = libelle_jour(JOUR_SEMAINE)) |>
  ggplot(aes(JOUR, POIDS, fill = factor(ANNEE))) +
  geom_col(position = "dodge") +
  geom_point(data = tibble(JOUR = libelle_jour(1:7), POIDS = ratios_actuels),
             aes(JOUR, POIDS), inherit.aes = FALSE, shape = 95, size = 14) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Poids dans la semaine", fill = "Année",
       title = "Poids observés par jour de semaine",
       subtitle = "Trait noir : ratios actuels") +
  theme_minimal()
print(g1)
ggsave(file.path(DOSSIER_SORTIE, "ratios_par_annee.png"), g1,
       width = 9, height = 5, dpi = 150)

#### 2. Atteinte des objectifs de l'année, par jour ####

# ATTEINTE_RELATIVE > 100 % : ce jour fait mieux que ce qu'on lui demande,
# à objectif mensuel juste. C'est le signe d'un ratio trop bas.
atteinte <- atteinte_par_jour(jours, DB_OBJECTIFS, ANNEE_BILAN)
cat("\nAtteinte des objectifs", ANNEE_BILAN, "par jour de semaine\n")
print(atteinte |>
        transmute(JOUR, REEL = round(REEL), OBJECTIF = round(OBJECTIF),
                  ATTEINTE = paste0(round(100 * ATTEINTE), " %"),
                  ATTEINTE_RELATIVE = paste0(round(100 * ATTEINTE_RELATIVE), " %"),
                  JOURS_ATTEINTS = paste0(round(100 * JOURS_ATTEINTS), " %")))

#### 3. Saisons et mois ####

jours <- jours |> mutate(SAISON = saison_terrasse(MOIS))
recents <- jours |> filter(DATE > fin_mois_complet - months(MOIS_ESTIMATION))

poids_saison <- poids_observes(recents, par = "SAISON")
cat("\nPoids par saison (", MOIS_ESTIMATION, " derniers mois)\n", sep = "")
print(poids_en_colonnes(poids_saison, "SAISON"))

# Par mois, toutes années confondues : un mois atypique (vacances, fêtes)
# se voit ici.
poids_mois <- poids_observes(jours, par = "MOIS")
cat("\nPoids par mois (toutes années)\n")
print(poids_en_colonnes(poids_mois, "MOIS"), n = 12)

g2 <- poids_mois |>
  mutate(JOUR = libelle_jour(JOUR_SEMAINE)) |>
  filter(JOUR_SEMAINE != 1) |>
  ggplot(aes(MOIS, POIDS, colour = JOUR)) +
  geom_line(linewidth = 1) +
  geom_hline(data = tibble(JOUR = libelle_jour(2:7), POIDS = ratios_actuels[2:7]),
             aes(yintercept = POIDS, colour = JOUR), linetype = "dashed") +
  scale_x_continuous(breaks = 1:12) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Mois", y = "Poids", colour = NULL,
       title = "Poids de chaque jour selon le mois",
       subtitle = "Pointillés : ratios actuels") +
  theme_minimal()
print(g2)
ggsave(file.path(DOSSIER_SORTIE, "ratios_par_mois.png"), g2,
       width = 9, height = 5, dpi = 150)

#### 4. Test : estimé sur l'an passé, jugé sur l'année du bilan ####

# Les ratios « proposés » sont estimés sur ANNEE_PREC seulement, puis on
# regarde comment ils auraient réparti les mois de ANNEE_BILAN. Le jeu qui
# gagne ici gagnera vraisemblablement aussi l'an prochain.
appr <- jours |> filter(ANNEE == ANNEE_PREC)
test <- jours |> filter(ANNEE == ANNEE_BILAN)

p_appr_annuel <- poids_observes(appr)$POIDS
p_appr_saison <- ratios_par_saison(poids_observes(appr, par = "SAISON"))
p_appr_mediane <- poids_observes(appr, stat = "mediane")$POIDS

comparaison <- bind_rows(
  evalue_ratios(test, ratios_actuels, "actuels"),
  evalue_ratios(test, p_appr_annuel, paste("annuels", ANNEE_PREC)),
  evalue_ratios(test, p_appr_mediane, paste("annuels médiane", ANNEE_PREC)),
  evalue_ratios(test, p_appr_saison, paste("été/hiver", ANNEE_PREC)))
cat("\nTest sur", ANNEE_BILAN, ": erreur de l'objectif journalier à CA mensuel connu\n")
cat("(BIAIS_x = CA réel / objectif réparti ; 100 % = juste)\n")
print(comparaison |>
        mutate(ERREUR_JOUR = round(ERREUR_JOUR),
               ERREUR_PCT = paste0(round(100 * ERREUR_PCT, 1), " %"),
               across(starts_with("BIAIS_"), \(x) round(100 * x))) |>
        select(-BIAIS_lundi), width = Inf)

#### 5. Proposition ####

poids_recents <- poids_observes(recents)
proposition <- arrondit_ratios(poids_recents$POIDS)
proposition_saison <- poids_saison |>
  group_by(SAISON) |>
  mutate(RATIO = arrondit_ratios(POIDS)) |>
  ungroup()

cat("\nRatios proposés (", MOIS_ESTIMATION, " derniers mois) :\n", sep = "")
print(tibble(JOUR = libelle_jour(1:7),
             ACTUEL = round(100 * ratios_actuels, 1),
             PROPOSE = round(100 * proposition, 1),
             ECART = round(PROPOSE - ACTUEL, 1)))
cat("\nÀ coller dans R/objectifs.R :\n")
cat("RATIOS_OBJECTIF_SEMAINE <- c(", paste(proposition, collapse = ", "), ")\n",
    sep = "")
cat("\nVariante été / hiver (si le test du point 4 la donne gagnante) :\n")
for (s in unique(proposition_saison$SAISON))
  cat(s, ": c(", paste(proposition_saison$RATIO[proposition_saison$SAISON == s],
                        collapse = ", "), ")\n", sep = "")

write.csv(poids_en_colonnes(poids_annee, "ANNEE"),
          file.path(DOSSIER_SORTIE, "poids_par_annee.csv"), row.names = FALSE)
write.csv(comparaison, file.path(DOSSIER_SORTIE, "test_ratios.csv"),
          row.names = FALSE)
write.csv(atteinte, file.path(DOSSIER_SORTIE, paste0("atteinte_", ANNEE_BILAN, ".csv")),
          row.names = FALSE)
