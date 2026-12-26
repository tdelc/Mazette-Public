# Les analyses de budget (analyses/budget/) : ratios de semaine et projection.
#
# Sur des ventes simulées dont on connaît la vérité : des poids de semaine
# donnés, un samedi midi plein. Ce qui compte :
#   1. les poids estimés retrouvent les poids simulés, lundi fermé à 0 ;
#   2. un jeu de ratios juste ne laisse aucun biais par jour ;
#   3. la projection : sans croissance, elle rend la base (au calendrier
#      près) ; les cellules pleines ne prennent que le prix ; le mode gradué
#      ne donne rien à la cellule la plus pleine ;
#   4. l'année incomplète se complète sans toucher aux jours observés.
suppressMessages({library(dplyr); library(tibble); library(tidyr)
                  library(lubridate)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
proche <- function(a, b, tol = 1e-6) isTRUE(all(abs(a - b) < tol))

source("analyses/budget/fonctions_budget.R", encoding = "UTF-8", local = TRUE)
source("R/objectifs.R", encoding = "UTF-8", local = TRUE)

#### Données simulées ####

VRAIS <- c(0, 0.08, 0.10, 0.12, 0.20, 0.30, 0.20)
simule <- function(debut, fin, bruit = 0) {
  set.seed(1)
  tibble(DATE = seq(as.Date(debut), as.Date(fin), by = "day")) |>
    mutate(j = wday(DATE, week_start = 1),
           CA_HTVA = 10000 * VRAIS[j] * (1 + bruit * rnorm(n())),
           Jour = CA_HTVA * if_else(j %in% 6:7, 0.6, 0.3),
           Soir = CA_HTVA - Jour, CA_TVAC = CA_HTVA * 1.15) |>
    filter(CA_HTVA > 0) |>          # lundi : pas de ligne, comme un jour fermé
    select(-j)
}
kpi <- simule("2025-01-01", "2026-12-31")
jours <- prepare_jours(kpi)

ok("prepare_jours : un jour par date, lundi fermé",
   nrow(jours) == 730 && !any(jours$OUVERT[jours$JOUR_SEMAINE == 1]))

#### 1. Poids ####

p <- poids_observes(jours)
ok("poids : retrouve les poids simulés", proche(p$POIDS, VRAIS))
ok("poids : lundi 0, somme 1", p$POIDS[1] == 0 && proche(sum(p$POIDS), 1))

# Un lundi ouvert une fois (privatisation) ne lui donne pas de poids.
k2 <- bind_rows(kpi, tibble(DATE = as.Date("2025-03-03"), CA_HTVA = 5000,
                            Jour = 0, Soir = 5000, CA_TVAC = 5750))
p2 <- poids_observes(prepare_jours(k2))
ok("poids : un lundi isolé ne compte pas", p2$POIDS[1] == 0)

ok("arrondit_ratios : somme 1, au pas",
   proche(sum(arrondit_ratios(c(0, .0812, .1033, .1191, .2, .2964, .2))), 1))

# Jour / Soir manquants : reconstruits sur la part moyenne de la cellule.
k3 <- kpi; k3$Jour[1] <- NA; k3$Soir[1] <- NA
j3 <- prepare_jours(k3)
ok("prepare_jours : Jour/Soir manquants recomposés",
   proche(j3$Jour[1] + j3$Soir[1], j3$CA_HTVA[1]) &&
     proche(j3$Jour[1], jours$Jour[1]))

# Cache de l'import de main : Jour + Soir vaut le TVAC. La sortie revient au
# HTVA, part du midi intacte, et la base de projection aussi.
k4 <- kpi |> mutate(Jour = Jour * 1.15, Soir = Soir * 1.15)
j4 <- prepare_jours(k4)
ok("prepare_jours : Jour + Soir recalé sur CA_HTVA",
   proche(j4$Jour + j4$Soir, j4$CA_HTVA) && proche(j4$Jour, jours$Jour))
ok("base_cellules : total = CA HTVA même si la source est au TVAC",
   proche(sum(base_cellules(j4 |> filter(ANNEE == 2026))$CA_BASE),
          sum(j4$CA_HTVA[j4$ANNEE == 2026]), 1e-4))

#### 2. Évaluation ####

e_vrai <- evalue_ratios(jours, VRAIS, "vrais")
e_act  <- evalue_ratios(jours, RATIOS_OBJECTIF_SEMAINE, "actuels")
ok("evalue_ratios : ratios justes, erreur nulle",
   proche(e_vrai$ERREUR_PCT, 0, 1e-9))
ok("evalue_ratios : ratios justes, biais 100 %",
   proche(unlist(select(e_vrai, BIAIS_mardi:BIAIS_dimanche)), 1))
ok("evalue_ratios : ratios actuels, mardi sous-pondéré",
   e_act$BIAIS_mardi > 1 && e_act$ERREUR_PCT > 0)

# Atteinte relative : objectifs faits avec les ratios actuels, sur un CA
# mensuel doublé -> atteinte 50 % mais relative identique à evalue_ratios.
obj <- bind_rows(lapply(1:12, \(m) calculer_objectifs_journaliers(
  2026, m, 2 * sum(jours$CA_HTVA[jours$ANNEE == 2026 & jours$MOIS == m]), 0)))
a <- atteinte_par_jour(jours, obj, 2026)
ok("atteinte : 50 % brut", proche(sum(a$REEL) / sum(a$OBJECTIF), 0.5))
ok("atteinte relative : mardi > 100 %, samedi proche",
   a$ATTEINTE_RELATIVE[a$JOUR_SEMAINE == 2] > 1.1 &&
     abs(a$ATTEINTE_RELATIVE[a$JOUR_SEMAINE == 6] - 1) < 0.05)

# Ratios par saison : une table MOIS x JOUR_SEMAINE complète.
rs <- ratios_par_saison(poids_observes(jours |> mutate(SAISON = saison_terrasse(MOIS)),
                                       par = "SAISON"))
ok("ratios_par_saison : 84 cellules", nrow(rs) == 84 && !anyNA(rs$RATIO))
ok("evalue_ratios accepte une table", proche(evalue_ratios(jours, rs)$ERREUR_PCT, 0, 1e-9))

#### 3. Projection ####

base <- jours |> filter(ANNEE == 2026)
cel <- base_cellules(base)
cal26 <- calendrier_cible(2026)
cal27 <- calendrier_cible(2027)

p0 <- projette_ca(cel, cal26, scenario("rien"))
ok("projection : sans croissance ni changement de calendrier, rend la base",
   proche(sum(p0$CA_PROJETE), sum(base$CA_HTVA), 1e-4))

pa <- projette_ca(cel, cal27, scenario("A", prix = 0, volume = 0.07))
sam_midi <- pa$JOUR_SEMAINE == 6 & pa$SERVICE == "Jour"
ok("projection A : samedi midi ne bouge pas", proche(pa$FACTEUR[sam_midi], 1))
ok("projection A : mardi soir +7 %",
   proche(pa$FACTEUR[pa$JOUR_SEMAINE == 2 & pa$SERVICE == "Soir"], 1.07))

pb <- projette_ca(cel, cal27, scenario("B", prix = 0.03, volume = 0.04))
ok("projection B : plein = prix seul", proche(pb$FACTEUR[sam_midi], 1.03))
ok("projection B : creux = prix x volume",
   proche(pb$FACTEUR[pb$JOUR_SEMAINE == 3 & pb$SERVICE == "Jour"], 1.03 * 1.04))

# Gradué : la meilleure cellule du soir (vendredi soir, non déclarée pleine)
# ne gagne que le prix ; une cellule creuse gagne presque tout le volume.
pc <- projette_ca(cel, cal27, scenario("C", prix = 0.03, volume = 0.10,
                                       mode = "gradue"))
ok("projection C : meilleure cellule du service, prix seul",
   proche(pc$FACTEUR[pc$JOUR_SEMAINE == 5 & pc$SERVICE == "Soir"], 1.03))
ok("projection C : mardi soir gagne plus que samedi soir",
   all(pc$FACTEUR[pc$JOUR_SEMAINE == 2 & pc$SERVICE == "Soir"] >
         pc$FACTEUR[pc$JOUR_SEMAINE == 6 & pc$SERVICE == "Soir"]))

# Restreindre les pleines à l'été : samedi midi de janvier gagne le volume.
pe <- projette_ca(cel, cal27, scenario("E", 0, 0.07, mois_pleins = 4:9))
ok("mois_pleins : plein en juillet, pas en janvier",
   proche(pe$FACTEUR[sam_midi & pe$MOIS == 7], 1) &&
     proche(pe$FACTEUR[sam_midi & pe$MOIS == 1], 1.07))

# Fermetures : deux semaines d'août en moins.
ferme <- seq(as.Date("2027-08-02"), as.Date("2027-08-15"), by = "day")
ok("calendrier_cible : fermetures retirées",
   sum(calendrier_cible(2027, ferme)$N_JOURS_CIBLE) == 365 - 14)

r <- resume_par(pb, "MOIS")
ok("resume_par : 12 mois, total cohérent",
   nrow(r) == 12 && proche(sum(r$CA_PROJETE), sum(pb$CA_PROJETE), 1e-4))

ri <- ratios_implicites(projette_ca(cel, cal27, scenario("rien")))
ok("ratios_implicites : retrouve les poids", proche(ri$POIDS, VRAIS, 1e-3))

#### 4. Année incomplète ####

part <- prepare_jours(kpi |> filter(DATE <= as.Date("2026-12-19")))
comp <- complete_annee(part, 2026)
ok("complete_annee : jusqu'au 31/12", max(comp$DATE) == as.Date("2026-12-31") &&
     nrow(comp) == 365)
ok("complete_annee : 12 jours estimés, observés intacts",
   sum(comp$ESTIME) == 12 &&
     proche(comp$CA_HTVA[!comp$ESTIME], part$CA_HTVA[part$ANNEE == 2026]))
ok("complete_annee : évolution 1 sur ventes stables",
   proche(attr(comp, "completion")$evolution, 1, 0.01))

#### Ventilation TVA ####

tk <- tibble(DATE = as.Date(c("2026-01-05", "2026-01-06", "2026-01-07")),
             TAUX_TVA = c(0.06, 0.12, 0.21), CA_HTVA = c(10, 30, 60))
pt <- parts_tva_mensuelles(tk, 2026)
fo <- format_objectifs(tibble(SCENARIO = "x", MOIS = 1, CA_PROJETE = 1000), pt)
ok("format_objectifs : ventilation et TVAC",
   proche(fo$CA_HTVA_BOISSON_21, 600) &&
     proche(fo$CA_TVAC, 1.06 * 100 + 1.12 * 300 + 1.21 * 600))
