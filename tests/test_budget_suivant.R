# Préparer le budget de l'année suivante. Montants inventés.
#
# Ce qui peut mentir ici sans faire d'erreur : une hausse de la carte qui
# gonfle les achats, des arrondis qui déplacent le total, un export que
# l'import lirait de travers.
suppressMessages({library(dplyr); library(tibble); library(tidyr)
                  library(lubridate); library(stringr); library(plotly)
                  library(shiny)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
COUL_VERT<-"#5B7B5A"; COUL_AMBRE<-"#d98236"; COUL_ROUGE<-"#c0392b"
COUL_NEUTRE<-"#8d7b68"; COUL_BRUN<-"#732c02"; COUL_MATIERE<-"#d3c0ac"
vecteur_mois_court <- c("janv.","févr.","mars","avr.","mai","juin",
                        "juil.","août","sept.","oct.","nov.","déc.")
for (f in c("helpers", "theme", "kpi", "date", "objectifs", "plan_comptable",
            "exploitation", "budget", "budget_suivant"))
  source(paste0("R/", f, ".R"), encoding = "UTF-8", local = TRUE)
proche <- function(a, b, tol = 0.01) all(abs(a - b) < tol)

MOIS <- as.Date(sprintf("2026-%02d-01", 1:12))
MONTANTS <- c(CA = 40000, AUTRES = 1000, MATIERES = 8000, REMUNERATION = 20000,
              GENERAUX = 9000, TAXES = 500, FINANCIER = 300, AMORTISSEMENT = 5000)
budget <- crossing(PERIODE = MOIS, POSTE = names(MONTANTS)) %>%
  mutate(BUDGET = unname(MONTANTS[POSTE]))

#### La base ####

# Dix mois faits à 42 000 €, novembre en cours, décembre pas commencé.
sit <- budget %>% filter(PERIODE < as.Date("2026-12-01")) %>%
  transmute(PERIODE, POSTE, FINI = PERIODE < as.Date("2026-11-01"),
            FINAL = if_else(POSTE == "CA", 42000, BUDGET),
            STATUT = if_else(POSTE == "CA", "Caisse", "Comptabilisé"))
base <- base_budget(sit, budget, 2026)
b <- function(p, m) base[base$POSTE == p & base$PERIODE == as.Date(m), ]
ok("la base a douze mois pour chaque poste", nrow(base) == 96)
ok("un mois pas commencé prend son budget",
   b("CA", "2026-12-01")$BASE == 40000 && b("CA", "2026-12-01")$STATUT == "Budget")
ok("un mois en cours n'est pas donné pour un relevé",
   b("CA", "2026-11-01")$BASE == 42000 && b("CA", "2026-11-01")$STATUT == "Estimé")
ok("la phrase dit de quoi la base est faite",
   phrase_base(base) ==
     "Base 2026 : 10 mois comptabilisés ; nov. estimé en partie ; déc. repris du budget.")
ok("une année sans budget n'a pas de base", is.null(base_budget(sit, budget, 2031)))
ok("une année pas commencée est toute au budget",
   all(base_budget(sit[0, ], budget, 2026)$STATUT == "Budget"))

#### Les hausses ####

plate <- base_budget(sit[0, ], budget, 2026)
R0 <- reglages_defaut() %>% mutate(HAUSSE = 0)
regle <- function(r, p, ...) { v <- list(...); r[r$POSTE == p, names(v)] <- v; r }
an <- function(s, p) sum(s$BUDGET[s$POSTE == p])
fait <- function(r = R0, ...) budget_suivant(plate, r, ...)

s0 <- fait()
ok("sans hausse, le budget est la base",
   all(vapply(names(MONTANTS), function(p) proche(an(s0, p), 12 * MONTANTS[[p]]), TRUE)))
ok("il porte sur l'année d'après", all(year(s0$PERIODE) == 2027))
s <- fait(regle(R0, "CA", HAUSSE = 5))
ok("monter ses prix ne fait pas acheter plus",
   proche(an(s, "CA"), 504000) && proche(an(s, "MATIERES"), 96000))
s <- fait(clients = 5)
ok("un client de plus, si",
   proche(an(s, "CA"), 504000) && proche(an(s, "MATIERES"), 100800, 51))
s <- fait(clients = 10, place = rep(0.7, 12))
ok("les clients en plus n'entrent que là où il reste de la place",
   proche(an(s, "CA"), 480000 * 1.07, 51))
s <- fait(regle(R0, "REMUNERATION", HAUSSE = 2, AJOUT = 6000))
ok("un pourcentage et un montant se cumulent",
   proche(an(s, "REMUNERATION"), 240000 * 1.02 + 6000, 51))
s <- fait(regle(R0, "GENERAUX", HAUSSE = NA, AJOUT = NA))
ok("une case vidée vaut zéro", proche(an(s, "GENERAUX"), 108000))

#### Les mois ####

saison <- plate %>% mutate(BASE = if_else(POSTE == "CA", 30000 + 2000 * month(PERIODE), BASE))
mois <- function(s, p) s$BUDGET[s$POSTE == p]
s <- budget_suivant(saison, R0, arrondi = 10)
ok("les matières suivent la saison du CA",
   proche(mois(s, "MATIERES") / sum(mois(s, "MATIERES")),
          mois(s, "CA") / sum(mois(s, "CA")), 1e-3))
ok("les autres postes sont en douze parts égales",
   n_distinct(mois(s, "REMUNERATION")) == 1)
x <- plate %>% mutate(BASE = if_else(POSTE == "GENERAUX" & month(PERIODE) == 3, 20000, BASE))
s <- budget_suivant(x, regle(R0, "GENERAUX", DECOUPAGE = "base"))
ok("ou comme l'année de base, sur demande", mois(s, "GENERAUX")[3] == 20000)
x <- c(3333, 3333, 3333, rep(1234.5, 9))
ok("l'arrondi ne déplace pas le total",
   abs(sum(arrondit_mois(x, 500)) - sum(x)) <= 250 &&
     all(arrondit_mois(x, 500) %% 500 == 0))

#### Le calendrier ####

jours <- tibble(DATE = seq(as.Date("2026-01-01"), as.Date("2026-12-31"), by = "day"))
sam <- jours %>% mutate(CA = if_else(wday(DATE, week_start = 1) == 6, 1000, 0))
k <- effet_calendrier(sam, 2026, 2027)
# Cinq samedis en janvier 2026 et en janvier 2027 ; quatre puis cinq en juillet.
nb <- function(a, m) { d <- seq(as.Date(sprintf("%d-%02d-01", a, m)), by = "day", length.out = 28 + 3)
  sum(wday(d[month(d) == m], week_start = 1) == 6) }
ok("un mois qui gagne un samedi pèse plus",
   proche(k, vapply(1:12, function(m) nb(2027, m) / nb(2026, m), 0)))
ok("sans ventes, le calendrier ne change rien",
   identical(effet_calendrier(sam[0, ], 2026, 2027), rep(1, 12)))
kpi <- jours %>% mutate(Jour = 100, Soir = 100)
pl <- part_avec_place(kpi, 2026)
ok("les midis du week-end sont pleins, les soirs non",
   all(pl < 1) && all(pl > 0.8) &&
     proche(pl[2], 1 - 8 / 56))   # février 2026 : quatre week-ends, 28 jours

#### La comparaison ####

s <- fait(regle(R0, "REMUNERATION", HAUSSE = 10))
cp <- compare_annees(plate, s, budget)
l <- function(p) cp[cp$POSTE == p, ]
ok("le résultat est la somme des postes",
   proche(l("RESULTAT")$BUDGET, sum(cp$SENS[1:8] * cp$BUDGET[1:8])))
ok("une charge qui monte pèse sur le résultat",
   proche(l("REMUNERATION")$EFFET, -24000, 51) && l("REMUNERATION")$ECART > 0)
eq <- ca_equilibre(cp)
ok("au CA d'équilibre, le résultat est nul",
   proche(eq * (1 - 96000 / 480000) - (480000 - 96000 - l("RESULTAT")$BUDGET), 0))

#### L'export, relu par l'import ####

compta <- tibble(ANNEE = 2026, MOIS = 1, COMPTE = c("700200", "700300", "700400"),
                 VALEUR = c(100, 400, 500))
ok("les ventes se partagent selon les comptes",
   proche(parts_tva(compta, 2026), c(0.1, 0.4, 0.5)))
ok("par moitié quand la compta ne les distingue pas",
   proche(parts_tva(compta[1, ], 2026), c(0, 0.5, 0.5)) &&
     proche(parts_tva(NULL, 2026), c(0, 0.5, 0.5)))

s <- budget_suivant(saison, reglages_defaut(), clients = 2)
f <- tempfile(fileext = ".csv")
ecrit_export_budget(export_budget_suivant(s, parts_tva(compta, 2026)), f)
# Ce que rend readxl : cases vides à NA, dates d'en-tête en numéro de série.
lu <- read.csv(f, sep = ";", check.names = FALSE, na.strings = "",
               fileEncoding = "UTF-8", colClasses = "character")
names(lu)[3:14] <- as.numeric(as.Date(names(lu)[3:14]) - as.Date("1899-12-30"))
names(lu)[c(1, 15)] <- c("...1", "...15")
relu <- lit_budget(lu)
ok("lit_budget() relit chaque poste au même montant",
   { j <- inner_join(relu, s, by = c("PERIODE", "POSTE"))
     nrow(j) == 96 && proche(j$BUDGET.x, j$BUDGET.y) })
ok("et le résultat du classeur est celui du budget", all(controle_budget(relu)$OK))
obj <- transmute_objectifs(lu)
ok("transmute_objectifs() relit le CA, mois par mois",
   nrow(obj) == 12 && identical(obj$DATE_DEBUT, sort(unique(s$PERIODE))) &&
     proche(obj$CA_HTVA, mois(s, "CA")))
ok("les trois taux de TVA font le CA",
   proche(obj$CA_HTVA_NOURRITURE_6 + obj$CA_HTVA_NOURRITURE_12 +
            obj$CA_HTVA_BOISSON_21, obj$CA_HTVA))
ok("son nom est de ceux que l'import cherche",
   length(onglets_objectifs(nom_onglet_objectifs(2027))) == 1)

#### Les rendus ####
ok("le tableau a une ligne par poste et deux soldes",
   str_count(as.character(table_budget_suivant(s)), "<tr") == 11)
ok("le graphe se construit",
   inherits(plotly_build(graph_budget_suivant(plate, s)), "plotly"))
