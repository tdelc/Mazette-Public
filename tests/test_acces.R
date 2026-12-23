# La connexion : un identifiant (le profil) et un mot de passe, et ce que le
# couple ouvre.
suppressMessages({library(dplyr); library(tibble)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
source("R/acces.R", encoding = "UTF-8", local = TRUE)

jour <- as.Date("2026-12-23")
db <- tribble(
  ~PASS,      ~NOM,     ~ROLE,        ~ONGLETS_LISTE, ~ACTIF, ~DATE_FIN,
  "Patron1",  "Thomas", "Admin ",     NA,             TRUE,   "2027-12-31",
  "bar1",     "Boris",  "service",    NA,             TRUE,   "2027-12-31",
  "bar2",     "Alice",  "service",    "compta",       TRUE,   "2027-12-31",
  "commun",   "Sam",    "support",    NA,             TRUE,   "2027-12-31",
  "commun",   "Tom",    "transfo",    NA,             TRUE,   "2027-12-31",
  "faute1",   "Lou",    "servcie",    NA,             TRUE,   "2027-12-31",
  "vide1",    "Max",    NA,           NA,             TRUE,   "2027-12-31",
  "coupe1",   "Eva",    "service",    NA,             FALSE,  "2027-12-31",
  "vieux1",   "Léo",    "service",    NA,             TRUE,   "2026-12-22"
) %>% mutate(DATE_DEBUT = as.Date("2026-01-01"), DATE_FIN = as.Date(DATE_FIN))
entre <- function(id, mdp) verifie_acces(db, id, mdp, jour)

#### Qui entre ####

a <- entre("admin", "Patron1")
ok("admin ouvre tous les onglets", identical(a$ONGLETS, ONGLETS$CLE))
ok("un « Admin » mal écrit dans le classeur est rendu « admin »",
   identical(a$ROLE, "admin") && a$NOM == "Thomas")
ok("l'identifiant ignore la casse et les espaces",
   identical(entre("  ADMIN ", " Patron1 "), a))
ok("le mot de passe distingue deux personnes d'un même profil",
   entre("service", "bar1")$NOM == "Boris" &&
     entre("service", "bar2")$NOM == "Alice")
ok("un même mot de passe suit l'identifiant tapé",
   entre("support", "commun")$NOM == "Sam" &&
     entre("transfo", "commun")$NOM == "Tom")
ok("la colonne onglets s'ajoute toujours au profil",
   "tab_compta" %in% entre("service", "bar2")$ONGLETS &&
     !"tab_compta" %in% entre("service", "bar1")$ONGLETS)
ok("un rôle vide ou inconnu entre comme invite, sur l'onglet de départ",
   identical(entre("invite", "faute1")$ONGLETS, ONGLET_DEPART) &&
     identical(entre("invite", "vide1")$ONGLETS, ONGLET_DEPART))

#### Qui n'entre pas ####

ok("le mot de passe d'un autre profil est refusé",
   is.null(entre("admin", "bar1")) && is.null(entre("service", "Patron1")))
ok("le mot de passe reste sensible à la casse", is.null(entre("admin", "patron1")))
ok("un identifiant inconnu est refusé", is.null(entre("servcie", "faute1")))
ok("un champ vide ou absent est refusé",
   is.null(entre("", "Patron1")) && is.null(entre("admin", "")) &&
     is.null(entre(NULL, "Patron1")) && is.null(entre("admin", NULL)) &&
     is.null(entre(NA, "Patron1")))
ok("un accès coupé ou expiré est refusé",
   is.null(entre("service", "coupe1")) && is.null(entre("service", "vieux1")))

#### Un cache d'avant les profils ####

ancien <- normalise_password(db[c("PASS", "DATE_DEBUT", "DATE_FIN")])
ok("sans colonne role, tout mot de passe est admin",
   identical(verifie_acces(ancien, "admin", "bar1", jour)$ONGLETS, ONGLETS$CLE))
