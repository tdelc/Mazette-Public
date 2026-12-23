# L'onglet « Contrôles » : le journal de l'import, les erreurs des écrans, et
# les contrôles rejoués sur les tables chargées.
#
# Le risque propre à ce volet est de se taire : un contrôle qui plante, une
# table absente ou un message perdu y ressemblent à « tout va bien ».
suppressMessages({library(dplyr); library(tibble); library(tidyr)
                  library(lubridate); library(stringr); library(scales)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")

COUL_VERT<-"#5B7B5A"; COUL_AMBRE<-"#d98236"; COUL_ROUGE<-"#c0392b"
COUL_NEUTRE<-"#8d7b68"; COUL_BRUN<-"#732c02"
vecteur_mois_court <- c("janv.","févr.","mars","avr.","mai","juin",
                        "juil.","août","sept.","oct.","nov.","déc.")
vecteur_jours <- c("lundi","mardi","mercredi","jeudi","vendredi","samedi","dimanche")
`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in list.files("R", "\\.R$", full.names = TRUE))
  suppressMessages(source(f, encoding = "UTF-8", local = TRUE))
muet <- function(x) suppressWarnings(suppressMessages(x))

#### Le journal ####

j <- nouveau_journal()
n <- 3
v <- muet(journalise({
  cli::cli_h3("Table DB_X")
  cli::cli_alert_success("bon")
  cli::cli_alert_warning("{n} ligne{?s} perdue{?s}")
  cli::cli_alert_danger("grave")
  message("un message simple")
  x <- as.numeric("abc")
  try(stop("rattrapée"), silent = TRUE)
  "valeur"
}, j))
l <- j$lignes
ok("journalise() rend la valeur du code", identical(v, "valeur"))
ok("les niveaux de cli sont reconnus",
   identical(l$NIVEAU, c("ok", "attention", "alerte", "info", "attention")))
ok("le texte est mis en forme, sans sa puce", l$MESSAGE[2] == "3 lignes perdues")
ok("le titre donne l'étape", all(l$ETAPE == "Table DB_X"))
ok("un warning de R est noté", grepl("^\\[R\\]", l$MESSAGE[5]))
e <- try(muet(journalise(stop("boum"), j)), silent = TRUE)
ok("une erreur est notée, et remonte quand même",
   inherits(e, "try-error") && grepl("boum", tail(j$lignes$MESSAGE, 1)))
note_journal(j, "alerte", "deux fois"); note_journal(j, "alerte", "deux fois")
ok("un message répété est compté, pas recopié",
   sum(j$lignes$MESSAGE == "deux fois") == 1 && tail(j$lignes$NB, 1) == 2)
# La fin de la trace est publiée quand l'import échoue : les calendriers iCal
# ont une adresse secrète.
m <- message_public(simpleError(
  "échec de https://cal.example/prive-123/basic.ics et 1AbCdEfGhIjKlMnOpQrStUvWxYz012345"))
ok("ni adresse ni identifiant dans la trace publique",
   !grepl("example|1AbC", m) && grepl("échec", m))

#### Les erreurs des écrans ####

# Par le gestionnaire de Shiny lui-même, qui appelle l'option shiny.error :
# testServer() ne passe pas par lui. Il est interne : si Shiny le change, c'est
# ici que ça se verra.
if (requireNamespace("shiny", quietly = TRUE)) {
  je <- nouveau_journal()
  formals(note_erreur_shiny)$journal <- je
  avant <- options(shiny.error = note_erreur_shiny)
  calcule <- getFromNamespace("shinyCallingHandlers", "shiny")
  `output$casse` <- function() stop("colonne absente")
  try(calcule(`output$casse`()), silent = TRUE)
  try(calcule(shiny::req(FALSE)), silent = TRUE)
  options(avant)
  ok("l'erreur d'un écran est notée, avec sa sortie",
     any(grepl("colonne absente", je$lignes$MESSAGE) &
           je$lignes$ETAPE == "output$casse"))
  ok("un req() silencieux ne l'est pas", nrow(je$lignes) == 1)
}

#### La taille des tables ####

AUJ <- as.Date("2026-12-16")   # un mercredi
env <- new.env()
jours <- seq(as.Date("2026-01-01"), AUJ - 1, by = 1)
env$DB_JOURS <- tibble(DATE = jours, CA_TVAC = ifelse(jour_ferme(jours), 0, 1210),
                       CA_HTVA = ifelse(jour_ferme(jours), 0, 1000))
t1 <- as.POSIXct("2026-12-14 06:00", tz = "UTC"); t2 <- t1 + 86400
h1 <- taille_tables(env, c("DB_JOURS", "ABSENTE"), t1, AUJ)
ok("une table absente n'a pas de ligne", identical(h1$TABLE, "DB_JOURS"))
ok("la dernière date passée est lue", h1$DERNIERE == AUJ - 1)
h2 <- h1 %>% mutate(IMPORT = t2, LIGNES = 100L)
h <- historique_imports(h1, h2)
ok("le dernier import se compare au précédent",
   { k <- compare_imports(h); k$LIGNES == 100 && k$AVANT == length(jours) })
ok("un premier import n'a rien à quoi se comparer",
   is.na(compare_imports(h1)$AVANT))
# Une simple statistique ne doit jamais faire échouer l'import.
env$TEXTE <- tibble(DATE = c("pas une date", "x"))
ok("une table aux dates illisibles est comptée, sans date",
   { k <- taille_tables(env, "TEXTE", t1, AUJ); k$LIGNES == 2 && is.na(k$DERNIERE) })
ok("l'historique est borné",
   length(unique(historique_imports(h1, h2, garde = 1)$IMPORT)) == 1)
f <- tempfile(fileext = ".RData"); DB_JOURS <- env$DB_JOURS; save(DB_JOURS, file = f)
ok("un cache d'avant l'historique sert de premier point",
   { p <- historique_precedent(tables = "DB_JOURS",
       chercher = function(...) list(date = AUJ - 1), telecharger = function(...) f)
     nrow(p) == 1 && p$LIGNES == length(jours) })
ok("un Drive injoignable n'arrête rien",
   is.null(muet(historique_precedent(chercher = function(...) stop("réseau")))))

#### Les contrôles ####

ctx <- function(...) contexte_controles(env, date_donnees = AUJ - 1,
                                        appli = nouveau_journal(),
                                        aujourd_hui = AUJ, ...)
etat <- function(d, nom) d$STATUT[d$CONTROLE == nom]

ok("des ventes saines ne disent rien", all(controles_ventes(ctx())$STATUT == "ok"))
sain <- env$DB_JOURS
env$DB_JOURS <- bind_rows(sain, sain[nrow(sain), ])
ok("un jour en double est une alerte",
   etat(controles_ventes(ctx()), "Jours en double") == "alerte")
env$DB_JOURS <- sain %>% filter(DATE != as.Date("2026-12-11"))
trou <- controles_ventes(ctx()) %>% filter(CONTROLE == "Jours d'ouverture sans CA")
ok("un jour d'ouverture manquant se voit, et lui seul",
   trou$STATUT == "attention" && grepl(": 11/12/2026$", trou$DETAIL))
env$DB_JOURS <- sain
env$DB_TICKET <- tibble(DATE = sain$DATE[sain$CA_TVAC > 0], PRIX_TOTAL = 1200)
ok("des tickets sous le CA du jour sont normaux",
   etat(controles_ventes(ctx()), "Tickets supérieurs au CA du jour") == "ok")
env$DB_TICKET$PRIX_TOTAL[nrow(env$DB_TICKET)] <- 5000
ok("au-dessus, non",
   etat(controles_ventes(ctx()), "Tickets supérieurs au CA du jour") == "attention")

env$HISTORIQUE_IMPORTS <- h
t <- controles_tables(ctx())
ok("une table d'historique qui rétrécit est une alerte",
   etat(t, "DB_JOURS a rétréci") == "alerte")
ok("une table obligatoire absente aussi", etat(t, "DB_COMPTA") == "alerte")

ok("une source à jour passe",
   etat(controles_sources(ctx()), "CA par jour (DB JOURS)") == "ok")
vieux <- ctx(); vieux$aujourd_hui <- AUJ + 20
ok("une source muette alerte",
   etat(controles_sources(vieux), "CA par jour (DB JOURS)") == "alerte")

env$DB_PASSWORD <- tibble(DATE_DEBUT = AUJ - 10, DATE_FIN = AUJ + c(5, 300),
                          PASS = c("SECRET-A", "SECRET-B"), NOM = c("Ana", "Bo"),
                          ROLE = c("admin", "inconnu"), ONGLETS_LISTE = NA_character_,
                          ACTIF = TRUE)
a <- controles_acces(ctx())
ok("un profil inconnu et une fin proche se voient",
   etat(a, "Profils connus") == "attention" &&
     etat(a, "Expirations à 30 jours") == "attention")

# Un contrôle qui plante doit se voir, sinon il ressemble à un succès.
casse <- function(ctx) stop("colonne <b>X</b> absente")
tous <- tous_controles(ctx(), c("Ventes" = "controles_ventes", "Neuf" = "casse"))
ok("une famille qui échoue devient une alerte, en tête",
   tous$STATUT[1] == "alerte" && tous$DOMAINE[1] == "Neuf" &&
     "Ventes" %in% tous$DOMAINE)
ok("le texte des erreurs est échappé",
   grepl("&lt;b&gt;", table_controles(tous)$Détail[1], fixed = TRUE))

complet <- tous_controles(ctx())
ok("aucune famille ne plante sur un cache presque vide",
   !any(complet$CONTROLE == "Contrôle impossible"))
ok("aucun mot de passe ne sort", !any(grepl("SECRET", unlist(complet))))
ok("les statuts sont tous connus", all(complet$STATUT %in% RANG_STATUT))

#### Les écritures écartées ####

ec <- tibble(RAISON = c("date illisible", "sans compte"), NATURE = c(NA, "titre"), A_MONTANT = c(TRUE, FALSE),
             DATE_RECUE = c("??", "2026-09-05"), PIECE = c("F/2", "F/1"),
             COMPTE = c("600100 Achats", NA), PARTENAIRE = NA_character_,
             TEXTE = c("malt", "<b>Titre</b>"), DEBIT = c(300, 0), CREDIT = 0)
ok("le résumé donne ce qui manque aux totaux",
   grepl("dont 1 avec un montant", resume_ecartees(ec)) &&
     grepl("sans effet", resume_ecartees(ec[2, ])) &&
     grepl("prochain import", resume_ecartees(NULL)))
ok("le filtre ne garde que les montants, et le texte est échappé",
   nrow(table_ecartees(ec, TRUE)) == 1 &&
     grepl("&lt;b&gt;", table_ecartees(ec)$Libellé[2], fixed = TRUE))

#### L'accès ####

ligne <- function(role, liste = NA) tibble(ROLE = role, ONGLETS_LISTE = liste)
ok("admin ouvre les contrôles", "tab_controles" %in% droits_ligne(ligne("admin")))
ok("aucun autre profil",
   !any(vapply(setdiff(names(PROFILS), "admin"), function(r)
     "tab_controles" %in% droits_ligne(ligne(r)), TRUE)))
ok("même avec « * » dans la colonne onglets",
   !"tab_controles" %in% droits_ligne(ligne("support", "*")) &&
     !"tab_controles" %in% droits_ligne(ligne("support", "controles")))

#### Le suivi GitHub ####

run <- list(status = "completed", conclusion = "failure", event = "workflow_dispatch",
            run_started_at = "2026-12-16T05:00:00Z", updated_at = "2026-12-16T05:06:00Z",
            html_url = "https://github.com/a/b/actions/runs/1")
conf <- list(token = "x", depot = "a/b", ref = "main")
r <- executions_import(conf, appel = function(...)
  list(code = 200L, contenu = list(workflow_runs = list(run))))
ok("un import raté se voit, à l'heure de Bruxelles",
   r$ok && grepl("alerte", r$table$État) && r$table$Début == "16/12/2026 06:00" &&
     r$table$Durée == "6 min")
ok("GitHub muet ne casse rien",
   !executions_import(conf, appel = function(...) stop("réseau"))$ok &&
     !executions_import(NULL)$ok)
