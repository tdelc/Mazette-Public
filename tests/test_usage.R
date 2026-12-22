# Le journal d'usage : ce qu'il note, et surtout ce qu'il ne doit pas faire.
#
# Il ne doit ni figer le dashboard pendant un envoi, ni perdre un paquet parce
# que Google a hoqueté, ni grossir sans fin si Google ne revient pas.
suppressMessages({library(dplyr); library(tibble)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
source("R/usage.R", encoding = "UTF-8", local = TRUE)

#### Une ligne ####

geste <- list(action = "filtre", onglet = "Boissons", sous_onglet = "Brassins",
              cible = "Période")
minuit <- as.POSIXct("2026-12-22 23:30:00", tz = "UTC")
l <- ligne_usage("Boris", "service", "abcd1234", geste, minuit)
ok("la ligne porte les colonnes annoncées", identical(names(l), COLONNES_USAGE))
ok("le jour est une vraie date, à l'heure de Bruxelles",
   identical(l$JOUR, as.Date("2026-12-23")) && l$HEURE == "00:30:00")
vide <- ligne_usage(NA, NULL, "x", list(action = "fin"))
ok("un champ absent est vide, jamais NA", !anyNA(vide) && vide$QUI == "")
ok("un texte du navigateur est ramené à une ligne courte",
   nchar(texte_usage(paste(rep("a\n", 500), collapse = ""))) == 80)
ok("une liste à la place d'un texte ne casse rien",
   texte_usage(list("a", "b")) == "")

ok("le même geste dans la foulée ne compte qu'une fois",
   geste_repete(geste, geste, 2))
ok("mais plus tard, il compte", !geste_repete(geste, geste, 60))
ok("un autre filtre compte tout de suite",
   !geste_repete(modifyList(geste, list(cible = "Secteur")), geste, 1))
ok("le premier geste compte", !geste_repete(geste, NULL, 0))

#### La file et les envois ####

# Un faux processus : vivant tant qu'on le dit, puis il rend ou il lève.
faux <- function(vivant = FALSE, erreur = NULL) {
  p <- new.env(); p$vivant <- vivant; p$tue <- FALSE
  p$is_alive   <- function() p$vivant
  p$kill       <- function() { p$tue <- TRUE; p$vivant <- FALSE }
  p$get_result <- function() if (p$tue) stop("tué") else
                             if (!is.null(erreur)) stop(erreur) else 1L
  p
}
rien <- function(file) NULL
calme <- function(expr) suppressMessages(expr)

f <- nouvelle_file_usage()
ajoute_usage(l, f, rien); ajoute_usage(l, f, rien)
partis <- NULL; p <- faux(vivant = TRUE)
lance <- function(lignes) { partis <<- c(partis, nrow(lignes)); p }
envoie_usage(f, lance, rien)
ok("les lignes en attente partent en un seul paquet", identical(partis, 2L))
ok("et la file est vide", is.null(f$attente))

ajoute_usage(l, f, rien)
envoie_usage(f, lance, rien)
ok("pas de second envoi tant que le premier court", length(partis) == 1)
p$vivant <- FALSE
envoie_usage(f, lance, rien)
ok("une fois le premier fini, la suite part", identical(partis, c(2L, 1L)))

f <- nouvelle_file_usage()
ajoute_usage(l, f, rien)
envoie_usage(f, function(x) faux(erreur = "Google 503"), rien)
ajoute_usage(vide, f, rien)
calme(envoie_usage(f, lance, rien))
ok("un envoi raté revient dans la file, dans l'ordre",
   identical(f$attente$QUI, c("Boris", "")) && f$echecs == 1L)
p <- faux(); envoie_usage(f, lance, rien); envoie_usage(f, lance, rien)
ok("et repart ; le compteur d'échecs retombe",
   is.null(f$attente) && f$echecs == 0L)

f <- nouvelle_file_usage()
ajoute_usage(l, f, rien)
p <- faux(vivant = TRUE); envoie_usage(f, lance, rien)
f$depuis <- Sys.time() - USAGE_PATIENCE - 1
calme(envoie_usage(f, lance, rien))
ok("un envoi bloqué est arrêté, et ses lignes gardées",
   p$tue && nrow(f$attente) == 1)

f <- nouvelle_file_usage()
ajoute_usage(l, f, rien)
calme(envoie_usage(f, function(x) stop("pas de processus"), rien))
ok("un processus qui ne démarre pas ne fait pas tomber le dashboard",
   nrow(f$attente) == 1)

f <- nouvelle_file_usage()
f$attente <- l[rep(1, USAGE_MAX), ]
ajoute_usage(vide, f, rien)
ok("la file est bornée, et garde les plus récentes",
   nrow(f$attente) == USAGE_MAX && utils::tail(f$attente$QUI, 1) == "")

#### L'écriture ####

if (requireNamespace("googlesheets4", quietly = TRUE)) {
  fait <- NULL
  io <- function(existants) list(
    onglets = function(ss) existants,
    creer   = function(ss, df) fait <<- c(fait, "creer"),
    ajouter = function(ss, df) fait <<- c(fait, "ajouter"))
  ecrit_usage(l, "id", io("Feuille 1"), auth = function() NULL)
  ecrit_usage(l, "id", io(c("Feuille 1", SHEET_USAGE)), auth = function() NULL)
  ok("le premier envoi crée l'onglet, les suivants ajoutent",
     identical(fait, c("creer", "ajouter")))
} else cat("  ok   test ignore : googlesheets4 absent\n")

#### Éteint par défaut ####

ancien <- Sys.getenv("PATH_USAGE", NA)
Sys.unsetenv("PATH_USAGE")
ok("sans PATH_USAGE, aucun script n'est servi", is.null(script_usage("usage.js")))
ok("ni aucune session suivie",
   !suit_usage(NULL, list(userData = new.env()), list(NOM = "x")))
if (!is.na(ancien)) Sys.setenv(PATH_USAGE = ancien)

#### Une vraie session Shiny ####

if (all(vapply(c("shiny", "callr", "later"), requireNamespace, logical(1),
               quietly = TRUE))) {
  suppressMessages(library(shiny))
  source("R/acces.R", encoding = "UTF-8", local = TRUE)
  Sys.setenv(PATH_USAGE = "id")
  f <- nouvelle_file_usage(); envois <- 0
  testServer(function(input, output, session) {
    acces <- list(NOM = "Boris", ROLE = "service")
    suit_usage(input, session, acces, f, rien, function(file) envois <<- envois + 1)
    # Un double clic sur « Entrer ».
    suit_usage(input, session, acces, f, rien, function(file) envois <<- envois + 1)
  }, {
    session$setInputs(usage = geste)
    session$setInputs(usage = c(geste, n = 2))    # le même, dans la foulée
    session$setInputs(usage = "n'importe quoi")
    session$setInputs(usage = modifyList(geste, list(action = "onglet")))
  })
  ok("connexion, gestes et fin sont notés, sans doublon",
     identical(f$attente$ACTION, c("connexion", "filtre", "onglet", "fin")))
  ok("la fermeture de l'écran déclenche un envoi", envois == 1)
  if (is.na(ancien)) Sys.unsetenv("PATH_USAGE") else Sys.setenv(PATH_USAGE = ancien)
} else cat("  ok   test ignore : shiny, callr ou later absent\n")
