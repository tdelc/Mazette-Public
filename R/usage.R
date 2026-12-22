# Le journal d'usage : qui ouvre quoi dans le dashboard, une ligne par geste,
# dans l'onglet USAGE d'un Google Sheet (PATH_USAGE).
#
#   www/usage.js   voit les gestes dans le navigateur (onglets, filtres,
#                  boutons, sections dépliées) et les annonce à Shiny
#   ici            les met en attente en mémoire, puis les envoie par paquets
#
# Un envoi à Google prend une à plusieurs secondes, et R ne fait qu'une chose
# à la fois : écrit depuis le dashboard, il figerait l'écran de tout le monde.
# Il part donc d'un AUTRE processus R (callr), et le dashboard n'attend jamais.
#
# Le journal tolère les pertes : un redémarrage emporte les lignes en attente.
# Sans PATH_USAGE, rien n'est ni observé ni écrit.

SHEET_USAGE <- "USAGE"

COLONNES_USAGE <- c("JOUR", "HEURE", "QUI", "ROLE", "SESSION",
                    "ACTION", "ONGLET", "SOUS_ONGLET", "CIBLE")

USAGE_DELAI   <- 300    # secondes entre deux envois
USAGE_PATIENCE <- 120   # au-delà, un envoi est tenu pour bloqué
USAGE_MAX     <- 5000   # lignes gardées en mémoire si Google ne répond plus

chemin_usage <- function() trimws(Sys.getenv("PATH_USAGE"))

usage_actif <- function()
  nzchar(chemin_usage()) && requireNamespace("callr", quietly = TRUE)

#### Une ligne du journal ####

# Un texte venu du navigateur : une seule ligne, courte, jamais NA.
texte_usage <- function(x, max = 80) {
  if (is.null(x) || length(x) != 1 || is.na(x)) return("")
  substr(trimws(gsub("[[:space:]]+", " ", as.character(x))), 1, max)
}

#' La ligne d'un geste. `geste` est la liste envoyée par usage.js. La date est
#' une vraie date, pour les tableaux croisés ; tout est à l'heure de Bruxelles.
ligne_usage <- function(qui, role, session, geste, quand = Sys.time()) {
  tibble::tibble(
    JOUR        = as.Date(format(quand, "%Y-%m-%d", tz = "Europe/Brussels")),
    HEURE       = format(quand, "%H:%M:%S", tz = "Europe/Brussels"),
    QUI         = texte_usage(qui),
    ROLE        = texte_usage(role),
    SESSION     = texte_usage(session),
    ACTION      = texte_usage(geste$action),
    ONGLET      = texte_usage(geste$onglet),
    SOUS_ONGLET = texte_usage(geste$sous_onglet),
    CIBLE       = texte_usage(geste$cible))
}

#' Le même geste répété dans la foulée (un curseur qu'on fait glisser) ne
#' compte qu'une fois.
geste_repete <- function(geste, precedent, ecart_s, fenetre_s = 10) {
  champs <- c("action", "onglet", "sous_onglet", "cible")
  !is.null(precedent) && ecart_s < fenetre_s &&
    identical(lapply(geste[champs], texte_usage),
              lapply(precedent[champs], texte_usage))
}

#### La file d'attente, commune à toutes les sessions du processus ####

nouvelle_file_usage <- function() {
  file <- new.env(parent = emptyenv())
  file$attente  <- NULL    # les lignes à envoyer
  file$envoi    <- NULL    # le processus en cours, s'il y en a un
  file$parti    <- NULL    # les lignes qu'il porte
  file$depuis   <- NULL    # l'heure de son départ
  file$echecs   <- 0L      # échecs de suite
  file$programme <- FALSE  # un envoi est-il déjà prévu ?
  file
}

FILE_USAGE <- nouvelle_file_usage()

ajoute_usage <- function(ligne, file = FILE_USAGE,
                         programmer = programme_usage) {
  file$attente <- utils::tail(dplyr::bind_rows(file$attente, ligne), USAGE_MAX)
  programmer(file)
  invisible(TRUE)
}

# Un seul envoi prévu à la fois. Après un échec, on espace les essais, jusqu'à
# une heure.
programme_usage <- function(file = FILE_USAGE) {
  if (file$programme) return(invisible(FALSE))
  file$programme <- TRUE
  later::later(function() {
    file$programme <- FALSE
    envoie_usage(file)
  }, delay = USAGE_DELAI * min(2^file$echecs, 12))
  invisible(TRUE)
}

#' Relève l'envoi précédent, puis fait partir ce qui attend. Rend la main tout
#' de suite. `lancer` et `programmer` sont remplaçables pour les tests.
envoie_usage <- function(file = FILE_USAGE, lancer = lance_ecriture_usage,
                         programmer = programme_usage) {
  if (!is.null(file$envoi)) {
    bloque <- difftime(Sys.time(), file$depuis, units = "secs") > USAGE_PATIENCE
    if (file$envoi$is_alive() && !bloque) {
      programmer(file)
      return(invisible(FALSE))
    }
    releve_envoi_usage(file)
    # L'échec qu'on vient de lire attend le prochain passage, plus lointain.
    if (file$echecs > 0) {
      programmer(file)
      return(invisible(FALSE))
    }
  }
  if (is.null(file$attente)) return(invisible(FALSE))

  file$parti   <- file$attente
  file$attente <- NULL
  file$depuis  <- Sys.time()
  file$envoi   <- tryCatch(lancer(file$parti), error = function(e) e)
  if (inherits(file$envoi, "error")) remet_en_attente(file, file$envoi)
  # Un passage de plus, pour relever le résultat.
  programmer(file)
  invisible(TRUE)
}

# Le résultat d'un envoi terminé, ou bloqué : dans ce cas on l'arrête.
releve_envoi_usage <- function(file) {
  if (file$envoi$is_alive()) file$envoi$kill()
  res <- tryCatch(file$envoi$get_result(), error = function(e) e)
  if (inherits(res, "error")) return(remet_en_attente(file, res))
  file$envoi  <- NULL
  file$parti  <- NULL
  file$echecs <- 0L
  invisible(TRUE)
}

remet_en_attente <- function(file, erreur) {
  cause <- if (is.null(erreur$parent)) erreur else erreur$parent
  cli::cli_alert_warning("Journal d'usage non envoyé : {conditionMessage(cause)}")
  file$attente <- utils::tail(dplyr::bind_rows(file$parti, file$attente),
                              USAGE_MAX)
  file$envoi  <- NULL
  file$parti  <- NULL
  file$echecs <- file$echecs + 1L
  invisible(FALSE)
}

#### L'écriture, dans l'autre processus ####

# `cleanup = FALSE` : le dernier paquet finit de partir même si le dashboard
# s'éteint juste après.
lance_ecriture_usage <- function(lignes, ss = chemin_usage()) {
  callr::r_bg(
    function(lignes, ss) {
      # auth_drive(), puis auth_sheets(), puis ecrit_usage().
      for (f in c("connect.R", "validation.R", "usage.R"))
        source(file.path("R", f), encoding = "UTF-8", local = globalenv())
      get("ecrit_usage", envir = globalenv())(lignes, ss)
    },
    args = list(lignes = lignes, ss = ss),
    stdout = NULL, stderr = NULL, cleanup = FALSE)
}

# Les accès au classeur, remplaçables pour les tests.
io_usage <- function() list(
  onglets = function(ss) googlesheets4::sheet_names(ss),
  creer   = function(ss, df)
    googlesheets4::write_sheet(df, ss = ss, sheet = SHEET_USAGE),
  ajouter = function(ss, df)
    googlesheets4::sheet_append(ss, df, sheet = SHEET_USAGE))

#' Ajoute les lignes au classeur ; le premier envoi crée l'onglet et son
#' en-tête. Lève si l'écriture échoue.
ecrit_usage <- function(lignes, ss, io = io_usage(), auth = auth_sheets) {
  auth()
  ss <- googlesheets4::as_sheets_id(ss)
  lignes <- lignes[COLONNES_USAGE]
  if (SHEET_USAGE %in% io$onglets(ss)) io$ajouter(ss, lignes)
  else io$creer(ss, lignes)
  invisible(nrow(lignes))
}

#### Le branchement ####

#' Le script du navigateur ; rien si le journal est éteint.
script_usage <- function(src) {
  if (usage_actif()) tags$script(src = src, defer = NA)
}

#' Suit une session à partir de sa connexion : à appeler une fois, avec ce que
#' rend verifie_acces().
suit_usage <- function(input, session, acces, file = FILE_USAGE,
                       programmer = programme_usage, envoyer = envoie_usage) {
  # Un double clic sur « Entrer » ne doit pas compter tout en double.
  if (!usage_actif() || isTRUE(session$userData$usage_suivi))
    return(invisible(FALSE))
  session$userData$usage_suivi <- TRUE

  id <- substr(session$token, 1, 8)
  note <- function(geste)
    ajoute_usage(ligne_usage(acces$NOM, acces$ROLE, id, geste), file, programmer)

  depart <- ONGLETS$TITRE[ONGLETS$CLE == ONGLET_DEPART]
  note(list(action = "connexion", onglet = depart))

  precedent <- NULL
  vu <- Sys.time()
  observeEvent(input$usage, {
    geste  <- input$usage
    req(is.list(geste))
    repete <- geste_repete(geste, precedent,
                           as.numeric(difftime(Sys.time(), vu, units = "secs")))
    precedent <<- geste
    vu <<- Sys.time()
    if (!repete) note(geste)
  })

  # La fermeture de l'écran : c'est aussi le bon moment pour envoyer, personne
  # n'attend plus rien de cette session.
  session$onSessionEnded(function() {
    note(list(action = "fin"))
    envoyer(file)
  })
  invisible(TRUE)
}
