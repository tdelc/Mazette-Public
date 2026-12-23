# Garder la trace de ce que R dit en travaillant : les messages de l'import,
# ceux du démarrage, et les erreurs des écrans. Sans cela, tout part dans les
# journaux du serveur, que personne ne lit. L'onglet « Contrôles » les affiche
# (cf. R/controles.R).
#
#   journalise()          exécute un code et note ce qu'il annonce
#   note_erreur_shiny()   note une erreur d'écran (option shiny.error)
#   historique_imports()  la taille des tables, import après import

#### Un journal ####

# Au-delà, les lignes les plus anciennes s'en vont.
JOURNAL_MAX <- 1000

journal_vide <- function() {
  tibble::tibble(QUAND = as.POSIXct(character(), tz = "UTC"),
                 NIVEAU = character(), ETAPE = character(),
                 MESSAGE = character(), NB = integer())
}

#' Un journal est un environnement : on y écrit depuis un gestionnaire de
#' conditions, sans rien rendre.
nouveau_journal <- function() {
  j <- new.env(parent = emptyenv())
  j$lignes <- journal_vide()
  j$etape  <- ""
  j
}

# Le journal du processus : démarrage et erreurs des écrans, toutes sessions
# confondues. Il repart de zéro quand l'application redémarre.
JOURNAL_APPLI <- nouveau_journal()

# Le texte d'une condition : sans couleurs, sans la puce de cli, sur une ligne.
texte_journal <- function(x) {
  x <- cli::ansi_strip(paste(x, collapse = " "))
  x <- trimws(gsub("[[:space:]]+", " ", x))
  sub("^(\u2714|\u2716|\u2139|!|\u2500\u2500) ", "", x)
}

#' Le message d'une erreur, sans adresse ni identifiant de fichier : la fin de
#' la trace est publiée quand l'import échoue (cf. import_quotidien.R).
message_public <- function(e) {
  x <- gsub("(https?|webcal)://[^[:space:]'\"]+", "<lien>", conditionMessage(e))
  gsub("[A-Za-z0-9_-]{25,}", "<identifiant>", x)
}

#' Ajoute une ligne. La même, déjà notée, est seulement recomptée : une erreur
#' d'écran revient à chaque recalcul.
note_journal <- function(journal, niveau, message, etape = journal$etape) {
  message <- texte_journal(message)
  if (!nzchar(message)) return(invisible(FALSE))
  d <- journal$lignes
  deja <- which(d$NIVEAU == niveau & d$ETAPE == etape & d$MESSAGE == message)
  if (length(deja)) {
    journal$lignes$NB[deja[1]]    <- d$NB[deja[1]] + 1L
    journal$lignes$QUAND[deja[1]] <- Sys.time()
  } else {
    journal$lignes <- utils::tail(dplyr::bind_rows(d, tibble::tibble(
      QUAND = Sys.time(), NIVEAU = niveau, ETAPE = etape,
      MESSAGE = message, NB = 1L)), JOURNAL_MAX)
  }
  invisible(TRUE)
}

# Ce que vaut chaque message de cli. Un titre donne l'étape des suivants.
NIVEAUX_CLI <- c(alert_success = "ok", alert_info = "info",
                 alert_warning = "attention", alert_danger = "alerte")
TITRES_CLI  <- c("h1", "h2", "h3")

#' Exécute `code` et note tout ce qu'il annonce : messages de cli, message(),
#' warning() de R, et l'erreur qui l'arrête. Rien n'est étouffé : la trace
#' habituelle s'affiche comme avant.
#'
#' Une erreur rattrapée par un try() du code n'arrive pas jusqu'ici : c'est au
#' code de dire ce qu'il a rattrapé.
journalise <- function(code, journal) {
  # cli annonce d'abord le type du message, puis son texte mis en forme.
  type <- ""
  withCallingHandlers(
    code,
    cli_message = function(c)
      type <<- if (is.null(c$type)) "" else as.character(c$type),
    message = function(m) {
      texte <- texte_journal(conditionMessage(m))
      if (!nzchar(texte)) return()
      if (!inherits(m, "cliMessage")) {
        note_journal(journal, "info", texte)
      } else if (type %in% TITRES_CLI) {
        journal$etape <- trimws(gsub("\u2500", "", texte))
      } else {
        niveau <- if (type %in% names(NIVEAUX_CLI)) NIVEAUX_CLI[[type]] else "info"
        note_journal(journal, niveau, texte)
      }
    },
    warning = function(w) note_journal(
      journal, "attention", paste0("[R] ", texte_appel(w), conditionMessage(w))),
    error = function(e) note_journal(
      journal, "alerte", paste0("[R] ", texte_appel(e), conditionMessage(e))))
}

# La fonction d'où vient la condition, en une ligne courte.
texte_appel <- function(cond) {
  appel <- conditionCall(cond)
  if (is.null(appel)) return("")
  nom <- tryCatch(deparse(appel[[1]], nlines = 1)[1], error = function(e) "")
  if (nzchar(nom) && nchar(nom) <= 60) paste0(nom, "() : ") else ""
}

#### Les erreurs des écrans ####

#' À poser dans `options(shiny.error = )`. Shiny l'appelle sans argument, au
#' moment de l'erreur : celle-ci se lit dans l'appelant, et la sortie fautive
#' (« output$… ») dans la pile. Ne lève jamais.
note_erreur_shiny <- function(journal = JOURNAL_APPLI) {
  appelant <- parent.frame()
  tryCatch({
    e <- get0("e", envir = appelant, inherits = FALSE)
    msg <- if (inherits(e, "condition"))
      paste0("[R] ", texte_appel(e), conditionMessage(e))
      else "erreur sans message"
    note_journal(journal, "alerte", msg, etape = sortie_fautive(sys.calls()))
  }, error = function(e) NULL)
  invisible(NULL)
}

# La sortie en cours de calcul, d'après la pile d'appels ; la plus profonde.
sortie_fautive <- function(pile) {
  noms <- vapply(pile, function(a) {
    f <- a[[1]]
    if (is.name(f)) as.character(f)
    else if (is.call(f)) deparse(f, nlines = 1)[1] else ""
  }, "")
  noms <- gsub("`", "", noms)
  vus <- grep("^(output\\$|observe)", noms, value = TRUE)
  if (length(vus)) utils::tail(vus, 1) else "hors écran"
}

#### La taille des tables, import après import ####

# Combien d'imports on garde.
IMPORTS_GARDES <- 60

#' Une ligne par table : son nombre de lignes et sa dernière date passée.
taille_tables <- function(envir, tables, quand = Sys.time(),
                          aujourd_hui = today()) {
  bind_rows(lapply(tables, function(t) {
    x <- get0(t, envir = envir, inherits = FALSE)
    if (!is.data.frame(x)) return(NULL)
    tibble(IMPORT = quand, TABLE = t, LIGNES = nrow(x),
           # Une date illisible ne doit pas faire échouer l'import.
           DERNIERE = tryCatch(derniere_date(x, aujourd_hui),
                               error = function(e) as.Date(NA)))
  }))
}

# La dernière date passée d'une table, ou le dernier mois d'une table
# mensuelle ; NA si elle n'est pas datée.
derniere_date <- function(x, aujourd_hui = today()) {
  d <- if ("DATE" %in% names(x)) as.Date(x$DATE)
       else if ("HEURE_DEB" %in% names(x)) as.Date(x$HEURE_DEB)
       else if (all(c("ANNEE", "MOIS") %in% names(x)))
         as.Date(sprintf("%04d-%02d-01", as.integer(x$ANNEE), as.integer(x$MOIS)))
       else as.Date(NA)
  d <- d[!is.na(d) & d <= aujourd_hui]
  if (length(d)) max(d) else as.Date(NA)
}

#' L'historique, augmenté de l'import qui vient de finir.
historique_imports <- function(avant, maintenant, garde = IMPORTS_GARDES) {
  d <- bind_rows(avant, maintenant)
  d[d$IMPORT %in% utils::tail(sort(unique(d$IMPORT)), garde), , drop = FALSE]
}

#' L'historique porté par le dernier cache de Drive : la machine qui importe
#' est neuve chaque matin. Un cache d'avant cet historique compte pour un
#' import, daté de son dernier jour. NULL si rien n'est lisible.
historique_precedent <- function(prefix = PREFIXE_RDS, tables = TABLES_DASHBOARD,
                                 chercher = dernier_rds_drive,
                                 telecharger = telecharge_rds) {
  tryCatch({
    d <- chercher(prefix)
    if (is.null(d)) return(NULL)
    dossier <- tempfile("cache_"); dir.create(dossier)
    on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
    e <- new.env()
    load(telecharger(d, dossier), envir = e)
    if (is.data.frame(e$HISTORIQUE_IMPORTS)) return(e$HISTORIQUE_IMPORTS)
    taille_tables(e, tables, quand = as.POSIXct(d$date))
  }, error = function(e) {
    cli::cli_alert_warning(
      "Import précédent illisible, pas de comparaison : {message_public(e)}")
    NULL
  })
}
