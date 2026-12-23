# Volet « Contrôles », réservé à admin : tout ce qui peut clocher dans les
# imports et les calculs, au même endroit et sans ouvrir les journaux du
# serveur. Vocabulaire technique assumé : tables, comptes, fonctions.
#
# Un contrôle est une ligne DOMAINE, CONTROLE, STATUT, DETAIL, ORIGINE. STATUT
# vaut « alerte » (faux ou manquant), « attention » (à regarder) ou « ok ».
# ORIGINE dit où chercher dans le code.
#
# AJOUTER UN CONTRÔLE : une fonction de ctx (cf. contexte_controles()) qui rend
# des lignes ctl(), et une ligne dans FAMILLES_CONTROLES. Une famille qui
# échoue devient elle-même une alerte, sans emporter les autres.

#### Les seuils ####

# Au-delà de combien de jours une source est en retard : `ATTENTION`, puis
# `ALERTE`. La paie arrive au mois ; la brasserie ferme le lundi.
SOURCES_DATEES <- tibble::tribble(
  ~TABLE,             ~SOURCE,                         ~ATTENTION, ~ALERTE,
  "DB_JOURS",         "CA par jour (DB JOURS)",                 3,       7,
  "DB_TICKET",        "Tickets de caisse",                      3,       7,
  "DB_PRODUITS",      "Export produits Lightspeed",             3,       7,
  "DB_COUTS_TRAVAIL", "Heures pointées (Horeko)",               7,      21,
  "DB_ECRITURES",     "Écritures Odoo",                        14,      30,
  "DB_ONSS",          "Paie (ONSS), au mois",                  75,     120
)

# Les tables qui portent un historique : elles ne rétrécissent jamais
# normalement. Au-delà de 1 % de lignes en moins, c'est une alerte.
TABLES_CUMULEES <- c("DB_JOURS", "DB_KPI_SIMPLE", "DB_TICKET", "DB_PRODUITS",
                     "DB_COUTS_TRAVAIL", "DB_BRASSINS", "DB_COMPTA",
                     "DB_ECRITURES", "DB_ONSS")
PERTE_ALERTE <- 0.01

# Fenêtre des contrôles jour par jour, en jours.
FENETRE_CONTROLES <- 60
# Tickets au-dessus du CA du jour : la tolérance, en part.
TOLERANCE_TICKETS <- 0.05

#### Une ligne de contrôle ####

ctl <- function(domaine, controle, statut, detail, origine = "") {
  tibble(DOMAINE = domaine, CONTROLE = controle, STATUT = statut,
         DETAIL = detail, ORIGINE = origine)
}

controles_vides <- function() ctl(character(), character(), character(),
                                  character(), character())

# Des jours en toutes lettres, les plus récents d'abord, sans noyer la ligne.
liste_jours <- function(d, max = 6) {
  d <- sort(unique(as.Date(d)), decreasing = TRUE)
  paste0(paste(format(utils::head(d, max), "%d/%m/%Y"), collapse = ", "),
         if (length(d) > max) paste0(" et ", length(d) - max, " autre(s)"))
}

#' Ce que lisent les contrôles : les tables de l'environnement, NULL pour
#' celles qui manquent.
contexte_controles <- function(envir, date_donnees = NULL, validations = NULL,
                               appli = JOURNAL_APPLI, file_usage = FILE_USAGE,
                               aujourd_hui = today()) {
  list(t = function(nom) get0(nom, envir = envir, inherits = FALSE),
       date_donnees = date_donnees, validations = validations,
       appli = appli, file_usage = file_usage,
       aujourd_hui = as.Date(aujourd_hui))
}

#### Les familles ####

##### L'import #####

controles_import <- function(ctx) {
  f <- etat_fraicheur(ctx$date_donnees, ctx$aujourd_hui)
  res <- list(ctl(
    "Import", "Cache chargé",
    switch(f$verdict, ok = "ok", tard = "attention", "alerte"),
    paste0("dernier jour : ", date_fr(ctx$date_donnees), " (", f$libelle, ")"),
    "etat_fraicheur()"))

  j <- ctx$t("JOURNAL_IMPORT")
  if (is.null(j))
    res <- c(res, list(ctl(
      "Import", "Journal de l'import", "attention",
      "ce cache date d'avant le journal : il arrivera avec le prochain import",
      "JOURNAL_IMPORT")))
  else {
    n_alerte <- sum(j$NIVEAU == "alerte"); n_attn <- sum(j$NIVEAU == "attention")
    res <- c(res, list(ctl(
      "Import", "Journal de l'import",
      if (n_alerte) "alerte" else if (n_attn) "attention" else "ok",
      paste0(n_alerte, " alerte(s) et ", n_attn, " avertissement(s) sur ",
             nrow(j), " messages : voir l'onglet Journal d'import"),
      "JOURNAL_IMPORT")))
  }
  bind_rows(res)
}

##### Les tables #####

controles_tables <- function(ctx) {
  etat <- function(noms, si_absente) bind_rows(lapply(noms, function(nom) {
    x <- ctx$t(nom)
    if (is.null(x)) ctl("Tables", nom, si_absente, "table absente du cache",
                        "R/connect.R")
    else if (is.data.frame(x) && !nrow(x))
      ctl("Tables", nom, si_absente, "table vide", "R/connect.R")
  }))
  # Les tables CONTROLE_* et les traces ont leurs propres lignes ; un journal
  # de décisions vide est normal.
  facultatives <- setdiff(
    grep("^CONTROLE_", TABLES_OPTIONNELLES, value = TRUE, invert = TRUE),
    c("JOURNAL_IMPORT", "HISTORIQUE_IMPORTS", "DB_VALIDATION_COMPTA",
      "ECRITURES_ECARTEES"))
  res <- bind_rows(etat(TABLES_DASHBOARD, "alerte"),
                   etat(facultatives, "attention"))
  if (!nrow(res))
    res <- ctl("Tables", "Tables attendues", "ok",
               paste(length(TABLES_DASHBOARD) + length(facultatives),
                     "tables présentes et remplies"), "R/connect.R")

  h <- compare_imports(ctx$t("HISTORIQUE_IMPORTS"))
  if (is.null(h)) return(res)
  perdu <- h %>% filter(TABLE %in% TABLES_CUMULEES, !is.na(AVANT),
                        LIGNES < AVANT)
  bind_rows(res, if (!nrow(perdu))
    ctl("Tables", "Taille face à l'import précédent", "ok",
        "aucune table d'historique n'a perdu de lignes", "HISTORIQUE_IMPORTS")
  else ctl("Tables", paste(perdu$TABLE, "a rétréci"),
           ifelse((perdu$AVANT - perdu$LIGNES) / perdu$AVANT > PERTE_ALERTE,
                  "alerte", "attention"),
           paste0(nombre_fr(perdu$LIGNES), " lignes, contre ",
                  nombre_fr(perdu$AVANT), " à l'import précédent"),
           "HISTORIQUE_IMPORTS"))
}

#' Le dernier import face au précédent : TABLE, LIGNES, DERNIERE, AVANT. NULL
#' sans historique ; AVANT est NA au premier import.
compare_imports <- function(histo) {
  if (is.null(histo) || !nrow(histo)) return(NULL)
  q <- sort(unique(histo$IMPORT), decreasing = TRUE)
  avant <- histo %>% filter(IMPORT %in% q[2]) %>% select(TABLE, AVANT = LIGNES)
  histo %>% filter(IMPORT == q[1]) %>% select(-IMPORT) %>%
    left_join(avant, by = "TABLE")
}

nombre_fr <- function(x) trimws(format(x, big.mark = " ", scientific = FALSE))

##### Les sources en retard #####

controles_sources <- function(ctx) {
  res <- lapply(seq_len(nrow(SOURCES_DATEES)), function(i) {
    s <- SOURCES_DATEES[i, ]
    x <- ctx$t(s$TABLE)
    if (!is.data.frame(x) || !nrow(x)) return(NULL)   # cf. controles_tables()
    # Un jour à zéro posé d'avance dans le classeur ne prouve rien.
    if (s$TABLE == "DB_JOURS") x <- x[x$CA_TVAC %in% 0 == FALSE &
                                        !is.na(x$CA_TVAC), ]
    d <- derniere_date(x, ctx$aujourd_hui)
    if (is.na(d)) return(ctl("Sources", s$SOURCE, "alerte", "aucune date lisible",
                             s$TABLE))
    retard <- as.numeric(ctx$aujourd_hui - d)
    ctl("Sources", s$SOURCE,
        if (retard > s$ALERTE) "alerte"
        else if (retard > s$ATTENTION) "attention" else "ok",
        paste0("dernière donnée le ", format(d, "%d/%m/%Y"), ", il y a ", retard,
               " j (seuils : ", s$ATTENTION, " et ", s$ALERTE, " j)"),
        s$TABLE)
  })

  # Celles qui regardent devant : sans date à venir, le calendrier ne se lit
  # plus.
  a_venir <- function(nom, col, source) {
    x <- ctx$t(nom)
    if (!is.data.frame(x) || !nrow(x) || !col %in% names(x)) return(NULL)
    n <- sum(as.Date(x[[col]]) >= ctx$aujourd_hui, na.rm = TRUE)
    ctl("Sources", source, if (n) "ok" else "attention",
        if (n) paste(n, "ligne(s) à partir d'aujourd'hui")
        else "plus rien à venir : calendrier iCal vide ou illisible ?", nom)
  }
  bind_rows(res, a_venir("DB_HEURES_PLANNING", "DATE", "Planning (iCal)"),
            a_venir("DB_RESA", "HEURE_DEB", "Réservations (iCal)"))
}

##### Les ventes #####

controles_ventes <- function(ctx) {
  jours <- ctx$t("DB_JOURS")
  if (!is.data.frame(jours) || !nrow(jours)) return(NULL)
  jours <- jours %>% mutate(DATE = as.Date(DATE)) %>%
    filter(DATE < ctx$aujourd_hui)
  verdict <- function(nom, d, bon, mauvais, statut, origine = "DB_JOURS")
    ctl("Ventes", nom, if (length(d)) statut else "ok",
        if (length(d)) paste0(mauvais, " : ", liste_jours(d)) else bon, origine)

  recents <- jours %>% filter(DATE >= ctx$aujourd_hui - FENETRE_CONTROLES)
  ouverts <- recents %>% filter(CA_TVAC > 0) %>% group_by(DATE) %>%
    summarise(CA = sum(CA_TVAC), .groups = "drop")
  fenetre <- paste("sur les", FENETRE_CONTROLES, "derniers jours")

  # Les jours d'ouverture sans vente, jusqu'au dernier jour connu : le retard
  # d'une source a déjà sa ligne.
  attendus <- if (nrow(ouverts)) seq(min(ouverts$DATE), max(ouverts$DATE), by = 1)
              else as.Date(character())
  attendus <- attendus[!jour_ferme(attendus)]

  res <- list(
    verdict("Jours en double", jours$DATE[duplicated(jours$DATE)],
            "une ligne par jour", "comptés deux fois", "alerte"),
    verdict("HTVA supérieur au TVAC",
            jours$DATE[which(jours$CA_HTVA > jours$CA_TVAC + 0.01)],
            "HTVA ≤ TVAC partout", "montants inversés ou mal saisis", "alerte"),
    verdict("CA manquant", recents$DATE[is.na(recents$CA_HTVA) |
                                          is.na(recents$CA_TVAC)],
            paste("aucune case vide", fenetre), "case vide ou illisible",
            "attention"),
    verdict("Jours d'ouverture sans CA",
            as.Date(setdiff(as.character(attendus), as.character(ouverts$DATE))),
            paste("aucun trou", fenetre), "fermeture exceptionnelle, ou oubli",
            "attention"))

  tickets <- ctx$t("DB_TICKET")
  if (is.data.frame(tickets) && nrow(tickets) && nrow(ouverts)) {
    caisse <- tickets %>% mutate(DATE = as.Date(DATE)) %>%
      filter(DATE >= min(ouverts$DATE)) %>% group_by(DATE) %>%
      summarise(TICKETS = sum(PRIX_TOTAL, na.rm = TRUE), .groups = "drop")
    d <- ouverts %>% left_join(caisse, by = "DATE")
    # Les tickets restent sous le CA du jour, qui compte en plus les factures.
    res <- c(res, list(
      verdict("CA sans tickets", d$DATE[is.na(d$TICKETS)],
              paste("chaque jour vendu a ses tickets", fenetre),
              "midi/soir et produits inconnus ces jours-là", "attention",
              "DB_JOURS × DB_TICKET"),
      verdict("Tickets supérieurs au CA du jour",
              d$DATE[which(d$TICKETS > d$CA * (1 + TOLERANCE_TICKETS))],
              paste("tickets ≤ CA du jour", fenetre),
              paste0("plus de ", 100 * TOLERANCE_TICKETS, " % au-dessus de DB JOURS"),
              "attention", "DB_JOURS × DB_TICKET")))
  }

  produits <- ctx$t("DB_PRODUITS")
  if (is.data.frame(produits) && nrow(produits) && nrow(ouverts))
    res <- c(res, list(verdict(
      "CA sans export produits",
      ouverts$DATE[!ouverts$DATE %in% as.Date(produits$DATE)],
      paste("chaque jour vendu est dans l'export", fenetre),
      "jours absents d'IMPORT LIGHTSPEED", "attention",
      "DB_JOURS × DB_PRODUITS")))

  kpi <- ctx$t("DB_KPI_SIMPLE")
  if (is.data.frame(kpi) && all(c("Jour", "Soir") %in% names(kpi)))
    res <- c(res, list(verdict(
      "Jour + Soir = CA HTVA",
      kpi$DATE[which(abs(kpi$Jour + kpi$Soir - kpi$CA_HTVA) > 1)],
      "la répartition retombe sur le CA", "répartition décalée du CA", "alerte",
      "recaler_repartitions()")))

  tva <- ctx$t("CONTROLE_TVA")
  if (is.data.frame(tva))
    res <- c(res, list(ctl(
      "Ventes", "Produits sans taux de TVA", if (nrow(tva)) "attention" else "ok",
      if (!nrow(tva)) "tous les produits vendus ont un taux"
      else paste0(nrow(tva), " produit(s), ",
                  trimws(format_CA(sum(tva$CA_TVAC), -1)), " TVAC absents du HTVA : ",
                  paste(utils::head(tva$PRODUIT, 5), collapse = ", "),
                  if (nrow(tva) > 5) "…"),
      "produits_sans_tva()")))
  bind_rows(res)
}

##### Objectifs et budget #####

controles_objectifs <- function(ctx) {
  obj <- ctx$t("DB_OBJECTIFS")
  res <- NULL
  if (is.data.frame(obj) && nrow(obj)) {
    ce_mois <- floor_date(ctx$aujourd_hui, "month")
    mois <- c(ce_mois, ce_mois + months(1))
    la <- mois %in% floor_date(as.Date(obj$DATE[which(obj$CA_HTVA > 0)]), "month")
    res <- ctl("Objectifs", paste("Objectif de", format(mois, "%m/%Y")),
               ifelse(la, "ok", c("alerte", "attention")),
               ifelse(la, "présent",
                      "aucun objectif : onglet IMPORT OBJECTIFS de l'année ?"),
               "DB_OBJECTIFS")
  }
  b <- ctx$t("DB_BUDGET")
  if (is.data.frame(b) && nrow(b)) {
    k <- controle_budget(b)
    res <- bind_rows(res, ctl(
      "Objectifs", paste("Budget", k$ANNEE), ifelse(k$OK, "ok", "attention"),
      paste0(k$POSTES, " poste(s) sur ", nrow(POSTES_BUDGET),
             ", écart au résultat du classeur : ",
             trimws(euro_compta(k$ECART))), "controle_budget()"))
  }
  res
}

##### La comptabilité #####

controles_compta <- function(ctx) {
  repris <- function(nom, prefixe, origine) {
    x <- ctx$t(nom)
    if (!is.data.frame(x) || !nrow(x)) return(NULL)
    ctl("Compta", paste0(prefixe, " : ", x$CONTROLE), x$VERDICT, x$DETAIL, origine)
  }
  res <- bind_rows(
    if (is.null(ctx$t("CONTROLE_ODOO")))
      ctl("Compta", "Lecture d'Odoo", "alerte",
          "aucun contrôle Odoo dans le cache : lecture impossible ou non configurée",
          "CONTROLE_ODOO"),
    repris("CONTROLE_ODOO", "Odoo", "controle_ecritures()"),
    repris("CONTROLE_COUTURE", "Couture", "controle_couture()"))

  brute <- compta_a_date(ctx$t("DB_COMPTA"), ctx$aujourd_hui)
  if (!is.data.frame(brute) || !nrow(brute)) return(res)
  # Les mêmes alertes que Compta > Contrôle, sans aucun mois écarté.
  mois   <- floor_date(ctx$aujourd_hui, "month")
  postes <- postes_exploitation(brute)
  improb <- periodes_improbables(postes, mois_en_cours = mois)
  topo   <- topo_mois(brute, improb, ctx$validations, mois_en_cours = mois)
  a <- alertes_integrite(brute, postes, improb_hors_valides(improb, topo), mois)
  bind_rows(res, ctl("Compta", a$TITRE, a$STATUT, a$MESSAGE,
                     "alertes_integrite()"))
}

##### Le travail #####

controles_travail <- function(ctx) {
  res <- NULL
  k <- ctx$t("CONTROLE_ONSS")
  if (is.data.frame(k) && nrow(k)) {
    k <- k[1, ]
    colonnes <- k$COLONNES_VUES >= k$COLONNES_ATTENDUES
    res <- bind_rows(
      ctl("Travail", "Paie : colonnes de secteur", if (colonnes) "ok" else "alerte",
          paste0(k$COLONNES_VUES, " trouvée(s) sur ", k$COLONNES_ATTENDUES),
          "controle_onss()"),
      ctl("Travail", "Paie : heures par secteur",
          if (abs(k$ECART) <= 1) "ok" else "attention",
          paste0(round(k$ECART, 1), " h d'écart avec les heures réelles, sur ",
                 k$LIGNES_ECART, " fiche(s)"), "controle_onss()"))
  }
  cout <- ctx$t("DB_COUTS_TRAVAIL")
  if (is.data.frame(cout) && nrow(cout)) {
    sans <- cout %>% filter(DATE >= ctx$aujourd_hui - FENETRE_CONTROLES,
                            is.na(COUT_TRAVAIL), HEURES > 0)
    res <- bind_rows(res, ctl(
      "Travail", "Heures sans coût", if (nrow(sans)) "attention" else "ok",
      if (nrow(sans)) paste0(round(sum(sans$HEURES)), " h sans taux horaire (",
                             paste(unique(sans$SECTEUR), collapse = ", "), ") : ",
                             liste_jours(sans$DATE))
      else paste("tout est chiffré sur les", FENETRE_CONTROLES, "derniers jours"),
      "contrats_sans_taux()"))
  }
  res
}

##### Les brassins #####

# Une ligne par type d'anomalie ; le détail est dans Boissons > Brassins.
controles_des_brassins <- function(ctx) {
  k <- ctx$t("CONTROLE_BRASSINS")
  if (!is.data.frame(k)) return(NULL)
  k <- k %>% filter(GRAVITE != "Info")
  if (!nrow(k)) return(ctl("Brassins", "Brassins × caisse", "ok",
                           "rien à signaler", "controle_brassins()"))
  k %>% group_by(GRAVITE, CONTROLE) %>%
    summarise(N = n(), QUI = paste(utils::head(unique(BIERE), 6), collapse = ", "),
              .groups = "drop") %>%
    with(ctl("Brassins", CONTROLE,
             ifelse(GRAVITE == "Alerte", "alerte", "attention"),
             paste0(N, " cas : ", QUI), "controle_brassins()"))
}

##### Les accès et la configuration #####

# Aucun mot de passe ne sort d'ici, ni aucune valeur de variable.
controles_acces <- function(ctx) {
  p <- ctx$t("DB_PASSWORD")
  if (!is.data.frame(p) || !nrow(p)) return(NULL)
  p <- normalise_password(p) %>%
    filter(ACTIF, DATE_DEBUT <= ctx$aujourd_hui, DATE_FIN >= ctx$aujourd_hui)
  role  <- tolower(trimws(p$ROLE))
  perdu <- unique(p$ROLE[!role %in% names(PROFILS)])
  bientot <- p %>% filter(DATE_FIN <= ctx$aujourd_hui + 30)
  bind_rows(
    ctl("Accès", "Profils connus", if (length(perdu)) "attention" else "ok",
        if (length(perdu)) paste0("inconnu(s) de PROFILS, donc connecté(s) comme invite : ",
                                  paste(perdu, collapse = ", "))
        else paste(nrow(p), "accès en cours, tous rattachés à un profil"),
        "R/acces.R"),
    ctl("Accès", "Accès admin", if (any(role %in% "admin")) "ok" else "alerte",
        paste(sum(role %in% "admin"), "accès admin en cours"), "R/acces.R"),
    ctl("Accès", "Expirations à 30 jours", if (nrow(bientot)) "attention" else "ok",
        if (nrow(bientot)) paste0(
          paste(coalesce(bientot$NOM, bientot$ROLE), collapse = ", "),
          " : fin le ", liste_jours(bientot$DATE_FIN)) else "aucune",
        "IMPORT PASS NEW"))
}

controles_configuration <- function(ctx) {
  la <- function(v) nzchar(Sys.getenv(v))
  var <- function(v, statut, sans)
    ctl("Configuration", v, if (la(v)) "ok" else statut,
        if (la(v)) "déclarée" else paste("absente :", sans), "variable d'environnement")
  manque <- manque_odoo()
  res <- bind_rows(
    var("LINK_JSON",      "alerte", "Google Drive injoignable"),
    var("PATH_DRIVE",     "alerte", "le cache du matin n'est pas repris"),
    var("ID_DRIVE_PATHS", "alerte", "ni import, ni lecture directe du budget"),
    var("PATH_VALIDATION_COMPTA", "attention", "« Trancher un mois » n'enregistre rien"),
    var("GH_TOKEN_IMPORT", "attention",
        "« Refaire l'import » bloque l'application, et le suivi GitHub manque"),
    ctl("Configuration", "ODOO_*", if (length(manque)) "attention" else "ok",
        if (length(manque)) paste("manque", paste(ODOO_ENV[manque], collapse = ", "),
                                  "sur cette machine (sert à refaire l'import ici)")
        else "les quatre variables sont déclarées", "manque_odoo()"))
  if (!usage_actif()) return(res)
  n <- ctx$file_usage$echecs
  bind_rows(res, ctl(
    "Configuration", "Journal d'usage", if (n > 0) "attention" else "ok",
    if (n > 0) paste(n, "envoi(s) en échec d'affilée vers PATH_USAGE")
    else "aucun envoi en échec", "R/usage.R"))
}

##### L'application #####

controles_appli <- function(ctx) {
  j <- ctx$appli$lignes
  n <- sum(j$NIVEAU == "alerte"); a <- sum(j$NIVEAU == "attention")
  ctl("Application", "Erreurs depuis le démarrage",
      if (n) "alerte" else if (a) "attention" else "ok",
      if (n + a) paste0(n, " erreur(s) et ", a,
                        " avertissement(s) distincts : voir l'onglet Application")
      else "aucune", "JOURNAL_APPLI")
}

#### Tout rassembler ####

FAMILLES_CONTROLES <- c(
  "Import"        = "controles_import",
  "Application"   = "controles_appli",
  "Tables"        = "controles_tables",
  "Sources"       = "controles_sources",
  "Ventes"        = "controles_ventes",
  "Objectifs"     = "controles_objectifs",
  "Compta"        = "controles_compta",
  "Travail"       = "controles_travail",
  "Brassins"      = "controles_des_brassins",
  "Accès"         = "controles_acces",
  "Configuration" = "controles_configuration"
)

RANG_STATUT <- c("alerte", "attention", "ok")

#' Tous les contrôles, les plus graves d'abord.
tous_controles <- function(ctx, familles = FAMILLES_CONTROLES) {
  res <- lapply(names(familles), function(d) tryCatch(
    get(familles[[d]], mode = "function")(ctx),
    error = function(e) ctl(d, "Contrôle impossible", "alerte",
                            conditionMessage(e), paste0(familles[[d]], "()"))))
  res <- bind_rows(c(list(controles_vides()), res))
  res %>% arrange(match(STATUT, RANG_STATUT), match(DOMAINE, names(familles)))
}

#### Les tableaux ####

# Gravité en pastille : le mot dit ce que dit la couleur.
pastille_statut <- function(statut) {
  coul <- c(alerte = COUL_ROUGE, attention = COUL_AMBRE, ok = COUL_VERT,
            info = COUL_NEUTRE)
  pastille(statut, unname(coul[statut]))
}

heure_bruxelles <- function(x, forme = "%d/%m/%Y %H:%M")
  format(x, forme, tz = "Europe/Brussels")

# Du texte venu d'un import ou d'une erreur : échappé, car la colonne voisine
# (la pastille) oblige à `escape = FALSE`.
sans_html <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", x))

table_controles <- function(ctls) {
  ctls %>% transmute(
    État = pastille_statut(STATUT), Domaine = sans_html(DOMAINE),
    Contrôle = sans_html(CONTROLE), Détail = sans_html(DETAIL),
    Origine = sans_html(ORIGINE),
    `.tri:État` = match(STATUT, RANG_STATUT))
}

table_journal <- function(j, alertes_seules = FALSE) {
  if (is.null(j)) j <- journal_vide()
  if (isTRUE(alertes_seules))
    j <- j %>% filter(NIVEAU %in% c("alerte", "attention"))
  j %>% transmute(
    Heure = heure_bruxelles(QUAND, "%d/%m %H:%M:%S"),
    État = pastille_statut(NIVEAU), Étape = sans_html(ETAPE),
    Message = sans_html(MESSAGE), Fois = NB,
    `.tri:Heure` = as.numeric(QUAND),
    `.tri:État` = match(NIVEAU, c("alerte", "attention", "info", "ok")))
}

#' Les écritures Odoo écartées à l'import (cf. ecritures_ecartees()).
table_ecartees <- function(e, montant_seul = FALSE) {
  if (isTRUE(montant_seul)) e <- e %>% filter(A_MONTANT)
  e %>% transmute(
    État = pastille_statut(ifelse(A_MONTANT, "alerte", "info")),
    Raison = sans_html(RAISON), Nature = sans_html(NATURE), `Date reçue` = sans_html(DATE_RECUE), Pièce = sans_html(PIECE),
    Compte = sans_html(COMPTE), Partenaire = sans_html(PARTENAIRE),
    Libellé = sans_html(TEXTE), Débit = euro_compta(DEBIT),
    Crédit = euro_compta(CREDIT),
    `.tri:État` = ifelse(A_MONTANT, 1, 2),
    `.tri:Débit` = DEBIT, `.tri:Crédit` = CREDIT)
}

# Ce qu'il faut en penser, en une phrase.
resume_ecartees <- function(e) {
  if (is.null(e))
    return("Ces lignes ne sont pas dans les données chargées : elles arriveront avec le prochain import.")
  if (!nrow(e)) return("Aucune écriture écartée au dernier import.")
  avec <- e %>% filter(A_MONTANT)
  if (!nrow(avec))
    return(paste0(nrow(e), " ligne(s) écartée(s), toutes sans montant : sans ",
                  "effet sur les totaux. ", sum(!is.na(e$NATURE)),
                  " sont des titres ou des notes de facture selon Odoo."))
  paste0(nrow(e), " ligne(s) écartée(s), dont ", nrow(avec), " avec un montant (",
         trimws(euro_compta_total(sum(avec$DEBIT))), " au débit, ",
         trimws(euro_compta_total(sum(avec$CREDIT))), " au crédit) : celles-là ",
         "manquent dans la comptabilité affichée. La pièce permet de les ",
         "retrouver dans Odoo.")
}

#' Toutes les tables du cache : lignes, écart au précédent import, dernière
#' date. Sans historique, les tailles se lisent sur les tables elles-mêmes.
table_tables <- function(ctx) {
  h <- compare_imports(ctx$t("HISTORIQUE_IMPORTS"))
  if (is.null(h)) {
    e <- new.env()
    noms <- c(TABLES_DASHBOARD, TABLES_OPTIONNELLES)
    for (n in noms) assign(n, ctx$t(n), envir = e)
    h <- taille_tables(e, noms, aujourd_hui = ctx$aujourd_hui) %>%
      select(-IMPORT) %>% mutate(AVANT = NA_integer_)
  }
  h %>% mutate(ECART = LIGNES - AVANT) %>% transmute(
    Table = TABLE, Lignes = nombre_fr(LIGNES),
    `Écart` = ifelse(is.na(ECART), "—",
                     paste0(ifelse(ECART > 0, "+", ""), nombre_fr(ECART))),
    `Dernière date` = ifelse(is.na(DERNIERE), "—", format(DERNIERE, "%d/%m/%Y")),
    `.tri:Lignes` = LIGNES, `.tri:Écart` = ECART,
    `.tri:Dernière date` = as.numeric(DERNIERE))
}

#' Les derniers imports lancés sur GitHub : `list(ok, message, table)`.
executions_import <- function(conf = config_import_distant(), n = 10,
                              appel = appel_github) {
  if (is.null(conf))
    return(list(ok = FALSE, message = "GH_TOKEN_IMPORT absent : suivi indisponible."))
  r <- tryCatch(
    appel("GET", paste0(url_workflow(conf, suffixe = "runs"), "?per_page=", n), conf),
    error = function(e) list(code = conditionMessage(e)))
  if (!identical(as.character(r$code), "200"))
    return(list(ok = FALSE, message = paste0("GitHub a répondu : ", r$code)))
  runs <- r$contenu$workflow_runs
  if (!length(runs)) return(list(ok = FALSE, message = "Aucune exécution connue."))
  list(ok = TRUE, message = "", table = bind_rows(lapply(runs, function(x) {
    debut <- ymd_hms(ou_na(x$run_started_at), quiet = TRUE)
    fini  <- identical(x$status, "completed")
    lien  <- ou_na(x$html_url)
    tibble(
      Début = heure_bruxelles(debut),
      État = pastille_statut(if (!fini) "info"
                             else if (identical(x$conclusion, "success")) "ok"
                             else "alerte"),
      Résultat = sans_html(texte_etat_import(x)),
      Durée = if (fini) paste(round(as.numeric(difftime(
        ymd_hms(ou_na(x$updated_at), quiet = TRUE), debut, units = "mins"))), "min")
        else "—",
      Déclencheur = sans_html(ou_na(x$event)),
      ` ` = if (grepl("^https://github\\.com/", lien))
        paste0("<a href=\"", sans_html(lien),
               "\" target=\"_blank\" rel=\"noopener\">journal</a>") else "")
  })))
}

#' Un tableau de ce volet : triable, cherchable, avec les pastilles.
datatable_controles <- function(tbl, par_page = 25, ordre = NULL) {
  larges <- which(names(tbl) %in% c("Détail", "Message")) - 1L
  datatable(tbl, rownames = FALSE, escape = FALSE, selection = "none",
            fillContainer = FALSE,
            options = list(
              dom = "ftp", pageLength = par_page, language =
                c(LANGUE_DT, list(search = "Chercher")),
              order = if (is.null(ordre)) list() else ordre,
              columnDefs = c(defs_tri(tbl), if (length(larges))
                list(list(targets = as.list(larges), width = "45%")))))
}

# Sa place dans la page : à sa hauteur, et qui défile de côté sur un téléphone.
sortie_controles <- function(id)
  div(class = "table-responsive", DTOutput(id, fill = FALSE))

# Le décompte par gravité, en tête du volet.
resume_controles <- function(ctls) {
  n <- vapply(RANG_STATUT, function(s) sum(ctls$STATUT == s), 0L)
  tuile <- function(titre, valeur, coul, icone)
    value_box(titre, valeur, showcase = icon(icone),
              theme = value_box_theme(bg = coul, fg = "#ffffff"))
  layout_columns(
    fill = FALSE, col_widths = c(4, 4, 4),
    tuile("Alertes", n[["alerte"]], COUL_ROUGE, "triangle-exclamation"),
    tuile("À regarder", n[["attention"]], COUL_AMBRE, "circle-exclamation"),
    tuile("Contrôles passés", n[["ok"]], COUL_VERT, "circle-check"))
}
