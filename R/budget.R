# Volet « Budget » : chaque poste face à son budget, au mois, à la semaine et
# sur l'année.
#
# Le budget vient des onglets « IMPORT OBJECTIFS » du classeur : la même source
# que l'objectif de CA, dont on ne lisait jusqu'ici que la première ligne.
#
# Le réel n'a pas la même fraîcheur d'un poste à l'autre : la caisse donne le
# CA de la veille, le pointage les heures de la semaine, la comptabilité les
# charges du mois, quelques semaines après. Tant qu'un poste n'est pas
# comptabilisé, on l'ESTIME, et l'écran le dit (colonne STATUT).
#
#   Comptabilisé   le montant de la comptabilité
#   Provisoire     idem, mais le mois vient de finir : des factures manquent
#   Caisse         le CA, toujours lu dans la caisse
#   Estimé         pas (ou pas assez) d'écritures : cf. situation_mois()

#### Les postes ####

# CODE   le numéro à deux chiffres de la première colonne du classeur.
# SENS   +1 pour un produit, -1 pour une charge.
# PROFIL comment le budget du mois se répartit sur ses jours :
#          ca       comme l'objectif de CA (le samedi pèse plus que le mardi)
#          ouverts  à parts égales sur les jours d'ouverture
#          jours    à parts égales sur tous les jours (interpolation linéaire)
# SURVEILLE un montant sous la moitié de son niveau habituel trahit une
#          comptabilité incomplète. Les autres postes sont trop irréguliers
#          pour qu'on en juge.
POSTES_BUDGET <- tibble::tribble(
  ~POSTE,          ~LIBELLE,                    ~CODE, ~SENS, ~PROFIL,   ~SURVEILLE,
  "CA",            "Chiffre d'affaires",           70,     1, "ca",      FALSE,
  "AUTRES",        "Subsides et autres produits",  74,     1, "jours",   FALSE,
  "MATIERES",      "Matières premières",           60,    -1, "ca",      TRUE,
  "REMUNERATION",  "Rémunérations",                62,    -1, "ouverts", TRUE,
  "GENERAUX",      "Frais généraux",               61,    -1, "jours",   TRUE,
  "TAXES",         "Taxes, accises, divers",       64,    -1, "jours",   FALSE,
  "FINANCIER",     "Charges financières",          65,    -1, "jours",   FALSE,
  "AMORTISSEMENT", "Amortissements",               63,    -1, "jours",   FALSE
)

# Les deux soldes, dans le vocabulaire du volet Compta.
SOLDES_BUDGET <- c(MARGE    = "Marge avant amortissements",
                   RESULTAT = "Résultat avant impôts")

# Les onglets 2022 et 2023 du classeur sont des copies du budget 2026 où seul
# le CA a été repris : les autres postes n'y ont jamais été budgétés.
PREMIERE_ANNEE_BUDGET <- 2024L

# En deçà de 5 % du budget, ou de 100 €, un dépassement est un point
# d'attention (ambre).
TOLERANCE_BUDGET <- 0.05
MINIMUM_BUDGET   <- 100

#### Lire le classeur ####

# Les onglets d'objectifs : « IMPORT OBJECTIFS » (2024) et un par année.
# « IMPORT OBJECTIFS NEW » a une autre forme et n'est pas lu.
onglets_objectifs <- function(noms)
  noms[grepl("^IMPORT OBJECTIFS( [0-9]{4})?$", noms)]

#' Le budget mensuel d'un onglet, une ligne par mois x poste.
#'
#' Un poste se reconnaît à son numéro de compte (première colonne), pas à son
#' libellé, qui change d'une année à l'autre (« Cout HR », « Personnel »,
#' « Travail »). On s'arrête à la première ligne vide : plus bas, les plans de
#' trésorerie reprennent les mêmes numéros.
#'
#' La ligne « Résultat avant impôt » est gardée sous le poste
#' RESULTAT_CLASSEUR : elle sert à vérifier la lecture (controle_budget()).
lit_budget <- function(import) {
  import <- as.data.frame(import)
  vide <- which(rowSums(!is.na(import)) == 0)
  if (length(vide)) import <- import[seq_len(vide[1] - 1), , drop = FALSE]

  mois <- floor_date(parse_date_souple(names(import)[3:14]), "month")
  code <- suppressWarnings(as.numeric(as.character(import[[1]])))
  lib  <- as.character(import[[2]])

  poste <- POSTES_BUDGET$POSTE[match(code, POSTES_BUDGET$CODE)]
  poste[grepl("^r(é|e)sultat avant imp", lib, ignore.case = TRUE)] <-
    "RESULTAT_CLASSEUR"
  garde <- which(!is.na(poste) & !duplicated(poste))

  bind_rows(lapply(garde, function(i) tibble(
    PERIODE = mois, POSTE = poste[i],
    BUDGET  = suppressWarnings(as.numeric(unlist(import[i, 3:14],
                                                 use.names = FALSE)))))) %>%
    mutate(BUDGET = replace_na(BUDGET, 0)) %>%
    filter(!is.na(PERIODE))
}

#' Tous les budgets, d'une liste nommée d'onglets bruts.
construit_budget <- function(onglets) {
  bind_rows(lapply(onglets, lit_budget)) %>%
    filter(year(PERIODE) >= PREMIERE_ANNEE_BUDGET) %>%
    distinct(PERIODE, POSTE, .keep_all = TRUE) %>%
    arrange(PERIODE)
}

#' Le résultat recalculé poste à poste retombe-t-il sur celui du classeur ? Un
#' poste mal lu ou une formule cassée se voit ici.
controle_budget <- function(budget) {
  budget %>%
    left_join(POSTES_BUDGET %>% select(POSTE, SENS), by = "POSTE") %>%
    group_by(ANNEE = year(PERIODE)) %>%
    summarise(POSTES   = n_distinct(POSTE[!is.na(SENS)]),
              RECALCUL = sum(SENS * BUDGET, na.rm = TRUE),
              CLASSEUR = sum(BUDGET[POSTE == "RESULTAT_CLASSEUR"]),
              .groups = "drop") %>%
    mutate(ECART = RECALCUL - CLASSEUR,
           OK = POSTES == nrow(POSTES_BUDGET) & abs(ECART) < 1)
}

#' Le budget lu directement dans le classeur, sans refaire l'import : pour un
#' cache fabriqué avant que l'import ne sache le lire. N'écrit rien.
lit_budget_distant <- function() {
  auth_drive()
  telecharge <- function(id) {
    f <- tempfile(fileext = ".xlsx")
    googledrive::drive_download(googledrive::as_id(id), path = f,
                                overwrite = TRUE)
    f
  }
  chemins <- readxl::read_excel(telecharge(Sys.getenv("ID_DRIVE_PATHS")),
                                sheet = "PATHS")
  f <- telecharge(chemins$Link[match("ID_DRIVE_MAZETTE", chemins$Path)])
  onglets <- onglets_objectifs(readxl::excel_sheets(f))
  construit_budget(lapply(onglets, function(o) suppressWarnings(
    readxl::read_excel(f, sheet = o, .name_repair = "unique_quiet"))))
}

#' DB_BUDGET s'il est chargé, sinon NULL.
budget_charge <- function(envir) {
  if (!exists("DB_BUDGET", envir = envir, inherits = FALSE)) return(NULL)
  b <- get("DB_BUDGET", envir = envir)
  if (is.data.frame(b) && nrow(b)) b else NULL
}

#### Le réel ####

#' La comptabilité au mois, dans les postes du budget. Un mois présent a une
#' ligne pour chaque poste (zéro s'il n'a pas d'écriture).
#'
#' « Frais généraux » est ici le seul compte 61, comme dans le classeur ; le
#' volet Compta y ajoute les comptes 64 et 66, qui sont dans TAXES.
reels_mensuels <- function(db_compta) {
  vide <- tibble(PERIODE = as.Date(character()), POSTE = character(),
                 REEL = numeric())
  if (is.null(db_compta) || !nrow(db_compta)) return(vide)
  d <- classe_comptes(db_compta)
  if (!nrow(d)) return(vide)

  d %>%
    mutate(BLOC = bloc_gestion(POSTE, SECTION_G),
           VALEUR = if_else(BLOC %in% "FIN_PRODUITS", -VALEUR, VALEUR),
           POSTE = case_when(
             BLOC %in% c("FIN_PRODUITS", "FIN_CHARGES") ~ "FINANCIER",
             BLOC == "GENERAUX" & POSTE != "Services et biens divers" ~ "TAXES",
             TRUE ~ BLOC)) %>%
    filter(!is.na(POSTE), !is.na(PERIODE)) %>%
    group_by(PERIODE, POSTE) %>%
    summarise(REEL = sum(VALEUR, na.rm = TRUE), .groups = "drop") %>%
    complete(PERIODE, POSTE = POSTES_BUDGET$POSTE, fill = list(REEL = 0))
}

#' Quels montants comptables peut-on prendre tels quels ? Même règle que
#' periodes_improbables(), mais poste par poste : en novembre les achats
#' peuvent être encodés et les salaires pas encore.
#'
#' @param mois_courant le mois des dernières données : jamais fiable, il n'est
#'   pas fini.
#' @param valides les mois validés à la main (Compta → Contrôle).
marque_fiables <- function(reels, mois_courant, valides = NULL) {
  surveilles <- POSTES_BUDGET$POSTE[POSTES_BUDGET$SURVEILLE]
  reels %>%
    arrange(POSTE, PERIODE) %>%
    group_by(POSTE) %>%
    mutate(MEDIANE = vapply(seq_along(REEL), function(i) {
      ref <- REEL[seq_len(i - 1)]
      ref <- tail(ref, FENETRE_VRAISEMBLANCE)
      if (length(ref) < MIN_REFERENCE_VRAISEMBLANCE) NA_real_
      else stats::median(ref)
    }, 0)) %>%
    ungroup() %>%
    mutate(
      AGE = 12 * (year(mois_courant) - year(PERIODE)) +
                 (month(mois_courant) - month(PERIODE)),
      # Passé la fenêtre de risque, un mois creux est un vrai mois creux.
      CHUTE = POSTE %in% surveilles & AGE < FENETRE_RISQUE &
        !is.na(MEDIANE) & REEL < SEUIL_VRAISEMBLANCE * MEDIANE &
        !PERIODE %in% as.Date(valides),
      FIABLE = AGE >= 1 & !CHUTE) %>%
    select(PERIODE, POSTE, REEL, AGE, FIABLE)
}

#### La répartition du budget sur les jours ####

#' Le poids de chaque jour d'un mois, par profil ; chaque profil somme à 1.
poids_du_mois <- function(mois, db_objectifs) {
  mois <- as.Date(mois)
  jours <- tibble(DATE = seq(mois, ceiling_date(mois, "month") - 1, by = "day"))
  p <- jours %>%
    left_join(db_objectifs %>% distinct(DATE, .keep_all = TRUE) %>%
                select(DATE, CA_HTVA), by = "DATE") %>%
    mutate(ca = replace_na(CA_HTVA, 0))
  if (sum(p$ca) <= 0) p$ca <- 1
  p %>%
    mutate(ouverts = as.numeric(ca > 0), jours = 1,
           across(c(ca, ouverts, jours), ~ . / sum(.))) %>%
    select(DATE, ca, ouverts, jours)
}

# Le mois est fini dès que son dernier jour d'ouverture est dans les données :
# un lundi 30 fermé ne laisse pas le mois « en cours ».
fin_ecoulee <- function(poids, a_date) {
  fin <- max(poids$DATE)
  if (a_date >= max(poids$DATE[poids$ca > 0])) fin else min(as.Date(a_date), fin)
}

#### La situation d'un mois ####

# Combien de mois fondent un niveau habituel.
N_HABITUEL <- 6

mediane_habituelle <- function(x, n = N_HABITUEL) {
  x <- tail(x[!is.na(x)], n)
  if (length(x)) stats::median(x) else NA_real_
}

#' Ce que coûte une heure pointée une fois comptabilisée. Le pointage ignore
#' les assurances, la médecine du travail, les pécules : on mesure le rapport
#' sur les derniers mois fiables. 1 s'il n'y a rien à mesurer.
calage_travail <- function(reels, travail_jour, mois) {
  h <- travail_jour %>%
    group_by(PERIODE = floor_date(DATE, "month")) %>%
    summarise(HEURES = sum(COUT, na.rm = TRUE), .groups = "drop")
  r <- reels %>%
    filter(POSTE == "REMUNERATION", FIABLE, PERIODE < mois) %>%
    inner_join(h, by = "PERIODE") %>%
    filter(HEURES > 0, REEL > 0) %>%
    arrange(PERIODE)
  k <- mediane_habituelle(r$REEL / r$HEURES)
  if (is.na(k)) 1 else k
}

#' Le budget et le réel d'un mois, poste par poste, arrêtés à la même date.
#'
#' Pour un poste non comptabilisé :
#'   rémunérations  le coût des heures pointées, au calage de la comptabilité
#'   matières       leur part habituelle du CA, appliquée au CA encaissé
#'   autres postes  leur niveau mensuel habituel, au prorata des jours
#' Si la comptabilité porte déjà plus que ce niveau, c'est elle qui compte.
#'
#' @param mois premier jour du mois.
#' @param a_date dernier jour couvert par les données de vente.
#' @param budget DB_BUDGET.
#' @param db_objectifs DATE + CA_HTVA, l'objectif par jour.
#' @param reels sortie de marque_fiables().
#' @param ca_jour DATE + CA, HTVA.
#' @param travail_jour DATE + COUT, le coût des heures pointées.
#' @return une ligne par poste puis par solde. ATTENDU est le budget à date,
#'   ramené au CA réel pour les matières : acheter plus parce qu'on vend plus
#'   n'est pas un dépassement. GAIN est l'effet sur le résultat (positif =
#'   favorable), toujours face au budget. NULL sans budget pour ce mois.
situation_mois <- function(mois, a_date, budget, db_objectifs, reels, ca_jour,
                           travail_jour) {
  mois <- floor_date(as.Date(mois), "month")
  b <- budget %>% filter(PERIODE == mois) %>% select(POSTE, BUDGET)
  if (!nrow(b) || a_date < mois) return(NULL)

  poids <- poids_du_mois(mois, db_objectifs)
  fin   <- fin_ecoulee(poids, a_date)
  fini  <- fin == max(poids$DATE)
  ecoule <- poids %>% filter(DATE <= fin)
  part <- c(ca = sum(ecoule$ca), ouverts = sum(ecoule$ouverts),
            jours = sum(ecoule$jours))

  s <- POSTES_BUDGET %>%
    left_join(b, by = "POSTE") %>%
    mutate(BUDGET = replace_na(BUDGET, 0), PART = unname(part[PROFIL]),
           BUDGET_DATE = BUDGET * PART) %>%
    left_join(reels %>% filter(PERIODE == mois) %>%
                select(POSTE, COMPTABILISE = REEL, FIABLE), by = "POSTE") %>%
    mutate(FIABLE = replace_na(FIABLE, FALSE) & fini)
  val <- function(col, p) s[[col]][s$POSTE == p]

  ##### Le CA : la caisse #####
  ca <- sum(ca_jour$CA[ca_jour$DATE >= mois & ca_jour$DATE <= fin], na.rm = TRUE)
  ca_final <- ca + val("BUDGET", "CA") - val("BUDGET_DATE", "CA")

  ##### Le niveau habituel des autres postes #####
  passe <- reels %>% filter(FIABLE, PERIODE < mois) %>% arrange(PERIODE)
  serie <- function(p) passe %>% filter(POSTE == p) %>% select(PERIODE, REEL)
  ratio_mat <- serie("MATIERES") %>%
    inner_join(serie("CA") %>% rename(CA = REEL), by = "PERIODE") %>%
    filter(CA > 0) %>% mutate(R = REEL / CA) %>% pull(R) %>%
    mediane_habituelle()

  ##### Les heures pointées #####
  t <- travail_jour %>% filter(DATE >= mois, DATE <= fin, COUT > 0)
  travail <- NA_real_
  if (nrow(t)) {
    # Un pointage en retard sur la caisse : prolongé au même rythme.
    couvert <- sum(poids$ouverts[poids$DATE <= max(t$DATE)])
    if (couvert > 0)
      travail <- sum(t$COUT) * calage_travail(reels, travail_jour, mois) *
        max(1, part[["ouverts"]] / couvert)
  }

  estime <- function(p) {
    c0 <- val("COMPTABILISE", p)
    if (p == "REMUNERATION" && !is.na(travail))
      return(c(travail, travail + val("BUDGET", p) - val("BUDGET_DATE", p)))
    habituel <- if (p == "MATIERES") ratio_mat * ca_final
                else mediane_habituelle(serie(p)$REEL)
    total <- suppressWarnings(max(habituel, c0, na.rm = TRUE))
    if (!is.finite(total)) return(c(NA_real_, NA_real_))
    avance <- if (p != "MATIERES") val("PART", p)
              else if (ca_final > 0) ca / ca_final else 0
    c(total * avance, total)
  }

  lignes <- lapply(seq_len(nrow(s)), function(i) {
    p <- s$POSTE[i]
    if (p == "CA")
      return(tibble(REEL = ca, FINAL = ca_final, STATUT = "Caisse"))
    if (s$FIABLE[i])
      return(tibble(REEL = s$COMPTABILISE[i], FINAL = s$COMPTABILISE[i],
                    STATUT = if (any(reels$PERIODE == mois & reels$AGE == 1))
                      "Provisoire" else "Comptabilisé"))
    e <- estime(p)
    tibble(REEL = e[1], FINAL = e[2], STATUT = "Estimé")
  })

  s <- bind_cols(s, bind_rows(lignes)) %>%
    mutate(SOURCE = case_when(
             POSTE == "CA" ~ "ventes et factures",
             STATUT != "Estimé" ~ "comptabilité",
             POSTE == "REMUNERATION" & !is.na(travail) ~ "heures pointées",
             POSTE == "MATIERES" ~ paste0("part habituelle du CA (",
                                          format_pct(100 * ratio_mat), ")"),
             TRUE ~ "niveau habituel"))

  rapport_ca <- if (val("BUDGET_DATE", "CA") > 0) ca / val("BUDGET_DATE", "CA")
                else 1
  s <- s %>%
    mutate(ATTENDU = if_else(POSTE == "MATIERES", BUDGET_DATE * rapport_ca,
                             BUDGET_DATE))

  ##### Les deux soldes #####
  solde <- function(cle, postes) {
    x <- s %>% filter(POSTE %in% postes)
    tibble(POSTE = cle, LIBELLE = SOLDES_BUDGET[[cle]], SENS = 1,
           BUDGET = sum(x$SENS * x$BUDGET),
           BUDGET_DATE = sum(x$SENS * x$BUDGET_DATE),
           REEL = sum(x$SENS * x$REEL), FINAL = sum(x$SENS * x$FINAL),
           ATTENDU = sum(x$SENS * x$BUDGET_DATE),
           STATUT = if (any(x$STATUT == "Estimé")) "Estimé"
                    else if (any(x$STATUT == "Provisoire")) "Provisoire"
                    else "Comptabilisé",
           SOURCE = "")
  }
  bind_rows(
    s,
    solde("MARGE", setdiff(POSTES_BUDGET$POSTE, "AMORTISSEMENT")),
    solde("RESULTAT", POSTES_BUDGET$POSTE)) %>%
    mutate(PERIODE = mois, FIN = fin, FINI = fini,
           ECART = REEL - BUDGET_DATE, GAIN = SENS * ECART) %>%
    select(PERIODE, FIN, FINI, POSTE, LIBELLE, SENS, BUDGET, BUDGET_DATE,
           ATTENDU, REEL, FINAL, ECART, GAIN, COMPTABILISE, STATUT, SOURCE)
}

#' Le verdict d'une ligne : vert tenu, ambre à moins de 5 %, rouge au-delà.
#' Un solde peut être proche de zéro : sa tolérance se compte sur le CA.
couleur_budget <- function(s) {
  base_ca <- s$BUDGET_DATE[match("CA", s$POSTE)]
  g <- s$SENS * (s$REEL - s$ATTENDU)
  tol <- if_else(s$POSTE %in% names(SOLDES_BUDGET), 0.02 * base_ca,
                 pmax(TOLERANCE_BUDGET * abs(s$ATTENDU), MINIMUM_BUDGET))
  case_when(is.na(g) | (s$BUDGET == 0 & s$REEL == 0) ~ COUL_NEUTRE,
            # Un euro d'arrondi n'est pas un dépassement.
            g >= -1    ~ COUL_VERT,
            g >= -tol  ~ COUL_AMBRE,
            TRUE       ~ COUL_ROUGE)
}

#### La semaine ####

#' Les semaines d'un mois : CA, travail et achats facturés, face à leur part
#' du budget. Les semaines à cheval sont coupées au mois. Les autres postes
#' tombent une fois par mois : les suivre à la semaine n'apprendrait rien.
#'
#' @param achats_jour DATE + ACHATS, les factures à leur date (grand livre),
#'   ou NULL.
semaines_budget <- function(mois, a_date, budget, db_objectifs, reels, ca_jour,
                            travail_jour, achats_jour = NULL) {
  mois <- floor_date(as.Date(mois), "month")
  b <- budget %>% filter(PERIODE == mois)
  if (!nrow(b)) return(NULL)
  bud <- function(p) sum(b$BUDGET[b$POSTE == p])
  poids <- poids_du_mois(mois, db_objectifs)
  fin <- fin_ecoulee(poids, a_date)
  k <- calage_travail(reels, travail_jour, mois)
  somme <- function(d, col) {
    if (is.null(d)) return(tibble(DATE = as.Date(character()), V = numeric()))
    d %>% group_by(DATE) %>% summarise(V = sum(.data[[col]], na.rm = TRUE),
                                       .groups = "drop")
  }
  poids %>%
    left_join(somme(ca_jour, "CA") %>% rename(CA = V), by = "DATE") %>%
    left_join(somme(travail_jour, "COUT") %>% rename(TRAVAIL = V), by = "DATE") %>%
    left_join(somme(achats_jour, "ACHATS") %>% rename(ACHATS = V), by = "DATE") %>%
    mutate(across(c(CA, TRAVAIL, ACHATS), ~replace_na(., 0)),
           TRAVAIL = TRAVAIL * k, PASSE = DATE <= fin,
           SEMAINE = floor_date(DATE, "week", week_start = 1)) %>%
    group_by(SEMAINE) %>%
    # Le budget d'une semaine entamée s'arrête où s'arrête le réel ; celui
    # d'une semaine à venir est entier.
    summarise(DU = min(DATE), AU = max(DATE), ENTAMEE = any(PASSE),
              COMPLETE = all(PASSE),
              B_CA      = bud("CA") * sum(ca[PASSE | !any(PASSE)]),
              B_TRAVAIL = bud("REMUNERATION") * sum(ouverts[PASSE | !any(PASSE)]),
              B_ACHATS  = bud("MATIERES") * sum(ca[PASSE | !any(PASSE)]),
              across(c(CA, TRAVAIL, ACHATS), ~ sum(.[PASSE])),
              .groups = "drop") %>%
    # Un bout de semaine sans jour d'ouverture (un lundi 30) ne dit rien.
    filter(B_CA > 0 | B_TRAVAIL > 0 | CA > 0) %>%
    mutate(across(c(CA, TRAVAIL, ACHATS), ~ if_else(ENTAMEE, ., NA_real_)),
           TRAVAIL = if_else(TRAVAIL > 0, TRAVAIL, NA_real_),
           ACHATS = if (is.null(achats_jour)) NA_real_ else ACHATS)
}

#' Les achats (comptes 60) à la date de leur facture. Le grand livre ne
#' commence qu'à la bascule vers Odoo : avant, rien.
achats_par_jour <- function(ecritures, mois) {
  if (is.null(ecritures) || !nrow(ecritures) || mois < BASCULE_ODOO) return(NULL)
  ecritures %>%
    filter(startsWith(as.character(COMPTE), "60"),
           floor_date(DATE, "month") == mois) %>%
    group_by(DATE) %>%
    summarise(ACHATS = sum(DEBIT - CREDIT, na.rm = TRUE), .groups = "drop")
}

#### L'année ####

#' Les situations de tous les mois entamés d'une année.
situation_annee <- function(annee, a_date, budget, ...) {
  mois <- sort(unique(budget$PERIODE[year(budget$PERIODE) == annee]))
  bind_rows(lapply(mois[mois <= a_date], function(m)
    situation_mois(as.Date(m), a_date, budget, ...)))
}

#' Le cumul d'un poste ou d'un solde, mois par mois : le budget de toute
#' l'année, le réel des mois entamés, puis le reste au budget.
cumul_annee <- function(situations, budget, annee, poste = "RESULTAT") {
  postes <- switch(poste,
                   RESULTAT = POSTES_BUDGET$POSTE,
                   MARGE = setdiff(POSTES_BUDGET$POSTE, "AMORTISSEMENT"),
                   poste)
  solde <- poste %in% names(SOLDES_BUDGET)
  budget %>%
    filter(year(PERIODE) == annee, POSTE %in% postes) %>%
    left_join(POSTES_BUDGET %>% select(POSTE, SENS), by = "POSTE") %>%
    group_by(PERIODE) %>%
    summarise(BUDGET = sum(if (solde) SENS * BUDGET else BUDGET),
              .groups = "drop") %>%
    left_join(situations %>% filter(POSTE == poste) %>%
                select(PERIODE, FINI, FINAL, STATUT), by = "PERIODE") %>%
    arrange(PERIODE) %>%
    mutate(CUMUL_BUDGET = cumsum(BUDGET),
           CUMUL_FINAL  = cumsum(coalesce(FINAL, BUDGET)),
           CUMUL_REEL   = if_else(FINI %in% TRUE, CUMUL_FINAL, NA_real_))
}

#### Rendus ####

# « 1 au 6 déc. », sans la locale du serveur.
label_jours <- function(du, au)
  paste0(mday(du), if_else(du == au, "", paste0(" au ", mday(au))), " ",
         vecteur_mois_court[month(du)])

#' La phrase du haut : où en est le mois, et à cause de quoi.
phrase_budget <- function(s) {
  r <- s %>% filter(POSTE == "RESULTAT")
  if (is.na(r$REEL)) return(NULL)
  p <- s %>% filter(POSTE %in% POSTES_BUDGET$POSTE, !is.na(GAIN), abs(GAIN) >= 100)
  cite <- function(d) paste0(tolower(substr(d$LIBELLE, 1, 1)),
                             substring(d$LIBELLE, 2), " (",
                             euro_signe(d$GAIN), ")", collapse = ", ")
  aide  <- p %>% filter(GAIN > 0) %>% arrange(desc(GAIN)) %>% head(2)
  pese  <- p %>% filter(GAIN < 0) %>% arrange(GAIN) %>% head(2)
  quand <- if (r$FINI) etiquette_periode(r$PERIODE)
           else paste0(etiquette_periode(r$PERIODE), ", au ",
                       format(r$FIN, "%d/%m"))
  paste0(
    quand, " : résultat ", if (r$STATUT == "Comptabilisé") "" else "estimé ",
    "à ", euro_exact(r$REEL), " pour ", euro_exact(r$BUDGET_DATE),
    " au budget, soit ", euro_signe(r$GAIN), ".",
    if (nrow(aide)) paste0(" Ce qui aide : ", cite(aide), "."),
    if (nrow(pese)) paste0(" Ce qui pèse : ", cite(pese), "."))
}

kpi_budget <- function(s) {
  coul <- couleur_budget(s)
  tuile <- function(p, icone) {
    i <- match(p, s$POSTE)
    kpi_tile(euro_exact(s$REEL[i]), s$LIBELLE[i], coul[i], icone,
             sous_titre = paste0("budget à date ", euro_exact(s$BUDGET_DATE[i]),
                                 " · ", euro_signe(s$ECART[i])))
  }
  div(class = "kpi-grid",
      tuile("CA", "euro-sign"), tuile("MATIERES", "wheat-awn"),
      tuile("REMUNERATION", "people-group"), tuile("GENERAUX", "file-invoice"),
      tuile("RESULTAT", "scale-balanced"))
}

pastille_statut <- function(statut)
  pastille(statut, case_when(statut == "Estimé"     ~ COUL_AMBRE,
                             statut == "Provisoire" ~ COUL_NEUTRE,
                             TRUE                   ~ COUL_VERT))

#' Le tableau du mois, un poste par ligne, dans l'ordre du compte de résultat.
table_budget_mois <- function(s) {
  coul <- couleur_budget(s)
  ca <- s[match("CA", s$POSTE), ]
  chiffre <- function(x, style = NULL) tags$td(class = "bud-num", style = style, x)
  ligne <- function(i) {
    l <- s[i, ]
    solde <- l$POSTE %in% names(SOLDES_BUDGET)
    tags$tr(
      class = if (solde) "bud-solde",
      tags$td(class = "bud-poste", l$LIBELLE),
      chiffre(euro_exact(l$BUDGET)),
      chiffre(euro_exact(l$BUDGET_DATE)),
      chiffre(tags$b(euro_exact(l$REEL))),
      chiffre(euro_signe(l$ECART),
              paste0("color:", coul[i], ";background:", coul[i], "1f;",
                     "font-weight:600;")),
      chiffre(format_pct(ratio_signe(l$BUDGET_DATE, ca$BUDGET_DATE))),
      chiffre(format_pct(ratio_signe(l$REEL, ca$REEL))),
      chiffre(euro_exact(l$FINAL)),
      tags$td(HTML(pastille_statut(l$STATUT)),
              if (nzchar(l$SOURCE))
                span(class = "text-muted ms-1", l$SOURCE)))
  }
  div(class = "bud-cadre", tags$table(
    class = "bud-table",
    tags$thead(tags$tr(
      tags$th("Poste"), tags$th("Budget du mois"), tags$th("Budget à date"),
      tags$th("Réel à date"), tags$th("Écart"), tags$th("% CA budget"),
      tags$th("% CA réel"), tags$th("Fin de mois"), tags$th(class = "bud-source", "Source"))),
    tags$tbody(lapply(seq_len(nrow(s)), ligne))))
}

# ratio_pct() pour un numérateur qui peut être négatif, sans arrondir.
ratio_signe <- function(num, den)
  ifelse(!is.na(den) & den > 0, 100 * num / den, NA_real_)

#' Du résultat budgété au résultat réel, en cascade : chaque marche est
#' l'effet d'un poste, vert s'il aide, rouge s'il pèse.
graph_ecarts_budget <- function(s) {
  r <- s %>% filter(POSTE == "RESULTAT")
  p <- s %>% filter(POSTE %in% POSTES_BUDGET$POSTE)
  if (is.na(r$REEL))
    return(plotly_empty(type = "scatter", mode = "markers") %>%
             layout(title = list(text = "Pas assez de données pour ce mois")))
  noms <- c("Résultat au budget", p$LIBELLE, "Résultat réel ou estimé")
  val  <- c(r$BUDGET_DATE, p$GAIN, r$REEL)
  plot_ly(
    type = "waterfall", orientation = "v",
    x = factor(noms, levels = noms), y = val,
    measure = c("absolute", rep("relative", nrow(p)), "total"),
    text = c(euro_exact(r$BUDGET_DATE), euro_signe(p$GAIN), euro_exact(r$REEL)),
    textposition = "outside", cliponaxis = FALSE,
    connector  = list(line = list(color = "#d3c0ac")),
    increasing = list(marker = list(color = COUL_VERT)),
    decreasing = list(marker = list(color = COUL_ROUGE)),
    totals     = list(marker = list(color = COUL_BRUN)),
    hovertemplate = "%{x}<br>%{text}<extra></extra>") %>%
    layout(xaxis = list(title = "", tickangle = -25),
           yaxis = list(title = "€", zeroline = TRUE, zerolinecolor = "#8d7b68"),
           margin = list(b = 90, t = 30), showlegend = FALSE,
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

#' Le tableau des semaines du mois.
table_budget_semaines <- function(w) {
  if (is.null(w) || !nrow(w)) return(NULL)
  paire <- function(reel, bud, sens) {
    if (is.na(reel))
      return(list(tags$td(class = "bud-num", "—"),
                  tags$td(class = "bud-num text-muted", euro_exact(bud))))
    g <- sens * (reel - bud)
    coul <- if (g >= -1) COUL_VERT
            else if (g >= -TOLERANCE_BUDGET * bud) COUL_AMBRE else COUL_ROUGE
    list(tags$td(class = "bud-num",
                 style = paste0("color:", coul, ";background:", coul, "1f;",
                                "font-weight:600;"), euro_exact(reel)),
         tags$td(class = "bud-num text-muted", euro_exact(bud)))
  }
  div(class = "bud-cadre", tags$table(
    class = "bud-table",
    tags$thead(tags$tr(
      tags$th("Semaine"), tags$th("CA"), tags$th("budget"),
      tags$th("Travail"), tags$th("budget"), tags$th("Travail / CA"),
      tags$th("Achats facturés"), tags$th("budget"))),
    tags$tbody(lapply(seq_len(nrow(w)), function(i) {
      l <- w[i, ]
      tags$tr(
        tags$td(class = "bud-poste", label_jours(l$DU, l$AU),
                if (l$ENTAMEE && !l$COMPLETE)
                  span(class = "text-muted", " (en cours)")),
        paire(l$CA, l$B_CA, 1), paire(l$TRAVAIL, l$B_TRAVAIL, -1),
        tags$td(class = "bud-num", format_pct(ratio_signe(l$TRAVAIL, l$CA))),
        # Une facture couvre souvent plusieurs semaines : pas de verdict.
        tags$td(class = "bud-num", euro_exact(l$ACHATS)),
        tags$td(class = "bud-num text-muted", euro_exact(l$B_ACHATS)))
    }))))
}

#' L'année d'un coup d'œil : un mois par ligne, l'effet de chaque poste sur le
#' résultat. Le mois en cours est compté à date.
table_budget_annee <- function(situations) {
  if (!nrow(situations)) return(NULL)
  cles <- c(POSTES_BUDGET$POSTE, "RESULTAT")
  noms <- c(POSTES_BUDGET$LIBELLE, "Résultat")
  situations <- situations %>%
    group_by(PERIODE) %>%
    group_modify(~ mutate(.x, COUL = couleur_budget(.x))) %>%
    ungroup()
  cellule <- function(v, coul, titre = NULL, estime = FALSE)
    tags$td(class = "bud-num", title = titre,
            style = paste0("color:", coul, ";background:", coul, "1f;",
                           if (estime) "font-style:italic;"),
            euro_signe(v))
  lignes <- lapply(rev(sort(unique(situations$PERIODE))), function(m) {
    d <- situations %>% filter(PERIODE == m)
    tags$tr(
      tags$td(class = "bud-poste", etiquette_periode(as.Date(m)),
              if (!d$FINI[1]) span(class = "text-muted", " (en cours)")),
      lapply(cles, function(p) {
        l <- d[match(p, d$POSTE), ]
        cellule(l$GAIN, l$COUL,
                paste0(l$LIBELLE, " : ", euro_exact(l$REEL), " pour ",
                       euro_exact(l$BUDGET_DATE), " au budget (",
                       tolower(l$STATUT), ")"),
                l$STATUT == "Estimé")
      }))
  })
  tot <- situations %>% group_by(POSTE) %>%
    summarise(GAIN = sum(GAIN), .groups = "drop")
  div(class = "bud-cadre", tags$table(
    class = "bud-table",
    tags$thead(tags$tr(tags$th("Mois"), lapply(noms, tags$th))),
    tags$tbody(
      lignes,
      tags$tr(class = "bud-solde", tags$td(class = "bud-poste", "Cumul"),
              lapply(cles, function(p) {
                g <- tot$GAIN[match(p, tot$POSTE)]
                tags$td(class = "bud-num", euro_signe(g))
              })))))
}

graph_cumul_budget <- function(cumul, libelle) {
  if (is.null(cumul) || !nrow(cumul))
    return(plotly_empty(type = "scatter", mode = "markers") %>%
             layout(title = list(text = "Pas de budget pour cette année")))
  mois <- factor(etiquette_periode(cumul$PERIODE),
                 levels = etiquette_periode(cumul$PERIODE))
  # L'atterrissage part du dernier mois fini, pour prolonger la courbe.
  n_fini <- sum(!is.na(cumul$CUMUL_REEL))
  suite <- if_else(seq_len(nrow(cumul)) >= n_fini, cumul$CUMUL_FINAL, NA_real_)
  bulle <- function(nom, v) paste0(mois, "<br>", nom, " : ", euro_exact(v),
                                   "<extra></extra>")
  g <- plot_ly() %>%
    add_trace(x = mois, y = cumul$CUMUL_BUDGET, type = "scatter", mode = "lines",
              name = "Budget", line = list(color = COUL_NEUTRE, width = 2,
                                           dash = "dot"),
              hovertemplate = bulle("Budget", cumul$CUMUL_BUDGET))
  if (n_fini < nrow(cumul))
    g <- g %>% add_trace(
      x = mois, y = suite, type = "scatter", mode = "lines", name = "Atterrissage",
      line = list(color = COUL_AMBRE, width = 2, dash = "dash"),
      hovertemplate = bulle("Atterrissage", suite))
  if (n_fini > 0)
    g <- g %>% add_trace(
      x = mois, y = cumul$CUMUL_REEL, type = "scatter", mode = "lines+markers",
      name = "Réel ou estimé", line = list(color = COUL_BRUN, width = 3),
      marker = list(color = COUL_BRUN, size = 7),
      hovertemplate = bulle("Réel", cumul$CUMUL_REEL))
  g %>% layout(
    xaxis = list(title = ""),
    yaxis = list(title = paste(libelle, "cumulé (€)"), zeroline = TRUE,
                 zerolinecolor = "#8d7b68"),
    legend = list(orientation = "h", y = -0.2), margin = list(b = 60),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

#' Les tuiles de l'année : l'atterrissage face au budget annuel.
kpi_budget_annee <- function(situations, budget, annee) {
  d_ca <- cumul_annee(situations, budget, annee, "CA")
  ca <- c(tail(d_ca$CUMUL_FINAL, 1), tail(d_ca$CUMUL_BUDGET, 1))
  tuile <- function(p, lib, sens, icone) {
    d <- cumul_annee(situations, budget, annee, p)
    v <- tail(d$CUMUL_FINAL, 1); b <- tail(d$CUMUL_BUDGET, 1)
    # Les matières sont jugées à CA égal, comme au mois.
    attendu <- if (p == "MATIERES") b * ca[1] / ca[2] else b
    g <- sens * (v - attendu)
    tol <- if (p == "RESULTAT") 0.02 * ca[2]
           else TOLERANCE_BUDGET * abs(attendu)
    coul <- if (is.na(g)) COUL_NEUTRE else if (g >= -1) COUL_VERT
            else if (g >= -tol) COUL_AMBRE else COUL_ROUGE
    kpi_tile(euro_exact(v), lib, coul, icone,
             sous_titre = paste0("budget ", euro_exact(b), " · ",
                                 euro_signe(v - b)))
  }
  div(class = "kpi-grid",
      tuile("CA", "Chiffre d'affaires", 1, "euro-sign"),
      tuile("MATIERES", "Matières premières", -1, "wheat-awn"),
      tuile("REMUNERATION", "Rémunérations", -1, "people-group"),
      tuile("GENERAUX", "Frais généraux", -1, "file-invoice"),
      tuile("RESULTAT", "Résultat avant impôts", 1, "scale-balanced"))
}
