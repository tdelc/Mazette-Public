# Volet « Budget → L'année prochaine » : préparer le budget d'une année à
# partir de ce qu'a donné la précédente.
#
#   1. LA BASE   chaque poste, mois par mois : la comptabilité quand elle est
#                là, sinon l'estimation du volet Budget, sinon (mois pas
#                encore commencé) le budget.
#   2. LA HAUSSE un pourcentage par poste, et un montant en plus ou en moins.
#   3. LES MOIS  le total de l'année est réparti sur douze mois.
#
# Rien n'est écrit nulle part : le résultat s'exporte au format des onglets
# « IMPORT OBJECTIFS » (cf. export_budget_suivant()).

#### Les réglages ####

# La hausse proposée au départ, en %, pour les postes qui suivent les prix.
INFLATION_DEFAUT <- 3
POSTES_INFLATION <- c("CA", "MATIERES", "REMUNERATION", "GENERAUX")

# Les façons de répartir une année sur ses mois. Le CA a toujours la sienne :
# les mois de la base, corrigés du calendrier.
DECOUPAGES <- c("Suit le CA" = "ca", "Douze parts égales" = "egal",
                "Comme l'année de base" = "base")

ARRONDIS_BUDGET <- c("à 10 €" = 10, "à 100 €" = 100, "à 500 €" = 500)

#' Les réglages de départ, une ligne par poste. AJOUT est en euros par an.
reglages_defaut <- function() {
  POSTES_BUDGET %>%
    transmute(POSTE,
              HAUSSE = if_else(POSTE %in% POSTES_INFLATION, INFLATION_DEFAUT, 0),
              AJOUT  = 0,
              DECOUPAGE = if_else(POSTE %in% c("CA", "MATIERES"), "ca", "egal"))
}

#### La base ####

#' Le montant de chaque poste, pour les douze mois de l'année de base.
#' @param situations sortie de situation_annee() pour cette année.
#' @return PERIODE, POSTE, BASE, STATUT ("Budget" pour un mois pas encore
#'   commencé) ; NULL sans budget pour l'année.
base_budget <- function(situations, budget, annee) {
  b <- budget %>%
    filter(year(PERIODE) == annee, POSTE %in% POSTES_BUDGET$POSTE)
  if (!nrow(b)) return(NULL)
  if (!nrow(situations))
    return(b %>% transmute(PERIODE, POSTE, BASE = BUDGET, STATUT = "Budget"))
  b %>%
    left_join(situations %>% select(PERIODE, POSTE, FINAL, STATUT, FINI),
              by = c("PERIODE", "POSTE")) %>%
    # Un poste sans rien pour l'estimer retombe aussi sur son budget. Le CA
    # d'un mois en cours est une fin de mois attendue, pas un relevé.
    transmute(PERIODE, POSTE, BASE = coalesce(FINAL, BUDGET),
              STATUT = case_when(is.na(FINAL) ~ "Budget",
                                 !FINI ~ "Estimé",
                                 TRUE ~ STATUT))
}

#' Ce dont la base est faite, en une phrase.
phrase_base <- function(base) {
  annee <- year(base$PERIODE[1])
  rang <- c("Comptabilisé", "Caisse", "Provisoire", "Estimé", "Budget")
  m <- base %>%
    group_by(PERIODE) %>%
    summarise(PIRE = rang[max(match(STATUT, rang))], .groups = "drop")
  cite <- function(st, suite, pluriel) {
    p <- m$PERIODE[m$PIRE == st]
    if (length(p))
      paste0(paste(vecteur_mois_court[month(p)], collapse = ", "), " ",
             if (length(p) > 1) pluriel else suite)
  }
  sur <- sum(m$PIRE %in% c("Comptabilisé", "Caisse"))
  detail <- c(cite("Provisoire", "encore provisoire", "encore provisoires"),
              cite("Estimé", "estimé en partie", "estimés en partie"),
              cite("Budget", "repris du budget", "repris du budget"))
  paste0("Base ", annee, " : ", sur, " mois comptabilisé", if (sur > 1) "s",
         if (length(detail)) paste0(" ; ", paste(detail, collapse = " ; ")), ".")
}

#### Le calendrier et les moments pleins ####

#' De combien le CA de chaque mois change par le seul calendrier : un mois qui
#' gagne un samedi et perd un mardi pèse plus. Les jours fériés et les
#' fermetures ne sont pas corrigés.
#' @return douze coefficients, 1 si rien ne permet de les mesurer.
effet_calendrier <- function(ca_jour, annee_base, annee_cible) {
  j <- ca_jour %>% filter(year(DATE) == annee_base)
  if (!nrow(j)) return(rep(1, 12))
  poids <- vapply(1:7, function(k) {
    x <- j$CA[wday(j$DATE, week_start = 1) == k]
    if (length(x)) mean(x, na.rm = TRUE) else 0
  }, 0)
  pese <- function(annee) vapply(1:12, function(m) {
    d <- as.Date(sprintf("%d-%02d-01", annee, m))
    sum(poids[wday(seq(d, ceiling_date(d, "month") - 1, by = "day"),
                   week_start = 1)])
  }, 0)
  k <- pese(annee_cible) / pese(annee_base)
  ifelse(is.finite(k), k, 1)
}

#' La part du CA de chaque mois où il reste de la place : tout, sauf le samedi
#' et le dimanche midi, où la salle est pleine et ne gagne que les prix.
#' @param kpi DATE, Jour et Soir (DB_KPI_SIMPLE).
part_avec_place <- function(kpi, annee) {
  j <- kpi %>%
    filter(year(DATE) == annee) %>%
    transmute(MOIS = month(DATE), TOT = replace_na(Jour, 0) + replace_na(Soir, 0),
              PLEIN = if_else(wday(DATE, week_start = 1) >= 6,
                              replace_na(Jour, 0), 0))
  if (!nrow(j) || sum(j$TOT) <= 0) return(rep(1, 12))
  # Un mois sans ventes prend la part de l'année.
  part <- function(d) if (sum(d$TOT) > 0) 1 - sum(d$PLEIN) / sum(d$TOT)
                      else 1 - sum(j$PLEIN) / sum(j$TOT)
  vapply(1:12, function(m) part(j[j$MOIS == m, ]), 0)
}

#### Le budget ####

#' Arrondit douze montants sans déplacer leur somme de plus d'un demi-pas :
#' l'arrondi d'un mois est rattrapé par le suivant.
arrondit_mois <- function(x, pas) diff(c(0, round(cumsum(x) / pas) * pas))

#' Le budget de l'année suivante, douze mois par poste.
#'
#' CA        base × calendrier × (1 + prix) × (1 + clients, là où il reste de
#'           la place), plus l'ajout réparti au prorata
#' matières  base × volume vendu × (1 + hausse des prix d'achat), plus l'ajout.
#'           Le volume est le CA du budget, ramené aux prix de la base : une
#'           hausse de la carte n'augmente pas les achats, un client de plus si.
#' autres    base × (1 + hausse), plus l'ajout
#'
#' @param base sortie de base_budget().
#' @param reglages POSTE, HAUSSE (%), AJOUT (€ par an), DECOUPAGE.
#' @param clients hausse de la fréquentation, en %.
#' @param calendrier,place sorties de effet_calendrier() et part_avec_place().
#' @return PERIODE, POSTE, BUDGET, comme DB_BUDGET.
budget_suivant <- function(base, reglages, clients = 0, calendrier = rep(1, 12),
                           place = rep(1, 12), arrondi = 100) {
  annee <- year(base$PERIODE[1]) + 1
  mois  <- as.Date(sprintf("%d-%02d-01", annee, 1:12))
  serie <- function(p) {
    b <- base[base$POSTE == p, ]
    replace_na(b$BASE[match(1:12, month(b$PERIODE))], 0)
  }
  # Une case vidée à la main vaut zéro.
  regle <- function(p, col) replace_na(reglages[[col]][match(p, reglages$POSTE)], 0)
  repartit <- function(total, poids) {
    if (sum(poids) <= 0 || any(poids < 0)) poids <- rep(1, 12)
    total * poids / sum(poids)
  }

  prix <- 1 + regle("CA", "HAUSSE") / 100
  ca0  <- serie("CA")
  ca   <- ca0 * calendrier * prix * (1 + replace_na(clients, 0) / 100 * place)
  ca   <- ca + repartit(regle("CA", "AJOUT"), ca)
  volume <- if (sum(ca0) > 0 && prix > 0) sum(ca) / prix / sum(ca0) else 1

  bind_rows(lapply(POSTES_BUDGET$POSTE, function(p) {
    x <- if (p == "CA") ca else {
      b <- serie(p)
      total <- sum(b) * (1 + regle(p, "HAUSSE") / 100) *
        (if (p == "MATIERES") volume else 1) + regle(p, "AJOUT")
      repartit(total, switch(reglages$DECOUPAGE[match(p, reglages$POSTE)],
                             ca = ca, base = b, rep(1, 12)))
    }
    tibble(PERIODE = mois, POSTE = p, BUDGET = arrondit_mois(x, arrondi))
  }))
}

#' L'année de base et le budget, poste par poste puis par solde.
#' EFFET est l'effet sur le résultat (positif = favorable).
compare_annees <- function(base, suivant, budget_base = NULL) {
  total <- function(d, col) {
    v <- vapply(POSTES_BUDGET$POSTE, function(p) sum(d[[col]][d$POSTE == p]), 0)
    s <- POSTES_BUDGET$SENS * v
    c(v, MARGE = sum(s[POSTES_BUDGET$POSTE != "AMORTISSEMENT"]), RESULTAT = sum(s))
  }
  cles <- c(POSTES_BUDGET$POSTE, names(SOLDES_BUDGET))
  tibble(POSTE = cles,
         LIBELLE = c(POSTES_BUDGET$LIBELLE, unname(SOLDES_BUDGET)),
         SENS = c(POSTES_BUDGET$SENS, 1, 1),
         BASE = unname(total(base, "BASE")[cles]),
         BUDGET = unname(total(suivant, "BUDGET")[cles]),
         BUDGET_BASE = if (is.null(budget_base)) NA_real_
                       else unname(total(budget_base, "BUDGET")[cles])) %>%
    mutate(ECART = BUDGET - BASE, EFFET = SENS * ECART)
}

#' Le CA qui met le résultat à zéro, les matières gardant leur part du CA.
#' NA si les matières coûtent plus que ce qu'elles rapportent.
ca_equilibre <- function(comparaison) {
  v <- function(p) comparaison$BUDGET[comparaison$POSTE == p]
  marge <- 1 - v("MATIERES") / v("CA")
  if (!is.finite(marge) || marge <= 0) return(NA_real_)
  v("CA") - v("RESULTAT") / marge
}

#### L'export ####

#' La part du CA de chaque taux de TVA (6, 12, 21 %), selon les comptes de
#' vente de l'année de base. Moitié 12 %, moitié 21 % quand la comptabilité ne
#' les distingue pas, comme dans les budgets du classeur.
parts_tva <- function(db_compta, annee) {
  comptes <- c(`6` = "700200", `12` = "700300", `21` = "700400")
  defaut  <- c(`6` = 0, `12` = 0.5, `21` = 0.5)
  if (is.null(db_compta) || !nrow(db_compta)) return(defaut)
  d <- db_compta %>% filter(ANNEE == annee)
  # Ventes sur place des deux taux présentes, sinon le partage n'a pas de sens.
  v <- vapply(comptes, function(k)
    max(sum(d$VALEUR[startsWith(as.character(d$COMPTE), k)], na.rm = TRUE), 0), 0)
  if (v[["12"]] <= 0 || v[["21"]] <= 0) defaut else v / sum(v)
}

#' Le budget dans la forme d'un onglet « IMPORT OBJECTIFS » : ce que lisent
#' lit_budget() et transmute_objectifs(). Les libellés des ventes, les numéros
#' de compte, la colonne vide avant le total et l'absence de ligne vide
#' comptent : l'import s'y repère.
export_budget_suivant <- function(suivant, parts = parts_tva(NULL)) {
  mois <- sort(unique(suivant$PERIODE))
  v <- function(p) {
    d <- suivant[suivant$POSTE == p, ]
    d$BUDGET[match(mois, d$PERIODE)]
  }
  ca <- v("CA")
  # Le 21 % prend le reste : les trois taux font exactement le CA.
  tva6 <- round(ca * parts[["6"]]); tva12 <- round(ca * parts[["12"]])
  marge  <- ca - v("MATIERES")
  ebitda <- marge - v("REMUNERATION") + v("AUTRES") - v("GENERAUX")
  resultat <- ebitda - v("AMORTISSEMENT") - v("TAXES") - v("FINANCIER")

  lignes <- list(
    list("70", "Chiffres d'affaires", ca),
    list("", "Ventes nourriture à emporter 6%", tva6),
    list("", "Ventes nourriture sur place 12%", tva12),
    list("", "Ventes boissons sur place 21%", ca - tva6 - tva12),
    list("60", "Matières premières", v("MATIERES")),
    list("", "Marge brute", marge),
    list("62", "Travail", v("REMUNERATION")),
    list("", "Marge Principale", marge - v("REMUNERATION")),
    list("74", "Subsides", v("AUTRES")),
    list("61", "Frais généraux", v("GENERAUX")),
    list("", "EBITDA", ebitda),
    list("63", "Amortissements", v("AMORTISSEMENT")),
    list("64", "Taxes et accises", v("TAXES")),
    list("65", "Charges financières", v("FINANCIER")),
    list("", "Résultat avant impôt", resultat))
  entier <- function(x) format(round(x), scientific = FALSE, trim = TRUE)
  m <- do.call(rbind, lapply(lignes, function(l)
    c(l[[1]], l[[2]], entier(l[[3]]), "", entier(sum(l[[3]])))))
  # Des dates AAAA-MM-JJ : la seule forme qu'un tableur lit pareil partout.
  colnames(m) <- c("", "BUDGET", format(mois, "%Y-%m-%d"), "",
                   as.character(year(mois[1])))
  m
}

nom_onglet_objectifs <- function(annee) paste("IMPORT OBJECTIFS", annee)

ecrit_export_budget <- function(m, fichier)
  utils::write.table(m, fichier, sep = ";", row.names = FALSE, quote = TRUE,
                     qmethod = "double", fileEncoding = "UTF-8")

#### Rendus ####

phrase_budget_suivant <- function(cp, annee) {
  r <- cp[cp$POSTE == "RESULTAT", ]
  ca <- cp$BUDGET[cp$POSTE == "CA"]
  eq <- ca_equilibre(cp)
  paste0("Budget ", annee, " : résultat de ", euro_exact(r$BUDGET), " pour ",
         euro_exact(r$BASE), " en ", annee - 1, ".",
         if (!is.na(eq)) paste0(
           " Le résultat est à zéro avec ", euro_exact(eq), " de CA, soit ",
           euro_signe(eq - ca), " par rapport au budget."))
}

kpi_budget_suivant <- function(cp, annee) {
  tuile <- function(p, icone) {
    l <- cp[cp$POSTE == p, ]
    # Un budget n'a pas de verdict ; seul le signe du résultat en est un.
    coul <- if (p != "RESULTAT") COUL_BRUN
            else if (l$BUDGET >= 0) COUL_VERT else COUL_ROUGE
    kpi_tile(euro_exact(l$BUDGET), l$LIBELLE, coul, icone,
             sous_titre = paste0(annee - 1, " : ", euro_exact(l$BASE), " · ",
                                 euro_signe(l$ECART)))
  }
  div(class = "kpi-grid",
      tuile("CA", "euro-sign"), tuile("MATIERES", "wheat-awn"),
      tuile("REMUNERATION", "people-group"), tuile("GENERAUX", "file-invoice"),
      tuile("RESULTAT", "scale-balanced"))
}

#' Le budget mois par mois : un poste par ligne, douze colonnes et le total.
table_budget_suivant <- function(suivant) {
  mois <- sort(unique(suivant$PERIODE))
  v <- function(p) {
    d <- suivant[suivant$POSTE == p, ]
    d$BUDGET[match(mois, d$PERIODE)]
  }
  charges <- lapply(setNames(nm = POSTES_BUDGET$POSTE), v)
  solde <- function(postes) Reduce(`+`, lapply(postes, function(p)
    POSTES_BUDGET$SENS[POSTES_BUDGET$POSTE == p] * charges[[p]]))
  ligne <- function(lib, x, classe = NULL) tags$tr(
    class = classe, tags$td(class = "bud-poste", lib),
    lapply(x, function(y) tags$td(
      class = "bud-num",
      style = if (!is.null(classe) && y < 0) paste0("color:", COUL_ROUGE, ";"),
      euro_exact(y))),
    tags$td(class = "bud-num", tags$b(euro_exact(sum(x)))))
  div(class = "bud-cadre", tags$table(
    class = "bud-table",
    tags$thead(tags$tr(tags$th("Poste"),
                       lapply(vecteur_mois_court[month(mois)], tags$th),
                       tags$th("Année"))),
    tags$tbody(
      Map(function(p, lib) ligne(lib, charges[[p]]),
          POSTES_BUDGET$POSTE, POSTES_BUDGET$LIBELLE) %>% unname(),
      ligne(SOLDES_BUDGET[["MARGE"]],
            solde(setdiff(POSTES_BUDGET$POSTE, "AMORTISSEMENT")), "bud-solde"),
      ligne(SOLDES_BUDGET[["RESULTAT"]], solde(POSTES_BUDGET$POSTE),
            "bud-solde"))))
}

#' Le CA de chaque mois, base et budget, et le résultat budgété.
graph_budget_suivant <- function(base, suivant) {
  annee <- year(suivant$PERIODE[1])
  par_mois <- function(d, col) {
    x <- d %>% left_join(POSTES_BUDGET %>% select(POSTE, SENS), by = "POSTE") %>%
      group_by(M = month(PERIODE)) %>%
      summarise(CA = sum(.data[[col]][POSTE == "CA"]),
                RES = sum(SENS * .data[[col]]), .groups = "drop") %>%
      arrange(M)
  }
  b <- par_mois(base, "BASE"); s <- par_mois(suivant, "BUDGET")
  noms <- factor(vecteur_mois_court[1:12], levels = vecteur_mois_court[1:12])
  bulle <- function(quoi, v) paste0(quoi, "<br>%{x} : ", euro_exact(v),
                                    "<extra></extra>")
  plot_ly() %>%
    add_bars(x = noms[b$M], y = b$CA, name = paste("CA", annee - 1),
             marker = list(color = COUL_MATIERE),
             hovertemplate = bulle(paste("CA", annee - 1), b$CA)) %>%
    add_bars(x = noms[s$M], y = s$CA, name = paste("CA budget", annee),
             marker = list(color = COUL_BRUN),
             hovertemplate = bulle(paste("CA budget", annee), s$CA)) %>%
    add_trace(x = noms[s$M], y = s$RES, type = "scatter", mode = "lines+markers",
              name = paste("Résultat budget", annee),
              line = list(color = COUL_AMBRE, width = 3),
              marker = list(color = COUL_AMBRE, size = 7),
              hovertemplate = bulle(paste("Résultat budget", annee), s$RES)) %>%
    layout(barmode = "group", xaxis = list(title = ""),
           yaxis = list(title = "€", zeroline = TRUE, zerolinecolor = "#8d7b68"),
           legend = list(orientation = "h", y = -0.15), margin = list(b = 50),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}
