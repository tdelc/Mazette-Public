# Volet « Autres plats » : la nourriture hors focaccias et hors pizzas (soupe,
# planche, tartinades, brunch, desserts...).
#
# Cette carte bouge peu : chaque produit a donc une habitude, qu'on mesure sur
# les AUTRES_SEMAINES dernières semaines. Tout le volet s'y réfère :
#   - la semaine type : ce qui part un mardi, un samedi, et ce qu'il faut
#     prévoir pour couvrir les bons jours ;
#   - la semaine choisie face à l'habitude : ce qui sort de l'ordinaire.
#
# Trois règles de comptage, partagées par toutes les fonctions :
#   - un jour ouvert sans vente d'un produit à la carte compte pour zéro ; un
#     jour de fermeture ne compte pas ;
#   - une semaine entière sans une seule vente veut dire « pas à la carte »
#     (rupture, saison) et ne tire pas l'habitude vers le bas ;
#   - sous AUTRES_MIN_SEMAINES semaines de vente, on ne parle pas d'habitude.

AUTRES_SEMAINES     <- 8L
AUTRES_MIN_SEMAINES <- 4L
# Part des jours que « à prévoir » doit couvrir : quatre sur cinq.
AUTRES_COUVERTURE   <- 0.8

# Ce qui passe par les catégories Salé et Sucré sans être un plat de la carte :
# montants libres (« Divers nourriture » : traiteur, privatisations), repas du
# personnel, consignes, farine, remises, et suppléments vendus seuls (« + ... »).
MOTIF_HORS_CARTE <- "^divers|^repas perso|^consigne|^farine|discount|% sur produit|^\\+"

# Le nom d'un plat sans ses options : « Soupe & croûtons + Option soupe:
# + FROMAGE » est une soupe.
nom_plat <- function(x) {
  x %>%
    str_replace_all("&amp[;,]", "&") %>%
    str_remove("\\s\\+\\s.*$") %>%
    str_squish()
}

# Les lignes de nourriture, focaccias et pizzas comprises. La catégorie se lit
# sur son début : la majuscule de « é » dépend de la locale du serveur.
lignes_nourriture <- function(db_produits) {
  db_produits %>%
    mutate(CAT = toupper(replace_na(as.character(CATEGORIE), "")),
           FAMILLE = case_when(startsWith(CAT, "SAL")  ~ "Salé",
                               startsWith(CAT, "SUCR") ~ "Sucré")) %>%
    # Un prix nul est une option de caisse (« choix boissons brunch »).
    filter(!is.na(FAMILLE), QUANTITE > 0, PRIX > 0) %>%
    select(DATE, PRODUIT_FULL, FAMILLE, QUANTITE, CA_HTVA, CA_TVAC)
}

# Les autres plats : une ligne par jour et par plat, options regroupées.
autres_plats <- function(db_produits) {
  lignes_nourriture(db_produits) %>%
    mutate(LIB = tolower(PRODUIT_FULL)) %>%
    filter(!str_detect(LIB, "focaccia"), !est_pizza(PRODUIT_FULL),
           !str_detect(LIB, MOTIF_HORS_CARTE)) %>%
    group_by(DATE, PRODUIT = nom_plat(PRODUIT_FULL), FAMILLE) %>%
    summarise(across(c(QUANTITE, CA_HTVA, CA_TVAC), ~sum(., na.rm = TRUE)),
              .groups = "drop") %>%
    mutate(SEMAINE = floor_date(DATE, "week", week_start = 1))
}

# Les jours de service : ceux où la caisse a vendu quelque chose, hors jour de
# fermeture. Une ouverture exceptionnelle le lundi (une fête, une commande) ne
# dit rien d'un lundi ordinaire ; ses ventes restent dans le total de semaine.
jours_de_vente <- function(db_produits) {
  db_produits %>%
    filter(CA_TVAC > 0, !jour_ferme(DATE)) %>%
    distinct(DATE) %>%
    arrange(DATE) %>%
    mutate(SEMAINE = floor_date(DATE, "week", week_start = 1),
           JOUR = as.integer(wday(DATE, week_start = 1)))
}

# Les n dernières semaines ouvertes jusqu'à `semaine`, comprise ou non.
semaines_reference <- function(jours, semaine, n = AUTRES_SEMAINES,
                               comprise = FALSE) {
  s <- sort(unique(jours$SEMAINE))
  s <- if (comprise) s[s <= semaine] else s[s < semaine]
  tail(s, n)
}

##### L'habitude de chaque plat #####

# Par plat : la semaine médiane, la plus faible et la plus forte, et l'écart
# courant à la médiane (la régularité). NA sous AUTRES_MIN_SEMAINES semaines.
habitude_plats <- function(plats, semaines) {
  plats %>%
    filter(SEMAINE %in% semaines) %>%
    group_by(PRODUIT, SEMAINE) %>%
    summarise(Q = sum(QUANTITE), .groups = "drop") %>%
    group_by(PRODUIT) %>%
    summarise(N_SEMAINES = n(), HABITUDE = median(Q), MINI = min(Q),
              MAXI = max(Q),
              ECART = round(100 * median(abs(Q - median(Q))) / median(Q)),
              .groups = "drop") %>%
    mutate(across(c(HABITUDE, MINI, MAXI, ECART),
                  ~ifelse(N_SEMAINES < AUTRES_MIN_SEMAINES, NA_real_, .)))
}

# La régularité en mots, selon l'écart courant à la semaine médiane. Sous
# cinq portions par semaine, une vente de plus ou de moins fait tout l'écart.
libelle_regularite <- function(ecart, habitude) {
  case_when(is.na(ecart)  ~ "—",
            habitude < 5  ~ "Petit volume",
            ecart <= 15   ~ paste0("Très régulier (± ", ecart, " %)"),
            ecart <= 30   ~ paste0("Régulier (± ", ecart, " %)"),
            TRUE          ~ paste0("Variable (± ", ecart, " %)"))
}

# La semaine choisie, plat par plat, face à S-1 et à l'habitude des semaines
# d'avant. Un plat absent cette semaine mais habituel reste dans la liste.
semaine_autres_plats <- function(plats, jours, semaine, unite_tva = "HTVA") {
  semaine <- as.Date(semaine)
  col <- paste0("CA_", unite_tva)
  ref <- semaines_reference(jours, semaine)

  resume <- function(d) d %>%
    group_by(PRODUIT, FAMILLE) %>%
    summarise(Q = sum(QUANTITE), CA = sum(.data[[col]]),
              JOURS = n_distinct(DATE), .groups = "drop")
  act  <- resume(filter(plats, SEMAINE == semaine))
  prec <- resume(filter(plats, SEMAINE == semaine - 7)) %>%
    select(PRODUIT, FAMILLE, Q_M1 = Q, CA_M1 = CA)
  # Encore vendu dans les deux dernières semaines ouvertes : à la carte.
  recents <- plats %>%
    filter(SEMAINE %in% c(tail(ref, 2), semaine)) %>%
    distinct(PRODUIT, FAMILLE)
  premieres <- plats %>% group_by(PRODUIT) %>%
    summarise(PREMIERE = min(SEMAINE), .groups = "drop")

  recents %>%
    left_join(act,  by = c("PRODUIT", "FAMILLE")) %>%
    left_join(prec, by = c("PRODUIT", "FAMILLE")) %>%
    left_join(habitude_plats(plats, ref), by = "PRODUIT") %>%
    left_join(premieres, by = "PRODUIT") %>%
    mutate(across(c(Q, CA, JOURS, Q_M1, CA_M1), ~replace_na(., 0)),
           # Nouveau : premier passage en caisse il y a moins de quatre
           # semaines, sauf si c'est l'historique lui-même qui commence là.
           NOUVEAU = PREMIERE > semaine - 7 * AUTRES_MIN_SEMAINES &
             PREMIERE > min(jours$SEMAINE),
           ETAT = case_when(NOUVEAU          ~ "Nouveau",
                            is.na(HABITUDE)  ~ "Peu de recul",
                            Q == 0           ~ "Pas vendu",
                            Q > MAXI         ~ "Au-dessus",
                            Q < MINI         ~ "En dessous",
                            TRUE             ~ "Comme d'habitude")) %>%
    arrange(desc(Q), PRODUIT)
}

##### La semaine type #####

# Par plat et jour de la semaine : la vente médiane, et la quantité qui aurait
# suffi quatre jours sur cinq. Sur les dernières semaines, celle choisie
# comprise ; un jour vu moins de AUTRES_MIN_SEMAINES fois est laissé vide.
semaine_type <- function(plats, jours, semaine) {
  sems <- semaines_reference(jours, as.Date(semaine), comprise = TRUE)
  a_la_carte <- plats %>%
    filter(SEMAINE %in% tail(sems, 2)) %>%
    distinct(PRODUIT)

  plats %>%
    filter(SEMAINE %in% sems) %>%
    semi_join(a_la_carte, by = "PRODUIT") %>%
    distinct(PRODUIT, FAMILLE, SEMAINE) %>%
    inner_join(jours, by = "SEMAINE", relationship = "many-to-many") %>%
    left_join(plats %>% select(PRODUIT, FAMILLE, DATE, QUANTITE),
              by = c("PRODUIT", "FAMILLE", "DATE")) %>%
    mutate(QUANTITE = replace_na(QUANTITE, 0)) %>%
    group_by(PRODUIT, FAMILLE, JOUR) %>%
    filter(n() >= AUTRES_MIN_SEMAINES) %>%
    summarise(TYPIQUE = floor(median(QUANTITE) + 0.5),
              PREVOIR = ceiling(quantile(QUANTITE, AUTRES_COUVERTURE,
                                         names = FALSE)),
              TOTAL = mean(QUANTITE), .groups = "drop") %>%
    group_by(PRODUIT) %>%
    mutate(TOTAL = sum(TOTAL)) %>%
    ungroup() %>%
    arrange(desc(TOTAL), PRODUIT, JOUR)
}

# Le tableau : un plat par ligne, un jour par colonne, teinté selon le poids
# du jour dans la semaine du plat.
tableau_semaine_type <- function(type, n = 20) {
  if (is.null(type) || nrow(type) == 0)
    return(div(class = "text-muted small",
               "Pas encore assez de semaines pour dégager une habitude."))

  colonnes <- sort(unique(type$JOUR))
  produits <- head(unique(type$PRODUIT), n)

  cellule <- function(d, maxi) {
    if (nrow(d) == 0 || d$PREVOIR[1] == 0)
      return(tags$td(class = "rs-vide", "—"))
    bas <- d$TYPIQUE[1]; haut <- d$PREVOIR[1]
    # De 0 à ~45 % d'opacité, en hexadécimal.
    alpha <- sprintf("%02x", as.integer(round(115 * haut / maxi)))
    tags$td(style = paste0("background:", COUL_AMBRE, alpha, ";"),
            title = paste0(d$PRODUIT[1], ", ", vecteur_jours[d$JOUR[1]],
                           " : ", bas, " en général, prévoir ", haut),
            if (bas == haut) haut else paste0(bas, " à ", haut))
  }

  tags$table(
    class = "rs-table",
    tags$thead(tags$tr(tags$th(class = "rs-sem", "Plat"),
                       lapply(colonnes, function(j) tags$th(vecteur_jours[j])))),
    tags$tbody(lapply(produits, function(p) {
      d <- type[type$PRODUIT == p, ]
      tags$tr(tags$td(class = "rs-sem", tronque_nom(p, 34)),
              lapply(colonnes, function(j)
                cellule(d[d$JOUR == j, ], max(d$PREVOIR, 1))))
    }))
  )
}

##### Tuiles, graphes et table #####

# Part (en %) des autres plats dans toute la nourriture d'une semaine.
part_nourriture <- function(nourriture, ca, semaine, unite_tva = "HTVA") {
  total <- nourriture %>%
    filter(DATE >= semaine, DATE <= semaine + 6) %>%
    pull(paste0("CA_", unite_tva)) %>% sum(na.rm = TRUE)
  if (total > 0) 100 * ca / total else NA_real_
}

kpi_autres_plats_tiles <- function(sem, jours, nourriture, semaine,
                                   unite_tva = "HTVA") {
  q  <- sum(sem$Q);  q_m1  <- sum(sem$Q_M1)
  ca <- sum(sem$CA); ca_m1 <- sum(sem$CA_M1)
  n_jours <- sum(jours$SEMAINE == semaine)
  haut <- sum(sem$ETAT == "Au-dessus"); bas <- sum(sem$ETAT == "En dessous")
  absents <- sum(sem$ETAT == "Pas vendu")

  div(
    class = "kpi-grid",
    tuile_evolution(q, q_m1, "Portions vendues", "utensils"),
    tuile_evolution(ca, ca_m1, titre_avec_tva("CA autres plats", unite_tva),
                    "euro-sign", function(x) format_CA(x, -1)),
    kpi_tile(if (n_jours > 0) format(round(q / n_jours, 1)) else "—",
             "Par jour d'ouverture", COUL_BRUN, "gauge-high",
             sous_titre = paste0(n_jours, " jours de service")),
    kpi_tile(format_pct(part_nourriture(nourriture, ca, semaine, unite_tva)),
             "Du CA nourriture", COUL_BRUN, "chart-pie",
             sous_titre = paste("S-1 :", format_pct(
               part_nourriture(nourriture, ca_m1, semaine - 7, unite_tva)))),
    tuile_ecart(sum(sem$Q > 0), sum(sem$Q_M1 > 0), "Plats différents", "list-ul"),
    kpi_tile(as.character(haut + bas + absents), "Hors de l'habitude", COUL_NEUTRE,
             "arrows-up-down",
             sous_titre = paste0(haut, " au-dessus, ", bas, " en dessous, ",
                                 absents, " sans vente"))
  )
}

# La semaine face à l'habitude : une barre de la plus faible à la plus forte
# des semaines d'avant, un trait à la médiane, un point pour la semaine.
graph_habitude_plats <- function(sem, n = 16) {
  dat <- sem %>% filter(!is.na(HABITUDE)) %>%
    arrange(desc(HABITUDE)) %>% slice_head(n = n)
  if (nrow(dat) == 0)
    return(plotly_empty() %>% layout(title = "Pas encore assez de semaines"))

  # Un facteur plotly se lit de bas en haut : le plus vendu finit en tête.
  noms <- tronque_nom(dat$PRODUIT, 30)
  couleurs <- c("Au-dessus" = COUL_VERT, "En dessous" = COUL_ROUGE,
                "Comme d'habitude" = COUL_BRUN, "Pas vendu" = COUL_NEUTRE)

  p <- plot_ly() %>%
    add_segments(x = dat$MINI, xend = dat$MAXI, y = noms, yend = noms,
                 name = "Habitude", line = list(color = COUL_MATIERE, width = 10),
                 hoverinfo = "skip") %>%
    add_markers(x = dat$HABITUDE, y = noms, name = "Semaine médiane",
                marker = list(symbol = "line-ns-open", size = 12,
                              color = COUL_NEUTRE, line = list(width = 2)),
                hoverinfo = "skip")
  for (e in names(couleurs)) {
    i <- which(dat$ETAT == e)
    if (!length(i)) next
    p <- p %>% add_markers(
      x = dat$Q[i], y = noms[i], name = e,
      marker = list(color = couleurs[[e]], size = 11,
                    line = list(color = "#ffffff", width = 1.5)),
      text = paste0(dat$PRODUIT[i], "<br>", dat$Q[i],
                    " cette semaine<br>d'habitude ", round(dat$HABITUDE[i]),
                    " (de ", round(dat$MINI[i]), " à ",
                    round(dat$MAXI[i]), ")"),
      hovertemplate = "%{text}<extra></extra>")
  }
  p %>% layout(
    xaxis = list(title = "Portions sur la semaine", rangemode = "tozero"),
    yaxis = list(title = "", categoryorder = "array", categoryarray = rev(noms),
                 automargin = TRUE),
    legend = list(orientation = "h", y = -0.2),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

# Volumes hebdomadaires d'un plat, ou de tous quand `produit` est vide. Une
# semaine sans vente vaut zéro : c'est elle qui montre une absence de la carte.
evo_autres_plats <- function(plats, jours, semaine, produit = NULL,
                             n_semaines = 26) {
  if (length(produit) && nzchar(produit))
    plats <- plats[plats$PRODUIT == produit, ]
  sems <- semaines_reference(jours, as.Date(semaine), n_semaines, comprise = TRUE)
  tibble(SEMAINE = sems) %>%
    left_join(plats %>% group_by(SEMAINE) %>%
                summarise(QUANTITE = sum(QUANTITE), .groups = "drop"),
              by = "SEMAINE") %>%
    mutate(QUANTITE = replace_na(QUANTITE, 0))
}

graph_evo_autres_plats <- function(evo, semaine = NULL) {
  if (is.null(evo) || nrow(evo) == 0 || sum(evo$QUANTITE) == 0)
    return(plotly_empty() %>% layout(title = "Aucune vente"))
  couleurs <- if (is.null(semaine)) COUL_BRUN
  else ifelse(evo$SEMAINE == as.Date(semaine), COUL_AMBRE, COUL_BRUN)

  plot_ly(evo) %>%
    add_bars(x = ~SEMAINE, y = ~QUANTITE, marker = list(color = couleurs),
             hovertemplate = ~paste0("Sem. ", format(SEMAINE, "%d/%m/%y"),
                                     "<br>", QUANTITE,
                                     " portions<extra></extra>")) %>%
    layout(xaxis = list(title = ""), yaxis = list(title = "Portions"),
           showlegend = FALSE,
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

# Le détail, un plat par ligne.
table_autres_plats <- function(sem, unite_tva = "HTVA") {
  col_name <- paste("CA", unite_tva)
  if (is.null(sem) || nrow(sem) == 0) return(tibble(Plat = character()))
  sem %>%
    transmute(Plat               = PRODUIT,
              Famille            = FAMILLE,
              Quantité           = Q,
              `Qté S-1`          = Q_M1,
              `D'habitude`       = ifelse(is.na(HABITUDE), "—",
                                          paste0(round(HABITUDE), " (", round(MINI),
                                                 " à ", round(MAXI), ")")),
              Situation          = ETAT,
              Régularité         = libelle_regularite(ECART, HABITUDE),
              `Jours avec vente` = JOURS,
              !!sym(col_name)   := format_CA(CA, -1))
}
