# Volet « Maintenant » : la veille, la semaine en cours, l'avancement du mois.
# Tout y est à J-1 : la caisse du jour n'est close qu'au soir.

# Top produits (CA HTVA) sur une période [date_debut, date_fin]
top_produits_periode <- function(db_produits, date_debut, date_fin, n = 10,
                                 unite_tva = "HTVA") {
  
  col <- paste0("CA_",unite_tva)
  col_name <- paste("CA",unite_tva)
  
  db_produits %>%
    filter(DATE >= date_debut, DATE <= date_fin) %>%
    group_by(PRODUIT) %>%
    summarise(Quantite = sum(QUANTITE, na.rm = TRUE),
              CA = sum(!!sym(col), na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(CA)) %>%
    slice_head(n = n) %>%
    transmute(Produit = tronque_nom(PRODUIT),
              Quantité = Quantite,
              !!sym(col_name) := format_CA(CA, -1))
}

# La tendance compare deux blocs de semaines glissantes, arrêtés à la veille :
# les 4 dernières et les 4 d'avant.
TENDANCE_SEMAINES <- 4

# Les bornes des deux blocs. Chacun est fait de semaines entières de 7 jours :
# il contient autant de lundis que de samedis, quel que soit le jour où l'on
# regarde. Une semaine calendaire en cours, elle, est toujours « en baisse ».
fenetre_tendance <- function(date_fin, n_semaines = TENDANCE_SEMAINES) {
  jours <- 7 * n_semaines
  list(debut_avant = date_fin - 2 * jours + 1, fin_avant = date_fin - jours,
       debut = date_fin - jours + 1, fin = date_fin)
}

# Produits (hors bières) en tendance : quantité moyenne par semaine sur les
# dernières semaines, face aux semaines d'avant.
tendance_produits <- function(db_produits, date_fin, n = 10,
                              sens = c("hausse", "baisse"),
                              n_semaines = TENDANCE_SEMAINES) {
  sens <- match.arg(sens)
  f <- fenetre_tendance(date_fin, n_semaines)

  evo <- db_produits %>%
    filter(!str_detect(toupper(replace_na(CATEGORIE, "")), "BIÈRES"),
           DATE >= f$debut_avant, DATE <= f$fin,
           !is.na(QUANTITE), QUANTITE != 0) %>%
    group_by(PRODUIT) %>%
    # Vendu aux deux bouts de la période : un produit arrivé ou retiré de la
    # carte entre-temps n'est pas une tendance. Deux semaines de marge, pour
    # qu'une semaine de fermeture ne vide pas la liste.
    filter(min(DATE) <= f$debut_avant + 13, max(DATE) >= f$fin - 13) %>%
    summarise(recent = sum(QUANTITE[DATE >= f$debut]) / n_semaines,
              avant  = sum(QUANTITE[DATE <= f$fin_avant]) / n_semaines,
              .groups = "drop") %>%
    # L'écart se lit entre les deux moyennes affichées, arrondies.
    mutate(recent = round(recent, 1), avant = round(avant, 1),
           delta = round(recent - avant, 1))

  # Une hausse est une hausse : pas de baisse pour compléter la liste.
  evo <- if (sens == "hausse") arrange(filter(evo, delta > 0), desc(delta))
         else arrange(filter(evo, delta < 0), delta)

  evo %>%
    slice_head(n = n) %>%
    transmute(Produit = tronque_nom(PRODUIT),
              `Par sem.` = recent,
              `Avant` = avant,
              `Δ` = delta)
}

# Cumul jour à jour du CA réalisé vs objectif sur un mois donné
progression_mois <- function(db_kpi, db_obj, mois = floor_date(today(), "month")) {
  fin <- ceiling_date(mois, "month") - 1
  
  reel <- db_kpi %>% filter(DATE >= mois, DATE <= fin) %>% transmute(DATE, ventes)
  obj  <- db_obj %>% filter(DATE >= mois, DATE <= fin) %>% transmute(DATE, objectif = ventes)
  
  full_join(reel, obj, by = "DATE") %>%
    arrange(DATE) %>%
    mutate(ventes   = replace_na(ventes, 0),
           objectif = replace_na(objectif, 0),
           cum_reel = cumsum(ventes),
           cum_obj  = cumsum(objectif),
           # Pas de cumul réalisé pour les jours à venir.
           cum_reel = ifelse(DATE >= today(), NA, cum_reel))
}

# Graphe de progression mensuelle : objectif cumulé (pointillé) + réalisé cumulé (aire)
graph_progression_mois <- function(prog, mois = floor_date(today(), "month")) {
  plot_ly(prog) %>%
    add_lines(x = ~DATE, y = ~cum_obj, name = "Objectif cumulé",
              line = list(color = "#260b01", dash = "dot", width = 1.5),
              hovertemplate = ~paste0(format(DATE, "%d/%m"), "<br>Objectif ",
                                      format_CA(cum_obj, -1), "<extra></extra>")) %>%
    add_lines(x = ~DATE, y = ~cum_reel, name = "Réalisé cumulé",
              line = list(color = "#732c02", width = 3),
              fill = "tozeroy", fillcolor = "rgba(115,44,2,0.10)",
              connectgaps = FALSE,
              hovertemplate = ~paste0(format(DATE, "%d/%m"), "<br>Réalisé ",
                                      format_CA(cum_reel, -1), "<extra></extra>")) %>%
    layout(xaxis = list(title = ""), yaxis = list(title = "CA cumulé (€)"),
           legend = list(orientation = "h"),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
}

# Les dernières semaines : une ligne par semaine, une colonne par jour, le CA
# coloré selon l'atteinte de son objectif ; le détail est en infobulle.
tableau_semaines <- function(db_kpi, db_obj, fin_semaine, n_semaines = 5,
                             unite_tva = "HTVA") {
  fin <- floor_date(as.Date(fin_semaine), "week", week_start = 1)
  debut <- fin - weeks(n_semaines - 1)
  
  dat <- db_kpi %>%
    select(DATE, ventes) %>%
    left_join(db_obj %>% select(DATE, objectif = ventes), by = "DATE") %>%
    filter(DATE >= debut, DATE <= fin + 6) %>%
    mutate(objectif = replace_na(objectif, 0),
           ventes   = replace_na(ventes, 0),
           SEMAINE  = floor_date(DATE, "week", week_start = 1),
           JOUR     = as.integer(wday(DATE, week_start = 1)))
  
  if (nrow(dat) == 0)
    return(div(class = "text-muted small", "Aucune donnée sur la période."))
  
  jours_court <- c("lun", "mar", "mer", "jeu", "ven", "sam", "dim")
  
  cellule <- function(ca, obj, date, total = FALSE) {
    classe <- if (total) "rs-total" else NULL
    if (is.na(ca) || ca <= 0)
      return(tags$td(class = paste(c(classe, "rs-vide"), collapse = " "), "—"))
    coul <- couleur_objectif(ca, obj)
    tags$td(
      class = classe,
      # 1f = ~12 % d'opacité.
      style = paste0("color:", coul, ";background:", coul, "1f;"),
      title = paste0(date, " — ", label_objectif(ca, obj)),
      format_CA(ca, -1)
    )
  }
  
  ligne <- function(sem) {
    jours <- dat %>% filter(SEMAINE == sem)
    cells <- lapply(1:7, function(j) {
      d <- jours %>% filter(JOUR == j)
      if (nrow(d) == 0) tags$td(class = "rs-vide", "—")
      else cellule(d$ventes[1], d$objectif[1],
                   format(d$DATE[1], "%A %d/%m/%Y"))
    })
    tags$tr(
      tags$td(class = "rs-sem", paste0("Sem. ", format(sem, "%d/%m"))),
      cells,
      cellule(sum(jours$ventes), sum(jours$objectif),
              paste0("semaine du ", format(sem, "%d/%m/%Y")), total = TRUE)
    )
  }
  
  semaines <- sort(unique(dat$SEMAINE), decreasing = TRUE)
  
  tags$table(
    class = "rs-table",
    tags$thead(tags$tr(
      tags$th(class = "rs-sem", "Semaine"),
      lapply(jours_court, function(j) tags$th(j)),
      tags$th(titre_avec_tva("Total", unite_tva))
    )),
    tags$tbody(lapply(semaines, ligne))
  )
}

