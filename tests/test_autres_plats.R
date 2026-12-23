# Volet Nourriture, « Autres plats » : tri de la carte, habitude, semaine type.
suppressMessages({library(dplyr); library(tibble); library(lubridate)
                  library(tidyr); library(stringr)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
for (f in c("pizzwanze", "helpers", "kpi", "theme", "consommation", "travail", "autres_plats"))
  source(paste0("R/", f, ".R"), encoding = "UTF-8", local = TRUE)

vente <- function(date, produit, q = 1, prix = 5, categorie = "SALÉ")
  tibble(DATE = as.Date(date), CATEGORIE = categorie, PRODUIT_FULL = produit,
         PRIX = prix, QUANTITE = q, CA_TVAC = q * prix, CA_HTVA = q * prix / 1.12)

# ---- Ce qui est un autre plat, et ce qui ne l'est pas ----
lundi <- as.Date("2026-12-14")
tri <- autres_plats(bind_rows(
  vente(lundi, "Soupe & croûtons", 3),
  vente(lundi, "Soupe & croûtons + Option soupe: + FROMAGE", 2, 9),
  vente(lundi, "Tapenade &amp, pain"),
  vente(lundi, "Brownie", categorie = "SUCRÉ"),
  vente(lundi, "Cookie", categorie = "SUCRé"),   # serveur en locale C
  vente(lundi, "Focaccia du moment + Options focaccias: + SUPPL. Viande"),
  vente(lundi, "Khachapuri"), vente(lundi, "Slice pizza du moment"),
  vente(lundi, "Divers nourriture", 1, 2250),
  vente(lundi, "Repas perso moyen"), vente(lundi, "+ éffiloché"),
  vente(lundi, "Farine de Mazette T80"), vente(lundi, "Discount Salé", NA, NA),
  vente(lundi, "choix boissons brunch", 4, 0, "SUCRÉ"),
  vente(lundi, "Espresso", categorie = "BOISSONS CHAUDES"),
  vente(lundi, "Mystère", categorie = NA)))
ok("ni focaccia, ni pizza, ni divers, ni boisson",
   identical(sort(tri$PRODUIT, method = "radix"),
             c("Brownie", "Cookie", "Soupe & croûtons", "Tapenade & pain")))
ok("les options rejoignent leur plat", tri$QUANTITE[tri$PRODUIT == "Soupe & croûtons"] == 5)
ok("la famille ne dépend pas de la majuscule de é",
   all(tri$FAMILLE[tri$PRODUIT %in% c("Brownie", "Cookie")] == "Sucré"))

# ---- Dix semaines, du mardi au dimanche ; fermé la semaine 5 ----
semaines <- as.Date("2026-10-05") + 7 * (0:9)
derniere <- max(semaines)
ouvertes <- semaines[-5]
db <- bind_rows(lapply(seq_along(semaines), function(i) {
  s <- semaines[i]
  if (i == 5) return(NULL)
  bind_rows(
    vente(s + 1:6, "Bière", 1, categorie = "BIÈRES"),
    if (i == 3) vente(s, "Soupe", 40, 5),   # un lundi privatisé
    # 2 par jour, 10 le samedi ; la dernière semaine s'envole.
    vente(s + 1:6, "Soupe", c(2, 2, 2, 2, 10, 2) * (if (i == 10) 4 else 1)),
    # Une rupture en semaine 7 : aucune vente.
    if (i != 7) vente(s + 5, "Houmous", if (i == 10) 1 else 6 + i %% 3),
    if (i <= 9) vente(s + 5, "Pâté", 4),
    if (i >= 9) vente(s + 5, "Burrata", 3))
}))
plats <- autres_plats(db); jours <- jours_de_vente(db)

ok("la semaine fermée n'est pas une référence",
   identical(semaines_reference(jours, derniere), ouvertes[1:8]))
x <- semaine_autres_plats(plats, jours, derniere)
etat <- setNames(x$ETAT, x$PRODUIT)
ok("au-dessus de la plus forte semaine", etat[["Soupe"]] == "Au-dessus")
ok("en dessous de la plus faible", etat[["Houmous"]] == "En dessous")
ok("habituel mais absent : pas vendu", etat[["Pâté"]] == "Pas vendu")
ok("arrivé la semaine d'avant : nouveau", etat[["Burrata"]] == "Nouveau")
ok("une rupture ne compte pas pour zéro",
   x$MINI[x$PRODUIT == "Houmous"] == 6 && x$N_SEMAINES[x$PRODUIT == "Houmous"] == 7)
ok("vente constante : écart nul", x$ECART[x$PRODUIT == "Soupe"] == 0)
ok("S-1 est la semaine d'avant", x$Q_M1[x$PRODUIT == "Soupe"] == 20)
debut <- semaine_autres_plats(plats, jours, semaines[2])
ok("au début de l'historique, rien n'est nouveau", !any(debut$NOUVEAU))
ok("et aucune habitude n'est inventée", all(is.na(debut$HABITUDE)))

# ---- La semaine type ----
type <- semaine_type(plats, jours, derniere)
soupe <- type[type$PRODUIT == "Soupe", ]
ok("six jours : un lundi exceptionnel n'est pas un jour type",
   identical(soupe$JOUR, 2:7) && !any(jours$JOUR == 1))
ok("mais ses ventes restent dans la semaine",
   semaine_autres_plats(plats, jours, semaines[3])$Q[1] == 60)
ok("le samedi ressort", soupe$TYPIQUE[soupe$JOUR == 6] == 10 && soupe$TYPIQUE[soupe$JOUR == 2] == 2)
ok("un jour ouvert sans vente vaut zéro",
   type$PREVOIR[type$PRODUIT == "Houmous" & type$JOUR == 3] == 0)
ok("prévoir n'est jamais sous l'ordinaire", all(type$PREVOIR >= type$TYPIQUE))
ok("trop récent : pas de semaine type", !"Burrata" %in% type$PRODUIT)
ok("couvre au moins quatre jours sur cinq", {
  v <- plats %>% filter(PRODUIT == "Soupe", wday(DATE, week_start = 1) == 6,
                        SEMAINE %in% semaines_reference(jours, derniere, comprise = TRUE))
  mean(v$QUANTITE <= soupe$PREVOIR[soupe$JOUR == 6]) >= 0.8
})

# ---- Historique, table, part ----
evo <- evo_autres_plats(plats, jours, derniere, "Houmous")
ok("la rupture se voit à zéro", evo$QUANTITE[evo$SEMAINE == semaines[7]] == 0)
ok("la semaine fermée n'apparaît pas", nrow(evo) == 9)
ok("sans choix, tous les plats", sum(evo_autres_plats(plats, jours, derniere, "")$QUANTITE) == sum(plats$QUANTITE))
tab <- table_autres_plats(x, "TVAC")
ok("la table porte l'unité de TVA", "CA TVAC" %in% names(tab) && nrow(tab) == nrow(x))
ok("petit volume : pas de verdict de régularité",
   tab$Régularité[tab$Plat == "Pâté"] == "Petit volume")
ok("part : tout le CA nourriture ici",
   round(part_nourriture(lignes_nourriture(db), sum(x$CA), derniere)) == 100)
ok("aucune vente : tout reste vide", {
  v <- autres_plats(db[0, ]); j <- jours_de_vente(db[0, ])
  nrow(semaine_autres_plats(v, j, derniere)) == 0 && nrow(semaine_type(v, j, derniere)) == 0
})
