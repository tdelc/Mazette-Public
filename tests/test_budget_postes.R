# Le volet Budget : tous les postes face à leur budget. Montants inventés.
#
# Ce qui peut mentir ici sans faire d'erreur : un poste lu sur la mauvaise
# ligne du classeur, un mois incomplet pris pour une économie, un budget dont
# les jours ne font pas le mois.
suppressMessages({library(dplyr); library(tibble); library(tidyr)
                  library(lubridate); library(stringr)})
ok <- function(l, c) cat(if (isTRUE(c)) "  ok  " else "  FAIL", l, "\n")
COUL_VERT<-"#5B7B5A"; COUL_AMBRE<-"#d98236"; COUL_ROUGE<-"#c0392b"
COUL_NEUTRE<-"#8d7b68"; COUL_BRUN<-"#732c02"
vecteur_mois_court <- c("janv.","févr.","mars","avr.","mai","juin",
                        "juil.","août","sept.","oct.","nov.","déc.")
for (f in c("helpers", "theme", "kpi", "date", "objectifs", "plan_comptable",
            "exploitation", "odoo", "budget"))
  source(paste0("R/", f, ".R"), encoding = "UTF-8", local = TRUE)
proche <- function(a, b, tol = 0.01) all(abs(a - b) < tol)

#### Lire le classeur ####

ok("les onglets d'objectifs se trouvent par leur nom",
   identical(onglets_objectifs(c("DB JOURS", "IMPORT OBJECTIFS NEW",
                                 "IMPORT OBJECTIFS", "IMPORT OBJECTIFS 2027")),
             c("IMPORT OBJECTIFS", "IMPORT OBJECTIFS 2027")))

MONTANTS <- c(`70` = 40000, `60` = 8000, `62` = 20000, `74` = 1000,
              `61` = 9000, `63` = 5000, `64` = 500, `65` = 300)
RES <- 40000 + 1000 - 8000 - 20000 - 9000 - 5000 - 500 - 300
onglet <- function(annee, res = RES) {
  series <- as.numeric(as.Date(sprintf("%d-%02d-01", annee, 1:12)) -
                         as.Date("1899-12-30"))
  # Les libellés changent d'une année à l'autre : aucun n'est celui du code.
  lignes <- rbind(
    c("70", "Ventes", rep(MONTANTS[["70"]], 12)),
    c(NA,   "Ventes boissons sur place 21%", rep(20000, 12)),
    c("604110 + 604210", "Achats CUISINE", rep(6000, 12)),
    c("9900", "Marge brute", rep(32000, 12)),
    t(vapply(names(MONTANTS)[-1], function(k)
      c(k, paste("poste", k), rep(MONTANTS[[k]], 12)), character(14))),
    c(NA, "Résultat avant impôt", rep(res, 12)),
    rep(NA, 14),
    # Le plan de trésorerie, plus bas, reprend les mêmes numéros.
    c("62", "Part travail fixe", rep(1, 12)))
  d <- as.data.frame(lignes)
  names(d) <- c("...1", "BUDGET", series)
  d
}
budget <- construit_budget(list(onglet(2023), onglet(2025), onglet(2026)))
ok("huit postes par mois, lus par leur numéro",
   all(count(filter(budget, POSTE != "RESULTAT_CLASSEUR"), PERIODE)$n == 8))
ok("chaque poste a son montant",
   { m <- filter(budget, PERIODE == as.Date("2026-03-01"))
     proche(m$BUDGET[match(POSTES_BUDGET$POSTE, m$POSTE)],
            MONTANTS[as.character(POSTES_BUDGET$CODE)]) })
ok("les années copiées sont ignorées", min(year(budget$PERIODE)) == 2025)
ok("le contrôle retombe sur le résultat du classeur",
   all(controle_budget(budget)$OK))
ok("et il voit un résultat qui ne colle pas",
   !controle_budget(construit_budget(list(onglet(2026, res = 0))))$OK)

#### Le réel ####

mois_compta <- function(p, ca = 40000, mat = 8000, rem = 21000, gen = 9000)
  tibble(ANNEE = year(p), MOIS = month(p),
         COMPTE = c("700300", "740000", "600200", "609400", "620200", "610010",
                    "640400", "660000", "630200", "650000", "750000"),
         LIBELLE = "x", TYPE = "compte", AGREGE = TRUE,
         VALEUR = c(ca, 1000, mat + 500, -500, rem, gen, 400, 100, 5000, 350, 50))
MOIS <- seq(as.Date("2025-10-01"), as.Date("2026-09-01"), by = "month")
compta <- bind_rows(
  lapply(as.list(MOIS), mois_compta),
  mois_compta(as.Date("2026-10-01"), rem = -70),          # salaires pas encodés
  mois_compta(as.Date("2026-11-01"), mat = 900, rem = 0, gen = 3000))  # en cours
reels <- reels_mensuels(compta)
val <- function(p, m) reels$REEL[reels$POSTE == p & reels$PERIODE == as.Date(m)]
ok("la variation de stock entre dans les matières", val("MATIERES", "2026-03-01") == 8000)
ok("les comptes 64 et 66 sortent des frais généraux",
   val("GENERAUX", "2026-03-01") == 9000 && val("TAXES", "2026-03-01") == 500)
ok("les produits financiers réduisent les charges",
   val("FINANCIER", "2026-03-01") == 300)
ok("la somme des postes est la marge après amortissements de Compta",
   { s <- reels %>% left_join(POSTES_BUDGET, by = "POSTE") %>%
       group_by(PERIODE) %>% summarise(R = sum(SENS * REEL))
     proche(s$R, postes_exploitation(compta)$MARGE_PA) })

COURANT <- as.Date("2026-11-01")
f <- marque_fiables(reels, COURANT)
fiable <- function(p, m, d = f) d$FIABLE[d$POSTE == p & d$PERIODE == as.Date(m)]
ok("un poste pas encore encodé n'est pas fiable, ses voisins le restent",
   !fiable("REMUNERATION", "2026-10-01") && fiable("MATIERES", "2026-10-01"))
ok("le mois en cours n'est jamais fiable", !any(f$FIABLE[f$PERIODE == COURANT]))
ok("une validation à la main l'emporte",
   fiable("REMUNERATION", "2026-10-01",
          marque_fiables(reels, COURANT, as.Date("2026-10-01"))))

#### Les jours ####

objectifs <- bind_rows(lapply(1:12, function(m)
  calculer_objectifs_journaliers(2026, m, 40000, 47000)))
p <- poids_du_mois(as.Date("2026-11-01"), objectifs)
ok("chaque profil fait exactement un mois",
   proche(c(sum(p$ca), sum(p$ouverts), sum(p$jours)), 1, 1e-9))
ok("un lundi ne porte ni CA ni travail",
   all(p$ca[wday(p$DATE, week_start = 1) == 1] == 0))
# Le 30 novembre 2026 est un lundi.
ok("le mois est fini à son dernier jour d'ouverture",
   fin_ecoulee(p, as.Date("2026-11-29")) == as.Date("2026-11-30"))
ok("et pas avant", fin_ecoulee(p, as.Date("2026-11-28")) == as.Date("2026-11-28"))

#### Un mois ####

jours <- seq(as.Date("2025-10-01"), as.Date("2026-11-15"), by = "day")
ouverts <- jours[wday(jours, week_start = 1) != 1]
par_mois <- function(total) tibble(DATE = ouverts) %>%
  group_by(M = floor_date(DATE, "month")) %>%
  mutate(V = total / sum(wday(seq(M[1], ceiling_date(M[1], "month") - 1, by = "day"),
                              week_start = 1) != 1)) %>% ungroup()
ca_jour <- par_mois(44000) %>% transmute(DATE, CA = V)
# Les heures valent 20 000 € par mois ; la comptabilité en porte 21 000.
travail <- par_mois(20000) %>% transmute(DATE, COUT = V)
A_DATE <- as.Date("2026-11-15")
sit <- function(m, a_date = A_DATE, t = travail)
  situation_mois(as.Date(m), a_date, budget, objectifs, f, ca_jour, t)
l <- function(s, p) s[s$POSTE == p, ]

s9 <- sit("2026-09-01")
ok("un mois comptabilisé donne la comptabilité",
   l(s9, "REMUNERATION")$REEL == 21000 && l(s9, "REMUNERATION")$STATUT == "Comptabilisé")
ok("le CA vient de la caisse", proche(l(s9, "CA")$REEL, 44000))
ok("un mois fini a son budget entier", proche(s9$BUDGET, s9$BUDGET_DATE))
ok("une charge au-dessus du budget pèse sur le résultat",
   l(s9, "REMUNERATION")$GAIN == -1000)
ok("les gains des postes font celui du résultat",
   proche(sum(s9$GAIN[s9$POSTE %in% POSTES_BUDGET$POSTE]), l(s9, "RESULTAT")$GAIN))
ok("le budget du résultat est celui du classeur", proche(l(s9, "RESULTAT")$BUDGET, RES))

s10 <- sit("2026-10-01")
ok("des salaires pas encodés viennent des heures, calées sur la comptabilité",
   l(s10, "REMUNERATION")$STATUT == "Estimé" &&
     proche(l(s10, "REMUNERATION")$REEL, 21000))
ok("le mois précédent est provisoire", l(s10, "MATIERES")$STATUT == "Provisoire")
ok("un poste estimé rend le résultat estimé", l(s10, "RESULTAT")$STATUT == "Estimé")

s11 <- sit("2026-11-01")
ok("le mois en cours n'est pas fini", !s11$FINI[1] && s11$FIN[1] == A_DATE)
ok("les frais généraux avancent avec les jours",
   proche(l(s11, "GENERAUX")$REEL, 9000 / 2) &&
     proche(l(s11, "GENERAUX")$FINAL, 9000))
ok("les matières suivent le CA encaissé",
   proche(l(s11, "MATIERES")$REEL, 0.2 * l(s11, "CA")$REEL))
ok("la fin de mois du CA ajoute le reste du budget",
   proche(l(s11, "CA")$FINAL,
          l(s11, "CA")$REEL + 40000 - l(s11, "CA")$BUDGET_DATE))
ok("un pointage en retard est prolongé, pas compté comme une économie",
   proche(l(sit("2026-11-01", t = filter(travail, DATE <= as.Date("2026-11-08"))),
            "REMUNERATION")$REEL, l(s11, "REMUNERATION")$REEL))
ok("sans pointage du tout, le niveau habituel",
   l(sit("2026-11-01", t = travail[0, ]), "REMUNERATION")$SOURCE == "niveau habituel")
ok("un mois à venir ou sans budget ne rend rien",
   is.null(sit("2026-12-01")) && is.null(sit("2024-01-01")))
ok("une comptabilité absente ne fait pas d'erreur",
   { s <- situation_mois(COURANT, A_DATE, budget, objectifs,
                         marque_fiables(reels_mensuels(NULL), COURANT),
                         ca_jour, travail)
     is.na(l(s, "GENERAUX")$REEL) && is.na(l(s, "RESULTAT")$REEL) &&
       length(couleur_budget(s)) == nrow(s) && is.null(phrase_budget(s)) })

##### Le verdict #####
# 10 % de matières en plus pour 10 % de CA en plus : rien à signaler.
v <- s9
v$REEL[v$POSTE == "MATIERES"] <- 8800
ok("les matières sont jugées à CA égal",
   couleur_budget(v)[v$POSTE == "MATIERES"] == COUL_VERT)
ok("un dépassement de 5 % juste est ambre",
   couleur_budget(s9)[s9$POSTE == "REMUNERATION"] == COUL_AMBRE)
v$REEL[v$POSTE == "REMUNERATION"] <- 23000
ok("au-delà il est rouge", couleur_budget(v)[v$POSTE == "REMUNERATION"] == COUL_ROUGE)
ok("la phrase nomme ce qui pèse",
   grepl("Ce qui pèse : rémunérations", phrase_budget(s9), fixed = TRUE))

#### L'année ####
an <- situation_annee(2026, A_DATE, budget, objectifs, f, ca_jour, travail)
ok("un bloc par mois entamé", n_distinct(an$PERIODE) == 11)

#### Le trimestre ####
val <- function(t, p, col) t[[col]][t$POSTE == p]
somme_mois <- function(m, p, col)
  sum(an[[col]][an$POSTE == p & an$PERIODE %in% as.Date(m)])
t3 <- situation_trimestre("2026-07-01", an, budget)
T3 <- c("2026-07-01", "2026-08-01", "2026-09-01")
ok("un trimestre a les lignes d'un mois, dans le même ordre",
   identical(t3$POSTE, s9$POSTE))
ok("un trimestre fini est la somme de ses trois mois",
   all(vapply(t3$POSTE, function(p)
     proche(c(val(t3, p, "REEL"), val(t3, p, "BUDGET_DATE")),
            c(somme_mois(T3, p, "REEL"), somme_mois(T3, p, "BUDGET_DATE"))), TRUE)))
ok("son budget à date est son budget entier",
   t3$FINI[1] && proche(t3$BUDGET, t3$BUDGET_DATE))
t4 <- situation_trimestre("2026-10-01", an, budget)
ok("un mois à venir entre dans le budget, pas dans le réel",
   !t4$FINI[1] && proche(val(t4, "CA", "BUDGET"), 3 * 40000) &&
     proche(val(t4, "CA", "REEL"),
            somme_mois(c("2026-10-01", "2026-11-01"), "CA", "REEL")))
ok("et la fin de trimestre le compte au budget, soldes compris",
   proche(c(val(t4, "CA", "FINAL"), val(t4, "RESULTAT", "FINAL")),
          c(somme_mois(c("2026-10-01", "2026-11-01"), "CA", "FINAL") + 40000,
            somme_mois(c("2026-10-01", "2026-11-01"), "RESULTAT", "FINAL") + RES)))
ok("les postes du trimestre font son résultat",
   { x <- t4[t4$POSTE %in% POSTES_BUDGET$POSTE, ]
     proche(sum(x$SENS * x$FINAL), val(t4, "RESULTAT", "FINAL")) &&
       proche(sum(x$SENS * x$BUDGET), 3 * RES) })
ok("un mois estimé rend le trimestre estimé",
   val(t4, "RESULTAT", "STATUT") == "Estimé" && val(t4, "CA", "STATUT") == "Caisse")
x <- an; x$STATUT[x$POSTE == "GENERAUX" & x$PERIODE %in% as.Date(T3)] <-
  c("Comptabilisé", "Comptabilisé", "Estimé")
ok("la source dit quel mois est estimé",
   val(situation_trimestre("2026-07-01", x, budget), "GENERAUX", "SOURCE") ==
     "sept. seulement")
ok("les matières se jugent au CA du trimestre",
   proche(val(t3, "MATIERES", "ATTENDU"),
          3 * 8000 * val(t3, "CA", "REEL") / (3 * 40000)))
ok("la phrase nomme le trimestre",
   startsWith(phrase_budget(t3, "trimestre"), "T3 2026 : ") &&
     startsWith(phrase_budget(t4, "trimestre"), "T4 2026, au "))
ok("un trimestre à venir n'a pas de situation",
   is.null(situation_trimestre("2027-01-01", an, budget)))

#### Le cumul ####
cu <- cumul_annee(an, budget, 2026)
ok("le budget couvre les douze mois", nrow(cu) == 12 && proche(tail(cu$CUMUL_BUDGET, 1), 12 * RES))
ok("décembre atterrit au budget",
   proche(cu$CUMUL_FINAL[12] - cu$CUMUL_FINAL[11], RES))
ok("le réel s'arrête au dernier mois fini", sum(!is.na(cu$CUMUL_REEL)) == 10)
ok("une charge se cumule en positif",
   proche(tail(cumul_annee(an, budget, 2026, "GENERAUX")$CUMUL_BUDGET, 1), 108000))

#### L'accès ####
suppressMessages(source("R/acces.R", encoding = "UTF-8", local = TRUE))
# Le budget est un sous-onglet de Compta.
ok("le budget porte des salaires : ni service, ni transfo, ni public",
   !any(vapply(c("service", "transfo", "public", "invite"), function(r)
     "tab_compta" %in% onglets_du_profil(r), TRUE)) &&
     "tab_compta" %in% onglets_du_profil("support"))
