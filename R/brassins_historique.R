# Volet « Boissons », partie brassins : l'historique de tous les brassins,
# leur fiche technique, et leurs contrôles croisés avec la caisse.
#
# Les fûts (R/brassins.R) regardent ce qui coule aujourd'hui ; ce volet-ci
# regarde les brassins un par un, depuis le premier.
#
# Chaîne : import.R appelle construit_brassins() sur l'onglet IMPORT BRASSINS,
# puis bilan_brassins() et controle_brassins() une fois les ventes rattachées.
# Le serveur ne fait que filtrer et dessiner.

##### Constantes #####

# Part du volume d'un brassin qui finit réellement au verre (mousse, fond de
# fût, purge). Les fûts s'en servent pour leur jauge : un brassin est « vide
# en caisse » quand ses ventes atteignent cette part.
RENDEMENT_COMPTOIR <- 0.75

# Sans vente depuis ce nombre de jours, un brassin non marqué fini déclenche
# une alerte.
SEUIL_JOURS_SANS_VENTE <- 10

# Conditionné depuis ce nombre de jours sans une seule vente : à vérifier.
SEUIL_JOURS_SANS_PREMIERE_VENTE <- 3

# Brassé depuis ce nombre de jours sans date de conditionnement : à vérifier.
SEUIL_JOURS_SANS_CONDI <- 60

# Fenêtre (jours) où l'on cherche des ventes de bière maison sans brassin actif.
FENETRE_VENTES_ORPHELINES <- 90

# Les numéros de série du tableur partent du 30/12/1899.
ORIGINE_TABLEUR <- as.Date("1899-12-30")

# Avant cette date, une « date » du classeur n'en est pas une : c'est une
# cellule vide (30/12/1899) ou un nombre mis au format date (03/01/1900 = 4).
DATE_PLANCHER_BRASSIN <- as.Date("1901-01-01")

STATUTS_BRASSIN <- c("En fermentation", "En garde", "En vente", "Fini")

COULEURS_STATUT_BRASSIN <- c("En fermentation" = "#8d7b68",
                             "En garde"        = "#d98236",
                             "En vente"        = "#5B7B5A",
                             "Fini"            = "#732c02")

# Colonnes de DB_BRASSINS que reçoit DB_PRODUITS au rattachement des ventes :
# les autres (fiche technique) n'ont rien à faire à chaque ligne de vente.
COLONNES_BRASSIN_VENTES <- c("ID_BRASSIN", "NOM_BRASSIN", "BOISSON", "LOGO",
                             "DT_BRASSIN", "DT_CONDI", "DT_FIN", "DT_DECLA",
                             "VOLUME_BRASSIN", "BIERE_FINIE")

##### Lecture des cellules du classeur #####

# Une cellule vide, écrite par un humain.
VIDES_BRASSIN <- c("", "/", "-", "—", "N/A", "NA", "n/a", "#N/A", "#VALUE!",
                   "#REF!", "#DIV/0!")

# Un texte, ou NA.
texte_brassin <- function(x) {
  v <- trimws(as.character(x))
  v[is.na(v) | v %in% VIDES_BRASSIN] <- NA_character_
  v
}

# Un nombre, quelle que soit la forme sous laquelle le classeur le rend.
#
# Le piège : une cellule numérique mise au format date revient en date
# « fantôme ». 03/01/1900 vaut 4 (hL), 08/01/1900 vaut 9 (°P), 30/12/1899
# vaut 0. On rend donc le numéro de série. Le texte accepte la virgule
# décimale et le pourcentage (« 2500,00% » vaut 25).
nombre_brassin <- function(x) {
  if (is.null(x)) return(numeric())
  if (is.logical(x)) return(as.numeric(x))
  if (is.numeric(x)) return(as.numeric(x))
  if (inherits(x, "Date")) return(as.numeric(x - ORIGINE_TABLEUR))
  if (inherits(x, "POSIXt")) {
    origine <- as.POSIXct("1899-12-30 00:00:00", tz = "UTC")
    # Arrondi à la seconde : 4,9 jours ne doivent pas valoir 4,8999999.
    return(round(as.numeric(difftime(lubridate::force_tz(x, "UTC"), origine,
                                     units = "days")), 6))
  }

  v <- texte_brassin(x)
  res <- rep(NA_real_, length(v))
  ok <- !is.na(v)

  # Une date en texte (« 03/01/1900 ») : son numéro de série.
  d <- ok & grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", v)
  if (any(d))
    res[d] <- as.numeric(as.Date(v[d], format = "%d/%m/%Y") - ORIGINE_TABLEUR)

  p <- ok & !d & grepl("%\\s*$", v)
  n <- ok & !d & !p
  propre <- function(t) gsub(",", ".", gsub("[[:space:]%]", "", t))
  if (any(p)) res[p] <- suppressWarnings(as.numeric(propre(v[p]))) / 100
  if (any(n)) res[n] <- suppressWarnings(as.numeric(propre(v[n])))
  res
}

# Une date, ou NA pour les dates fantômes d'avant 1901.
date_brassin <- function(x) {
  if (is.null(x)) return(as.Date(character()))
  if (is.character(x)) x <- texte_brassin(x)
  d <- parse_date_souple(x)
  d[!is.na(d) & d < DATE_PLANCHER_BRASSIN] <- NA
  d
}

# Une case à cocher : TRUE / FALSE, VRAI / FAUX, oui / non, 1 / 0.
logique_brassin <- function(x, defaut = FALSE) {
  if (is.null(x)) return(logical())
  if (is.logical(x)) return(ifelse(is.na(x), defaut, x))
  if (is.numeric(x)) return(ifelse(is.na(x), defaut, x != 0))
  v <- toupper(trimws(as.character(x)))
  res <- v %in% c("TRUE", "VRAI", "OUI", "1", "X", "YES")
  res[is.na(v) | v %in% c("", "/")] <- defaut
  res
}

# Le % d'alcool est saisi en fraction (0,076) ou en pourcent (7,6).
pct_alcool <- function(x) ifelse(!is.na(x) & x > 0 & x < 1, 100 * x, x)

##### DB_BRASSINS : une ligne par brassin #####

# Lit l'onglet IMPORT BRASSINS. Une colonne absente du classeur devient NA :
# l'onglet est tenu à la main et ses colonnes bougent.
construit_brassins <- function(import, aujourdhui = today()) {
  col <- function(...) {
    for (nom in c(...)) if (nom %in% names(import)) return(import[[nom]])
    rep(NA, nrow(import))
  }

  id <- trimws(as.character(col("Numéro de brassin")))
  id <- sub("\\.0+$", "", id)

  b <- tibble(
    ID_BRASSIN    = id,
    NOM_BRASSIN   = texte_brassin(col("Nom commercial")),
    ANNEE         = nombre_brassin(col("Année")),
    STYLE         = texte_brassin(col("Style")),
    DT_BRASSIN    = date_brassin(col("Date de brassage")),
    DT_CONDI      = date_brassin(col("Date de conditionnement")),
    DT_FIN_SHEET  = date_brassin(col("Date de fin de bière")),
    DT_DECLA      = date_brassin(col("Date de déclaration")),
    BIERE_FINIE   = logique_brassin(col("Bière finie?")),
    TANK          = texte_brassin(col("Tank")),
    FERMENTEUR    = texte_brassin(col("Ferm.")),

    # Volumes, en hL comme dans le classeur.
    VOLUME_MOUT_HL       = nombre_brassin(col("Volume de moût (hL)", "Volume moût (hL)")),
    VOLUME_ST_HL         = nombre_brassin(col("Volume ST (hL)")),
    VOLUME_FUTS_HL       = nombre_brassin(col("Volume Fûts (hL)")),
    VOLUME_BOUTEILLES_HL = nombre_brassin(col("Volume Bouteilles (hL)")),
    VOLUME_BA_HL         = nombre_brassin(col("Volume BA (hL)")),
    PERTE_HL             = nombre_brassin(col("Perte (hL)")),

    # Fiche technique.
    OG             = nombre_brassin(col("OG", "Densité du moût")),
    FG             = nombre_brassin(col("FG")),
    ALC            = pct_alcool(nombre_brassin(col("% alc."))),
    PLATO          = nombre_brassin(col("°Plato final")),
    IBU            = nombre_brassin(col("IBU visé")),
    BU_GU          = nombre_brassin(col("BU/GU")),
    SUCRE_KG       = nombre_brassin(col("Sucre (kg)")),
    EBULLITION_MIN = nombre_brassin(col("Temps d'ébullition (min)")),
    TEMP_FERM      = nombre_brassin(col("T°C ferm.")),
    PH_EMPATTAGE   = nombre_brassin(col("pH après empattage")),
    CL_SO4         = nombre_brassin(col("Cl/SO4")),
    HOUBLON        = texte_brassin(col("Houblonnage")),
    DRY_HOP        = texte_brassin(col("Dry Hop ?")),
    DRY_HOP_KG     = nombre_brassin(col("Qtté dry hop (kg)")),
    AJOUT_GARDE    = texte_brassin(col("Autre ajout en garde ?")),
    COMMENTAIRE_BRASSAGE = texte_brassin(col("Commentaire brassage")),
    COMMENTAIRE_BIERE    = texte_brassin(col("Commentaires bière"))
  ) |>
    filter(!is.na(ID_BRASSIN) & nzchar(ID_BRASSIN) & !is.na(NOM_BRASSIN))

  b |>
    mutate(
      # Un « 0 » de dry hop n'est pas un houblon.
      DRY_HOP = ifelse(!is.na(DRY_HOP) & tolower(DRY_HOP) %in% c("0", "non"),
                       NA_character_, DRY_HOP),
      ANNEE = ifelse(is.na(ANNEE), year(DT_BRASSIN), ANNEE),
      # Ce que les fûts attendent : fin = date de fin, sinon de déclaration,
      # sinon aujourd'hui ; volume au comptoir = ST + fûts, en litres.
      DT_FIN = coalesce(DT_FIN_SHEET, DT_DECLA, aujourdhui),
      VOLUME_BRASSIN = round(100 * (VOLUME_ST_HL + coalesce(VOLUME_FUTS_HL, 0)), 2)
    )
}

# Ventes rattachées à chaque brassin (DB_PRODUITS, après le rattachement).
ventes_par_brassin <- function(db_produits) {
  vide <- tibble(ID_BRASSIN = character(), LITRES_VENDUS = numeric(),
                 CA_HTVA = numeric(), CA_TVAC = numeric(),
                 DT_PREMIERE_VENTE = as.Date(character()),
                 DT_DERNIERE_VENTE = as.Date(character()),
                 NB_JOURS_VENTE = integer())
  if (is.null(db_produits) || nrow(db_produits) == 0) return(vide)

  db_produits |>
    filter(CATEGORIE == "BIÈRES", !is.na(ID_BRASSIN), QUANTITE > 0) |>
    group_by(ID_BRASSIN) |>
    summarise(LITRES_VENDUS = sum(QUANTITE * VOLUME_CL / 100, na.rm = TRUE),
              CA_HTVA = sum(CA_HTVA, na.rm = TRUE),
              CA_TVAC = sum(CA_TVAC, na.rm = TRUE),
              DT_PREMIERE_VENTE = min(DATE),
              DT_DERNIERE_VENTE = max(DATE),
              NB_JOURS_VENTE = n_distinct(DATE),
              .groups = "drop")
}

# Le bilan de chaque brassin : ventes, durées, bilan matière, statut.
bilan_brassins <- function(db_brassins, db_produits, aujourdhui = today()) {
  ventes <- ventes_par_brassin(db_produits)

  db_brassins |>
    select(-any_of(setdiff(names(ventes), "ID_BRASSIN"))) |>
    left_join(ventes, by = "ID_BRASSIN") |>
    mutate(
      LITRES_VENDUS  = coalesce(LITRES_VENDUS, 0),
      CA_HTVA        = coalesce(CA_HTVA, 0),
      CA_TVAC        = coalesce(CA_TVAC, 0),
      NB_JOURS_VENTE = coalesce(NB_JOURS_VENTE, 0L),

      STATUT = case_when(
        BIERE_FINIE          ~ "Fini",
        is.na(DT_CONDI)      ~ "En fermentation",
        LITRES_VENDUS > 0    ~ "En vente",
        TRUE                 ~ "En garde"),

      JOURS_GARDE = as.numeric(DT_CONDI - DT_BRASSIN),
      # Vie en vente : de la première à la dernière vente si fini, jusqu'à
      # aujourd'hui sinon.
      FIN_VIE = if_else(STATUT == "Fini", DT_DERNIERE_VENTE, aujourdhui),
      DUREE_VENTE = ifelse(is.na(DT_PREMIERE_VENTE), NA_real_,
                           as.numeric(FIN_VIE - DT_PREMIERE_VENTE) + 1),
      LITRES_PAR_JOUR = ifelse(!is.na(DUREE_VENTE) & DUREE_VENTE > 0,
                               LITRES_VENDUS / DUREE_VENTE, NA_real_),
      EUR_PAR_LITRE = ifelse(LITRES_VENDUS > 0, CA_HTVA / LITRES_VENDUS,
                             NA_real_),
      JOURS_SANS_VENTE = as.numeric(aujourdhui - DT_DERNIERE_VENTE),
      PCT_VENDU = ifelse(!is.na(VOLUME_BRASSIN) & VOLUME_BRASSIN > 0,
                         100 * LITRES_VENDUS / VOLUME_BRASSIN, NA_real_),

      # Bilan matière, en litres. Il se referme sur le moût : pertes de
      # production + hors comptoir + comptoir = moût.
      LITRES_MOUT         = 100 * coalesce(VOLUME_MOUT_HL, VOLUME_ST_HL),
      LITRES_COMPTOIR     = VOLUME_BRASSIN,
      LITRES_HORS_COMPTOIR = 100 * (coalesce(VOLUME_BOUTEILLES_HL, 0) +
                                      coalesce(VOLUME_BA_HL, 0)),
      LITRES_PERTE_PROD   = pmax(0, LITRES_MOUT - coalesce(LITRES_COMPTOIR, 0) -
                                   LITRES_HORS_COMPTOIR),
      # Comptoir non vendu : « restant » tant que ça coule, « non tracé »
      # (offerts, purges, mousse) une fois fini.
      LITRES_NON_VENDU    = pmax(0, coalesce(LITRES_COMPTOIR, 0) - LITRES_VENDUS)
    ) |>
    select(-FIN_VIE)
}

##### Contrôles croisés avec la caisse #####

# Une ligne par anomalie. GRAVITE : « Alerte » (à corriger) ou « À vérifier ».
controle_brassins <- function(db_brassins, db_produits, nomen = NULL,
                              aujourdhui = today(),
                              seuil_sans_vente = SEUIL_JOURS_SANS_VENTE,
                              rapprochement = NULL) {
  b <- db_brassins
  fmt <- function(d) format(as.Date(d), "%d/%m/%Y")
  litres <- function(x) paste0(round(x), " L")
  ligne <- function(sel, gravite, controle, detail) {
    if (!any(sel, na.rm = TRUE)) return(NULL)
    sel <- !is.na(sel) & sel
    tibble(GRAVITE = gravite, CONTROLE = controle,
           ID_BRASSIN = b$ID_BRASSIN[sel],
           BIERE = coalesce(b$BOISSON[sel], b$NOM_BRASSIN[sel]),
           DETAIL = detail[sel])
  }
  jours <- function(d) as.numeric(aujourdhui - d)
  en_cours <- !b$BIERE_FINIE
  comptoir <- coalesce(b$VOLUME_BRASSIN, 0)

  # Non relié : ni dans CORRESPONDANCE BIERES, ni vendu en caisse sous ce
  # nom ou un nom proche.
  caisse <- if (is.null(db_produits)) character() else noms_bieres_caisse(db_produits)
  hors_nomen <- if (is.null(nomen)) rep(FALSE, nrow(b))
                else !b$NOM_BRASSIN %in% nomen$NOM_BRASSIN
  res <- list(
    ligne(is.na(b$BOISSON) | (hors_nomen & !b$BOISSON %in% caisse),
          "Alerte", "Nom non relié à la caisse",
          paste0("« ", b$NOM_BRASSIN, " » est absent de CORRESPONDANCE ",
                 "BIERES, et aucun nom proche n'est vendu en caisse : ses ",
                 "ventes ne lui sont pas rattachées.")),

    ligne(en_cours & b$LITRES_VENDUS > 0 &
            jours(b$DT_DERNIERE_VENTE) > seuil_sans_vente,
          "Alerte", paste0("Plus de vente depuis ", seuil_sans_vente, " jours"),
          paste0("Dernière vente le ", fmt(b$DT_DERNIERE_VENTE), " (",
                 jours(b$DT_DERNIERE_VENTE), " j), mais « Bière finie? » ",
                 "est encore FALSE.")),

    ligne(en_cours & comptoir > 0 &
            b$LITRES_VENDUS >= RENDEMENT_COMPTOIR * comptoir,
          "Alerte", "Vide en caisse, pas marqué fini",
          paste0(litres(b$LITRES_VENDUS), " vendus pour ",
                 litres(RENDEMENT_COMPTOIR * comptoir), " utiles (",
                 litres(comptoir), " conditionnés) : la jauge des fûts est à 0.")),

    ligne(en_cours & !is.na(b$DT_CONDI) & !is.na(b$BOISSON) &
            b$LITRES_VENDUS == 0 &
            jours(b$DT_CONDI) >= SEUIL_JOURS_SANS_PREMIERE_VENTE,
          "À vérifier", "Conditionné, jamais vendu",
          paste0("Conditionné le ", fmt(b$DT_CONDI), " (", jours(b$DT_CONDI),
                 " j), aucune vente en caisse : pas encore à la pompe, ou ",
                 "ventes rattachées à un autre brassin.")),

    ligne(comptoir > 0 & b$LITRES_VENDUS > comptoir, "À vérifier",
          "Plus vendu que conditionné",
          paste0(litres(b$LITRES_VENDUS), " vendus pour ", litres(comptoir),
                 " conditionnés : volume mal saisi, ou ventes d'un autre ",
                 "brassin rattachées à celui-ci.")),

    ligne(b$BIERE_FINIE & is.na(b$DT_FIN_SHEET) & is.na(b$DT_DECLA),
          "À vérifier", "Fini sans date de fin",
          rep(paste0("Marqué fini, mais ni date de fin ni date de ",
                     "déclaration : ses ventes courent jusqu'à aujourd'hui."),
              nrow(b))),

    ligne(!is.na(b$DT_FIN_SHEET) & !is.na(b$DT_CONDI) &
            b$DT_FIN_SHEET < b$DT_CONDI,
          "À vérifier", "Fin avant conditionnement",
          paste0("Fin le ", fmt(b$DT_FIN_SHEET), ", conditionné le ",
                 fmt(b$DT_CONDI), ".")),

    ligne(en_cours & is.na(b$DT_CONDI) & !is.na(b$DT_BRASSIN) &
            jours(b$DT_BRASSIN) > SEUIL_JOURS_SANS_CONDI,
          "À vérifier", "Toujours pas conditionné",
          paste0("Brassé le ", fmt(b$DT_BRASSIN), " (", jours(b$DT_BRASSIN),
                 " j), sans date de conditionnement."))
  )

  # Bière maison vendue sans brassin actif : brassin pas encore conditionné
  # dans le classeur, ou marqué fini trop tôt.
  maison <- unique(na.omit(c(b$BOISSON, nomen$BOISSON)))
  if (!is.null(db_produits) && nrow(db_produits) > 0 && length(maison)) {
    orph <- db_produits |>
      filter(CATEGORIE == "BIÈRES", BOISSON %in% maison, is.na(ID_BRASSIN),
             QUANTITE > 0, DATE <= aujourdhui,
             DATE > aujourdhui - FENETRE_VENTES_ORPHELINES) |>
      group_by(BOISSON) |>
      summarise(LITRES = sum(QUANTITE * VOLUME_CL / 100, na.rm = TRUE),
                D1 = min(DATE), D2 = max(DATE), .groups = "drop")
    if (nrow(orph) > 0)
      res <- c(res, list(tibble(
        GRAVITE = ifelse(as.numeric(aujourdhui - orph$D2) <= seuil_sans_vente,
                         "Alerte", "À vérifier"),
        CONTROLE = "Vendue sans brassin en cours",
        ID_BRASSIN = NA_character_,
        BIERE = orph$BOISSON,
        DETAIL = paste0(litres(orph$LITRES), " vendus du ", fmt(orph$D1),
                        " au ", fmt(orph$D2), " sans brassin conditionné ",
                        "et non fini à ces dates."))))
  }

  # Pour mémoire : les noms de caisse rapprochés automatiquement.
  if (!is.null(rapprochement) && nrow(rapprochement) > 0)
    res <- c(res, list(tibble(
      GRAVITE = "Info", CONTROLE = "Nom rapproché automatiquement",
      ID_BRASSIN = NA_character_, BIERE = rapprochement$BOISSON,
      DETAIL = paste0("« ", rapprochement$NOM_CAISSE, " » en caisse est ",
                      "rattaché à « ", rapprochement$BOISSON, " ». À ",
                      "corriger dans la caisse ou dans CORRESPONDANCE ",
                      "BIERES si ce n'est pas la même bière."))))

  out <- bind_rows(res)
  if (nrow(out) == 0)
    return(tibble(GRAVITE = character(), CONTROLE = character(),
                  ID_BRASSIN = character(), BIERE = character(),
                  DETAIL = character()))
  out |>
    arrange(match(GRAVITE, c("Alerte", "À vérifier", "Info")),
            desc(suppressWarnings(as.numeric(ID_BRASSIN))))
}

##### Rapprochement des noms caisse / brassins #####

# Une bière peut porter en caisse un nom un peu différent de celui du
# classeur : « Schieven Architek » en caisse, « Skieven Architek » dans les
# brassins. Sans rapprochement, ses ventes ne trouvent jamais leur brassin.

# Tolérance : part de la longueur du nom qui peut différer (lettres changées,
# ajoutées ou retirées), et jamais moins d'une lettre.
TOLERANCE_NOM_BIERE <- 0.2

# Clé de comparaison : minuscules, sans accents, lettres et chiffres seuls.
cle_nom_biere <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  gsub("[^a-z0-9]", "", tolower(x))
}

# Pour chaque nom de la caisse qui n'est pas déjà le nom d'une bière
# brassée, la bière brassée la plus proche, si elle est assez proche et
# seule à l'être. Une ligne par nom rapproché : NOM_CAISSE -> BOISSON.
rapproche_noms_bieres <- function(noms_caisse, noms_brassins,
                                  tolerance = TOLERANCE_NOM_BIERE) {
  vide <- tibble(NOM_CAISSE = character(), BOISSON = character(),
                 DISTANCE = integer())
  ref <- unique(na.omit(noms_brassins[nzchar(noms_brassins)]))
  cand <- unique(na.omit(noms_caisse[nzchar(noms_caisse)]))
  cand <- setdiff(cand, ref)
  if (!length(ref) || !length(cand)) return(vide)

  cle_ref <- cle_nom_biere(ref)
  cle_cand <- cle_nom_biere(cand)
  d <- utils::adist(cle_cand, cle_ref)
  res <- lapply(seq_along(cand), function(i) {
    if (!nzchar(cle_cand[i])) return(NULL)
    meilleur <- min(d[i, ])
    gagnants <- which(d[i, ] == meilleur)
    # Une seule bière brassée à cette distance : sinon on ne devine pas.
    if (length(unique(ref[gagnants])) != 1) return(NULL)
    seuil <- max(1, floor(tolerance * nchar(cle_cand[i])))
    if (meilleur > seuil) return(NULL)
    tibble(NOM_CAISSE = cand[i], BOISSON = ref[gagnants[1]],
           DISTANCE = as.integer(meilleur))
  })
  out <- bind_rows(res)
  if (nrow(out) == 0) vide else out
}

# Applique le rapprochement aux lignes de bière de la caisse.
renomme_bieres_caisse <- function(db_produits, rapprochement) {
  if (is.null(rapprochement) || nrow(rapprochement) == 0) return(db_produits)
  db_produits |>
    left_join(rapprochement |> select(NOM_CAISSE, BOISSON_BRASSIN = BOISSON),
              by = c("BOISSON" = "NOM_CAISSE")) |>
    mutate(BOISSON = ifelse(CATEGORIE == "BIÈRES" & !is.na(BOISSON_BRASSIN),
                            BOISSON_BRASSIN, BOISSON)) |>
    select(-BOISSON_BRASSIN)
}

# Noms de bière vendus en caisse (lignes BIÈRES avec un volume).
noms_bieres_caisse <- function(db_produits) {
  db_produits |>
    filter(CATEGORIE == "BIÈRES", !is.na(BOISSON), nzchar(BOISSON)) |>
    pull(BOISSON) |>
    unique()
}

##### Filtres #####

filtre_brassins <- function(db, annees = NULL, bieres = NULL, statuts = NULL) {
  if (length(annees))  db <- db |> filter(ANNEE %in% as.numeric(annees))
  if (length(bieres))  db <- db |> filter(coalesce(BOISSON, NOM_BRASSIN) %in% bieres)
  if (length(statuts)) db <- db |> filter(STATUT %in% statuts)
  db
}

# Libellé court d'un brassin, pour les axes et les listes.
libelle_brassin <- function(id, nom) paste0("n°", id, " ", nom)

##### Tuiles #####

kpi_brassins_tiles <- function(db) {
  finis <- db |> filter(STATUT == "Fini", LITRES_VENDUS > 0)
  hl <- sum(db$LITRES_MOUT, na.rm = TRUE) / 100
  vendus <- sum(db$LITRES_VENDUS, na.rm = TRUE)
  rendement <- if (nrow(finis) && sum(finis$LITRES_COMPTOIR, na.rm = TRUE) > 0)
    100 * sum(finis$LITRES_VENDUS) / sum(finis$LITRES_COMPTOIR, na.rm = TRUE)
  else NA
  vie <- if (nrow(finis)) mean(finis$DUREE_VENTE, na.rm = TRUE) else NA
  garde <- mean(db$JOURS_GARDE, na.rm = TRUE)
  eur_l <- if (vendus > 0) sum(db$CA_HTVA, na.rm = TRUE) / vendus else NA
  en_cours <- sum(db$STATUT %in% c("En fermentation", "En garde", "En vente"))
  nb <- function(x, d = 0) ifelse(is.na(x) | is.nan(x), "—",
                                  format(round(x, d), big.mark = ".",
                                         decimal.mark = ","))

  div(
    class = "kpi-grid",
    kpi_tile(nrow(db), "Brassins", COUL_BRUN, "flask",
             sous_titre = paste0(en_cours, " en cours")),
    kpi_tile(paste0(nb(hl, 1), " hL"), "Moût brassé", COUL_AMBRE, "industry"),
    kpi_tile(paste0(nb(vendus), " L"), "Vendus en caisse", COUL_VERT,
             "beer-mug-empty"),
    kpi_tile(format_pct(rendement, 0), "Rendement vendu / conditionné",
             if (is.na(rendement)) "#9e9e9e"
             else couleur_seuil_haut(rendement, 80, 65),
             "percent", sous_titre = "brassins finis"),
    kpi_tile(paste0(nb(vie), " j"), "Durée de vie en vente", "#8d7b68",
             "hourglass-half", sous_titre = paste0("garde moyenne ", nb(garde),
                                                   " j")),
    kpi_tile(if (is.na(eur_l)) "—" else paste0(nb(eur_l, 2), " €"),
             "HTVA par litre vendu", "#8d5b8c", "euro-sign")
  )
}

##### Graphiques #####

fond_transparent <- function(p) p |>
  layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")

# Chronologie : garde en pointillé (brassage -> première vente), vente en
# plein (première -> dernière vente, ou aujourd'hui si ça coule encore).
graph_chronologie_brassins <- function(db, aujourdhui = today()) {
  db <- db |> filter(!is.na(DT_BRASSIN))
  if (nrow(db) == 0)
    return(plotly_empty() |> layout(title = "Aucun brassin"))

  db <- db |>
    arrange(DT_BRASSIN, suppressWarnings(as.numeric(ID_BRASSIN))) |>
    mutate(LIB = libelle_brassin(ID_BRASSIN, coalesce(BOISSON, NOM_BRASSIN)),
           LIB = factor(LIB, levels = rev(unique(LIB))),
           FIN_GARDE = coalesce(DT_PREMIERE_VENTE, DT_CONDI, aujourdhui),
           FIN_VENTE = if_else(STATUT == "Fini",
                               coalesce(DT_DERNIERE_VENTE, DT_FIN), aujourdhui),
           COUL = unname(COULEURS_STATUT_BRASSIN[STATUT]))
  vente <- db |> filter(!is.na(DT_PREMIERE_VENTE))

  p <- plot_ly(height = max(320, 18 * nrow(db) + 90)) |>
    add_segments(data = db, x = ~DT_BRASSIN, xend = ~FIN_GARDE,
                 y = ~LIB, yend = ~LIB, name = "Fermentation & garde",
                 line = list(color = "#d3c0ac", width = 4, dash = "dot"),
                 hovertemplate = ~paste0(LIB, "<br>Brassé le ",
                                         format(DT_BRASSIN, "%d/%m/%y"),
                                         "<br>Garde : ", coalesce(JOURS_GARDE, NA),
                                         " j<extra></extra>"))
  for (s in intersect(STATUTS_BRASSIN, unique(vente$STATUT))) {
    sub <- vente |> filter(STATUT == s)
    p <- p |> add_segments(
      data = sub, x = ~DT_PREMIERE_VENTE, xend = ~FIN_VENTE, y = ~LIB, yend = ~LIB,
      name = s, line = list(color = COULEURS_STATUT_BRASSIN[[s]], width = 9),
      hovertemplate = ~paste0(LIB, "<br>En vente du ",
                              format(DT_PREMIERE_VENTE, "%d/%m/%y"), " au ",
                              format(FIN_VENTE, "%d/%m/%y"), "<br>",
                              round(LITRES_VENDUS), " L vendus<extra></extra>"))
  }
  p |>
    layout(xaxis = list(title = ""), yaxis = list(title = "", tickfont = list(size = 10)),
           legend = list(orientation = "h", y = 1.02, yanchor = "bottom"),
           shapes = list(list(type = "line", x0 = aujourdhui, x1 = aujourdhui,
                              y0 = 0, y1 = 1, yref = "paper",
                              line = list(color = "#c0392b", dash = "dash",
                                          width = 1)))) |>
    fond_transparent()
}

# Courbes d'écoulement des brassins d'une même bière : % du volume vendu
# selon les jours depuis la mise en vente.
courbes_ecoulement <- function(db_bieres, db_brassins, biere) {
  ids <- db_brassins |> filter(BOISSON == biere) |> pull(ID_BRASSIN)
  if (!length(ids) || is.null(db_bieres))
    return(tibble(ID_BRASSIN = character(), LIB = character(),
                  JOUR = numeric(), PCT = numeric(), LITRES = numeric()))
  vol <- db_brassins |> filter(ID_BRASSIN %in% ids) |>
    select(ID_BRASSIN, NOM_BRASSIN, VOLUME_BRASSIN)

  db_bieres |>
    filter(ID_BRASSIN %in% ids, !is.na(DATE), coalesce(VOLUME_JOUR, 0) > 0) |>
    select(ID_BRASSIN, DATE, VOLUME_JOUR) |>
    left_join(vol, by = "ID_BRASSIN") |>
    arrange(ID_BRASSIN, DATE) |>
    group_by(ID_BRASSIN) |>
    mutate(JOUR = as.numeric(DATE - min(DATE)),
           LITRES = cumsum(VOLUME_JOUR),
           PCT = ifelse(VOLUME_BRASSIN > 0, 100 * LITRES / VOLUME_BRASSIN,
                        NA_real_)) |>
    ungroup() |>
    mutate(LIB = paste0("n°", ID_BRASSIN, " (", format(DATE - JOUR, "%m/%Y"), ")")) |>
    group_by(ID_BRASSIN) |>
    mutate(LIB = first(LIB)) |>
    ungroup()
}

graph_ecoulement_brassins <- function(courbes) {
  if (is.null(courbes) || nrow(courbes) == 0)
    return(plotly_empty() |> layout(title = "Aucune vente pour cette bière"))
  libs <- unique(courbes$LIB[order(suppressWarnings(as.numeric(courbes$ID_BRASSIN)))])
  pal <- setNames(grDevices::colorRampPalette(
    c("#d3c0ac", COUL_AMBRE, COUL_BRUN))(length(libs)), libs)

  p <- plot_ly()
  for (l in libs) {
    sub <- courbes |> filter(LIB == l)
    p <- p |> add_lines(
      data = sub, x = ~JOUR, y = ~PCT, name = l,
      line = list(color = pal[[l]], width = if (l == last(libs)) 3.5 else 2),
      hovertemplate = ~paste0(LIB, "<br>Jour ", JOUR, " : ", round(LITRES),
                              " L (", round(PCT), " %)<extra></extra>"))
  }
  p |>
    layout(xaxis = list(title = "Jours depuis la mise en vente"),
           yaxis = list(title = "% du volume conditionné vendu",
                        rangemode = "tozero"),
           legend = list(orientation = "h", y = 1.02, yanchor = "bottom"),
           shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper",
                              y0 = 100 * RENDEMENT_COMPTOIR,
                              y1 = 100 * RENDEMENT_COMPTOIR,
                              line = list(color = "#c0392b", dash = "dot",
                                          width = 1)))) |>
    fond_transparent()
}

# Bilan matière : où est passé le moût de chaque brassin.
graph_bilan_matiere <- function(db, n_max = 30) {
  db <- db |> filter(!is.na(LITRES_MOUT), LITRES_MOUT > 0,
                     STATUT != "En fermentation")
  if (nrow(db) == 0)
    return(plotly_empty() |> layout(title = "Aucun brassin conditionné"))
  db <- db |>
    arrange(desc(DT_BRASSIN)) |> slice_head(n = n_max) |>
    arrange(DT_BRASSIN) |>
    mutate(LIB = libelle_brassin(ID_BRASSIN, coalesce(BOISSON, NOM_BRASSIN)),
           LIB = factor(LIB, levels = rev(LIB)),
           VENDU = pmin(LITRES_VENDUS, coalesce(LITRES_COMPTOIR, LITRES_VENDUS)),
           RESTANT = ifelse(STATUT == "Fini", 0, LITRES_NON_VENDU),
           NON_TRACE = ifelse(STATUT == "Fini", LITRES_NON_VENDU, 0))

  barre <- function(p, col, nom, couleur) p |> add_bars(
    x = db[[col]], y = ~LIB, name = nom, orientation = "h",
    marker = list(color = couleur),
    text = paste0(nom, " : ", round(db[[col]]), " L"),
    hovertemplate = "%{y}<br>%{text}<extra></extra>", textposition = "none")

  plot_ly(db, height = max(320, 20 * nrow(db) + 90)) |>
    barre("VENDU", "Vendu en caisse", COUL_VERT) |>
    barre("RESTANT", "Restant au comptoir", "#a9c3a8") |>
    barre("NON_TRACE", "Non tracé (offerts, purges, mousse)", COUL_AMBRE) |>
    barre("LITRES_HORS_COMPTOIR", "Bouteilles & BA", "#2980b9") |>
    barre("LITRES_PERTE_PROD", "Pertes de production", "#c0392b") |>
    layout(barmode = "stack", xaxis = list(title = "Litres de moût"),
           yaxis = list(title = "", tickfont = list(size = 10)),
           legend = list(orientation = "h", y = 1.02, yanchor = "bottom")) |>
    fond_transparent()
}

# Production et consommation par mois, en hL.
production_conso_mois <- function(db_brassins, db_bieres) {
  prod <- db_brassins |>
    filter(!is.na(DT_BRASSIN)) |>
    group_by(MOIS = floor_date(DT_BRASSIN, "month")) |>
    summarise(HL_BRASSES = sum(LITRES_MOUT, na.rm = TRUE) / 100,
              NB_BRASSINS = n(), .groups = "drop")
  conso <- if (is.null(db_bieres)) tibble(MOIS = as.Date(character()),
                                          HL_VENDUS = numeric())
  else db_bieres |>
    filter(!is.na(DATE), !is.na(ID_BRASSIN)) |>
    group_by(MOIS = floor_date(DATE, "month")) |>
    summarise(HL_VENDUS = sum(VOLUME_JOUR, na.rm = TRUE) / 100, .groups = "drop")
  full_join(prod, conso, by = "MOIS") |>
    mutate(across(c(HL_BRASSES, HL_VENDUS), ~coalesce(., 0)),
           NB_BRASSINS = coalesce(NB_BRASSINS, 0L)) |>
    arrange(MOIS)
}

graph_production_conso <- function(pc) {
  if (is.null(pc) || nrow(pc) == 0)
    return(plotly_empty() |> layout(title = "Aucune donnée"))
  plot_ly(pc) |>
    add_bars(x = ~MOIS, y = ~HL_BRASSES, name = "Moût brassé",
             marker = list(color = COUL_AMBRE),
             hovertemplate = ~paste0(format(MOIS, "%m/%Y"), "<br>",
                                     round(HL_BRASSES, 1), " hL brassés (",
                                     NB_BRASSINS, " brassins)<extra></extra>")) |>
    add_lines(x = ~MOIS, y = ~HL_VENDUS, name = "Bière maison vendue",
              line = list(color = COUL_BRUN, width = 2.5),
              hovertemplate = ~paste0(format(MOIS, "%m/%Y"), "<br>",
                                      round(HL_VENDUS, 1),
                                      " hL vendus<extra></extra>")) |>
    layout(xaxis = list(title = ""), yaxis = list(title = "hL"),
           legend = list(orientation = "h")) |>
    fond_transparent()
}

# La carte des recettes : alcool × amertume, la taille dit la vitesse de vente.
graph_recettes <- function(db) {
  db <- db |> filter(!is.na(ALC), !is.na(IBU), ALC > 0)
  if (nrow(db) == 0)
    return(plotly_empty() |> layout(title = "Aucune fiche technique remplie"))
  db <- db |>
    mutate(STYLE = coalesce(STYLE, "Sans style"),
           TAILLE = 8 + 3 * sqrt(coalesce(LITRES_PAR_JOUR, 0)),
           LIB = libelle_brassin(ID_BRASSIN, coalesce(BOISSON, NOM_BRASSIN)))
  styles <- sort(unique(db$STYLE))
  pal <- setNames(grDevices::colorRampPalette(
    c(COUL_BRUN, COUL_AMBRE, "#5B7B5A", "#2980b9", "#8d5b8c"))(length(styles)),
    styles)

  plot_ly(db, x = ~ALC, y = ~IBU, color = ~STYLE, colors = pal,
          type = "scatter", mode = "markers",
          marker = list(size = ~TAILLE, opacity = 0.8,
                        line = list(color = "#ffffff", width = 1)),
          hovertemplate = ~paste0(LIB, " — ", STYLE, "<br>",
                                  round(ALC, 1), " % alc., ", IBU, " IBU<br>",
                                  ifelse(is.na(LITRES_PAR_JOUR), "pas encore vendu",
                                         paste0(round(LITRES_PAR_JOUR, 1),
                                                " L / jour")),
                                  "<extra></extra>")) |>
    layout(xaxis = list(title = "% alcool"), yaxis = list(title = "IBU visé"),
           legend = list(orientation = "h", y = 1.02, yanchor = "bottom")) |>
    fond_transparent()
}

##### Fiche technique #####

fiche_technique_brassin <- function(db, id) {
  f <- db |> filter(ID_BRASSIN == id)
  if (nrow(f) != 1) return(div(class = "text-muted small", "Choisir un brassin."))
  f <- as.list(f)
  v <- function(x, suffixe = "", d = 1) {
    if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
    if (is.numeric(x)) x <- format(round(x, d), decimal.mark = ",",
                                   big.mark = ".", nsmall = 0)
    paste0(x, suffixe)
  }
  d <- function(x) if (is.na(x)) "—" else format(x, "%d/%m/%Y")
  item <- function(lib, val) div(class = "brassin-item",
                                 div(class = "brassin-lib", lib),
                                 div(class = "brassin-val", val))
  bloc <- function(titre, ...) div(class = "brassin-bloc",
                                   div(class = "brassin-bloc-titre", titre),
                                   div(class = "brassin-grille", ...))

  tagList(
    div(class = "brassin-entete",
        span(class = "brassin-titre",
             paste0("n°", f$ID_BRASSIN, " — ", f$NOM_BRASSIN)),
        HTML(pastille(f$STATUT, COULEURS_STATUT_BRASSIN[[f$STATUT]])),
        if (!is.na(f$STYLE)) span(class = "text-muted", f$STYLE)),
    bloc("Calendrier",
         item("Brassage", d(f$DT_BRASSIN)),
         item("Conditionnement", d(f$DT_CONDI)),
         item("Garde", v(f$JOURS_GARDE, " j", 0)),
         item("Première vente", d(f$DT_PREMIERE_VENTE)),
         item("Dernière vente", d(f$DT_DERNIERE_VENTE)),
         item("Fin (classeur)", d(f$DT_FIN_SHEET))),
    bloc("Recette",
         item("OG", v(f$OG, "", 3)), item("FG", v(f$FG, "", 3)),
         item("Alcool", v(f$ALC, " %")), item("°Plato", v(f$PLATO)),
         item("IBU visé", v(f$IBU, "", 0)), item("BU/GU", v(f$BU_GU, "", 2)),
         item("Houblon", v(f$HOUBLON)), item("Dry hop",
           if (is.na(f$DRY_HOP)) "—" else paste0(f$DRY_HOP, " (",
                                                 v(f$DRY_HOP_KG, " kg"), ")")),
         item("Ébullition", v(f$EBULLITION_MIN, " min", 0)),
         item("Sucre", v(f$SUCRE_KG, " kg")),
         item("pH empattage", v(f$PH_EMPATTAGE, "", 2)),
         item("Cl/SO4", v(f$CL_SO4, "", 2))),
    bloc("Cave",
         item("Fermenteur", v(f$FERMENTEUR)),
         item("T° fermentation", v(f$TEMP_FERM, " °C", 0)),
         item("Tank", v(f$TANK))),
    bloc("Volumes & ventes",
         item("Moût", v(f$LITRES_MOUT, " L", 0)),
         item("Conditionné", v(f$LITRES_COMPTOIR, " L", 0)),
         item("Vendu", v(f$LITRES_VENDUS, " L", 0)),
         item("Vendu / conditionné", v(f$PCT_VENDU, " %", 0)),
         item("Durée en vente", v(f$DUREE_VENTE, " j", 0)),
         item("Rythme", v(f$LITRES_PAR_JOUR, " L / jour")),
         item("CA HTVA", format_CA(f$CA_HTVA, -1)),
         item("€ HTVA / L", v(f$EUR_PAR_LITRE, " €", 2))),
    if (!is.na(f$COMMENTAIRE_BRASSAGE) || !is.na(f$AJOUT_GARDE) ||
        !is.na(f$COMMENTAIRE_BIERE))
      div(class = "brassin-bloc",
          div(class = "brassin-bloc-titre", "Notes"),
          if (!is.na(f$COMMENTAIRE_BRASSAGE))
            p(class = "small", tags$b("Brassage : "), f$COMMENTAIRE_BRASSAGE),
          if (!is.na(f$AJOUT_GARDE))
            p(class = "small", tags$b("En garde : "), f$AJOUT_GARDE),
          if (!is.na(f$COMMENTAIRE_BIERE))
            p(class = "small", tags$b("Bière : "), f$COMMENTAIRE_BIERE))
  )
}

##### Tableaux #####

table_brassins <- function(db) {
  if (is.null(db) || nrow(db) == 0) return(tibble(`N°` = character()))
  nb <- function(x, d = 0) ifelse(is.na(x), "—",
                                  format(round(x, d), decimal.mark = ",",
                                         big.mark = ".", trim = TRUE))
  db |>
    arrange(desc(DT_BRASSIN)) |>
    transmute(
      `N°`            = ID_BRASSIN,
      Bière           = coalesce(BOISSON, NOM_BRASSIN),
      Style           = coalesce(STYLE, ""),
      Statut          = pastille(STATUT, unname(COULEURS_STATUT_BRASSIN[STATUT])),
      Brassé          = ifelse(is.na(DT_BRASSIN), "—", format(DT_BRASSIN, "%d/%m/%Y")),
      Garde           = ifelse(is.na(JOURS_GARDE), "—", paste0(JOURS_GARDE, " j")),
      `% alc.`        = nb(ALC, 1),
      IBU             = nb(IBU),
      `Conditionné`   = ifelse(is.na(LITRES_COMPTOIR), "—",
                               paste0(nb(LITRES_COMPTOIR), " L")),
      Vendu           = paste0(nb(LITRES_VENDUS), " L"),
      `Vendu %`       = format_pct(PCT_VENDU, 0),
      `En vente`      = ifelse(is.na(DUREE_VENTE), "—", paste0(DUREE_VENTE, " j")),
      `L / jour`      = nb(LITRES_PAR_JOUR, 1),
      `CA HTVA`       = format_CA(CA_HTVA, -1),
      `€ / L`         = nb(EUR_PAR_LITRE, 2),
      !!col_tri("N°")          := suppressWarnings(as.numeric(ID_BRASSIN)),
      !!col_tri("Brassé")      := as.numeric(DT_BRASSIN),
      !!col_tri("Garde")       := JOURS_GARDE,
      !!col_tri("% alc.")      := ALC,
      !!col_tri("IBU")         := IBU,
      !!col_tri("Conditionné") := LITRES_COMPTOIR,
      !!col_tri("Vendu")       := LITRES_VENDUS,
      !!col_tri("Vendu %")     := PCT_VENDU,
      !!col_tri("En vente")    := DUREE_VENTE,
      !!col_tri("L / jour")    := LITRES_PAR_JOUR,
      !!col_tri("CA HTVA")     := CA_HTVA,
      !!col_tri("€ / L")       := EUR_PAR_LITRE
    )
}

table_controles_brassins <- function(ctrl) {
  if (is.null(ctrl) || nrow(ctrl) == 0)
    return(tibble(Gravité = character(), Contrôle = character(),
                  Brassin = character(), Bière = character(),
                  Détail = character()))
  ctrl |>
    transmute(Gravité  = pastille(GRAVITE,
                                  ifelse(GRAVITE == "Alerte", COUL_ROUGE,
                                  ifelse(GRAVITE == "Info", "#8d7b68",
                                         COUL_AMBRE))),
              Contrôle = CONTROLE,
              Brassin  = ifelse(is.na(ID_BRASSIN), "—", paste0("n°", ID_BRASSIN)),
              Bière    = BIERE,
              Détail   = DETAIL)
}
