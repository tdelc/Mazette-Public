library(shiny)
library(bslib)
library(shinyjs)
library(shinyWidgets)
library(plotly)
library(DT)

#### Palette Mazette (d'après mazette.brussels) ####

MZ_BRUN  <- "#732c02"
MZ_AMBRE <- "#d98236"
MZ_CREME <- "#f2efe6"
MZ_NOIR  <- "#260b01"

#### Thème ####

theme_mazette_ui <- bs_theme(
  version = 5,
  bg = "#ffffff",
  fg = MZ_NOIR,
  primary = MZ_BRUN,
  secondary = MZ_AMBRE,
  base_font = font_google("Inter"),
  heading_font = font_google("Bricolage Grotesque"),
  "border-radius" = "0.7rem",
  "body-bg" = MZ_CREME
)

# #### Constructeurs d'interface ####
# Un constructeur ui_*() par onglet ; `ui` est assemblé tout en bas.

# Une feuille de style versionnée par sa date de modification, pour que le
# navigateur ne garde pas une copie périmée.
feuille_versionnee <- function(fichier, dossier = "www") {
  v <- suppressWarnings(as.integer(file.mtime(file.path(dossier, fichier))))
  if (is.na(v)) fichier else paste0(fichier, "?v=", v)
}

# En-tête « application installable » : le manifest pour Android,
# apple-touch-icon pour iOS. Chemins RELATIFS : Posit Connect sert l'app
# sous /content/<id>/.
entete_application <- function() {
  tags$head(
    tags$link(rel = "manifest", href = feuille_versionnee("manifest.webmanifest")),
    tags$link(rel = "icon", type = "image/png", sizes = "192x192",
              href = feuille_versionnee("icone-192.png")),
    tags$link(rel = "apple-touch-icon", href = feuille_versionnee("apple-touch-icon.png")),
    tags$meta(name = "theme-color", content = "#732c02"),
    tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
    # "default" : "black-translucent" passerait le contenu sous la barre d'état.
    tags$meta(name = "apple-mobile-web-app-status-bar-style", content = "default"),
    tags$meta(name = "apple-mobile-web-app-title", content = "Mazette"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  )
}

ui_login <- function() {
  div(
    class = "login-wrap",
    card(
      class = "login-card",
      card_header(span(class = "brand-title", 
                       img(src = "mazette.png", height = 30, width = 30),
                       
                       "MAZETTE")),
      card_body(
        p("Tableau de bord", class = "text-muted mb-3"),
        div(textOutput("text_log"), style = "color:#c0392b; min-height: 1.2em;"),
        textInput("identifiant", "Identifiant", ""),
        passwordInput("password", "Mot de passe", ""),
        actionButton("boutton_log", "Entrer", class = "btn-primary w-100")
      )
    )
  )
}

ui_app <- function() {
  navset_bar(
    title = span(class = "brand-title", 
                 img(src = "mazette-blanc.png", height = 30, width = 30)),
    id = "nav",
    fillable = FALSE,
    # Un seul onglet part avec la page ; les autres sont insérés après la
    # connexion, selon les droits (server.R).
    panneau_onglet(ONGLET_DEPART),
    nav_spacer(),
    # La date des données, avant le nom de la personne (cf. R/fraicheur.R).
    nav_item(uiOutput("badge_fraicheur", inline = TRUE)),
    nav_item(uiOutput("badge_utilisateur", inline = TRUE)),
    nav_item(
      radioGroupButtons("unite_tva", label = NULL,
                        choices = c("HTVA", "TVAC"), selected = "HTVA",
                        size = "sm", status = "outline-secondary")
    )
  )
}

# Confrontation des trois sources d'heures et de coût du travail : rien que
# des chiffres et leurs écarts.
ui_travail_sources <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Sources", width = 330,
      radioButtons("src_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      sliderInput("src_nb", "Périodes affichées", min = 6, max = 48,
                  value = 24, step = 1, ticks = FALSE),
      hr(),
      div(class = "small text-muted",
          tags$b("Paie (ONSS)"), " : le coût employeur réel et les heures",
          " réellement travaillées, ventilés par secteur, au grain mois ×",
          " travailleur. La meilleure des trois sur ces deux grandeurs — elle",
          " mesure là où les autres estiment.", tags$br(), tags$br(),
          tags$b("Horeko"), " : le pointage. Seule source au grain jour ×",
          " secteur × créneau, donc la seule qui sache dire « samedi soir ».",
          " Son coût est une estimation : un taux horaire par type de contrat.",
          tags$br(), tags$br(),
          tags$b("Comptabilité"), " : le coût vrai au centime, mais un total",
          " mensuel sans aucune ventilation. Elle ne connaît pas les heures.",
          tags$br(), tags$br(),
          "Ailleurs dans le dashboard, la paie fait autorité sur le total du",
          " mois et du secteur ; Horeko ne sert plus qu'à le répartir sur les",
          " jours et les créneaux.")
    ),
    uiOutput("src_alerte_onss", class = "zone-alerte"),
    uiOutput("src_alerte_manque", class = "zone-alerte"),
    uiOutput("src_kpi"),
    card(
      full_screen = TRUE,
      card_header("Heures par mois, selon la source"),
      plotlyOutput("src_heures", height = "340px"),
      div(class = "small text-muted",
          "La comptabilité est absente de ce graphique : elle ne mesure aucune",
          " heure. Deux courbes qui se suivent racontent la même histoire ;",
          " deux courbes qui divergent signalent un pointage incomplet.")
    ),
    card(
      full_screen = TRUE,
      card_header("Coût du travail par mois, selon la source"),
      plotlyOutput("src_cout", height = "340px"),
      div(class = "small text-muted",
          "Le seul endroit du dashboard où les trois sources se comparent sur",
          " la même grandeur et le même axe. L'écart entre Horeko et la paie",
          " est structurel — pécules, provisions, charges patronales réelles,",
          " personnel non pointé.")
    ),
    card(
      full_screen = TRUE,
      card_header("Écart à la paie, en part de la paie"),
      plotlyOutput("src_ecart", height = "320px"),
      div(class = "small text-muted",
          "Le graphique qui compte : un écart ", tags$b("constant"), " est une",
          " différence de périmètre, et on peut vivre avec. Un écart qui ",
          tags$b("dérive"), " est un problème de données.")
    ),
    card(
      full_screen = TRUE,
      card_header("Ventilation par secteur : paie contre Horeko"),
      plotlyOutput("src_secteurs", height = "330px"),
      div(class = "small text-muted",
          "Un total mensuel identique peut cacher deux ventilations opposées —",
          " et c'est justement la ventilation qu'on est venu chercher dans la",
          " paie.")
    ),
    card(
      full_screen = TRUE,
      card_header("Mois par mois, toutes sources"),
      DTOutput("src_table"),
      div(class = "small text-muted mt-1",
          "Les écarts sont donnés en euros et en pour cent : 3 000 € ne se",
          " jugent pas sans savoir s'ils portent sur 20 000 € ou 200 000 €.")
    ),
    card(
      full_screen = TRUE,
      card_header("Heures de paie sans pointage en face"),
      DTOutput("src_non_rattache"),
      div(class = "small text-muted mt-1",
          "Un secteur présent dans la paie mais absent du pointage ce mois-là",
          " n'a aucun jour auquel se rattacher. Ces heures comptent dans les",
          " totaux ci-dessus, mais pas dans le détail journalier du volet",
          " Pilotage. La liste doit rester courte.")
    )
  )
}

ui_planning <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Planning",
      width = 300,
      sliderInput("plan_horizon", "Horizon (jours à venir)",
                  min = 7, max = 42, value = 21, step = 7, ticks = FALSE),
      sliderInput("plan_ref_semaines", "Semaines de référence",
                  min = 2, max = 16, value = 8, step = 1, ticks = FALSE),
      hr(),
      div(class = "small text-muted",
          tags$b("Heures de service"), " : seules les heures variables sont",
          " comparées, comme dans l'onglet Travail. Les heures hors service",
          " (transfo, brasserie, support) suivent la production, pas la",
          " fréquentation : elles sont données en survol, jour par jour.",
          tags$br(),
          "Le ", tags$b("lundi"), " est un jour de fermeture : les heures que",
          " l'équipe de salle y passe sont de la préparation, pas du service.",
          " Elles comptent donc comme heures fixes, et apparaissent en survol",
          " sous « Service (jour fermé) ».",
          tags$br(), tags$br(),
          tags$b("Heures habituelles"), " : la médiane des heures de service",
          " posées le même jour de semaine, sur les semaines de référence. Un",
          " samedi se compare à un samedi.", tags$br(), tags$br(),
          tags$b("CA habituel"), " : la médiane du chiffre d'affaires du même",
          " jour de semaine, sur les mêmes semaines de référence. Un jeudi se",
          " compare à un jeudi.", tags$br(), tags$br(),
          tags$b("Les couverts réservés"), " sont donnés en survol : ils",
          " expliquent souvent pourquoi on met plus de monde, sans entrer",
          " dans le calcul.", tags$br(), tags$br(),
          tags$b("Sans coût du travail"), ", ce volet dit si un planning est",
          " inhabituel et si l'objectif est couvert — pas s'il est rentable",
          " en euros de marge.")
    ),
    uiOutput("plan_alerte"),
    uiOutput("plan_kpi"),
    card(
      full_screen = TRUE,
      card_header("Combien d'heures de service, comparé à d'habitude ?"),
      plotlyOutput("plan_heures", height = "330px"),
      div(class = "small text-muted",
          "Barre : les heures de service planifiées. Trait orange : ce qu'on",
          " met habituellement ce jour-là. En ambre au-delà de +10 %.",
          " Survolez pour les heures hors service prévues et les couverts",
          " déjà réservés.")
    ),
    card(
      full_screen = TRUE,
      card_header("L'objectif est-il à portée, vu ce que ce jour rapporte ?"),
      plotlyOutput("plan_rentabilite", height = "330px"),
      div(class = "small text-muted",
          "Barre : le CA que ce jour de semaine rapporte habituellement.",
          " Trait noir : l'objectif du jour. Verte, la barre passe l'objectif ;",
          " rouge, elle reste dessous. Survolez pour les heures de service",
          " posées et le CA par heure que l'objectif imposerait.")
    ),
    card(
      full_screen = TRUE, height = "440px",
      card_header("Détail jour par jour"),
      DTOutput("plan_table")
    )
  )
}

# Onglet « Travail » : le pilotage (heures, productivité, créneaux) et la
# confrontation des sources.
ui_travail <- function() {
  navset_card_tab(
    id = "travail_tabs",
    nav_panel(
      title = "Pilotage",
      icon = icon("gauge-high"),
      ui_travail_pilotage()
    ),
    nav_panel(
      title = "Sources",
      icon = icon("layer-group"),
      ui_travail_sources()
    ),
    nav_panel(
      title = "Planning",
      icon = icon("calendar-days"),
      ui_planning()
    )
  )
}

ui_travail_pilotage <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Travail", width = 300,
      # La granularité d'abord ; pas de semaine (la comptabilité est mensuelle).
      radioButtons("trav_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      selectizeInput("trav_periodes", "Périodes à inclure", choices = NULL,
                     multiple = TRUE,
                     options = list(plugins = list("remove_button"),
                                    placeholder = "Choisir une ou plusieurs périodes")),
      hr(),
      div(class = "small text-muted",
          tags$b("Coût variable"), " : le service. Il suit l'ouverture — un",
          " créneau de plus, des heures de plus.", tags$br(), tags$br(),
          tags$b("Coût fixe"), " : tout le reste (transformation, brasserie,",
          " support). Il ne suit pas l'ouverture d'un créneau ; « fixe » au",
          " sens du pilotage, pas au sens comptable.", tags$br(), tags$br(),
          tags$b("CA par heure"), " : rapporté aux seules heures de service.",
          " Le rapporter au total mélangerait l'ouverture et la structure.",
          tags$br(), tags$br(),
          tags$b("Source"), " : heures et coûts viennent de la ",
          tags$b("paie"), " dès qu'elle couvre le mois. Elle mesure le coût",
          " employeur réel et les heures réellement travaillées, ventilés par",
          " secteur.", tags$br(),
          "Horeko ne sert alors qu'à les ", tags$b("répartir"), " sur les",
          " jours et les créneaux, qu'elle seule connaît ; son estimation",
          " reste affichée à côté dans le tableau de décomposition, et la",
          " colonne « Source » dit ce qui a servi.", tags$br(),
          "Le total comptable est le troisième repère : l'écart entre les",
          " trois est normal, c'est sa ", tags$b("dérive"), " qui compte. Le",
          " sous-onglet ", tags$i("Sources"), " les confronte mois par mois.")
    ),
    uiOutput("trav_kpi"),
    card(
      full_screen = TRUE,
      card_header("Heures posées et productivité"),
      plotlyOutput("trav_productivite", height = "360px"),
      div(class = "small text-muted",
          "Les barres empilent les heures variables et fixes. La courbe donne",
          " le CA par heure de service, en pointillé sa moyenne sur la",
          " fenêtre. ", tags$b("Cliquez une barre"), " pour en détailler les",
          " heures ci-dessous.")
    ),
    card(
      full_screen = TRUE, height = "460px",
      card_header(textOutput("trav_decomp_titre", inline = TRUE)),
      DTOutput("trav_heures_decomp"),
      div(class = "small text-muted mt-1",
          tags$b("Heures"), " et ", tags$b("Coût"), " sont les valeurs retenues",
          " — la paie quand elle couvre le mois, Horeko sinon, et la colonne ",
          tags$b("Source"), " le dit. ", tags$b("Coût Horeko"), " donne",
          " l'estimation d'origine à côté : c'est le seul endroit où l'écart",
          " entre les deux se lit par secteur.", tags$br(),
          "Les trois totaux du bas portent chacun ses propres chiffres. La",
          " comptabilité n'a pas d'heures — elle enregistre la paie, pas le",
          " temps. L'écart entre les sources est normal ; c'est sa ",
          tags$b("dérive"), " qui est un signal.")
    ),
    card(
      full_screen = TRUE,
      card_header(
        div(class = "d-flex flex-wrap gap-3 align-items-center justify-content-between",
            span("Créneaux types"),
            # Le sélecteur qui ne pilote que cette carte vit dans la carte.
            div(class = "flex-shrink-0",
                selectInput("cren_indicateur", NULL,
                            c("CA par heure de service" = "CA_PAR_HEURE",
                              "CA moyen par ouverture"  = "CA_moyen",
                              "Coût variable / CA"      = "RATIO_VARIABLE"),
                            selected = "CA_PAR_HEURE", width = "260px")))),
      plotlyOutput("cren_heatmap", height = "330px"),
      div(class = "small text-muted",
          "Chaque créneau est ramené à une ", tags$b("ouverture type"),
          " pour comparer les jours à armes égales.")
    ),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = 6),
      card(full_screen = TRUE,
           card_header("CA et heures par ouverture"),
           plotlyOutput("cren_nuage", height = "330px")),
      card(full_screen = TRUE,
           card_header("Classement par productivité"),
           plotlyOutput("cren_classement", height = "330px"))
    ),
    card(
      full_screen = TRUE,
      card_header("Détail des créneaux"),
      DTOutput("cren_table")
    )
  )
}

ui_reservations <- function() {
  navset_card_tab(
    id = "resa_tabs",
    nav_panel(
      title = "À venir",
      icon = icon("clock"),
      uiOutput("resa_kpi_prochaines"),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(7, 5)),
        card(
          full_screen = TRUE,
          card_header("Couverts réservés par jour"),
          radioButtons("resa_agenda_par", NULL,
                       c("Salle / terrasse" = "lieu", "Midi / soir" = "creneau"),
                       selected = "creneau", inline = TRUE),
          plotlyOutput("resa_agenda", height = "320px")
        ),
        card(
          full_screen = TRUE,
          card_header("Prochaines réservations"),
          DTOutput("resa_prochaines")
        )
      )
    ),
    nav_panel(
      title = "Statistiques",
      icon = icon("chart-simple"),
      layout_sidebar(
        sidebar = sidebar(
          title = "Période analysée", width = 290,
          dateRangeInput("resa_periode", NULL, start = NULL, end = NULL,
                         separator = " → ", language = "fr",
                         weekstart = 1, format = "dd/mm/yyyy"),
          radioButtons("resa_par", "Répartir par",
                       c("Salle / terrasse" = "lieu", "Midi / soir" = "creneau",
                         "Taille de groupe" = "taille"), selected = "lieu"),
          hr(),
          div(class = "small text-muted",
              "On mesure des",
              " réservations ", tags$b("enregistrées"), ", pas de présences",
              " constatées. Aucun taux de no-show n'est calculable.")
        ),
        uiOutput("resa_kpi_stats"),
        card(
          full_screen = TRUE,
          card_header("Heures d'arrivée"),
          plotlyOutput("resa_heures", height = "320px")
        ),
        card(
          full_screen = TRUE,
          card_header("Jours de semaine et tailles de groupe"),
          plotlyOutput("resa_jours", height = "340px")
        )
      )
    ),
    nav_panel(
      title = "Historique",
      icon = icon("clock-rotate-left"),
      layout_columns(
        fill = FALSE, col_widths = breakpoints(sm = 12, md = c(4, 8)),
        radioButtons("resa_unite", "Granularité",
                     c("Par semaine" = "semaine", "Par mois" = "mois"),
                     selected = "mois", inline = TRUE),
        div()
      ),
      card(
        full_screen = TRUE,
        card_header("Couverts réservés par lieu, et taille moyenne des groupes"),
        plotlyOutput("resa_historique", height = "360px")
      ),
      card(
        full_screen = TRUE,
        card_header("Détail par période"),
        DTOutput("resa_table_histo")
      )
    ),
    nav_panel(
      title = "Réservations et CA",
      icon = icon("link"),
      uiOutput("resa_kpi_ca"),
      card(
        full_screen = TRUE,
        card_header("CA du jour selon les couverts réservés"),
        plotlyOutput("resa_ca_nuage", height = "400px"),
        div(class = "small text-muted",
            "Chaque point est un jour d'ouverture. La réservation ne couvre",
            " qu'une part de la clientèle : la pente mesure ce qu'un couvert",
            " réservé apporte au CA du jour, pas le remplissage de la salle.",
            tags$br(),
            "La corrélation n'est pas la causalité — un samedi soir attire à la",
            " fois plus de réservations et plus de passage.")
      ),
      card(
        full_screen = TRUE,
        card_header("Jours les mieux réservés"),
        DTOutput("resa_ca_table")
      )
    )
  )
}

ui_comparaison <- function() {
  tagList(
    card(min_height = "300px",
      card_header("Périodes à comparer"),
      layout_columns(
        fill = FALSE, col_widths = breakpoints(sm = 12, md = c(4, 8)),
        radioButtons("comp_unite", "Comparer par",
                     c("Semaine" = "semaine", "Mois" = "mois", "Année" = "annee"),
                     selected = "mois", inline = TRUE),
        selectizeInput("comp_periodes", "Périodes", choices = NULL,
                       multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"),
                                      placeholder = "Choisir des périodes…"))
      )
    ),
    card(
      full_screen = TRUE,
      card_header("Chiffre d'affaires par période"),
      plotlyOutput("comp_graph", height = "400px"),
      legende_objectif(),
      div(class = "small text-muted mt-1",
          "La marge d'exploitation n'apparaît",
          " que là où la comptabilité du mois est disponible.")
    ),
    card(
      full_screen = TRUE,
      card_header("Tableau comparatif"),
      DTOutput("comp_table")
    )
  )
}

# Le volet Compta, dans l'ordre des questions qu'on se pose :
#
#   Contrôle     — puis-je me fier à ces chiffres ?
#   Exploitation — combien, sur cette période ?
#   Écarts       — pourquoi ça a bougé ?
#   Évolution    — où ça va ?
#   Comptabilité — le compte de résultat
#   Écritures    — d'où ça sort
#   Projection   — ce qui manque encore
ui_compta <- function() {
  navset_card_tab(
    id = "compta_tabs",
    nav_panel(
      # Le compteur d'alertes dans le titre.
      title = tagList("Contrôle", uiOutput("ctrl_badge", inline = TRUE)),
      icon = icon("clipboard-check"),
      value = "controle",
      ui_compta_controle()
    ),
    nav_panel(
      title = "Exploitation",
      icon = icon("chart-simple"),
      value = "exploitation",
      ui_exploitation()
    ),
    nav_panel(
      title = "Écarts",
      icon = icon("bridge"),
      value = "ecarts",
      ui_compta_ecarts()
    ),
    nav_panel(
      title = "Évolution",
      icon = icon("chart-line"),
      value = "evolution",
      ui_compta_evolution()
    ),
    nav_panel(
      title = "Comptabilité générale",
      icon = icon("book"),
      value = "generale",
      ui_compta_generale()
    ),
    nav_panel(
      title = "Écritures",
      icon = icon("receipt"),
      value = "ecritures",
      ui_compta_ecritures()
    ),
    # En dernier : on ne projette qu'après avoir regardé.
    nav_panel(
      title = "Projection",
      icon = icon("wand-magic-sparkles"),
      value = "projection",
      ui_compta_projection()
    ),
    nav_panel(
      title = "Budget",
      icon = icon("bullseye"),
      value = "budget",
      ui_budget()
    )
  )
}

# Tout ce qui met en doute les chiffres, au même endroit.
ui_compta_controle <- function() {
  tagList(
    uiOutput("topo_resume"),
    card(
      full_screen = TRUE,
      card_header(
        span("Ce qu'il faut regarder"),
        span(class = "small text-muted ms-2",
             textOutput("ctrl_diag_resume", inline = TRUE))),
      uiOutput("ctrl_diagnostic")
    ),
    card(
      full_screen = TRUE,
      card_header("Tous les mois, et ceux dont il faut se méfier"),
      div(
        class = "d-flex gap-2 mb-2 flex-wrap align-items-center",
        actionButton("topo_ecarter_risque", "Écarter les mois à risque",
                     icon = icon("filter"),
                     class = "btn btn-sm btn-outline-danger"),
        actionButton("topo_tout_garder", "Tout réintégrer",
                     icon = icon("rotate-left"),
                     class = "btn btn-sm btn-outline-secondary"),
        # Écarter : une décision de lecture, perdue à la fermeture. Trancher : un
        # constat enregistré dans un classeur (cf. R/validation.R).
        actionButton("topo_valider", "Trancher un mois",
                     icon = icon("clipboard-check"),
                     class = "btn btn-sm btn-outline-success"),
        span(class = "small text-muted",
             "Clique une ligne pour l'écarter de l'analyse, ou la réintégrer.")
      ),
      DTOutput("topo_table"),
      div(
        class = "small text-muted mt-2",
        tags$b("À risque"), " : un mois des ", FENETRE_RISQUE,
        " derniers dont les chiffres ne sont pas croyables. ",
        tags$b("Ancien, à vérifier"), " : le même constat sur un mois plus",
        " vieux, à lire plutôt qu'à écarter. ",
        tags$b("Comptes"), " : combien de comptes ont bougé ce mois-là, la",
        " cellule rougit sous la moitié de l'habitude.", tags$br(),
        tags$b("Validé à la main"), " / ", tags$b("Écarté à la main"), " : un",
        " mois sur lequel quelqu'un est allé voir. La colonne ", tags$i("Pourquoi"),
        " dit qui, quand, et ce qui a été vérifié. La décision tombe d'elle-même",
        " si les chiffres du mois changent ensuite.", tags$br(),
        "Les mois écartés disparaissent des autres onglets."
      )
    ),
    # À la suite et non derrière un sous-onglet.
    card(
      full_screen = TRUE,
      card_header("Comptes hors plan"),
      div(class = "small text-muted mb-2",
          "Ils n'entrent dans aucun total : la liste doit rester vide."),
      DTOutput("ctrl_comptes")
    ),
    card(
      full_screen = TRUE,
      card_header("Lecture des écritures"),
      div(class = "small text-muted mb-2",
          "Contrôles passés au moment de l'import : équilibre débit/crédit,",
          " pièces, comptes hors plan, jonction avec l'ancienne source."),
      uiOutput("ctrl_import")
    )
  )
}

# Le grand livre. Un seul jeu de filtres pilote tuiles, récapitulatif et
# tableau ; la recherche propre de DataTables est désactivée.
ui_compta_ecritures <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Chercher", width = 310,
      uiOutput("ecr_filtres"),
      hr(),
      downloadButton("ecr_export", "Exporter la sélection",
                     class = "btn btn-sm btn-outline-secondary"),
      div(class = "small text-muted mt-2",
          "Le fichier reprend la sélection telle qu'elle est affichée,",
          " colonnes brutes comprises.")
    ),
    # class = "zone-alerte" : masqué quand vide, et inscrit dans ZONES_ALERTE
    # (cf. R/helpers.R).
    uiOutput("ecr_absent", class = "zone-alerte"),
    uiOutput("ecr_kpi"),
    uiOutput("ecr_recap"),
    # La hauteur est décidée par le tableau (cf. #ecr_table dans www/style.css).
    card(
      full_screen = TRUE,
      card_header("Le détail"),
      DTOutput("ecr_table")
    )
  )
}


# Compléter un mois dont la comptabilité n'est pas encore entière. Le seul
# écran qui affiche des chiffres modélisés (cf. R/projection.R) : « ≈ » les
# distingue, et rien n'en sort.
ui_compta_projection <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Projeter", width = 330,
      selectizeInput("proj_mois", "Mois à compléter", choices = NULL,
                     multiple = TRUE,
                     options = list(plugins = list("remove_button"),
                                    placeholder = "Choisir un ou plusieurs mois")),
      checkboxGroupInput("proj_postes", "Postes à modéliser",
                         choices = setNames(PROJ_POSTES$CLE,
                                            PROJ_POSTES$LIBELLE)),
      actionLink("proj_detecte", "Revenir à ce qui manque", class = "small"),
      hr(),
      sliderInput("proj_nref", "Mois de référence", min = 3, max = 18,
                  value = PROJ_DEFAUT_REF, step = 1, ticks = FALSE),
      # Les hypothèses sont repliées : on lit d'abord le modèle.
      accordion(
        open = FALSE,
        accordion_panel(
          value = "proj_hyp", title = "Hypothèses", icon = icon("sliders"),
          div(class = "small text-muted mb-2",
              "Appliquées après le modèle, poste par poste."),
          sliderInput("proj_aj_ca", "Chiffre d'affaires", -25, 25, 0,
                      step = 1, post = " %", ticks = FALSE),
          sliderInput("proj_aj_matieres", "Matières premières", -25, 25, 0,
                      step = 1, post = " %", ticks = FALSE),
          sliderInput("proj_aj_remuneration", "Rémunérations", -25, 25, 0,
                      step = 1, post = " %", ticks = FALSE),
          sliderInput("proj_aj_generaux", "Frais généraux", -25, 25, 0,
                      step = 1, post = " %", ticks = FALSE)
        )
      ),
      hr(),
      div(class = "small text-muted",
          "Rien de ce qui est calculé ici ne sort de cet onglet : les autres",
          " écrans continuent de ne montrer que la comptabilité réelle.")
    ),
    uiOutput("proj_bandeau", class = "zone-alerte"),
    uiOutput("proj_kpi"),
    card(
      full_screen = TRUE,
      card_header("Trajectoire de la marge"),
      plotlyOutput("proj_graph", height = "360px"),
      div(class = "small text-muted mt-1",
          "Les barres hachurées sont projetées.")
    ),
    card(
      full_screen = TRUE,
      card_header(textOutput("proj_titre_cascade", inline = TRUE)),
      # Ce sélecteur ne pilote que ce graphe.
      div(class = "d-flex align-items-center gap-2",
          span(class = "small text-muted", "Mois détaillé"),
          div(class = "mb-0", style = "width:170px;",
              selectInput("proj_mois_cascade", NULL, choices = NULL,
                          width = "100%"))),
      plotlyOutput("proj_cascade", height = "360px"),
      div(class = "small text-muted mt-1",
          "Un clic sur une barre de la trajectoire change aussi le mois.")
    ),
    card(
      full_screen = TRUE,
      card_header("Le travail du modèle"),
      DTOutput("proj_detail"),
      div(class = "small text-muted mt-1",
          tags$b("Réf"), " : le nombre de mois derrière la médiane.")
    ),
    card(
      full_screen = TRUE,
      card_header("Le compte d'exploitation, projection comprise"),
      DTOutput("proj_resultat"),
      div(class = "small text-muted mt-1",
          "Le signe ≈ marque un montant modélisé.")
    ),
    card(
      full_screen = TRUE,
      card_header("Le modèle, éprouvé sur les mois connus"),
      uiOutput("proj_sources_remu"),
      uiOutput("proj_fiabilite"),
      DTOutput("proj_controle"),
      div(class = "small text-muted mt-1",
          "Chaque mois est rejoué comme s'il était inconnu, avec les seuls",
          " mois qui le précèdent. L'écart est celui du modèle, pas celui",
          " de la comptabilité.")
    )
  )
}

# Du chiffre d'affaires à la marge, à la granularité choisie.
ui_exploitation <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Période", width = 300,
      # La granularité d'abord : elle détermine la liste des périodes.
      radioButtons("expl_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      selectInput("expl_periode", "Période analysée", choices = NULL),
      sliderInput("expl_nb", "Périodes affichées", min = 4, max = 36,
                  value = 12, step = 1, ticks = FALSE),
      # Avant amortissements par défaut (cf. marge_gestion(), R/exploitation.R).
      radioButtons("expl_marge", "Marge", CHOIX_MARGE, selected = "avant"),
      hr(),
      div(class = "small text-muted",
          tags$b("Marge avant amortissements"), tags$br(),
          "= CA + autres produits − matières − rémunérations −",
          " frais généraux + résultat financier", tags$br(),
          tags$b("Marge après amortissements"), tags$br(),
          "= la même, moins les amortissements", tags$br(), tags$br(),
          "Chiffres HTVA. Pourcentages rapportés au CA seul.")
    ),
    # class = "zone-alerte" (cf. R/helpers.R). Au-dessus de tout : un chiffre
    # invraisemblable rend faux ce qui en dérive.
    uiOutput("expl_vraisemblance", class = "zone-alerte"),
    uiOutput("expl_alerte_periode", class = "zone-alerte"),
    uiOutput("expl_kpi"),
    card(
      full_screen = TRUE,
      card_header("Du chiffre d'affaires à la marge"),
      plotlyOutput("expl_cascade", height = "380px")
    ),
    card(
      full_screen = TRUE,
      card_header("Structure des charges dans le temps"),
      plotlyOutput("expl_structure", height = "360px")
    ),
    card(
      full_screen = TRUE,
      card_header("Détail par période"),
      DTOutput("expl_table"),
      div(class = "small text-muted mt-1",
          "Une cellule colorée s'écarte de plus de deux écarts-types de sa",
          " propre série : ", tags$span(style = "color:#5B7B5A;font-weight:600",
                                        "vert"), " si c'est favorable, ",
          tags$span(style = "color:#c0392b;font-weight:600", "rouge"),
          " sinon.")
    )
  )
}

# « Pourquoi ça a bougé ? » — une période contre une référence.
ui_compta_ecarts <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Écart", width = 320,
      radioButtons("eca_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      selectInput("eca_periode", "Période analysée", choices = NULL),
      selectInput("eca_ref", "Comparée à", choices = MODES_REFERENCE,
                  selected = "precedente"),
      # Coché par défaut : sur une période complète, le rabotage ne retire rien.
      checkboxInput("eca_raboter",
                    "Raboter la référence à la même taille", TRUE),
      div(class = "small text-muted",
          "Coché, huit mois de 2026 se comparent à janvier-août 2025, pas à",
          " l'année entière."),
      # Après amortissements : une ligne de plus dans le pont et le forage.
      radioButtons("eca_marge", "Marge", CHOIX_MARGE, selected = "avant"),
      hr(),
      div(class = "small text-muted",
          tags$b("Pont de marge"), " : il sépare ce qui vient du volume",
          " — le CA a bougé, les taux non — de ce qui vient de la dérive de",
          " chaque poste. La somme des barres redonne exactement l'écart.")
    ),
    uiOutput("eca_vraisemblance", class = "zone-alerte"),
    uiOutput("eca_alerte", class = "zone-alerte"),
    uiOutput("eca_kpi"),
    card(
      full_screen = TRUE,
      card_header("Pourquoi la marge a bougé"),
      plotlyOutput("eca_pont", height = "380px"),
      div(class = "small text-muted",
          tags$b("Effet volume"), " : l'écart de CA au taux de marge de la",
          " référence. ", tags$b("Les autres barres"), " : ce que le poste a",
          " coûté, moins ce qu'il aurait coûté à poids constant.")
    ),
    navset_card_tab(
      nav_panel(
        title = "Comptes qui expliquent l'écart",
        icon = icon("list-ol"),
        plotlyOutput("eca_contrib", height = "400px"),
        div(class = "small text-muted mt-1",
            "Effet de chaque compte sur la marge, signe compris : un achat en",
            " hausse pèse négativement.")
      ),
      nav_panel(
        title = "Détail chiffré",
        icon = icon("table"),
        DTOutput("eca_contrib_table")
      ),
      nav_panel(
        title = "Décomposition du pont",
        icon = icon("bridge"),
        # L'explication avant les tableaux.
        uiOutput("eca_pont_explication"),
        DTOutput("eca_pont_table")
      )
    ),
    card(
      full_screen = TRUE,
      card_header("Période contre référence"),
      DTOutput("eca_table")
    )
  )
}

# « Où ça va ? » — la série dans le temps, jusqu'à aujourd'hui.
ui_compta_evolution <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Évolution", width = 320,
      selectInput("evo_indic", "Indicateur suivi",
                  choices = setNames(INDICATEURS_ANALYSE$CLE,
                                     INDICATEURS_ANALYSE$LIBELLE),
                  selected = "marge"),
      radioButtons("evo_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      sliderInput("evo_nb", "Périodes affichées", min = 6, max = 48,
                  value = 18, step = 1, ticks = FALSE),
      checkboxInput("evo_raboter",
                    "Raboter à la taille de la dernière période", TRUE),
      # Change « marge » et « marge en % », et ajoute les amortissements.
      radioButtons("evo_marge", "Marge", CHOIX_MARGE, selected = "avant"),
      hr(),
      div(class = "small text-muted",
          "La granularité ne vaut que pour la tendance : la saisonnalité est",
          " toujours mensuelle.")
    ),
    uiOutput("evo_vraisemblance", class = "zone-alerte"),
    card(
      full_screen = TRUE,
      card_header("Tendance"),
      plotlyOutput("evo_tendance", height = "400px"),
      div(class = "small text-muted mt-1",
          "La bande grise est la zone habituelle (médiane ± 2 MAD). Un point",
          " ", tags$span(style = "color:#c0392b;font-weight:600", "rouge"),
          " en sort défavorablement, un point ",
          tags$span(style = "color:#5B7B5A;font-weight:600", "vert"),
          " favorablement.")
    ),
    card(
      full_screen = TRUE,
      card_header("Saisonnalité"),
      plotlyOutput("evo_saison", height = "400px"),
      div(class = "small text-muted mt-1",
          "Une courbe par année : février est mauvais, mais février est-il",
          " toujours mauvais ?")
    )
  )
}

# Compte de résultat, plusieurs périodes côte à côte (cf. R/plan_comptable.R).
ui_compta_generale <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Périodes", width = 310,
      # La granularité d'abord ; les comptes sont consolidés à ce niveau.
      radioButtons("cg_unite", "Granularité",
                   c("Par mois" = "mois", "Par trimestre" = "trimestre",
                     "Par année" = "annee"), selected = "mois"),
      selectizeInput("cg_periodes", "Périodes à comparer", choices = NULL,
                     multiple = TRUE,
                     options = list(plugins = list("remove_button"),
                                    placeholder = "Choisir une ou plusieurs périodes")),
      checkboxInput("cg_detail", "Dérouler tous les comptes", FALSE),
      checkboxInput("cg_pct", "En % du chiffre d'affaires", FALSE),
      hr(),
      div(class = "small text-muted",
          "Les comptes sont classés sur leur ", tags$b("numéro"), " : 70 ventes,",
          " 60 achats (609 stocks), 61 services et biens, 62 rémunérations,",
          " 63 amortissements, 64 autres charges, 65/75 financier.",
          tags$br(), tags$br(), "Chiffres HTVA.")
    ),
    uiOutput("cg_vraisemblance", class = "zone-alerte"),
    uiOutput("cg_kpi"),
    card(
      full_screen = TRUE,
      card_header(textOutput("cg_titre", inline = TRUE)),
      DTOutput("cg_table")
    ),
    card(
      full_screen = TRUE,
      card_header("Soldes intermédiaires"),
      plotlyOutput("cg_soldes", height = "330px")
    ),
    card(
      full_screen = TRUE,
      card_header("Vie des comptes"),
      div(class = "small text-muted mb-2",
          "Première et dernière période où chaque compte porte un montant.",
          " Pour ne pas lire une baisse là où il n'y a qu'un changement de",
          " plan comptable."),
      DTOutput("cg_vie")
    )
  )
}

ui_annee <- function() {
  tagList(
    # Bandeau si des mois récents de l'année regardée sont douteux ou écartés.
    # uiOutput("annee_compta_alerte", class = "zone-alerte"),
    card(
      card_header("Suivi de l'année en cours (à date)"),
      layout_columns(
        fill = FALSE,
        col_widths = c(3, 9),
        selectInput("annee_choisie", "Année", choices = NULL),
        div(class = "small text-muted align-self-end pb-2",
            "Cumuls arrêtés à hier : on ne compare que les jours déjà écoulés.")
      ),
      uiOutput("annee_kpi")
    ),
    card(
      full_screen = TRUE,
      card_header("Écart cumulé de CA vs objectif"),
      plotlyOutput("annee_ecart_obj", height = "340px")
    ),
    card(
      full_screen = TRUE,
      card_header("Écart cumulé de CA vs N-1 (même semaine, même jour)"),
      plotlyOutput("annee_ecart_ym1", height = "340px")
    )
    # card(
    #   full_screen = TRUE,
    #   card_header("Marge cumulée avant amortissements"),
    #   plotlyOutput("annee_marge", height = "340px"),
    #   div(class = "small text-muted",
    #       "Marge = CA + autres produits − matières − rémunérations − frais ",
    #       "généraux + résultat financier : la même que dans le volet Compta.",
    #       tags$br(),
    #       "Elle est mensuelle : ses charges sont réparties uniformément sur les ",
    #       "jours d'ouverture du mois. Le cumul est donc exact à chaque fin de ",
    #       "mois, seul le chemin à l'intérieur du mois est lissé.")
    # ),
    # card(
    #   full_screen = TRUE,
    #   card_header("Écart cumulé de marge vs N-1"),
    #   plotlyOutput("annee_ecart_marge", height = "340px"),
    #   div(class = "small text-muted",
    #       "L'écart n'existe qu'aux dates où la comptabilité des deux années ",
    #       "est là.")
    # )
  )
}

# Tous les postes face à leur budget (cf. R/budget.R).
ui_budget <- function() {
  tagList(
    uiOutput("bud_bandeau", class = "zone-alerte"),
    navset_card_tab(
      id = "budget_tabs",
      nav_panel(title = "Le mois", icon = icon("calendar-day"), value = "mois",
                ui_budget_mois()),
      nav_panel(title = "Le trimestre", icon = icon("calendar-days"),
                value = "trimestre", ui_budget_trimestre()),
      nav_panel(title = "L'année", icon = icon("calendar"), value = "annee",
                ui_budget_annee()),
      nav_panel(title = "L'année prochaine", icon = icon("wand-magic-sparkles"),
                value = "suivant", ui_budget_suivant())
    )
  )
}

# Une période face au budget : même lecture au mois et au trimestre.
ui_budget_periode <- function(prefixe, choix, libelle, ...) {
  id <- function(x) paste0(prefixe, "_", x)
  tagList(
    layout_columns(
      fill = FALSE,
      col_widths = breakpoints(sm = 12, lg = c(3, 9)),
      selectInput(choix, libelle, choices = NULL),
      div(class = "align-self-center", textOutput(id("phrase")))
    ),
    uiOutput(id("kpi")),
    card(
      full_screen = TRUE,
      card_header("Chaque poste face à son budget", badge_tva("HTVA")),
      uiOutput(id("table")),
      div(class = "small text-muted",
          tags$b("Budget à date"), " : la part du budget qui revient",
          " aux jours écoulés. Le CA et les matières suivent le poids de chaque",
          " jour, les rémunérations les jours d'ouverture, le reste les jours",
          " du calendrier.", tags$br(),
          tags$b("Couleur"), " : vert, budget tenu ; ambre, dépassé de moins",
          " de 5 % ; rouge au-delà. Les matières sont jugées à CA égal.",
          tags$br(),
          tags$b("Estimé"), " : pas encore comptabilisé. Les rémunérations",
          " viennent alors des heures pointées, les matières de leur part",
          " habituelle du CA, le reste du niveau des six derniers mois. ",
          tags$b("Provisoire"), " : le mois vient de finir, des factures",
          " peuvent encore arriver.")
    ),
    card(
      full_screen = TRUE,
      card_header("Ce qui éloigne du résultat prévu"),
      plotlyOutput(id("ecarts"), height = "380px")
    ),
    ...
  )
}

ui_budget_mois <- function() ui_budget_periode("bud", "bud_mois", "Mois")

ui_budget_trimestre <- function() {
  ui_budget_periode(
    "bud_trim", "bud_trim", "Trimestre",
    card(
      full_screen = TRUE,
      card_header("Mois par mois : effet de chaque poste sur le résultat"),
      uiOutput("bud_trim_detail"),
      div(class = "small text-muted",
          "Un montant positif améliore le résultat. En italique, un montant",
          " estimé.")
    )
  )
}

ui_budget_annee <- function() {
  tagList(
    layout_columns(
      fill = FALSE,
      col_widths = breakpoints(sm = 12, lg = c(3, 9)),
      selectInput("bud_annee", "Année", choices = NULL),
      div(class = "small text-muted align-self-center",
          "Où l'année atterrirait si le reste se passait comme au budget.")
    ),
    uiOutput("bud_annee_kpi"),
    card(
      full_screen = TRUE,
      card_header("Effet de chaque poste sur le résultat, face au budget"),
      uiOutput("bud_annee_table"),
      div(class = "small text-muted",
          "Un montant positif améliore le résultat : plus de CA, ou moins de",
          " charges que prévu. En italique, un montant estimé. Le détail est",
          " dans l'infobulle.")
    ),
    card(
      full_screen = TRUE,
      card_header("Cumul de l'année"),
      selectInput("bud_cumul_poste", NULL,
                  choices = c(setNames(names(SOLDES_BUDGET), SOLDES_BUDGET),
                              setNames(POSTES_BUDGET$POSTE,
                                       POSTES_BUDGET$LIBELLE)),
                  selected = "RESULTAT"),
      plotlyOutput("bud_cumul", height = "340px")
    )
  )
}

# Préparer le budget d'une année (cf. R/budget_suivant.R). Les réglages sont
# dans la page et non dans un renderUI : chaque recalcul viderait la case en
# cours de saisie.
ui_budget_suivant <- function() {
  regl <- reglages_defaut()
  ligne <- function(i) {
    p <- regl$POSTE[i]
    case <- function(cle, valeur, pas) numericInput(
      paste0("bsuiv_", cle, "_", p), NULL, value = valeur, step = pas,
      width = "95px")
    tags$tr(
      tags$td(class = "bud-poste", POSTES_BUDGET$LIBELLE[i]),
      tags$td(class = "bud-num", textOutput(paste0("bsuiv_bud_", p), inline = TRUE)),
      tags$td(class = "bud-num", textOutput(paste0("bsuiv_base_", p), inline = TRUE)),
      tags$td(case("hausse", regl$HAUSSE[i], 0.5)),
      tags$td(case("ajout", regl$AJOUT[i], 500)),
      tags$td(if (p == "CA") span(class = "text-muted", "Mois de base, calendrier corrigé")
              else selectInput(paste0("bsuiv_dec_", p), NULL, DECOUPAGES,
                               regl$DECOUPAGE[i], width = "215px",
                               selectize = FALSE)),
      tags$td(class = "bud-num bud-fort", textOutput(paste0("bsuiv_tot_", p), inline = TRUE)),
      tags$td(class = "bud-num", textOutput(paste0("bsuiv_ecart_", p), inline = TRUE)),
      tags$td(class = "bud-num", textOutput(paste0("bsuiv_pct_", p), inline = TRUE)))
  }
  solde <- function(p) tags$tr(
    class = "bud-solde",
    tags$td(class = "bud-poste", SOLDES_BUDGET[[p]]),
    tags$td(class = "bud-num", textOutput(paste0("bsuiv_bud_", p), inline = TRUE)),
    tags$td(class = "bud-num", textOutput(paste0("bsuiv_base_", p), inline = TRUE)),
    tags$td(), tags$td(), tags$td(),
    tags$td(class = "bud-num", textOutput(paste0("bsuiv_tot_", p), inline = TRUE)),
    tags$td(class = "bud-num", textOutput(paste0("bsuiv_ecart_", p), inline = TRUE)),
    tags$td(class = "bud-num", textOutput(paste0("bsuiv_pct_", p), inline = TRUE)))
  entete <- function(cle) tags$th(textOutput(paste0("bsuiv_th_", cle), inline = TRUE))

  tagList(
    layout_columns(
      fill = FALSE,
      col_widths = breakpoints(sm = 12, lg = c(3, 9)),
      selectInput("bsuiv_annee", "Année à préparer", choices = NULL),
      div(class = "align-self-center",
          textOutput("bsuiv_phrase"),
          div(class = "small text-muted", textOutput("bsuiv_base_detail")))
    ),
    uiOutput("bsuiv_kpi"),
    card(
      full_screen = TRUE,
      card_header("Mes hypothèses, poste par poste", badge_tva("HTVA")),
      layout_columns(
        fill = FALSE,
        col_widths = breakpoints(sm = 12, md = c(3, 3, 3, 3)),
        numericInput("bsuiv_inflation", "Inflation générale (%)",
                     INFLATION_DEFAUT, step = 0.5),
        numericInput("bsuiv_clients", "Clients en plus (%)", 0, step = 0.5),
        selectInput("bsuiv_arrondi", "Arrondir les mois", ARRONDIS_BUDGET, 100),
        div(class = "align-self-end mb-3",
            actionButton("bsuiv_reset", "Réinitialiser", icon = icon("rotate-left")))
      ),
      div(class = "bud-cadre", tags$table(
        class = "bud-table bud-reglages",
        tags$thead(tags$tr(
          tags$th("Poste"), entete("bud"), entete("base"), tags$th("Hausse (%)"),
          tags$th("En plus (€ par an)"), tags$th(class = "bud-source", "Découpage en mois"),
          entete("tot"), tags$th("Évolution"), tags$th("% CA"))),
        tags$tbody(lapply(seq_len(nrow(regl)), ligne),
                   solde("MARGE"), solde("RESULTAT")))),
      div(class = "small text-muted",
          tags$b("Inflation générale"), " : remplit la hausse du CA (vos prix),",
          " des matières, des rémunérations et des frais généraux ; chacune se",
          " corrige ensuite.", tags$br(),
          tags$b("Clients en plus"), " : partout sauf le samedi et le dimanche",
          " midi, déjà pleins. Les matières suivent les clients, pas vos prix.",
          tags$br(),
          tags$b("En plus"), " : un montant connu d'avance, positif ou négatif :",
          " une embauche, un emprunt qui se termine, un gros achat qui ne se",
          " répétera pas.")
    ),
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        span("Le budget, mois par mois ", badge_tva("HTVA")),
        downloadButton("bsuiv_export", "Exporter pour le classeur",
                       class = "btn-sm")),
      uiOutput("bsuiv_table"),
      div(class = "small text-muted", textOutput("bsuiv_mode_emploi"))
    ),
    card(
      full_screen = TRUE,
      card_header("Le CA et le résultat, mois par mois"),
      plotlyOutput("bsuiv_graph", height = "360px")
    )
  )
}

ui_simulation <- function() {
  tagList(
    layout_columns(
      fill = FALSE,
      col_widths = c(4, 4, 4),
      value_box("CA actuel", textOutput("sim_vb_actuel"),
                showcase = icon("euro-sign"), theme = "primary"),
      value_box("CA simulé", textOutput("sim_vb_simule"),
                showcase = icon("wand-magic-sparkles"),
                theme = value_box_theme(bg = MZ_AMBRE, fg = "#ffffff")),
      value_box("Écart", textOutput("sim_vb_delta"),
                showcase = icon("arrow-right-arrow-left"),
                theme = value_box_theme(bg = "#efe7d8", fg = MZ_BRUN))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Paramètres"),
        layout_columns(
          fill = FALSE,
          col_widths = c(6, 6),
          dateRangeInput("sim_periode", "Période de référence",
                         start = NULL, end = NULL,
                         separator = " → ", language = "fr",
                         weekstart = 1, format = "dd/mm/yyyy"),
          selectInput("sim_categorie", "Catégorie à ajuster", choices = NULL),
          numericInput("sim_pct", "Variation (%)", value = 0,
                       min = -100, max = 100, step = 1),
          
            div(class = "d-flex gap-2 align-items-end",
                actionButton("sim_apply", "Appliquer", class = "btn-primary"),
                actionButton("sim_reset", "↺ Réinitialiser"))
        ),
        div(class = "small text-muted",
            "Hypothèse : quantités inchangées. Modifiez aussi un prix directement",
            " dans la colonne « Prix simulé » du tableau. Tous les prix sont TVAC.")
      ),
      card(
        card_header("Produits dont le prix a changé"),
        DTOutput("sim_table_diff")
      )
    ),
    card(
      full_screen = TRUE,
      card_header("Tous les produits (prix simulé éditable)"),
      DTOutput("sim_table")
    )
  )
}

# Fûts en cours : niveaux, prédiction de fin, rapport de brassin.
ui_futs <- function() {
  tagList(
    card(
      card_header("Niveau des bières en cours"),
      # Cartes HTML : la grille suit la largeur de l'écran.
      uiOutput("bieres_niveaux")
    ),
    card(
      full_screen = TRUE,
      card_header("Évolution & prédiction des fûts"),
      plotlyOutput("bieres_evo", height = "500px")
    ),
    card(
      card_header("Fin de fût prévue"),
      DTOutput("bieres_predict_table")
    ),
    card(
      full_screen = TRUE,
      card_header("Rapport de brassin"),
      selectInput("brassin_choisi", "Choisir un brassin", choices = NULL,
                  width = "340px"),
      plotOutput("brassin_report", height = "680px")
    )
  )
}

# Brassins : l'historique de chaque brassin, sa fiche, et les contrôles
# croisés avec la caisse.
ui_brassins <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Brassins",
      width = 280,
      selectInput("brassins_annees", "Années", choices = NULL, multiple = TRUE),
      selectInput("brassins_bieres", "Bières", choices = NULL, multiple = TRUE),
      checkboxGroupInput("brassins_statuts", "Statut",
                         choices = STATUTS_BRASSIN, selected = STATUTS_BRASSIN),
      hr(),
      div(class = "small text-muted",
          "« Fini » vient du classeur (colonne ", tags$b("Bière finie?"), "). ",
          "Un brassin non fini sans vente depuis ", SEUIL_JOURS_SANS_VENTE,
          " jours lève une alerte.", tags$br(), tags$br(),
          "Les ventes viennent de la caisse : une vente est rattachée au ",
          "brassin de la même bière conditionné et non fini à cette date.")
    ),
    uiOutput("brassins_kpi"),
    card(
      full_screen = TRUE,
      card_header(uiOutput("brassins_controle_titre", inline = TRUE)),
      DTOutput("brassins_controle")
    ),
    card(
      full_screen = TRUE,
      card_header("Chronologie des brassins"),
      plotlyOutput("brassins_chrono", height = "auto"),
      div(class = "small text-muted",
          "Pointillé : fermentation et garde. Plein : période de vente. ",
          "Le trait rouge marque aujourd'hui.")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE,
           card_header("Écoulement des brassins d'une même bière"),
           selectInput("brassins_biere_courbe", NULL, choices = NULL,
                       width = "300px"),
           plotlyOutput("brassins_ecoulement", height = "380px"),
           div(class = "small text-muted",
               paste0("Le trait rouge marque la part utile du volume (",
                      round(100 * RENDEMENT_COMPTOIR), " %) : la jauge des ",
                      "fûts y atteint 0."))),
      card(full_screen = TRUE,
           card_header("Carte des recettes"),
           plotlyOutput("brassins_recettes", height = "430px"),
           div(class = "small text-muted",
               "Taille du point : litres vendus par jour de vie."))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE,
           card_header("Bilan matière (30 derniers brassins)"),
           plotlyOutput("brassins_matiere", height = "auto")),
      card(full_screen = TRUE,
           card_header("Production et consommation par mois"),
           plotlyOutput("brassins_prod_conso", height = "420px"))
    ),
    card(
      full_screen = TRUE,
      card_header("Fiche technique"),
      selectInput("brassins_fiche", NULL, choices = NULL, width = "340px"),
      uiOutput("brassins_fiche_contenu")
    ),
    card(
      full_screen = TRUE,
      card_header("Tous les brassins"),
      DTOutput("brassins_table")
    )
  )
}

# Consommation de boissons, à la semaine, comparée à S-1.
ui_conso_boissons <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Semaine",
      width = 280,
      selectInput("conso_semaine", "Semaine analysée", choices = NULL),
      selectInput("conso_categorie", "Catégorie", choices = NULL),
      hr(),
      div(class = "small text-muted",
          "Tout est comparé à la ", tags$b("semaine précédente"), ".",
          tags$br(), tags$br(),
          "Les volumes viennent des tickets (format du verre × quantité). ",
          "Certaines différences peuvent advenir par rapport aux résultats",
          "globaux.", tags$br(), tags$br(),
          "Les heures suivent le ", tags$b("jour de service"), " : une pinte ",
          "servie à 1h du matin compte pour la soirée de la veille.")
    ),
    uiOutput("conso_kpi"),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE,
           card_header("Top boisson — litres servis vs S-1"),
           plotlyOutput("conso_top", height = "420px")),
      card(full_screen = TRUE,
           card_header("Tendance des principales boissons"),
           plotlyOutput("conso_tendance", height = "420px"),
           div(class = "small text-muted",
               "Les 5 boissons les plus servies cette semaine, suivies sur ",
               "12 semaines."))
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE,
           card_header("Quand boit-on ? (litres par jour et par heure)"),
           plotlyOutput("conso_heatmap", height = "360px")),
      card(full_screen = TRUE,
           card_header("Formats servis"),
           plotlyOutput("conso_formats", height = "360px"))
    ),
    card(
      full_screen = TRUE,
      card_header("Historique hebdomadaire"),
      plotlyOutput("conso_evo", height = "320px")
    ),
    card(
      full_screen = TRUE,
      card_header("Détail par boisson"),
      DTOutput("conso_table")
    )
  )
}

# Onglet « Nourriture »
ui_nourriture <- function() {
  navset_card_tab(
    id = "nourriture_tabs",
    nav_panel(
      title = "Focaccias",
      icon = icon("bread-slice"),
      ui_focaccias()
    ),
    nav_panel(
      title = "Pizzwanze",
      icon = icon("pizza-slice"),
      ui_pizzwanze()
    ),
    nav_panel(
      title = "Autres plats",
      icon = icon("bowl-food"),
      ui_autres_plats()
    )
  )
}

# Onglet « Boissons »
ui_boissons <- function() {
  navset_card_tab(
    id = "boissons_tabs",
    nav_panel(
      title = "Boissons",
      icon = icon("bread-slice"),
      ui_conso_boissons()
    ),
    nav_panel(
      title = "Fûts",
      icon = icon("boxes-stacked"),
      ui_futs()
    ),
    nav_panel(
      title = "Brassins",
      icon = icon("flask"),
      ui_brassins()
    )
  )
}

# Onglet « Pizzwanze » : les soirées pizza, soirée par soirée.
ui_pizzwanze <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Soirée",
      width = 280,
      selectInput("pizz_soiree", "Soirée analysée", choices = NULL),
      hr(),
      div(class = "small text-muted",
          "Les pizzas sont repérées par leur ", tags$b("nom"),
          " (aucune catégorie dédiée), Khachapuri compris.", tags$br(), tags$br(),
          "Une soirée pizza se reconnaît à sa carte : au moins deux pizzas ",
          "différentes. Les jours où l'on écoule une seule référence ",
          "(parts du lendemain, slices d'événement) ne sont pas comptés.")
    ),
    uiOutput("pizz_kpi"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE,
           card_header(textOutput("pizz_titre")),
           plotlyOutput("pizz_soiree", height = "380px")),
      card(full_screen = TRUE,
           card_header("Ventes par heure"),
           plotlyOutput("pizz_heure", height = "380px"))
    ),
    card(
      full_screen = TRUE,
      card_header("Par type de pizza"),
      plotlyOutput("pizz_carte", height = "420px")
    ),
    card(
      full_screen = TRUE,
      card_header("Historique des soirées"),
      plotlyOutput("pizz_evo", height = "330px")
    ),
    card(
      full_screen = TRUE,
      card_header("Détail par pizza"),
      DTOutput("pizz_table")
    )
  )
}

# Sous-onglet « Autres plats » : la nourriture hors focaccias et pizzas, chaque
# plat face à son habitude.
ui_autres_plats <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Semaine",
      width = 280,
      selectInput("plats_semaine", "Semaine analysée", choices = NULL),
      radioButtons("plats_famille", "Famille", c("Tout", "Salé", "Sucré"),
                   inline = TRUE),
      hr(),
      div(class = "small text-muted",
          "Tout ce qui est salé ou sucré, ", tags$b("hors focaccias et pizzas."),
          " Les options sont regroupées avec leur plat.",
          tags$br(), tags$br(),
          tags$b("L'habitude"), " d'un plat se mesure sur les ",
          AUTRES_SEMAINES, " semaines ouvertes précédentes. Une semaine sans ",
          "aucune vente (rupture, saison) n'y compte pas, et il en faut au ",
          paste0("moins ", AUTRES_MIN_SEMAINES, "."),
          tags$br(), tags$br(),
          "Hors remises, « Divers nourriture », repas du personnel, farine et consignes.")
    ),
    uiOutput("plats_kpi"),
    card(
      full_screen = TRUE,
      card_header("La semaine type, jour par jour"),
      div(class = "table-responsive", uiOutput("plats_type")),
      div(class = "small text-muted", textOutput("plats_type_note", inline = TRUE))
    ),
    card(
      full_screen = TRUE,
      card_header("La semaine face à l'habitude"),
      plotlyOutput("plats_habitude", height = "520px"),
      div(class = "small text-muted",
          "La barre va de la plus faible à la plus forte des ", AUTRES_SEMAINES,
          " semaines précédentes, le trait marque la semaine médiane, et le ",
          "point la semaine choisie.")
    ),
    card(
      full_screen = TRUE,
      card_header("Historique hebdomadaire"),
      selectInput("plats_produit", NULL, choices = c("Tous les plats" = "")),
      plotlyOutput("plats_evo", height = "300px")
    ),
    card(
      full_screen = TRUE,
      card_header("Détail par plat"),
      DTOutput("plats_table", fill = FALSE),
      div(class = "small text-muted",
          tags$b("Régularité"), " : l'écart courant d'une semaine à la semaine ",
          "médiane. À ± 15 % ou moins, le plat est très régulier ; au-delà de ",
          "30 %, variable. Sous 5 portions par semaine, on ne se prononce pas.")
    )
  )
}

# Carte « Production » : combien préparer de chaque ingrédient. Préremplie
# par le serveur, entièrement modifiable ; la dernière ligne est libre.
ui_production_focaccias <- function() {
  # Un vrai tableau, avec les classes de Bootstrap, pour l'alignement.
  champ <- function(id, pas) {
    numericInput(id, NULL, value = NA, min = 0, step = pas, width = "100%")
  }

  ligne <- function(i, nom, libre = FALSE) {
    tags$tr(
      tags$td(
        if (libre)
          textInput(paste0("prod_nom_", i), NULL, value = "",
                    placeholder = "Autre ingrédient", width = "100%")
        else tags$span(class = "fw-semibold", nom)
      ),
      tags$td(champ(paste0("prod_foc_", i), 1)),
      tags$td(champ(paste0("prod_por_", i), 5)),
      tags$td(class = "text-end fw-bold",
              textOutput(paste0("prod_nec_", i), inline = TRUE)),
      tags$td(champ(paste0("prod_stk_", i), 10)),
      tags$td(class = "text-end fw-bold",
              textOutput(paste0("prod_faire_", i), inline = TRUE))
    )
  }

  entete <- function(...) tags$th(scope = "col", ...)

  card(
    full_screen = TRUE,
    card_header("Production"),
    # Style embarqué dans la page : jamais servi depuis le cache.
    tags$style(HTML(paste0(
      ".prod-table th{font-size:.78rem;font-weight:700;vertical-align:bottom;",
      "color:", MZ_BRUN, ";}",
      ".prod-table td{vertical-align:middle;}",
      ".prod-table .shiny-input-container{margin-bottom:0!important;}",
      ".prod-table input.form-control{padding:.25rem .5rem;font-size:.88rem;}"
    ))),
    div(
      class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
      div(class = "small text-muted", textOutput("prod_source", inline = TRUE)),
      div(
        class = "d-flex align-items-center gap-2 prod-barre",
        tags$label("Marge", `for` = "prod_multi", class = "small text-muted mb-0"),
        numericInputIcon("prod_multi", label = NULL, value = 10, step = 5,
                         icon = list(NULL, "%"), size = "sm", width = "120px"),
        actionButton("prod_reset", "↺ Réinitialiser", class = "btn-sm")
      )
    ),
    div(
      class = "table-responsive",
      tags$table(
        class = "table table-sm align-middle mb-0 prod-table",
        tags$colgroup(
          tags$col(style = "width:20%"), tags$col(style = "width:15%"),
          tags$col(style = "width:13%"), tags$col(style = "width:17%"),
          tags$col(style = "width:15%"), tags$col(style = "width:20%")
        ),
        tags$thead(
          tags$tr(
            entete("Ingrédient"),
            entete("Focaccias concernées"),
            entete("Portion (g)"),
            entete(class = "text-end", "Quantité nécessaire"),
            entete("Stock actuel (g)"),
            entete(class = "text-end", "Quantité à produire")
          )
        ),
        tags$tbody(
          ligne(1, "Crémeux"),
          ligne(2, "Légume"),
          ligne(3, "Fromage"),
          ligne(4, "Viande"),
          ligne(5, NULL, libre = TRUE)
        )
      )
    ),
    div(class = "small text-muted mt-2",
        tags$b("Crémeux"), " et ", tags$b("légume"),
        " sont comptés sur toutes les focaccias ; ",
        tags$b("fromage"), " et ", tags$b("viande"),
        " sur celles qui portent le supplément correspondant, « full » compris.")
  )
}

# Onglet « Focaccias » : le produit phare et ses options.
ui_focaccias <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Semaine",
      width = 280,
      selectInput("foca_semaine", "Semaine analysée", choices = NULL),
      hr(),
      div(class = "small text-muted",
          "Chaque focaccia est décomposée en une ", tags$b("base"),
          " (du moment ou brunch) et ses ", tags$b("options"),
          " : fromage, viande, et spicy hot.",
          tags$br(), tags$br(),
          "Les remises et lignes négatives sont exclues.")
    ),
    uiOutput("foca_kpi"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE,
           card_header("Ventes de la semaine"),
           plotlyOutput("foca_jour", height = "360px"),
           div(class = "small text-muted",
               "En pointillé : la même semaine, une semaine plus tôt.")),
      card(full_screen = TRUE,
           card_header("Options les plus commandées"),
           plotlyOutput("foca_variantes", height = "360px"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE,
           card_header("Historique hebdomadaire"),
           plotlyOutput("foca_evo", height = "330px")),
      card(full_screen = TRUE,
           card_header("Taux d'options dans le temps"),
           plotlyOutput("foca_options", height = "330px"))
    ),
    card(
      full_screen = TRUE,
      card_header("Détail par option"),
      DTOutput("foca_table")
    ),
    ui_production_focaccias()
  )
}

ui_historique <- function() {
  tagList(
    card(
      card_header("Historique du chiffre d'affaires"),
      radioButtons("hist_unite", "Granularité",
                   c("Par semaine" = "semaine", "Par mois" = "mois"),
                   selected = "semaine", inline = TRUE),
      plotlyOutput("hist_graph", height = "330px"),
      legende_objectif(),
      plotlyOutput("hist_evo", height = "410px")
    )
  )
}


# Onglet « Ventes » : deux sous-onglets, le TEMPS (une période qu'on
# détaille) et le PRODUIT (un produit suivi dans le temps).
#
# La lecture d'une période descend : la fenêtre d'ensemble, la période
# choisie, sa composition, ce qui s'est vendu, puis — repliés — le grain fin
# et les tickets. La maille (jour, semaine, mois) se choisit dans la barre
# latérale.
ui_detail <- function() {
  navset_card_tab(
    id = "detail_tabs",
    nav_panel(
      title = "Par périodes",
      icon = icon("calendar-day"),
      ui_detail_periodes()
    ),
    nav_panel(
      title = "Par produit",
      icon = icon("box"),
      ui_detail_produit()
    ),
    nav_panel(
      title = "Sur l'année",
      icon = icon("calendar-check"),
      ui_annee()
    ),
    nav_panel(
      title = "Historique",
      icon = icon("chart-line"),
      ui_historique()
    )
  )
}

ui_detail_periodes <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Détails", width = 310,
      radioButtons("det_maille", "Maille",
                   setNames(MAILLES_DETAIL$CLE, MAILLES_DETAIL$LIBELLE),
                   selected = "semaine"),
      dateRangeInput("det_fenetre", "Fenêtre observée",
                     start = NULL, end = NULL, separator = " → ",
                     language = "fr", weekstart = 1, format = "dd/mm/yyyy"),
      div(class = "small text-muted",
          "Le graphe du haut couvre cette fenêtre. ", tags$b("Cliquez une barre"),
          " pour détailler la période qu'elle représente — tout ce qui suit s'y",
          " rapporte."),
      hr(),
      div(class = "small text-muted",
          tags$b("Ce volet porte les ventes"), " : chiffre d'affaires,",
          " produits, tickets, heures de vente. Aucune marge, aucun coût",
          " réparti.",
          tags$br(), tags$br(),
          "La comptabilité est mensuelle : à la semaine, elle ne peut être",
          " qu'un prorata — et un prorata affiché finit par se lire comme une",
          " mesure. Les coûts sont donc dans ", tags$b("Compta"), ", et leur",
          " comparaison entre sources dans ", tags$b("Travail"), ".",
          tags$br(), tags$br(),
          "Seule exception, à la maille ", tags$b("mois"), " : les heures",
          " payées et leur coût réel s'y mesurent sans être répartis, et",
          " figurent donc en bas de page.")
    ),
    card(
      full_screen = TRUE,
      card_header(textOutput("det_titre_serie", inline = TRUE)),
      plotlyOutput("det_serie", height = "300px"),
      legende_objectif(),
      div(class = "small text-muted mt-1",
          "Chaque barre est une période de la maille choisie. Sa couleur dit",
          " l'atteinte de l'objectif, le trait pointillé l'objectif lui-même.")
    ),
    uiOutput("det_bandeau", class = "zone-alerte"),
    div(class = "section-sub mt-2", textOutput("det_titre_periode", inline = TRUE)),
    uiOutput("det_kpi"),
    # Ouvert : « comment ça s'est passé ». Replié : le détail.
    accordion(
      id = "det_sections",
      open = c("compo", "vendu"),
      accordion_panel(
        value = "compo", title = "Comment la période se compose",
        icon = icon("chart-column"),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(7, 5)),
          div(h6(textOutput("det_titre_compo", inline = TRUE), class = "section-sub"),
              plotlyOutput("det_composition", height = "300px"),
              uiOutput("det_legende_compo"),
              div(class = "small text-muted")),
          div(h6("Nature et moment", class = "section-sub"),
              plotlyOutput("det_repartition", height = "300px"),
              div(class = "small text-muted"))
        )
      ),
      accordion_panel(
        value = "vendu", title = "Ce qui s'est vendu",
        icon = icon("list-ol"),
        DTOutput("det_produits"),
        div(class = "small text-muted mt-1",
            tags$b("Cumul"), " : la part du CA atteinte en descendant la liste.",
            " Il dit en combien de produits se fait la période.")
      ),
      accordion_panel(
        value = "tickets", title = "Les tickets",
        icon = icon("receipt"),
        uiOutput("det_tickets_alerte", class = "zone-alerte"),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(7, 5)),
          div(h6("Liste des tickets (sélectionnez une ligne)", class = "section-sub"),
              DTOutput("det_tickets")),
          div(h6("Distribution des paniers", class = "section-sub"),
              plotlyOutput("det_paniers", height = "260px"),
              div(class = "small text-muted",
                  textOutput("det_resume_paniers", inline = TRUE)),
              h6(textOutput("det_titre_ticket", inline = TRUE),
                 class = "section-sub mt-2"),
              DTOutput("det_ticket_lignes"),
              div(class = "small text-muted mt-1",
                  "Les lignes sont celles de la caisse, avec ses libellés",
                  " libres. Un ", tags$b("tiret"), " signale un produit sans",
                  " taux de TVA connu — son montant TVAC, lui, est réel ;",
                  " une case ", tags$b("vide"), " est une ligne à zéro euro."))
        )
      ),
      accordion_panel(
        value = "pointage", title = "Les heures travaillées",
        icon = icon("user-clock"),
        DTOutput("det_heures"),
        uiOutput("det_heures_note")
      )
    )
  )
}

# Un produit, suivi semaine après semaine.
ui_detail_produit <- function() {
  layout_sidebar(
    sidebar = sidebar(
      title = "Par produit", width = 310,
      dateRangeInput("detail_produit_periode", "Période",
                     start = NULL, end = NULL, separator = " → ",
                     language = "fr", weekstart = 1, format = "dd/mm/yyyy"),
      div(class = "small text-muted",
          "Sélectionnez une ligne du tableau pour suivre un produit.",
          tags$br(), tags$br(),
          tags$b("Part"), " : ce que le produit pèse dans le CA total de la",
          " semaine. ", tags$b("Part catégorie"), " : ce qu'il pèse dans sa",
          " propre famille — c'est celle-là qui dit s'il gagne du terrain sur",
          " ses voisins ou si toute la famille monte.")
    ),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(5, 7)),
      card(
        full_screen = TRUE,
        card_header("Produits de la période"),
        DTOutput("detail_produit_liste")
      ),
      card(
        full_screen = TRUE,
        card_header(textOutput("detail_produit_titre", inline = TRUE)),
        plotlyOutput("detail_produit_graph", height = "300px"),
        div(class = "mt-2", DTOutput("detail_produit_table"))
      )
    )
  )
}


# Onglet « Maintenant » : la veille, la semaine, le mois.

ui_maintenant <- function() {
  tagList(
    # --- Indicateurs clés ---
    layout_columns(
      fill = FALSE,
      col_widths = c(4, 4, 4),
      # uiOutput et non textOutput : le titre porte une pastille d'unité (HTML).
      value_box(uiOutput("title_vb_veille", inline = TRUE), textOutput("vb_ca_veille"),
                showcase = icon("calendar-day"), theme = "primary"),
      value_box(uiOutput("title_vb_semaine", inline = TRUE), textOutput("vb_ca_semaine"),
                showcase = icon("calendar-week"),
                theme = value_box_theme(bg = MZ_AMBRE, fg = "#ffffff")),
      value_box("Objectif de la semaine", textOutput("vb_pct_semaine"),
                showcase = icon("bullseye"),
                theme = value_box_theme(bg = "#efe7d8", fg = MZ_BRUN))
    ),
    # --- Veille ---
    # Sur petit écran, le total passe sous la semaine.
    card(
      full_screen = TRUE,
      card_header("Semaine en cours"),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(10, 2)),
        uiOutput("box_semaine"),
        uiOutput("box_semaine_total")
      )
    ),
    # --- Semaines précédentes ---
    # Le CA de chaque jour, coloré selon son objectif ; le détail en infobulle.
    card(
      full_screen = TRUE,
      card_header("5 dernières semaines"),
      div(class = "table-responsive", uiOutput("recap_semaines")),
      legende_objectif()
    ),
    # --- Semaine en cours ---
    card(
      card_header("Progression du mois vs objectif"),
      layout_columns(
        fill = FALSE,
        col_widths = c(4, 8),
        selectInput("prog_mois", "Mois", choices = NULL),
        uiOutput("prog_resume")
      ),
      layout_columns(
        fill = FALSE,
        col_widths = breakpoints(sm = 12, lg = c(10, 2)),
        plotlyOutput("prog_graph", height = "330px"),
        uiOutput("box_mois_total")
      )
    ),
    # --- Produits de la semaine ---
    layout_columns(
      col_widths = c(4, 4, 4),
      card(card_header("Top produits de la semaine"), DTOutput("top_semaine")),
      card(card_header(span(icon("arrow-trend-up"), " En hausse sur 4 semaines")), DTOutput("hausse_tendance")),
      card(card_header(span(icon("arrow-trend-down"), " En baisse sur 4 semaines")), DTOutput("baisse_tendance"))
    ),
    p(class = "text-muted small", textOutput("tendance_periode", inline = TRUE))
  )
}

# Onglet « Contrôles », réservé à admin (cf. R/controles.R).
ui_controles <- function() {
  tagList(
    uiOutput("controles_resume"),
    navset_card_tab(
      id = "controles_tabs",
      nav_panel(
        title = "Synthèse", icon = icon("list-check"), value = "synthese",
        div(class = "d-flex gap-3 flex-wrap align-items-center",
            checkboxInput("controles_tout", "Montrer aussi ce qui va bien", FALSE),
            actionButton("controles_relancer", "Relancer les contrôles",
                         icon = icon("rotate"),
                         class = "btn btn-sm btn-outline-secondary")),
        sortie_controles("controles_table")
      ),
      nav_panel(
        title = "Journal d'import", icon = icon("file-lines"), value = "journal",
        checkboxInput("controles_journal_tout",
                      "Montrer tous les messages, pas seulement les alertes", FALSE,
                      width = "100%"),
        sortie_controles("controles_journal"),
        h6("Derniers imports lancés sur GitHub", class = "section-sub mt-3"),
        uiOutput("controles_runs_message"),
        sortie_controles("controles_runs")
      ),
      nav_panel(
        title = "Écritures écartées", icon = icon("filter-circle-xmark"),
        value = "ecartees",
        div(class = "mb-2", textOutput("controles_ecartees_resume")),
        checkboxInput("controles_ecartees_montant",
                      "Seulement celles qui portent un montant", FALSE,
                      width = "100%"),
        sortie_controles("controles_ecartees")
      ),
      nav_panel(
        title = "Tables", icon = icon("table"), value = "tables",
        div(class = "small text-muted",
            "Écart : lignes gagnées ou perdues depuis l'import précédent."),
        sortie_controles("controles_tables")
      ),
      nav_panel(
        title = "Application", icon = icon("bug"), value = "application",
        div(class = "small text-muted",
            "Messages du démarrage et erreurs des écrans, toutes sessions",
            " confondues, depuis le dernier démarrage de l'application."),
        sortie_controles("controles_appli")
      )
    )
  )
}

# #### Coquille ####
# UI statique : barre de navigation et onglet de départ construits au
# chargement, avec toutes les dépendances bslib. Le login est un overlay
# affiché ou masqué par shinyjs ; les autres onglets sont insérés après la
# connexion (nav_insert).

# Les constructeurs ui_*() sont publiés pour server.R (cf. R/acces.R).
enregistre_constructeurs_onglets(environment())

ui <- page_fluid(
  # `title` : le titre de l'onglet du navigateur (la marque de la barre est
  # celle de navset_bar()).
  title = "Mazette",
  lang  = "fr",
  useShinyjs(),
  add_busy_spinner(spin = "fading-circle"),
  theme = theme_mazette_ui,
  entete_application(),
  tags$head(tags$link(rel = "stylesheet", type = "text/css",
                      href = feuille_versionnee("style.css"))),
  # Le journal d'usage, si PATH_USAGE est déclaré (cf. R/usage.R).
  tags$head(script_usage(feuille_versionnee("usage.js"))),
  div(id = "login_screen", ui_login()),
  shinyjs::hidden(div(id = "app_screen", ui_app()))
)
