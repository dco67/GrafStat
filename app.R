# =============================================================================
# Statistiques descriptives d'une variable
# Daniel Coulombe, Ph.D. — ISTEAH / dcstats.org
# Version révisée 2026
# =============================================================================

library(shiny)
library(DT)

source("global.R")

# -----------------------------------------------------------------------------
# Interface
# -----------------------------------------------------------------------------

ui <- fluidPage(
  withMathJax(),
  tags$head(
    tags$title("Statistiques descriptives"),
    tags$style(HTML("
      body { font-size: 16px; }
      .control-label, .shiny-input-container > label { font-size: 15.5px; font-weight: 600; }
      .radio label, .checkbox label { font-size: 15.5px; }
      .irs-grid-text { font-size: 11px; }
      .nav-tabs > li > a { font-size: 16px; }
      h2 { font-weight: 600; }
      .bloc-option { background: #f4f7fa; border: 1px solid #dde4ea; border-radius: 6px;
                     padding: 10px 14px 4px 14px; margin-top: 10px; }
      .alerte { background: #fff4e5; border-left: 5px solid #e67e22; padding: 8px 14px;
                margin: 6px 0 10px 0; font-size: 15.5px; }
      .info { background: #eaf3fb; border-left: 5px solid #2e86c1; padding: 8px 14px;
              margin: 6px 0 10px 0; font-size: 15.5px; }
      .interp p { font-size: 16.5px; line-height: 1.65; }
      .calc { font-size: 16px; line-height: 1.7; overflow-x: auto; }
      .calc h4 { margin-top: 22px; color: #2c3e50; }
      #go { font-size: 17px; font-weight: 600; }
      textarea { font-family: monospace; font-size: 15px !important; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:bound', function(e) {
        var el = $(e.target);
        if (!el.hasClass('js-range-slider')) return;
        var s = el.data('ionRangeSlider');
        if (!s) return;
        s.update({
          prettify_enabled: true,
          prettify: function(n) {
            var t = String(n).split('.');
            t[0] = t[0].replace(/\\B(?=(\\d{3})+(?!\\d))/g, '\\u00a0');
            return t.join(',');
          }
        });
      });
    "))
  ),

  # Lien vers le manuel
  div(class = "titre-et-manuel",
    tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
    titlePanel("Statistiques descriptives d'une variable"),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Comprendre la statistique descriptive",
      href = "https://dcstats.org/StatsDescriptives/")
  ),

  tabsetPanel(
    id = "onglet",

    # ---------------------------------------------------------------- Introduction
    tabPanel(
      "Introduction",
      fluidRow(column(
        10, offset = 1,
        br(),
        h3("Objectifs"),
        p("Cette application montre comment décrire une variable par un graphique et par quelques
          nombres : un indice de ", strong("position"), " (où se situent les données), un indice de ",
          strong("dispersion"), " (à quel point elles s'étalent) et un indice de ", strong("forme"),
          " (symétrie, queues, valeurs extrêmes). Elle permet de simuler des données dont on choisit
          la forme, d'y ajouter des valeurs extrêmes pour voir quels indices y résistent, ou
          d'analyser vos propres données."),
        h3("Le niveau de mesure décide des indices permis"),
        tableau_html(
          list(
            "Variables qualitatives" = list(
              c("<b>Nominale</b> : catégories sans ordre (religion, région, couleur)",
                "Mode", "Rapport de variation, DMM, entropie"),
              c("<b>Ordinale</b> : catégories ordonnées (satisfaction, niveau de scolarité)",
                "Mode, médiane, quartiles", "Consensus, rapport de variation")
            ),
            "Variables quantitatives" = list(
              c("<b>Intervalle</b> : écarts mesurables, zéro arbitraire (température en °C, score standardisé)",
                "Moyenne, médiane, mode", "Écart-type, EIQ, étendue"),
              c("<b>Rapport</b> : vrai zéro, valeurs non négatives (revenu, taille, temps)",
                "Mêmes indices + moyenne géométrique", "Mêmes indices + coefficient de variation")
            )
          ),
          c("Niveau de mesure", "Position", "Dispersion"), align = "left"
        ),
        p(style = "margin-top:10px;",
          "Le coefficient de variation et la moyenne géométrique supposent un vrai zéro : diviser par la
          moyenne d'une température en degrés Celsius n'a pas de sens, puisque 0 °C n'est pas une
          absence de température. L'application ne les calcule donc que pour une variable de rapport."),
        h3("Fonctionnement"),
        tags$ol(
          tags$li("Dans l'onglet ", strong("Explorer"), ", choisissez le niveau de mesure."),
          tags$li("Simulez des données (forme, moyenne et écart-type de la population, taille de
                  l'échantillon) ou saisissez les vôtres."),
          tags$li("Cliquez sur ", strong("Générer les données"), " (ou ", strong("Analyser mes données"), ")."),
          tags$li("Choisissez un graphique, puis lisez les sous-onglets ", strong("Statistiques"), ", ",
                  strong("Calculs détaillés"), ", ", strong("Interprétation"), " et ", strong("Données"), ".")
        ),
        div(class = "info",
            strong("Graine aléatoire. "),
            "Avec la même graine et les mêmes réglages, l'application produit exactement les mêmes
            données. Laissez la case vide pour obtenir de nouvelles données à chaque clic."),
        div(class = "info",
            strong("Quartiles. "),
            "Les logiciels n'utilisent pas tous la même règle pour calculer les quartiles d'un
            échantillon (l'application suit celle de R et de la fonction QUARTILE.INCLURE d'Excel) ;
            de petites différences avec un autre logiciel sont normales."),
        br()
      ))
    ),

    # ---------------------------------------------------------------- Explorer
    tabPanel(
      "Explorer",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          radioButtons("typedat", "Niveau de mesure :",
                       choices = c("Nominale", "Ordinale", "Intervalle", "Rapport"),
                       selected = "Rapport", inline = TRUE),
          radioButtons("source", "Données :",
                       choices = c("Simuler des données" = "simul", "Saisir mes données" = "saisie"),
                       selected = "simul", inline = TRUE),

          # ---- Simulation : variable qualitative
          conditionalPanel(
            "input.source == 'simul' && (input.typedat == 'Nominale' || input.typedat == 'Ordinale')",
            fluidRow(
              column(5, numericInput("k", "Nombre de catégories :", value = 5, min = 2, max = 12)),
              column(7, selectInput("repart", "Répartition :",
                                    choices = c("Au hasard" = "hasard", "Égale" = "uniforme",
                                                "Concentrée sur une catégorie" = "concentree",
                                                "Polarisée (deux extrêmes)" = "polarisee")))
            )
          ),

          # ---- Simulation : variable quantitative
          conditionalPanel(
            "input.source == 'simul' && (input.typedat == 'Intervalle' || input.typedat == 'Rapport')",
            selectInput("forme", "Forme de la population :", choices = formes),
            conditionalPanel("input.typedat == 'Intervalle'",
              sliderInput("m", "Moyenne de la population :", min = -100, max = 100, value = 50, step = 1)),
            conditionalPanel("input.typedat == 'Rapport'",
              sliderInput("mr", "Moyenne de la population :", min = 1, max = 100, value = 50, step = 1)),
            sliderInput("s", "Écart-type de la population :", min = 0.5, max = 50, value = 10, step = 0.5),
            checkboxInput("ajout_ext", "Ajouter des valeurs extrêmes", value = FALSE),
            conditionalPanel("input.ajout_ext",
              fluidRow(
                column(6, sliderInput("n_ext", "Nombre :", min = 1, max = 10, value = 3)),
                column(6, radioButtons("cote", "Côté :", choices = c("À droite" = "droite", "À gauche" = "gauche")))
              )
            )
          ),

          conditionalPanel(
            "input.source == 'simul'",
            sliderInput("n", "Taille de l'échantillon :", min = 10, max = 1000, value = 200, step = 10),
            textInput("graine", "Graine aléatoire (facultative) :", value = "", width = "100%")
          ),

          # ---- Saisie
          conditionalPanel(
            "input.source == 'saisie'",
            textAreaInput("donnees", "Vos données :", rows = 8, resize = "vertical", value = "",
                          placeholder = "Collez ou tapez vos données ici"),
            uiOutput("aide_saisie")
          ),

          actionButton("go", "Générer les données", icon = icon("sliders"),
                       class = "btn-success btn-block", style = "margin-top:6px;"),

          # ---- Options du graphique
          div(class = "bloc-option",
            conditionalPanel("input.typedat == 'Nominale'",
              radioButtons("graphQ", "Graphique :", choices = c("Barres", "Secteurs", "Pareto"),
                           selected = "Barres", inline = TRUE)),
            conditionalPanel("input.typedat == 'Ordinale'",
              radioButtons("graphO", "Graphique :",
                           choices = c("Barres", "Secteurs", "Pourcentages cumulés" = "Cumul"),
                           selected = "Barres", inline = TRUE)),
            conditionalPanel(
              "(input.typedat == 'Nominale' && input.graphQ != 'Secteurs') || (input.typedat == 'Ordinale' && input.graphO == 'Barres')",
              radioButtons("axeQ", "Axe vertical :", choices = c("Fréquences", "Pourcentages"),
                           inline = TRUE)),
            conditionalPanel(
              "(input.typedat == 'Nominale' && input.graphQ == 'Secteurs') || (input.typedat == 'Ordinale' && input.graphO == 'Secteurs')",
              radioButtons("etiq", "Étiquettes :", choices = c("Noms", "Fréquences", "Pourcentages"),
                           inline = TRUE)),

            conditionalPanel(
              "input.typedat == 'Intervalle' || input.typedat == 'Rapport'",
              selectInput("graphN", "Graphique :",
                          choices = c("Histogramme", "Courbe de densité" = "Densité",
                                      "Boîte à moustaches" = "Boîte",
                                      "Histogramme + densité + boîte" = "HDB",
                                      "Violon", "Nuage de pluie" = "Pluie")),
              conditionalPanel("input.graphN == 'Histogramme' || input.graphN == 'HDB'",
                sliderInput("classes", "Nombre de classes (suggéré) :", min = 4, max = 50, value = 15)),
              conditionalPanel("input.graphN == 'Histogramme'",
                radioButtons("axeN", "Axe vertical :", choices = c("Fréquences", "Pourcentages", "Densités"),
                             inline = TRUE),
                checkboxInput("cumul", "Distribution cumulative", value = FALSE),
                radioButtons("fract", "Fractiles :", choices = c("Aucun", "Quartiles", "Déciles"),
                             inline = TRUE)),
              conditionalPanel("input.graphN != 'Histogramme' && input.graphN != 'Boîte'",
                sliderInput("adj", "Lissage de la densité :", min = 0.25, max = 3, value = 1, step = 0.05)),
              conditionalPanel("input.graphN == 'Boîte' || input.graphN == 'Violon'",
                checkboxInput("pts", "Afficher les données", value = FALSE)),
              checkboxInput("centre", "Afficher la moyenne et la médiane", value = TRUE)
            )
          ),

          br(),
          wellPanel(
            style = "background: #d6eaf8;",
            fluidRow(
              column(7,
                h4("Daniel Coulombe, Ph.D."),
                p("Institut des Sciences, des Technologies et des Études Avancées d'Haïti"),
                p("2023 ; révision 2026")),
              column(5,
                tags$a(href = "https://isteah.org", target = "_blank",
                       tags$img(src = "ISTEAH_LOGO.png", title = "ISTEAH", width = "100%",
                                style = "max-width:150px;")))
            )
          )
        ),

        mainPanel(
          width = 8,
          uiOutput("messages"),
          plotOutput("graph", height = "540px"),
          tabsetPanel(
            id = "sous",
            tabPanel("Statistiques", uiOutput("tableau")),
            tabPanel("Calculs détaillés", uiOutput("calculs")),
            tabPanel("Interprétation", uiOutput("interp")),
            tabPanel("Données",
                     br(),
                     downloadButton("telecharger", "Télécharger les données (CSV)"),
                     br(), br(),
                     DTOutput("liste"))
          )
        )
      )
    )
  )
)

# -----------------------------------------------------------------------------
# Serveur
# -----------------------------------------------------------------------------

server <- function(input, output, session) {

  # Libellé du bouton selon la source des données
  observeEvent(input$source, {
    updateActionButton(session, "go",
      label = if (input$source == "simul") "Générer les données" else "Analyser mes données")
  })

  output$aide_saisie <- renderUI({
    txt <- switch(input$typedat,
      "Nominale" = "Une catégorie par ligne (ou séparées par des points-virgules). Exemple : Nord ; Sud ; Nord ; Ouest",
      "Ordinale" = "Des codes entiers 1, 2, 3… (1 = catégorie la plus basse), séparés par des espaces, des points-virgules ou des retours à la ligne.",
      "Des nombres séparés par des espaces, des points-virgules ou des retours à la ligne. La virgule décimale est acceptée (12,5).")
    helpText(txt)
  })

  # ------------------------------------------------------------- Données
  dat <- eventReactive(list(input$go, input$typedat), {
    quant <- input$typedat %in% c("Intervalle", "Rapport")
    rapport <- input$typedat == "Rapport"
    out <- list(type = input$typedat, quant = quant, rapport = rapport,
                source = input$source, rejets = character(0), n_plancher = 0,
                ext = numeric(0))

    if (input$source == "simul") {
      g <- suppressWarnings(as.integer(input$graine))
      if (!is.na(g)) set.seed(g)
      if (quant) {
        mu <- if (rapport) input$mr else input$m
        r <- gen_quanti(input$n, input$forme, mu, input$s, rapport,
                        n_ext = if (isTRUE(input$ajout_ext)) input$n_ext else 0,
                        cote = input$cote)
        out$x <- r$x; out$base <- r$base; out$ext <- r$ext; out$n_plancher <- r$n_plancher
        out$demande_ext <- isTRUE(input$ajout_ext)
      } else {
        k <- suppressWarnings(as.integer(input$k))
        if (is.na(k)) k <- 5
        k <- max(2, min(12, k))
        out$f <- gen_quali(input$n, k, input$repart, input$typedat == "Ordinale")
      }
    } else {
      if (!nzchar(trimws(input$donnees))) return(NULL)
      if (quant) {
        r <- lire_quanti(input$donnees)
        if (length(r$x) < 4) return(list(erreur = "Il faut au moins quatre valeurs numériques."))
        if (sd(r$x) == 0) return(list(erreur = "Toutes les valeurs sont identiques : il n'y a aucune dispersion à décrire."))
        out$x <- r$x; out$base <- r$x; out$rejets <- r$rejets
      } else {
        r <- lire_quali(input$donnees, input$typedat == "Ordinale")
        if (length(r$f) < 2) return(list(erreur = "Il faut au moins deux observations."))
        if (nlevels(r$f) < 2) return(list(erreur = "Il faut au moins deux catégories différentes."))
        out$f <- r$f; out$rejets <- r$rejets
      }
    }
    out
  }, ignoreNULL = FALSE)

  # Statistiques
  st <- reactive({
    D <- dat(); req(D, is.null(D$erreur), D$quant)
    st <- stats_quanti(D$x, D$rapport)
    st$d <- dec_auto(st$et)
    st
  })
  st_base <- reactive({
    D <- dat(); req(D, is.null(D$erreur), D$quant, length(D$ext) > 0)
    stats_quanti(D$base, D$rapport)
  })
  sq <- reactive({
    D <- dat(); req(D, is.null(D$erreur), !D$quant)
    stats_quali(D$f)
  })

  # ------------------------------------------------------------- Messages
  output$messages <- renderUI({
    D <- dat()
    if (is.null(D)) return(div(class = "info", "Saisissez vos données, puis cliquez sur ",
                               strong("Analyser mes données"), "."))
    if (!is.null(D$erreur)) return(div(class = "alerte", D$erreur))
    m <- list()
    if (length(D$rejets)) {
      m[[length(m) + 1]] <- div(class = "alerte",
        paste0(length(D$rejets), " élément(s) non reconnu(s) et ignoré(s) : ",
               paste(head(D$rejets, 8), collapse = " ; "),
               if (length(D$rejets) > 8) " ; …" else ""))
    }
    if (D$quant && D$rapport && any(D$x < 0)) {
      m[[length(m) + 1]] <- div(class = "alerte",
        "Les données contiennent des valeurs négatives : une variable de rapport ne peut pas en
        contenir. Vérifiez le niveau de mesure (intervalle ?).")
    }
    if (D$quant && D$n_plancher > 0) {
      fort <- D$n_plancher >= 0.05 * length(D$base)
      m[[length(m) + 1]] <- div(class = "info",
        if (fort) paste0("Effet plancher : une variable de rapport ne peut pas être négative. ",
               D$n_plancher, " tirages négatifs ont été remplacés, ce qui déforme la
               distribution près de zéro (voir l'interprétation).")
        else paste0("Une variable de rapport ne peut pas être négative : ", D$n_plancher,
               " tirage(s) négatif(s) ont été remplacés. L'effet sur la distribution est négligeable."))
    }
    if (D$quant && isTRUE(D$demande_ext) && length(D$ext) == 0) {
      m[[length(m) + 1]] <- div(class = "alerte",
        "Impossible d'ajouter des valeurs extrêmes à gauche : elles seraient négatives.
        Choisissez le côté droit, ou une moyenne plus grande.")
    }
    tagList(m)
  })

  # ------------------------------------------------------------- Graphique
  output$graph <- renderPlot({
    D <- dat(); req(D, is.null(D$erreur))
    if (D$quant) {
      s <- st(); d <- s$d
      xlab <- "Valeurs de la variable X"
      switch(input$graphN,
        "Histogramme" = g_histo(D$x, s, d, input$classes, input$axeN, input$cumul,
                                input$fract, input$centre, D$ext, xlab),
        "Densité" = g_densite(D$x, s, d, input$adj, input$centre, D$ext, xlab, D$rapport),
        "Boîte"   = g_boite(D$x, s, d, input$pts, input$centre, xlab),
        "HDB"     = g_hdb(D$x, s, d, input$classes, input$adj, input$centre, D$ext, xlab, D$rapport),
        "Violon"  = g_violon(D$x, s, d, input$adj, input$pts, input$centre, xlab, D$rapport),
        "Pluie"   = g_pluie(D$x, s, d, input$adj, input$centre, xlab, D$rapport))
    } else {
      q <- sq()
      if (D$type == "Nominale") {
        switch(input$graphQ,
          "Barres"   = g_barres(D$f, q, input$axeQ),
          "Secteurs" = g_secteurs(D$f, q, input$etiq),
          "Pareto"   = g_pareto(D$f, q, input$axeQ))
      } else {
        switch(input$graphO,
          "Barres"   = g_barres(D$f, q, input$axeQ),
          "Secteurs" = g_secteurs(D$f, q, input$etiq),
          "Cumul"    = g_cumul(D$f, q))
      }
    }
  })

  # ------------------------------------------------------------- Tableau
  output$tableau <- renderUI({
    D <- dat(); req(D, is.null(D$erreur))
    if (D$quant) tableau_quanti(D) else tableau_quali(D)
  })

  tableau_quanti <- function(D) {
    s <- st(); d <- s$d
    deux <- length(D$ext) > 0
    sb <- if (deux) st_base() else NULL
    nd <- if (D$rapport) "" else "non défini"
    ligne <- function(lab, f) {
      if (deux) c(lab, f(sb), f(s)) else c(lab, f(s))
    }
    blocs <- list(
      "Effectif" = list(ligne("Nombre d'observations <i>n</i>", function(z) fmt(z$n, 0))),
      "Position" = list(
        ligne("Moyenne", function(z) fmt(z$moyenne, d)),
        ligne("Médiane", function(z) fmt(z$mediane, d)),
        ligne("Moyenne tronquée à 10 %", function(z) fmt(z$tronquee, d)),
        ligne("Mode (sommet de la densité estimée)", function(z) fmt(z$mode, d)),
        ligne("Moyenne géométrique", function(z)
          if (D$rapport) fmt(z$geom, d) else "non définie (pas de vrai zéro)")
      ),
      "Dispersion" = list(
        ligne("Minimum ; maximum", function(z) paste0(fmt(z$min, d), " ; ", fmt(z$max, d))),
        ligne("Étendue", function(z) fmt(z$etendue, d)),
        ligne("Premier et troisième quartiles (Q1 ; Q3)", function(z) paste0(fmt(z$q1, d), " ; ", fmt(z$q3, d))),
        ligne("Écart interquartile (EIQ)", function(z) fmt(z$eiq, d)),
        ligne("Écart moyen à la moyenne", function(z) fmt(z$ecart_moy, d)),
        ligne("Écart moyen à la médiane", function(z) fmt(z$ecart_med, d)),
        ligne("Variance", function(z) fmt(z$variance, d)),
        ligne("Écart-type", function(z) fmt(z$et, d)),
        ligne("Coefficient de variation", function(z)
          if (D$rapport) paste0(fmt(z$cv, 1), "\u00a0%") else "non défini (pas de vrai zéro)")
      ),
      "Forme" = list(
        ligne("Asymétrie (G1)", function(z) fmt(z$G1, 2)),
        ligne("Excès de voussure (G2)", function(z) fmt(z$G2, 2)),
        ligne("Valeurs extrêmes (règle de 1,5 EIQ)", function(z) fmt(z$n_ext, 0))
      )
    )
    ent <- if (deux) c("Statistique", "Sans les valeurs ajoutées", "Avec les valeurs ajoutées")
           else c("Statistique", "Valeur")
    tagList(
      tableau_html(blocs, ent),
      p(style = "margin-top:10px;color:#555;font-size:15px;",
        "La variance et l'écart-type sont ceux de l'échantillon (dénominateur n − 1). G1 et G2 sont
        les estimateurs utilisés par SPSS, jamovi et Excel ; G2 vaut 0 pour une loi normale.")
    )
  }

  tableau_quali <- function(D) {
    q <- sq()
    ord <- D$type == "Ordinale"
    lab <- etiq_cat(D$f)
    fr <- as.numeric(q$tab)
    # Tableau des fréquences
    lignes <- lapply(seq_len(q$k), function(i) {
      v <- c(lab[i], fmt(fr[i], 0), paste0(fmt(100 * q$p[i], 1), "\u00a0%"))
      if (ord) v <- c(v, fmt(sum(fr[1:i]), 0), paste0(fmt(100 * q$cum[i], 1), "\u00a0%"))
      v
    })
    tot <- c("<b>Total</b>", paste0("<b>", fmt(q$N, 0), "</b>"), "<b>100,0\u00a0%</b>")
    if (ord) tot <- c(tot, "", "")
    ent <- c("Catégorie", "Fréquence", "Pourcentage")
    if (ord) ent <- c(ent, "Fréquence cumulée", "Pourcentage cumulé")
    t1 <- tableau_html(list("Distribution des fréquences" = c(lignes, list(tot))), ent)

    mode_txt <- paste0(paste(if (ord || !lettres(D$f)) q$modes else paste0("Catégorie ", q$modes), collapse = ", "),
                       " (fréquence ", fmt(q$fmode, 0), ")")
    pos <- list(c(if (length(q$modes) > 1) "Modes (égalité)" else "Mode", mode_txt))
    if (ord) pos <- c(pos, list(
      c("Médiane", q$q[2]),
      c("Premier et troisième quartiles (Q1 ; Q3)", paste0(q$q[1], " ; ", q$q[3]))))
    disp <- list(
      c("Rapport de variation (RV)", fmt(q$RV, 3)),
      c("Déviation modale moyenne (DMM)", fmt(q$DMM, 3)),
      c("Entropie normalisée", fmt(q$H, 3)))
    if (ord) disp <- c(disp, list(c("Consensus (Tastle et Wierman)", fmt(q$Cns, 3))))
    t2 <- tableau_html(list("Position" = pos, "Dispersion" = disp), c("Indice", "Valeur"))
    tagList(t1, br(), t2,
      p(style = "margin-top:10px;color:#555;font-size:15px;",
        "RV, DMM et entropie valent 0 lorsque toutes les observations sont dans une catégorie ; DMM et
        entropie valent 1 pour une répartition parfaitement égale.",
        if (ord) " Le consensus va de 0 (données partagées entre les deux extrêmes) à 1 (toutes les
        réponses dans une même catégorie)."))
  }

  # ------------------------------------------------------------- Calculs détaillés
  output$calculs <- renderUI({
    D <- dat(); req(D, is.null(D$erreur))
    withMathJax(div(class = "calc", if (D$quant) calculs_quanti(D) else calculs_quali(D)))
  })

  calculs_quanti <- function(D) {
    s <- st(); d <- s$d; x <- D$x; n <- length(x)
    xs <- sort(x)
    m <- s$moyenne
    sc <- sum((x - m)^2)
    m2 <- mean((x - m)^2); m3 <- mean((x - m)^3)
    # Médiane
    if (n %% 2 == 1) {
      j <- (n + 1) / 2
      med_txt <- paste0("\\(n = ", n, "\\) est impair : la médiane est la valeur de rang \\(\\frac{n+1}{2} = ",
                        j, "\\) des données ordonnées, \\(x_{(", j, ")} = ", fmtm(xs[j], d), "\\).")
    } else {
      j <- n / 2
      med_txt <- paste0("\\(n = ", n, "\\) est pair : la médiane est la moyenne des valeurs de rangs ",
                        j, " et ", j + 1, " des données ordonnées, $$\\tilde{x} = \\frac{x_{(", j, ")} + x_{(", j + 1,
                        ")}}{2} = \\frac{", fmtm(xs[j], d), " + ", fmtm(xs[j + 1], d), "}{2} = ",
                        fmtm(s$mediane, d), "$$")
    }
    # Quartile 1 (règle de R)
    pos1 <- 1 + (n - 1) * 0.25; j1 <- floor(pos1); h1 <- pos1 - j1
    q1_txt <- paste0("$$\\text{rang} = 1 + (n - 1) \\times 0{,}25 = ", fmtm(pos1, 2), "$$",
                     "$$Q_1 = x_{(", j1, ")} + ", fmtm(h1, 2),
                     "\\,\\big(x_{(", j1 + 1, ")} - x_{(", j1, ")}\\big) = ", fmtm(xs[j1], d), " + ",
                     fmtm(h1, 2), " \\times (", fmtm(xs[min(n, j1 + 1)], d), " - ", fmtm(xs[j1], d), ") = ",
                     fmtm(s$q1, d), "$$")
    tagList(
      h4("Moyenne"),
      HTML(paste0("$$\\bar{x} = \\frac{\\sum x_i}{n} = \\frac{", fmtm(sum(x), d), "}{", n, "} = ",
                  fmtm(m, d), "$$")),
      h4("Médiane"),
      HTML(med_txt),
      h4("Quartiles et écart interquartile"),
      p("Le premier quartile se trouve au rang \\(1 + (n-1) \\times 0{,}25\\) des données ordonnées,
        en interpolant entre les deux valeurs voisines ; le troisième, au rang \\(1 + (n-1) \\times 0{,}75\\)."),
      HTML(q1_txt),
      HTML(paste0("$$\\text{EIQ} = Q_3 - Q_1 = ", fmtm(s$q3, d), " - ", fmtm(s$q1, d), " = ",
                  fmtm(s$eiq, d), "$$")),
      h4("Variance et écart-type"),
      HTML(paste0("$$s^2 = \\frac{\\sum (x_i - \\bar{x})^2}{n - 1} = \\frac{", fmtm(sc, d), "}{", n - 1,
                  "} = ", fmtm(s$variance, d), " \\qquad s = \\sqrt{", fmtm(s$variance, d), "} = ",
                  fmtm(s$et, d), "$$")),
      h4("Écart moyen"),
      HTML(paste0("$$\\text{EM} = \\frac{\\sum |x_i - \\bar{x}|}{n} = \\frac{", fmtm(sum(abs(x - m)), d),
                  "}{", n, "} = ", fmtm(s$ecart_moy, d), "$$")),
      if (D$rapport) tagList(
        h4("Coefficient de variation"),
        HTML(paste0("$$\\text{CV} = \\frac{s}{\\bar{x}} \\times 100 = \\frac{", fmtm(s$et, d), "}{",
                    fmtm(m, d), "} \\times 100 = ", fmtm(s$cv, 1), "\\,\\%$$"))
      ),
      h4("Asymétrie"),
      HTML(paste0("$$m_2 = \\frac{\\sum (x_i - \\bar{x})^2}{n} = ", fmtm(m2, d),
                  " \\qquad m_3 = \\frac{\\sum (x_i - \\bar{x})^3}{n} = ", fmtm(m3, d), "$$",
                  "$$G_1 = \\frac{\\sqrt{n(n-1)}}{n-2} \\times \\frac{m_3}{m_2^{3/2}} = \\frac{\\sqrt{",
                  n, " \\times ", n - 1, "}}{", n - 2, "} \\times \\frac{", fmtm(m3, d), "}{",
                  fmtm(m2^1.5, d), "} = ", fmtm(s$G1, 3), "$$")),
      h4("Bornes des valeurs extrêmes (règle de Tukey)"),
      HTML(paste0("$$Q_1 - 1{,}5 \\times \\text{EIQ} = ", fmtm(s$bornes[1], d),
                  " \\qquad Q_3 + 1{,}5 \\times \\text{EIQ} = ", fmtm(s$bornes[2], d), "$$")),
      p(paste0(s$n_ext, " observation(s) se trouvent hors de ces bornes."))
    )
  }

  calculs_quali <- function(D) {
    q <- sq(); fr <- as.numeric(q$tab); N <- q$N; k <- q$k
    ord <- D$type == "Ordinale"
    termes_dmm <- somme_tex(paste0("(", q$fmode, " - ", fr, ")"), par = 6)
    pp <- q$p
    termes_h <- somme_tex(paste0(fmtm(pp[pp > 0], 3), " \\ln ", fmtm(pp[pp > 0], 3)), par = 4)
    s_h <- sum(pp[pp > 0] * log(pp[pp > 0]))
    tagList(
      h4("Rapport de variation"),
      p("Proportion des observations qui ne sont pas dans la catégorie modale : c'est la probabilité
        qu'une observation tirée au hasard ne tombe pas dans le mode."),
      HTML(paste0("$$\\text{RV} = 1 - \\frac{f_{\\text{mode}}}{N} = 1 - \\frac{", q$fmode, "}{", N,
                  "} = ", fmtm(q$RV, 3), "$$")),
      h4("Déviation modale moyenne"),
      p("Compare chaque fréquence à celle du mode : 0 si toutes les observations sont dans une seule
        catégorie, 1 si la répartition entre les \\(k\\) catégories est égale."),
      HTML(paste0("$$\\begin{aligned}\\sum_{i=1}^{k} (f_{\\text{mode}} - f_i) &= ", termes_dmm,
                  " = ", sum(q$fmode - fr), "\\end{aligned}$$",
                  "$$\\text{DMM} = 1 - \\frac{\\sum (f_{\\text{mode}} - f_i)}{N(k-1)} = 1 - \\frac{",
                  sum(q$fmode - fr), "}{", N, " \\times ", k - 1, "} = ", fmtm(q$DMM, 3), "$$")),
      h4("Entropie normalisée"),
      p("Mesure d'incertitude : à quel point est-il difficile de deviner la catégorie d'une observation
        tirée au hasard ? Elle vaut 0 si toutes les observations sont dans une catégorie et 1 si elles
        se répartissent également."),
      HTML(paste0("$$\\begin{aligned}\\sum p_i \\ln p_i &= ", termes_h, " = ", fmtm(s_h, 3),
                  "\\end{aligned}$$",
                  "$$H = -\\frac{\\sum p_i \\ln p_i}{\\ln k} = -\\frac{", fmtm(s_h, 3), "}{\\ln ", k,
                  "} = ", fmtm(q$H, 3), "$$")),
      if (ord) tagList(
        h4("Médiane et quartiles"),
        p(paste0("La médiane est la première catégorie dont le pourcentage cumulé atteint 50 % ; Q1 et Q3,
          celles qui atteignent 25 % et 75 %. Ici : Q1 = ", q$q[1], ", médiane = ", q$q[2], ", Q3 = ",
          q$q[3], ".")),
        h4("Consensus (Tastle et Wierman, 2007)"),
        p("Les catégories sont codées \\(X_i = 1, 2, \\ldots, k\\). Le consensus pénalise les réponses
          éloignées de la moyenne des codes, en proportion de l'étendue \\(d_X = k - 1\\)."),
        HTML(paste0("$$\\mu_X = \\sum p_i X_i = ", fmtm(q$mu, 3), " \\qquad d_X = ", q$dx, "$$",
                    "$$\\text{Cns} = 1 + \\sum_{i=1}^{k} p_i \\log_2\\!\\left(1 - \\frac{|X_i - \\mu_X|}{d_X}\\right)$$",
                    "$$\\begin{aligned}\\sum p_i \\log_2(\\ldots) &= ", somme_tex(fmtm(q$termes, 3), par = 5),
                    " = ", fmtm(sum(q$termes), 3), "\\end{aligned}$$",
                    "$$\\text{Cns} = 1 ", if (sum(q$termes) < 0) "- " else "+ ", fmtm(abs(sum(q$termes)), 3),
                    " = ", fmtm(q$Cns, 3), "$$")),
        p("Le consensus vaut 1 lorsque toutes les réponses sont dans une même catégorie, 0 lorsqu'elles
          se partagent également entre les deux extrêmes ; une répartition égale entre toutes les catégories
          donne une valeur intermédiaire (de 0,33 pour 3 catégories à environ 0,5 pour 10).")
      )
    )
  }

  # ------------------------------------------------------------- Interprétation
  output$interp <- renderUI({
    D <- dat(); req(D, is.null(D$erreur))
    div(class = "interp", br(), if (D$quant) interp_quanti(D) else interp_quali(D))
  })

  interp_quanti <- function(D) {
    s <- st(); d <- s$d
    par <- list()
    dif <- (s$moyenne - s$mediane) / s$et
    sens <- if (s$G1 > 0) "à droite" else "à gauche"
    forme <- if (abs(s$G1) < 0.5) {
      paste0("La distribution est à peu près symétrique (G1 = ", fmt(s$G1, 2),
             ") : la moyenne (", fmt(s$moyenne, d), ") et la médiane (", fmt(s$mediane, d),
             ") sont proches",
             if (!is.na(s$G2) && s$G2 < -1)
               ". La symétrie ne garantit toutefois pas que les données se regroupent autour de ce centre : voir la voussure ci-dessous."
             else ", et l'une ou l'autre résume bien le centre.")
    } else {
      paste0("La distribution est ", if (abs(s$G1) < 1) "modérément" else "fortement",
             " asymétrique ", sens, " (G1 = ", fmt(s$G1, 2), "). La moyenne (", fmt(s$moyenne, d),
             ") est tirée vers la longue queue, ", if (s$G1 > 0) "au-dessus" else "au-dessous",
             " de la médiane (", fmt(s$mediane, d), ") : l'écart représente ",
             fmt(abs(dif), 2), " écart-type. Pour décrire le centre, la médiane est ici plus représentative.")
    }
    par[[1]] <- p(strong("Position et forme. "), forme)
    vous <- if (is.na(s$G2)) "" else if (s$G2 > 1) {
      paste0("L'excès de voussure est positif (G2 = ", fmt(s$G2, 2), ") : les queues sont plus épaisses
             que celles d'une loi normale, et les valeurs éloignées du centre sont plus fréquentes.")
    } else if (s$G2 < -1) {
      paste0("L'excès de voussure est négatif (G2 = ", fmt(s$G2, 2), ") : la distribution est plus plate
             qu'une loi normale, avec des queues courtes ; c'est le cas d'une distribution uniforme ou bimodale.
             Un graphique permet de trancher.")
    } else {
      paste0("L'excès de voussure est proche de 0 (G2 = ", fmt(s$G2, 2), ") : l'épaisseur des queues
             ressemble à celle d'une loi normale.")
    }
    par[[2]] <- p(vous)
    disp <- paste0("L'écart-type vaut ", fmt(s$et, d), " : en moyenne, les observations s'écartent de
                   la moyenne d'environ cette quantité. La moitié centrale des données s'étend de ",
                   fmt(s$q1, d), " à ", fmt(s$q3, d), " (EIQ = ", fmt(s$eiq, d), ").")
    if (D$rapport && is.finite(s$cv)) {
      disp <- paste0(disp, " Le coefficient de variation (", fmt(s$cv, 1), "\u00a0%) exprime cet écart-type
                     en proportion de la moyenne ; il permet de comparer la dispersion de variables
                     mesurées dans des unités différentes. ",
                     if (s$cv < 15) "La dispersion est faible relativement au niveau moyen."
                     else if (s$cv < 35) "La dispersion relative est modérée."
                     else "La dispersion relative est forte.")
    }
    if (!D$rapport) {
      disp <- paste0(disp, " La variable étant d'intervalle, le coefficient de variation n'est pas
                     calculé : son zéro est arbitraire, et la même dispersion donnerait un coefficient
                     différent si l'on déplaçait l'origine de l'échelle.")
    }
    par[[3]] <- p(strong("Dispersion. "), disp)
    ext <- if (s$n_ext == 0) {
      "Aucune observation ne dépasse les bornes de Tukey (Q1 − 1,5 EIQ et Q3 + 1,5 EIQ)."
    } else {
      paste0(s$n_ext, " observation(s) dépassent les bornes de Tukey (", fmt(s$bornes[1], d), " et ",
             fmt(s$bornes[2], d), "). Ce ne sont pas forcément des erreurs : dans une distribution
             asymétrique ou à queues épaisses, quelques valeurs éloignées sont attendues. Il faut
             les examiner avant de décider quoi en faire.")
    }
    par[[4]] <- p(strong("Valeurs extrêmes. "), ext)
    if (length(D$ext) > 0) {
      sb <- st_base()
      chg <- function(a, b) paste0(fmt(a, d), " à ", fmt(b, d))
      par[[5]] <- p(HTML(paste0("<b>Effet des ", length(D$ext), " valeur(s) ajoutée(s).</b> ",
        "La moyenne passe de ", chg(sb$moyenne, s$moyenne), " et l'écart-type de ", chg(sb$et, s$et),
        ", alors que la médiane passe seulement de ", chg(sb$mediane, s$mediane), " et l'EIQ de ",
        chg(sb$eiq, s$eiq), ". La médiane et l'EIQ sont des indices <b>robustes</b> : ils dépendent ",
        "du rang des observations, pas de leur distance au centre. La moyenne et l'écart-type, eux, ",
        "accordent un poids à chaque valeur selon son éloignement ; quelques valeurs extrêmes ",
        "suffisent à les déplacer.")))
    }
    if (D$n_plancher >= 0.05 * length(D$base)) {
      par[[length(par) + 1]] <- p(strong("Effet plancher. "),
        "Une variable de rapport ne peut pas descendre sous zéro. Avec une moyenne proche de zéro et
        un grand écart-type, les valeurs s'accumulent près de 0 et la distribution devient asymétrique
        à droite, quelle que soit la forme choisie. C'est ce qu'on observe pour des durées, des
        revenus ou des nombres d'événements.")
    }
    tagList(par)
  }

  interp_quali <- function(D) {
    q <- sq(); ord <- D$type == "Ordinale"
    lab <- function(v) if (ord || !lettres(D$f)) paste0("« ", v, " »") else paste0("« Catégorie ", v, " »")
    par <- list()
    par[[1]] <- p(strong("Position. "),
      if (length(q$modes) == 1) {
        paste0("La catégorie la plus fréquente (le mode) est ", lab(q$modes), ", avec ",
               fmt(q$fmode, 0), " observations sur ", fmt(q$N, 0), " (", fmt_pct(q$fmode / q$N), ").")
      } else {
        paste0("Plusieurs catégories sont à égalité pour le premier rang (", paste(sapply(q$modes, lab), collapse = ", "),
               ") : la distribution a plusieurs modes, ce qui affaiblit le mode comme résumé.")
      },
      if (ord) paste0(" Pour une variable ordinale, la médiane est plus informative : la moitié des
        observations se situent dans la catégorie ", lab(q$q[2]), " ou en dessous. La moitié centrale des
        observations s'étend de la catégorie ", lab(q$q[1]), " (Q1) à la catégorie ", lab(q$q[3]), " (Q3)."))
    par[[2]] <- p(strong("Dispersion. "),
      paste0("Le rapport de variation vaut ", fmt(q$RV, 3), " : en tirant une observation au hasard,
        on a ", fmt_pct(q$RV, 0), " de chances qu'elle ne soit pas dans la catégorie modale. La DMM (",
        fmt(q$DMM, 3), ") et l'entropie normalisée (", fmt(q$H, 3), ") indiquent une dispersion ",
        if (q$H >= 0.9) "très élevée : les observations se répartissent presque également entre les catégories."
        else if (q$H >= 0.67) "élevée : les observations se répartissent entre plusieurs catégories, sans être également réparties."
        else if (q$H >= 0.33) "moyenne."
        else "faible : les observations sont concentrées dans très peu de catégories.",
        if (q$fmode / q$N > 0.5) paste0(" La catégorie modale regroupe à elle seule plus de la moitié des observations (",
                                         fmt_pct(q$fmode / q$N), ").") else ""))
    if (ord) {
      par[[3]] <- p(strong("Consensus. "),
        paste0("Le consensus vaut ", fmt(q$Cns, 3), ". ",
          if (q$Cns >= 0.7) "Les réponses se regroupent autour d'une même zone de l'échelle : il y a un net accord."
          else if (q$Cns >= 0.5) "L'accord est modéré : les réponses s'étalent, sans former deux camps."
          else if (q$Cns >= 0.35) "Les réponses sont très étalées, ce qui suggère un désaccord."
          else "Les réponses se partagent entre les deux extrêmes de l'échelle : il y a dissension, deux groupes s'opposent.",
          " Contrairement au rapport de variation, le consensus tient compte de l'ordre : des réponses
          réparties entre deux catégories voisines traduisent plus d'accord que des réponses réparties
          entre les deux extrêmes."))
    }
    tagList(par)
  }

  # ------------------------------------------------------------- Données
  table_donnees <- reactive({
    D <- dat(); req(D, is.null(D$erreur))
    if (D$quant) {
      s <- st()
      df <- data.frame(Observation = seq_along(D$x), Valeur = D$x,
                       `Cote z` = (D$x - s$moyenne) / s$et, check.names = FALSE)
      if (length(D$ext)) {
        df$Statut <- c(rep("", length(D$base)), rep("Valeur ajoutée", length(D$ext)))
      }
      df
    } else {
      setNames(data.frame(seq_along(D$f), as.character(D$f)), c("Observation", "Catégorie"))
    }
  })

  output$liste <- renderDT({
    df <- table_donnees()
    w <- datatable(df, rownames = FALSE, class = "cell-border stripe",
      options = list(pageLength = 15, lengthMenu = c(15, 50, 100),
        language = list(
          paginate = list(previous = "Précédent", "next" = "Suivant"),
          search = "Rechercher :", info = "Lignes _START_ à _END_ sur _TOTAL_",
          infoEmpty = "Aucune ligne", lengthMenu = "Afficher _MENU_ lignes",
          emptyTable = "Aucune donnée")))
    if ("Valeur" %in% names(df)) {
      w <- formatRound(w, "Valeur", digits = st()$d, dec.mark = ",", mark = "\u202f")
      w <- formatRound(w, "Cote z", digits = 2, dec.mark = ",", mark = "\u202f")
    }
    w
  })

  output$telecharger <- downloadHandler(
    filename = function() paste0("donnees-", tolower(dat()$type), ".csv"),
    content = function(file) {
      write.csv2(table_donnees(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui = ui, server = server)
