# ===========================================================================
# QualFit — Qualité d'ajustement en régression linéaire
# app.R : interface et logique réactive. Le moteur est dans global.R.
# ===========================================================================

library(shiny)
library(bslib)
library(plotly)

source("global.R")

COUL_POINTS <- "#3498DB"
COUL_DROITE <- "#E74C3C"
COUL_VRAIE  <- "#27AE60"

ui <- page_navbar(

  title = "Qualité d'ajustement en régression linéaire",
  lang  = "fr",
  id    = "nav_principal",

  theme = bs_theme(
    bootswatch = "flatly",
    # local = FALSE : la police est chargée par le navigateur, non téléchargée
    # par le serveur au démarrage. Sans accès à Google Fonts, l'application
    # démarre quand même et utilise les polices de repli.
    base_font = font_collection(
      font_google("Inter", local = FALSE),
      "system-ui", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"
    )
  ),

  header = tagList(
    withMathJax()
  ),

  # ================================================================
  # INTRODUCTION
  # ================================================================
  nav_panel(
    "Introduction",
    icon = icon("book-open"),

    card(
      card_body(
        uiOutput("ui_intro")
      )
    )
  ),

  # ================================================================
  # GALERIE CANNONBALL
  # ================================================================
  nav_panel(
    "Galerie cannonball",
    icon = icon("grip"),

    layout_sidebar(

      sidebar = sidebar(
        width = 320,
        padding = "0.75rem",

        card(
          card_header("Galerie cannonball"),

          sliderInput(
            "r_cible",
            "Corrélation commune r :",
            min = -0.95,
            max = 0.95,
            value = 0.6,
            step = 0.05
          ),

          numericInput(
            "n_canon",
            "N par graphique :",
            value = 50,
            min = 10,
            max = 200
          ),

          numericInput("seed_canon", "Graine de la galerie :", value = 42, min = 1, max = 2147483647, step = 1),

          actionButton(
            "btn_canon",
            "Générer la galerie",
            class = "btn-primary w-100 mt-2"
          ),

          hr(),

          checkboxInput(
            "reveler_canon",
            "Révéler le mécanisme de chaque nuage",
            value = FALSE
          ),
          tags$small(
            class = "text-muted",
            "Essayez d'abord de décrire chaque nuage sans aide, puis cochez la case pour comparer votre lecture au mécanisme qui l'a produit."
          )
        )
      ),

      card(
        card_body(
          uiOutput("ui_galerie")
        )
      )
    )
  ),

  # ================================================================
  # SIMULATION
  # ================================================================
  nav_panel(
    "Simulation",
    icon = icon("dice"),

    layout_sidebar(

      # --------------------------------------------------------------
      # SIDEBAR PROPRE À LA SIMULATION
      # --------------------------------------------------------------
      sidebar = sidebar(
        width = 320,
        padding = "0.5rem",

        accordion(
          open = "dist",

          accordion_panel(
            "Distribution de X",
            value = "dist",
            icon = icon("chart-bar"),

            selectInput(
              "dist_x",
              NULL,
              choices = c(
                "Normale",
                "Uniforme",
                "Exponentielle",
                "Chi-carré"
              )
            ),

            uiOutput("ui_dist_params"),

            layout_columns(
              col_widths = c(6, 6),

              numericInput(
                "n_sim",
                "N :",
                value = 100,
                min = 20,
                max = 500
              ),

              numericInput(
                "seed_sim",
                "Graine :",
                value = 42,
                min = 1
              )
            )
          ),

          accordion_panel(
            "Paramètres de régression",
            value = "reg",
            icon = icon("sliders"),

            sliderInput(
              "icept",
              "Intercept (β₀) :",
              min = -10,
              max = 10,
              value = 0,
              step = 0.5
            ),

            sliderInput(
              "slp",
              "Pente (β₁) :",
              min = -2,
              max = 2,
              value = 0.5,
              step = 0.1
            ),

            sliderInput(
              "bruit",
              "Niveau de bruit (σ) :",
              min = 0,
              max = 5,
              value = 1,
              step = 0.1
            )
          ),

          accordion_panel(
            "Facteurs de violation",
            value = "viol",
            icon = icon("triangle-exclamation"),

            sliderInput(
              "courb",
              "Courbure :",
              min = 0,
              max = 2,
              value = 0,
              step = 0.1
            ),

            tags$small(class = "text-muted", "Ajoute le terme courbure × X² à la relation moyenne. Son effet dépend de l’échelle et de la position de X."),

            sliderInput(
              "hetero",
              "Hétéroscédasticité :",
              min = 0,
              max = 3,
              value = 0,
              step = 0.1
            ),

            tags$small(class = "text-muted", "Dans cette simulation, la dispersion augmente avec X : c’est une forme classique en entonnoir. D’autres formes d’hétéroscédasticité sont possibles."),

            sliderInput(
              "n_outliers",
              "Observations perturbées :",
              min = 0,
              max = 10,
              value = 0,
              step = 1
            ),

            tags$small(class = "text-muted", "Une perturbation aléatoire est ajoutée aux observations sélectionnées ; elles ne sont pas nécessairement aberrantes ou influentes."),
            hr(),

            tags$small(
              class = "text-muted fw-bold",
              "Distribution des erreurs :"
            ),

            sliderInput(
              "df_err",
              "Queues lourdes (df) :",
              min = 3,
              max = 30,
              value = 30,
              step = 1
            ),

            tags$small(
              class = "text-muted",
              "df = 30 : base normale ; df faible : queues plus lourdes. Si l’asymétrie est positive, la distribution est transformée."
            ),

            sliderInput(
              "asymetrie",
              "Asymétrie :",
              min = 0,
              max = 3,
              value = 0,
              step = 0.1
            ),

            tags$small(
              class = "text-muted",
              "0 = symétrique ; augmenter le réglage accentue progressivement l’asymétrie à droite."
            )
          )
        )
      ),

      # --------------------------------------------------------------
      # SOUS-ONGLETS DE LA SIMULATION
      # --------------------------------------------------------------
      navset_card_underline(
        id = "tabs_simulation",

        # ============================================================
        # MODÈLE AJUSTÉ
        # ============================================================
        nav_panel(
          "Modèle ajusté",
          icon = icon("chart-line"),

          card_body(
            fillable = FALSE,
            uiOutput("ui_alertes"),
            layout_columns(
              col_widths = c(8, 4),
              div(
                checkboxInput(
                  "show_vraie",
                  "Afficher la relation moyenne simulée E(Y | X)",
                  value = FALSE
                ),
                plotly::plotlyOutput("plot_scatter", height = "400px"),
                p(
                  class = "text-muted mt-2",
                  "La droite rouge est le modèle linéaire ajusté aux données. ",
                  "La courbe verte, facultative, est la relation moyenne qui a servi à simuler les données ; ",
                  "en pratique, elle est inconnue. Comparez la droite au nuage, puis examinez les résidus ",
                  "dans le sous-onglet Postulats."
                )
              ),
              uiOutput("ui_resultats")
            )
          )
        ),

        # ============================================================
        # POSTULATS
        # ============================================================
        nav_panel(
          "Postulats",
          icon = icon("magnifying-glass"),

          card_body(
            fillable = FALSE,

            navset_tab(
              id = "tabs_postulats",

              nav_panel(
                "Résidus vs ajustées",

                layout_columns(
                  col_widths = c(6, 6),
                  radioButtons(
                    "resid_axe",
                    "Abscisse du graphique :",
                    choices = c("Valeurs ajustées" = "ajust", "X" = "x"),
                    selected = "ajust",
                    inline = TRUE
                  ),
                  checkboxInput("show_dispersion", "Afficher la dispersion locale des résidus", value = FALSE)
                ),
                tags$p(class = "text-muted", "En régression simple, les valeurs ajustées sont une fonction linéaire de X : les deux abscisses montrent la même structure, mais l’axe est inversé si la pente estimée est négative et très resserré si elle est proche de zéro. La bande relie les moyennes locales des résidus ± deux écarts-types, calculées dans cinq groupes ordonnés selon l’abscisse. Elle illustre la dispersion et non un intervalle de confiance ; aux extrémités, elle prolonge les résumés des groupes extrêmes."),
                plotly::plotlyOutput(
                  "plot_resid",
                  height = "450px"
                )
              ),

              nav_panel(
                "QQ-plot",

                tags$p(class = "text-muted", "Examinez surtout la forme générale : quelques points peuvent sortir de la bande indicative par hasard. Cette bande est approximative : sa couverture n’a pas été calibrée pour les résidus du modèle. Elle ne constitue pas une enveloppe simultanée."),
                plotly::plotlyOutput(
                  "plot_qq",
                  height = "450px"
                )
              ),

              nav_panel(
                "Tests",

                card_body(
            fillable = FALSE,
                  uiOutput("ui_tests"),
                  plotly::plotlyOutput("plot_cook", height = "300px"),
                  uiOutput("ui_synthese")
                )
              )
            )
          )
        ),

        # ============================================================
        # INTERPRÉTATION
        # ============================================================
        nav_panel(
          "Interprétation",
          icon = icon("pen"),

          card_body(
            fillable = FALSE,
            uiOutput("ui_interpretation")
          )
        ),

        # ============================================================
        # RÉPÉTITIONS
        # ============================================================
        nav_panel(
          "Répétitions",
          icon = icon("repeat"),

          card_body(
            fillable = FALSE,
            p(
              "Un seul échantillon peut tromper. Ce sous-onglet tire de nombreux nouveaux échantillons ",
              "avec ", tags$b("exactement les mêmes réglages"), " que la barre latérale (seule la graine change) ",
              "et compte, pour chaque test, la proportion d’échantillons où il est significatif au seuil de 5 %."
            ),
            layout_columns(
              col_widths = c(4, 4, 4),
              numericInput("n_rep", "Nombre d’échantillons :", value = 200, min = 50, max = 500, step = 50),
              div(class = "pt-4", actionButton("btn_rep", "Lancer les répétitions", class = "btn-primary w-100")),
              div(class = "pt-4 text-muted small", "Échantillon k : graine = graine de la barre latérale + k.")
            ),
            uiOutput("ui_repetitions"),
            plotly::plotlyOutput("plot_rep_r2", height = "320px")
          )
        )
      )
    )
  ),
  # Lien vers le manuel
  nav_spacer(),
  nav_item(tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  li:has(> a.lien-manuel), .nav-item:has(> a.lien-manuel) { margin-left: auto; }
  .navbar a.lien-manuel, .nav a.lien-manuel { padding: 4px 14px !important; font-size: 18px; }
"))),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Qualité d’ajustement en régression linéaire",
      href = "https://dcstats.org/QualFit/"))

)

server <- function(input, output, session) {
  # ── UI paramètres distribution ────────────────────────────────────
  output$ui_dist_params <- renderUI({
    switch(input$dist_x,
      "Normale" = layout_columns(
        col_widths = c(6, 6),
        numericInput("mu", "μ :", value = 0, step = 1),
        numericInput("sigma", "σ de X :", value = 1, min = 0.1, step = 0.5)
      ),
      "Uniforme" = layout_columns(
        col_widths = c(6, 6),
        numericInput("unif_a", "Min :", value = 0, step = 1),
        numericInput("unif_b", "Max :", value = 10, step = 1)
      ),
      "Exponentielle" = numericInput("lambda", "λ :",
        value = 1, min = 0.1, step = 0.1
      ),
      "Chi-carré" = numericInput("df_chi", "df :",
        value = 5, min = 1, step = 1
      )
    )
  })

  # ── Quartet d'Anscombe ───────────────────────────────────────────────────
  output$plot_anscombe <- plotly::renderPlotly({
    titres <- c(
      "I — Relation linéaire", "II — Relation courbe",
      "III — Une valeur aberrante", "IV — Un point à fort levier"
    )

    panneaux <- lapply(1:4, function(i) {
      x <- datasets::anscombe[[paste0("x", i)]]
      y <- datasets::anscombe[[paste0("y", i)]]
      ft <- lm(y ~ x)
      xr <- seq(min(x), max(x), length.out = 50)
      yr <- predict(ft, newdata = data.frame(x = xr))

      plotly::plot_ly() %>%
        plotly::add_trace(
          x = x, y = y, type = "scatter", mode = "markers",
          marker = list(color = COUL_POINTS, size = 8),
          showlegend = FALSE,
          hovertemplate = "X : %{x}<br>Y : %{y:.2f}<extra></extra>"
        ) %>%
        plotly::add_trace(
          x = xr, y = yr, type = "scatter", mode = "lines",
          line = list(color = COUL_DROITE, width = 2),
          showlegend = FALSE, hoverinfo = "skip"
        ) %>%
        plotly::layout(xaxis = list(title = "X"), yaxis = list(title = "Y"))
    })

    r2 <- vapply(1:4, function(i) {
      summary(lm(datasets::anscombe[[paste0("y", i)]] ~ datasets::anscombe[[paste0("x", i)]]))$r.squared
    }, numeric(1))

    # Les titres des sous-graphiques sont des annotations : plotly::subplot()
    # ne conserve qu'un seul titre de figure.
    annot <- lapply(1:4, function(i) list(
      text = paste0("<b>", titres[i], "</b> — R² = ", fmt_n(r2[i], 3)),
      x = c(0.225, 0.775, 0.225, 0.775)[i], y = c(1.0, 1.0, 0.44, 0.44)[i],
      xref = "paper", yref = "paper", xanchor = "center", yanchor = "bottom",
      showarrow = FALSE, font = list(size = 12)
    ))

    plotly::subplot(panneaux, nrows = 2, margin = c(0.06, 0.06, 0.08, 0.08),
                    shareX = FALSE, shareY = FALSE, titleX = TRUE, titleY = TRUE) %>%
      plotly::layout(annotations = annot, margin = list(t = 40)) %>%
      plotly_fr()
  }) %>%
    bindCache("anscombe")   # Graphique fixe : dessiné une seule fois pour tous.

  # ── Introduction ─────────────────────────────────────────────────────────
  output$ui_intro <- renderUI({
    ui_intro_regajust()
  })

  # ── Galerie ───────────────────────────────────────────────────────────────
  # Générée dès l'ouverture avec les réglages par défaut, puis à chaque clic.
  galerie_result <- eventReactive(input$btn_canon, {
    validate(
      need(is.numeric(input$n_canon) && length(input$n_canon) == 1 && is.finite(input$n_canon) && input$n_canon >= 10 && input$n_canon <= 200 && input$n_canon == floor(input$n_canon), "N doit être un entier entre 10 et 200."),
      need(is.numeric(input$seed_canon) && length(input$seed_canon) == 1 && is.finite(input$seed_canon) && input$seed_canon >= 1 && input$seed_canon <= .Machine$integer.max && input$seed_canon == floor(input$seed_canon), "La graine doit être un entier positif valide.")
    )
    donnees <- tryCatch(
      galerie_partagee(input$r_cible, input$n_canon, input$seed_canon),
      error = function(e) { message("QualFit — galerie : ", conditionMessage(e)); NULL }
    )
    list(data = donnees, r = input$r_cible, n = input$n_canon, seed = input$seed_canon)
  }, ignoreNULL = FALSE)

  output$ui_galerie <- renderUI({
    g <- galerie_result()

    if (is.null(g$data)) {
      return(div(
        class = "alert alert-warning",
        "La génération a échoué. Vérifiez les paramètres et consultez la console R pour connaître la cause."
      ))
    }

    tagList(
      div(
        class = "alert alert-primary mb-3",
        tags$b(paste0("Les 16 nuages ont exactement la même corrélation : r = ", fmt_n(g$r, 2),
                      " (R² = ", fmt_n(g$r^2, 3), ")")),
        " | N = ", g$n, " | Graine = ", g$seed,
        tags$p(class = "mb-0 mt-2", "Observez les formes, les regroupements et les points isolés. Que vous apprend chaque nuage que la corrélation seule ne montre pas ? Pour lire la forme, les axes sont ramenés à l’intervalle [0 ; 1].")
      ),

      # Grille de graphiques
      div(
        style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(240px, 1fr)); gap: 12px;",
        lapply(1:16, function(i) {
          div(
            plotly::plotlyOutput(paste0("plot_canon_", i), height = "200px"),
            uiOutput(paste0("txt_canon_", i))
          )
        })
      )
    )
  })

  # Légendes : nom et mécanisme révélés à la demande.
  lapply(1:16, function(i) {
    output[[paste0("txt_canon_", i)]] <- renderUI({
      if (!isTRUE(input$reveler_canon)) {
        return(NULL)
      }
      div(class = "small mt-1",
          tags$b(paste0(i, ". ", noms_cannonball[i])),
          tags$br(),
          tags$span(class = "text-muted", explications_cannonball[i]))
    })
  })

  # Les 16 graphiques
  lapply(1:16, function(i) {
    output[[paste0("plot_canon_", i)]] <- plotly::renderPlotly({
      g <- galerie_result()
      req(g$data)
      d <- g$data[[i]]
      reveler <- isTRUE(input$reveler_canon)

      ft <- lm(y ~ x, data = d)
      xr <- seq(min(d$x), max(d$x), length.out = 50)
      yr <- predict(ft, newdata = data.frame(x = xr))

      couleurs <- if (reveler && i %in% c(11, 12, 14)) {
        ifelse(d$groupe == 1, COUL_POINTS, "#E67E22")
      } else COUL_POINTS

      fig <- plotly::plot_ly() %>%
        plotly::add_trace(
          x = d$x, y = d$y,
          type = "scatter", mode = "markers",
          marker = list(color = couleurs, size = 5, opacity = 0.75),
          showlegend = FALSE,
          hovertemplate = "x : %{x:.2f}<br>y : %{y:.2f}<extra></extra>"
        ) %>%
        plotly::add_trace(
          x = xr, y = yr,
          type = "scatter", mode = "lines",
          line = list(color = COUL_DROITE, width = 2),
          showlegend = FALSE, hoverinfo = "skip"
        )

      # Droites de comparaison, révélées avec le mécanisme.
      if (reveler && i %in% c(11, 12, 14)) {
        groupes <- if (i == 14) 1:2 else 1
        for (gr in groupes) {
          dg <- d[d$groupe == gr, ]
          fg <- lm(y ~ x, data = dg)
          xg <- range(dg$x)
          fig <- plotly::add_trace(
            fig, x = xg, y = predict(fg, newdata = data.frame(x = xg)),
            type = "scatter", mode = "lines",
            line = list(color = "#7F8C8D", width = 1.5, dash = "dash"),
            showlegend = FALSE, hoverinfo = "skip"
          )
        }
      }

      fig %>%
        plotly::layout(
          title = list(text = paste0("Nuage ", i, " — r = ", fmt_n(cor(d$x, d$y), 2)),
                       font = list(size = 11)),
          xaxis = list(title = "", showticklabels = FALSE, range = c(-0.05, 1.05)),
          yaxis = list(title = "", showticklabels = FALSE, range = c(-0.05, 1.05)),
          margin = list(t = 30, b = 5, l = 5, r = 5)
        ) %>%
        plotly_fr()
    }) %>%
      # Mémoire partagée : une galerie identique n'est dessinée qu'une fois,
      # même si toute une classe l'affiche en même temps.
      bindCache("galerie", i, galerie_result()$r, galerie_result()$n,
                galerie_result()$seed, isTRUE(input$reveler_canon))
  })

  # ── Paramètres de simulation (validés) ───────────────────────────────────
  params_sim <- reactive({
    par1 <- switch(input$dist_x,
      "Normale"       = input$mu %||% 0,
      "Uniforme"      = input$unif_a %||% 0,
      "Exponentielle" = input$lambda %||% 1,
      "Chi-carré"     = input$df_chi %||% 5
    )
    par2 <- switch(input$dist_x,
      "Normale"       = input$sigma %||% 1,
      "Uniforme"      = input$unif_b %||% 10,
      "Exponentielle" = NA,
      "Chi-carré"     = NA
    )

    validate(
      need(is.numeric(input$n_sim) && length(input$n_sim) == 1 && is.finite(input$n_sim) && input$n_sim >= 20 && input$n_sim <= 500 && input$n_sim == floor(input$n_sim), "N doit être un entier entre 20 et 500."),
      need(is.numeric(input$seed_sim) && length(input$seed_sim) == 1 && is.finite(input$seed_sim) && input$seed_sim >= 1 && input$seed_sim <= .Machine$integer.max - 1000 && input$seed_sim == floor(input$seed_sim), "La graine doit être un entier positif valide."),
      need(is.numeric(par1) && length(par1) == 1 && is.finite(par1), "Vérifiez les paramètres de la distribution de X."),
      need(input$dist_x != "Normale" || (is.numeric(par2) && is.finite(par2) && par2 > 0), "L'écart-type de X doit être positif."),
      need(input$dist_x != "Uniforme" || (is.numeric(par2) && is.finite(par2) && par2 > par1), "Pour la distribution uniforme, le maximum doit être supérieur au minimum."),
      need(!(input$dist_x %in% c("Exponentielle", "Chi-carré")) || par1 > 0, "Le paramètre de la distribution doit être positif."),
      need(input$bruit > 0 || input$courb > 0, "Avec un bruit nul et sans courbure, l’ajustement est parfait et les diagnostics ne sont pas définis. Augmentez le bruit ou introduisez une courbure.")
    )

    list(
      dist = input$dist_x, par1 = par1, par2 = par2,
      icept = input$icept, slp = input$slp, bruit = input$bruit,
      courb = input$courb, hetero = input$hetero,
      n_outliers = input$n_outliers,
      df_err = input$df_err %||% 30, asymetrie = input$asymetrie %||% 0,
      n = as.integer(input$n_sim)
    )
  })

  # ── Échantillon courant ───────────────────────────────────────────────────
  sim_result <- reactive({
    pr <- params_sim()
    graine <- as.integer(input$seed_sim)
    dat <- do.call(sim_regression, c(pr, list(seed = graine)))
    res <- compute_regression(dat)
    pop <- r2_population(pr$dist, pr$par1, pr$par2, pr$slp, pr$courb,
                         pr$bruit, pr$hetero, pr$n_outliers)
    c(pr, list(dat = dat, res = res, pop = pop, seed = graine))
  })

  # ── Onglet Modèle ajusté : alertes ───────────────────────────────────────
  output$ui_alertes <- renderUI({
    s <- sim_result()
    facteurs <- facteurs_actifs(s)
    tagList(
      if (s$bruit == 0) {
        div(class = "alert alert-info", "Bruit nul : les réglages d’hétéroscédasticité, de distribution des erreurs et d’observations perturbées n’ont aucun effet tant que le bruit demeure à zéro.")
      },
      if (length(facteurs) > 0) {
        div(
          class = "alert alert-warning mb-3",
          tags$b("⚠ Facteurs de violation actifs : "),
          paste(facteurs, collapse = " | ")
        )
      } else {
        div(
          class = "alert alert-success mb-3",
          tags$b("✓ Aucune violation introduite — modèle de référence")
        )
      }
    )
  })

  # ── Onglet Modèle ajusté : résultats ─────────────────────────────────────
  output$ui_resultats <- renderUI({
    s <- sim_result()
    res <- s$res

    bp_p <- res$bptest$p.value
    sh_p <- res$shapiro$p.value
    cls_bp <- if (!is.na(bp_p) && bp_p < .05) "danger" else "success"
    cls_sh <- if (!is.na(sh_p) && sh_p < .05) "warning" else "success"

    div(
      h5("Résultats"),

      div(
        class = "alert alert-primary py-2",
        tags$b("R² = ", fmt_n(res$r2, 4)),
        tags$br(),
        tags$small("R² ajusté = ", fmt_n(res$r2_adj, 4)),
        if (!is.null(s$pop)) {
          tagList(
            tags$hr(class = "my-2"),
            tags$small(
              tags$b("Dans la population simulée :"), tags$br(),
              "R² de la meilleure droite = ", fmt_n(s$pop$rho2, 3), tags$br(),
              "Part due à la relation vraie = ", fmt_n(s$pop$eta2, 3)
            )
          )
        } else {
          tags$small(class = "d-block mt-2 text-muted",
                     "R² de population non affiché : avec hétéroscédasticité ou observations perturbées, il dépend de l’échantillon.")
        }
      ),

      tags$table(
        class = "table table-bordered table-sm mt-2",
        tags$thead(
          tags$tr(tags$th(""), tags$th("Estimé"), tags$th("ET"), tags$th("p"))
        ),
        tags$tbody(
          tags$tr(
            tags$td("β₀"),
            tags$td(fmt_n(res$coefs[1, 1], 3)),
            tags$td(fmt_n(res$coefs[1, 2], 3)),
            tags$td(fmt_p(res$coefs[1, 4]))
          ),
          tags$tr(
            tags$td("β₁"),
            tags$td(fmt_n(res$coefs[2, 1], 3)),
            tags$td(fmt_n(res$coefs[2, 2], 3)),
            tags$td(fmt_p(res$coefs[2, 4]))
          )
        )
      ),

      tags$table(
        class = "table table-bordered table-sm",
        tags$tbody(
          tags$tr(tags$td("RMSE"), tags$td(fmt_n(res$rmse, 4))),
          tags$tr(tags$td("F"), tags$td(fmt_n(res$f_stat[1], 3))),
          tags$tr(tags$td("p(F)"), tags$td(fmt_p(res$f_p))),
          tags$tr(tags$td("Shapiro-Wilk (p)"), tags$td(class = paste0("text-", cls_sh), fmt_p(sh_p))),
          tags$tr(tags$td("Breusch-Pagan (p)"), tags$td(class = paste0("text-", cls_bp), fmt_p(bp_p)))
        )
      ),
      div(
        class = "alert alert-info py-2 mt-2",
        tags$b("Comment juger l'ajustement ?"),
        tags$p(
          class = "mb-1 mt-2",
          "R² et RMSE répondent à des questions différentes. ",
          "R² indique quelle proportion de la variabilité de Y est prise en compte ",
          "par le modèle. Le RMSE mesure directement l'écart entre les valeurs ",
          "observées et les valeurs ajustées; il s'exprime dans la même unité que Y."
        ),
        tags$p(
          class = "mb-0",
          "Ni R² ni RMSE ne permettent toutefois, à eux seuls, ",
          "de détecter une mauvaise forme fonctionnelle ou une violation des postulats."
        )
      ),
      div(
        class = "alert alert-secondary py-2",
        tags$small(
          tags$b("N = "), s$n, " | ",
          tags$b("Distribution de X : "), s$dist, " | ",
          tags$b("Graine : "), s$seed
        )
      )
    )
  })

  # ── Graphique nuage de points ────────────────────────────────────────────
  output$plot_scatter <- plotly::renderPlotly({
    s <- sim_result()
    dat <- s$dat
    fit <- s$res$fit
    xr <- seq(min(dat$X), max(dat$X), length.out = 200)
    yr <- predict(fit, newdata = data.frame(X = xr))

    fig <- plotly::plot_ly() %>%
      plotly::add_trace(
        x = dat$X, y = dat$Y,
        type = "scatter", mode = "markers",
        marker = list(color = COUL_POINTS, size = 6, opacity = 0.7),
        name = "Données",
        hovertemplate = "X : %{x:.2f}<br>Y : %{y:.2f}<extra></extra>"
      ) %>%
      plotly::add_trace(
        x = xr, y = yr,
        type = "scatter", mode = "lines",
        line = list(color = COUL_DROITE, width = 2),
        name = "Droite ajustée (MCO)", hoverinfo = "skip"
      )

    if (isTRUE(input$show_vraie)) {
      fig <- plotly::add_trace(
        fig, x = xr, y = moyenne_vraie(xr, s$icept, s$slp, s$courb),
        type = "scatter", mode = "lines",
        line = list(color = COUL_VRAIE, width = 2, dash = "dash"),
        name = "Relation moyenne simulée", hoverinfo = "skip"
      )
    }

    plotly::layout(fig,
      title = paste0("Y selon X — R² = ", fmt_n(s$res$r2, 3)),
      xaxis = list(title = "X"),
      yaxis = list(title = "Y"),
      legend = list(orientation = "h", xanchor = "center", x = 0.5, y = -0.22)
    ) %>%
      plotly_fr()
  })

  # ── Résidus vs valeurs ajustées (ou vs X) ────────────────────────────────
  output$plot_resid <- plotly::renderPlotly({
    s <- sim_result()
    fit <- s$res$fit
    abs_x <- if (identical(input$resid_axe, "x")) s$dat$X else fitted(fit)
    nom_x <- if (identical(input$resid_axe, "x")) "X" else "Valeurs ajustées"
    resid <- residuals(fit)
    ord <- order(abs_x)

    # Lissage LOESS pour faire ressortir une éventuelle structure.
    y_loess <- tryCatch(
      predict(loess(resid ~ abs_x), abs_x[ord]),
      error = function(e) rep(NA_real_, length(ord))
    )

    fig <- plotly::plot_ly() %>%
      plotly::add_trace(
        x = abs_x, y = resid,
        type = "scatter", mode = "markers",
        marker = list(color = COUL_POINTS, size = 7, opacity = 0.7),
        name = "Résidus",
        hovertemplate = paste0(nom_x, " : %{x:.2f}<br>Résidu : %{y:.2f}<extra></extra>")
      )
    if (any(is.finite(y_loess))) {
      fig <- plotly::add_trace(
        fig, x = abs_x[ord], y = y_loess,
        type = "scatter", mode = "lines",
        line = list(color = COUL_DROITE, width = 3),
        name = "Lissage LOESS", hoverinfo = "skip"
      )
    }

    # Bande descriptive reliant les résumés de cinq groupes de rangs.
    if (isTRUE(input$show_dispersion)) {
      groupes <- split(ord, cut(seq_along(ord), breaks = 5, labels = FALSE))
      centres_x <- vapply(groupes, function(i) mean(abs_x[i]), numeric(1))
      centres_y <- vapply(groupes, function(i) mean(resid[i]), numeric(1))
      dispersions <- vapply(groupes, function(i) sd(resid[i]), numeric(1))
      # Prolongement constant des résumés extrêmes, sans extrapoler leur pente.
      bande_x <- c(min(abs_x), centres_x, max(abs_x))
      borne_haute <- centres_y + 2 * dispersions
      borne_basse <- centres_y - 2 * dispersions
      borne_haute <- c(borne_haute[1], borne_haute, tail(borne_haute, 1))
      borne_basse <- c(borne_basse[1], borne_basse, tail(borne_basse, 1))
      fig <- plotly::add_trace(
        fig,
        x = c(bande_x, rev(bande_x)),
        y = c(borne_haute, rev(borne_basse)),
        type = "scatter", mode = "lines", fill = "toself",
        fillcolor = "rgba(125,60,152,0.18)",
        line = list(color = "rgba(125,60,152,0.65)", width = 1),
        name = "Dispersion locale : moyenne ± 2 écarts-types",
        hoverinfo = "skip"
      )
    }

    plotly::layout(
      fig,
      title = list(text = paste0(
        "Résidus selon ", tolower(nom_x),
        "<br><sup>Recherchez une courbure ou une variation systématique de la dispersion</sup>"
      )),
        margin = list(t = 80),
      xaxis = list(title = nom_x),
      yaxis = list(title = "Résidus"),
      legend = list(orientation = "h", xanchor = "center", x = 0.5, y = -0.22),
      shapes = list(list(
        type = "line", x0 = min(abs_x), x1 = max(abs_x), y0 = 0, y1 = 0,
        line = list(color = "gray", dash = "dot", width = 1.5)
      ))
    ) %>%
      plotly_fr()
  })

  # ── QQ-plot ──────────────────────────────────────────────────────────────
  output$plot_qq <- plotly::renderPlotly({
    s <- sim_result()
    resid <- residuals(s$res$fit)
    n <- length(resid)

    probs <- (seq_len(n) - 0.5) / n
    q_theor <- qnorm(probs)
    q_emp <- sort(resid)

    # Droite de référence fondée sur Q1 et Q3
    q1_t <- qnorm(0.25)
    q3_t <- qnorm(0.75)
    q1_e <- quantile(resid, 0.25)
    q3_e <- quantile(resid, 0.75)
    pente <- unname((q3_e - q1_e) / (q3_t - q1_t))
    inter <- unname(q1_e - pente * q1_t)

    x_line <- c(min(q_theor), max(q_theor))
    y_line <- inter + pente * x_line

    # Repère approximatif : non calibré pour les résidus et les paramètres estimés.
    se_band <- (pente / dnorm(q_theor)) * sqrt(probs * (1 - probs) / n)
    y_upper <- inter + pente * q_theor + 1.96 * se_band
    y_lower <- inter + pente * q_theor - 1.96 * se_band

    plotly::plot_ly() %>%
      plotly::add_trace(
        x = c(q_theor, rev(q_theor)),
        y = c(y_upper, rev(y_lower)),
        type = "scatter", mode = "none", fill = "toself",
        fillcolor = "rgba(150,150,150,0.15)",
        showlegend = TRUE, hoverinfo = "skip",
        name = "Bande indicative approximative"
      ) %>%
      plotly::add_trace(
        x = q_theor, y = q_emp,
        type = "scatter", mode = "markers",
        marker = list(color = COUL_POINTS, size = 7, opacity = 0.75),
        name = "Résidus",
        hovertemplate = "Quantile théorique : %{x:.2f}<br>Quantile observé : %{y:.2f}<extra></extra>"
      ) %>%
      plotly::add_trace(
        x = x_line, y = y_line,
        type = "scatter", mode = "lines",
        line = list(color = "#666666", dash = "dash", width = 2),
        name = "Référence (quartiles)", hoverinfo = "skip"
      ) %>%
      plotly::layout(
        title = list(text = paste0(
          "QQ-plot des résidus",
          "<br><sup>Des écarts systématiques à la droite indiquent un écart à la normalité</sup>"
        )),
        margin = list(t = 80),
        xaxis = list(title = "Quantiles théoriques de la loi normale"),
        yaxis = list(title = "Quantiles observés des résidus"),
        legend = list(orientation = "h", xanchor = "center", x = 0.5, y = -0.22)
      ) %>%
      plotly_fr()
  })

  # ── Tests des postulats ──────────────────────────────────────────────────
  output$ui_tests <- renderUI({
    s <- sim_result()
    res <- s$res

    reset_p <- res$reset$p.value; reset_f <- res$reset$statistic
    sh_p <- res$shapiro$p.value;  sh_w <- res$shapiro$statistic
    bp_p <- res$bptest$p.value;   bp_bp <- res$bptest$statistic

    signif <- function(p) !is.na(p) && p < .05

    bloc <- function(titre, nom_stat, stat, p, cls_sig, txt_sig, txt_ns) {
      div(
        tags$h6(titre),
        tags$table(
          class = "table table-bordered table-sm w-auto",
          tags$thead(tags$tr(tags$th(nom_stat), tags$th("p"))),
          tags$tbody(tags$tr(tags$td(fmt_n(stat, 4)), tags$td(fmt_p(p))))
        ),
        if (signif(p)) div(class = paste("alert", cls_sig), txt_sig)
        else div(class = "alert alert-success", txt_ns)
      )
    }

    n <- nrow(s$dat)
    infl <- res$infl

    tagList(
      h5("Tests des postulats"),
      p(
        class = "text-muted",
        "Les tests complètent l'examen graphique des résidus. Le RESET utilisé ici ajoute X² au modèle et examine cette forme de courbure ; il ne détecte pas nécessairement d’autres défauts de forme. Breusch-Pagan (version studentisée de Koenker) examine ici une variation de variance linéaire en fonction de X : il peut manquer d’autres formes, notamment une dispersion accrue aux deux extrémités. ",
        "Les diagnostics peuvent réagir à plusieurs caractéristiques simultanément et ne déterminent pas à eux seuls la cause d’un écart. Un résultat non significatif n’établit pas qu’un postulat est parfaitement respecté."
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        bloc("Forme du modèle — Ramsey RESET", "F", reset_f, reset_p, "alert-danger",
             "⚠ Indice d'une forme fonctionnelle inadéquate", "✓ Aucun défaut de forme détecté"),
        bloc("Normalité — Shapiro-Wilk", "W", sh_w, sh_p, "alert-warning",
             "⚠ Écart à la normalité des résidus observé", "✓ Aucun écart à la normalité détecté"),
        bloc("Homoscédasticité — Breusch-Pagan", "BP", bp_bp, bp_p, "alert-danger",
             "⚠ Indice de variation de la dispersion", "✓ Aucune variation de variance linéaire détectée")
      ),
      hr(),
      h5("Valeurs influentes — Distance de Cook"),
      p(
        class = "text-muted",
        "Repère indicatif : Cook > 4/N = ", fmt_n(4 / n, 4),
        ". Les observations dépassant ce repère méritent un examen particulier. ",
        "Même sans aucune perturbation, quelques observations le dépassent habituellement : ",
        "un dépassement n’est pas, en soi, une anomalie."
      ),
      if (length(infl) > 0) {
        div(
          class = "alert alert-warning",
          tags$b("⚠ ", length(infl), " observation(s) à examiner : "),
          paste("obs.", infl, collapse = ", ")
        )
      } else {
        div(class = "alert alert-success", "✓ Aucune observation ne dépasse le repère 4/N")
      }
    )
  })

  output$ui_synthese <- renderUI({
    s <- sim_result()
    res <- s$res
    reset_p <- res$reset$p.value
    sh_p <- res$shapiro$p.value
    bp_p <- res$bptest$p.value
    infl <- res$infl
    signif <- function(p) !is.na(p) && p < .05
    lecture <- function(cond, cls, txt_sig, txt_ns) {
      if (cond) tags$span(class = cls, paste("⚠", txt_sig))
      else tags$span(class = "text-success", paste("✓", txt_ns))
    }

    tagList(
      hr(),
      h5("Synthèse des diagnostics"),
      tags$table(
        class = "table table-bordered table-sm",
        tags$thead(tags$tr(
          tags$th("Aspect examiné"), tags$th("Graphique"),
          tags$th("Test formel"), tags$th("Lecture")
        )),
        tags$tbody(
          tags$tr(
            tags$td("Forme du modèle"), tags$td("Résidus vs valeurs ajustées"),
            tags$td(paste0("RESET : F = ", fmt_n(res$reset$statistic, 3), ", ", fmt_p_label(reset_p))),
            tags$td(lecture(signif(reset_p), "text-danger", "Forme à examiner", "Aucun défaut détecté"))
          ),
          tags$tr(
            tags$td("Normalité"), tags$td("QQ-plot"),
            tags$td(paste0("Shapiro-Wilk : ", fmt_p_label(sh_p))),
            tags$td(lecture(signif(sh_p), "text-warning", "Écart détecté", "Aucun écart détecté"))
          ),
          tags$tr(
            tags$td("Homoscédasticité"), tags$td("Résidus vs valeurs ajustées"),
            tags$td(paste0("Breusch-Pagan : ", fmt_p_label(bp_p))),
            tags$td(lecture(signif(bp_p), "text-danger", "Indice de variation de la dispersion",
                            "Aucune variation de variance linéaire détectée"))
          ),
          tags$tr(
            tags$td("Valeurs influentes"), tags$td("Distance de Cook"),
            tags$td("Repère 4/N"),
            tags$td(lecture(length(infl) > 0, "text-warning",
                            paste0(length(infl), " à examiner"), "Aucune au-dessus du repère"))
          )
        )
      )
    )
  })

  # ── Distance de Cook ─────────────────────────────────────────────────────
  output$plot_cook <- plotly::renderPlotly({
    s <- sim_result()
    cook <- s$res$cook
    n <- length(cook)
    seuil <- s$res$seuil_cook

    couleur <- ifelse(cook > seuil, COUL_DROITE, COUL_POINTS)

    plotly::plot_ly() %>%
      plotly::add_trace(
        x = seq_len(n), y = unname(cook),
        type = "bar",
        marker = list(color = couleur),
        name = "Distance de Cook",
        hovertemplate = "Obs. %{x}<br>Cook = %{y:.4f}<extra></extra>"
      ) %>%
      plotly::layout(
        title = "Distance de Cook par observation",
        xaxis = list(title = "Observation"),
        yaxis = list(title = "Distance de Cook"),
        shapes = list(list(
          type = "line", x0 = 0, x1 = n + 1, y0 = seuil, y1 = seuil,
          line = list(color = COUL_DROITE, dash = "dash", width = 1.5)
        )),
        annotations = list(list(
          x = n, y = seuil,
          text = paste0("Repère 4/N = ", fmt_n(seuil, 4)),
          showarrow = FALSE, yanchor = "bottom",
          font = list(color = COUL_DROITE, size = 11),
          xanchor = "right"
        ))
      ) %>%
      plotly_fr()
  })

  # ── Interprétation ───────────────────────────────────────────────────────
  output$ui_interpretation <- renderUI({
    s <- sim_result()
    res <- s$res
    n <- s$n

    r2 <- res$r2; r2_adj <- res$r2_adj; rmse <- res$rmse
    b0 <- res$coefs[1, 1]; b1 <- res$coefs[2, 1]

    reset_p <- res$reset$p.value; reset_f <- res$reset$statistic
    sh_p <- res$shapiro$p.value;  sh_w <- res$shapiro$statistic
    bp_p <- res$bptest$p.value;   bp_bp <- res$bptest$statistic
    signif <- function(p) !is.na(p) && p < .05

    n_infl <- length(res$infl)
    seuil_cook <- res$seuil_cook

    facteurs_simules <- facteurs_actifs(s)

    # Tests significatifs dans l'échantillon (la distance de Cook est
    # traitée à part : son repère est dépassé même sans perturbation).
    diagnostics <- c(
      if (signif(reset_p)) "forme fonctionnelle à examiner (RESET)",
      if (signif(sh_p)) "écart à la normalité (Shapiro-Wilk)",
      if (signif(bp_p)) "variation de dispersion à examiner (Breusch-Pagan)"
    )

    # ── Paragraphe 1 : description ──────────────────────────────────
    para1 <- paste0(
      "Une régression linéaire simple a été ajustée à ", n, " observations simulées. ",
      "La variable X suit une distribution ", tolower(s$dist), ". ",
      "La droite estimée est : Ŷ = ", fmt_n(b0, 3),
      if (b1 >= 0) paste0(" + ", fmt_n(b1, 3), "X") else paste0(" − ", fmt_n(abs(b1), 3), "X"),
      if (s$courb > 0) paste0(
        ". Comme la relation simulée comporte une courbure, cette droite résume la tendance ",
        "linéaire de l’échantillon, non toute la relation"
      ),
      "."
    )

    # ── Paragraphe 2 : R² et RMSE ───────────────────────────────────
    para2 <- paste0(
      "Le coefficient de détermination R² = ", fmt_n(r2, 4),
      " indique que la droite rend compte de ", fmt_pct(r2),
      " de la variabilité observée de Y. ",
      "Le R² ajusté vaut ", fmt_n(r2_adj, 4), ". ",
      "Le RMSE = ", fmt_n(rmse, 4),
      " résume l'ampleur des écarts entre les valeurs observées ",
      "et les valeurs ajustées, dans l'unité de Y. ",
      "R² décrit une proportion de variabilité prise en compte par le modèle, ",
      "alors que le RMSE mesure directement la taille des erreurs d'ajustement. ",
      if (!is.null(s$pop)) paste0(
        "Dans la population simulée, la meilleure droite aurait un R² de ", fmt_n(s$pop$rho2, 3),
        if (abs(s$pop$eta2 - s$pop$rho2) > 0.005) paste0(
          ", alors que la relation vraie rend compte de ", fmt_pct(s$pop$eta2),
          " de la variance de Y : l’écart provient de la forme courbe, que la droite ne capte pas"
        ),
        ". "
      ),
      "Ni R² ni le RMSE ne permettent, à eux seuls, de conclure que la forme ",
      "du modèle et ses postulats sont adéquats."
    )

    # ── Paragraphe 3 : vérité de simulation ─────────────────────────
    para3 <- if (length(facteurs_simules) > 0) {
      paste0(
        "Caractéristiques introduites dans la simulation : ",
        paste(facteurs_simules, collapse = "; "),
        ". Ces paramètres décrivent le mécanisme utilisé pour générer ",
        "les données. Ils ne constituent pas, à eux seuls, des diagnostics : ",
        "il faut vérifier si leurs effets sont effectivement visibles ",
        "dans l'échantillon obtenu."
      )
    } else {
      paste0(
        "Aucune violation n'a été introduite dans le mécanisme ",
        "de simulation. Cela ne garantit toutefois pas qu'un échantillon donné ",
        "présentera des diagnostics parfaits : la variabilité d'échantillonnage ",
        "peut produire certains écarts, et chaque test se trompe environ une fois sur vingt."
      )
    }

    # ── Paragraphe 4 : diagnostics observés ─────────────────────────
    txt_reset <- if (signif(reset_p)) {
      paste0("Le test RESET est significatif (F = ", fmt_n(reset_f, 3), ", ", fmt_p_label(reset_p),
             "), ce qui suggère que la forme linéaire mérite d'être examinée. ")
    } else {
      paste0("Le test RESET ne détecte pas de composante quadratique (F = ", fmt_n(reset_f, 3), ", ",
             fmt_p_label(reset_p), "). Cela ne prouve pas la linéarité; le graphique des résidus demeure essentiel. ")
    }

    txt_shapiro <- if (signif(sh_p)) {
      paste0("Shapiro-Wilk indique un écart à la normalité des résidus (W = ", fmt_n(sh_w, 4), ", ",
             fmt_p_label(sh_p), "); examinez le QQ-plot et les autres caractéristiques de la simulation. ")
    } else {
      paste0("Shapiro-Wilk ne détecte pas d'écart à la normalité (W = ", fmt_n(sh_w, 4), ", ",
             fmt_p_label(sh_p), "); cela ne constitue pas une preuve de normalité. ")
    }

    txt_bp <- if (signif(bp_p)) {
      paste0("Breusch-Pagan indique une variation de la dispersion (BP = ", fmt_n(bp_bp, 3), ", ",
             fmt_p_label(bp_p), "). Dans ce cas, les erreurs standard et l'inférence usuelles ",
             "peuvent être moins fiables; examinez aussi la forme du modèle et le graphique des résidus. ",
             "Une courbure non modélisée peut contribuer au résultat. ")
    } else {
      paste0("Breusch-Pagan ne détecte pas de variation linéaire de variance avec X (BP = ", fmt_n(bp_bp, 3),
             ", ", fmt_p_label(bp_p), "); l'absence de résultat significatif ne garantit toutefois ",
             "pas une variance parfaitement constante. ")
    }

    txt_cook <- if (n_infl > 0) {
      paste0(n_infl, " observation(s) dépassent le repère indicatif 4/N = ", fmt_n(seuil_cook, 4),
             " pour la distance de Cook. Ces observations méritent une vérification; ",
             "un petit nombre de dépassements est toutefois habituel, même sans perturbation.")
    } else {
      paste0("Aucune observation ne dépasse le repère indicatif 4/N = ", fmt_n(seuil_cook, 4),
             " pour la distance de Cook.")
    }

    para4 <- paste0("Les diagnostics observés donnent les indications suivantes. ",
                    txt_reset, txt_shapiro, txt_bp, txt_cook)

    # ── Paragraphe 5 : conclusion ───────────────────────────────────
    para5 <- if (length(diagnostics) == 0) {
      paste0(
        "Aucun des trois tests n'est significatif dans cet échantillon. ",
        "Ces tests ne suffisent pas à établir que le modèle est adéquat : ",
        "examinez aussi les graphiques et le contexte. R² = ", fmt_n(r2, 3),
        " décrit la proportion de variabilité prise en compte par ce modèle, ",
        "mais ne constitue pas à lui seul une preuve de son adéquation."
      )
    } else {
      paste0(
        "Les tests signalent : ", paste(diagnostics, collapse = "; "),
        ". Ces résultats doivent être interprétés conjointement avec les ",
        "graphiques de résidus et le QQ-plot. La valeur R² = ", fmt_n(r2, 3),
        " ne fait pas disparaître ces problèmes et ne permet pas de conclure, ",
        "à elle seule, à l'adéquation du modèle."
      )
    }

    tagList(
      div(
        class = "alert alert-primary py-2 mb-3",
        tags$b("À retenir : "),
        "R² ne suffit pas pour juger de l'adéquation du modèle. ",
        "Il faut également examiner les erreurs d'ajustement, les résidus et les diagnostics."
      ),
      if (length(diagnostics) > 0) {
        div(
          class = "alert alert-warning mb-3",
          tags$b("⚠ Tests significatifs : "),
          paste(diagnostics, collapse = " | ")
        )
      },
      div(
        class = "card card-body bg-light",
        tags$p(tags$b("1. Description du modèle"), tags$br(), para1),
        tags$p(tags$b("2. R² et erreur d'ajustement"), tags$br(), para2),
        tags$p(tags$b("3. Caractéristiques de la simulation"), tags$br(), para3),
        tags$p(tags$b("4. Diagnostics observés"), tags$br(), para4),
        tags$p(tags$b("5. Conclusion"), tags$br(), para5),
        tags$p(
          class = "text-muted fst-italic mt-3 mb-0",
          tags$small(
            "Note : texte généré automatiquement. ",
            "Les tests formels complètent les diagnostics graphiques; ",
            "ils ne les remplacent pas. Repères utilisés : p < 0,05 pour RESET, ",
            "Shapiro-Wilk et Breusch-Pagan; Cook > 4/N comme repère indicatif."
          )
        )
      )
    )
  })

  # ── Répétitions ──────────────────────────────────────────────────────────
  rep_result <- eventReactive(input$btn_rep, {
    pr <- params_sim()
    validate(need(is.numeric(input$n_rep) && is.finite(input$n_rep) &&
                    input$n_rep >= 50 && input$n_rep <= 500,
                  "Le nombre d’échantillons doit être compris entre 50 et 500."))
    R <- as.integer(input$n_rep)
    graine0 <- as.integer(input$seed_sim)
    tab <- withProgress(message = "Répétitions en cours…", value = 0, {
      repliquer_simulation(pr, R = R, graine0 = graine0, avancer = incProgress)
    })
    pop <- r2_population(pr$dist, pr$par1, pr$par2, pr$slp, pr$courb,
                         pr$bruit, pr$hetero, pr$n_outliers)
    list(tab = tab, params = pr, R = R, graine0 = graine0, pop = pop,
         r2_courant = isolate(sim_result()$res$r2))
  })

  output$ui_repetitions <- renderUI({
    if (input$btn_rep == 0) {
      return(div(class = "alert alert-info",
                 "Choisissez les réglages dans la barre latérale, puis cliquez sur ",
                 tags$b("Lancer les répétitions"), "."))
    }
    rr <- rep_result()
    tab <- rr$tab
    pr <- rr$params
    bruit_ok <- pr$bruit > 0

    taux <- function(p) mean(p < .05, na.rm = TRUE)
    ligne <- function(test, cible, introduit, p) {
      t <- taux(p)
      lecture <- if (introduit) {
        "Caractéristique introduite : ce taux est la puissance du test dans ces conditions."
      } else if (t > 0.05 + 3 * sqrt(0.05 * 0.95 / rr$R)) {
        # Au-delà de 5 % + 3 erreurs-types Monte-Carlo : écart difficile à
        # attribuer au seul hasard des répétitions.
        "Non introduite directement : nettement au-delà de 5 %, le test réagit à une autre caractéristique des données."
      } else {
        "Non introduite : taux de fausses alertes, attendu près de 5 % (aux fluctuations des répétitions près)."
      }
      tags$tr(tags$td(test), tags$td(cible), tags$td(tags$b(fmt_pct(t))), tags$td(lecture))
    }

    tagList(
      div(
        class = "alert alert-secondary py-2",
        tags$small(paste0(
          rr$R, " échantillons de N = ", pr$n, " (graines ", rr$graine0 + 1, " à ", rr$graine0 + rr$R, "). ",
          "Facteurs introduits : ",
          if (length(facteurs_actifs(pr)) > 0) paste(facteurs_actifs(pr), collapse = "; ") else "aucun", "."
        ))
      ),
      tags$table(
        class = "table table-bordered table-sm",
        tags$thead(tags$tr(
          tags$th("Test"), tags$th("Ce qu’il examine"),
          tags$th("% significatif (p < 0,05)"), tags$th("Lecture")
        )),
        tags$tbody(
          ligne("RESET", "Composante quadratique", pr$courb > 0, tab$reset_p),
          ligne("Shapiro-Wilk", "Normalité des résidus",
                bruit_ok && (pr$df_err < 30 || pr$asymetrie > 0 || pr$n_outliers > 0), tab$sw_p),
          ligne("Breusch-Pagan", "Variance liée linéairement à X", bruit_ok && pr$hetero > 0, tab$bp_p)
        )
      ),
      tags$table(
        class = "table table-bordered table-sm w-auto",
        tags$tbody(
          tags$tr(tags$td("R² moyen"), tags$td(fmt_n(mean(tab$r2), 3))),
          tags$tr(tags$td("R² : 5\u1d49 et 95\u1d49 centiles"),
                  tags$td(paste0(fmt_n(quantile(tab$r2, .05), 3), " – ", fmt_n(quantile(tab$r2, .95), 3)))),
          tags$tr(tags$td("R² de la meilleure droite (population)"),
                  tags$td(if (!is.null(rr$pop)) fmt_n(rr$pop$rho2, 3) else "non défini")),
          tags$tr(tags$td("Pente estimée moyenne (β₁ simulé)"),
                  tags$td(paste0(fmt_n(mean(tab$b1), 3), " (", fmt_n(pr$slp, 1), ")"))),
          tags$tr(tags$td("Observations au-dessus de 4/N (moyenne)"),
                  tags$td(paste0(fmt_n(mean(tab$n_cook), 1), " sur ", pr$n)))
        )
      ),
      p(class = "text-muted small",
        "Un taux proche de 5 % pour une caractéristique absente rappelle qu’un test significatif isolé peut être une fausse alerte. ",
        "Un taux faible pour une caractéristique présente rappelle qu’un test non significatif ne prouve pas que le postulat est respecté. ",
        "Avec une courbure, la pente estimée moyenne n’a pas à égaler β₁ : la droite résume alors une relation courbe.")
    )
  })

  output$plot_rep_r2 <- plotly::renderPlotly({
    req(input$btn_rep > 0)
    rr <- rep_result()
    r2_courant <- rr$r2_courant
    lignes <- list(list(type = "line", x0 = r2_courant, x1 = r2_courant, y0 = 0, y1 = 1, yref = "paper",
                        line = list(color = COUL_DROITE, width = 2)))
    if (!is.null(rr$pop)) {
      lignes[[2]] <- list(type = "line", x0 = rr$pop$rho2, x1 = rr$pop$rho2, y0 = 0, y1 = 1, yref = "paper",
                          line = list(color = COUL_VRAIE, width = 2, dash = "dash"))
    }
    plotly::plot_ly(x = rr$tab$r2, type = "histogram", nbinsx = 30,
                    marker = list(color = "rgba(52,152,219,0.6)",
                                  line = list(color = "white", width = 1)),
                    hovertemplate = "R² : %{x}<br>Échantillons : %{y}<extra></extra>") %>%
      plotly::layout(
        title = list(text = paste0(
          "Distribution de R² sur ", rr$R, " échantillons",
          "<br><sup>Trait rouge : échantillon affiché ; tirets verts : R² de la meilleure droite dans la population</sup>"
        )),
        margin = list(t = 80),
        xaxis = list(title = "R²"), yaxis = list(title = "Nombre d’échantillons"),
        shapes = lignes, bargap = 0.05
      ) %>%
      plotly_fr()
  })
}

# ── Page partagée ─────────────────────────────────────────────────────────
# Sans cela, Shiny refabrique la page entière pour chaque visiteur, ce qui fait
# attendre une classe qui ouvre l'application en même temps. La page est ici
# fabriquée une seule fois, puis servie à tous. En cas d'imprévu, l'application
# revient d'elle-même au fonctionnement habituel de Shiny.
page_partagee <- function(ui, cle = function(req) "page") {
  pages <- new.env(parent = emptyenv())
  function(req) {
    k <- paste0("p_", cle(req))
    if (is.null(pages[[k]])) {
      contenu <- if (is.function(ui)) ui(req) else ui
      html <- tryCatch(
        enc2utf8(paste(get("renderPage", asNamespace("shiny"))(contenu), collapse = "\n")),
        error = function(e) { message("Page partagée indisponible : ", conditionMessage(e)); NULL })
      if (is.null(html) || !grepl("</html>", html, fixed = TRUE)) return(contenu)
      pages[[k]] <- html
    }
    shiny::httpResponse(200L, "text/html; charset=UTF-8", pages[[k]])
  }
}

shinyApp(page_partagee(ui), server)
