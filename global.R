# ===========================================================================
# QualFit — Qualité d'ajustement en régression linéaire
# global.R : moteur de calcul, mise en forme et textes de l'introduction.
#
# Le manuel Quarto recopie ce fichier dans _moteur.R : toute modification du
# moteur doit y être reportée pour que les nombres du manuel restent ceux de
# l'écran.
# ===========================================================================

library(plotly)
library(cannonball)
library(lmtest)

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ── Mise en forme française des nombres ─────────────────────────────────────
# Virgule décimale, espace fine insécable pour les milliers, vrai signe moins.
fmt_n <- function(x, d = 4) {
  if (length(x) == 0 || is.null(x)) return("—")
  x <- suppressWarnings(as.numeric(x[1]))
  if (is.na(x) || !is.finite(x)) return("—")
  if (round(x, d) == 0) x <- 0
  s <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  sub("^-", "−", s)
}

fmt_p <- function(p) {
  if (length(p) == 0 || is.null(p)) return("—")
  p <- suppressWarnings(as.numeric(p[1]))
  if (is.na(p) || !is.finite(p)) return("—")
  if (p < .001) return("< 0,001")
  fmt_n(p, 3)
}

fmt_p_label <- function(p) {
  txt <- fmt_p(p)
  if (txt == "—") return("p = —")
  if (startsWith(txt, "<")) return(paste0("p ", txt))
  paste0("p = ", txt)
}

fmt_pct <- function(x, d = 1) {
  if (length(x) == 0 || is.na(x[1]) || !is.finite(x[1])) return("—")
  paste0(fmt_n(100 * x[1], d), " %")
}

# Réglages communs aux graphiques plotly : virgule décimale et menus en français.
plotly_fr <- function(p) {
  p <- plotly::layout(p, separators = ", ")
  plotly::config(p, locale = "fr", displaylogo = FALSE)
}

# ── Quantiles des distributions de X ────────────────────────────────────────
quantile_x <- function(u, dist, par1, par2) {
  switch(dist,
    "Normale"       = qnorm(u, par1, par2),
    "Uniforme"      = qunif(u, par1, par2),
    "Exponentielle" = qexp(u, par1),
    "Chi-carré"     = qchisq(u, par1)
  )
}

# ── Simulation des données ──────────────────────────────────────────────────
# Modèle générateur : Y = β0 + β1·X + c·X² + ε, avec ε centré et d'écart-type
# σ·(1 + 3·h·position de X), où la position de X va de 0 (minimum observé)
# à 1 (maximum observé).
sim_regression <- function(dist = "Normale", par1 = 0, par2 = 1,
                           icept = 0, slp = 0.5, bruit = 1,
                           courb = 0, hetero = 0, n_outliers = 0,
                           df_err = 30, asymetrie = 0,
                           n = 100, seed = 42) {
  set.seed(seed)

  # Générer X
  X <- switch(dist,
    "Normale"       = rnorm(n, par1, par2),
    "Uniforme"      = runif(n, par1, par2),
    "Exponentielle" = rexp(n, par1),
    "Chi-carré"     = rchisq(n, par1)
  )

  # Écart-type croissant avec X : forme en entonnoir.
  # La normalisation par l’étendue rend le réglage comparable entre distributions.
  x_etendue <- diff(range(X))
  x_position <- if (x_etendue > 0) (X - min(X)) / x_etendue else rep(0, length(X))
  sigma_i <- bruit * (1 + 3 * hetero * x_position)

  # Tirages de base conservés pour une graine et un N donnés.
  # Les quantiles t convergent vers les quantiles normaux ; interpolation
  # continue jusqu'au cas normal exact à df = 30.
  u <- runif(n)
  u <- pmin(pmax(u, .Machine$double.eps), 1 - .Machine$double.eps)
  z <- qnorm(u)
  t_std <- qt(u, df = df_err) / sqrt(df_err / (df_err - 2))
  poids_t <- (30 - df_err) / 27
  base <- (1 - poids_t) * z + poids_t * t_std
  # Transformation continue : le terme pair augmente la queue droite
  # sans supprimer les queues lourdes de la variable de base.
  transformer <- function(v, a) v + a * (sqrt(1 + v^2) - 1)
  # Centrage et mise à l'échelle numériques sur une grille déterministe.
  grille <- qnorm(((seq_len(10000) - 0.5) / 10000))
  grille_t <- qt(pnorm(grille), df = df_err) / sqrt(df_err / (df_err - 2))
  grille_base <- (1 - poids_t) * grille + poids_t * grille_t
  intensite <- asymetrie / 6
  ref <- transformer(grille_base, intensite)
  eps <- sigma_i * (transformer(base, intensite) - mean(ref)) / sqrt(mean((ref - mean(ref))^2))

  # Y avec courbure
  Y <- icept + slp * X + courb * X^2 + eps

  # Observations perturbées : tirées après les erreurs de base, de sorte que
  # changer leur nombre ne modifie pas les autres observations.
  if (n_outliers > 0) {
    idx <- sample(seq_len(n), n_outliers)
    Y[idx] <- Y[idx] + rnorm(n_outliers, 0, bruit * 5)
  }

  data.frame(X = X, Y = Y)
}

# Relation moyenne simulée E(Y | X), connue parce que les données sont simulées.
moyenne_vraie <- function(x, icept, slp, courb) icept + slp * x + courb * x^2

# ── R² dans la population simulée ───────────────────────────────────────────
# Calculé sur une grille de quantiles de X (sans tirage aléatoire).
#   rho2 : R² de la meilleure droite dans la population (cible de R² observé) ;
#   eta2 : part de la variance de Y due à la relation moyenne vraie, droite ou
#          courbe (plafond qu'aucun modèle ne peut dépasser dans la population).
# Non défini avec hétéroscédasticité ou observations perturbées : la variance
# des erreurs dépend alors de l'échantillon (étendue de X, observations tirées).
r2_population <- function(dist, par1, par2, slp, courb, bruit,
                          hetero = 0, n_outliers = 0) {
  if (hetero > 0 || n_outliers > 0) return(NULL)
  u <- (seq_len(20000) - 0.5) / 20000
  x <- quantile_x(u, dist, par1, par2)
  if (any(!is.finite(x))) return(NULL)
  m <- slp * x + courb * x^2
  vx <- mean((x - mean(x))^2)
  vm <- mean((m - mean(m))^2)
  cxm <- mean((x - mean(x)) * (m - mean(m)))
  vy <- vm + bruit^2
  if (!is.finite(vy) || vy <= 0 || vx <= 0) return(NULL)
  list(rho2 = cxm^2 / (vx * vy), eta2 = vm / vy)
}

# ── Ajustement et diagnostics ───────────────────────────────────────────────
test_sur <- function(expr) {
  tryCatch(expr, error = function(e) list(statistic = NA_real_, p.value = NA_real_))
}

compute_regression <- function(dat) {
  fit <- lm(Y ~ X, data = dat)
  sm <- summary(fit)
  coefs <- sm$coefficients
  r2 <- sm$r.squared
  r2_adj <- sm$adj.r.squared
  # RMSE de l'échantillon d'ajustement (dénominateur N, sans correction).
  rmse <- sqrt(mean(residuals(fit)^2))
  f_stat <- sm$fstatistic
  f_p <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)

  # Tests des postulats
  shap  <- test_sur(shapiro.test(residuals(fit)))
  bp    <- test_sur(lmtest::bptest(fit))           # version studentisée (Koenker)
  reset <- test_sur(lmtest::resettest(fit, power = 2, type = "regressor"))

  # Influence
  n <- nrow(dat)
  cook <- cooks.distance(fit)
  seuil_cook <- 4 / n

  list(
    fit = fit, sm = sm, coefs = coefs,
    r2 = r2, r2_adj = r2_adj, rmse = rmse, sigma = sm$sigma,
    f_stat = f_stat, f_p = f_p,
    shapiro = shap, bptest = bp, reset = reset,
    cook = cook, seuil_cook = seuil_cook,
    infl = which(cook > seuil_cook)
  )
}

# Caractéristiques introduites dans le mécanisme de simulation.
# Le bruit multiplie l'hétéroscédasticité, la forme des erreurs et les
# perturbations : sans bruit, ces réglages n'ont aucun effet.
facteurs_actifs <- function(s) {
  c(
    if (s$courb > 0) paste0("courbure = ", fmt_n(s$courb, 1)),
    if (s$bruit > 0 && s$hetero > 0) paste0("hétéroscédasticité = ", fmt_n(s$hetero, 1)),
    if (s$bruit > 0 && s$n_outliers > 0) paste0(s$n_outliers, " observation(s) perturbée(s)"),
    if (s$bruit > 0 && s$df_err < 30) paste0("queues lourdes (df = ", s$df_err, ")"),
    if (s$bruit > 0 && s$asymetrie > 0) paste0("asymétrie des erreurs = ", fmt_n(s$asymetrie, 1))
  )
}

# ── Répétitions : même mécanisme, nouveaux échantillons ─────────────────────
# L'échantillon k utilise la graine graine0 + k ; la répétition est donc
# reproductible. Retourne une ligne par échantillon.
repliquer_simulation <- function(params, R = 200, graine0 = 42, avancer = NULL) {
  lignes <- vector("list", R)
  for (k in seq_len(R)) {
    dat <- do.call(sim_regression, c(params, list(seed = graine0 + k)))
    r <- compute_regression(dat)
    lignes[[k]] <- data.frame(
      reset_p = r$reset$p.value, sw_p = r$shapiro$p.value, bp_p = r$bptest$p.value,
      r2 = r$r2, rmse = r$rmse, b1 = r$coefs[2, 1], n_cook = length(r$infl)
    )
    if (!is.null(avancer) && k %% 20 == 0) avancer(20 / R)
  }
  do.call(rbind, lignes)
}

# ── Galerie cannonball ──────────────────────────────────────────────────────
# cannonball::plot_r() construit les 16 nuages pour qu'ils aient EXACTEMENT
# la corrélation demandée (x et y sont ensuite ramenés à l'intervalle [0, 1]).
noms_cannonball <- c(
  "X normale, résidus normaux",
  "X uniforme, résidus normaux",
  "X asymétrique à droite",
  "X asymétrique à gauche",
  "Résidus asymétriques à droite",
  "Résidus asymétriques à gauche",
  "Dispersion croissante",
  "Dispersion décroissante",
  "Tendance quadratique",
  "Relation sinusoïdale",
  "Une valeur aberrante positive",
  "Une valeur aberrante négative",
  "Résidus bimodaux",
  "Deux groupes",
  "Échantillonnage aux extrêmes",
  "Données discrètes"
)

explications_cannonball <- c(
  "Cas d'école : X et les résidus sont normaux. Une droite résume bien la relation.",
  "X est réparti uniformément ; les résidus restent normaux. Peu de problèmes.",
  "Quelques grandes valeurs de X ont un fort levier et peuvent tirer la droite.",
  "Même idée, mais les valeurs de X à fort levier sont du côté gauche.",
  "Quelques résidus très positifs peuvent peser lourd sur la corrélation.",
  "Quelques résidus très négatifs peuvent peser lourd sur la corrélation.",
  "La dispersion autour de la droite augmente avec X (entonnoir).",
  "La dispersion autour de la droite diminue avec X.",
  "La tendance est courbe : une droite en résume mal la forme.",
  "La tendance ondule : la corrélation linéaire en donne une image trompeuse.",
  "Un seul point, produit par un autre mécanisme, tire la pente vers le haut. La ligne pointillée est la droite sans ce point.",
  "Un seul point, produit par un autre mécanisme, tire la pente vers le bas. La ligne pointillée est la droite sans ce point.",
  "Les résidus forment deux paquets : une variable de groupe a sans doute été oubliée.",
  "Deux groupes dont la tendance interne peut aller en sens contraire de la tendance globale (paradoxe de Simpson). Pointillés : droites par groupe.",
  "Seules les valeurs extrêmes de X ont été retenues : la corrélation est gonflée par rapport à celle de toute la population.",
  "X et Y ne prennent que quelques valeurs (échelles de réponse) : les points s'empilent."
)

generer_galerie <- function(r, n, seed) {
  set.seed(as.integer(seed))
  donnees <- cannonball::plot_r(r = r, n = n, showdata = "all", plot = FALSE)
  lapply(1:16, function(i) {
    d <- donnees[donnees$type == i, c("x", "y"), drop = FALSE]
    rownames(d) <- NULL
    d$groupe <- 1L
    if (i == 14) d$groupe[(floor(n / 2) + 1):n] <- 2L          # deux groupes
    if (i %in% c(11, 12)) d$groupe[n] <- 2L                    # point aberrant
    d
  })
}

# Mémoire partagée entre les étudiants : les mêmes réglages donnent la même
# galerie, il est donc inutile de la recalculer pour chacun.
memoire_galeries <- cachem::cache_mem(max_size = 50 * 1024^2)
galerie_partagee <- function(r, n, seed) {
  cle <- rlang::hash(list(as.numeric(r), as.integer(n), as.integer(seed)))
  donnees <- memoire_galeries$get(cle)
  if (cachem::is.key_missing(donnees)) {
    donnees <- generer_galerie(r, n, seed)
    memoire_galeries$set(cle, donnees)
  }
  donnees
}

# ── Introduction (onglet 1) ─────────────────────────────────────────────────
ui_intro_regajust <- function() {
  tagList(
    # ── Message central ────────────────────────────────────────────────
    div(
      class = "alert alert-danger",
      tags$b("Message central : "),
      "R² n'est pas, à lui seul, une mesure de l'adéquation d'un modèle. ",
      "Il indique la proportion de la variabilité de Y dont rend compte le modèle. ",
      "Un R² élevé ne garantit donc pas que le modèle est adéquat, ",
      "et un R² faible ne signifie pas nécessairement qu'il est inadéquat."
    ),

    # ── Définitions ────────────────────────────────────────────────────
    h4("1. R² — ce qu'il mesure vraiment"),
    p("Le coefficient de détermination R² est défini comme :"),
    withMathJax(helpText(
      "$$R^2 = 1 - \\frac{SC_{\\text{résiduelle}}}{SC_{\\text{totale}}} =
        \\frac{SC_{\\text{régression}}}{SC_{\\text{totale}}}$$"
    )),
    p(
      "où SC désigne une somme des carrés des écarts. R² répond essentiellement à la question suivante : ",
      tags$b("quelle proportion de la variabilité totale de Y est prise en compte par le modèle ajusté ? "),
      "À lui seul, R² ne permet toutefois pas de déterminer :"
    ),
    tags$ul(
      tags$li("si la forme du modèle est adéquate;"),
      tags$li("si la variance des résidus est homogène;"),
      tags$li("si des valeurs aberrantes ou influentes sont présentes;"),
      tags$li("si la distribution des résidus convient à l'inférence;"),
      tags$li("si le modèle prédirait bien de nouvelles observations.")
    ),
    hr(),

    # ── Qualité d'ajustement ────────────────────────────────────────────
    h4("2. Évaluer l'adéquation du modèle — examiner les résidus"),
    p("Les résidus représentent les écarts entre les valeurs observées et les valeurs ajustées par le modèle :"),
    withMathJax(helpText(
      "$$e_i = Y_i - \\hat{Y}_i$$"
    )),
    p("Leur examen permet de détecter plusieurs problèmes que R², à lui seul, ne permet pas de diagnostiquer."),
    tags$table(
      class = "table table-bordered table-sm",
      tags$thead(tags$tr(
        tags$th("Structure des résidus"),
        tags$th("Diagnostic possible"),
        tags$th("Ce qu'elle suggère")
      )),
      tags$tbody(
        tags$tr(
          tags$td("Dispersion sans structure autour de 0"),
          tags$td(class = "text-success", "✓ Aucun problème évident"),
          tags$td("La forme du modèle paraît adéquate")
        ),
        tags$tr(
          tags$td("Courbure systématique"),
          tags$td(class = "text-danger", "✗ Non-linéarité"),
          tags$td("Une composante de la relation n'est pas modélisée")
        ),
        tags$tr(
          tags$td("Dispersion en entonnoir"),
          tags$td(class = "text-danger", "✗ Hétéroscédasticité"),
          tags$td("La variance des erreurs n'est pas constante")
        ),
        tags$tr(
          tags$td("Quelques résidus extrêmes"),
          tags$td(class = "text-warning", "⚠ Valeurs aberrantes"),
          tags$td("Certaines observations méritent un examen particulier")
        ),
        tags$tr(
          tags$td("Écarts importants aux deux extrémités du QQ-plot"),
          tags$td(class = "text-warning", "⚠ Queues lourdes"),
          tags$td("L'inférence peut être moins fiable, surtout avec un petit échantillon")
        ),
        tags$tr(
          tags$td("QQ-plot en forme d'arc"),
          tags$td(class = "text-warning", "⚠ Asymétrie"),
          tags$td("La distribution des erreurs s'écarte de la normalité")
        )
      )
    ),
    p("Une dispersion en entonnoir est une forme classique d’hétéroscédasticité, mais la variance peut aussi varier autrement, par exemple être plus élevée aux deux extrémités de X."),
    hr(),

    # ── Le quartet d'Anscombe ───────────────────────────────────────────
    h4("3. Le quartet d'Anscombe (1973)"),
    p(
      "L'exemple classique : quatre jeux de onze observations présentant pratiquement ",
      "le même R², la même droite de régression, les mêmes moyennes et les mêmes ",
      "variances — mais des structures très différentes."
    ),
    div(
      class = "alert alert-warning",
      tags$b("À retenir : "),
      "toujours visualiser les données et examiner les résidus. ",
      "Des statistiques sommaires semblables, notamment R², peuvent ",
      "correspondre à des structures de données très différentes."
    ),
    plotly::plotlyOutput("plot_anscombe", height = "500px"),
    hr(),

    # ── Cannonball ─────────────────────────────────────────────────────
    h4("4. Au-delà d'Anscombe — la galerie cannonball"),
    p(
      "La fonction ", tags$code("plot_r()"), " du package ", tags$code("cannonball"),
      " (Vanhove) étend l'idée d'Anscombe à 16 nuages de points qui ont tous ",
      tags$b("exactement la même corrélation"), " tout en reposant sur des mécanismes très différents, par exemple :"
    ),
    tags$ul(
      tags$li("une relation linéaire avec des résidus normaux (le cas d'école);"),
      tags$li("une relation quadratique ou sinusoïdale;"),
      tags$li("une dispersion croissante ou décroissante;"),
      tags$li("une seule valeur aberrante qui tire la droite;"),
      tags$li("deux groupes cachés (paradoxe de Simpson possible);"),
      tags$li("des résidus bimodaux;"),
      tags$li("un échantillonnage limité aux valeurs extrêmes de X;"),
      tags$li("des données discrètes, comme des échelles de réponse.")
    ),
    hr(),

    # ── Facteurs affectant R² ───────────────────────────────────────────
    h4("5. Facteurs qui font varier R²"),
    layout_columns(
      col_widths = c(4, 4, 4),
      div(
        tags$h6(
          class = "text-primary",
          "Peuvent réduire R² sans indiquer un mauvais modèle"
        ),
        tags$ul(
          tags$li(
            tags$b("Bruit élevé"),
            " — augmente la variabilité résiduelle"
          ),
          tags$li(
            tags$b("Variabilité restreinte de X"),
            " — limite la variabilité que le modèle peut prendre en compte"
          )
        )
      ),
      div(
        tags$h6(
          class = "text-danger",
          "Peuvent rendre R² trompeur"
        ),
        tags$ul(
          tags$li(
            tags$b("Courbure"),
            " — R² peut être élevé alors que la droite est mal adaptée, ou faible alors que la relation est forte"
          ),
          tags$li(
            tags$b("Valeurs influentes"),
            " — quelques observations peuvent fortement affecter l'ajustement"
          ),
          tags$li(
            tags$b("Groupes ou échantillonnage aux extrêmes"),
            " — peuvent gonfler ou masquer la relation"
          )
        )
      ),
      div(
        tags$h6(
          class = "text-warning",
          "Peuvent poser problème sans être révélés par R²"
        ),
        tags$ul(
          tags$li(
            tags$b("Petit échantillon"),
            " — rend R² et les autres estimations plus instables"
          ),
          tags$li(
            tags$b("Hétéroscédasticité"),
            " — affecte la fiabilité de l'inférence usuelle"
          ),
          tags$li(
            tags$b("Queues lourdes ou asymétrie"),
            " — peuvent affecter l'inférence, surtout en petit échantillon"
          )
        )
      )
    ),
    hr(),
    div(
      class = "alert alert-info",
      tags$b("Comment utiliser cette application : "),
      "commencez par la ", tags$b("Galerie cannonball"),
      " pour explorer les 16 nuages. ",
      "Passez ensuite à la ", tags$b("Simulation"),
      " pour manipuler les différents facteurs, examiner les diagnostics, ",
      "interpréter les résultats et répéter l'expérience sur de nouveaux échantillons."
    )
  )
}
