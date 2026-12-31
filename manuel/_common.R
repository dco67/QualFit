# ===========================================================================
# _common.R — réglages et objets partagés par tous les chapitres du manuel.
#
# Chaque chapitre le charge au début : source("_common.R").
# Les figures explicatives sont produites en R sans que le code soit montré
# (echo = FALSE). Les calculs viennent de _moteur.R, copie du moteur de
# l'application : avec les mêmes réglages et la même graine, sim_regression()
# produit exactement l'échantillon affiché à l'écran.
# ===========================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(lmtest)
  library(cannonball)
})

source("_moteur.R", encoding = "UTF-8")

knitr::opts_chunk$set(
  echo       = FALSE,
  message    = FALSE,
  warning    = FALSE,
  fig.align  = "center",
  out.width  = "90%",
  fig.width  = 7.5,
  fig.height = 4.2,
  dpi        = 200,
  # ragg_png pour tous les formats : le périphérique pdf() par défaut de la
  # sortie PDF ne sait pas écrire ≤, ≥, −, η, ε.
  dev        = "ragg_png"
)

# ── Raccourcis pour les nombres cités dans le texte ─────────────────────────
nb  <- function(x, d = 3) fmt_n(x, d)      # 0,282
pv  <- function(p) fmt_p_label(p)          # p = 0,031 ou p < 0,001
pct <- function(x, d = 1) fmt_pct(x, d)    # 28,2 %
# Version pour l'intérieur d'une formule $…$ : virgule protégée, signe moins TeX.
nbm <- function(x, d = 3) gsub(",", "{,}", sub("\u2212", "-", fmt_n(x, d)))

# ── Thème graphique ─────────────────────────────────────────────────────────
COUL_POINTS <- "#3498DB"
COUL_DROITE <- "#E74C3C"
COUL_VRAIE  <- "#27AE60"
COUL_GRIS   <- "#7F8C8D"

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(colour = "grey35", size = 10),
      strip.text = element_text(face = "bold")
    )
)
# Virgule décimale et vrai signe moins sur les axes.
virgule <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else
  sub("^-", "−", trimws(formatC(v, format = "fg", digits = 3, decimal.mark = ","))), character(1))
# À ajouter à chaque graphique : axes_fr()
axes_fr <- function() list(scale_x_continuous(labels = virgule), scale_y_continuous(labels = virgule))

# ── Jeu « fil rouge » ───────────────────────────────────────────────────────
# Les réglages par défaut de l'application (graine 42) servent de référence.
# Chaque scénario ne change qu'un réglage, exactement comme dans les captures.
PARAMS_DEFAUT <- list(
  dist = "Normale", par1 = 0, par2 = 1,
  icept = 0, slp = 0.5, bruit = 1,
  courb = 0, hetero = 0, n_outliers = 0,
  df_err = 30, asymetrie = 0, n = 100
)
GRAINE <- 42

scenario <- function(..., seed = GRAINE) {
  pr <- utils::modifyList(PARAMS_DEFAUT, list(...))
  dat <- do.call(sim_regression, c(pr, list(seed = seed)))
  res <- compute_regression(dat)
  pop <- r2_population(pr$dist, pr$par1, pr$par2, pr$slp, pr$courb,
                       pr$bruit, pr$hetero, pr$n_outliers)
  c(pr, list(dat = dat, res = res, pop = pop, seed = seed))
}

ref        <- scenario()
bruit3     <- scenario(bruit = 3)
sigx05     <- scenario(par2 = 0.5)
courb_norm <- scenario(courb = 0.5)
courb_unif <- scenario(dist = "Uniforme", par1 = 0, par2 = 10, courb = 0.5)
unif_ref   <- scenario(dist = "Uniforme", par1 = 0, par2 = 10)
het        <- scenario(hetero = 1.5)
queues     <- scenario(df_err = 4)
asym       <- scenario(asymetrie = 2.5)
pert       <- scenario(n_outliers = 5)

# Raccourcis d'accès
p_reset <- function(s) s$res$reset$p.value
p_sw    <- function(s) s$res$shapiro$p.value
p_bp    <- function(s) s$res$bptest$p.value
n_cook  <- function(s) length(s$res$infl)

# ── Graphiques ggplot réutilisables ─────────────────────────────────────────
g_nuage <- function(s, titre = NULL, vraie = FALSE) {
  d <- s$dat
  g <- ggplot(d, aes(X, Y)) +
    geom_point(colour = COUL_POINTS, alpha = 0.7, size = 1.8) +
    geom_smooth(method = "lm", se = FALSE, colour = COUL_DROITE, linewidth = 0.9,
                formula = y ~ x)
  if (vraie) {
    g <- g + stat_function(fun = function(x) moyenne_vraie(x, s$icept, s$slp, s$courb),
                           colour = COUL_VRAIE, linetype = "dashed", linewidth = 0.9)
  }
  g + axes_fr() + labs(title = titre, subtitle = paste0("R² = ", nb(s$res$r2)))
}

g_residus <- function(s, titre = NULL) {
  d <- data.frame(aj = fitted(s$res$fit), e = residuals(s$res$fit))
  ggplot(d, aes(aj, e)) +
    geom_hline(yintercept = 0, linetype = "dotted", colour = "grey40") +
    geom_point(colour = COUL_POINTS, alpha = 0.7, size = 1.8) +
    geom_smooth(method = "loess", se = FALSE, colour = COUL_DROITE, linewidth = 0.9,
                formula = y ~ x) +
    axes_fr() + labs(title = titre, x = "Valeurs ajustées", y = "Résidus")
}

g_qq <- function(s, titre = NULL) {
  e <- residuals(s$res$fit)
  ggplot(data.frame(e = e), aes(sample = e)) +
    stat_qq(colour = COUL_POINTS, alpha = 0.75, size = 1.8) +
    stat_qq_line(colour = "grey40", linetype = "dashed") +
    axes_fr() + labs(title = titre, x = "Quantiles théoriques (loi normale)",
         y = "Quantiles observés des résidus")
}

# ── Moments de population des erreurs simulées (avant multiplication par σ) ─
# Même construction que sim_regression(), sur une grille fine de quantiles.
# Asymétrie = moment centré d'ordre 3 ; aplatissement = moment d'ordre 4
# (3 pour une loi normale). Pour df ≤ 4, l'aplatissement théorique est infini :
# la valeur calculée sur une grille finie n'a alors pas de sens.
moments_erreurs <- function(df_err = 30, asymetrie = 0) {
  grille <- qnorm(((seq_len(200000) - 0.5) / 200000))
  gt <- qt(pnorm(grille), df = df_err) / sqrt(df_err / (df_err - 2))
  w <- (30 - df_err) / 27
  b <- (1 - w) * grille + w * gt
  a <- asymetrie / 6
  v <- b + a * (sqrt(1 + b^2) - 1)
  v <- (v - mean(v)) / sqrt(mean((v - mean(v))^2))
  c(asym = mean(v^3), kurt = mean(v^4))
}
