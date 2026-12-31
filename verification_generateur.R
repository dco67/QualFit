# Exécuter depuis le dossier de l'application : source("verification_generateur.R")
source("global.R")
statistiques <- function(y) {
  z <- (y - mean(y)) / sd(y)
  c(moyenne = mean(y), ecart_type = sd(y), asymetrie = mean(z^3),
    quantile_99 = unname(quantile(z, .99)), quantile_01 = unname(quantile(z, .01)))
}
# Échantillon large : les résultats restent variables, notamment pour les queues t(3).
combinaisons <- expand.grid(df = c(3, 10, 30), asymetrie = c(0, 0.1, 1, 3))
resultats <- do.call(rbind, lapply(seq_len(nrow(combinaisons)), function(i) {
  d <- sim_regression(slp = 0, bruit = 1, n = 100000,
                      df_err = combinaisons$df[i], asymetrie = combinaisons$asymetrie[i], seed = 42)
  cbind(combinaisons[i, ], as.data.frame(as.list(statistiques(d$Y))))
}))
print(resultats, digits = 3, row.names = FALSE)
# À graine fixe, le passage de 0 à 0,1 doit garder les mêmes X et
# modifier les Y progressivement, sans changer les tirages de base.
a <- sim_regression(n = 500, seed = 42, df_err = 30, asymetrie = 0)
b <- sim_regression(n = 500, seed = 42, df_err = 30, asymetrie = 0.1)
stopifnot(identical(a$X, b$X), all(is.finite(b$Y)), max(abs(a$Y - b$Y)) < 1)
cat("\nVérifications de continuité élémentaires réussies.\n")
