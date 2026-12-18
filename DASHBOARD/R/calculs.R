# =====================================================================
# calculs.R : petites fonctions d'affichage du dashboard
# ---------------------------------------------------------------------
# Tous les chiffres des tableaux viennent de resultats.rds (analyse.R).
# Ces fonctions ne servent qu'aux graphiques interactifs, avec les memes
# conventions que analyse.R : rendements simples, richesse = cumprod(1+R),
# VaR historique sur la perte L = -R.
# =====================================================================

richesse <- function(x) cumprod(1 + replace(x, is.na(x), 0))

drawdown_serie <- function(x) {
  w <- richesse(x)
  w / cummax(w) - 1
}

var_hist <- function(x, a = 0.95) unname(quantile(-x[!is.na(x)], a))

# Passe un data.frame (Date + series) en format long pour ggplot
en_long <- function(df, val = "Valeur", id = "Serie") {
  out <- do.call(rbind, lapply(names(df)[-1], function(a)
    data.frame(Date = df$Date, s = a, v = df[[a]])))
  names(out)[2:3] <- c(id, val)
  out
}

# Convertit des colonnes en decimales vers des pourcentages (affichage)
en_pourcent <- function(m, cols) {
  cols <- intersect(cols, colnames(m))
  m[, cols] <- 100 * m[, cols]
  colnames(m)[match(cols, colnames(m))] <- paste(cols, "(%)")
  m
}

# Impact d'un jeu de chocs (decimales, nommes par actif) sur des portefeuilles
# (matrice de poids, une ligne par strategie, une colonne par actif)
impact_stress <- function(poids, chocs) {
  setNames(as.vector(poids[, names(chocs), drop = FALSE] %*% chocs), rownames(poids))
}
