###############################################################################
#  Dossier final de Finance empirique (AMSE, M1)
#  Question : un investisseur est-il récompensé ou pénalisé pour son
#  exposition à la transition climatique, et la VaR capte-t-elle ce risque ?
#
#  Actifs   : XLE (énergie fossile, « brun »), ICLN (énergie propre, « vert »),
#             XLK (technologie), XLV (santé)
#  Benchmark: SPY (S&P 500)          Taux sans risque : DGS3MO (FRED)
#  Facteurs : Fama-French 3 facteurs quotidiens (Ken French)
#  Période  : 01/01/2010 - 31/12/2025
#             découpage principal : estimation 2010-2019 / test 2020-2025
#             robustesse          : estimation 2010-2017 / test 2018-2025
#
#  UTILISATION : placer analyse.R et donnees.csv dans un même dossier, puis
#    - dans RStudio : ouvrir analyse.R et cliquer sur « Source » ;
#    - ou en ligne de commande : Rscript analyse.R
#  Le script repère lui-même le dossier où il se trouve (aucun chemin local
#  écrit en dur), ne télécharge rien et n'installe aucun paquet.
#  Tous les résultats sont écrits dans le sous-dossier output/ :
#    - figures en PDF (largeur 16 cm)       : output/fig_*.pdf
#    - tableaux en CSV et en LaTeX booktabs : output/tab_*.csv / .tex
#    - tableaux mis en forme du rapport     : output/tableaux/t_*.tex
#    - liste R de tous les résultats        : output/resultats.rds
#  Durée : une dizaine de secondes. Les chiffres obtenus sont ceux du rapport
#  (graine du bootstrap fixée ; vérifié sous R 4.3.3).
#
#  Encodage du fichier : UTF-8 (sous Windows, ouvrir avec « Reopen with Encoding UTF-8 »).
#  Paquets requis (CRAN) : sandwich, lmtest, quadprog, xtable.
#  Le reste (statistiques, VaR, Kupiec, bootstrap...) est codé en base R
#  pour que chaque formule soit lisible et vérifiable.
###############################################################################

## ---------------------------------------------------------------------------
## 0. Préparation
## ---------------------------------------------------------------------------
pkgs <- c("sandwich", "lmtest", "quadprog", "xtable")
manquants <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(manquants) > 0)
  stop("Paquets manquants : ", paste(manquants, collapse = ", "),
       ". Installez-les avant de lancer le script.")
suppressPackageStartupMessages({
  library(sandwich); library(lmtest); library(quadprog); library(xtable)
})

## Dossier de travail = dossier du script, quel que soit le mode de lancement
## (Rscript, source(), bouton « Source » de RStudio). Aucun chemin en dur.
local({
  f <- NULL
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg) > 0) f <- gsub("~+~", " ", sub("^--file=", "", arg[1]), fixed = TRUE)
  if (is.null(f)) for (i in rev(seq_len(sys.nframe()))) {
    o <- sys.frame(i)$ofile                          # renseigné par source()
    if (!is.null(o)) { f <- o; break }
  }
  if (is.null(f) && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {                   # exécution ligne à ligne
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p)) f <- p
  }
  if (!is.null(f) && file.exists(f)) setwd(dirname(normalizePath(f)))
})
if (!file.exists("donnees.csv"))
  stop("donnees.csv introuvable dans ", getwd(),
       " : placez donnees.csv dans le même dossier que analyse.R.")

set.seed(20251231)                       # reproductibilité du bootstrap
options(stringsAsFactors = FALSE, width = 120)
dir.create("output", showWarnings = FALSE)

ACTIFS   <- c("XLE", "ICLN", "XLK", "XLV")
BRUN     <- "XLE"; VERT <- "ICLN"
BENCH    <- "SPY"
TOUS     <- c(ACTIFS, BENCH)
A        <- 252                         # jours de bourse par an
ALPHA    <- 0.95                        # niveau principal de VaR / ES
FENETRE  <- 250                         # fenêtre de la VaR glissante (TP2)
COUT_BPS <- 10                          # coûts de transaction, pb par unité de rotation
PLANCHER_VERT <- 0.10                   # contrainte climat : >= 10 % d'ICLN
DEBUT <- as.Date("2010-01-01"); FIN <- as.Date("2025-12-31")
DECOUPAGES <- list(
  principal  = list(est = c(as.Date("2010-01-01"), as.Date("2019-12-31")),
                    test = c(as.Date("2020-01-01"), as.Date("2025-12-31"))),
  robustesse = list(est = c(as.Date("2010-01-01"), as.Date("2017-12-31")),
                    test = c(as.Date("2018-01-01"), as.Date("2025-12-31"))))
EVENEMENTS <- data.frame(
  date  = as.Date(c("2015-12-12", "2020-03-23", "2021-01-08", "2022-02-24", "2022-08-16")),
  label = c("Accord de Paris", "Point bas Covid", "Pic bulle verte",
            "Invasion de l'Ukraine", "IRA"))

COUL <- c(XLE = "#8C510A", ICLN = "#1B7837", XLK = "#2166AC", XLV = "#B2182B",
          SPY = "#4D4D4D")

## Fonctions d'export ---------------------------------------------------------
fmt_df <- function(df, digits = 4) {
  df[] <- lapply(df, function(x) if (is.numeric(x)) round(x, digits) else x)
  df
}
echap <- function(x) {                     # échappe % _ & pour LaTeX
  x <- gsub("(?<!\\\\)%", "\\\\%", x, perl = TRUE)
  x <- gsub("_", "\\_", x, fixed = TRUE)
  gsub("&", "\\&", x, fixed = TRUE)
}
export_tab <- function(df, nom, legende = NULL, digits = 3, rownames = TRUE) {
  write.csv(fmt_df(df, 6), file.path("output", paste0("tab_", nom, ".csv")),
            row.names = rownames)
  xt <- xtable(df, caption = legende, digits = digits)
  print(xt, file = file.path("output", paste0("tab_", nom, ".tex")),
        booktabs = TRUE, floating = FALSE, include.rownames = rownames,
        sanitize.text.function = echap, sanitize.colnames.function = echap,
        sanitize.rownames.function = echap, comment = FALSE)
  invisible(df)
}
fig <- function(nom, h = 4.2, w = 6.3) {   # 6,3 pouces = 16 cm
  f <- file.path("output", paste0("fig_", nom, ".pdf"))
  if (capabilities("cairo")) cairo_pdf(f, width = w, height = h)   # accents UTF-8
  else pdf(f, width = w, height = h, encoding = "ISOLatin1")
}

## ---------------------------------------------------------------------------
## 1. Données
## ---------------------------------------------------------------------------
## donnees.csv : Date, prix de clôture AJUSTÉS (dividendes et divisions) des
## 5 ETF, DGS3MO (taux annualisé en %), facteurs Fama-French quotidiens
## (MKT_RF, SMB, HML, RF_FF, en décimales). Le traitement des valeurs
## manquantes est décrit dans donnees_README.md et rappelé ici :
##  - calendrier = jours de cotation du SPY (NYSE) ;
##  - DGS3MO manquant (jours fériés obligataires) : dernière valeur connue ;
##  - facteurs FF manquants : laissés NA, lignes ignorées dans la seule
##    régression Fama-French.
d <- read.csv("donnees.csv")
d$Date <- as.Date(d$Date)
d <- d[order(d$Date), ]
d <- d[d$Date >= as.Date("2009-12-31") & d$Date <= FIN, ]  # 31/12/2009 = base du 1er rendement
stopifnot(all(c("Date", TOUS, "DGS3MO") %in% names(d)))

cat("Observations :", nrow(d), "du", format(min(d$Date)), "au", format(max(d$Date)), "\n")
na_tab <- sapply(d[, -1], function(x) sum(is.na(x)))
print(na_tab)
if (any(is.na(d[, TOUS]))) stop("Prix manquants dans donnees.csv : voir le README.")
## Sécurité : si DGS3MO contient encore des NA, report de la dernière valeur
if (anyNA(d$DGS3MO)) {
  for (i in which(is.na(d$DGS3MO))) if (i > 1) d$DGS3MO[i] <- d$DGS3MO[i - 1]
}

## Rendements SIMPLES sur prix ajustés (convention du TP3) : R_t = P_t/P_{t-1} - 1.
## Ils s'agrègent entre actifs (portefeuilles) et intègrent les dividendes.
P  <- as.matrix(d[, TOUS])
R  <- P[-1, ] / P[-nrow(P), ] - 1
dates <- d$Date[-1]
## Taux sans risque quotidien : (1 + DGS3MO/100)^(1/252) - 1 (TP3/TP4).
## On utilise le taux observé la veille (connu au début de la journée) :
## pas de biais d'anticipation.
rf <- (1 + d$DGS3MO[-nrow(d)] / 100)^(1 / A) - 1
ff <- d[-1, intersect(c("MKT_RF", "SMB", "HML", "RF_FF"), names(d)), drop = FALSE]
XS <- R - rf                                         # rendements excédentaires
rownames(R) <- rownames(XS) <- format(dates)

periode <- function(debut, fin) dates >= debut & dates <= fin
P_EST  <- periode(DECOUPAGES$principal$est[1],  DECOUPAGES$principal$est[2])
P_TEST <- periode(DECOUPAGES$principal$test[1], DECOUPAGES$principal$test[2])
P_ALL  <- rep(TRUE, length(dates))
PERIODES <- list(`2010-2025` = P_ALL, `2010-2019` = P_EST, `2020-2025` = P_TEST)

## Figure : richesse cumulée (1 $ investi le 31/12/2009), échelle log
W <- apply(R, 2, function(x) cumprod(1 + x))
fig("richesse_cumulee")
par(mar = c(3, 4, 1, 1))
matplot(dates, W, type = "l", lty = 1, lwd = 1.2, col = COUL[TOUS], log = "y",
        xlab = "", ylab = "Valeur de 1 $ (échelle log)", xaxt = "n")
axis.Date(1, dates, at = seq(as.Date("2010-01-01"), FIN, by = "2 years"), format = "%Y")
abline(v = as.Date("2020-01-01"), lty = 2)
abline(v = EVENEMENTS$date, col = "grey70", lty = 3)
legend("topleft", TOUS, col = COUL[TOUS], lty = 1, bty = "n", cex = 0.8)
invisible(dev.off())

## ---------------------------------------------------------------------------
## 2. Statistiques descriptives, normalité, autocorrélation, corrélations
## ---------------------------------------------------------------------------
## Moments « non centrés » au sens du cours : kurtosis = m4/m2^2 (vaut 3 sous
## la normale), comme moments::kurtosis ; on reporte aussi l'excès (K - 3).
skew_f <- function(x) { m <- mean(x); mean((x - m)^3) / mean((x - m)^2)^1.5 }
kurt_f <- function(x) { m <- mean(x); mean((x - m)^4) / mean((x - m)^2)^2 }
jb_f   <- function(x) {                     # Jarque-Bera : n/6 (S^2 + (K-3)^2/4)
  n <- length(x); S <- skew_f(x); K <- kurt_f(x)
  st <- n / 6 * (S^2 + (K - 3)^2 / 4)
  c(JB = st, p = pchisq(st, df = 2, lower.tail = FALSE))
}
mdd_f <- function(r) {                      # MDD sur la richesse cumprod(1+R)
  w <- c(1, cumprod(1 + r)); max(1 - w / cummax(w))
}
geo_ann <- function(r) prod(1 + r)^(A / length(r)) - 1

desc_f <- function(sel) {
  t(sapply(TOUS, function(a) {
    x <- R[sel, a]; jb <- jb_f(x)
    c(N = length(x),
      `Moy. ann.` = mean(x) * A, `Rend. géo. ann.` = geo_ann(x),
      `Vol. ann.` = sd(x) * sqrt(A),
      Min = min(x), Max = max(x),
      Asym. = skew_f(x), Kurt. = kurt_f(x), `Exc. kurt.` = kurt_f(x) - 3,
      JB = unname(jb["JB"]), `p JB` = unname(jb["p"]))
  }))
}
desc <- lapply(PERIODES, desc_f)
for (p in names(desc))
  export_tab(as.data.frame(desc[[p]]), paste0("desc_", gsub("-", "_", p)),
             paste("Statistiques descriptives des rendements quotidiens,", p), 4)
print(round(desc[[1]], 4))

## Test de Jarque-Bera : on vérifie notre implémentation avec tseries si présent
if (requireNamespace("tseries", quietly = TRUE)) {
  verif <- tseries::jarque.bera.test(R[, "SPY"])$statistic
  stopifnot(abs(verif - jb_f(R[, "SPY"])["JB"]) < 1e-6 * verif)
}

## QQ-plots (normalité) : rendements standardisés contre quantiles normaux
fig("qqplots", h = 1.9)
par(mfrow = c(1, 5), mar = c(2.6, 2.4, 1.6, 0.4), mgp = c(1.4, .4, 0), cex.axis = .7)
for (a in TOUS) {
  z <- as.numeric(scale(R[, a]))
  qqnorm(z, main = a, pch = 20, cex = 0.3, col = COUL[a], cex.main = .9, cex.lab = .7,
         xlab = "Quantiles N(0,1)", ylab = "Quantiles observés",
         xlim = c(-4.5, 4.5), ylim = c(-13, 11))
  abline(0, 1, lty = 2)
}
invisible(dev.off())

## ACF des rendements et des rendements au carré (clustering de volatilité)
fig("acf", h = 5.2)
par(mfrow = c(2, 5), mar = c(3, 3, 3.2, 0.5), mgp = c(1.8, .5, 0))
for (a in TOUS) acf(R[, a], lag.max = 20, main = paste(a, ": R"), ylim = c(-.15, .3))
for (a in TOUS) acf(R[, a]^2, lag.max = 20, main = paste(a, ": R²"), ylim = c(-.05, .5))
invisible(dev.off())
## Ljung-Box à 10 retards sur R et R^2
lb <- t(sapply(TOUS, function(a) c(
  `Q(10) R` = Box.test(R[, a], 10, "Ljung-Box")$statistic,
  `p R`     = Box.test(R[, a], 10, "Ljung-Box")$p.value,
  `Q(10) R2` = Box.test(R[, a]^2, 10, "Ljung-Box")$statistic,
  `p R2`     = Box.test(R[, a]^2, 10, "Ljung-Box")$p.value)))
colnames(lb) <- c("Q(10) R", "p R", "Q(10) R²", "p R²")
export_tab(as.data.frame(lb), "ljungbox", "Tests de Ljung-Box (10 retards), 2010-2025", 3)

## Matrices de corrélation par sous-période
cor_list <- lapply(PERIODES, function(s) cor(R[s, ]))
for (p in names(cor_list))
  export_tab(as.data.frame(cor_list[[p]]), paste0("cor_", gsub("-", "_", p)),
             paste("Corrélations des rendements quotidiens,", p), 2)
## Corrélation glissante 1 an brun/vert et brun/marché
roll_cor <- function(x, y, w = 252) {
  n <- length(x); out <- rep(NA_real_, n)
  for (t in w:n) out[t] <- cor(x[(t - w + 1):t], y[(t - w + 1):t])
  out
}
rc_bv <- roll_cor(R[, BRUN], R[, VERT]); rc_bm <- roll_cor(R[, BRUN], R[, BENCH])
rc_vm <- roll_cor(R[, VERT], R[, BENCH])
fig("correlations_glissantes", h = 3.6)
par(mar = c(3, 4, 1, 1))
plot(dates, rc_bv, type = "l", col = "black", ylim = c(-0.4, 1), xlab = "",
     ylab = "Corrélation glissante 252 j", xaxt = "n")
lines(dates, rc_bm, col = COUL["XLE"]); lines(dates, rc_vm, col = COUL["ICLN"])
axis.Date(1, dates, at = seq(as.Date("2010-01-01"), FIN, by = "2 years"), format = "%Y")
abline(h = 0, col = "grey60"); abline(v = EVENEMENTS$date, col = "grey70", lty = 3)
legend("bottomleft", c("XLE-ICLN", "XLE-SPY", "ICLN-SPY"),
       col = c("black", COUL["XLE"], COUL["ICLN"]), lty = 1, bty = "n", cex = .8)
invisible(dev.off())

## ---------------------------------------------------------------------------
## 3. Risque : VaR, ES, drawdowns, backtest de Kupiec
## ---------------------------------------------------------------------------
## Pertes L = -R (convention du TP2). VaR et ES quotidiennes, positives.
var_hist <- function(r, a = ALPHA) unname(quantile(-r, a, type = 7))
es_hist  <- function(r, a = ALPHA) { L <- -r; v <- var_hist(r, a); mean(L[L >= v]) }
var_norm <- function(r, a = ALPHA) -mean(r) + sd(r) * qnorm(a)
es_norm  <- function(r, a = ALPHA) -mean(r) + sd(r) * dnorm(qnorm(a)) / (1 - a)

risque_f <- function(sel) {
  t(sapply(TOUS, function(a) {
    x <- R[sel, a]
    c(`VaR95 hist.` = var_hist(x, .95), `VaR95 norm.` = var_norm(x, .95),
      `ES95 hist.`  = es_hist(x, .95),  `ES95 norm.`  = es_norm(x, .95),
      `VaR99 hist.` = var_hist(x, .99), `VaR99 norm.` = var_norm(x, .99),
      `ES99 hist.`  = es_hist(x, .99),  `ES99 norm.`  = es_norm(x, .99),
      MDD = mdd_f(x))
  }))
}
risque <- lapply(PERIODES, risque_f)
for (p in names(risque))
  export_tab(as.data.frame(risque[[p]] * 100), paste0("risque_", gsub("-", "_", p)),
             paste("VaR, ES quotidiennes et MDD (en \\%),", p), 2)

## Drawdowns : série, durée du plus long épisode sous l'eau
dd_serie <- function(r) { w <- c(1, cumprod(1 + r)); (w / cummax(w) - 1)[-1] }
DD <- sapply(TOUS, function(a) dd_serie(R[, a]))
duree_max <- function(dd) { r <- rle(dd < 0); if (!any(r$values)) 0 else max(r$lengths[r$values]) }
dd_tab <- t(sapply(TOUS, function(a) {
  dd <- DD[, a]; i <- which.min(dd)
  pic <- which.max(c(1, cumprod(1 + R[, a]))[1:(i + 1)]) - 1
  c(MDD = round(-min(dd) * 100, 2),
    `Date du creux` = as.character(dates[i]),
    `Date du pic` = as.character(dates[max(pic, 1)]),
    `Plus longue durée sous l'eau (j)` = duree_max(dd))
}))
export_tab(as.data.frame(dd_tab), "drawdowns", "Drawdowns 2010-2025", 2)
fig("drawdowns", h = 2.7)
par(mar = c(2.2, 4, 0.6, 1), cex.axis = .8)
matplot(dates, DD * 100, type = "l", lty = 1, col = COUL[TOUS], xlab = "",
        ylab = "Drawdown (%)", xaxt = "n")
axis.Date(1, dates, at = seq(as.Date("2010-01-01"), FIN, by = "2 years"), format = "%Y")
legend("bottomleft", TOUS, col = COUL[TOUS], lty = 1, bty = "n", cex = .8, ncol = 5)
invisible(dev.off())

## Backtest de la VaR historique glissante (250 j) + test de Kupiec (POF)
## et test d'indépendance de Christoffersen (exceptions en grappes).
var_glissante <- function(r, w = FENETRE, a = ALPHA) {
  n <- length(r); v <- rep(NA_real_, n)
  for (t in (w + 1):n) v[t] <- quantile(-r[(t - w):(t - 1)], a, type = 7)
  v
}
kupiec <- function(viol, p = 1 - ALPHA) {
  viol <- viol[!is.na(viol)]; N <- length(viol); x <- sum(viol); ph <- x / N
  ll0 <- (N - x) * log(1 - p) + x * log(p)
  ll1 <- ifelse(x == 0, N * log(1), (N - x) * log(1 - ph) + x * log(ph))
  if (x == N) ll1 <- 0
  LR <- -2 * (ll0 - ll1)
  c(N = N, Exceptions = x, `Taux (%)` = 100 * ph, LR_POF = LR,
    p_POF = pchisq(LR, 1, lower.tail = FALSE))
}
christoffersen <- function(viol) {
  v <- as.integer(viol[!is.na(viol)]); a <- v[-length(v)]; b <- v[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / (n00 + n01); p11 <- ifelse(n10 + n11 > 0, n11 / (n10 + n11), 0)
  p   <- (n01 + n11) / (n00 + n01 + n10 + n11)
  lg <- function(k, q) ifelse(k == 0, 0, k * log(q))
  l0 <- lg(n00 + n10, 1 - p) + lg(n01 + n11, p)
  l1 <- lg(n00, 1 - p01) + lg(n01, p01) + lg(n10, 1 - p11) + lg(n11, p11)
  LR <- -2 * (l0 - l1)
  c(LR_IND = LR, p_IND = pchisq(LR, 1, lower.tail = FALSE))
}
VAR_ROLL <- sapply(TOUS, function(a) var_glissante(R[, a]))
backtest_f <- function(sel) {
  t(sapply(TOUS, function(a) {
    v <- VAR_ROLL[sel, a]; viol <- (-R[sel, a]) > v
    c(kupiec(viol), christoffersen(viol))
  }))
}
bt <- lapply(PERIODES, backtest_f)
for (p in names(bt))
  export_tab(as.data.frame(bt[[p]]), paste0("kupiec_glissant_", gsub("-", "_", p)),
             paste("Backtest de la VaR historique 95\\% glissante (250 j),", p), 3)

## VaR « figée » : estimée sur 2010-2019 et appliquée telle quelle à 2020-2025.
## C'est le test direct de la question : la VaR calibrée sur le passé
## couvrait-elle les chocs de la période de transition ?
var_figee <- t(sapply(TOUS, function(a) {
  v_h <- var_hist(R[P_EST, a]); v_n <- var_norm(R[P_EST, a])
  c(`VaR hist. est.` = 100 * v_h,
    kupiec((-R[P_TEST, a]) > v_h)[c("Exceptions", "Taux (%)", "p_POF")],
    `VaR norm. est.` = 100 * v_n,
    setNames(kupiec((-R[P_TEST, a]) > v_n)[c("Exceptions", "Taux (%)", "p_POF")],
             c("Exc. norm.", "Taux norm. (%)", "p_POF norm.")))
}))
export_tab(as.data.frame(var_figee), "var_figee_test",
           "VaR 95\\% estimée sur 2010-2019 et appliquée à 2020-2025", 3)

## Période de test seulement, pour XLE et SPY (exceptions en grappes)
fig("var_glissante", h = 2.5)
par(mfrow = c(1, 2), mar = c(2.2, 3.4, 1.6, 0.6), mgp = c(2, .5, 0), cex.axis = .75)
for (a in c(BRUN, BENCH)) {
  st <- P_TEST
  plot(dates[st], pmax(-R[st, a], 0) * 100, type = "h", col = "grey70", xlab = "",
       ylab = "Perte (%)", main = paste(a, ": pertes et VaR 95 % glissante"),
       cex.main = .85, xaxt = "n", ylim = c(0, max(-R[st, a]) * 100))
  lines(dates[st], VAR_ROLL[st, a] * 100, col = COUL[a], lwd = 1.3)
  ex <- which(st & (-R[, a]) > VAR_ROLL[, a])
  points(dates[ex], -R[ex, a] * 100, pch = 20, cex = .35, col = "red")
  axis.Date(1, dates[st], at = seq(as.Date("2020-01-01"), FIN, by = "1 year"), format = "%Y")
}
invisible(dev.off())

## ---------------------------------------------------------------------------
## 4. CAPM : alpha, bêta, erreurs de Newey-West ; bêtas glissants
## ---------------------------------------------------------------------------
nw_lag <- function(n) floor(4 * (n / 100)^(2 / 9))   # règle de Newey-West (1994)
capm_f <- function(sel) {
  t(sapply(ACTIFS, function(a) {
    y <- XS[sel, a]; x <- XS[sel, BENCH]
    m <- lm(y ~ x); co <- coef(summary(m))
    V <- NeweyWest(m, lag = nw_lag(length(y)), prewhite = FALSE, adjust = TRUE)
    se <- sqrt(diag(V)); tnw <- coef(m) / se
    b <- unname(coef(m)); se <- unname(se); tnw <- unname(tnw)
    c(`Alpha ann. (%)` = 100 * b[1] * A,
      `t OLS alpha` = co[1, 3], `t NW alpha` = tnw[1],
      `p NW alpha` = 2 * pt(-abs(tnw[1]), m$df.residual),
      Beta = b[2], `t NW (beta=0)` = tnw[2],
      `t NW (beta=1)` = (b[2] - 1) / se[2],
      `p NW (beta=1)` = 2 * pt(-abs((b[2] - 1) / se[2]), m$df.residual),
      R2 = summary(m)$r.squared,
      `Risque idio. ann. (%)` = 100 * sd(resid(m)) * sqrt(A))
  }))
}
capm <- lapply(PERIODES, capm_f)
for (p in names(capm))
  export_tab(as.data.frame(capm[[p]]), paste0("capm_", gsub("-", "_", p)),
             paste("CAPM avec erreurs de Newey-West,", p), 3)
print(round(capm[[1]], 3))

## Test de rupture de bêta entre estimation et test (variable muette, NW)
rupture <- t(sapply(ACTIFS, function(a) {
  y <- XS[, a]; x <- XS[, BENCH]; D <- as.numeric(P_TEST)
  m <- lm(y ~ x + D + I(x * D))
  ct <- coeftest(m, vcov. = NeweyWest(m, lag = nw_lag(length(y)), prewhite = FALSE))
  c(`Delta alpha ann. (%)` = 100 * ct[3, 1] * A, `p NW` = ct[3, 4],
    `Delta beta` = ct[4, 1], `p NW ` = ct[4, 4])
}))
export_tab(as.data.frame(rupture), "capm_rupture_2020",
           "Changement d'alpha et de bêta en 2020-2025 (muette, Newey-West)", 3)

## Bêtas glissants sur 252 jours (sommes cumulées : rapide et exact)
roll_beta <- function(y, x, w = 252) {
  cs <- function(v) c(0, cumsum(v)); n <- length(y)
  Sx <- cs(x); Sy <- cs(y); Sxx <- cs(x * x); Sxy <- cs(x * y)
  out <- rep(NA_real_, n); i <- w:n
  sx <- Sx[i + 1] - Sx[i - w + 1]; sy <- Sy[i + 1] - Sy[i - w + 1]
  sxx <- Sxx[i + 1] - Sxx[i - w + 1]; sxy <- Sxy[i + 1] - Sxy[i - w + 1]
  out[i] <- (sxy - sx * sy / w) / (sxx - sx^2 / w)
  out
}
BETA_ROLL <- sapply(ACTIFS, function(a) roll_beta(XS[, a], XS[, BENCH]))
fig("betas_glissants", h = 2.8)
par(mar = c(2.2, 4, 0.6, 1), cex.axis = .8)
matplot(dates, BETA_ROLL, type = "l", lty = 1, col = COUL[ACTIFS], xlab = "",
        ylab = "Bêta glissant 252 j (vs SPY)", xaxt = "n")
axis.Date(1, dates, at = seq(as.Date("2010-01-01"), FIN, by = "2 years"), format = "%Y")
abline(h = 1, col = "grey50", lty = 2)
abline(v = EVENEMENTS$date, col = "grey70", lty = 3)
text(EVENEMENTS$date, par("usr")[4], EVENEMENTS$label, srt = 90, adj = c(1.05, -0.3),
     cex = .55, col = "grey40")
legend("bottomleft", ACTIFS, col = COUL[ACTIFS], lty = 1, bty = "n", cex = .8, ncol = 4)
invisible(dev.off())

## ---------------------------------------------------------------------------
## 5. Mesures de performance ajustée du risque
## ---------------------------------------------------------------------------
## Conventions (cours) : Sharpe = moy(R-rf)/sd(R-rf) x sqrt(252) ;
## Treynor = moy. ann. (R-rf) / bêta ; Sortino = (mu - tau)/sqrt(LPM2) avec
## tau = rf et LPM2 = (1/T) somme min(R - tau, 0)^2 (division par T), x sqrt(252) ;
## Calmar = rendement géométrique ann. / MDD ; Omega(tau = rf) = somme des
## gains / somme des pertes au-delà de rf ; IR = moy. ann. (R - R_SPY) / TE ;
## Sharpe ajusté (Pezier-White) = SR [1 + S/6 SR - (K-3)/24 SR^2], où SR, S et K
## doivent être mesurés à la MÊME fréquence. On l'applique donc en quotidien
## (SR, skewness et kurtosis des rendements excédentaires quotidiens), puis on
## annualise par sqrt(252). C'est équivalent à utiliser le SR annuel avec des
## moments annualisés (S/sqrt(252), (K-3)/252) sous l'hypothèse i.i.d.
perf_f <- function(r, xs, xb, rb) {
  sr  <- mean(xs) / sd(xs) * sqrt(A)
  bet <- unname(coef(lm(xs ~ xb))[2])
  te  <- sd(r - rb) * sqrt(A)
  c(`Rend. ann. (%)` = 100 * geo_ann(r), `Vol. ann. (%)` = 100 * sd(r) * sqrt(A),
    Sharpe = sr,
    `Treynor (%)` = 100 * mean(xs) * A / bet,
    Sortino = mean(xs) / sqrt(mean(pmin(xs, 0)^2)) * sqrt(A),
    Calmar = geo_ann(r) / mdd_f(r),
    Omega = sum(pmax(xs, 0)) / sum(pmax(-xs, 0)),
    IR = if (te > 1e-12) mean(r - rb) * A / te else NA,
    `Sharpe ajusté` = {
      srd <- mean(xs) / sd(xs)                          # Sharpe quotidien
      srd * (1 + skew_f(xs) / 6 * srd - (kurt_f(xs) - 3) / 24 * srd^2) * sqrt(A)
    },
    Beta = bet, `MDD (%)` = 100 * mdd_f(r))
}
ratios <- lapply(PERIODES, function(s) t(sapply(TOUS, function(a)
  perf_f(R[s, a], XS[s, a], XS[s, BENCH], R[s, BENCH]))))
for (p in names(ratios))
  export_tab(as.data.frame(ratios[[p]]), paste0("ratios_", gsub("-", "_", p)),
             paste("Mesures de performance,", p), 3)
print(round(ratios[[1]], 3))

## Sharpe et Sortino par année civile : montre le poids des épisodes
annees <- format(dates, "%Y")
sharpe_annuel <- sapply(TOUS, function(a) tapply(XS[, a], annees,
                        function(x) mean(x) / sd(x) * sqrt(A)))
rend_annuel <- sapply(TOUS, function(a) tapply(R[, a], annees, function(x) 100 * (prod(1 + x) - 1)))
export_tab(as.data.frame(rend_annuel), "rendements_annuels", "Rendements par année civile (\\%)", 1)
export_tab(as.data.frame(sharpe_annuel), "sharpe_annuel", "Ratio de Sharpe par année civile", 2)

## ---------------------------------------------------------------------------
## 6. Fama-French 3 facteurs : l'alpha « vert » est-il un effet de style ?
## ---------------------------------------------------------------------------
## Ici l'excédent est calculé avec RF_FF (taux mensuel des T-bills de Ken
## French) pour être cohérent avec la construction de MKT_RF.
ff3 <- NULL
if (all(c("MKT_RF", "SMB", "HML", "RF_FF") %in% names(ff))) {
  ff3_f <- function(sel) {
    ok <- sel & complete.cases(ff)
    t(sapply(TOUS, function(a) {
      y <- R[ok, a] - ff$RF_FF[ok]
      m <- lm(y ~ MKT_RF + SMB + HML, data = ff[ok, ])
      ct <- coeftest(m, vcov. = NeweyWest(m, lag = nw_lag(sum(ok)), prewhite = FALSE))
      mc <- lm(y ~ ff$MKT_RF[ok])
      c(`Alpha CAPM-FF ann. (%)` = 100 * unname(coef(mc)[1]) * A,
        `Alpha FF3 ann. (%)` = 100 * ct[1, 1] * A, `t NW alpha` = ct[1, 3],
        `p NW alpha` = ct[1, 4],
        `b MKT` = ct[2, 1], `t MKT` = ct[2, 3],
        `s SMB` = ct[3, 1], `t SMB` = ct[3, 3],
        `h HML` = ct[4, 1], `t HML` = ct[4, 3],
        R2 = summary(m)$r.squared, N = sum(ok))
    }))
  }
  ff3 <- lapply(PERIODES, ff3_f)
  for (p in names(ff3))
    export_tab(as.data.frame(ff3[[p]]), paste0("ff3_", gsub("-", "_", p)),
               paste("Régressions Fama-French 3 facteurs (Newey-West),", p), 3)
  print(round(ff3[[1]], 3))
}

## ---------------------------------------------------------------------------
## 7. Portefeuilles : poids figés sur l'estimation, évaluation hors échantillon
## ---------------------------------------------------------------------------
## Quatre stratégies, long-only, somme des poids = 1, sur les 4 actifs :
##  EW     : équipondéré (1/4) ;
##  MinVar : variance minimale ;
##  MaxSR  : Sharpe maximal (tangent, long-only) ;
##  MinVar climat : variance minimale avec exclusion du brun (w_XLE = 0)
##                  et plancher vert (w_ICLN >= 10 %).
## Moments estimés UNIQUEMENT sur l'échantillon d'estimation (pas de look-ahead).
## Rebalancement mensuel vers les poids cibles (entre deux dates, les poids
## dérivent avec les prix) ; coûts = COUT_BPS pb x rotation sum|w_cible - w_dérivé|,
## y compris la constitution initiale du portefeuille.
opt_minvar <- function(S, lb = rep(0, ncol(S)), ub = rep(1, ncol(S))) {
  n <- ncol(S)
  Amat <- cbind(rep(1, n), diag(n), -diag(n))
  bvec <- c(1, lb, -ub)
  w <- solve.QP(2 * S, rep(0, n), Amat, bvec, meq = 1)$solution
  w[abs(w) < 1e-10] <- 0; setNames(w / sum(w), colnames(S))
}
opt_maxsr <- function(mu, S) {                 # min y'Sy s.c. mu'y = 1, y >= 0
  n <- ncol(S)
  if (all(mu <= 0)) return(opt_minvar(S))
  y <- solve.QP(2 * S, rep(0, n), cbind(mu, diag(n)), c(1, rep(0, n)), meq = 1)$solution
  y[y < 1e-10] <- 0; setNames(y / sum(y), colnames(S))
}
poids_f <- function(sel) {
  S <- cov(R[sel, ACTIFS]); mu <- colMeans(XS[sel, ACTIFS])
  lb <- setNames(rep(0, 4), ACTIFS); ub <- setNames(rep(1, 4), ACTIFS)
  lb_c <- lb; ub_c <- ub; ub_c[BRUN] <- 0; lb_c[VERT] <- PLANCHER_VERT
  rbind(EW = setNames(rep(1 / 4, 4), ACTIFS),
        MinVar = opt_minvar(S),
        MaxSR = opt_maxsr(mu, S),
        `MinVar climat` = opt_minvar(S, lb_c, ub_c))
}

backtest_ptf <- function(w, sel, cout = COUT_BPS / 1e4) {
  Rs <- R[sel, ACTIFS, drop = FALSE]; ds <- dates[sel]; n <- nrow(Rs)
  mois <- format(ds, "%Y-%m")
  rebal <- c(TRUE, mois[-1] != mois[-n])          # 1er jour de chaque mois
  brut <- net <- turnover <- numeric(n); wcur <- rep(0, length(w))
  for (t in 1:n) {
    to <- 0
    if (rebal[t]) { to <- sum(abs(w - wcur)); wcur <- w }
    rp <- sum(wcur * Rs[t, ])
    brut[t] <- rp
    net[t]  <- (1 - cout * to) * (1 + rp) - 1
    turnover[t] <- to
    wcur <- wcur * (1 + Rs[t, ]) / (1 + rp)         # dérive des poids
  }
  list(brut = brut, net = net, turnover = turnover)
}

## Bootstrap par blocs circulaires sur la différence de Sharpe (Ledoit-Wolf
## 2008 en esprit ; ici simple bootstrap percentile + p-value par recentrage).
sharpe <- function(x) mean(x) / sd(x) * sqrt(A)
boot_dsr <- function(x1, x2, B = 2000, l = 21) {
  n <- length(x1); d0 <- sharpe(x1) - sharpe(x2); nb <- ceiling(n / l)
  d <- replicate(B, {
    st <- sample.int(n, nb, replace = TRUE)
    idx <- (as.vector(outer(0:(l - 1), st, "+")) - 1) %% n + 1
    idx <- idx[1:n]
    sharpe(x1[idx]) - sharpe(x2[idx])
  })
  c(`Diff. Sharpe` = d0, `IC 2,5 %` = unname(quantile(d, .025)),
    `IC 97,5 %` = unname(quantile(d, .975)),
    `p bootstrap` = mean(abs(d - d0) >= abs(d0)))
}

evaluer_decoupage <- function(nom, dec) {
  s_est  <- periode(dec$est[1], dec$est[2])
  s_test <- periode(dec$test[1], dec$test[2])
  W <- poids_f(s_est)
  bts <- lapply(rownames(W), function(p) backtest_ptf(W[p, ], s_test))
  names(bts) <- rownames(W)
  rb <- R[s_test, BENCH]; xb <- XS[s_test, BENCH]; rft <- rf[s_test]
  series_net  <- cbind(sapply(bts, `[[`, "net"), SPY = rb)
  series_brut <- cbind(sapply(bts, `[[`, "brut"), SPY = rb)
  ## performance hors échantillon (nette de coûts)
  perf <- t(apply(series_net, 2, function(r) perf_f(r, r - rft, xb, rb)))
  ## risque hors échantillon + Kupiec de la VaR glissante des portefeuilles.
  ## La VaR glissante utilise les rendements « pro forma » des poids figés
  ## sur les 250 jours précédents (y compris fin d'estimation : information passée).
  rk <- t(sapply(colnames(series_net), function(p) {
    rr_all <- if (p == "SPY") R[, BENCH] else as.vector(R[, ACTIFS] %*% W[p, ])
    v <- var_glissante(rr_all)[s_test]
    r <- series_net[, p]
    c(`VaR95 hist. (%)` = 100 * var_hist(r), `ES95 hist. (%)` = 100 * es_hist(r),
      `VaR95 norm. (%)` = 100 * var_norm(r), `ES95 norm. (%)` = 100 * es_norm(r),
      kupiec((-r) > v)[c("Exceptions", "Taux (%)", "p_POF")],
      `Rotation ann.` = if (p == "SPY") 0 else sum(bts[[p]]$turnover) / length(r) * A)
  }))
  ## sensibilité aux coûts (Sharpe net)
  sens <- sapply(c(0, 10, 25, 50), function(c) sapply(rownames(W), function(p)
    sharpe(backtest_ptf(W[p, ], s_test, c / 1e4)$net - rft)))
  colnames(sens) <- paste0(c(0, 10, 25, 50), " pb")
  ## performance dans l'échantillon (mêmes poids) pour mesurer la dégradation
  in_s <- sapply(rownames(W), function(p) sharpe(as.vector(R[s_est, ACTIFS] %*% W[p, ]) - rf[s_est]))
  ## bootstrap des différences de Sharpe (rendements excédentaires nets)
  xn <- series_net - rft
  paires <- list(c("MinVar climat", "MinVar"), c("MinVar climat", "EW"),
                 c("MinVar climat", "SPY"), c("MinVar", "SPY"),
                 c("MaxSR", "MinVar"), c("EW", "SPY"))
  boot <- t(sapply(paires, function(pp) boot_dsr(xn[, pp[1]], xn[, pp[2]])))
  rownames(boot) <- sapply(paires, paste, collapse = " - ")
  list(nom = nom, poids = W, perf = perf, risque = rk, couts = sens,
       sharpe_in = in_s, boot = boot,
       series = data.frame(Date = dates[s_test], series_net, check.names = FALSE),
       series_brut = data.frame(Date = dates[s_test], series_brut, check.names = FALSE))
}

PTF <- lapply(names(DECOUPAGES), function(n) evaluer_decoupage(n, DECOUPAGES[[n]]))
names(PTF) <- names(DECOUPAGES)
for (n in names(PTF)) {
  x <- PTF[[n]]; lib <- if (n == "principal") "estimation 2010-2019, test 2020-2025"
                        else "estimation 2010-2017, test 2018-2025"
  export_tab(as.data.frame(100 * x$poids), paste0("poids_", n), paste("Poids (\\%),", lib), 1)
  export_tab(as.data.frame(x$perf), paste0("ptf_perf_", n),
             paste("Performance hors échantillon, nette de coûts,", lib), 3)
  export_tab(as.data.frame(x$risque), paste0("ptf_risque_", n),
             paste("Risque hors échantillon et backtest de Kupiec,", lib), 3)
  export_tab(as.data.frame(cbind(`Sharpe dans l'éch.` = x$sharpe_in, x$couts)),
             paste0("ptf_couts_", n),
             paste("Sharpe dans l'échantillon et hors échantillon selon les coûts,", lib), 3)
  export_tab(as.data.frame(x$boot), paste0("ptf_bootstrap_", n),
             paste("Bootstrap par blocs (21 j, 2000 tirages) des différences de Sharpe,", lib), 3)
  print(n); print(round(x$poids, 3)); print(round(x$perf, 3)); print(round(x$boot, 3))
}

## Figure : richesse hors échantillon des portefeuilles (découpage principal)
x <- PTF$principal$series
Wp <- apply(as.matrix(x[, -1]), 2, function(r) cumprod(1 + r))
col_p <- c(EW = "#999999", MinVar = "#2166AC", MaxSR = "#B2182B",
           `MinVar climat` = "#1B7837", SPY = "black")
fig("portefeuilles_oos", h = 3.8)
par(mar = c(3, 4, 1, 1))
matplot(x$Date, Wp, type = "l", lty = c(1, 1, 1, 1, 2), lwd = 1.3, col = col_p[colnames(Wp)],
        xlab = "", ylab = "Valeur de 1 $ (nette de coûts)")
legend("topleft", colnames(Wp), col = col_p[colnames(Wp)], lty = c(1, 1, 1, 1, 2),
       bty = "n", cex = .8)
invisible(dev.off())
fig("poids", h = 3.4)
par(mfrow = c(1, 2), mar = c(4, 3, 2, .5))
for (n in names(PTF)) {
  barplot(t(PTF[[n]]$poids), col = COUL[ACTIFS], las = 2, cex.names = .7,
          main = ifelse(n == "principal", "Estimation 2010-2019", "Estimation 2010-2017"),
          cex.main = .9)
}
legend("topright", ACTIFS, fill = COUL[ACTIFS], bty = "n", cex = .7)
invisible(dev.off())

## ---------------------------------------------------------------------------
## 8. Stress test de transition (Vermeulen et al., 2018, DNB)
## ---------------------------------------------------------------------------
## Source : Vermeulen R. et al. (2018), « An energy transition risk stress
## test for the financial system of the Netherlands », DNB Occasional Studies
## 16(7), cité par Monnin (2018, CEP). Chocs de cours d'actions à 1 an par
## industrie (annexe, facteurs de vulnérabilité TVF) et choc de l'indice
## mondial (encadrés 2.1-2.4). Scénarios : politique (prix du carbone
## +100 $/t), technologique (part des renouvelables doublée en 5 ans),
## double (les deux), confiance (+1 pt de primes de risque).
## Correspondance actif -> industrie (hypothèse, à discuter dans le rapport) :
##  XLE  : moyenne de Mining & quarrying (B05-B09) et Coke & refined petroleum (C19)
##  ICLN : Electrical equipment (C27) ; l'étude ne modélise PAS de gain pour
##         les renouvelables, ce choc est donc conservateur pour ICLN
##  XLK  : moyenne de Computer & electronics (C26) et Computer programming (J62-63)
##  XLV  : moyenne de Pharmaceuticals (C21) et Human health (Q86)
##  SPY  : indice actions mondial
chocs <- rbind(
  B   = c(-7, -38, -100, -11), C19 = c(-9, -20, -56, -11),
  C27 = c(-7, -3, -7, -11),    C26 = c(-5, -2, -5, -11),
  J62 = c(-2, -1, -2, -11),    C21 = c(-8, -3, -8, -11),
  Q86 = c(-3, -1, -2, -11),    Indice = c(-5.3, -2.8, -8.0, -11.3))
colnames(chocs) <- c("Politique", "Technologique", "Double", "Confiance")
choc_actif <- rbind(XLE = colMeans(chocs[c("B", "C19"), ]), ICLN = chocs["C27", ],
                    XLK = colMeans(chocs[c("C26", "J62"), ]),
                    XLV = colMeans(chocs[c("C21", "Q86"), ]), SPY = chocs["Indice", ]) / 100
## Impact sur les portefeuilles (poids du découpage principal), comparé à la
## VaR 99 % à 1 an (normale, sqrt-temps) et au pire rendement 252 j observé
## sur l'échantillon d'estimation.
Wst <- rbind(PTF$principal$poids, SPY = c(0, 0, 0, 0))
stress <- t(sapply(rownames(Wst), function(p) {
  imp <- if (p == "SPY") choc_actif["SPY", ] else colSums(Wst[p, ] * choc_actif[ACTIFS, ])
  r <- if (p == "SPY") R[P_EST, BENCH] else as.vector(R[P_EST, ACTIFS] %*% Wst[p, ])
  var1a <- -(mean(r) * A) + sd(r) * sqrt(A) * qnorm(.99)
  w252 <- exp(stats::filter(log(1 + r), rep(1, 252), sides = 1)) - 1
  c(100 * imp, `VaR99 1 an norm.` = 100 * var1a,
    `Pire 252 j (est.)` = 100 * min(w252, na.rm = TRUE))
}))
stress_actifs <- cbind(100 * choc_actif,
  `VaR99 1 an norm.` = sapply(TOUS, function(a)
    100 * (-(mean(R[P_EST, a]) * A) + sd(R[P_EST, a]) * sqrt(A) * qnorm(.99))))
export_tab(as.data.frame(stress_actifs), "stress_actifs",
           "Chocs de transition à 1 an (Vermeulen et al. 2018) et VaR 99\\% à 1 an (\\%)", 1)
export_tab(as.data.frame(stress), "stress_portefeuilles",
           "Stress test de transition des portefeuilles (\\%)", 1)
print(round(stress, 1))

## ---------------------------------------------------------------------------
## 8 bis. Robustesse : benchmark mondial et plancher vert
## ---------------------------------------------------------------------------
## (placé après le bootstrap principal : les tirages aléatoires ci-dessous ne
## modifient aucun résultat des sections précédentes)
##
## a) CAPM contre un indice mondial. ICLN est investi aux deux tiers hors des
##    États-Unis : on réestime son CAPM avec l'ETF ACWI (iShares MSCI ACWI)
##    comme marché, en plus de SPY. ACWI n'est utilisé qu'ici.
capm_acwi <- NULL
if ("ACWI" %in% names(d)) {
  R_acwi <- d$ACWI[-1] / d$ACWI[-nrow(d)] - 1
  XS_acwi <- R_acwi - rf
  capm_acwi <- do.call(rbind, lapply(names(PERIODES)[2:3], function(p) {
    sel <- PERIODES[[p]]
    t(sapply(ACTIFS, function(a) {
      fit <- function(xm) {
        y <- XS[sel, a]; m <- lm(y ~ xm[sel])
        V <- NeweyWest(m, lag = nw_lag(sum(sel)), prewhite = FALSE, adjust = TRUE)
        b <- unname(coef(m)); tt <- b / sqrt(diag(V))
        c(100 * b[1] * A, tt[1], 2 * pt(-abs(tt[1]), m$df.residual), b[2],
          summary(m)$r.squared)
      }
      x1 <- fit(XS[, BENCH]); x2 <- fit(XS_acwi)
      setNames(c(x1, x2), c("Alpha SPY (%)", "t NW SPY", "p NW SPY", "Beta SPY", "R2 SPY",
                            "Alpha ACWI (%)", "t NW ACWI", "p NW ACWI", "Beta ACWI", "R2 ACWI"))
    }))
  }))
  rownames(capm_acwi) <- paste(rep(c("2010-2019", "2020-2025"), each = length(ACTIFS)),
                               rownames(capm_acwi))
  export_tab(as.data.frame(capm_acwi), "capm_acwi",
             "CAPM avec SPY ou ACWI (indice mondial) comme marché", 3)
  print(round(capm_acwi, 3))
}

## b) Sensibilité au plancher vert. Le plancher de 10 % sur ICLN est un choix
##    arbitraire : on refait le portefeuille MinVar climat (XLE exclu) pour des
##    planchers de 0 à 30 %, poids estimés sur 2010-2019, test 2020-2025.
s_est <- P_EST; s_test <- P_TEST
S_est <- cov(R[s_est, ACTIFS]); rft <- rf[s_test]
xs_minvar <- PTF$principal$series[["MinVar"]] - rft
planchers <- seq(0, 0.30, by = 0.05)
plancher <- t(sapply(planchers, function(pl) {
  lb <- setNames(rep(0, 4), ACTIFS); ub <- setNames(rep(1, 4), ACTIFS)
  ub[BRUN] <- 0; lb[VERT] <- pl
  w <- opt_minvar(S_est, lb, ub)
  net <- backtest_ptf(w, s_test)$net
  bt <- boot_dsr(net - rft, xs_minvar)
  c(`Plancher ICLN (%)` = 100 * pl, setNames(100 * w, paste0("w ", ACTIFS, " (%)")),
    Sharpe = sharpe(net - rft), `Vol. ann. (%)` = 100 * sd(net) * sqrt(A),
    `MDD (%)` = 100 * mdd_f(net),
    `Diff. Sharpe vs MinVar` = unname(bt["Diff. Sharpe"]), `p bootstrap` = unname(bt["p bootstrap"]),
    `Choc politique (%)` = 100 * sum(w * choc_actif[ACTIFS, "Politique"]),
    `Choc double (%)` = 100 * sum(w * choc_actif[ACTIFS, "Double"]))
}))
rownames(plancher) <- paste0(100 * planchers, " %")
export_tab(as.data.frame(plancher), "plancher_icln",
           "MinVar climat : sensibilité au plancher sur ICLN (test 2020-2025)", 3)
print(round(plancher, 3))

fig("plancher", h = 2.5)
par(mfrow = c(1, 2), mar = c(3.2, 3.6, 1.6, 0.8), mgp = c(2, .5, 0), cex.axis = .75, cex.lab = .8)
pl <- plancher[, "Plancher ICLN (%)"]
ref <- PTF$principal$perf
plot(pl, plancher[, "Sharpe"], type = "b", pch = 19, col = COUL["ICLN"],
     ylim = range(c(plancher[, "Sharpe"], ref[c("MinVar", "SPY"), "Sharpe"])) + c(-.03, .03),
     xlab = "Plancher sur ICLN (%)", ylab = "Sharpe hors échantillon",
     main = "Sharpe 2020-2025", cex.main = .85)
abline(h = ref["MinVar", "Sharpe"], lty = 2, col = "#2166AC")
abline(h = ref["SPY", "Sharpe"], lty = 3)
legend("bottomleft", c("MinVar climat", "MinVar", "SPY"), col = c(COUL["ICLN"], "#2166AC", "black"),
       lty = c(1, 2, 3), pch = c(19, NA, NA), bty = "n", cex = .7)
plot(pl, plancher[, "Vol. ann. (%)"], type = "b", pch = 19, col = COUL["ICLN"],
     ylim = range(c(plancher[, "Vol. ann. (%)"], ref[c("MinVar", "SPY"), "Vol. ann. (%)"])) + c(-.5, .5),
     xlab = "Plancher sur ICLN (%)", ylab = "Volatilité annualisée (%)",
     main = "Volatilité 2020-2025", cex.main = .85)
abline(h = ref["MinVar", "Vol. ann. (%)"], lty = 2, col = "#2166AC")
abline(h = ref["SPY", "Vol. ann. (%)"], lty = 3)
invisible(dev.off())

## ---------------------------------------------------------------------------
## 9. Sauvegarde de tous les résultats (contrat pour le rapport et le dashboard)
## ---------------------------------------------------------------------------
res <- list(
  meta = list(actifs = ACTIFS, brun = BRUN, vert = VERT, benchmark = BENCH,
              rf = "DGS3MO", alpha_var = ALPHA, fenetre_var = FENETRE,
              cout_bps = COUT_BPS, plancher_vert = PLANCHER_VERT,
              decoupages = DECOUPAGES, rendements = "simples, prix ajustés"),
  R = data.frame(Date = dates, R, check.names = FALSE),
  rf = data.frame(Date = dates, rf = rf),
  split_date = DECOUPAGES$principal$test[1],
  desc = desc, ljungbox = lb, cor = cor_list,
  risque = risque, drawdowns = dd_tab, kupiec = bt, var_figee = var_figee,
  var_glissante = data.frame(Date = dates, VAR_ROLL, check.names = FALSE),
  capm = capm, capm_rupture = rupture,
  betas_glissants = data.frame(Date = dates, BETA_ROLL, check.names = FALSE),
  ratios = ratios, rend_annuel = rend_annuel, sharpe_annuel = sharpe_annuel,
  ff3 = ff3,
  poids = PTF$principal$poids, perf_oos = PTF$principal$series,
  portefeuilles = PTF,
  stress = list(chocs_industries = chocs, chocs_actifs = choc_actif,
                portefeuilles = stress),
  capm_acwi = capm_acwi, plancher_icln = plancher,
  evenements = EVENEMENTS)
saveRDS(res, file.path("output", "resultats.rds"))
writeLines(capture.output(sessionInfo()), file.path("output", "sessionInfo.txt"))

## ---------------------------------------------------------------------------
## 10. Tableaux mis en forme pour le rapport (output/tableaux/t_*.tex)
## ---------------------------------------------------------------------------
## Les tableaux du rapport sont relus depuis les CSV ci-dessus (valeurs à 6
## décimales) et écrits en LaTeX avec une virgule décimale. Aucun calcul
## nouveau ici, seulement de l'affichage (passage en %, ratio ES/VaR).
dir.create(file.path("output", "tableaux"), showWarnings = FALSE)
## asc() retire les caractères non ASCII des noms de colonnes (é, ², ...) : les
## recherches par nom fonctionnent ainsi quel que soit l'encodage de la session
## (UTF-8, latin-1 ou locale C), sans rien changer aux valeurs lues.
asc <- function(s) gsub("[^ -~]", "", s, useBytes = TRUE)
lire <- function(nom) {
  x <- read.csv(file.path("output", paste0(nom, ".csv")), colClasses = "character",
                check.names = FALSE)
  names(x) <- asc(names(x))
  rownames(x) <- x[[1]]; x[-1]
}
num <- function(x, d = 2) {                 # 1234.5 -> 1\,234,50 ; négatif -> $-$
  if (is.character(x) && (x %in% c("", "NA") || is.na(x))) return("--")
  v <- as.numeric(x); if (is.na(v)) return("--")
  s <- sprintf(paste0("%.", d, "f"), abs(v))
  ent <- sub("\\..*$", "", s); dec <- if (grepl("\\.", s)) sub("^[^.]*\\.", "", s) else ""
  ent <- gsub("(\\d)(?=(\\d{3})+$)", "\\1\\\\,", ent, perl = TRUE)
  out <- if (nzchar(dec)) paste0(ent, ",", dec) else ent
  if (v < 0 && as.numeric(s) != 0) paste0("$-$", out) else out
}
pval <- function(x) { v <- as.numeric(x); if (v < 0.001) "<0,001" else num(v, 3) }
etoiles <- function(x) { v <- as.numeric(x)
  if (v < 0.01) "$^{***}$" else if (v < 0.05) "$^{**}$" else if (v < 0.1) "$^{*}$" else "" }
ecrire <- function(nom, lignes) {
  con <- file(file.path("output", "tableaux", nom), open = "wb")   # octets UTF-8 tels quels
  writeLines(c("% Généré par analyse.R (section 10) à partir de output/*.csv", lignes), con,
             useBytes = TRUE)
  close(con)
}
ligne <- function(...) paste0(paste(c(...), collapse = " & "), " \\\\")
TOP <- c("\\toprule"); MID <- "\\midrule"; FIN_T <- c("\\bottomrule", "\\end{tabular}")
pct <- function(x, d = 1) num(100 * as.numeric(x), d)

## Statistiques descriptives
d0 <- lire("tab_desc_2010_2025"); d1 <- lire("tab_desc_2010_2019"); d2 <- lire("tab_desc_2020_2025")
L <- c("\\begin{tabular}{@{}l*{9}{r}@{}}", TOP,
       " & \\multicolumn{3}{c}{\\PerTot} & \\multicolumn{2}{c}{Vol. ann. (\\%)} & & & & \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-6}",
       " & Moy. (\\%) & Géo. (\\%) & Vol. (\\%) & \\PerEst & \\PerTest & Min (\\%) & Asym. & Kurt. & JB \\\\", MID)
for (a in TOUS) { r <- d0[a, ]
  L <- c(L, ligne(a, pct(r[[asc("Moy. ann.")]]), pct(r[[asc("Rend. géo. ann.")]]), pct(r[[asc("Vol. ann.")]]),
                  pct(d1[a, asc("Vol. ann.")]), pct(d2[a, asc("Vol. ann.")]), pct(r[[asc("Min")]]),
                  num(r[[asc("Asym.")]], 2), num(r[[asc("Kurt.")]], 1), num(r[[asc("JB")]], 0))) }
ecrire("t_desc.tex", c(L, FIN_T))

## Mesures de risque
rk <- lire("tab_risque_2010_2025"); ddt <- lire("tab_drawdowns")
L <- c("\\begin{tabular}{@{}l*{9}{r}@{}}", TOP,
       " & \\multicolumn{2}{c}{VaR 95\\,\\%} & \\multicolumn{2}{c}{ES 95\\,\\%} & & \\multicolumn{2}{c}{ES 99\\,\\%} & \\multicolumn{2}{c}{Drawdown max.} \\\\",
       "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){7-8}\\cmidrule(lr){9-10}",
       " & Hist. & Norm. & Hist. & Norm. & ES/VaR & Hist. & Norm. & MDD & Creux \\\\", MID)
for (a in TOUS) { r <- rk[a, ]; cr <- ddt[a, asc("Date du creux")]
  L <- c(L, ligne(a, num(r[[asc("VaR95 hist.")]]), num(r[[asc("VaR95 norm.")]]), num(r[[asc("ES95 hist.")]]),
                  num(r[[asc("ES95 norm.")]]), num(as.numeric(r[[asc("ES95 hist.")]]) / as.numeric(r[[asc("VaR95 hist.")]])),
                  num(r[[asc("ES99 hist.")]]), num(r[[asc("ES99 norm.")]]), num(r[[asc("MDD")]], 1),
                  paste(substr(cr, 9, 10), substr(cr, 6, 7), substr(cr, 1, 4), sep = "/"))) }
ecrire("t_risque.tex", c(L, FIN_T))

## Backtest de la VaR sur la période de test
vf <- lire("tab_var_figee_test"); vg <- lire("tab_kupiec_glissant_2020_2025")
L <- c("\\begin{tabular}{@{}l*{7}{r}@{}}", TOP,
       " & \\multicolumn{3}{c}{VaR figée (estimée sur \\PerEst)} & \\multicolumn{4}{c}{VaR glissante (250 jours)} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-8}",
       " & VaR (\\%) & Taux (\\%) & $p$ Kupiec & Exceptions & Taux (\\%) & $p$ Kupiec & $p$ Christoffersen \\\\", MID)
for (a in TOUS)
  L <- c(L, ligne(a, num(vf[a, asc("VaR hist. est.")]), num(vf[a, asc("Taux (%)")], 1), pval(vf[a, asc("p_POF")]),
                  num(vg[a, asc("Exceptions")], 0), num(vg[a, asc("Taux (%)")], 1), pval(vg[a, asc("p_POF")]),
                  pval(vg[a, asc("p_IND")])))
ecrire("t_var_test.tex", c(L, FIN_T))

## CAPM
c1 <- lire("tab_capm_2010_2019"); c2 <- lire("tab_capm_2020_2025")
L <- c("\\begin{tabular}{@{}l*{8}{r}@{}}", TOP,
       " & \\multicolumn{4}{c}{\\PerEst} & \\multicolumn{4}{c}{\\PerTest} \\\\",
       "\\cmidrule(lr){2-5}\\cmidrule(lr){6-9}",
       " & $\\alpha$ ann. (\\%) & $t_{NW}$ & $\\beta$ & $R^2$ & $\\alpha$ ann. (\\%) & $t_{NW}$ & $\\beta$ & $R^2$ \\\\", MID)
for (a in ACTIFS) { x <- c1[a, ]; y <- c2[a, ]
  L <- c(L, ligne(a, paste0(num(x[[asc("Alpha ann. (%)")]], 1), etoiles(x[[asc("p NW alpha")]])),
                  num(x[[asc("t NW alpha")]]), num(x[[asc("Beta")]]), num(x[[asc("R2")]]),
                  paste0(num(y[[asc("Alpha ann. (%)")]], 1), etoiles(y[[asc("p NW alpha")]])),
                  num(y[[asc("t NW alpha")]]), num(y[[asc("Beta")]]), num(y[[asc("R2")]]))) }
ecrire("t_capm.tex", c(L, FIN_T))

## Fama-French 3 facteurs
L <- c("\\begin{tabular}{@{}ll*{5}{r}@{}}", TOP,
       " & & $\\alpha$ FF3 ann. (\\%) & $b$ (MKT) & $s$ (SMB) & $h$ (HML) & $R^2$ \\\\", MID)
for (k in c("2010_2019", "2020_2025")) {
  t3 <- lire(paste0("tab_ff3_", k)); lib <- if (k == "2010_2019") "\\PerEst" else "\\PerTest"
  for (i in seq_along(ACTIFS)) { a <- ACTIFS[i]; r <- t3[a, ]
    L <- c(L, ligne(if (i == 1) lib else "", a,
                    paste0(num(r[[asc("Alpha FF3 ann. (%)")]], 1), etoiles(r[[asc("p NW alpha")]])),
                    num(r[[asc("b MKT")]]), paste0(num(r[[asc("s SMB")]]), " (", num(r[[asc("t SMB")]], 1), ")"),
                    paste0(num(r[[asc("h HML")]]), " (", num(r[[asc("t HML")]], 1), ")"), num(r[[asc("R2")]]))) }
  if (k == "2010_2019") L <- c(L, "\\addlinespace")
}
ecrire("t_ff3.tex", c(L, FIN_T))

## Ratios de performance
ra <- lire("tab_ratios_2010_2025")
L <- c("\\begin{tabular}{@{}l*{8}{r}@{}}", TOP,
       " & Rend. géo. (\\%) & Vol. (\\%) & Sharpe & Treynor (\\%) & Sortino & Calmar & Sharpe ajusté & IR \\\\", MID)
for (a in TOUS) { r <- ra[a, ]
  L <- c(L, ligne(a, num(r[[asc("Rend. ann. (%)")]], 1), num(r[[asc("Vol. ann. (%)")]], 1), num(r[[asc("Sharpe")]]),
                  num(r[[asc("Treynor (%)")]], 1), num(r[[asc("Sortino")]]), num(r[[asc("Calmar")]]),
                  num(r[[asc("Sharpe ajusté")]]), num(r[[asc("IR")]]))) }
ecrire("t_ratios.tex", c(L, FIN_T))

## Portefeuilles : poids, performance hors échantillon, bootstrap, coûts
for (suff in c("principal", "robustesse")) {
  w <- lire(paste0("tab_poids_", suff))
  L <- c("\\begin{tabular}{@{}l*{4}{r}@{}}", TOP, " & XLE & ICLN & XLK & XLV \\\\", MID)
  for (k in rownames(w)) L <- c(L, ligne(k, sapply(ACTIFS, function(a) num(w[k, a], 1))))
  ecrire(paste0("t_poids_", suff, ".tex"), c(L, FIN_T))

  pf <- lire(paste0("tab_ptf_perf_", suff)); pr <- lire(paste0("tab_ptf_risque_", suff))
  pc <- lire(paste0("tab_ptf_couts_", suff))
  L <- c("\\begin{tabular}{@{}l*{9}{r}@{}}", TOP,
         " & Rend. (\\%) & Vol. (\\%) & Sharpe & Sortino & MDD (\\%) & VaR 95 (\\%) & ES 95 (\\%) & Taux exc. (\\%) & Sharpe éch. \\\\", MID)
  for (k in rownames(pf)) {
    se <- if (k %in% rownames(pc)) num(pc[k, asc("Sharpe dans l'éch.")]) else "--"
    L <- c(L, ligne(k, num(pf[k, asc("Rend. ann. (%)")], 1), num(pf[k, asc("Vol. ann. (%)")], 1),
                    num(pf[k, asc("Sharpe")]), num(pf[k, asc("Sortino")]), num(pf[k, asc("MDD (%)")], 1),
                    num(pr[k, asc("VaR95 hist. (%)")]), num(pr[k, asc("ES95 hist. (%)")]),
                    num(pr[k, asc("Taux (%)")], 1), se)) }
  ecrire(paste0("t_oos_", suff, ".tex"), c(L, FIN_T))

  b <- lire(paste0("tab_ptf_bootstrap_", suff))
  L <- c("\\begin{tabular}{@{}l*{3}{r}@{}}", TOP,
         "Différence de Sharpe & Écart & IC à 95\\,\\% & $p$ \\\\", MID)
  for (k in rownames(b))
    L <- c(L, ligne(sub(" - ", " moins ", k, fixed = TRUE), num(b[k, asc("Diff. Sharpe")], 3),
                    paste0("[", num(b[k, asc("IC 2,5 %")]), " ; ", num(b[k, asc("IC 97,5 %")]), "]"),
                    num(b[k, asc("p bootstrap")], 2)))
  ecrire(paste0("t_bootstrap_", suff, ".tex"), c(L, FIN_T))

  cc <- c("Sharpe dans l'éch.", "0 pb", "10 pb", "25 pb", "50 pb")
  L <- c("\\begin{tabular}{@{}l*{5}{r}@{}}", TOP,
         " & Sharpe dans l'éch. & 0 pb & 10 pb & 25 pb & 50 pb \\\\", MID)
  for (k in rownames(pc)) L <- c(L, ligne(k, sapply(cc, function(j) num(pc[k, asc(j)], 3))))
  ecrire(paste0("t_couts_", suff, ".tex"), c(L, FIN_T))
}

## Stress test
sa <- lire("tab_stress_actifs"); sp <- lire("tab_stress_portefeuilles")
sc <- c("Politique", "Technologique", "Double", "Confiance")
L <- c("\\begin{tabular}{@{}l*{5}{r}@{}}", TOP,
       " & Politique & Technologique & Double & Confiance & VaR 99\\,\\% à 1 an \\\\", MID,
       "\\multicolumn{6}{@{}l}{\\emph{Actifs}} \\\\")
for (a in TOUS) L <- c(L, ligne(a, sapply(sc, function(j) num(sa[a, asc(j)], 1)), num(sa[a, asc("VaR99 1 an norm.")], 1)))
L <- c(L, "\\addlinespace", "\\multicolumn{6}{@{}l}{\\emph{Portefeuilles (poids estimés sur \\PerEst)}} \\\\")
for (k in setdiff(rownames(sp), "SPY"))
  L <- c(L, ligne(k, sapply(sc, function(j) num(sp[k, asc(j)], 1)), num(sp[k, asc("VaR99 1 an norm.")], 1)))
ecrire("t_stress.tex", c(L, FIN_T))

## Annexes : rendements annuels, corrélations, Ljung-Box, rupture, ratios par sous-période
ran <- lire("tab_rendements_annuels")
L <- c("\\begin{tabular}{@{}l*{5}{r}@{}}", TOP, "Année & XLE & ICLN & XLK & XLV & SPY \\\\", MID)
for (k in rownames(ran)) L <- c(L, ligne(k, sapply(TOUS, function(a) num(ran[k, a], 1))))
ecrire("t_rendements_annuels.tex", c(L, FIN_T))

for (k in c("2010_2019", "2020_2025")) {
  cm <- lire(paste0("tab_cor_", k))
  L <- c("\\begin{tabular}{@{}l*{5}{r}@{}}", TOP, " & XLE & ICLN & XLK & XLV & SPY \\\\", MID)
  for (i in seq_along(TOUS))
    L <- c(L, ligne(TOUS[i], sapply(seq_along(TOUS), function(j) if (j <= i) num(cm[TOUS[i], TOUS[j]]) else "")))
  ecrire(paste0("t_cor_", k, ".tex"), c(L, FIN_T))
}

lbt <- lire("tab_ljungbox")
L <- c("\\begin{tabular}{@{}l*{4}{r}@{}}", TOP,
       " & $Q(10)$ sur $R$ & $p$ & $Q(10)$ sur $R^2$ & $p$ \\\\", MID)
for (a in TOUS) L <- c(L, ligne(a, num(lbt[a, 1], 1), pval(lbt[a, 2]),   # Q(10) R, p, Q(10) R², p
                                num(lbt[a, 3], 0), pval(lbt[a, 4])))
ecrire("t_ljungbox.tex", c(L, FIN_T))

ru <- lire("tab_capm_rupture_2020")
L <- c("\\begin{tabular}{@{}l*{4}{r}@{}}", TOP,
       " & $\\Delta\\alpha$ ann. (\\%) & $p_{NW}$ & $\\Delta\\beta$ & $p_{NW}$ \\\\", MID)
for (a in ACTIFS) L <- c(L, ligne(a, num(ru[a, 1], 1), pval(ru[a, 2]), num(ru[a, 3]), pval(ru[a, 4])))
ecrire("t_rupture.tex", c(L, FIN_T))

for (k in c("2010_2019", "2020_2025")) {
  t7 <- lire(paste0("tab_ratios_", k))
  L <- c("\\begin{tabular}{@{}l*{7}{r}@{}}", TOP,
         " & Rend. géo. (\\%) & Vol. (\\%) & Sharpe & Treynor (\\%) & Sortino & Calmar & MDD (\\%) \\\\", MID)
  for (a in TOUS) L <- c(L, ligne(a, num(t7[a, asc("Rend. ann. (%)")], 1), num(t7[a, asc("Vol. ann. (%)")], 1),
                                  num(t7[a, asc("Sharpe")]), num(t7[a, asc("Treynor (%)")], 1), num(t7[a, asc("Sortino")]),
                                  num(t7[a, asc("Calmar")]), num(t7[a, asc("MDD (%)")], 1)))
  ecrire(paste0("t_ratios_", k, ".tex"), c(L, FIN_T))
}
## Robustesse : CAPM contre SPY et contre ACWI
if (file.exists(file.path("output", "tab_capm_acwi.csv"))) {
  ca <- lire("tab_capm_acwi")
  L <- c("\\begin{tabular}{@{}ll*{6}{r}@{}}", TOP,
         " & & \\multicolumn{3}{c}{Marché : SPY} & \\multicolumn{3}{c}{Marché : ACWI} \\\\",
         "\\cmidrule(lr){3-5}\\cmidrule(lr){6-8}",
         " & & $\\alpha$ ann. (\\%) & $\\beta$ & $R^2$ & $\\alpha$ ann. (\\%) & $\\beta$ & $R^2$ \\\\", MID)
  for (per in c("2010-2019", "2020-2025")) {
    lib <- if (per == "2010-2019") "\\PerEst" else "\\PerTest"
    for (i in seq_along(ACTIFS)) { r <- ca[paste(per, ACTIFS[i]), ]
      L <- c(L, ligne(if (i == 1) lib else "", ACTIFS[i],
                      paste0(num(r[[asc("Alpha SPY (%)")]], 1), etoiles(r[[asc("p NW SPY")]])),
                      num(r[[asc("Beta SPY")]]), num(r[[asc("R2 SPY")]]),
                      paste0(num(r[[asc("Alpha ACWI (%)")]], 1), etoiles(r[[asc("p NW ACWI")]])),
                      num(r[[asc("Beta ACWI")]]), num(r[[asc("R2 ACWI")]]))) }
    if (per == "2010-2019") L <- c(L, "\\addlinespace")
  }
  ecrire("t_capm_acwi.tex", c(L, FIN_T))
}

cat("\nTerminé. Résultats dans", normalizePath("output"), "\n")
