# Dashboard Shiny : lancement et déploiement

Le dashboard est un support de soutenance. Il ne fait pas partie du ZIP de rendu
(qui contient exactement donnees.csv, analyse.R et rapport.pdf).

## Contenu du dossier

- `app.R` : l'application (5 onglets : données, rendements et risque, CAPM et
  performance, portefeuilles hors échantillon, stress test climat).
- `R/calculs.R` : petites fonctions pour les graphiques interactifs.
- `preparer.R` : copie `../RENDU/donnees.csv` et `../RENDU/output/resultats.rds` ici.

Tous les tableaux viennent de `resultats.rds`, produit par `analyse.R` : les chiffres
sont identiques à ceux du rapport (vérifié : stress test et nombre d'exceptions de
la VaR retrouvés à l'identique). Si `analyse.R` change, relancer `analyse.R` puis
`preparer.R`.

## 1. Lancer en local (solution de secours le jour J)

Dans R ou RStudio, depuis le dossier `DASHBOARD` :

```r
install.packages(c("shiny", "bslib", "ggplot2", "DT", "sandwich", "quadprog"))
source("preparer.R")
shiny::runApp()
```

## 2. Publier sur shinyapps.io (gratuit)

1. Créer un compte sur https://www.shinyapps.io.
2. Dans le compte : menu Account, puis Tokens, puis Show, puis Copy to clipboard.
   La commande copiée ressemble à :
   ```r
   rsconnect::setAccountInfo(name = "moncompte", token = "XXXX", secret = "YYYY")
   ```
3. Dans R, depuis le dossier `DASHBOARD` :
   ```r
   install.packages("rsconnect")
   # coller ici la commande setAccountInfo copiée à l'étape 2
   source("preparer.R")
   rsconnect::deployApp(appName = "finance-empirique-climat",
                        appFiles = c("app.R", "R/calculs.R", "donnees.csv", "resultats.rds"))
   ```
4. L'adresse obtenue est de la forme
   `https://moncompte.shinyapps.io/finance-empirique-climat/`.
   Elle peut être citée dans le rapport.

Pour republier après une modification, relancer `source("preparer.R")` puis la même
commande `deployApp`.

## Précautions

- Une application publiée sur l'offre gratuite est publique : le code et les
  données (Yahoo Finance, FRED) deviennent visibles. Mieux vaut publier après le
  rendu ou vérifier que l'enseignant l'accepte.
- L'offre gratuite limite le nombre d'heures d'utilisation par mois et met
  l'application en veille : l'ouvrir une minute avant la soutenance.
- Garder la version locale prête au cas où le réseau de la salle ferait défaut.
