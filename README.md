# Brun, vert et diversifié : risque, performance et allocation face à la transition climatique (2010-2025)

Dossier final de Finance empirique, AMSE, Master 1 Finance, 2026-2027 (enseignant : Antoine Ebeling).
Autrice : Aïssatou GUEYE.

Quatre ETF sectoriels américains (XLE, énergie fossile ; ICLN, énergie propre ; XLK, technologie ;
XLV, santé), benchmark SPY, taux sans risque DGS3MO (FRED), facteurs Fama-French 3. Données
quotidiennes 2010-2025, estimation 2010-2019, test hors échantillon 2020-2025.

Ce dépôt est un **matériel complémentaire**. Le rendu officiel est le fichier `FE_GUEYE.zip`
(donnees.csv, analyse.R, rapport.pdf), dont les trois fichiers se trouvent aussi dans `RENDU/`.

## Reproduire les résultats du rapport

1. Installer R (testé sous R 4.3.3) et les paquets :
   ```r
   install.packages(c("sandwich", "lmtest", "quadprog", "xtable"))
   ```
2. Ouvrir `RENDU/analyse.R` dans RStudio et cliquer sur **Source**
   (ou, en ligne de commande, `Rscript RENDU/analyse.R`).

Le script trouve seul son dossier, lit `donnees.csv`, ne télécharge rien et écrit en une dizaine
de secondes dans `RENDU/output/` :

- `fig_*.pdf` : les figures du rapport ;
- `tab_*.csv` et `tab_*.tex` : tous les tableaux de résultats ;
- `tableaux/t_*.tex` : les tableaux mis en forme tels qu'ils apparaissent dans le rapport ;
- `resultats.rds` : la liste R de tous les résultats (utilisée par le dashboard).

La graine du bootstrap est fixée : les chiffres obtenus sont identiques à ceux de `RENDU/rapport/rapport.pdf`.

## Contenu

| Dossier / fichier | Rôle |
|---|---|
| `RENDU/analyse.R` | code complet et commenté de l'analyse |
| `RENDU/donnees.csv` | données utilisées (prix ajustés, DGS3MO, facteurs FF3) |
| `RENDU/donnees_README.md` | description des colonnes, sources, traitement des valeurs manquantes |
| `RENDU/sources/` | fichiers bruts téléchargés le 16/12/2026 (Yahoo Finance, FRED, Ken French) |
| `RENDU/construire_donnees.py` | reconstruit `donnees.csv` à partir de `sources/` : `python3 construire_donnees.py sources/ donnees.csv` |
| `RENDU/rapport/` | sources LaTeX du rapport et `rapport.pdf` |
| `RENDU/results_summary.md` | résumé des principaux résultats |
| `DASHBOARD/` | dashboard R Shiny de soutenance (voir `DASHBOARD/DEPLOIEMENT.md`) |

## Recompiler le rapport

Après avoir lancé `analyse.R`, depuis `RENDU/rapport/` :

```sh
make tableaux   # recopie output/tableaux et les figures
make            # pdfLaTeX + Biber, produit rapport.pdf
```

## Dashboard

En ligne : https://houriashiny.shinyapps.io/finance-empirique-climat/

En local :

```r
install.packages(c("shiny", "bslib", "ggplot2", "DT", "sandwich", "quadprog"))
setwd("DASHBOARD"); shiny::runApp()
```

## Sources des données

Yahoo Finance (prix de clôture ajustés), FRED, Federal Reserve Bank of St. Louis (DGS3MO),
Kenneth R. French Data Library (facteurs Fama-French). Usage pédagogique.

## Usage de l'IA

L'assistant Claude (Anthropic) a été utilisé pendant ce travail, comme indiqué dans la déclaration
en fin de rapport.
