# Résultats clés (analyse.R, données au 31/12/2025)

Rendements simples quotidiens sur prix ajustés. rf = DGS3MO de la veille, (1+r)^(1/252)-1. Estimation 2010-2019 (2 516 j), test 2020-2025 (1 508 j). Tous les chiffres viennent de `output/tab_*.csv`.

## 1. Données et choix
- Actifs : XLE (brun), ICLN (vert), XLK, XLV. Benchmark SPY, choisi plutôt qu'ACWI : trois actifs sur quatre sont des secteurs du S&P 500 et les facteurs Fama-French sont américains, donc SPY est le marché cohérent. Limite : ICLN est mondial (env. moitié hors États-Unis), son bêta vis-à-vis de SPY est donc sous-estimé par rapport à un indice mondial.
- 30 jours de DGS3MO comblés par LOCF, aucun prix manquant (`donnees_README.md`).

## 2. Rendements et normalité (2010-2025, `tab_desc_*`)
| | Rend. géo. ann. | Vol. ann. | Asym. | Kurtosis | JB |
|---|---|---|---|---|---|
| XLE | 6,3 % | 27,3 % | -0,42 | 15,9 | 27 894 |
| ICLN | 0,3 % | 27,0 % | -0,15 | 7,6 | 3 594 |
| XLK | 18,8 % | 21,7 % | -0,07 | 13,0 | 16 764 |
| XLV | 12,5 % | 16,2 % | -0,28 | 10,4 | 9 239 |
| SPY | 14,0 % | 17,2 % | -0,33 | 15,1 | 24 580 |

Normalité rejetée partout (p < 0,001), queues épaisses (QQ-plots), autocorrélation forte des R² (Ljung-Box), donc clustering de volatilité. La corrélation XLE-ICLN tombe de 0,64 (2010-19) à 0,43 (2020-25) : le brun et le vert se dissocient pendant la transition (`fig_correlations_glissantes.pdf`).

## 3. Risque
- MDD : XLE 71 %, ICLN 72 %, XLK 34 %, XLV 28 %, SPY 34 %. Le pire épisode d’ICLN va de janvier 2010 à juillet 2012 ; ICLN reste 2 698 jours de bourse sous un pic, XLE 1 938 (pic de juin 2014, creux de mars 2020).
- VaR 95 % historique quotidienne 2010-2025 : XLE 2,57 %, ICLN 2,68 %, SPY 1,65 %. À 99 %, la VaR normale sous-estime la VaR historique (XLE 3,96 % contre 4,46 %) et surtout l'ES (4,54 % contre 6,75 %).
- **VaR figée (estimée 2010-19, appliquée à 2020-25)** : 10,6 % d'exceptions pour XLE, 11,1 % pour XLK, 7,2 % pour ICLN, 7,4 % pour SPY, contre 5 % attendus ; Kupiec rejette (p < 0,001) sauf pour XLV. La VaR calibrée sur le passé n'a pas couvert la période de transition.
- **VaR glissante 250 j** : Kupiec ne rejette pas sur 2020-25 (taux 5,2 à 6,1 %), mais Christoffersen rejette l'indépendance pour XLE (p < 0,001) et SPY (p = 0,003) : les exceptions arrivent en grappes, la VaR réagit avec retard.

## 4. CAPM (Newey-West, `tab_capm_*`)
| | α ann. 2010-19 | p NW | β 2010-19 | α ann. 2020-25 | p NW | β 2020-25 |
|---|---|---|---|---|---|---|
| XLE | -10,3 % | 0,009 | 1,17 | +0,8 % | 0,95 | 1,00 |
| ICLN | -16,8 % | 0,003 | 1,17 | -4,1 % | 0,69 | 0,98 |
| XLK | +2,4 % | 0,22 | 1,06 | +4,3 % | 0,31 | 1,26 |
| XLV | +2,8 % | 0,25 | 0,86 | -1,7 % | 0,71 | 0,69 |

- Tous les bêtas sont positifs et très significatifs. Les deux actifs exposés à la transition (brun ET vert) ont un alpha significativement négatif sur 2010-19 et un R² faible (0,53-0,63) : leur risque est en grande partie idiosyncratique (13 à 16 % par an), non rémunéré par le CAPM.
- Sur 2010-2025, seul l'alpha d'ICLN reste significatif (-11,6 %/an, p = 0,03).
- Rupture 2020 (muette, NW) : les bêtas de XLE (-0,17, p = 0,05) et ICLN (-0,18, p = 0,004) baissent ; les changements d'alpha ne sont pas significatifs. Descriptif, pas causal (Covid, guerre, taux en même temps).

## 5. Performance (`tab_ratios_*`)
2010-2025 : Sharpe XLK 0,84, SPY 0,77, XLV 0,72, XLE 0,31, ICLN 0,09. Sortino et Sharpe ajusté donnent le même classement ; Calmar place XLV (0,44) devant SPY (0,42). Sharpe ajusté (Pézier-White, calculé en quotidien puis annualisé, corrigé le 18/12) à moins de 0,01 du Sharpe brut.
Le classement brun/vert dépend des épisodes : ICLN +142 % en 2020 puis -24 %, -5 %, -20 %, -26 % de 2021 à 2024 (bulle verte, Pástor-Stambaugh-Taylor) ; XLE -33 % en 2020 puis +53 % et +64 % en 2021-22 (choc énergétique). Voir `tab_rendements_annuels`.

## 6. Fama-French 3 (`tab_ff3_*`)
- XLE est un actif « value » : h = 0,59 (t = 13) en 2010-19, 1,07 (t = 20) en 2020-25. L'alpha FF3 de XLE reste négatif sur 2010-19 (-8,2 %, p = 0,02).
- ICLN charge sur SMB (s = 0,42 sur 2010-25, t = 8,7), pas sur HML. Son alpha FF3 reste fortement négatif sur 2010-19 (-15,8 %, p = 0,005) et sur 2010-25 (-10,5 %, p = 0,04).
- Lecture : la sous-performance verte n'est pas un simple effet de style (taille/valeur). À l'inverse, une partie du rebond brun de 2021-22 est un effet « value » (HML très positif ces années-là).

## 7. Portefeuilles hors échantillon (poids figés, rebalancement mensuel, 10 pb)
Poids estimés sur 2010-19 : MinVar = 75 % XLV, 22 % XLK, 3 % XLE ; MaxSR = 52 % XLV, 48 % XLK ; MinVar climat = 73 % XLV, 17 % XLK, 10 % ICLN, 0 % XLE.

| 2020-25, net de coûts | Rend. ann. | Vol. | Sharpe | Sortino | MDD |
|---|---|---|---|---|---|
| EW | 14,2 % | 22,1 % | 0,58 | 0,81 | 39,2 % |
| MinVar | 12,3 % | 18,7 % | 0,57 | 0,81 | 29,4 % |
| MaxSR | 15,6 % | 20,8 % | 0,67 | 0,96 | 29,5 % |
| MinVar climat | 11,5 % | 18,7 % | 0,53 | 0,75 | 29,8 % |
| SPY | 15,0 % | 20,7 % | 0,64 | 0,91 | 33,7 % |

- **Coût de la vertu** : Sharpe MinVar climat - MinVar = -0,036, IC bootstrap 95 % [-0,17 ; 0,08], p = 0,57. Non significatif. Robustesse (2010-17 / 2018-25) : -0,030, p = 0,56. Le coût vient de la part imposée d'ICLN, pas de l'exclusion de XLE (qui ne pesait que 3 %).
- Aucune stratégie ne bat SPY de façon significative (toutes les p > 0,5).
- Forte dégradation hors échantillon : Sharpe MinVar 0,99 dans l'échantillon contre 0,57 en test, MaxSR 1,03 contre 0,67 (erreur d'estimation des moyennes).
- Coûts : rotation 0,4 à 0,7 par an ; à 50 pb, le Sharpe ne baisse que de 0,01 à 0,015. Les coûts ne changent pas les conclusions.
- VaR glissante des portefeuilles : Kupiec ne rejette pour aucun (taux 4,9 à 5,7 %).

## 8. Stress test de transition (Vermeulen et al. 2018, DNB, via Monnin)
Chocs à 1 an : XLE -8 % (politique), -29 % (technologique), **-78 % (double)** ; ICLN -7 % au pire (l'étude ne modélise aucun gain pour le vert, c'est conservateur) ; SPY -8 % (double).
La VaR 99 % à 1 an (normale) de XLE estimée sur 2010-19 vaut 44,7 % : le scénario double choc dépasse de 33 points ce que la VaR juge possible une année sur cent. Pour le portefeuille EW, double choc -23 % ; pour MinVar climat -4,9 % contre -6,6 % pour MinVar et -8 % pour SPY.
Lecture : la VaR historique ne capte pas le risque de transition sur l'actif brun, ce qui illustre l'argument de Monnin (modèles calibrés sur le passé). Correspondance industrie-ETF (moyenne B et C19 pour XLE, C27 pour ICLN...) à présenter comme hypothèse.

## 9. Réponse à la question
1. Être exposé à la transition, dans un sens ou dans l'autre, n'a pas été récompensé sur 2010-2025 : les deux actifs ont des Sharpe faibles et des alphas négatifs, significatifs sur 2010-19, même après Fama-French.
2. Le surcoût d'un portefeuille contraint climat est faible et non significatif (-0,03 à -0,04 de Sharpe), parce que le portefeuille de variance minimale contient déjà très peu de brun.
3. La VaR glissante passe le test de Kupiec mais avec des exceptions en grappes ; la VaR figée échoue nettement sur 2020-25, et le scénario de transition sourcé dépasse largement la VaR à 99 % pour le brun.

## Limites à écrire
Résultats dominés par deux épisodes (bulle verte 2020-21, choc pétrolier 2022) ; un seul ETF par couleur ; ICLN concentré et méthode d'indice changée en 2021 ; ICLN mondial face à un benchmark américain ; rf DGS3MO pour le CAPM mais RF de Ken French pour FF3 (cohérence avec les facteurs) ; chocs DNB calibrés sur l'économie néerlandaise et mappés à la main sur les ETF.
