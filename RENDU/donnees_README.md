# donnees.csv : contenu, sources et traitement

4 025 lignes, du 31/12/2009 (base du premier rendement) au 31/12/2025, une ligne par jour de cotation du SPY (NYSE).

| Colonne | Contenu | Unité | Source |
|---|---|---|---|
| Date | date de cotation | AAAA-MM-JJ | |
| XLE | Energy Select Sector SPDR (actif « brun ») | prix de clôture ajusté, $ | Yahoo Finance |
| ICLN | iShares Global Clean Energy (actif « vert ») | prix ajusté, $ | Yahoo Finance |
| XLK | Technology Select Sector SPDR | prix ajusté, $ | Yahoo Finance |
| XLV | Health Care Select Sector SPDR | prix ajusté, $ | Yahoo Finance |
| SPY | SPDR S&P 500 (benchmark) | prix ajusté, $ | Yahoo Finance |
| ACWI | iShares MSCI ACWI (benchmark mondial, test de robustesse) | prix ajusté, $ | Yahoo Finance |
| DGS3MO | rendement des T-bills à 3 mois | % annualisé | FRED (St. Louis Fed) |
| MKT_RF, SMB, HML, RF_FF | facteurs Fama-French 3 quotidiens | décimales | Ken French Data Library |

Prix ajustés = clôture corrigée des dividendes et des divisions (XLE et XLK ont été divisés 2 pour 1 le 05/12/2025 ; l'ajustement neutralise ce saut).

## Valeurs manquantes

- **Prix** : aucun prix manquant sur les 6 ETF une fois alignés sur le calendrier du SPY (vérifié par le script, qui s'arrête sinon).
- **DGS3MO** : 30 jours manquants, tous des jours fériés du marché obligataire où la bourse est ouverte (Columbus Day, Veterans Day). Comblés par la dernière valeur publiée (LOCF), ce qui revient à supposer le taux inchangé un jour où il n'est pas coté.
- **Facteurs Fama-French** : aucun jour manquant sur la période. Le script laisse un éventuel NA tel quel et l'exclut de la seule régression FF3.
- Aucune autre transformation (pas de winsorisation, pas de suppression de points extrêmes : les jours de mars 2020 sont réels).

## Reproductibilité

`construire_donnees.py sources/ donnees.csv` reconstruit le fichier depuis les fichiers bruts téléchargés le 16/12/2026 (ACWI le 18/12/2026) et conservés dans `sources/` (JSON Yahoo, `DGS3MO.csv`, `ff.zip`). `analyse.R` ne lit que `donnees.csv`.
