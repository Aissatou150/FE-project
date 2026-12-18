"""Construit donnees.csv à partir des fichiers bruts du dossier sources/.

Sources (téléchargées une fois, conservées dans sources/) :
  - prix ajustés des ETF (dont ACWI, iShares MSCI ACWI, ajouté le 18/12/2026) : Yahoo Finance, API chart v8 (un JSON par ticker,
    champ indicators.adjclose = clôture ajustée des dividendes et divisions) ;
  - DGS3MO.csv : FRED, taux des T-bills à 3 mois (% annualisé) ;
  - ff.zip : Ken French, F-F_Research_Data_Factors_daily (en %).

Traitement des valeurs manquantes :
  1. le calendrier est celui des jours de cotation du SPY ; les autres ETF
     sont alignés sur ce calendrier ; un prix manquant serait signalé et,
     s'il est isolé, remplacé par la dernière valeur (rendement nul ce jour) ;
  2. DGS3MO est manquant les jours fériés du marché obligataire (Columbus
     Day, Veterans Day...) où la bourse est ouverte : report de la dernière
     valeur connue (LOCF) ;
  3. facteurs Fama-French : pas de comblement ; jours manquants laissés vides.
Usage : python3 construire_donnees.py sources/ donnees.csv
"""
import csv, io, json, sys, zipfile, datetime as dt
from pathlib import Path

TICKERS = ["XLE", "ICLN", "XLK", "XLV", "SPY", "ACWI"]   # ACWI : benchmark mondial (robustesse)
DEBUT, FIN = "2009-12-31", "2025-12-31"
src, out = Path(sys.argv[1]), Path(sys.argv[2])
journal = []

def lire_prix(t):
    f = src / f"{t}.json"
    if f.exists():
        r = json.loads(f.read_text())["chart"]["result"][0]
        ts, adj = r["timestamp"], r["indicators"]["adjclose"][0]["adjclose"]
        off = r["meta"].get("gmtoffset", 0)
        return {dt.datetime.fromtimestamp(a + off, dt.timezone.utc).date().isoformat(): p
                for a, p in zip(ts, adj)}
    f = src / f"{t}.csv"                      # repli : Date, Adj Close
    rows = list(csv.DictReader(f.open()))
    col = "Adj Close" if "Adj Close" in rows[0] else "Adjusted"
    return {r["Date"][:10]: (float(r[col]) if r[col] not in ("", "null", "NA") else None)
            for r in rows}

prix = {t: lire_prix(t) for t in TICKERS}
cal = sorted(d for d, p in prix["SPY"].items() if p is not None and DEBUT <= d <= FIN)

# DGS3MO
fred = {}
for r in csv.DictReader((src / "DGS3MO.csv").open()):
    v = r["DGS3MO"].strip()
    fred[r["observation_date"]] = float(v) if v not in ("", ".") else None
# Fama-French
z = zipfile.ZipFile(src / "ff.zip")
txt = z.read(z.namelist()[0]).decode("latin-1")
ff = {}
for line in txt.splitlines():
    p = [x.strip() for x in line.split(",")]
    if len(p) == 5 and p[0].isdigit() and len(p[0]) == 8:
        d = f"{p[0][:4]}-{p[0][4:6]}-{p[0][6:]}"
        ff[d] = [float(x) / 100 for x in p[1:]]

lignes, dernier = [], {t: None for t in TICKERS}
der_rf = None
fred_dates = sorted(fred)
n_rf_locf = n_ff_na = 0
for d in cal:
    row = {"Date": d}
    for t in TICKERS:
        p = prix[t].get(d)
        if p is None:
            journal.append(f"{d} {t} : prix manquant, dernière valeur reportée")
            p = dernier[t]
        row[t] = p; dernier[t] = p
    v = fred.get(d)
    if v is None:
        # dernière observation FRED disponible à cette date
        prev = [x for x in fred_dates if x <= d and fred[x] is not None]
        v = fred[prev[-1]]; n_rf_locf += 1
    row["DGS3MO"] = v
    f = ff.get(d)
    if f is None:
        n_ff_na += 1
    row.update(dict(zip(["MKT_RF", "SMB", "HML", "RF_FF"], f if f else [None] * 4)))
    lignes.append(row)

cols = ["Date"] + TICKERS + ["DGS3MO", "MKT_RF", "SMB", "HML", "RF_FF"]
with out.open("w", newline="") as fh:
    w = csv.DictWriter(fh, fieldnames=cols); w.writeheader()
    for r in lignes:
        w.writerow({k: ("" if r[k] is None else (f"{r[k]:.6f}" if k in TICKERS else (f"{r[k]:.6g}" if isinstance(r[k], float) else r[k]))) for k in cols})
print(f"{len(lignes)} jours ({cal[0]} -> {cal[-1]})")
print(f"DGS3MO comblé par LOCF : {n_rf_locf} jours ; facteurs FF manquants : {n_ff_na} jours")
for j in journal: print(j)
