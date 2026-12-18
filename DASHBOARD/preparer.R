# =====================================================================
# preparer.R : copie les sorties du rendu dans le dossier du dashboard
# A lancer depuis le dossier DASHBOARD, apres avoir execute analyse.R :
#   Rscript preparer.R
# shinyapps.io n'envoie que le dossier de l'application : donnees.csv et
# resultats.rds doivent donc s'y trouver avant le deploiement.
# =====================================================================

src <- file.path("..", "RENDU")
fichiers <- c(donnees.csv = file.path(src, "donnees.csv"),
              resultats.rds = file.path(src, "output", "resultats.rds"))

for (dest in names(fichiers)) {
  f <- fichiers[[dest]]
  if (file.exists(f)) {
    file.copy(f, dest, overwrite = TRUE)
    message("Copie : ", f, " -> ", dest)
  } else {
    message("Absent : ", f,
      " : executer d'abord analyse.R dans RENDU")
  }
}
