# `make` compile le rapport et produit rapport.pdf
.PHONY: all tableaux clean
# `make tableaux` recopie les tableaux et figures produits par analyse.R (dossier ../output)
OUTPUT ?= ../output

all:
	latexmk -pdf -interaction=nonstopmode main.tex
	cp main.pdf rapport.pdf

tableaux:
	cp $(OUTPUT)/tableaux/t_*.tex tableaux/
	cp $(OUTPUT)/fig_*.pdf figures/

clean:
	latexmk -C
