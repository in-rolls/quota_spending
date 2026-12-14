.PHONY: paper si check

paper:
	cd ms && latexmk -xelatex -interaction=nonstopmode -halt-on-error ms.tex

si:
	cd ms && latexmk -xelatex -interaction=nonstopmode -halt-on-error si.tex

check: paper si
