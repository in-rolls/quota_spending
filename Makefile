.PHONY: paper check

paper:
	cd ms && TEXINPUTS=..: latexmk -xelatex -interaction=nonstopmode -halt-on-error ms.tex

check: paper
