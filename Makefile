.PHONY: paper check test

paper:
	cd ms && TEXINPUTS=..: latexmk -xelatex -interaction=nonstopmode -halt-on-error ms.tex

test:
	Rscript tests/check_replication.R

check: test paper
