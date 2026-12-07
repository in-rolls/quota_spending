# Literature-review note

A standalone note reviewing studies of women's reservations in Indian village government. For each study it covers:
- what the study measures;
- the mechanism it offers;
- its normative claim about quotas;
- what it finds, pooled across studies.

It also has a timeline of how theory and measurement changed.

## Build

```
REVIEW_OCR_DIR=<folder of OCR page texts> Rscript --vanilla review/scripts/run_all.R
```

This regenerates every output in order:
1. quote checks
2. meta-analysis
3. figures
4. tables
5. the coding review page
6. `review/review.pdf`, via latexmk

`REVIEW_OCR_DIR` is needed only so the quote checker can read the two scanned PDFs (Ban & Rao 2008 EDCC; Deininger et al. 2022 JDS).

## Layout

- `review.tex`: the note. It is a critical review, ordered as: the case for quotas, the claims made precise (C1–C5), mechanisms, preferences, evidence, how the literature learns, and an appendix on how the field proceeds.
- `motivated_citations.md`: an expanded essay on motivated citation in this literature.
- `data/`: hand-authored content and analytic choices, as YAML. This covers the claims, the inferential moves, the authorship overlaps, the mechanism recodes, and `analysis_choices.yaml` (reverse-coded outcomes, scope exclusions, consensus codes). Change the analysis here, not in the code.
- Bibliography and inputs: `review.tex` shares `../ms/quota_bib.bib`, adds `review_bib.bib`, and inputs the SI literature tables from `../tabs/`.
- `scripts/`: all analysis, in R.
  - `coding.R`: reads `lit/coding/*.yaml` into tidy tibbles. It also maps the "other" mechanism codes to named types, by hand.
  - `verify_quotes.R`: looks up every coded quote again in the PDFs. Output: `output/quote_checks.csv`.
  - `meta.R`: converts estimates to partial correlations, pools them with `metafor` by family and overall (C1), and runs the alignment test (C2), the excess-significance check, and the preference-gap inputs.
  - `figures.R`: forest plot, preference gaps, design diagnostics, and timeline grid, written to `figs/`.
  - `replication_census.R`: which studies re-test the core estimand.
  - `tables.R`: every table, rendered with kableExtra (booktabs longtables) into `tabs/`.
  - `review_page.R`: `output/coding_review.html`, every coded block with its quote-check result, for the author's review.
  - `run_all.R`: runs everything.
- `talk/`: a talk track for each table and figure.
- `output/`: CSVs of meta inputs, pooled results and quote checks.

Coded data live in `lit/coding/<key>.yaml`, following `lit/coding/BRIEF.md`. The author's own table codes in `lit/studies/*.yaml` are not changed by anything here.

## Choices a reader may dispute

- **Common metric: partial correlation.** We use r = t / sqrt(t^2 + df), with df = the number of independently assigned units where reported, and observations otherwise. The df source for each estimate is in `output/meta_provision_inputs.csv`.
- **One estimate per study and outcome family:** the preferred specification in the latest version.
- **Out of scope for pooling:** Bhalotra & Clots-Figueras (state legislators), Pakhtigian & Pattanayak (a lab game), and Brown et al. (interaction-only estimates).
- **Preference gaps are plotted, not pooled,** because the shares measure different things.
