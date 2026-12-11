# Scripts for the paper

These R scripts reproduce every number, table and figure reported in the manuscript describing LC50/LD50 Analyzer (also supplied as Additional file 6 of the article). Run them from the repository root, in this order:

```sh
Rscript paper/scripts/01_paper_results.R   # verification, benchmark, case studies, timing -> paper/results, paper/data
Rscript paper/scripts/02_g_ge_1_check.R    # behaviour when fiducial limits do not exist (g >= 1)
Rscript paper/scripts/03_figures.R         # figures -> paper/figures (needs the patchwork package)
Rscript paper/scripts/04_bliss_se.R        # Bliss benchmark with published standard errors
```

Requirements: the packages listed in the main README, plus `ecotox` (1.4.4 was used) and `patchwork`. The real datasets are taken from the `drc` (`selenium`, `deguelin`) and `ecotox` (`lamprey_tox`) packages and from Dobson & Barnett (2018) for the Bliss data; `01_paper_results.R` also writes them to `paper/data/` in the application's import format. Results in the paper were obtained with R 4.3.3, drc 4.0-0, MASS 7.3-60.0.1 and ecotox 1.4.4.

The only change from the scripts supplied with the article is that paths now point to `paper/` inside this repository instead of a sibling folder.
