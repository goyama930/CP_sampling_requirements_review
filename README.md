# How much recording is enough? Code for the CP sampling paper

This repository reproduces the analyses, figures, tables, and in-text numbers in
the paper and its supplement. The recordings and derived data are not included.

## Files

- `cp_requirements_main.R`: analyses, figures, and tables for the main text.
- `cp_requirements_supplement.R`: supplemental analyses, figures, and tables, and
  `numbers.tex` (every number quoted in the text of the paper and the supplement).
- `expected/`: the `numbers.tex` and table files used for the submitted paper,
  for checking a rerun.

## Requirements

R with tidyverse, patchwork, scales, ggbeeswarm, lme4, and mgcv.

```r
install.packages(c("tidyverse", "patchwork", "scales", "ggbeeswarm", "lme4", "mgcv"))
```

The paper's results were produced with R 4.5.2 and these package versions:
tidyverse 2.0.0, dplyr 1.2.1, tidyr 1.3.2, readr 2.1.5, purrr 1.2.2, stringr 1.6.0,
ggplot2 4.0.3, patchwork 1.3.2, scales 1.4.0, ggbeeswarm 0.7.3, lme4 1.1.38, mgcv 1.9.3.
Each run also writes the full `sessionInfo()` to `PROJECT_ROOT/05_Output/session_info.txt`.

## Setting up

Edit the "Paths" block at the top of `cp_requirements_main.R`:

1. `PROJECT_ROOT` (an empty folder where outputs are written) and the input files:
   the classifier output folder (`alg_output`), `all_phonological_measures.csv`,
   and the three LearningtoTalk score files.
2. `SLEEP_DIRS`: one folder per corpus holding the sleep predictions
   (`*_cds_time.csv`). Each folder is searched recursively, so it can be the
   corpus's top sleep folder.

The script stops and lists any path it cannot find.

If the supplement is run in a new R session, also set `PROJECT_ROOT` at the top
of `cp_requirements_supplement.R`.

The inputs are cached in `PROJECT_ROOT/05_Output/cache/` on the first run.
Delete that folder after changing any path.

## Running

Run the main script, then the supplement, in the same R session:

```r
source("path/to/repo/cp_requirements_main.R")
source("path/to/repo/cp_requirements_supplement.R")
```

The main script prints the number of sleep files found for each corpus and warns
if a corpus has none or if fewer than 90% of recordings have sleep windows (the
paper had 440 of 473). Without sleep windows, the timer results are longer
than reported.

## Outputs

Under `PROJECT_ROOT/05_Output/`:

- `paper/Figures/`, `paper/Tables/`: figures and tables as they appear in the
  paper and supplement.
- `paper/numbers.tex`: in-text numbers.
- `final_checks/`, `main_table/`, `sessions_k/`: intermediate results.
- `cp_main_workspace.RData`: workspace saved by the main script for the supplement.

## Checking a rerun

At the end, the supplement script compares the new `numbers.tex` and table files
with the submitted versions in `expected/` (next to the scripts). It lists any
numbers that differ and any tables that are not identical. Small differences in
resampled values are possible if R or package versions differ from ours.

A few values in `numbers.tex` come from earlier checks (the recording audit
decisions, the sleep classifier check, and the third visit's ages)
and are entered by hand in the `FIXED` block near the end of the supplement
script.
