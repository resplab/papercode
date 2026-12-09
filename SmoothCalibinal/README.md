# SmoothCalibinal

*Author: Mohsen Sadatsafavi (with assistance from Claude). Date: 2026-12-08.*

Code for:

Sadatsafavi M, Rezaeianzadeh R, Sadatsafavi H. *Simple, general strategies for
correcting the upward bias of calibration summaries of prediction models.*
Submitted to *Diagnostic and Prognostic Research*. Preprint:
[arXiv:2611.33846](https://arxiv.org/abs/2611.33846).

The bias-correction methods themselves are implemented in the *predtools* R
package, as `cal_summary()` ([version 0.0.4](https://github.com/resplab/predtools/tree/v0.0.4)).
This folder holds the code for the simulation studies, the GUSTO-I analyses,
and the figures and tables of the paper.

## Contents

| File (in `analysis/`) | Produces |
|---|---|
| `core.R` | Functions used by all the scripts below: the four bias corrections (local and global plug-in and inversion), the calibration smoothers, simulation helpers, and plotting functions |
| `toyGraph.Rmd` | Figures 1 and 2 (the folding mechanism and the pointwise bias curve) |
| `sim_austin_frozen.R` | The simulation studies (raw and bias-corrected ICI, E50 and E90, for the three smoothers) |
| `sim_austin_boot.R` | The bootstrap versions of the methods (LOESS), run on the same replicates as `sim_austin_frozen.R` |
| `AustinEtAl.Rmd` | Figures 4 and 5, Table 1, and Additional file 1 (Figures S1 to S7), from the simulation results |
| `sim_gusto.Rmd` | The illustrative example (Figure 3) and the empirical evaluation in GUSTO-I (Table 2) |

Results are written to `results/`, figures to `results/figures/` and tables to
`results/tables/`.

## Data

The simulation studies generate their own data. The GUSTO-I data are the
`gusto` dataset of the *predtools* R package (CRAN). Nothing else needs to be
downloaded.

## Requirements

The results were produced with R 4.6.1 and the CRAN packages *predtools*,
*mgcv*, *rms*, *ggplot2*, *knitr* and *rmarkdown* (*splines*, *parallel* and
*tools* come with R).

## Running

With `analysis/` as the working directory, in this order:

```sh
Rscript sim_austin_frozen.R                 # simulation studies
Rscript sim_austin_boot.R                   # bootstrap versions (LOESS, B = 200)
```

then render the documents:

```r
rmarkdown::render("toyGraph.Rmd")
rmarkdown::render("AustinEtAl.Rmd")
rmarkdown::render("sim_gusto.Rmd")
```

`sim_austin_boot.R` reuses the prediction models saved by
`sim_austin_frozen.R`, so it must run second. The simulation scripts run on 16
cores (`NCORES` near the top of each; `sim_gusto.Rmd` uses 8) and save a
checkpoint for every scenario, so an interrupted run resumes where it stopped.
Checkpoints go to `%LOCALAPPDATA%\SmoothCalib` on Windows and to R's temporary
directory elsewhere. For a quick end-to-end test, run
`Rscript sim_austin_frozen.R 16` (16 replicates per scenario) and
`Rscript sim_austin_boot.R 4 10`; their numbers are not meaningful. Random
seeds are fixed in the code.
