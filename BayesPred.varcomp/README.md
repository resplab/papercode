# BayesPred.varcomp

Code for:

Sadatsafavi M, Gustafson P, Riley RD. *Evaluation of clinical prediction models:
Decomposing performance uncertainty into model development and validation
components.* Submitted to *Statistics in Medicine*.

## Contents

| Folder  | Produces |
|---------|----------|
| `main/` | The case study of the main text (Bayesian ridge logistic regression: Table 2, Figures 1 and 2) and Supplementary Material Section 1 (comparison with nested Monte Carlo sampling) |
| `bart/` | Supplementary Material Section 2 (the same analyses with Bayesian additive regression trees) |

Each folder has two files: `GUSTO.Rmd`, the analysis, and `core.R`, the
functions it uses (the performance metrics and their variance estimators, and
the Monte Carlo variance decomposition of Algorithms 1 and 2).

## Data

GUSTO-I, as the `gusto` dataset of the *predtools* R package (CRAN). Nothing
else needs to be downloaded.

## Requirements

The results were produced with R 4.6.1 and these packages:

- *bayespred*, for the Bayesian ridge logistic regression, at the commit used
  for the paper (`main/GUSTO.Rmd` stops if another version is installed):

  ```r
  remotes::install_github("resplab/bayespred@4ddad95")
  ```

  bayespred fits the model with *mgcv*.
- *predtools*, *pROC*, *knitr* and *rmarkdown*, from CRAN.
- For `bart/` only: *dbarts* and *coda*, from CRAN.

## Running

With the folder as the working directory:

```r
rmarkdown::render("GUSTO.Rmd")
```

Results are saved to `gusto_collector.rds` and figures to `figures/`, both in
the same folder. Both analyses run on 10 cores by default (`N_CORES` near the
top of `GUSTO.Rmd`; 1 runs serially). On 10 cores, `main/` took about one hour
and `bart/` about three hours. For a quick end-to-end test of `bart/`, set the
environment variable `GUSTO_SMOKE=1` first: it runs a toy-size version whose
numbers are not meaningful. Random seeds are fixed in the code.
