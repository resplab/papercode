# IMPACT — Main trial (Stage I)

Analysis code for the main results of the **IMPACT** study (IMplementing Predictive
Analytics towards efficient COPD Treatments): a stepped-wedge cluster randomised
clinical trial of a computerised decision support system (CDSS) that combined the
2023 Canadian Thoracic Society COPD pharmacotherapy pathway with ACCEPT 2.0
exacerbation risk prediction, in outpatient respiratory clinics at two teaching
hospitals in Vancouver, Canada.

- Trial registration: [NCT05309356](https://clinicaltrials.gov/study/NCT05309356)
- Protocol: Michaux *et al.*, *Diagnostic and Prognostic Research* (2023)
- Primary outcome: prescription appropriateness — concordance between the
  physician-prescribed and the guideline/ACCEPT-based recommended treatment

## Status

Placeholder. The manuscript reporting these results is in preparation; the analysis
code will be deposited here on publication, and the de-identified participant-level
data, protocol and statistical analysis plan in the Dryad Digital Repository, per
the data sharing plan registered at ClinicalTrials.gov.

## Contents (planned)

| File | Purpose |
| --- | --- |
| `DataGrind.Rmd` | Builds the analysis dataset from the REDCap export; derives the treatment categories and the appropriateness endpoint |
| `Analysis.Rmd` | Primary, secondary, subgroup and sensitivity analyses; all tables and figures |
| `fig_class_river.R` | Composition of the two prescribing panels (Figure 4) |

Analyses were run in R. The ACCEPT 2.0 prediction model is available as the
[`accept`](https://github.com/resplab/accept) package in this organisation.

## Contact

Mohsen Sadatsafavi — Respiratory Evaluation Sciences Program, Faculty of
Pharmaceutical Sciences, University of British Columbia.
