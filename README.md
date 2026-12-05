# Global IBD preparedness: final reproducible analysis

This repository contains the R analysis and independent Python verification for the revised multinational IBD preparedness survey. It contains final code and reference definitions, not participant data. The main comparison uses the World Bank FY2025 income classification.

## Reproduce in RStudio

1. Open `IBD_Preparedness.Rproj`.
2. Run `source("install_dependencies.R")` once to install missing R packages.
3. Supply the original Qualtrics survey export as `data_private/raw_survey.csv`, preserving its three header rows. Alternatively set the environment variable `IBD_RAW_CSV` to its location.
4. Run `source("run_all.R")`. This reconstructs the cohort, scores, descriptive tables and country-clustered comparisons, then generates tables, figures and HTML reports.

From a terminal, the equivalent command is `Rscript run_all.R`. Use `Rscript run_analysis.R` for the numerical analysis alone. The pipeline does not call Python or require saved R workspaces. No former analysis directory is required.

## Input and output separation

- `R/`: final analysis and presentation functions.
- `reference/`: structured-country mapping, frozen World Bank FY2025 classification, and map geometry.
- `data_private/`: the locally supplied original survey; excluded from version control.
- `outputs/data/`: locally reconstructed respondent-level data; excluded from version control.
- `outputs/tables/`, `outputs/figures/`, `outputs/html/`: generated review outputs; excluded from the public repository.
- `outputs/validation/`: local audit checks, software versions, input hashes and verification results.
- `python/verify_independent.py`: independent raw-response and inference verification.

The source-export and cohort assertions identify the study dataset and guard against accidental use of a different export. The cohort requires recorded consent, a nonblank initial Q2 demographic response, and a recognised country in the structured country fields. Free-text country fields are not used. This is an operational inclusion rule, not a claim that all included respondents completed every question. Numerical analyses use their stated item-specific denominators.

## Preparedness score

The score uses 81 specified items in ten domains: clinical comfort (5), diagnostics (9), care delay (4), named therapies (20), reimbursement difficulty (1), surgery (5), training (10), guideline applicability (7), policy infrastructure (12), and sociocultural barriers (8).

All item contributions have a 0–2 range. Q37 Yes = 2, No = 0, and Not sure = missing. Q14 Not sure and Q22 Not relevant in my region are missing. No/limited/moderate/full access contributes 0, 2/3, 4/3 and 2 respectively. Q17 ALL are available, Other and Don't know are not score items; their original responses are retained locally. Other original response mappings are explicit in `R/02_scoring.R` and the generated scoring dictionary.

- **Main:** mean of available scored items; at least one valid item.
- **Supplement A:** mean of available domain means; each contributing domain has equal weight.
- **Supplement B:** equal-domain mean requiring at least seven of ten computable domains. A domain is computable with at least one valid item.
- **Supplement C:** item-weighted mean requiring at least 41 of 81 valid items.

No within-domain 50% or 80% completion rule is applied. The pooled median split is a supplementary descriptive presentation; values at or above the median are grouped together. It is not a validated clinical threshold. Unknown responses are not interpreted as absent resources; score-availability counts and item mixes are reported.

Q37 descriptive reporting retains Not sure as a visible response category. Supplementary Table S12 (`policy_response_denominators.csv`) reports Yes, No and Not sure among all answered responses, the separate blank count, and conditional Yes/No percentages among known responses. Supplementary Figure S8 uses the all-answered denominator. The existing Q37 response table retains conditional Yes/No percentages and explicitly identifies that denominator. These descriptive presentations do not change score coding or add hypothesis tests.

## Inference

Respondents contribute equally; no sampling or population weights are introduced. Countries define clusters. Income contrasts use linear models with CR2 variance adjustment and Satterthwaite degrees of freedom. Binary contrasts are percentage-point differences. The efficient closed-form calculation for this unadjusted nested-country design is verified against the official `clubSandwich` implementation. Overall income-group comparisons use its approximate Hotelling T-squared (HTZ) test. Where support or the covariance matrix is insufficient, the test is reported as not estimable rather than forced.

Each outcome reports contributing respondent and country counts. Pointwise 95% intervals are not truncated to outcome bounds. Very low effective degrees of freedom remain a limitation even after correction. Benjamini–Hochberg adjustment is applied within questionnaire families separately by analysis cohort; full-access and full-or-moderate-access endpoints have separate families. Omnibus tests have separate families. Score contrasts are adjusted within each score/cohort specification. Demographic Pearson/Welch comparisons are explicitly descriptive and not country-cluster adjusted.

GI/IBD-physician sensitivity analyses include general gastroenterologists and physicians with specific IBD training. Internal consistency uses raw Cronbach alpha on listwise-complete observations for each stated item set. Alpha does not validate a multidomain preparedness composite.

## Independent Python check

Install `python/requirements.txt`, then run `python python/verify_independent.py` after `run_all.R` has generated the tables and figures. Python independently reconstructs the cohort, item scoring, domains, coverage rules, categorical counts, binary outcomes and CR2 pairwise inference from the original export and reference definitions. It also verifies the policy companion table and three-category figure data, including both denominators and blank counts. It compares results with R output, writes machine-readable pass/fail records and exits with an error on a mismatch. It does not independently reproduce the multivariate HTZ implementation; that test uses `clubSandwich` directly.

The verification uses NumPy and pandas. Its Student-t probabilities and quantiles use an incomplete-beta implementation with known-quantile checks, avoiding a SciPy dependency.

## Reference inputs

World Bank FY2025 corresponds to 1 July 2024 through 30 June 2025. The frozen FY25 column was extracted from the World Bank historical classification workbook, Country Analytical History sheet: https://datacatalogfiles.worldbank.org/ddh-published/0037712/DR0090754/OGHIST.xlsx . The input reference is versioned instead of silently replacing classifications with the latest fiscal year. Study country aliases are explicitly reconciled in `R/01_data.R`.

The geographic map uses Natural Earth 1:110m country geometry: https://www.naturalearthdata.com/downloads/110m-cultural-vectors/110m-admin-0-countries/ . Geometry and country boundaries are for visualisation and do not determine survey eligibility.

## Data availability

Participant-level survey data are not published in this repository. Access is subject to the study team's applicable consent, ethics and data-sharing arrangements. The code does not grant permission to redistribute the data.
