# Survey calibration weighting (raking) — R sample

> **📄 [View the rendered report →](https://balintneray.github.io/survey-weighting-sample/)** — the full analysis as an annotated HTML report with code, output, tables, and both figures inline (generated from [`report.Rmd`](report.Rmd)). No setup required.

A compact, end-to-end R pipeline that **calibrates a survey sample to a target
population via raking (iterative proportional fitting)**, then produces
**weighted population and subgroup estimates with valid, design-based
uncertainty**. The sample over-represents some groups relative to the
population (as real survey samples do); raking re-weights it so the weighted
margins match the population, and every downstream estimate — descriptives,
a logistic model, predicted probabilities — is computed on that calibrated
design.

## What this demonstrates

- **Sample-to-population calibration (raking).** Five stratifiers calibrated to
  their marginal population totals via `survey::rake()`; convergence checked and
  margin recovery verified (weighted margins reproduce the population margins).
- **QC-by-assertion.** Derived variables and binary input codes are validated
  with `stopifnot()` so a bad recode or out-of-domain code **fails loudly** at
  its source instead of silently biasing results. Sample and population buckets
  are derived through **one shared code path** so labels can't drift.
- **Weighted estimation with correct variance.** Standard errors, CIs, the
  **design effect** (Kish, `1 + CV(w)²`), and the **effective sample size**
  (`(Σw)² / Σw²`) are all design-based, computed on the raked survey object —
  not naive.
- **Communicating uncertainty two ways.** Effects are reported as **log-odds**
  (forest plot, for the technical reader) *and* as **design-weighted predicted
  probabilities** on a 0–1 scale (for the non-technical reader).
- **Light production hygiene.** Reproducible synthetic data (seeded), a guarded
  optional database write-back, and a `sessionInfo()` footer.

## About the data (read first)

The two CSVs in `data/` are **small, fully synthetic, de-identified, illustrative
files**. They reproduce only the *structure* of real large-scale survey work
(column names, value domains, bucket-able attributes) — **never any real
records**; every value is drawn from a random number generator in
`data/generate_synthetic.R`. The variable names (`followers`, `followings`,
`engagement_score_28d`, `account_tenure_days`, …) come from a consumer-technology
survey-methods setting, but the **techniques are domain-general**: raking,
QC-by-assertion, and design-based variance are the everyday machinery of
survey-based program and policy measurement. Treat the domain nouns as
placeholders for whatever covariates an evaluation stratifies on (region,
program site, age band, service tier, …).

## How to run

Requires **R 4.3+** (developed and verified on R 4.5.3) and these packages:

```
dplyr, tidyr, readr, glue, survey, srvyr, broom, ggplot2, forcats, scales, marginaleffects
```

Run **from the repository root** so the relative `data/` paths resolve:

```r
# (optional) regenerate the synthetic CSVs — they are also committed
Rscript data/generate_synthetic.R

# run the full pipeline
Rscript Neray-SyntaxSample-survey_cleaning_weighting_analysis.R
```

It prints raking convergence, the weight diagnostics (design effect, effective
N), the margin-recovery comparison, the weighted descriptives and model, and
writes two plots (`coefficient_forest_plot.png`, `predicted_probability_plot.png`).
**Section 10 (database write-back) is illustrative and skipped by default** — it
runs only if warehouse connection environment variables are set, so the script
completes cleanly against the bundled CSVs.

## File layout

```
.
├── Neray-SyntaxSample-survey_cleaning_weighting_analysis.R   # the full commented pipeline
├── report.Rmd               # annotated R Markdown report (renders the analysis)
├── docs/index.html          # rendered report → GitHub Pages (the link at the top)
├── README.md
└── data/
    ├── generate_synthetic.R        # seeded synthetic-data generator
    ├── survey_anonymized.csv       # synthetic survey responses
    └── population_reference.csv    # synthetic population reference frame
```

## A note for reviewers

The script carries an explicit **methodological note** (in the weighting
section) on the **raking vs. joint post-stratification** decision: why raking is
the right call at this scale (five stratifiers → 162 joint cells; marginal
calibration stays robust and needs only marginal population totals), and the
conditions under which full joint post-stratification is preferable instead
(adequate cell sizes across the full crossing, a complete joint population
frame, and bias operating through interactions rather than marginals). I'd be
glad to talk through that trade-off — and how the same calibration machinery
maps onto evaluation samples — in conversation.
