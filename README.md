# Causal Measurement of Learning Impact in Adaptive Assessment Systems

## Project Summary
This case study is designed for a senior-level measurement and analytics interview. It demonstrates how to evaluate the *causal* impact of an adaptive learning product on student outcomes, rather than relying on naive correlation-based metrics.

The case is intentionally framed to mirror a product measurement problem:

> **Business question:** Does use of an adaptive learning product causally improve student performance, and how should we measure that impact in a way that is rigorous, interpretable, and decision-useful?

## Why this case matters
In many real-world systems, high-performing users are also more likely to engage with a product. That creates **selection bias**. If we compare users who engaged versus users who did not, we may overstate product value.

This project shows how to:
- distinguish correlation from causation,
- quantify bias in naive metrics,
- estimate treatment effects using quasi-experimental methods,
- identify heterogeneous effects across user groups,
- propose a more defensible measurement framework.

## Methods included
1. **Naive comparison**  
   Compares post outcomes between treated and untreated users. This is expected to be biased.

2. **Difference-in-Differences (DID)**  
   Uses pre/post changes to estimate a causal effect under a parallel trends assumption.

3. **Regression Discontinuity Design (RDD)**  
   Uses a treatment threshold to estimate local causal effects near a cutoff.

4. **Treatment effect heterogeneity**  
   Estimates whether lower-ability students benefit more than higher-ability students.

## Measurement framing
A strong measurement framework should answer more than “did scores go up?” It should also ask:
- Are the observed gains causal or confounded?
- Are the gains equitable across groups?
- Are our metrics stable and interpretable?
- Could a metric create biased strategic decisions if used as a scoreboard?

This project proposes using a **bias-adjusted learning gain** metric instead of raw improvement.

## Files
- `scripts/01_simulate_data.R` — Simulates adaptive learning data with selection bias and heterogeneous treatment effects.
- `scripts/02_analysis_case.R` — Runs the full interview case analysis and exports plots/results.



## Example conclusion
- Raw score improvement overstates product impact because more capable students are more likely to adopt the product.
- DID recovers a smaller and more credible average treatment effect.
- RDD supports a local causal effect near the policy threshold.
- The treatment effect is stronger for lower-ability students, suggesting a one-size-fits-all metric may miss important differences.
- A bias-adjusted gain metric is more appropriate for strategic evaluation.

## Tech stack
- R
- tidyverse
- ggplot2
- broom
- modelsummary

## How to run
From the project root:

```r
source("scripts/01_simulate_data.R")
source("scripts/02_analysis_case.R")
```

## What this demonstrates to interviewers
- Statistical rigor in ambiguous product settings
- Ability to move from analysis to measurement strategy
- Judgment about metric validity and bias
- Clear communication across technical and non-technical audiences


## Dashboard
An interactive Shiny dashboard is included in `app.R`.

### Run locally
```r
install.packages(c("shiny", "shinydashboard", "tidyverse", "scales"))
shiny::runApp()
```

### What the dashboard shows
- KPI cards for naive gap, DID estimate, RDD estimate, and mean true effect
- Pre/post trend view for treatment vs. control
- RDD scatter near the threshold
- Heterogeneous treatment effect view
- Adjusted gain distribution
- Executive summary and segment-level tables

## Example outputs included
This repository now includes sample outputs under `results/` so the project is GitHub-ready even before rerunning the scripts.
