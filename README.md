# Cardiovascular Disease Risk & Hypertension Management Among U.S. Health Center Patients

Analysis of HRSA's **2022 Health Center Patient Survey (HCPS)** public use file. It estimates cardiovascular disease (CVD) prevalence, finds the factors independently associated with CVD, and looks at where hypertensive patients drop out of care.

## Key findings

- **About 1 in 13 health center patients (7.5%, 95% CI 5.8–9.6%)** report ever being diagnosed with cardiovascular disease. That rises to **about 1 in 6 among patients aged 45–64 (16.5%)**.
- **Hypertension is the strongest modifiable factor.** After adjusting for age, insurance, race/ethnicity, and other conditions, patients with hypertension had **~3× the odds of CVD (aOR 2.95, 95% CI 1.65–5.30)**.
- **Diabetes (aOR 1.78)** and **obesity (aOR 1.75)** were also independently associated with CVD.
- **Insurance type was not significant after adjustment.** The higher raw CVD rate among Medicare patients (18.8%) reflects age.
- **Hypertension care cascade:** 87% of hypertensive adults were prescribed BP medication, 79% are currently taking it, and only **59% regularly check their blood pressure**. The gaps are in adherence and self-monitoring, not in prescribing.

![Forest plot](output/hcps_cvd_forest_plot.png)
![Care cascade](output/hcps_htn_cascade.png)

## Implications for health centers

Hypertension control and diabetes management are the highest-leverage CVD prevention targets. Self-measured blood pressure programs (home cuffs with clinical follow-up) and medication adherence support address the largest gaps in the care cascade.

## Methods

- **Data:** 2022 HCPS Public Use File (n = 4,414 patients, 102 health centers). [HRSA HCPS](https://data.hrsa.gov/topics/health-centers/hcps)
- **Design:** Complex survey analysis in R with `survey`/`srvyr`: PSU = health center (`GranteeID`), strata = `Final_strata`, weight = `analwt`.
- **Cleaning:** "Missing", "Don't know", and "Refusal" are recoded to NA.
- **Model:** Survey-weighted logistic regression (quasibinomial) on adults 18+. Outcome = ever diagnosed with CVD. Covariates: age group, insurance, hypertension, diabetes, smoking, BMI category, race/ethnicity.
- **Subgroup estimates** with fewer than 30 respondents are flagged as unstable.

## Limitations

- **National estimates only.** The PUF has no state identifier.
- **No stroke-specific item.** CVD includes but isn't limited to stroke.
- **Cross-sectional, self-reported data.** Results are associations, not causal effects. Smoking may be underestimated because patients often quit after a diagnosis.
- "Regularly checks BP" has about 15% item non-response.

## How to run

1. Download the R public use file from [data.hrsa.gov](https://data.hrsa.gov/topics/health-centers/hcps) and place `hcps_puf_2022_2025.rds` in `data/`.
2. Run `hcps_cvd_analysis.R` from the project root. Required packages install automatically.
3. Outputs are written to `output/`.

```
├── hcps_cvd_analysis.R
├── README.md
├── data/        # HCPS PUF (not committed)
└── output/      # CSVs and PNGs
```

*Author: Marisol Cabrera*
