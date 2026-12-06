<p align="center">
  <img src="images/banner.png" alt="Insurance Risk Modeling in R: claim frequency times claim severity equals pure premium" width="100%">
</p>

## Insurance Risk Modeling in R: Claim Frequency and Claim Severity

A teaching case study on **generalized linear models (GLMs)** for car insurance data:

- **Claim frequency** (how many claims?): Poisson, negative binomial (NB),
  zero-inflated Poisson (ZIP), and zero-inflated negative binomial (ZINB) regression.
- **Claim severity** (how large is a claim?): Gamma regression with a log link.
- **Pure premium** (expected claim cost per policy per year):
  expected frequency × expected severity.

It accompanies a guest lecture in **STAT 245: Advanced Data Analysis** (Calvin University,
Fall 2026). Notation follows the course textbook: Fieberg, *Statistics for Ecologists*,
Chapters 14 (Introduction to GLMs) and 17 (Models for zero-inflated data).

> **All data are simulated.** The script generates a synthetic portfolio of 12,000 policies.
> There is no real customer information, and the results are not market estimates.

## Files

| File | What it does |
|---|---|
| `insurance_case_study.R` | Simulates the data, fits all models, prints the results, saves plots to `figures/` |
| `make_slide_figures.R` | Runs the case study, then draws the figures used in the slides (`figures/fig_*.png`) |
| `images/banner.png` | Header image for this README (charts drawn from the simulated data) |

## How to run

1. Open RStudio, either on Calvin's Posit server (<https://r.stem.calvin.edu>) or on your own computer.
2. Set the working directory to this folder (or open it as an RStudio project).
3. Run:

```r
source("insurance_case_study.R")   # results in the console + plots in figures/
source("make_slide_figures.R")     # optional: also makes the slide figures
```

Missing packages are installed automatically the first time.

**Requirements:** R 4.1 or later (the script uses the native pipe `|>`).
Packages: `MASS`, `pscl`, `dplyr`, `ggplot2`, `tibble`, plus `tidyr` and `scales` for the slide figures.
Tested with R 4.3.3.

## What the script does

| Section | Content |
|---|---|
| 1–2 | Simulate policies (driver age, vehicle age, mileage, territory, prior claims, time insured), claim counts with extra zeros, and Gamma claim amounts |
| 3 | Split **by policy** into a 70% training set and a 30% test set |
| 4 | Fit Poisson, NB, ZIP and ZINB models with an offset `log(exposure)` for time insured; compare AIC and test-set RMSE/MAE |
| 4b | **Test for excess zeros**: simulate the number of zeros under each fitted model (Fieberg, Ch. 17) |
| 5 | Fit a Gamma GLM (log link) to the claim amounts |
| 6 | Pure premium = ZINB frequency × Gamma severity, predicted for **one full year** |
| 7 | Plots, observed vs predicted claim counts, and a check by 10 groups of predicted cost |
| 8 | Worked example for a single policy |

## Main results (seed 2026)

| Frequency model | AIC | Test RMSE | Test MAE |
|---|---|---|---|
| Poisson | 7547.4 | 0.461 | 0.275 |
| Negative binomial | **7440.6** | 0.461 | 0.276 |
| ZIP | 7446.1 | 0.461 | 0.275 |
| ZINB | 7443.6 | 0.461 | 0.276 |

- **Test for excess zeros** (training set, 7,316 zeros among 8,400 policies):
  Poisson p = 0.012 (too few zeros predicted); NB p = 0.46 (consistent with the data).
- **Lesson:** the data were simulated *with* extra zeros, yet the plain negative binomial fits
  just as well. Many zeros do not, by themselves, mean you need a zero-inflated model.
- **Severity (Gamma):** urban claims average about 35% more than rural ones (e^0.302 ≈ 1.35).
- **Worked example** (age 30, 8-year-old car, 15,000 miles, urban, 1 prior claim):
  0.253 claims/year × $2,826 per claim ≈ **$716 per year**.

## Teaching notes

- **Mileage in thousands** (`mileage_k`): in plain miles the coefficient is tiny (≈ 0.00002),
  and `zeroinfl` cannot compute standard errors.
- **One formula for `zeroinfl`**: write the count part and the zero part in a single formula,
  `y ~ count predictors | zero predictors`.
- **Predict for one year**: set `exposure = 1` before predicting the pure premium. Using each
  policy's actual (shorter) time insured understates the premium ($486 vs $719 on average).
- **Check groups, not single policies**: most policies cost $0, so single-policy errors are large.

## References

- Fieberg, J. *Statistics for Ecologists: A Frequentist and Bayesian Treatment of Modern
  Regression Models*, Ch. 14 and 17. <https://statistics4ecologists-v3.netlify.app/>
- Roback, P. & Legler, J. (2021). *Beyond Multiple Linear Regression: Applied Generalized Linear
  Models and Multilevel Models in R*. Chapman & Hall/CRC.
- Lambert, D. (1992). Zero-inflated Poisson regression, with an application to defects in
  manufacturing. *Technometrics*, 34(1), 1–14.
- Warton, D. I. (2005). Many zeros does not mean zero inflation: comparing the goodness-of-fit
  of parametric models to multivariate abundance data. *Environmetrics*, 16(3), 275–289.
- de Jong, P. & Heller, G. Z. (2008). *Generalized Linear Models for Insurance Data*.
  Cambridge University Press.

## Author

Emmanuel Djegou, Ph.D., Department of Mathematics & Statistics, Missouri S&T (emdwmt@mst.edu)
