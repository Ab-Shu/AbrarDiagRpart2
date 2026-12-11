# AbrarDiagRpart2 📊
### Regression diagnostics in R: one package, five functions, numbers *and* plots

![R](https://img.shields.io/badge/R-%3E%3D%203.5-276DC3?logo=r&logoColor=white)
![Version](https://img.shields.io/badge/version-0.1.0-blue)
![License](https://img.shields.io/badge/license-GPL--3-green)
![Tests](https://img.shields.io/badge/tests-testthat-brightgreen)

**AbrarDiagRpart2** is an R package I designed, coded, documented and tested for **STAT4443 Advanced Programming with R** at Sultan Qaboos University (Fall 2025).
It checks whether a linear regression model can be trusted by putting the main diagnostic checks into **one organised and reproducible workflow**. Every function returns the statistics *and* draws the matching plots.

---

## Contents
- [The problem](#the-problem)
- [What the package does](#what-the-package-does)
- [Installation](#installation)
- [Quick start](#quick-start)
- [Example results](#example-results-crop-dataset)
- [The statistics behind it](#the-statistics-behind-it)
- [How the package was built](#how-the-package-was-built)
- [Package structure](#package-structure)
- [Limitations and future work](#limitations-and-future-work)
- [Author](#author)

---

## The problem
A regression model's p-values and confidence intervals are only reliable if its assumptions hold:
- the predictors are not strongly related to each other (no **multicollinearity**),
- the residuals are roughly **normal** with **constant variance**,
- no small group of **unusual points** controls the fitted line.

In base R these checks are spread across many different commands and plots. This package brings them together so the full check can be run step by step, with clear cut-offs and plots.

## What the package does

| Function | Question it answers | Returns |
|---|---|---|
| `adr_corplot()` | How strongly are the variables related? | Pearson or Spearman correlation matrix + heatmap |
| `adr_vif()` | Are the predictors too correlated with each other? | VIF for each predictor, eigenvalues, condition indices + 3 plots |
| `adr_normality()` | Are the residuals normal? | Shapiro–Wilk test, skewness, kurtosis + histogram and Q–Q plot |
| `adr_residuals()` | Is the relationship linear, with constant variance? | 4 diagnostic plots + table of the most extreme observations |
| `adr_influence()` | Do any points have too much effect on the model? | Table of standardised residuals, leverage and Cook's distance, with TRUE/FALSE flags |

All functions check their inputs and stop with a clear error message if, for example, a non-numeric column or a non-`lm` object is given.

## Installation

```r
# install.packages("remotes")   # only once
remotes::install_github("Ab-Shu/AbrarDiagRpart2")
library(AbrarDiagRpart2)
```

## Quick start

```r
library(AbrarDiagRpart2)
data("crop_data")

# Fit a linear regression model
fit <- lm(rainfall ~ temperature + humidity + ph, data = crop_data)

# 1. Correlation
adr_corplot(crop_data[, c("temperature", "humidity", "ph", "rainfall")])

# 2. Multicollinearity
adr_vif(crop_data[, c("temperature", "humidity", "ph")])

# 3. Normality of residuals
adr_normality(fit)

# 4. Residual plots
adr_residuals(fit)

# 5. Outliers, leverage and influence
adr_influence(fit)
```

## Example results (crop dataset)
The package includes `crop_data`: **2,200 observations** of temperature, humidity, soil pH and rainfall for **22 crop types**.
The model used is `rainfall ~ temperature + humidity + ph`.

| Check | Result | Conclusion |
|---|---|---|
| Correlation | Largest correlation: temperature–humidity, *r* = 0.21 | All relationships are weak |
| Multicollinearity | VIF = 1.04, 1.04, 1.00; largest condition index = 1.23 | No multicollinearity |
| Normality | Shapiro–Wilk *W* = 0.936, *p* < 0.001; skewness = 0.92; excess kurtosis = 0.59 | Residuals are right-skewed with heavier tails |
| Residual plots | No strong pattern in residuals vs fitted or scale–location | No serious non-linearity or unequal variance |
| Influence | 94 possible outliers, 279 high-leverage points, 84 influential points; largest Cook's distance ≈ 0.01 | Some points pass the cut-offs, but none controls the model |

**A note on interpretation:** with 2,200 observations, the Shapiro–Wilk test detects even small departures from normality, so the Q–Q plot was used to judge how serious the problem is. In the same way, the influence cut-offs will always flag some points in a large dataset (about 5% of residuals pass |r| > 2 even when the model is correct), so the size of Cook's distance matters more than the number of flags.

<!-- Optional: add plots. Create a folder called "images", save the plots there, then remove these comment marks.
![Correlation heatmap](images/heatmap.png)
![Residual diagnostics](images/residuals.png)
-->

## The statistics behind it

**Multicollinearity:** each predictor $X_j$ is regressed on all the other predictors:

$$VIF_j = \frac{1}{1-R_j^2}, \qquad CI_k = \sqrt{\frac{\lambda_{\max}}{\lambda_k}}$$

where $\lambda$ are the eigenvalues of the scaled $X^\top X$ matrix.

**Residuals and influence:**

$$r_i = \frac{e_i}{\hat{\sigma}\sqrt{1-h_{ii}}}, \qquad H = X(X^\top X)^{-1}X^\top, \qquad D_i = \frac{r_i^2}{p}\cdot\frac{h_{ii}}{1-h_{ii}}$$

**Cut-offs used:**

| Measure | Flag when | Meaning |
|---|---|---|
| Standardised residual | $\lvert r_i \rvert > 2$ | Possible outlier |
| Leverage | $h_{ii} > 2p/n$ | Unusual predictor values |
| Cook's distance | $D_i > 4/n$ | Potentially influential |

## How the package was built
- **usethis**: created the standard package structure
- **roxygen2**: documentation for every function (help pages with `?adr_vif`)
- **testthat**: unit tests for each function, checking correct output *and* clear errors for wrong input
- **Vignette** (`AbrarDiagRpart2_demo`): a full worked example on the crop dataset
- **devtools**: `document()`, `test()`, `check()`, `build()` and `install()`

**Tools:** R · ggplot2 · reshape2 · devtools · usethis · roxygen2 · testthat · R Markdown

## Package structure
```
AbrarDiagRpart2/
├── R/            # the five diagnostic functions
├── man/          # help files (generated by roxygen2)
├── tests/        # testthat unit tests
├── data/         # crop_data
├── inst/extdata/ # original Crop_Dataset.csv
├── vignettes/    # worked example
├── DESCRIPTION
└── NAMESPACE
```

## Limitations and future work
- Works with linear models (`lm`) only. A next step is to support **generalised linear models** (e.g. logistic regression).
- The cut-offs are common rules of thumb, not strict tests, so flagged points should be investigated, not removed automatically.
- Possible extensions: an automatic summary report, and a formal test for constant variance (e.g. Breusch–Pagan).

## Author
**Abrar Ibrahim Al Shuaili**
Statistics student · Minor in Computer Science · Sultan Qaboos University
🔗 [LinkedIn](https://github.com/Ab-Shu)

Developed for STAT4443 Advanced Programming with R, Sultan Qaboos University, Fall 2025.
