# Siwaka Dishes — Customer Feedback KPI Analysis

Course assignment: identify the most significant customer feedback category related to Active/Dormant status (R), then report it in Power BI with APA academic statement and odds-ratio interpretation.

## Key finding

**Food Quality** is the leading KPI. In a multivariate logistic regression (N = 769 customers), only Food Quality remained statistically significant:

| Predictor | Odds Ratio (Active) | 95% CI | p-value |
|-----------|---------------------|--------|---------|
| **Food Quality** | **128.76** | **[10.70, 1548.79]** | **.00013** |
| Price-to-Value | 4.03 | [0.71, 22.84] | .115 |
| Service Quality | 1.55 | [0.30, 8.04] | .599 |
| Ambiance | 1.38 | [0.30, 6.32] | .682 |

**Odds ratio interpretation:** Each one-point increase in Food Quality multiplies the odds of Active status by ~129 (holding other ratings constant).

**Scale note:** The brief says 1 = Excellent … 5 = Poor, but comment text shows 1 = Poor … 5 = Excellent. Interpretations use the empirically validated direction.

## Reproduce Part 1 (R)

```bash
Rscript scripts/01_logistic_regression_analysis.R
```

## Deliverables

| Path | Purpose |
|------|---------|
| `scripts/01_logistic_regression_analysis.R` | Full Part 1 analysis |
| `output/model_summary.txt` | Model printout |
| `output/APA_Academic_Statement.txt` | Paste into Power BI text box |
| `output/Siwaka_FoodQuality_KPI_Dashboard.html` | Visual dashboard (Power BI–style) |
| `output/figures/*.png` | Charts from R |
| `powerbi/*.csv` | Star-schema + OR tables for Power BI |
| `POWER_BI_BUILD_GUIDE.md` | Part 2–3 build & publish steps |

## Part 3 (you must do this)

Publish with **your university Office 365** Power BI account, create the dashboard, and submit the share link on the course form. This environment cannot sign in as you.
