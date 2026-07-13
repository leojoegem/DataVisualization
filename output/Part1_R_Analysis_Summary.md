# Part 1 — R Analysis Summary

## Method
- Joined feedback measure to customer dimension on `customer_customerNumber`.
- Deduplicated the denormalized feedback view to one row per `customerfeedback_customerfeedbackID` (5,500 feedbacks).
- Aggregated to **customer level** (mean ratings; N = 769: 385 Active, 384 Dormant).
- Fit **binary logistic regression** (`glm`, binomial logit) with Active = 1 / Dormant = 0.
- Compared univariate and multivariate models; ranked by multivariate p-value and odds ratio.

## Most significant category
**Food Quality** (only significant predictor in the multivariate model).

## Odds Ratio
OR = **128.76**, 95% CI **[10.70, 1548.79]**, p = **.00013**.

Each one-point increase in Food Quality is associated with ~129× higher odds of Active status, holding Service Quality, Price-to-Value, and Ambiance constant.

## Supporting diagnostics
- Univariate: all four categories significant (ratings highly correlated).
- VIF ≈ 14–28 (severe multicollinearity) → wide CI; Food Quality still uniquely significant.
- Mean Food Quality: Active 3.72 vs Dormant 2.14.
