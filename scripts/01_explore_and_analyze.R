#!/usr/bin/env Rscript
# Siwaka Dishes: Identify most significant feedback category vs customer status
# Method: Binary logistic regression with odds ratios

suppressPackageStartupMessages({
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    install.packages("jsonlite", repos = "https://cloud.r-project.org")
  }
})

dir.create("output", showWarnings = FALSE)
dir.create("powerbi", showWarnings = FALSE)

feedback_raw <- read.csv(
  "data/siwaka_dishes_view_customerfeedback_data.csv",
  stringsAsFactors = FALSE
)
customer <- read.csv(
  "data/siwaka_dishes_customer.csv",
  stringsAsFactors = FALSE
)

cat("Feedback rows:", nrow(feedback_raw), "\n")
cat("Customer rows:", nrow(customer), "\n")
cat("Unique feedback IDs:", length(unique(feedback_raw$customerfeedback_customerfeedbackID)), "\n")
cat("Unique customers with feedback:", length(unique(feedback_raw$customer_customerNumber)), "\n")

# Deduplicate to one row per feedback submission (view is grain at order line)
feedback <- unique(feedback_raw[, c(
  "customer_customerNumber",
  "customer_customerName",
  "customer_status",
  "customerfeedback_customerfeedbackID",
  "customerorder_orderNumber",
  "customerorder_orderDate",
  "customerfeedback_foodquality",
  "customerfeedback_servicequality",
  "customerfeedback_pricetovalue",
  "customerfeedback_ambiance",
  "customerfeedback_comment",
  "branch_branchCode",
  "branch_county",
  "branch_subCounty"
)])

cat("Deduplicated feedback rows:", nrow(feedback), "\n")
print(table(Status = feedback$customer_status))

# Align status labels from dimension table where available
status_dim <- unique(customer[, c("customer_customerNumber", "customer_status", "customer_statusText")])
names(status_dim) <- c("customer_customerNumber", "dim_status", "customer_statusText")

analysis <- merge(
  feedback,
  status_dim,
  by = "customer_customerNumber",
  all.x = TRUE
)

# Prefer dimension status text; fall back to measure status
analysis$customer_status <- ifelse(
  !is.na(analysis$dim_status),
  analysis$dim_status,
  analysis$customer_status
)
analysis$customer_statusText <- ifelse(
  is.na(analysis$customer_statusText),
  ifelse(analysis$customer_status == 1, "Active", "Dormant"),
  analysis$customer_statusText
)

# Outcome: Active = 1, Dormant = 0 (matches source encoding)
analysis$active <- as.integer(analysis$customer_status == 1)

# Predictors: ratings 1=Excellent ... 5=Poor (higher = worse)
rating_cols <- c(
  "customerfeedback_foodquality",
  "customerfeedback_servicequality",
  "customerfeedback_pricetovalue",
  "customerfeedback_ambiance"
)

# Customer-level aggregation (mean ratings) for customer-status models
customer_level <- aggregate(
  cbind(
    customerfeedback_foodquality,
    customerfeedback_servicequality,
    customerfeedback_pricetovalue,
    customerfeedback_ambiance,
    active
  ) ~ customer_customerNumber + customer_statusText,
  data = analysis,
  FUN = mean
)
customer_level$active <- as.integer(customer_level$active >= 0.5)

cat("\nCustomer-level N:", nrow(customer_level), "\n")
print(table(customer_level$customer_statusText))

# ---------- Univariate logistic regressions ----------
uni_rows <- list()
for (col in rating_cols) {
  fml <- as.formula(paste("active ~", col))
  m <- glm(fml, data = customer_level, family = binomial(link = "logit"))
  s <- summary(m)
  coef_row <- s$coefficients[2, ]
  or <- exp(coef(m)[2])
  ci <- exp(confint.default(m)[2, ])
  uni_rows[[col]] <- data.frame(
    predictor = col,
    estimate = unname(coef(m)[2]),
    odds_ratio = unname(or),
    ci_low = unname(ci[1]),
    ci_high = unname(ci[2]),
    std_error = unname(coef_row["Std. Error"]),
    z_value = unname(coef_row["z value"]),
    p_value = unname(coef_row["Pr(>|z|)"]),
    aic = AIC(m),
    stringsAsFactors = FALSE
  )
}
uni <- do.call(rbind, uni_rows)
rownames(uni) <- NULL
uni <- uni[order(uni$p_value), ]

cat("\n=== Univariate logistic regression (customer-level) ===\n")
print(uni)

# ---------- Multivariate logistic regression ----------
multi <- glm(
  active ~ customerfeedback_foodquality +
    customerfeedback_servicequality +
    customerfeedback_pricetovalue +
    customerfeedback_ambiance,
  data = customer_level,
  family = binomial(link = "logit")
)

multi_sum <- summary(multi)
cat("\n=== Multivariate logistic regression ===\n")
print(multi_sum)

multi_coef <- as.data.frame(multi_sum$coefficients)
multi_coef$term <- rownames(multi_coef)
rownames(multi_coef) <- NULL
multi_coef <- multi_coef[multi_coef$term != "(Intercept)", ]
multi_coef$odds_ratio <- exp(multi_coef$Estimate)
ci_multi <- exp(confint.default(multi)[-1, , drop = FALSE])
multi_coef$ci_low <- ci_multi[, 1]
multi_coef$ci_high <- ci_multi[, 2]
multi_coef <- multi_coef[order(multi_coef[["Pr(>|z|)"]]), ]

cat("\n=== Multivariate odds ratios ===\n")
print(multi_coef[, c("term", "Estimate", "odds_ratio", "ci_low", "ci_high", "Pr(>|z|)")])

# Most significant by multivariate p-value (then |z|)
best_term <- multi_coef$term[1]
best_or <- multi_coef$odds_ratio[1]
best_p <- multi_coef[["Pr(>|z|)"]][1]
best_ci_low <- multi_coef$ci_low[1]
best_ci_high <- multi_coef$ci_high[1]
best_est <- multi_coef$Estimate[1]

label_map <- c(
  customerfeedback_foodquality = "Food Quality",
  customerfeedback_servicequality = "Service Quality",
  customerfeedback_pricetovalue = "Price-to-Value",
  customerfeedback_ambiance = "Ambiance"
)
best_label <- unname(label_map[best_term])

# Also report feedback-level model as sensitivity check
fb_level <- analysis
fb_level$active <- as.integer(fb_level$customer_status == 1)
multi_fb <- glm(
  active ~ customerfeedback_foodquality +
    customerfeedback_servicequality +
    customerfeedback_pricetovalue +
    customerfeedback_ambiance,
  data = fb_level,
  family = binomial(link = "logit")
)
fb_sum <- summary(multi_fb)
fb_coef <- as.data.frame(fb_sum$coefficients)
fb_coef$term <- rownames(fb_coef)
fb_coef <- fb_coef[fb_coef$term != "(Intercept)", ]
fb_coef$odds_ratio <- exp(fb_coef$Estimate)
fb_coef <- fb_coef[order(fb_coef[["Pr(>|z|)"]]), ]

cat("\n=== Sensitivity: feedback-level multivariate ===\n")
print(fb_coef[, c("term", "Estimate", "odds_ratio", "Pr(>|z|)")])

# Crosstab for leading KPI vs status (rounded mean ratings -> bins optional)
leading_col <- best_term
xt <- with(
  customer_level,
  table(
    Rating = round(get(leading_col)),
    Status = customer_statusText
  )
)
cat("\n=== Crosstab (rounded mean", best_label, "vs status) ===\n")
print(xt)
print(prop.table(xt, 1))

# Mean ratings by status
means_by_status <- aggregate(
  cbind(
    customerfeedback_foodquality,
    customerfeedback_servicequality,
    customerfeedback_pricetovalue,
    customerfeedback_ambiance
  ) ~ customer_statusText,
  data = customer_level,
  FUN = mean
)
cat("\n=== Mean ratings by status (1=Excellent, 5=Poor) ===\n")
print(means_by_status)

# ---------- Export Power BI datasets ----------
# Fact: one row per feedback
powerbi_feedback <- analysis[, c(
  "customer_customerNumber",
  "customerfeedback_customerfeedbackID",
  "customerorder_orderNumber",
  "customerorder_orderDate",
  "customerfeedback_foodquality",
  "customerfeedback_servicequality",
  "customerfeedback_pricetovalue",
  "customerfeedback_ambiance",
  "customerfeedback_comment",
  "branch_branchCode",
  "branch_county",
  "branch_subCounty",
  "customer_status",
  "customer_statusText",
  "active"
)]
names(powerbi_feedback) <- c(
  "CustomerNumber",
  "FeedbackID",
  "OrderNumber",
  "OrderDate",
  "FoodQuality",
  "ServiceQuality",
  "PriceToValue",
  "Ambiance",
  "Comment",
  "BranchCode",
  "BranchCounty",
  "BranchSubCounty",
  "StatusCode",
  "CustomerStatus",
  "IsActive"
)

kpi_col_map <- c(
  customerfeedback_foodquality = "FoodQuality",
  customerfeedback_servicequality = "ServiceQuality",
  customerfeedback_pricetovalue = "PriceToValue",
  customerfeedback_ambiance = "Ambiance"
)
leading_pbi_col <- unname(kpi_col_map[best_term])
powerbi_feedback$LeadingKPIScore <- powerbi_feedback[[leading_pbi_col]]
powerbi_feedback$LeadingKPIName <- best_label

# Rating interpretation helper
rating_label <- function(x) {
  ifelse(x == 1, "1 - Excellent",
    ifelse(x == 2, "2 - Good",
      ifelse(x == 3, "3 - Average",
        ifelse(x == 4, "4 - Below Average",
          ifelse(x == 5, "5 - Poor", as.character(x))))))
}
powerbi_feedback$LeadingKPILabel <- rating_label(powerbi_feedback$LeadingKPIScore)

write.csv(powerbi_feedback, "powerbi/FactCustomerFeedback.csv", row.names = FALSE)

powerbi_customer <- customer[, c(
  "customer_customerNumber",
  "customer_customerName",
  "customer_customerType",
  "customer_county",
  "customer_subCounty",
  "customer_status",
  "customer_statusText"
)]
names(powerbi_customer) <- c(
  "CustomerNumber",
  "CustomerName",
  "CustomerType",
  "County",
  "SubCounty",
  "StatusCode",
  "CustomerStatus"
)
write.csv(powerbi_customer, "powerbi/DimCustomer.csv", row.names = FALSE)

# Summary table for visuals / KPI cards
status_summary <- as.data.frame(table(CustomerStatus = powerbi_feedback$CustomerStatus))
names(status_summary)[2] <- "FeedbackCount"
status_summary$Pct <- round(100 * status_summary$FeedbackCount / sum(status_summary$FeedbackCount), 1)

kpi_by_status <- aggregate(
  LeadingKPIScore ~ CustomerStatus,
  data = powerbi_feedback,
  FUN = function(x) c(mean = mean(x), median = median(x), n = length(x))
)
# flatten
kpi_flat <- data.frame(
  CustomerStatus = kpi_by_status$CustomerStatus,
  MeanLeadingKPI = kpi_by_status$LeadingKPIScore[, "mean"],
  MedianLeadingKPI = kpi_by_status$LeadingKPIScore[, "median"],
  N = kpi_by_status$LeadingKPIScore[, "n"]
)

or_table <- data.frame(
  Predictor = unname(label_map[multi_coef$term]),
  Term = multi_coef$term,
  Coefficient = round(multi_coef$Estimate, 4),
  OddsRatio = round(multi_coef$odds_ratio, 4),
  CI_Low = round(multi_coef$ci_low, 4),
  CI_High = round(multi_coef$ci_high, 4),
  PValue = multi_coef[["Pr(>|z|)"]],
  IsLeadingKPI = multi_coef$term == best_term,
  stringsAsFactors = FALSE
)
write.csv(or_table, "powerbi/OddsRatioResults.csv", row.names = FALSE)
write.csv(kpi_flat, "powerbi/LeadingKPI_ByStatus.csv", row.names = FALSE)
write.csv(status_summary, "powerbi/StatusSummary.csv", row.names = FALSE)
write.csv(customer_level, "output/customer_level_analysis.csv", row.names = FALSE)
write.csv(uni, "output/univariate_results.csv", row.names = FALSE)
write.csv(multi_coef, "output/multivariate_results.csv", row.names = FALSE)

# Crosstab export for stacked bar
xt_df <- as.data.frame.matrix(xt)
xt_df$Rating <- rownames(xt_df)
xt_long <- reshape(
  xt_df,
  varying = setdiff(names(xt_df), "Rating"),
  v.names = "Count",
  timevar = "CustomerStatus",
  times = setdiff(names(xt_df), "Rating"),
  direction = "long"
)
rownames(xt_long) <- NULL
xt_long$id <- NULL
write.csv(xt_long, "powerbi/LeadingKPI_Status_Crosstab.csv", row.names = FALSE)

# Academic statement components
or_direction <- if (best_or < 1) {
  sprintf(
    paste0(
      "For each one-point increase on the %s scale (where 1 = Excellent and 5 = Poor), ",
      "the odds of a customer being Active multiply by %.3f (95%% CI [%.3f, %.3f]). ",
      "Because the odds ratio is less than 1, worse %s ratings are associated with lower odds of remaining Active ",
      "(equivalently, higher odds of becoming Dormant)."
    ),
    best_label, best_or, best_ci_low, best_ci_high, tolower(best_label)
  )
} else {
  sprintf(
    paste0(
      "For each one-point increase on the %s scale (where 1 = Excellent and 5 = Poor), ",
      "the odds of a customer being Active multiply by %.3f (95%% CI [%.3f, %.3f]). ",
      "Because the odds ratio is greater than 1, worse %s ratings are associated with higher odds of remaining Active."
    ),
    best_label, best_or, best_ci_low, best_ci_high, tolower(best_label)
  )
}

pct_change <- abs(1 - best_or) * 100
or_business <- if (best_or < 1) {
  sprintf(
    "Interpreted in business terms, a one-point deterioration in %s is associated with an estimated %.1f%% reduction in the odds of Active status, holding the other feedback categories constant.",
    tolower(best_label), pct_change
  )
} else {
  sprintf(
    "Interpreted in business terms, a one-point change in %s is associated with an estimated %.1f%% increase in the odds of Active status, holding the other feedback categories constant.",
    tolower(best_label), pct_change
  )
}

results <- list(
  n_feedback = nrow(powerbi_feedback),
  n_customers = nrow(customer_level),
  n_active = sum(customer_level$active == 1),
  n_dormant = sum(customer_level$active == 0),
  leading_kpi = best_label,
  leading_term = best_term,
  leading_pbi_column = leading_pbi_col,
  odds_ratio = best_or,
  ci_low = best_ci_low,
  ci_high = best_ci_high,
  p_value = best_p,
  coefficient = best_est,
  model_aic = AIC(multi),
  null_aic = AIC(glm(active ~ 1, data = customer_level, family = binomial)),
  multivariate = or_table,
  univariate = uni,
  means_by_status = means_by_status,
  or_interpretation = or_direction,
  or_business = or_business
)

jsonlite::write_json(results, "output/analysis_results.json", auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat("\n========================================\n")
cat("LEADING KPI:", best_label, "\n")
cat("Odds Ratio (Active):", round(best_or, 4), "\n")
cat("95% CI: [", round(best_ci_low, 4), ",", round(best_ci_high, 4), "]\n")
cat("p-value:", format.pval(best_p, digits = 4), "\n")
cat("========================================\n")
cat("\nExports written to output/ and powerbi/\n")
