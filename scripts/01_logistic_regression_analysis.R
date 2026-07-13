#!/usr/bin/env Rscript
# Part 1 — Siwaka Dishes: most significant feedback category vs customer status
# Binary logistic regression with odds ratios (customer-level analysis)

dir.create("output", showWarnings = FALSE)
dir.create("output/figures", showWarnings = FALSE)
dir.create("powerbi", showWarnings = FALSE)

feedback_raw <- read.csv(
  "data/siwaka_dishes_view_customerfeedback_data.csv",
  stringsAsFactors = FALSE
)
customer <- read.csv(
  "data/siwaka_dishes_customer.csv",
  stringsAsFactors = FALSE
)

# Deduplicate denormalized order-line view to one row per feedback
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

status_dim <- unique(customer[, c(
  "customer_customerNumber", "customer_status", "customer_statusText"
)])
names(status_dim) <- c("customer_customerNumber", "dim_status", "customer_statusText")

analysis <- merge(feedback, status_dim, by = "customer_customerNumber", all.x = TRUE)
analysis$customer_status <- ifelse(
  !is.na(analysis$dim_status), analysis$dim_status, analysis$customer_status
)
analysis$customer_statusText <- ifelse(
  is.na(analysis$customer_statusText),
  ifelse(analysis$customer_status == 1, "Active", "Dormant"),
  analysis$customer_statusText
)
analysis$active <- as.integer(analysis$customer_status == 1)

rating_cols <- c(
  "customerfeedback_foodquality",
  "customerfeedback_servicequality",
  "customerfeedback_pricetovalue",
  "customerfeedback_ambiance"
)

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

label_map <- c(
  customerfeedback_foodquality = "Food Quality",
  customerfeedback_servicequality = "Service Quality",
  customerfeedback_pricetovalue = "Price-to-Value",
  customerfeedback_ambiance = "Ambiance"
)

# Univariate models
uni_rows <- list()
for (col in rating_cols) {
  m <- glm(as.formula(paste("active ~", col)), data = customer_level, family = binomial)
  coef_row <- summary(m)$coefficients[2, ]
  ci <- exp(confint.default(m)[2, ])
  uni_rows[[col]] <- data.frame(
    Predictor = unname(label_map[col]),
    Term = col,
    Coefficient = unname(coef(m)[2]),
    OddsRatio = unname(exp(coef(m)[2])),
    CI_Low = unname(ci[1]),
    CI_High = unname(ci[2]),
    StdError = unname(coef_row["Std. Error"]),
    Z = unname(coef_row["z value"]),
    PValue = unname(coef_row["Pr(>|z|)"]),
    AIC = AIC(m),
    stringsAsFactors = FALSE
  )
}
uni <- do.call(rbind, uni_rows)
rownames(uni) <- NULL
uni <- uni[order(uni$PValue), ]

# Multivariate model
multi <- glm(
  active ~ customerfeedback_foodquality +
    customerfeedback_servicequality +
    customerfeedback_pricetovalue +
    customerfeedback_ambiance,
  data = customer_level,
  family = binomial(link = "logit")
)
multi_sum <- summary(multi)
multi_coef <- as.data.frame(multi_sum$coefficients)
multi_coef$Term <- rownames(multi_coef)
rownames(multi_coef) <- NULL
multi_coef <- multi_coef[multi_coef$Term != "(Intercept)", ]
multi_coef$OddsRatio <- exp(multi_coef$Estimate)
ci_multi <- exp(confint.default(multi)[-1, , drop = FALSE])
multi_coef$CI_Low <- ci_multi[, 1]
multi_coef$CI_High <- ci_multi[, 2]
multi_coef$Predictor <- unname(label_map[multi_coef$Term])
multi_coef <- multi_coef[order(multi_coef[["Pr(>|z|)"]]), ]

# VIF (manual)
vif_vals <- sapply(rating_cols, function(p) {
  others <- setdiff(rating_cols, p)
  r2 <- summary(lm(as.formula(paste(p, "~", paste(others, collapse = "+"))),
                   data = customer_level))$r.squared
  1 / (1 - r2)
})

best <- multi_coef[1, ]
best_label <- best$Predictor
best_term <- best$Term
best_or <- best$OddsRatio
best_p <- best[["Pr(>|z|)"]]
best_ci_low <- best$CI_Low
best_ci_high <- best$CI_High

# Crosstab of leading KPI vs status
xt <- with(
  customer_level,
  table(Rating = round(get(best_term)), Status = customer_statusText)
)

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

# ---- Figures ----
png("output/figures/odds_ratios.png", width = 900, height = 560, res = 120)
opar <- par(mar = c(5, 10, 4, 2))
or_plot <- multi_coef[order(multi_coef$OddsRatio), ]
bp <- barplot(
  or_plot$OddsRatio,
  names.arg = or_plot$Predictor,
  horiz = TRUE,
  las = 1,
  col = ifelse(or_plot$Term == best_term, "#0B6E4F", "#8AA399"),
  main = "Multivariate Odds Ratios for Active Status",
  xlab = "Odds Ratio (per 1-point rating increase)"
)
abline(v = 1, lty = 2, col = "gray40")
text(or_plot$OddsRatio, bp, labels = sprintf("%.2f", or_plot$OddsRatio), pos = 4, cex = 0.8)
par(opar)
dev.off()

png("output/figures/leading_kpi_by_status.png", width = 900, height = 560, res = 120)
xt_mat <- as.matrix(xt)
barplot(
  t(xt_mat),
  beside = TRUE,
  col = c("#0B6E4F", "#C45C26"),
  legend.text = colnames(xt_mat),
  args.legend = list(x = "topleft", bty = "n"),
  main = paste(best_label, "Rating vs Customer Status"),
  xlab = paste(best_label, "(1 = Poor, 5 = Excellent; empirically validated)"),
  ylab = "Number of Customers"
)
dev.off()

png("output/figures/mean_ratings_by_status.png", width = 900, height = 560, res = 120)
means_mat <- t(as.matrix(means_by_status[, -1]))
colnames(means_mat) <- means_by_status$customer_statusText
rownames(means_mat) <- c("Food Quality", "Service Quality", "Price-to-Value", "Ambiance")
barplot(
  means_mat,
  beside = TRUE,
  col = c("#0B6E4F", "#3D5A80", "#EE6C4D", "#98C1D9"),
  ylim = c(0, 5),
  legend.text = TRUE,
  args.legend = list(x = "topright", bty = "n"),
  main = "Mean Feedback Ratings by Customer Status",
  ylab = "Mean Rating (1 = Poor, 5 = Excellent)"
)
dev.off()

# ---- Power BI exports ----
kpi_col_map <- c(
  customerfeedback_foodquality = "FoodQuality",
  customerfeedback_servicequality = "ServiceQuality",
  customerfeedback_pricetovalue = "PriceToValue",
  customerfeedback_ambiance = "Ambiance"
)
leading_pbi_col <- unname(kpi_col_map[best_term])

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
  "CustomerNumber", "FeedbackID", "OrderNumber", "OrderDate",
  "FoodQuality", "ServiceQuality", "PriceToValue", "Ambiance",
  "Comment", "BranchCode", "BranchCounty", "BranchSubCounty",
  "StatusCode", "CustomerStatus", "IsActive"
)
powerbi_feedback$LeadingKPIScore <- powerbi_feedback[[leading_pbi_col]]
powerbi_feedback$LeadingKPIName <- best_label
powerbi_feedback$LeadingKPILabel <- paste0(
  powerbi_feedback$LeadingKPIScore, " - ",
  c("Poor", "Below Average", "Average", "Good", "Excellent")[
    pmax(1, pmin(5, powerbi_feedback$LeadingKPIScore))
  ]
)
write.csv(powerbi_feedback, "powerbi/FactCustomerFeedback.csv", row.names = FALSE)

powerbi_customer <- customer[, c(
  "customer_customerNumber", "customer_customerName", "customer_customerType",
  "customer_county", "customer_subCounty", "customer_status", "customer_statusText"
)]
names(powerbi_customer) <- c(
  "CustomerNumber", "CustomerName", "CustomerType",
  "County", "SubCounty", "StatusCode", "CustomerStatus"
)
write.csv(powerbi_customer, "powerbi/DimCustomer.csv", row.names = FALSE)

or_table <- data.frame(
  Predictor = multi_coef$Predictor,
  Term = multi_coef$Term,
  Coefficient = round(multi_coef$Estimate, 4),
  OddsRatio = round(multi_coef$OddsRatio, 4),
  CI_Low = round(multi_coef$CI_Low, 4),
  CI_High = round(multi_coef$CI_High, 4),
  PValue = multi_coef[["Pr(>|z|)"]],
  Significant = multi_coef[["Pr(>|z|)"]] < 0.05,
  IsLeadingKPI = multi_coef$Term == best_term,
  stringsAsFactors = FALSE
)
write.csv(or_table, "powerbi/OddsRatioResults.csv", row.names = FALSE)

kpi_by_status <- aggregate(
  LeadingKPIScore ~ CustomerStatus,
  data = powerbi_feedback,
  FUN = function(x) c(mean = mean(x), median = median(x), n = length(x))
)
kpi_flat <- data.frame(
  CustomerStatus = kpi_by_status$CustomerStatus,
  MeanLeadingKPI = round(kpi_by_status$LeadingKPIScore[, "mean"], 3),
  MedianLeadingKPI = kpi_by_status$LeadingKPIScore[, "median"],
  FeedbackCount = kpi_by_status$LeadingKPIScore[, "n"],
  LeadingKPIName = best_label
)
write.csv(kpi_flat, "powerbi/LeadingKPI_ByStatus.csv", row.names = FALSE)

status_summary <- as.data.frame(table(CustomerStatus = powerbi_feedback$CustomerStatus))
names(status_summary)[2] <- "FeedbackCount"
status_summary$Pct <- round(100 * status_summary$FeedbackCount / sum(status_summary$FeedbackCount), 1)
write.csv(status_summary, "powerbi/StatusSummary.csv", row.names = FALSE)

xt_df <- as.data.frame.matrix(xt)
xt_df$Rating <- as.integer(rownames(xt_df))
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
xt_long$LeadingKPIName <- best_label
write.csv(xt_long, "powerbi/LeadingKPI_Status_Crosstab.csv", row.names = FALSE)

# Customer-level for Power BI scatter / detail
cl_export <- customer_level
names(cl_export) <- c(
  "CustomerNumber", "CustomerStatus", "FoodQuality", "ServiceQuality",
  "PriceToValue", "Ambiance", "IsActive"
)
cl_export$LeadingKPIScore <- cl_export[[leading_pbi_col]]
cl_export$LeadingKPIName <- best_label
write.csv(cl_export, "powerbi/CustomerLevelRatings.csv", row.names = FALSE)

write.csv(uni, "output/univariate_results.csv", row.names = FALSE)
write.csv(or_table, "output/multivariate_results.csv", row.names = FALSE)
write.csv(customer_level, "output/customer_level_analysis.csv", row.names = FALSE)

# Save model summary text
sink("output/model_summary.txt")
cat("SIWAKA DISHES — LOGISTIC REGRESSION RESULTS\n")
cat("===========================================\n\n")
cat("Unit of analysis: Customer (N =", nrow(customer_level), ")\n")
cat("Active:", sum(customer_level$active == 1),
    "| Dormant:", sum(customer_level$active == 0), "\n")
cat("Feedback submissions (deduplicated):", nrow(feedback), "\n\n")
cat("NOTE ON SCALE:\n")
cat("Assignment text states 1=Excellent, 5=Poor. Open-ended comments\n")
cat("indicate the opposite coding in the file (1=Poor, 5=Excellent).\n")
cat("All interpretations below use the empirically validated coding.\n\n")
cat("LEADING KPI (most significant multivariate predictor):", best_label, "\n")
cat("Odds Ratio (Active):", round(best_or, 4), "\n")
cat("95% CI: [", round(best_ci_low, 4), ",", round(best_ci_high, 4), "]\n")
cat("p-value:", format.pval(best_p, digits = 4), "\n")
cat("AIC (multivariate):", round(AIC(multi), 2), "\n\n")
cat("VIF:\n")
print(round(vif_vals, 2))
cat("\n--- Univariate ---\n")
print(uni)
cat("\n--- Multivariate ---\n")
print(multi_sum)
cat("\n--- Mean ratings by status ---\n")
print(means_by_status)
sink()

cat("\nLEADING KPI:", best_label, "\n")
cat("OR (Active):", round(best_or, 4),
    "| 95% CI [", round(best_ci_low, 4), ",", round(best_ci_high, 4), "]",
    "| p =", format.pval(best_p, digits = 4), "\n")
cat("Exports ready in output/ and powerbi/\n")
