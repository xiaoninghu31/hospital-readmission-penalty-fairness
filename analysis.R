library(tidyverse)
library(caret)
library(glmnet)
library(xgboost)
library(pROC)
library(knitr)
library(kableExtra)
library(ggplot2)
library(gridExtra)

set.seed(22)

cat("\n========== LOADING DATA ==========\n\n")

analysis_data <- read_csv("analysis_ready_CHR2019.csv", show_col_types = FALSE)
xgb_model <- readRDS("model_xgboost.rds")
predictions <- read_csv("test_predictions.csv", show_col_types = FALSE)
model_comparison <- read_csv("model_comparison.csv", show_col_types = FALSE)

cat("\n========== QUESTION 1: FAIRNESS ANALYSIS ==========\n\n")

# Filter data with complete disadvantage scores
fairness_data <- analysis_data |>
  filter(!is.na(disadvantage_score), !is.na(is_penalized))

# Descriptive analysis
penalty_by_disadvantage <- fairness_data |>
  group_by(community_disadvantage) |>
  summarise(
    n_hospitals = n(),
    n_penalized = sum(is_penalized == 1),
    penalty_rate = mean(is_penalized == 1) * 100,
    .groups = "drop"
  ) |>
  arrange(desc(penalty_rate))

print(penalty_by_disadvantage)

# Chi-square test
chi_test <- chisq.test(table(fairness_data$community_disadvantage,
                             fairness_data$is_penalized))

cat(sprintf("\nChi-square test p-value: %.4f\n", chi_test$p.value))

# Calculate disparity
max_rate <- max(penalty_by_disadvantage$penalty_rate)
min_rate <- min(penalty_by_disadvantage$penalty_rate)
disparity <- max_rate - min_rate

cat(sprintf("Penalty rate disparity: %.1f%% (%.1f%% - %.1f%%)\n\n", 
            disparity, max_rate, min_rate))

# Visualization
p_fairness <- ggplot(penalty_by_disadvantage,
                     aes(x = reorder(community_disadvantage, -penalty_rate),
                         y = penalty_rate,
                         fill = community_disadvantage)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.1f%%\n(n=%s)",
                                penalty_rate,
                                format(n_hospitals, big.mark=","))),
            vjust = -0.5, size = 4.5, fontface = "bold") +
  scale_fill_manual(values = c("High Disadvantage" = "#d62728",
                               "Medium Disadvantage" = "#ff7f0e",
                               "Low Disadvantage" = "#2ca02c")) +
  labs(
    title = "Hospital Penalty Rates by Community Disadvantage Level",
    subtitle = "Question 1: Are hospitals in disadvantaged communities penalized disproportionately?",
    x = "Community Disadvantage Level",
    y = "Penalty Rate (%)",
    caption = sprintf("Chi-square test: p = %.4f | Disparity = %.1f%%", 
                      chi_test$p.value, disparity)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray30"),
    legend.position = "none"
  ) +
  ylim(0, max(penalty_by_disadvantage$penalty_rate) * 1.15)

print(p_fairness)
ggsave("Q1_fairness_penalty_rates.png", p_fairness, width = 10, height = 6, dpi = 300)

# Risk-adjusted analysis
fairness_model_data <- fairness_data |>
  select(is_penalized, disadvantage_score, Hospital_overall_rating,
         Emergency_Services) |>
  drop_na()

cat(sprintf("Risk-adjusted model sample: %d hospitals\n\n", nrow(fairness_model_data)))

fairness_model <- glm(
  is_penalized ~ disadvantage_score + Hospital_overall_rating + Emergency_Services,
  data = fairness_model_data,
  family = binomial()
)

print(summary(fairness_model))

# Extract disadvantage effect
disadv_coef <- coef(summary(fairness_model))["disadvantage_score", ]
odds_ratio <- exp(disadv_coef["Estimate"])

cat(sprintf("\nDisadvantage Score Odds Ratio: %.3f\n", odds_ratio))

# Save results
fairness_results <- list(
  penalty_by_disadvantage = penalty_by_disadvantage,
  chi_square_test = chi_test,
  risk_adjusted_model = summary(fairness_model),
  disparity = disparity,
  odds_ratio = odds_ratio
)
saveRDS(fairness_results, "Q1_fairness_results.rds")

cat("✅ Question 1 complete\n")


cat("\n========== QUESTION 2: IMPROVEMENT ANALYSIS ==========\n\n")

# Filter hospitals with FY 2022 baseline data
improvement_data <- analysis_data |>
  filter(!is.na(weighted_ERR_2022), !is.na(is_penalized))

cat(sprintf("Improvement analysis sample: %d hospitals (%.1f%% of full sample)\n\n",
            nrow(improvement_data),
            nrow(improvement_data)/nrow(analysis_data)*100))

# Summary statistics
improvement_summary <- improvement_data |>
  summarise(
    n_hospitals = n(),
    mean_ERR_2022 = mean(weighted_ERR_2022, na.rm = TRUE),
    mean_ERR_2025 = mean(Excess_Readmission_Ratio_Numeric, na.rm = TRUE),
    mean_improvement = mean(improvement_ERR, na.rm = TRUE),
    pct_improved = mean(is_improving, na.rm = TRUE) * 100,
    pct_worsened = mean(!is_improving, na.rm = TRUE) * 100
  )

print(improvement_summary)

cat("\n\nPenalty Status Changes:\n")
penalty_change_table <- table(improvement_data$penalty_status_change)
print(penalty_change_table)
cat("\n")
print(round(prop.table(penalty_change_table) * 100, 1))
cat("\n")

# Visualization
p_improvement <- improvement_data |>
  filter(!is.na(improvement_ERR)) |>
  ggplot(aes(x = improvement_ERR)) +
  geom_histogram(bins = 50, fill = "steelblue", alpha = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
  annotate("text", x = 0.05, y = Inf, label = "Improved →",
           vjust = 2, hjust = 0, color = "darkgreen", size = 5, fontface = "bold") +
  annotate("text", x = -0.05, y = Inf, label = "← Worsened",
           vjust = 2, hjust = 1, color = "darkred", size = 5, fontface = "bold") +
  labs(
    title = "Hospital Performance Change: FY 2022 → FY 2025",
    subtitle = "Question 2: Does historical improvement trend matter?",
    x = "Change in Excess Readmission Ratio (positive = improvement)",
    y = "Number of Hospitals"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray30")
  )

print(p_improvement)
ggsave("Q2_improvement_distribution.png", p_improvement, width = 10, height = 6, dpi = 300)

# Nested model analysis
model_data <- improvement_data |>
  select(is_penalized, Hospital_overall_rating, Emergency_Services,
         weighted_ERR_2022, improvement_ERR) |>
  drop_na()

cat(sprintf("Nested model sample: %d hospitals\n\n", nrow(model_data)))

# Base model without historical performance
base_model <- glm(
  is_penalized ~ Hospital_overall_rating + Emergency_Services,
  data = model_data,
  family = binomial()
)

# Full model with FY 2022 ERR
full_model <- glm(
  is_penalized ~ Hospital_overall_rating + Emergency_Services + weighted_ERR_2022,
  data = model_data,
  family = binomial()
)

# Model comparison
cat("Base Model (without FY 2022 ERR):\n")
cat(sprintf("  AIC: %.1f\n", AIC(base_model)))
cat(sprintf("  Deviance: %.1f\n\n", deviance(base_model)))

cat("Full Model (with FY 2022 ERR):\n")
cat(sprintf("  AIC: %.1f\n", AIC(full_model)))
cat(sprintf("  Deviance: %.1f\n\n", deviance(full_model)))

# Likelihood ratio test
lr_test <- anova(base_model, full_model, test = "Chisq")
cat("Likelihood Ratio Test:\n")
print(lr_test)

# Extract FY 2022 effect
err_2022_coef <- coef(summary(full_model))["weighted_ERR_2022", ]
err_2022_or <- exp(err_2022_coef["Estimate"])

cat(sprintf("\nFY 2022 ERR Odds Ratio: %.3f (p = %.4f)\n", 
            err_2022_or, err_2022_coef["Pr(>|z|)"]))

# Save results
improvement_results <- list(
  improvement_summary = improvement_summary,
  penalty_change_table = penalty_change_table,
  nested_model_test = lr_test,
  full_model_summary = summary(full_model)
)
saveRDS(improvement_results, "Q2_improvement_results.rds")


cat("\n========== QUESTION 3: PRACTICAL APPLICATIONS ==========\n\n")

# --- Application 1: Early Warning System ---

# Find facility ID column
facility_col <- names(analysis_data)[grepl("facility.*id", names(analysis_data), ignore.case = TRUE)]

if(length(facility_col) == 0) {
  facility_col <- "Facility_ID"
}

app1_data <- predictions |>
  mutate(
    risk_level = case_when(
      predicted_prob >= 0.70 ~ "High Risk (≥70%)",
      predicted_prob >= 0.50 ~ "Medium Risk (50-70%)",
      predicted_prob >= 0.30 ~ "Low-Medium Risk (30-50%)",
      TRUE ~ "Low Risk (<30%)"
    ),
    risk_level = factor(risk_level, levels = c("High Risk (≥70%)", 
                                               "Medium Risk (50-70%)",
                                               "Low-Medium Risk (30-50%)",
                                               "Low Risk (<30%)"))
  )

# Merge with hospital info
hospital_info <- analysis_data |>
  rename(Facility_ID = !!sym(facility_col)) |>
  select(Facility_ID, State_Clean, Hospital_overall_rating,
         Hospital_Ownership, disadvantage_score) |>
  filter(!is.na(Facility_ID))

app1_data <- app1_data |>
  left_join(hospital_info, by = "Facility_ID")

# Risk distribution summary
risk_summary <- app1_data |>
  group_by(risk_level) |>
  summarise(
    n_hospitals = n(),
    n_actually_penalized = sum(actual == 1, na.rm = TRUE),
    actual_penalty_rate = mean(actual == 1, na.rm = TRUE) * 100,
    avg_predicted_prob = mean(predicted_prob, na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  arrange(desc(avg_predicted_prob))

print(risk_summary)

# High-risk hospitals
high_risk_hospitals <- app1_data |>
  filter(risk_level == "High Risk (≥70%)") |>
  arrange(desc(predicted_prob)) |>
  select(Facility_ID, predicted_prob, actual, 
         any_of(c("State_Clean", "Hospital_overall_rating", "disadvantage_score"))) |>
  mutate(
    predicted_prob_pct = round(predicted_prob * 100, 1),
    disadvantage_score = if_else(!is.na(disadvantage_score), 
                                 round(disadvantage_score, 2), 
                                 NA_real_)
  ) |>
  relocate(predicted_prob_pct, .after = predicted_prob)

cat(sprintf("\nHigh-risk hospitals identified: %d\n\n", nrow(high_risk_hospitals)))
print(head(high_risk_hospitals, 10))

write_csv(high_risk_hospitals, "Q3_App1_high_risk_hospitals.csv")

# Visualization
p_risk_dist <- ggplot(risk_summary, 
                      aes(x = risk_level, y = n_hospitals, fill = risk_level)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%d hospitals\n%.1f%% actual\npenalty rate",
                                n_hospitals, actual_penalty_rate)),
            vjust = -0.3, size = 3.5, lineheight = 0.9) +
  scale_fill_manual(values = c("High Risk (≥70%)" = "#d62728",
                               "Medium Risk (50-70%)" = "#ff7f0e",
                               "Low-Medium Risk (30-50%)" = "#2ca02c",
                               "Low Risk (<30%)" = "#1f77b4")) +
  labs(
    title = "Early Warning System: Hospital Risk Distribution",
    subtitle = "Application 1: Identify high-risk hospitals 12-15 months in advance",
    x = "Risk Category (Predicted Probability)",
    y = "Number of Hospitals"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray30"),
    legend.position = "none",
    axis.text.x = element_text(angle = 15, hjust = 1, size = 10)
  ) +
  ylim(0, max(risk_summary$n_hospitals) * 1.2)

print(p_risk_dist)
ggsave("Q3_App1_risk_distribution.png", p_risk_dist, width = 10, height = 6, dpi = 300)


# --- Application 2: Feature Importance for Interventions ---
xgb_importance <- xgb.importance(model = xgb_model)

top_features <- xgb_importance |>
  head(15) |>
  mutate(
    Gain = round(Gain, 4),
    Category = case_when(
      grepl("Hospital_overall_rating|Hospital_Ownership|Emergency", Feature) 
      ~ "Hospital Characteristics",
      grepl("sleep|commute|unemployment|poverty|preventable|smoking|obesity|mortality", Feature)
      ~ "Community Health",
      grepl("Hispanic|African|white|Female|race|ethnic", Feature)
      ~ "Demographics",
      TRUE ~ "Other"
    ),
    Actionable = case_when(
      grepl("Hospital_overall_rating|Hospital_Ownership|Emergency", Feature) 
      ~ "Hospital-Modifiable",
      TRUE ~ "Context/Background"
    )
  )

print(top_features |> select(Feature, Gain, Category, Actionable))

# Aggregate by category
feature_categories <- xgb_importance |>
  mutate(
    Category = case_when(
      grepl("Hospital_overall_rating|Hospital_Ownership|Emergency", Feature) 
      ~ "Hospital",
      grepl("sleep|commute|unemployment|poverty|preventable|smoking|obesity|mortality", Feature)
      ~ "Community Health",
      grepl("Hispanic|African|white|Female|race|ethnic", Feature)
      ~ "Demographics",
      TRUE ~ "Other"
    )
  ) |>
  group_by(Category) |>
  summarise(
    n_features = n(),
    total_gain = sum(Gain),
    avg_gain = mean(Gain),
    .groups = "drop"
  ) |>
  arrange(desc(total_gain))

cat("\nFeature Categories Summary:\n")
print(feature_categories)

write_csv(top_features, "Q3_App2_feature_importance.csv")

