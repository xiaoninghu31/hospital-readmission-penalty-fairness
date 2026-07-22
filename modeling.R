library(tidyverse)
library(caret)
library(glmnet)
library(randomForest)
library(xgboost)
library(pROC)
library(ROSE)
library(knitr)
library(kableExtra)
library(ggplot2)
library(gridExtra)

set.seed(22)

cat("\n========== LOADING PREPARED DATA ==========\n\n")

analysis_data <- read_csv("analysis_ready_CHR2019.csv", show_col_types = FALSE)
variable_groups <- readRDS("variable_groups.rds")

cat("\n========== FEATURE SELECTION ==========\n\n")

chr_vars_raw <- variable_groups$community_factors

priority_chr_vars <- c(
  "poverty_rate", "uninsured_rate", "median_income", 
  "primary_care_ratio", "premature_death",
  "adult_smoking", "adult_obesity", "physical_inactivity",
  "food_insecurity", "preventable_hosp_stays", "unemployment",
  "income_inequality", "violent_crime", "rural_pct",
  "disadvantage_score"
)

# Remove variables with >50% missing
missing_rates <- analysis_data |>
  summarise(across(everything(), ~mean(is.na(.)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "missing_rate")

vars_to_keep <- missing_rates |>
  filter(missing_rate < 0.50) |>
  pull(variable)

data_filtered <- analysis_data|> select(all_of(vars_to_keep))

# Remove near-zero variance
numeric_vars <- data_filtered|> select(where(is.numeric))|> names()
nzv <- nearZeroVar(data_filtered[numeric_vars], saveMetrics = TRUE)
nzv_vars <- rownames(nzv)[nzv$nzv]

if(length(nzv_vars) > 0) {
  data_filtered <- data_filtered |> select(-any_of(nzv_vars))
}

# Remove highly correlated (r > 0.95), protect priority CHR vars
exclude_from_cor <- c("is_penalized", "Facility_ID", "fipscode", 
                      "penalty_risk_score", "Excess_Readmission_Ratio_Numeric",
                      "State_Clean", "County_Clean")

numeric_predictors <- data_filtered |>
  select(where(is.numeric)) |>
  select(-any_of(exclude_from_cor)) |>
  select(where(~sum(!is.na(.)) > 0))

if(ncol(numeric_predictors) > 1) {
  cor_matrix <- cor(numeric_predictors, use = "pairwise.complete.obs")
  high_cor <- findCorrelation(cor_matrix, cutoff = 0.95, names = TRUE)
  
  # Protect priority CHR variables
  chr_in_highcor <- intersect(high_cor, priority_chr_vars)
  if(length(chr_in_highcor) > 0) {
    high_cor <- setdiff(high_cor, chr_in_highcor)
  }
  
  if(length(high_cor) > 0) {
    data_filtered <- data_filtered |> select(-any_of(high_cor))
  }
}

# Exclude identifiers and direct outcomes
exclude_final <- c(
  "Facility_ID", "Facility_Name_hosp", "Facility_Name_read", "Facility_Name",
  "Address_hosp", "Address_read", "Address", "City_hosp", "City_read", 
  "City_Town", "City", "ZIP_Code_hosp", "ZIP_Code_read", "ZIP_Code",
  "Phone_Number_hosp", "Phone_Number_read", "Telephone_Number",
  "fipscode", "County_Clean", "county", "county_clean", "County_Parish",
  "State_Clean", "State", "state", "state_clean",
  "is_penalized", "penalty_risk_score", "Excess_Readmission_Ratio_Numeric",
  "has_readmission_data", "ERR_AMI", "ERR_CABG", "ERR_HF", 
  "ERR_HIP_KNEE", "ERR_PN", "ERR_COPD",
  "Start_Date", "End_Date", "year", "n_conditions"
)

predictor_vars <- data_filtered |>
  select(-any_of(exclude_final))|>
  names()

# Remove high-cardinality character variables
char_vars <- data_filtered |>
  select(all_of(predictor_vars)) |>
  select(where(is.character)) |>
  names()

if(length(char_vars) > 0) {
  high_card_chars <- c()
  for(col in char_vars) {
    if(n_distinct(data_filtered[[col]]) > 50) {
      high_card_chars <- c(high_card_chars, col)
    }
  }
  if(length(high_card_chars) > 0) {
    predictor_vars <- setdiff(predictor_vars, high_card_chars)
  }
}

# Remove data leakage variables
improvement_in_model <- intersect(predictor_vars, variable_groups$improvement_vars)

leakage_patterns <- c(
  "Count_of_MORT_Measures", "Count_of_READM_Measures", 
  "Count_of_Safety_Measures", "Count_of_Pt_Exp_Measures",
  "Count_of_TE_Measures", "Count_of_Facility_MORT_Measures",
  "Count_of_Facility_Safety_Measures", "Count_of_Facility_READM_Measures",
  "Count_of_Facility_Pt_Exp_Measures", "Count_of_Facility_TE_Measures",
  "MORT_Group_Measure_Count", "Safety_Group_Measure_Count",
  "READM_Group_Measure_Count", "Pt_Exp_Group_Measure_Count",
  "TE_Group_Measure_Count"
)

vars_to_remove <- c()
for(pattern in leakage_patterns) {
  vars_to_remove <- c(vars_to_remove, grep(pattern, predictor_vars, value = TRUE))
}
vars_to_remove <- c(vars_to_remove, improvement_in_model)
vars_to_remove <- unique(vars_to_remove)

predictor_vars <- setdiff(predictor_vars, vars_to_remove)

cat("\n========== PREPARING MODELING DATASET ==========\n\n")

# Select outcome, predictors, and Facility_ID
modeling_data_with_id <- data_filtered |>
  select(Facility_ID, is_penalized, all_of(predictor_vars)) |>
  filter(!is.na(is_penalized))

# Save Facility_ID separately
facility_ids <- modeling_data_with_id$Facility_ID

# Create modeling dataset without ID
modeling_data <- modeling_data_with_id |>
  select(-Facility_ID)

# Check missing data
missing_summary <- modeling_data |>
  summarise(across(everything(), ~sum(is.na(.)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n_missing")|>
  mutate(pct_missing = n_missing / nrow(modeling_data) * 100) |>
  filter(n_missing > 0)|>
  arrange(desc(pct_missing))

cat(sprintf("Variables with missing data: %d\n", nrow(missing_summary)))

# Function for mode
get_mode <- function(x) {
  ux <- unique(x[!is.na(x)])
  if(length(ux) == 0) return(NA)
  ux[which.max(tabulate(match(x, ux)))]
}

# Impute numeric variables with median
numeric_vars <- modeling_data |>
  select(where(is.numeric), -is_penalized)|>
  names()

for(var in numeric_vars) {
  if(sum(is.na(modeling_data[[var]])) > 0) {
    modeling_data[[var]][is.na(modeling_data[[var]])] <- median(modeling_data[[var]], na.rm = TRUE)
  }
}

# Impute variables with mode
char_vars <- modeling_data |>
  select(where(~!is.numeric(.)), -is_penalized) |>
  names()

for(var in char_vars) {
  if(sum(is.na(modeling_data[[var]])) > 0) {
    modeling_data[[var]][is.na(modeling_data[[var]])] <- get_mode(modeling_data[[var]])
  }
}

modeling_data_complete <- modeling_data

# Convert character to numeric
char_vars_remaining <- modeling_data_complete |>
  select(where(is.character)) |>
  names()

if(length(char_vars_remaining) > 0) {
  cat(sprintf("Converting %d character variables to numeric...\n", length(char_vars_remaining)))
  for(var in char_vars_remaining) {
    modeling_data_complete[[var]] <- as.numeric(as.factor(modeling_data_complete[[var]]))
  }
  cat("✅ Conversion complete\n\n")
}

# Remove constant variables 
constant_check <- modeling_data_complete |>
  select(-is_penalized) |>
  summarise(across(everything(), ~n_distinct(., na.rm = TRUE)))|>
  pivot_longer(everything(), names_to = "variable", values_to = "n_unique") |>
  filter(n_unique <= 1)

if(nrow(constant_check) > 0) {
  cat(sprintf("Removing %d constant variables\n", nrow(constant_check)))
  constant_vars <- constant_check$variable
  modeling_data_complete <- modeling_data_complete |>
    select(-all_of(constant_vars))
  cat("✅ Constants removed\n\n")
}

cat("\n========== CLEANING COLUMN NAMES ==========\n\n")

# Function to clean names
clean_name <- function(name) {
  name |>
    str_replace_all(" ", "_") |>
    str_replace_all("/", "_") |>
    str_replace_all("-", "_") |>
    str_replace_all("\\(", "") |>
    str_replace_all("\\)", "") |>
    str_replace_all("%", "pct") |>
    str_replace_all("&", "and") |>
    make.names()
}

# Clean column names
names(modeling_data_complete) <- sapply(names(modeling_data_complete), clean_name)

# Update CHR variable names to match cleaned names
chr_vars_raw <- sapply(chr_vars_raw, clean_name) |> unname()
priority_chr_vars <- sapply(priority_chr_vars, clean_name) |> unname()

# Get final predictor list
predictor_names_clean <- setdiff(names(modeling_data_complete), "is_penalized")

# Find CHR variables in final model
chr_vars_in_model <- intersect(chr_vars_raw, predictor_names_clean)
priority_chr_in_model <- intersect(priority_chr_vars, predictor_names_clean)

cat(sprintf("Total predictors in model: %d\n", length(predictor_names_clean)))
cat(sprintf("CHR variables in model: %d / %d\n", 
            length(chr_vars_in_model), length(chr_vars_raw)))
cat(sprintf("Priority CHR in model: %d / %d\n\n", 
            length(priority_chr_in_model), length(priority_chr_vars)))

# Convert outcome to factor
modeling_data_complete$is_penalized <- factor(
  modeling_data_complete$is_penalized,
  levels = c(0, 1),
  labels = c("Not_Penalized", "Penalized")
)

cat("\n========== TRAIN/TEST SPLIT ==========\n\n")

train_index <- createDataPartition(modeling_data_complete$is_penalized,
                                   p = 0.70,
                                   list = FALSE)

train_data <- modeling_data_complete[train_index, ]
test_data <- modeling_data_complete[-train_index, ]

# Split facility IDs accordingly
train_ids <- facility_ids[train_index]
test_ids <- facility_ids[-train_index]

cat(sprintf("Training set: %d hospitals\n", nrow(train_data)))
cat(sprintf("Test set: %d hospitals\n", nrow(test_data)))

cat("\n========== TRAINING MODELS ==========\n\n")

# Prepare matrices for LASSO and XGBoost
train_matrix <- as.matrix(train_data |> select(-is_penalized))
test_matrix <- as.matrix(test_data |> select(-is_penalized))
train_y <- as.numeric(train_data$is_penalized) - 1
test_y <- as.numeric(test_data$is_penalized) - 1

# --- LASSO Logistic Regression ---
cat("Training LASSO...\n")
cv_lasso <- cv.glmnet(train_matrix, train_y,
                      family = "binomial",
                      alpha = 1,
                      nfolds = 10)

lasso_model <- glmnet(train_matrix, train_y,
                      family = "binomial",
                      alpha = 1,
                      lambda = cv_lasso$lambda.min)

lasso_coef <- coef(lasso_model, s = cv_lasso$lambda.min)
lasso_coef_df <- data.frame(
  variable = rownames(lasso_coef),
  coefficient = as.vector(lasso_coef)
) |>
  filter(coefficient != 0, variable != "(Intercept)") |>
  arrange(desc(abs(coefficient)))

lasso_pred_prob <- predict(lasso_model, test_matrix,
                           s = cv_lasso$lambda.min,
                           type = "response")[,1]
lasso_pred_class <- ifelse(lasso_pred_prob > 0.5, 1, 0)

lasso_cm <- confusionMatrix(factor(lasso_pred_class, levels = c(0, 1)),
                            factor(test_y, levels = c(0, 1)),
                            positive = "1")
lasso_roc <- roc(test_y, lasso_pred_prob, quiet = TRUE)

# --- Random Forest ---
cat("Training Random Forest...\n")
rf_model <- randomForest(is_penalized ~ .,
                         data = train_data,
                         ntree = 500,
                         mtry = floor(sqrt(ncol(train_data) - 1)),
                         importance = TRUE)

rf_pred_class <- predict(rf_model, test_data, type = "response")
rf_pred_prob <- predict(rf_model, test_data, type = "prob")[, "Penalized"]

rf_cm <- confusionMatrix(rf_pred_class, test_data$is_penalized,
                         positive = "Penalized")
rf_roc <- roc(test_y, rf_pred_prob, quiet = TRUE)

rf_importance <- importance(rf_model) |>
  as.data.frame() |>
  rownames_to_column("variable") |>
  arrange(desc(MeanDecreaseGini))

# --- XGBoost ---
cat("Training XGBoost...\n")
dtrain <- xgb.DMatrix(data = train_matrix, label = train_y)
dtest <- xgb.DMatrix(data = test_matrix, label = test_y)

xgb_params <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  max_depth = 6,
  eta = 0.1,
  subsample = 0.8,
  colsample_bytree = 0.8
)

xgb_cv <- xgb.cv(params = xgb_params,
                 data = dtrain,
                 nrounds = 200,
                 nfold = 5,
                 early_stopping_rounds = 20,
                 verbose = 0)

best_nrounds <- xgb_cv$best_iteration

xgb_model <- xgb.train(params = xgb_params,
                       data = dtrain,
                       nrounds = best_nrounds,
                       verbose = 0)

xgb_pred_prob <- predict(xgb_model, dtest)
xgb_pred_class <- ifelse(xgb_pred_prob > 0.5, 1, 0)

xgb_cm <- confusionMatrix(factor(xgb_pred_class, levels = c(0, 1)),
                          factor(test_y, levels = c(0, 1)),
                          positive = "1")
xgb_roc <- roc(test_y, xgb_pred_prob, quiet = TRUE)

xgb_importance <- xgb.importance(model = xgb_model)

cat("\n========== MODEL COMPARISON ==========\n\n")

models <- c("LASSO", "Random Forest", "XGBoost")
aucs <- c(auc(lasso_roc), auc(rf_roc), auc(xgb_roc))
accs <- c(lasso_cm$overall["Accuracy"],
          rf_cm$overall["Accuracy"],
          xgb_cm$overall["Accuracy"])
sens <- c(lasso_cm$byClass["Sensitivity"],
          rf_cm$byClass["Sensitivity"],
          xgb_cm$byClass["Sensitivity"])
specs <- c(lasso_cm$byClass["Specificity"],
           rf_cm$byClass["Specificity"],
           xgb_cm$byClass["Specificity"])

comparison <- data.frame(
  Model = models,
  AUC = as.numeric(aucs),
  Accuracy = as.numeric(accs),
  Sensitivity = as.numeric(sens),
  Specificity = as.numeric(specs)
)

print(comparison)

best_idx <- which.max(comparison$AUC)
best_model <- comparison$Model[best_idx]
best_auc <- comparison$AUC[best_idx]

write_csv(comparison, "model_comparison.csv")

cat("\n========== CREATING VISUALIZATIONS ==========\n\n")

# --- 1. ROC Curves Comparison ---
df_roc <- bind_rows(
  data.frame(
    fpr = 1 - lasso_roc$specificities,
    tpr = lasso_roc$sensitivities,
    model = sprintf("LASSO (AUC = %.3f)", auc(lasso_roc))
  ),
  data.frame(
    fpr = 1 - rf_roc$specificities,
    tpr = rf_roc$sensitivities,
    model = sprintf("Random Forest (AUC = %.3f)", auc(rf_roc))
  ),
  data.frame(
    fpr = 1 - xgb_roc$specificities,
    tpr = xgb_roc$sensitivities,
    model = sprintf("XGBoost (AUC = %.3f)", auc(xgb_roc))
  )
)

roc_plot <- ggplot(df_roc, aes(x = fpr, y = tpr, color = model)) +
  geom_line(linewidth = 1.2) +
  geom_abline(linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("#1f77b4", "#ff7f0e", "#2ca02c")) +
  labs(
    title = "ROC Curves Comparison",
    x = "False Positive Rate (1 - Specificity)",
    y = "True Positive Rate (Sensitivity)",
    color = "Model"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
    legend.position = "bottom"
  )

print(roc_plot)
ggsave("roc_curves_comparison.png", roc_plot, width = 10, height = 8, dpi = 300)

# --- 2. Feature Importance Comparison ---
top_n <- 15

all_importance <- bind_rows(
  lasso_coef_df |> head(top_n)|>
    transmute(Model = "LASSO", variable, Importance = abs(coefficient)),
  
  rf_importance |>head(top_n) |> 
    transmute(Model = "Random Forest", variable, Importance = MeanDecreaseGini),
  
  xgb_importance|> head(top_n)|> 
    transmute(Model = "XGBoost", variable = Feature, Importance = Gain)
)

p_importance <- ggplot(all_importance, 
                       aes(x = reorder(variable, Importance), 
                           y = Importance, 
                           fill = Model)) +
  geom_bar(stat = "identity") +
  facet_wrap(~Model, scales = "free", ncol = 1) +
  coord_flip() +
  labs(
    title = "Top 15 Most Important Features by Model",
    x = "Feature",
    y = "Importance (scaled)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 12)
  )

print(p_importance)
ggsave("feature_importance_comparison.png", p_importance, 
       width = 12, height = 10, dpi = 300)

# --- 3. CHR Variables in Top Features ---
lasso_chr <- intersect(head(lasso_coef_df$variable, top_n), chr_vars_raw)
rf_chr <- intersect(head(rf_importance$variable, top_n), chr_vars_raw)
xgb_chr <- intersect(head(xgb_importance$Feature, top_n), chr_vars_raw)

chr_summary <- data.frame(
  Model = c("LASSO", "Random Forest", "XGBoost"),
  CHR_in_Top15 = c(length(lasso_chr), length(rf_chr), length(xgb_chr)),
  Pct_CHR = c(length(lasso_chr)/15*100, 
              length(rf_chr)/15*100, 
              length(xgb_chr)/15*100)
)

p_chr <- ggplot(chr_summary, aes(x = Model, y = CHR_in_Top15, fill = Model)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = sprintf("%d (%.0f%%)", CHR_in_Top15, Pct_CHR)),
            vjust = -0.5, size = 5) +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title = "CHR 2019 Variables in Top 15 Features",
    subtitle = "Community health data driving predictions",
    x = "Model",
    y = "Number of CHR Variables in Top 15"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "none"
  ) +
  ylim(0, 15)

print(p_chr)
ggsave("chr_variables_representation.png", p_chr,
       width = 8, height = 6, dpi = 300)

cat("\n========== SAVING MODEL OBJECTS ==========\n\n")

saveRDS(xgb_model, "model_xgboost.rds")
saveRDS(modeling_data_complete, "modeling_data_complete.rds")
saveRDS(predictor_names_clean, "predictor_names_clean.rds")

# Save test predictions with correct facility IDs
test_predictions <- data.frame(
  Facility_ID = test_ids,
  actual = test_y,
  predicted_prob = xgb_pred_prob,
  predicted_class = xgb_pred_class
)

write_csv(test_predictions, "test_predictions.csv")

