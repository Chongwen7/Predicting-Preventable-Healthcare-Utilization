# ============================================================
# Code Used.R
# Author: Chongwen Wang
# Date: December 2025
# ============================================================


# ----------------------------
# 01. Load required libraries
# ----------------------------
library(tidyverse)
library(fixest)
library(readxl)
library(caret)  
library(randomForest)
library(ggplot2)
library(dplyr)
library(Metrics)
library(janitor)
library(pander)
library(glmnet)
library(corrplot)

# ----------------------------
# 02. Load and inspect data
# ----------------------------
data <- read_xlsx("full_cleaned_data.xlsx", sheet = "Select Measure Data")
str(data)
head(data)


# ----------------------------
# 03. Data Exploration
# ----------------------------

# ----------------------------
# 1. Explore dependent variable - preventable hospitalization rate
# ----------------------------
# Build summary statistics table for our dependent variable
summary(data$`Preventable Hospitalization Rate`)

# Build histogram to explore the distribution of dependent variable
ggplot(data, aes(x = `Preventable Hospitalization Rate`)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  scale_x_continuous() +
  labs(title = "Distribution of Preventable Hospitalization Rate",
       x = "Preventable Hospitalization Rate",
       y = "Number of Counties"
  ) + theme_minimal()

# Build boxplot to explore the distribution of dependent variable
ggplot(data, aes(y = `Preventable Hospitalization Rate`)) +
  geom_boxplot(fill = "steelblue", color = "black") +
  scale_y_continuous() +
  labs(title = "Boxplot of Preventable Hospitalization Rate",
       y = "Preventable Hospitalization Rate") +
  theme_minimal()

# ----------------------------
# 2. Explore states' performance based on their preventable hospitalization usage
# ----------------------------
# Find the average preventable hospitalization rate for each state
state_avg <- data |>
  group_by(State) |>
  summarise(AvgHospitalization = mean(`Preventable Hospitalization Rate`, na.rm = TRUE)) |>
  arrange(desc(AvgHospitalization))

# Find top 6 performers (states with the least hospitalization) and the worst six
top6 <- state_avg |>
  slice_max(order_by = AvgHospitalization, n = 6)
bottom6 <- state_avg |>
  slice_min(AvgHospitalization, n = 6) |>
  arrange(desc(AvgHospitalization))   

# make a spacer row with a REAL numeric y (NOT NA) for the following bar plot
ellipsis <- tibble(State = "...", AvgHospitalization = 0)

# bar plot comparing the top and bottom performers
plot_df <- bind_rows(top6, ellipsis, bottom6) |>
  mutate(State = factor(State, levels = State))

ggplot(plot_df, aes(x = State, y = AvgHospitalization)) +
  geom_col(fill = "grey", na.rm = TRUE) +
  labs(
    title = "Top 10 and Bottom 10 States by Average Preventable Hospitalization Rate",
    x = "State",
    y = "Average Preventable Hospitalization Rate"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# boxplot plot showing the distribution of average hospitalization rate across states
ggplot(state_avg, aes(y = AvgHospitalization)) +
  geom_boxplot(fill = "steelblue", color = "black") +
  labs(
    title = "Boxplot of State Average Preventable Hospitalization Rate",
    y = "Average Preventable Hospitalization Rate",
    x = NULL
  ) +
  theme_minimal() +
  theme(
    axis.title.x = element_blank(),
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  )

# summary statistics of state average preventable hospitalization rate
state_avg_summary <- state_avg |>
  summarise(
    min_avg = min(AvgHospitalization, na.rm = TRUE),
    max_avg = max(AvgHospitalization, na.rm = TRUE),
    mean_avg = mean(AvgHospitalization, na.rm = TRUE),
    sd_avg = sd(AvgHospitalization, na.rm = TRUE)
  )

state_avg_summary # show the result

# ----------------------------
# 3. Exploring Independent Variables - Demographic
# ----------------------------
# summary statistics table for unemployment rate, college attainment and race
demo_summary <- summary(
  data %>%
    select(
      `% Unemployed`,
      `% Some College`,
      `% Non-Hispanic White`
    )
)
pander(demo_summary) # format table

# scatter plot investigating the relationship between unemployment rate and our dependent variable
employment <- data |>
  ggplot(aes(x = `% Unemployed`, y = `Preventable Hospitalization Rate`)) +
  geom_smooth(method = "lm", se = FALSE) +
  geom_point(color='grey30',alpha=0.1,size=3) +
  labs(x = "% Unemployed",
       y = "Preventable Hospitalization Rate",)+
  theme(plot.title = element_text(hjust = 0.5))
employment # show the plot

# scatter plot investigating the relationship between amount of rural area and preventable hospitalization rate
rural <- data |>
  ggplot(aes(x = `% Rural`, y = `Preventable Hospitalization Rate`)) +
  geom_smooth(method = "lm", se = FALSE) +
  geom_point(color='grey30',alpha=0.1,size=3) +
  labs(x = "rural",
       y = "Preventable Hospitalization Rate")+
  theme(plot.title = element_text(hjust = 0.5))
rural # show the plot

# ----------------------------
# 4. Exploring Independent Variables - Factors from Other Categories
# ----------------------------
# # summary statistics table for % of population with severe housing problems, social association rate, average PM 2.5, and primary care physicians rate
others_table <- summary(
  data %>%
    select(
      `% Severe Housing Problems`,
      `Social Association Rate`,
      `Average Daily PM2.5`,
      `Primary Care Physicians Rate`
    )
)
pander(others_table) # format the table

# scatter plot investigating the relationship between food environment index score and preventable hospitalization rate
foods <- data |>
  ggplot(aes(x = `Food Environment Index`, y = `Preventable Hospitalization Rate`)) +
  geom_smooth(method = "lm", se = FALSE) +
  geom_point(color='grey30',alpha=0.1,size=3) +
  labs(x = "Food Environment Index",
       y = "Preventable Hospitalization Rate")+
  theme(plot.title = element_text(hjust = 0.5))
foods # show the plot

# Side-by-side box plot showing the distribution of our dependent variable for states have water violations vs states who do not have water violation
ggplot(data %>% filter(!is.na(`Presence of Water Violation`)), aes(
  x = factor(`Presence of Water Violation`),
  y = `Preventable Hospitalization Rate`,
  fill = factor(`Presence of Water Violation`)
)) +
  geom_boxplot() +
  labs(
    title = "Preventable Hospital Utilization Rate by Presence of Water Violation",
    x = "Water Violation (0 = No, 1 = Yes)",
    y = "Preventable Hospitalization Rate"
  ) +
  scale_fill_manual(values = c("steelblue", "tomato")) +
  theme_minimal() +
  theme(legend.position = "none")

# summary statistics tables comparing hospitalization outcome between states who have water violation vs states who do not
water_violation <- tapply(
  data$`Preventable Hospitalization Rate`,
  data$`Presence of Water Violation`,
  summary
)
pander(water_violation) # format the table

# ----------------------------
# 5. Exploring Multicollinearity - correlations between our predictors
# ----------------------------
# Create a dataset that includes our predictors only, remove others
data_correlations <- data %>%
  select(
    -State,
    -County,
    -`% Rural`,
    -`Preventable Hospitalization Rate`
  ) %>%
  select(where(is.numeric))

# Correlation matrix of correlation coefficient between variables
corr_matrix <- cor(data_correlations, use = "pairwise.complete.obs")

# Creating a correlation heatmap
corrplot(corr_matrix, 
         method = "color", 
         type = "upper", 
         tl.cex = 0.6, 
         tl.col='grey30',
         number.cex = 0.6, 
         title = "Correlation Heatmap of SDH", 
         mar = c(0, 0, 2, 0))
# extract upper triangle without diagonal
upper_vals <- corr_matrix[upper.tri(corr_matrix, diag = FALSE)]
# calculate average correlation coefficient
avg_corr <- mean(upper_vals, na.rm = TRUE)
avg_corr # show the numerical result


# ----------------------------
# 04. Run Regressions & Predictive Methods 
# ----------------------------

# ----------------------------
# 1. State fixed-effects with 70/30 Split
# ----------------------------
# -------------------------
# 1) Prep updated data 
# -------------------------
clean_data$state <- as.factor(clean_data$state)
outcome <- "hosp_rate"
predictors <- setdiff(names(clean_data), c("hosp_rate", "state"))
rhs <- paste(predictors, collapse = " + ")
fml <- as.formula(paste("hosp_rate ~", rhs))
# -------------------------
# 2) 70/30 split
# -------------------------
set.seed(123)
n <- nrow(df_fe)
train_idx <- sample(seq_len(n), size = floor(0.7 * n))
train <- df_fe[train_idx, ]
test  <- df_fe[-train_idx, ]
# -------------------------
# 3) Build FEOLS formula (explicit RHS; as fixest package doesn't allow '.' with '| state')
# -------------------------
rhs_vars <- setdiff(names(train), c("hosp_rate", "state"))
fml_new <- as.formula(
  paste("hosp_rate ~", paste(rhs_vars, collapse = " + "), "| state"))
# -------------------------
# 4) Fit FEOLS on training set
# -------------------------
model_feols_new <- feols(
  fml_new,
  data = train,
  vovc= ~"state")
# -------------------------
# 5) Show coefficient table
# -------------------------
etable(model_feols_new)
# -------------------------
# 6) Calculate Test MSE
# -------------------------
pred_test <- predict(model_feols_new, newdata = test)
y_test <- test$hosp_rate
ok <- !is.na(pred_test) & !is.na(y_test)
mse_feols_test <- mean((y_test[ok] - pred_test[ok])^2)
mse_feols_test


# ----------------------------
# 2. LASSO with Demeaning States
# ----------------------------
#--------------------------------------------------
# 1) Keep needed variables + drop NA
#--------------------------------------------------
df <- clean_data %>%
  select(hosp_rate, state, everything()) %>%
  na.omit()
#--------------------------------------------------
# 2) Demean outcome + predictors within state
#--------------------------------------------------
vars_to_demean <- setdiff(names(df), "state")
df_within <- df %>%
  group_by(state) %>%
  mutate(across(all_of(vars_to_demean), ~ . - mean(., na.rm = TRUE))) %>%
  ungroup()
#--------------------------------------------------
# 3) Build X and y (state removed after demeaning)
#--------------------------------------------------
X <- as.matrix(df_within %>% select(-hosp_rate, -state))
y <- df_within$hosp_rate
#--------------------------------------------------
# 4) 70/30 split for training and testing
#--------------------------------------------------
set.seed(123)
n <- nrow(X)
train_idx <- sample(seq_len(n), size = floor(0.7 * n))
X_train <- X[train_idx, , drop = FALSE]
X_test  <- X[-train_idx, , drop = FALSE]
y_train <- y[train_idx]
y_test  <- y[-train_idx]
#--------------------------------------------------
# 5) MANUAL scaling (fit on TRAIN dataset only)
#--------------------------------------------------
train_means <- colMeans(X_train)
train_sds   <- apply(X_train, 2, sd)
# avoid divide-by-zero
train_sds[train_sds == 0] <- 1
X_train_sc <- sweep(X_train, 2, train_means, "-")
X_train_sc <- sweep(X_train_sc, 2, train_sds, "/")
X_test_sc <- sweep(X_test, 2, train_means, "-")
X_test_sc <- sweep(X_test_sc, 2, train_sds, "/")

#--------------------------------------------------
# 6) Cross-Validate LASSO (NO internal standardization)
#--------------------------------------------------
set.seed(123)
cv_lasso_within <- cv.glmnet(
  X_train_sc,
  y_train,
  alpha = 1,
  nfolds = 10,
  standardize = FALSE
)
best_lam <- cv_lasso_within$lambda.min
best_lam # find the best hyperparameter
#--------------------------------------------------
# 7) Final LASSO model
#--------------------------------------------------
lasso_within <- glmnet(
  X_train_sc,
  y_train,
  alpha = 1,
  lambda = best_lam,
  standardize = FALSE)
#--------------------------------------------------
# 8) Coefficients KEPT (non-zero)
#--------------------------------------------------
coef_mat <- coef(lasso_within)
lasso_coef_kept <- data.frame(
  variable    = rownames(coef_mat),
  coefficient = as.numeric(coef_mat),
  row.names = NULL
) %>%
  filter(coefficient != 0) %>%
  arrange(desc(abs(coefficient)))
lasso_coef_kept   # all kept within-state predictors
#--------------------------------------------------
# 9) Test MSE (within-state)
#--------------------------------------------------
y_pred <- as.numeric(predict(lasso_within, newx = X_test_sc))
lasso_mse_test <- mean((y_test - y_pred)^2)
#--------------------------------------------------
# 10) Test R^2 (within-state)
#--------------------------------------------------
r2_lasso_test <- 1 - sum((y_test - y_pred)^2) /
  sum((y_test - mean(y_test))^2)


# ----------------------------
# 3. RIDGE with Demeaning States
# ----------------------------
#--------------------------------------------------
# 1) 70/30 split for training and testing
#--------------------------------------------------
set.seed(123)
n <- nrow(X)
train_idx <- sample(seq_len(n), floor(0.7 * n))

X_train <- X[train_idx, , drop = FALSE]
X_test  <- X[-train_idx, , drop = FALSE]
y_train <- y[train_idx]
y_test  <- y[-train_idx]

train_means <- colMeans(X_train)
train_sds   <- apply(X_train, 2, sd)
train_sds[train_sds == 0] <- 1
X_train_sc <- sweep(sweep(X_train, 2, train_means, "-"), 2, train_sds, "/")
X_test_sc  <- sweep(sweep(X_test,  2, train_means, "-"), 2, train_sds, "/")
#--------------------------------------------------
# 2) Cross-Validate RIDGE 
#--------------------------------------------------
set.seed(123)
cv_ridge <- cv.glmnet(
  X_train_sc,
  y_train,
  alpha = 0,        #RIDGE
  nfolds = 10,
  standardize = FALSE)
best_lambda <- cv_ridge$lambda.min
best_lambda # the best tuning parameter
#--------------------------------------------------
# 3) Final RIDGE model
#--------------------------------------------------
ridge_model <- glmnet(
  X_train_sc,
  y_train,
  alpha = 0,
  lambda = best_lambda,
  standardize = FALSE
)
coef_mat <- coef(ridge_model)
coef_table <- data.frame(
  variable = rownames(coef_mat),
  coefficient = as.numeric(coef_mat),
  row.names = NULL
)
coef_table <- coef_table %>%
  filter(variable != "(Intercept)")

# Format the output table - sort coefficient according to their magnitude in descending order
ridge_coef_table_sorted <- coef_table %>%
  arrange(desc(abs(coefficient)))
ridge_coef_table_sorted # show the sorted table

# Test MSE
y_pred <- as.numeric(predict(ridge_model, newx = X_test_sc))
ridge_mse_test <- mean((y_test - y_pred)^2)
ridge_mse_test

# Test R^2 (within-state)
r2_ridge_test <- 1 - sum((y_test - y_pred)^2) /
  sum((y_test - mean(y_test))^2)

# ----------------------------
# 4. Lasso and Ridge - Side by Side Table Coefficient Comparison
# ----------------------------
ridge_lasso_compare <- ridge_coef_table_sorted %>%
  select(variable, ridge_coef = coefficient) %>%
  inner_join(
    lasso_coef_kept %>%
      select(variable, lasso_coef = coefficient),
    by = "variable"
  ) %>%
  arrange(desc(abs(lasso_coef)))
ridge_lasso_compare <- ridge_lasso_compare %>%
  mutate(
    ridge_coef = round(ridge_coef, 2),
    lasso_coef = round(lasso_coef, 2)
  ) 
# Format Outputs
library(gt)
ridge_lasso_compare %>%
  gt() %>%
  tab_header(
    title = "Overlap Between Ridge and Lasso Models"
  ) %>%
  cols_label(
    variable = "Variable",
    ridge_coef = "Ridge Coefficient",
    lasso_coef = "Lasso Coefficient")

# ----------------------------
# 5. Random Forest
# ----------------------------
#--------------------------------------------------
# 1) Keep needed variables + drop NA
#--------------------------------------------------
df_rf <- clean_data %>%
  select(hosp_rate, state, everything()) %>%
  na.omit()
df_rf$state <- as.factor(df_rf$state)

#-----------------------------
# 2) 70/30 Train and Test Split
#-----------------------------
set.seed(123)
train_idx <- createDataPartition(df_rf$hosp_rate, p = 0.7, list = FALSE)
trainData <- df_rf[train_idx, ]
testData  <- df_rf[-train_idx, ]

#-----------------------------
# 3) Random forest with 10-fold CV
#-----------------------------
train_control <- trainControl(method = "cv", number = 10)
rfModel <- train(
  hosp_rate ~ .,
  data      = trainData,
  method    = "rf",
  trControl = train_control,
  tuneLength = 5,      # try 5 different mtry(our parameter) values
  importance = TRUE)
# Look at the tuned model 
rfModel
rfModel$bestTune

#-----------------------------
# 4) Test performance (RMSE / R²)
#-----------------------------
rfPredictions <- predict(rfModel, testData)
rf_perf <- postResample(rfPredictions, testData$hosp_rate)
rf_mse_test <- rf_perf["RMSE"]^2
r2_rf_test <- rf_perf["Rsquared"]

#-----------------------------
# 5) Variable importance plot
#-----------------------------
varImp_rf <- varImp(rfModel)
plot(varImp_rf, main = "Random Forest Variable Importance (hosp_rate)")

#-----------------------------
# 6) Removing state factors from the final output plot
#-----------------------------
# Extract importance table
imp_df <- varImp_rf$importance
# Keep only NON-state variables (do NOT reorder)
imp_df_nostate <- imp_df[!grepl("^state", rownames(imp_df)), , drop = FALSE]
# Recreate a varImp object so plot() works the same way
varImp_rf_nostate <- varImp(rfModel)
varImp_rf_nostate$importance <- imp_df_nostate
# Plot without state variables
plot(
  varImp_rf_nostate,
  main = "Random Forest Variable Importance (State Removed)")

#-----------------------------
# 6. All Models Performance Cross-Comparison
#-----------------------------
model_performance <- tibble(
  Model = c("FEOLS (State FE)",
            "Ridge (State Demeaning)",
            "Lasso (State Demeaning)",
            "Random Forest (States Included)"),
  `Test MSE` = c(
    mse_feols_test,
    ridge_mse_test,
    lasso_mse_test,
    rf_mse_test
  ),
  `Test R²` = c(
    0.068,
    r2_ridge_test,
    r2_lasso_test,
    r2_rf_test
  )
) %>%
  mutate(
    `Test MSE` = round(`Test MSE`, 2),
    `Test R²`  = round(`Test R²`, 3))

pander(
  model_performance,
  caption = "Out-of-Sample Performance Comparison Across Models"
) # format the table