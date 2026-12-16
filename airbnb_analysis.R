# Source: the R appendix of the Data Analytics II individual coursework.
# Portfolio changes: configurable input path and explicit dependency setup.
args <- commandArgs(trailingOnly = TRUE)
listing_file <- if (length(args)) args[[1]] else "listings.csv"

# ============================================================
# MSIN0025 — Section 2: Data Understanding
# ============================================================
library(tidyverse); library(scales); library(corrplot)

raw_try <- read_csv(listing_file, show_col_types = FALSE)
if (ncol(raw_try) == 1) {
  raw <- read_csv(listing_file, skip = 1, show_col_types = FALSE)
} else { raw <- raw_try }
raw <- raw %>% mutate(price = parse_number(as.character(price)))
df <- raw %>% filter(!is.na(price), price > 0, price <= 1000) %>%
  mutate(log_price = log(price))
if ("neighbourhood_cleansed" %in% names(df)) {
  df <- df %>% mutate(neighbourhood_model = neighbourhood_cleansed)
} else { df <- df %>% mutate(neighbourhood_model = neighbourhood) }

# R PLOT 1: Correlation heatmap
numeric_vars <- c("log_price","minimum_nights","number_of_reviews",
  "reviews_per_month","calculated_host_listings_count",
  "availability_365","latitude","longitude","review_scores_rating")
numeric_vars <- numeric_vars[numeric_vars %in% names(df)]
cor_data <- df %>% select(all_of(numeric_vars)) %>% drop_na()
cor_matrix <- cor(cor_data, use = "complete.obs")
cor_long <- as.data.frame(as.table(cor_matrix)) %>% rename(correlation=Freq)
p_cor <- ggplot(cor_long, aes(x=Var1,y=Var2,fill=correlation)) +
  geom_tile(colour="white") +
  geom_text(aes(label=round(correlation,2)),size=3) +
  scale_fill_gradient2(low="grey10",mid="grey90",high="grey10",
    midpoint=0,limits=c(-1,1),name="Correlation") +
  labs(title="Correlation Matrix of Numeric Predictors",x=NULL,y=NULL) +
  theme_minimal(base_size=13) +
  theme(axis.text.x=element_text(angle=45,hjust=1),
    plot.title=element_text(face="bold",hjust=0.5))
print(p_cor)

# R PLOT 2: Dumbbell chart — room-type price premium by neighbourhood
main_room_types <- c("Entire home/apt","Private room")
top_neighbourhoods <- df %>%
  filter(!is.na(neighbourhood_model),room_type %in% main_room_types) %>%
  count(neighbourhood_model,sort=TRUE) %>%
  slice_head(n=12) %>% pull(neighbourhood_model)
room_premium <- df %>%
  filter(neighbourhood_model %in% top_neighbourhoods,
    room_type %in% main_room_types) %>%
  group_by(neighbourhood_model,room_type) %>%
  summarise(median_price=median(price,na.rm=TRUE),n=n(),.groups="drop") %>%
  filter(n>=30) %>%
  pivot_wider(names_from=room_type,values_from=median_price) %>%
  filter(!is.na(`Entire home/apt`),!is.na(`Private room`)) %>%
  mutate(premium=`Entire home/apt`-`Private room`) %>% arrange(premium)
p_room_premium <- ggplot(room_premium,
    aes(y=reorder(neighbourhood_model,premium))) +
  geom_segment(aes(x=`Private room`,xend=`Entire home/apt`,
    yend=reorder(neighbourhood_model,premium)),
    linewidth=1.1,colour="grey60") +
  geom_point(aes(x=`Private room`),size=3,colour="grey30") +
  geom_point(aes(x=`Entire home/apt`),size=3,colour="black") +
  geom_text(aes(x=`Private room`,
    label=paste0("£",round(`Private room`,0))),hjust=1.2,size=3.2,colour="grey30") +
  geom_text(aes(x=`Entire home/apt`,
    label=paste0("£",round(`Entire home/apt`,0))),hjust=-0.2,size=3.2) +
  labs(title="Room-Type Price Premium by London Neighbourhood",
    x="Median advertised nightly price (£)",y="London neighbourhood") +
  scale_x_continuous(labels=scales::label_dollar(prefix="£"),
    expand=expansion(mult=c(0.12,0.18))) +
  theme_minimal(base_size=13) +
  theme(plot.title=element_text(face="bold"),
    panel.grid.major.y=element_blank())
print(p_room_premium)

# R PLOT 3: Median price by host scale and room type
df_host_band <- df %>%
  filter(!is.na(price),room_type %in% c("Entire home/apt","Private room"),
    !is.na(calculated_host_listings_count)) %>%
  mutate(host_listing_band = case_when(
    calculated_host_listings_count==1 ~ "1 listing",
    calculated_host_listings_count<=5  ~ "2-5 listings",
    calculated_host_listings_count<=20 ~ "6-20 listings",
    TRUE ~ "20+ listings"),
    host_listing_band = factor(host_listing_band,
      levels=c("1 listing","2-5 listings","6-20 listings","20+ listings")))
host_room_summary <- df_host_band %>%
  group_by(host_listing_band,room_type) %>%
  summarise(median_price=median(price,na.rm=TRUE),n=n(),.groups="drop") %>%
  filter(!is.na(host_listing_band),n>=30)
p_host_room <- ggplot(host_room_summary,
    aes(x=host_listing_band,y=room_type,fill=median_price)) +
  geom_tile(colour="white") +
  geom_text(aes(label=paste0("£",round(median_price,0))),size=4) +
  scale_fill_gradient(low="grey90",high="grey30",
    labels=label_dollar(prefix="£"),name="Median price") +
  labs(title="Median Price by Host Scale",
    x="Number of listings managed by host",y="Room type") +
  theme_minimal(base_size=13) +
  theme(plot.title=element_text(face="bold"),panel.grid=element_blank())
print(p_host_room)

# ============================================================
# MSIN0025 — Section 3: Data Preparation for Modelling
# ============================================================

library(tidyverse)
library(caret)
library(knitr)
library(scales)
library(forcats)
library(rpart.plot)

# STEP 1: Import the CSV file safely
raw_try <- read_csv(listing_file, show_col_types = FALSE)
if (ncol(raw_try) == 1) {
  raw <- read_csv(listing_file, skip = 1, show_col_types = FALSE)
} else {
  raw <- raw_try
}

# STEP 2: Clean the target variable: price
raw <- raw %>%
  mutate(price = parse_number(as.character(price)))
cat("Missing prices:", sum(is.na(raw$price)), "\n")
cat("Zero prices:", sum(raw$price == 0, na.rm = TRUE), "\n")
cat("Negative prices:", sum(raw$price < 0, na.rm = TRUE), "\n")
print(summary(raw$price))

# STEP 3: Create cleaned base dataset
df <- raw %>%
  filter(!is.na(price), price > 0, price <= 1000) %>%
  mutate(log_price = log(price))
cat("Rows after price cleaning:", nrow(df), "\n")

# STEP 4: Create a clean neighbourhood variable
if ("neighbourhood_cleansed" %in% names(df)) {
  df <- df %>% mutate(neighbourhood_model = neighbourhood_cleansed)
} else if ("neighbourhood" %in% names(df)) {
  df <- df %>% mutate(neighbourhood_model = neighbourhood)
} else {
  df <- df %>% mutate(neighbourhood_model = NA_character_)
}

# STEP 5: Select candidate modelling variables
candidate_vars <- c("price","log_price","room_type","neighbourhood_model",
  "latitude","longitude","minimum_nights","number_of_reviews",
  "reviews_per_month","calculated_host_listings_count",
  "availability_365","review_scores_rating")
candidate_vars <- candidate_vars[candidate_vars %in% names(df)]
model_data_raw <- df %>% select(all_of(candidate_vars))

# STEP 6: Data quality table before preparation
missing_before <- tibble(
  variable = names(model_data_raw),
  missing_count = sapply(model_data_raw, function(x) sum(is.na(x))),
  missing_percent = round(sapply(model_data_raw,
    function(x) mean(is.na(x)) * 100), 2),
  data_type = sapply(model_data_raw, function(x) class(x)[1]))
print(kable(missing_before, format = "simple"))

# STEP 7: Feature engineering
model_data <- model_data_raw %>%
  mutate(
    reviews_per_month = replace_na(reviews_per_month, 0),
    review_score_missing = if_else(is.na(review_scores_rating), 1, 0),
    host_scale = case_when(
      calculated_host_listings_count == 1 ~ "1 listing",
      calculated_host_listings_count <= 5  ~ "2-5 listings",
      calculated_host_listings_count <= 20 ~ "6-20 listings",
      TRUE ~ "20+ listings"),
    availability_band = case_when(
      availability_365 == 0           ~ "0 days",
      availability_365 <= 30          ~ "1-30 days",
      availability_365 <= 90          ~ "31-90 days",
      availability_365 <= 180         ~ "91-180 days",
      TRUE                            ~ "181-365 days"),
    log_minimum_nights    = log1p(minimum_nights),
    log_number_of_reviews = log1p(number_of_reviews),
    log_host_listings_count = log1p(calculated_host_listings_count))

# STEP 8: Impute missing numeric predictors with median
numeric_predictors <- setdiff(
  names(model_data)[sapply(model_data, is.numeric)],
  c("price","log_price"))
for (v in numeric_predictors) {
  med_val <- median(model_data[[v]], na.rm = TRUE)
  model_data[[v]][is.na(model_data[[v]])] <- med_val
}

# STEP 9: Handle missing categorical predictors
model_data <- model_data %>%
  mutate(across(where(is.character), ~ replace_na(.x, "Missing")),
    across(where(is.character), as.factor))

# STEP 10: Reduce sparse neighbourhood categories (top 20 + Other)
top_neighbourhoods <- model_data %>%
  count(neighbourhood_model, sort = TRUE) %>%
  slice_head(n = 20) %>% pull(neighbourhood_model)
model_data <- model_data %>%
  mutate(neighbourhood_model = if_else(
    as.character(neighbourhood_model) %in% as.character(top_neighbourhoods),
    as.character(neighbourhood_model), "Other"),
    neighbourhood_model = as.factor(neighbourhood_model))

# STEP 11: Remove variables with no variation
numeric_vars <- names(model_data)[sapply(model_data, is.numeric)]
zero_var_num <- numeric_vars[
  sapply(model_data[numeric_vars], function(x) length(unique(x)) < 2)]
if (length(zero_var_num) > 0)
  model_data <- model_data %>% select(-all_of(zero_var_num))
factor_vars <- names(model_data)[sapply(model_data, is.factor)]
zero_var_fac <- factor_vars[
  sapply(model_data[factor_vars], function(x) nlevels(droplevels(x)) < 2)]
if (length(zero_var_fac) > 0)
  model_data <- model_data %>% select(-all_of(zero_var_fac))
model_data <- model_data %>% mutate(across(where(is.factor), droplevels))

# STEP 12-13: Remove price (leakage prevention), finalise dataset
final_model_data <- model_data %>% select(-price)
cat("Final modelling rows:", nrow(final_model_data), "\n")
cat("Final modelling columns:", ncol(final_model_data), "\n")

# STEP 14: Train/test split (80/20)
set.seed(42)
train_index <- createDataPartition(final_model_data$log_price,
  p = 0.8, list = FALSE)
train_data <- final_model_data[train_index, ]
test_data  <- final_model_data[-train_index, ]

# STEP 15: Align factor levels
train_data <- train_data %>% mutate(across(where(is.factor), droplevels))
for (v in names(train_data)) {
  if (is.factor(train_data[[v]])) {
    test_data[[v]] <- factor(test_data[[v]],
      levels = levels(train_data[[v]]))
  }
}
test_data <- test_data %>% drop_na()

# STEP 16: Dummy-variable matrices for ML models
predictor_names <- setdiff(names(train_data), "log_price")
dummy_formula <- as.formula(paste("~",
  paste(predictor_names, collapse = " + ")))
dummy_encoder <- dummyVars(dummy_formula, data = train_data,
  fullRank = TRUE)
x_train <- predict(dummy_encoder, newdata = train_data) %>% as.matrix()
x_test  <- predict(dummy_encoder, newdata = test_data)  %>% as.matrix()
y_train <- train_data$log_price
y_test  <- test_data$log_price
zero_var_cols <- apply(x_train, 2, function(x) length(unique(x)) < 2)
if (any(zero_var_cols)) {
  x_train <- x_train[, !zero_var_cols, drop = FALSE]
  x_test  <- x_test[, colnames(x_train), drop = FALSE]
}
cat("x_train dimensions:", dim(x_train), "\n")
cat("x_test dimensions:", dim(x_test), "\n")

# ============================================================
# MSIN0025 — Section 4: Generate and Evaluate Prediction Models
# ============================================================

library(tidyverse)
library(caret)
library(knitr)
library(rpart)
library(rpart.plot)
library(randomForest)

# STEP 1: Confirm prepared modelling dataset exists
if (!exists("final_model_data")) {
  stop("Run Section 3 code first.")
}

# STEP 2: Create modelling dataset
model_df <- final_model_data %>%
  filter(!is.na(log_price)) %>%
  drop_na() %>%
  mutate(across(where(is.factor), droplevels))

# STEP 3: 80/20 train-test split
set.seed(42)
train_index <- caret::createDataPartition(model_df$log_price,
  p = 0.80, list = FALSE)
train_data <- model_df[train_index, ]
test_data  <- model_df[-train_index, ]
train_data <- train_data %>% mutate(across(where(is.factor), droplevels))
for (v in names(train_data)) {
  if (is.factor(train_data[[v]]))
    test_data[[v]] <- factor(test_data[[v]],
      levels = levels(train_data[[v]]))
}
test_data <- test_data %>% drop_na()

# STEP 4: Evaluation function
evaluate_regression <- function(actual, predicted) {
  residuals <- actual - predicted
  rmse <- sqrt(mean(residuals^2))
  mae  <- mean(abs(residuals))
  r2   <- 1 - sum(residuals^2) / sum((actual - mean(actual))^2)
  tibble(RMSE=round(rmse,4), MAE=round(mae,4), R2=round(r2,4),
    Approx_MAE_percent=round((exp(mae)-1)*100, 1))
}

# MODEL 1: Multiple Linear Regression
lm_model <- lm(log_price ~ ., data = train_data)
lm_pred  <- predict(lm_model, newdata = test_data)
lm_results <- evaluate_regression(test_data$log_price, lm_pred) %>%
  mutate(Model = "Multiple linear regression")
print(summary(lm_model))

# MODEL 2: Regression Tree
set.seed(42)
tree_full <- rpart(log_price ~ ., data = train_data, method = "anova",
  control = rpart.control(cp=0.001, minsplit=60, minbucket=20, xval=5))
plotcp(tree_full)
best_cp <- tree_full$cptable[which.min(tree_full$cptable[,"xerror"]),"CP"]
tree_pruned <- prune(tree_full, cp = best_cp)
tree_pred   <- predict(tree_pruned, newdata = test_data)
tree_results <- evaluate_regression(test_data$log_price, tree_pred) %>%
  mutate(Model = "Regression tree")

# Simplified display tree (for report visualisation only)
tree_display_data <- train_data %>%
  mutate(
    room_category = case_when(
      room_type == "Entire home/apt" ~ "Entire home/apt",
      room_type == "Private room"    ~ "Private room",
      TRUE ~ "Other room type"),
    room_category = factor(room_category),
    location_group = case_when(
      neighbourhood_model %in% c("Westminster",
        "Kensington and Chelsea","Camden") ~ "Prime central",
      neighbourhood_model %in% c("Hammersmith and Fulham",
        "Islington","Wandsworth","Hackney","Tower Hamlets",
        "Southwark","Lambeth") ~ "Inner London",
      TRUE ~ "Other London"),
    location_group = factor(location_group,
      levels=c("Prime central","Inner London","Other London"))) %>%
  select(log_price, room_category, location_group,
    reviews_per_month, review_scores_rating,
    latitude, longitude) %>% drop_na()
set.seed(42)
tree_display <- rpart(log_price ~ ., data = tree_display_data,
  method = "anova",
  control = rpart.control(cp=0.015, maxdepth=3,
    minsplit=500, minbucket=200, xval=5))
rpart.plot(tree_display, main="Simplified Regression Tree for Airbnb Log Price",
  type=2, extra=101, fallen.leaves=TRUE, cex=0.9, box.palette="Blues")

# MODEL 3: Random Forest Ensemble
mtry_grid <- c(2, 4, 6)
oob_errors <- numeric(length(mtry_grid))
for (i in seq_along(mtry_grid)) {
  set.seed(42)
  rf_temp <- randomForest(log_price ~ ., data = train_data,
    ntree = 30, mtry = mtry_grid[i], importance = FALSE)
  oob_errors[i] <- rf_temp$mse[30]
}
best_mtry <- mtry_grid[which.min(oob_errors)]
cat("Selected mtry:", best_mtry, "\n")
set.seed(42)
rf_model <- randomForest(log_price ~ ., data = train_data,
  ntree = 50, mtry = best_mtry, importance = TRUE)
rf_pred <- predict(rf_model, newdata = test_data)
rf_results <- evaluate_regression(test_data$log_price, rf_pred) %>%
  mutate(Model = "Random forest")

# Model comparison table
model_results <- bind_rows(lm_results, tree_results, rf_results) %>%
  select(Model, RMSE, MAE, R2, Approx_MAE_percent) %>%
  arrange(RMSE)
print(kable(model_results, format = "simple",
  col.names = c("Model","RMSE","MAE","R²","Approx. MAE (%)")))

# RMSE comparison plot
p_model_comparison <- ggplot(model_results,
    aes(x=reorder(Model,RMSE), y=RMSE)) +
  geom_col(width=0.6, fill="grey45") +
  geom_text(aes(label=round(RMSE,3)), hjust=-0.15, size=4) +
  coord_flip() +
  scale_y_continuous(expand=expansion(mult=c(0,0.18))) +
  labs(title="Model Comparison Using Test Set RMSE",
    subtitle="Lower RMSE means better predictive accuracy",
    x=NULL, y="RMSE on log-price scale") +
  theme_minimal(base_size=12)
print(p_model_comparison)

# Actual vs predicted plot
prediction_comparison <- bind_rows(
  tibble(Model="Multiple linear regression",
    actual_log_price=test_data$log_price, predicted_log_price=lm_pred),
  tibble(Model="Regression tree",
    actual_log_price=test_data$log_price, predicted_log_price=tree_pred),
  tibble(Model="Random forest",
    actual_log_price=test_data$log_price, predicted_log_price=rf_pred))
p_actual_pred <- ggplot(prediction_comparison,
    aes(x=actual_log_price, y=predicted_log_price)) +
  geom_point(alpha=0.18, size=0.5) +
  geom_abline(intercept=0, slope=1, linetype="dashed") +
  facet_wrap(~Model, nrow=1) +
  labs(title="Actual vs Predicted Log Price",
    x="Actual log nightly price", y="Predicted log nightly price") +
  theme_minimal(base_size=12)
print(p_actual_pred)

# Residuals plot
prediction_comparison <- prediction_comparison %>%
  mutate(residual = actual_log_price - predicted_log_price)
p_residuals <- ggplot(prediction_comparison,
    aes(x=predicted_log_price, y=residual)) +
  geom_point(alpha=0.18, size=0.5) +
  geom_hline(yintercept=0, linetype="dashed") +
  facet_wrap(~Model, nrow=1) +
  labs(title="Residuals by Model",
    x="Predicted log nightly price", y="Residual") +
  theme_minimal(base_size=12)
print(p_residuals)

# Random forest variable importance
rf_importance <- as.data.frame(importance(rf_model)) %>%
  rownames_to_column("Variable")
p_rf_importance <- rf_importance %>%
  arrange(desc(`%IncMSE`)) %>% slice_head(n=12) %>%
  ggplot(aes(x=reorder(Variable,`%IncMSE`), y=`%IncMSE`)) +
  geom_col(fill="grey45", width=0.7) +
  coord_flip() +
  labs(title="Random Forest Variable Importance",
    x=NULL, y="% increase in MSE") +
  theme_minimal(base_size=12)
print(p_rf_importance)
cat("\n=== Section 4 complete ===\n")
