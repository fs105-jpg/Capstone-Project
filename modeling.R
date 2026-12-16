# ==================================================================
# Set up
# ==================================================================

# ---------------------------------------------- Loading packages

library(tidyverse)
library(rpart)
library(rpart.plot)
library(ranger)
library(survival)

# ---------------------------------------------- Setting working directory

# Set the working directory to the project folder before running.

set.seed(123)

# ---------------------------------------------- Importing cleaned data

df <- readRDS("data/analysis_data_2.rds")

dim(df)

glimpse(df)

summary(df)

# ---------------------------------------------- Visualization settings

classification_colors <- c(
  "Generic" = "#287D8E",
  "Brand" = "#D97732"
)

model_colors <- c(
  "Basic" = "gray60",
  "Expanded" = "steelblue"
)

theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(color = "gray35"),
      plot.caption = element_text(hjust = 0),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom"
    )
)


# ==================================================================
# Splitting Data
# ==================================================================

# ---------------------------------------------- Temporal split

train <- df %>%
  filter(year %in% c(2023, 2024))

validation <- df %>%
  filter(year == 2025)

test <- df %>%
  filter(year == 2026)

# ---------------------------------------------- Examining data split

table(df$year)

prop.table(table(df$year))

nrow(train)

nrow(validation)

nrow(test)

# ---------------------------------------------- Examining dataset dimensions

dim(df)

n_distinct(df$ndc)

n_distinct(df$active_ingredient)

colSums(is.na(df))

sum(duplicated(df[, c("ndc", "month")]))


# ==================================================================
# Preparing Active Ingredient Predictor
# ==================================================================

# ---------------------------------------------- Examining ingredient frequencies

ingredient_counts <- train %>%
  count(active_ingredient, sort = TRUE) %>%
  mutate(
    rank = row_number(),
    cumulative_proportion = cumsum(n) / sum(n)
  )

ingredient_counts %>%
  filter(rank %in% c(50, 100, 200, 300, 400))

# ---------------------------------------------- Retaining common ingredients

# Retain ingredients representing at least 90%
# of training observations.

n_ingredients <- which(
  ingredient_counts$cumulative_proportion >= 0.90
)[1]

common_ingredients <- head(
  ingredient_counts$active_ingredient,
  n_ingredients
)

n_ingredients

# ---------------------------------------------- Grouping remaining ingredients

df <- df %>%
  mutate(
    ingredient_group = if_else(
      active_ingredient %in% common_ingredients,
      active_ingredient,
      "Other"
    ),
    
    ingredient_group = factor(
      ingredient_group,
      levels = c("Other", common_ingredients)
    )
  )

# ---------------------------------------------- Updating datasets

train <- df %>%
  filter(year %in% c(2023, 2024))

validation <- df %>%
  filter(year == 2025)

test <- df %>%
  filter(year == 2026)

# ---------------------------------------------- Examining ingredient grouping

nlevels(train$ingredient_group)

mean(train$ingredient_group == "Other")

mean(validation$ingredient_group == "Other")

mean(test$ingredient_group == "Other")


# ==================================================================
# Exploratory Data Analysis
# ==================================================================

# ---------------------------------------------- Response variable

summary(train$price)

sd(train$price)

median_cost <- median(train$price)
mean_cost <- mean(train$price)

ggplot(train, aes(x = price)) +
  geom_histogram(
    bins = 50,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = median_cost,
    color = "black",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_vline(
    xintercept = mean_cost,
    color = "darkorange",
    linetype = "solid",
    linewidth = 0.8
  ) +
  scale_x_log10(
    breaks = c(0.01, 0.10, 1, 10, 100, 1000),
    labels = scales::label_dollar()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Distribution of Acquisition Costs",
    subtitle = paste(
      "Median:",
      scales::dollar(median_cost, accuracy = 0.001),
      "| Mean:",
      scales::dollar(mean_cost, accuracy = 0.001)
    ),
    x = "Acquisition Cost per Unit ($, Log Scale)",
    y = "Number of Observations",
    caption = paste(
      "Training observations, 2023–2024.",
      "Black dashed line indicates the median.",
      "Orange solid line indicates the mean."
    )
  )

# ---------------------------------------------- Categorical predictors

categorical_vars <- c(
  "classification",
  "otc",
  "dosage_group",
  "release_type"
)

for (v in categorical_vars) {
  
  print(
    train %>%
      group_by(.data[[v]]) %>%
      summarize(
        n = n(),
        mean_price = mean(price),
        median_price = median(price),
        .groups = "drop"
      )
  )
}

# ---------------------------------------------- Acquisition cost by classification

classification_summary <- train %>%
  group_by(classification) %>%
  summarize(
    n = n(),
    median_price = median(price),
    .groups = "drop"
  )

classification_summary

set.seed(123)

classification_sample <- train %>%
  slice_sample(n = 5000)

ggplot(
  train,
  aes(
    x = classification,
    y = price,
    color = classification
  )
) +
  geom_jitter(
    data = classification_sample,
    width = 0.20,
    height = 0,
    alpha = 0.15,
    size = 0.8
  ) +
  geom_boxplot(
    aes(fill = classification),
    width = 0.25,
    alpha = 0.20,
    outlier.shape = NA
  ) +
  geom_text(
    data = classification_summary,
    aes(
      y = median_price,
      label = paste(
        "Median:",
        scales::dollar(median_price)
      )
    ),
    nudge_x = 0.25,
    hjust = 0,
    color = "black",
    size = 3.5
  ) +
  scale_color_manual(
    values = classification_colors
  ) +
  scale_fill_manual(
    values = classification_colors
  ) +
  scale_y_log10(
    labels = scales::label_dollar()
  ) +
  scale_x_discrete(
    expand = expansion(add = c(0.5, 0.9))
  ) +
  labs(
    title = "Acquisition Cost by Classification",
    x = "NADAC Rate-Setting Classification",
    y = "Acquisition Cost per Unit ($, Log Scale)",
    caption = paste(
      "Points represent 5,000 randomly sampled training observations.",
      "\nBoxplots and medians represent all training observations."
    )
  ) +
  theme(
    legend.position = "none"
  )

# ---------------------------------------------- Quantitative predictors

summary(train$product_age)

summary(train$strength_mg)

quantitative_vars <- c(
  "price",
  "product_age",
  "strength_mg"
)

cor(
  train[, quantitative_vars],
  method = "pearson"
)

cor(
  train[, quantitative_vars],
  method = "spearman"
)

# ---------------------------------------------- Active ingredient

train %>%
  group_by(active_ingredient) %>%
  summarize(
    n = n(),
    mean_price = mean(price),
    median_price = median(price),
    .groups = "drop"
  ) %>%
  arrange(desc(n)) %>%
  head(10)

# ---------------------------------------------- Strength within ingredients

selected_ingredients <- c(
  "LEVOTHYROXINE SODIUM",
  "GABAPENTIN",
  "METFORMIN HYDROCHLORIDE",
  "PREGABALIN"
)

ingredient_data <- train %>%
  filter(active_ingredient %in% selected_ingredients)

ingredient_prices <- ingredient_data %>%
  group_by(
    active_ingredient,
    classification,
    strength_mg
  ) %>%
  summarize(
    n = n(),
    median_price = median(price),
    .groups = "drop"
  )

print(ingredient_prices, n = Inf)

# Sampling individual observations within each ingredient
# and rate-setting classification.

set.seed(123)

ingredient_sample <- ingredient_data %>%
  group_by(active_ingredient, classification) %>%
  slice_sample(n = 1000) %>%
  ungroup()

# Only display median trends for strength groups
# with at least 30 observations.

ggplot(
  ingredient_sample,
  aes(
    x = strength_mg,
    y = price,
    color = classification
  )
) +
  geom_point(
    alpha = 0.20,
    size = 1
  ) +
  geom_line(
    data = filter(ingredient_prices, n >= 30),
    aes(
      y = median_price,
      group = classification
    ),
    linewidth = 1
  ) +
  geom_point(
    data = filter(ingredient_prices, n >= 30),
    aes(y = median_price),
    size = 2.5
  ) +
  facet_wrap(
    ~ active_ingredient,
    scales = "free_x"
  ) +
  scale_color_manual(
    values = classification_colors
  ) +
  scale_y_log10(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Acquisition Cost by Ingredient and Strength",
    subtitle = "The relationship between strength and cost varies across ingredients",
    x = "Strength (mg)",
    y = "Acquisition Cost per Unit ($, Log Scale)",
    color = "Classification",
    caption = paste(
      "Points represent up to 1,000 observations per ingredient and classification.",
      "\nLines connect medians for strength groups with at least 30 observations.",
      "\nHorizontal scales differ across ingredients; vertical scales are identical."
    )
  )


# ==================================================================
# ShowMyData
# ==================================================================

# ---------------------------------------------- Selecting observations and variables

set.seed(123)

showmydata <- train %>%
  slice_sample(n = 1000) %>%
  transmute(
    `Acquisition Cost` = price,
    `Brand-Rate` = as.numeric(classification == "Brand"),
    `Strength (mg)` = strength_mg,
    `Product Age` = product_age,
    `Capsule` = as.numeric(dosage_group == "Capsule"),
    `Extended Release` = as.numeric(release_type == "Extended")
  )

# ---------------------------------------------- Examining correlations

round(cor(showmydata, method = "pearson"), 3)

round(cor(showmydata, method = "spearman"), 3)

# ---------------------------------------------- Exporting data for ShowMyData

write.csv(
  showmydata,
  "data/showmydata_2.csv",
  row.names = FALSE
)


# ==================================================================
# Model Development
# ==================================================================

# ---------------------------------------------- Predictor sets

# All seven predictors

formula_expanded <- price ~
  classification +
  otc +
  product_age +
  dosage_group +
  release_type +
  ingredient_group +
  strength_mg

# Five predictors for supplementary random forest comparison

formula_basic <- price ~
  classification +
  otc +
  product_age +
  dosage_group +
  release_type


# ---------------------------------------------- Performance metrics

metrics <- function(actual, predicted) {
  
  data.frame(
    
    MAE = mean(abs(actual - predicted)),
    
    RMSE = sqrt(mean((actual - predicted)^2)),
    
    R2 = 1 - sum((actual - predicted)^2) /
      sum((actual - mean(actual))^2),
    
    C_index = survival::concordance(
      actual ~ predicted
    )$concordance
  )
}


# ---------------------------------------------- Baseline

baseline <- mean(train$price)

baseline


# ---------------------------------------------- Multiple linear regression

model_lm <- lm(
  formula_expanded,
  data = train
)

summary(model_lm)$r.squared


# ---------------------------------------------- Regression tree

# Comparing maximum tree depths using validation RMSE

depths <- c(2, 4, 6)

tree_rmse <- numeric(length(depths))

for (i in seq_along(depths)) {
  
  tree <- rpart(
    formula_expanded,
    data = train,
    method = "anova",
    control = rpart.control(
      maxdepth = depths[i],
      cp = 0.001,
      xval = 0
    )
  )
  
  predicted <- predict(
    tree,
    newdata = validation
  )
  
  tree_rmse[i] <- sqrt(
    mean((validation$price - predicted)^2)
  )
}

tree_validation <- data.frame(
  Depth = depths,
  RMSE = tree_rmse
)

tree_validation

best_depth <- depths[which.min(tree_rmse)]

best_depth

# Fitting regression tree using selected depth

model_tree <- rpart(
  formula_expanded,
  data = train,
  method = "anova",
  control = rpart.control(
    maxdepth = best_depth,
    cp = 0.001,
    xval = 0
  )
)


# ---------------------------------------------- Random forest

model_rf <- ranger(
  formula_expanded,
  data = train,
  num.trees = 100,
  mtry = 3,
  min.node.size = 100,
  importance = "permutation",
  respect.unordered.factors = "order",
  seed = 123
)


# ==================================================================
# Model Validation
# ==================================================================

# ---------------------------------------------- Generating validation predictions

validation$pred_baseline <- baseline

validation$pred_lm <- predict(
  model_lm,
  newdata = validation
)

validation$pred_tree <- predict(
  model_tree,
  newdata = validation
)

validation$pred_rf <- predict(
  model_rf,
  data = validation
)$predictions

# ---------------------------------------------- Comparing validation performance

validation_results <- rbind(
  metrics(validation$price, validation$pred_baseline),
  metrics(validation$price, validation$pred_lm),
  metrics(validation$price, validation$pred_tree),
  metrics(validation$price, validation$pred_rf)
)

rownames(validation_results) <- c(
  "Baseline",
  "Linear Regression",
  "Regression Tree",
  "Random Forest"
)

round(validation_results, 4)

# ---------------------------------------------- Freeing memory

rm(model_lm, model_tree, model_rf, tree)

gc()


# ==================================================================
# Final Model Fitting
# ==================================================================

# ---------------------------------------------- Combining training and validation data

development <- df %>%
  filter(year <= 2025)

dim(development)

# ---------------------------------------------- Baseline

baseline <- mean(development$price)

baseline

# ---------------------------------------------- Multiple linear regression

final_lm <- lm(
  formula_expanded,
  data = development
)

# ---------------------------------------------- Regression tree

final_tree <- rpart(
  formula_expanded,
  data = development,
  method = "anova",
  control = rpart.control(
    maxdepth = best_depth,
    cp = 0.001,
    xval = 0
  )
)

# ---------------------------------------------- Expanded random forest

final_rf <- ranger(
  formula_expanded,
  data = development,
  num.trees = 100,
  mtry = 3,
  min.node.size = 100,
  importance = "permutation",
  respect.unordered.factors = "order",
  seed = 123
)

# ---------------------------------------------- Basic random forest

# Investigating the value of including active ingredient and strength

final_rf_basic <- ranger(
  formula_basic,
  data = development,
  num.trees = 100,
  mtry = 3,
  min.node.size = 100,
  importance = "permutation",
  respect.unordered.factors = "order",
  seed = 123
)


# ==================================================================
# Final Model Evaluation
# ==================================================================

# ---------------------------------------------- Generating testing predictions

test$pred_baseline <- baseline

test$pred_lm <- predict(
  final_lm,
  newdata = test
)

test$pred_tree <- predict(
  final_tree,
  newdata = test
)

test$pred_rf <- predict(
  final_rf,
  data = test
)$predictions

test$pred_rf_basic <- predict(
  final_rf_basic,
  data = test
)$predictions

# ---------------------------------------------- Checking predictions

stopifnot(
  all(is.finite(test$pred_lm)),
  all(is.finite(test$pred_tree)),
  all(is.finite(test$pred_rf)),
  all(is.finite(test$pred_rf_basic))
)

# ---------------------------------------------- Comparing model performance

test_results <- rbind(
  metrics(test$price, test$pred_baseline),
  metrics(test$price, test$pred_lm),
  metrics(test$price, test$pred_tree),
  metrics(test$price, test$pred_rf)
)

rownames(test_results) <- c(
  "Baseline",
  "Linear Regression",
  "Regression Tree",
  "Random Forest"
)

round(test_results, 4)

# ---------------------------------------------- Improvement over baseline

test_results$MAE_Improvement <- 100 *
  (test_results$MAE[1] - test_results$MAE) /
  test_results$MAE[1]

test_results$RMSE_Improvement <- 100 *
  (test_results$RMSE[1] - test_results$RMSE) /
  test_results$RMSE[1]

round(test_results, 4)

# ---------------------------------------------- Visualizing model performance

performance <- test_results %>%
  rownames_to_column("Model")

ggplot(
  performance,
  aes(
    x = reorder(Model, -MAE),
    y = MAE,
    fill = Model == "Random Forest"
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = scales::dollar(MAE)),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = c(
      "FALSE" = "gray60",
      "TRUE" = "steelblue"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Predictive Performance by Model",
    subtitle = "Lower mean absolute error indicates better predictive performance",
    x = NULL,
    y = "Mean Absolute Error ($ per Unit)",
    caption = paste(
      "All models evaluated on the same",
      format(nrow(test), big.mark = ","),
      "testing observations from 2026."
    )
  ) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

# ---------------------------------------------- Basic vs expanded random forest

rf_comparison <- rbind(
  metrics(test$price, test$pred_rf_basic),
  metrics(test$price, test$pred_rf)
)

rownames(rf_comparison) <- c(
  "Basic",
  "Expanded"
)

round(rf_comparison, 4)

# Percentage reduction in MAE

100 * (rf_comparison$MAE[1] - rf_comparison$MAE[2]) /
  rf_comparison$MAE[1]

# Percentage reduction in RMSE

100 * (rf_comparison$RMSE[1] - rf_comparison$RMSE[2]) /
  rf_comparison$RMSE[1]


# ==================================================================
# Model Interpretation
# ==================================================================

# ---------------------------------------------- Multiple linear regression

coefficients <- coef(final_lm)

# Coefficients for predictors other than ingredient

coefficients[
  !grepl("^ingredient_group", names(coefficients))
]

# Example ingredient coefficients

head(
  coefficients[
    grepl("^ingredient_group", names(coefficients))
  ],
  10
)

summary(final_lm)$r.squared

summary(final_lm)$adj.r.squared


# ---------------------------------------------- Regression tree

# Shortening labels containing long lists of ingredients

short_labels <- function(x, labs, digits, varlen, faclen) {
  
  labs[grepl("ingredient_group", labs)] <-
    "Ingredient in selected group"
  
  labs
}

rpart.plot(
  final_tree,
  type = 2,
  extra = 101,
  split.fun = short_labels,
  fallen.leaves = TRUE,
  box.palette = "Blues",
  shadow.col = 0,
  digits = 3,
  main = "Regression Tree for Acquisition Cost"
)

# Complete splitting rules

summary(final_tree)


# ---------------------------------------------- Random forest variable importance

final_rf$variable.importance

importance <- data.frame(
  Predictor = names(final_rf$variable.importance),
  Importance = as.numeric(final_rf$variable.importance)
)

importance$Predictor <- recode(
  importance$Predictor,
  classification = "Classification",
  otc = "OTC Status",
  product_age = "Product Age",
  dosage_group = "Dosage Form",
  release_type = "Release Type",
  ingredient_group = "Active Ingredient",
  strength_mg = "Strength"
)

ggplot(
  importance,
  aes(
    x = reorder(Predictor, Importance),
    y = Importance,
    fill = Predictor %in% c(
      "Active Ingredient",
      "Strength"
    )
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = round(Importance, 1)),
    hjust = -0.15
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "FALSE" = "gray60",
      "TRUE" = "steelblue"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Random Forest Variable Importance",
    subtitle = "Blue bars indicate the two additional predictors",
    x = NULL,
    y = "Permutation Importance",
    caption = paste(
      "Importance measures predictive contribution,",
      "not the direction or magnitude of a causal effect."
    )
  ) +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank()
  )


# ==================================================================
# Model Diagnostics
# ==================================================================

# ---------------------------------------------- Sampling regression diagnostics

set.seed(123)

diagnostic_sample <- sample(
  seq_len(nrow(development)),
  5000
)

fitted_values <- fitted(final_lm)[diagnostic_sample]

residual_values <- residuals(final_lm)[diagnostic_sample]

diagnostics <- data.frame(
  Fitted = fitted_values,
  Residual = residual_values
)

# ---------------------------------------------- Residuals versus fitted values

ggplot(
  diagnostics,
  aes(x = Fitted, y = Residual)
) +
  geom_point(
    alpha = 0.25,
    size = 0.9,
    color = "steelblue"
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    color = "black",
    linewidth = 0.8
  ) +
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Residuals vs Fitted Values",
    subtitle = "Multiple linear regression",
    x = "Fitted Acquisition Cost ($ per Unit)",
    y = "Residual ($ per Unit)",
    caption = paste(
      "5,000 randomly sampled development observations.",
      "\nResidual = observed cost minus fitted cost.",
      "\nSolid line represents the smoothed residual trend."
    )
  )

# ---------------------------------------------- Normal Q-Q plot

ggplot(
  diagnostics,
  aes(sample = Residual)
) +
  stat_qq(
    alpha = 0.25,
    size = 0.9,
    color = "steelblue"
  ) +
  stat_qq_line(
    color = "black",
    linetype = "dashed"
  ) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Normal Q-Q Plot",
    subtitle = "Multiple linear regression residuals",
    x = "Theoretical Normal Quantiles",
    y = "Observed Residual Quantiles ($)",
    caption = paste(
      "5,000 randomly sampled development observations.",
      "\nDepartures from the reference line indicate departures from normality."
    )
  )

# ---------------------------------------------- Checking negative predictions

sum(test$pred_lm < 0)

100 * mean(test$pred_lm < 0)


# ==================================================================
# Error Analysis
# ==================================================================

# ---------------------------------------------- Calculating absolute prediction errors

test <- test %>%
  mutate(
    error_baseline = abs(price - pred_baseline),
    error_lm = abs(price - pred_lm),
    error_tree = abs(price - pred_tree),
    error_rf = abs(price - pred_rf),
    error_rf_basic = abs(price - pred_rf_basic)
  )

# ---------------------------------------------- Error by rate-setting classification

classification_errors <- test %>%
  group_by(classification) %>%
  summarize(
    n = n(),
    mean_price = mean(price),
    MAE_baseline = mean(error_baseline),
    MAE_lm = mean(error_lm),
    MAE_tree = mean(error_tree),
    MAE_rf = mean(error_rf),
    MAE_rf_basic = mean(error_rf_basic),
    .groups = "drop"
  )

classification_errors

# ---------------------------------------------- Visualizing errors by classification

set.seed(123)

error_sample <- test %>%
  group_by(classification) %>%
  slice_sample(n = 2000) %>%
  ungroup()

ggplot(
  test,
  aes(
    x = classification,
    y = error_rf,
    color = classification
  )
) +
  geom_jitter(
    data = error_sample,
    width = 0.20,
    height = 0,
    alpha = 0.15,
    size = 0.8
  ) +
  geom_boxplot(
    aes(fill = classification),
    width = 0.25,
    alpha = 0.20,
    outlier.shape = NA
  ) +
  geom_point(
    data = classification_errors,
    aes(y = MAE_rf),
    shape = 18,
    size = 4,
    color = "black"
  ) +
  geom_text(
    data = classification_errors,
    aes(
      y = MAE_rf,
      label = paste(
        "MAE:",
        scales::dollar(MAE_rf)
      )
    ),
    nudge_x = 0.25,
    hjust = 0,
    color = "black",
    size = 3.5
  ) +
  scale_color_manual(
    values = classification_colors
  ) +
  scale_fill_manual(
    values = classification_colors
  ) +
  scale_y_continuous(
    trans = scales::pseudo_log_trans(
      sigma = 0.01,
      base = 10
    ),
    labels = scales::label_dollar()
  ) +
  scale_x_discrete(
    expand = expansion(add = c(0.5, 0.9))
  ) +
  labs(
    title = "Random Forest Prediction Error by Classification",
    x = "NADAC Rate-Setting Classification",
    y = "Absolute Prediction Error ($, Pseudo-Log Scale)",
    caption = paste(
      "Points represent up to 2,000 observations per classification.",
      "\nBoxplots represent all testing observations.",
      "\nBlack diamonds indicate mean absolute error."
    )
  ) +
  theme(
    legend.position = "none"
  )

# ---------------------------------------------- Error by ingredient grouping

ingredient_errors <- test %>%
  group_by(Other = ingredient_group == "Other") %>%
  summarize(
    n = n(),
    mean_price = mean(price),
    MAE_basic = mean(error_rf_basic),
    MAE_expanded = mean(error_rf),
    .groups = "drop"
  )

ingredient_errors

# ---------------------------------------------- Visualizing errors by ingredient grouping

ingredient_error_plot <- ingredient_errors %>%
  mutate(
    Group = if_else(
      Other,
      "Other Ingredients",
      "Individually Represented Ingredients"
    )
  ) %>%
  select(
    Group,
    Basic = MAE_basic,
    Expanded = MAE_expanded
  ) %>%
  pivot_longer(
    cols = c(Basic, Expanded),
    names_to = "Model",
    values_to = "MAE"
  ) %>%
  mutate(
    Model = factor(
      Model,
      levels = c("Basic", "Expanded")
    )
  )

ggplot(
  ingredient_error_plot,
  aes(
    x = Group,
    y = MAE,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.65
  ) +
  geom_text(
    aes(label = scales::dollar(MAE)),
    position = position_dodge(width = 0.8),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = model_colors,
    labels = c(
      "Without Ingredient and Strength",
      "With Ingredient and Strength"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  scale_x_discrete(
    labels = c(
      "Individually Represented Ingredients" =
        "Individually Represented\nIngredients",
      "Other Ingredients" =
        "Other Ingredients"
    )
  ) +
  labs(
    title = "Prediction Improvement by Ingredient Grouping",
    x = NULL,
    y = "Mean Absolute Error ($ per Unit)",
    fill = NULL,
    caption = "Both models evaluated on the same 2026 testing observations."
  ) +
  theme(
    panel.grid.major.x = element_blank()
  )

# ---------------------------------------------- Actual versus predicted costs

set.seed(123)

prediction_sample <- test %>%
  slice_sample(n = 5000) %>%
  select(
    price,
    Basic = pred_rf_basic,
    Expanded = pred_rf
  ) %>%
  pivot_longer(
    cols = -price,
    names_to = "Predictors",
    values_to = "Predicted"
  ) %>%
  mutate(
    Predictors = factor(
      Predictors,
      levels = c("Basic", "Expanded")
    )
  )

# Using identical horizontal and vertical scales
# to enable direct comparison between models.

prediction_limits <- range(
  prediction_sample$price,
  prediction_sample$Predicted
)

prediction_labels <- c(
  Basic = paste0(
    "Without Ingredient and Strength\nMAE = ",
    scales::dollar(rf_comparison["Basic", "MAE"])
  ),
  Expanded = paste0(
    "With Ingredient and Strength\nMAE = ",
    scales::dollar(rf_comparison["Expanded", "MAE"])
  )
)

ggplot(
  prediction_sample,
  aes(
    x = price,
    y = Predicted,
    color = Predictors
  )
) +
  geom_point(
    alpha = 0.25,
    size = 1
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "black",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ Predictors,
    labeller = as_labeller(prediction_labels)
  ) +
  scale_color_manual(
    values = model_colors
  ) +
  scale_x_log10(
    labels = scales::label_dollar(),
    limits = prediction_limits
  ) +
  scale_y_log10(
    labels = scales::label_dollar(),
    limits = prediction_limits
  ) +
  coord_equal() +
  labs(
    title = "Actual vs Predicted Acquisition Costs",
    subtitle = "Comparing random forests with and without ingredient and strength",
    x = "Actual Acquisition Cost per Unit ($, Log Scale)",
    y = "Predicted Acquisition Cost per Unit ($, Log Scale)",
    caption = paste(
      "Both panels display the same 5,000 randomly sampled testing observations.",
      "\nDashed line represents perfect prediction.",
      "\nMAE is calculated using all testing observations."
    )
  ) +
  theme(
    legend.position = "none"
  )


# ==================================================================
# Uncertainty Analysis
# ==================================================================

# Paired bootstrap of MAE improvement
# Resampling pharmaceutical packages rather than individual rows

# ---------------------------------------------- Summarizing package-level errors

package_errors <- test %>%
  group_by(ndc) %>%
  summarize(
    n = n(),
    basic_error = sum(error_rf_basic),
    expanded_error = sum(error_rf),
    .groups = "drop"
  )

# ---------------------------------------------- Bootstrap resampling

set.seed(123)

bootstrap_difference <- numeric(500)

for (i in 1:500) {
  
  sampled <- package_errors %>%
    slice_sample(
      n = nrow(package_errors),
      replace = TRUE
    )
  
  bootstrap_difference[i] <-
    sum(sampled$basic_error - sampled$expanded_error) /
    sum(sampled$n)
}

# ---------------------------------------------- Estimating MAE improvement

observed_difference <-
  mean(test$error_rf_basic) -
  mean(test$error_rf)

CI <- quantile(
  bootstrap_difference,
  c(0.025, 0.975)
)

observed_difference

sd(bootstrap_difference)

CI

# ---------------------------------------------- Visualizing bootstrap distribution

bootstrap_df <- data.frame(
  Improvement = bootstrap_difference
)

ggplot(
  bootstrap_df,
  aes(x = Improvement)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = observed_difference,
    linewidth = 1
  ) +
  geom_vline(
    xintercept = as.numeric(CI),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Bootstrap Distribution of MAE Improvement",
    subtitle = paste0(
      "Observed reduction: ",
      scales::dollar(observed_difference),
      " | 95% CI: ",
      scales::dollar(CI[1]),
      " to ",
      scales::dollar(CI[2])
    ),
    x = "Reduction in Mean Absolute Error ($ per Unit)",
    y = "Number of Bootstrap Samples",
    caption = paste(
      "500 paired bootstrap samples resampling package NDCs.",
      "\nSolid line indicates the observed reduction in MAE.",
      "\nDashed lines indicate the 95% percentile confidence interval."
    )
  )


# ==================================================================
# Temporal Analysis
# ==================================================================

# ---------------------------------------------- Monthly acquisition costs

monthly_prices <- df %>%
  group_by(month, classification) %>%
  summarize(
    n = n(),
    median_price = median(price),
    Q1 = quantile(price, 0.25),
    Q3 = quantile(price, 0.75),
    .groups = "drop"
  )

monthly_prices

# ---------------------------------------------- Sampling monthly observations

set.seed(123)

monthly_sample <- df %>%
  group_by(month, classification) %>%
  slice_sample(n = 50) %>%
  ungroup()

# ---------------------------------------------- Visualizing acquisition costs over time

ggplot(
  monthly_prices,
  aes(
    x = month,
    y = median_price,
    color = classification,
    fill = classification
  )
) +
  geom_point(
    data = monthly_sample,
    aes(y = price),
    alpha = 0.12,
    size = 0.7
  ) +
  geom_ribbon(
    aes(
      ymin = Q1,
      ymax = Q3
    ),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(
    values = classification_colors
  ) +
  scale_fill_manual(
    values = classification_colors
  ) +
  scale_y_log10(
    labels = scales::label_dollar()
  ) +
  scale_x_date(
    date_breaks = "6 months",
    date_labels = "%b %Y"
  ) +
  labs(
    title = "Acquisition Cost Over Time",
    subtitle = "Monthly medians and interquartile ranges by classification",
    x = "Reporting Month",
    y = "Acquisition Cost per Unit ($, Log Scale)",
    color = "Classification",
    fill = "Classification",
    caption = paste(
      "Points represent up to 50 sampled observations per month and classification.",
      "\nLines indicate monthly medians.",
      "\nShaded regions indicate the middle 50% of acquisition costs."
    )
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )


# ==================================================================
# Final Results
# ==================================================================

round(validation_results, 4)

round(test_results, 4)

round(rf_comparison, 4)

classification_errors

ingredient_errors

observed_difference

CI


# ==================================================================
# Preparing Prediction Game Data for Shiny
# ==================================================================

# Saving actual testing observations and their corresponding
# predictions from both fitted random forests.

game_data <- test %>%
  select(
    ndc_description,
    active_ingredient,
    strength_mg,
    classification,
    otc,
    dosage_group,
    release_type,
    product_age,
    price,
    pred_rf_basic,
    pred_rf
  )

saveRDS(
  game_data,
  "data/game_data.rds"
)

# ---------------------------------------------- Recording package versions

sessionInfo()