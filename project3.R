# Project 3
# Customer Segmentation, Retention Modeling, and Marketing Allocation


# ---------------------------------------------------------
# Load packages and data
# ---------------------------------------------------------

library(completejourney)
library(tidyverse)
library(tidymodels)
library(factoextra)

data(demographics)
data(transactions_sample)
data(products)


# ---------------------------------------------------------
# Inspect the datasets
# ---------------------------------------------------------

glimpse(transactions_sample)
glimpse(demographics)
glimpse(products)

head(transactions_sample)
head(demographics)
head(products)

range(transactions_sample$transaction_timestamp)


# ---------------------------------------------------------
# Create feature and holdout periods
# ---------------------------------------------------------

# Feature period: January 1 through September 30, 2017
# These transactions are used to create customer features.
feature_transactions <- transactions_sample |>
  filter(format(transaction_timestamp, "%Y-%m-%d") <= "2017-09-30")

# Holdout period: October 1 through December 31, 2017
# These transactions are used to determine whether a customer returned.
holdout_transactions <- transactions_sample |>
  filter(format(transaction_timestamp, "%Y-%m-%d") >= "2017-10-01")


# ---------------------------------------------------------
# Create retention outcome
# ---------------------------------------------------------

# Each household appearing in the holdout period returned at least once.
retention_data <- holdout_transactions |>
  distinct(household_id) |>
  mutate(retained = 1)


# ---------------------------------------------------------
# Check the time split
# ---------------------------------------------------------

range(feature_transactions$transaction_timestamp)
range(holdout_transactions$transaction_timestamp)

n_distinct(feature_transactions$household_id)
n_distinct(holdout_transactions$household_id)

head(retention_data)


# ---------------------------------------------------------
# Build customer-level behavioral features
# ---------------------------------------------------------

customer_features <- feature_transactions |>
  group_by(household_id) |>
  summarise(
    
    # Days since the household's most recent purchase
    # as of September 30, 2017
    recency = as.numeric(
      as.Date("2017-09-30") -
        as.Date(format(max(transaction_timestamp), "%Y-%m-%d"))
    ),
    
    # Number of unique shopping transactions
    frequency = n_distinct(basket_id),
    
    # Total amount spent during the feature period
    monetary = sum(sales_value, na.rm = TRUE),
    
    # Average amount spent per shopping transaction
    avg_basket = monetary / frequency,
    
    .groups = "drop"
  )


# Check customer-level behavioral features
glimpse(customer_features)
head(customer_features)
nrow(customer_features)


# ---------------------------------------------------------
# Add product information to feature-period transactions
# ---------------------------------------------------------

feature_with_products <- feature_transactions |>
  left_join(
    products |>
      select(
        product_id,
        product_category,
        department,
        brand
      ),
    by = "product_id"
  )


# ---------------------------------------------------------
# Create product-level customer features
# ---------------------------------------------------------

product_features <- feature_with_products |>
  group_by(household_id) |>
  summarise(
    
    # Number of different products purchased
    product_diversity = n_distinct(product_id),
    
    # Number of different product categories purchased
    category_count = n_distinct(
      product_category,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


# Check product features
head(product_features)


# ---------------------------------------------------------
# Combine behavioral and product features
# ---------------------------------------------------------

customer_features <- customer_features |>
  left_join(
    product_features,
    by = "household_id"
  )


# Check combined customer features
glimpse(customer_features)
nrow(customer_features)


# ---------------------------------------------------------
# Add household demographics
# ---------------------------------------------------------

customer_data <- customer_features |>
  left_join(
    demographics,
    by = "household_id"
  )


# Check data after demographic join
glimpse(customer_data)


# ---------------------------------------------------------
# Add retention outcome
# ---------------------------------------------------------

customer_data <- customer_data |>
  left_join(
    retention_data,
    by = "household_id"
  ) |>
  mutate(
    retained = replace_na(retained, 0)
  )


# ---------------------------------------------------------
# Check final customer-level dataset
# ---------------------------------------------------------

glimpse(customer_data)

nrow(customer_data)

table(customer_data$retained)

head(customer_data)

# Check missing values
colSums(is.na(customer_data))

# Summarize numerical customer features
customer_data |>
  select(
    recency,
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    category_count
  ) |>
  summary()
summary(customer_data$recency)

# ---------------------------------------------------------
# PCA: Prepare behavioral variables
# ---------------------------------------------------------

pca_data <- customer_data |>
  select(
    recency,
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    category_count
  )
glimpse(pca_data)

# ---------------------------------------------------------
# Run PCA
# ---------------------------------------------------------

pca_result <- prcomp(
  pca_data,
  center = TRUE,
  scale. = TRUE
)
summary(pca_result)
pca_result$rotation
fviz_eig(
  pca_result,
  addlabels = TRUE
)
# ---------------------------------------------------------
# Add PCA scores to customer data
# ---------------------------------------------------------

pca_scores <- as_tibble(pca_result$x) |>
  select(PC1, PC2, PC3)

customer_data <- bind_cols(
  customer_data,
  pca_scores
)

glimpse(customer_data)

# ---------------------------------------------------------
# K-means: Prepare PCA scores for clustering
# ---------------------------------------------------------

cluster_data <- customer_data |>
  select(PC1, PC2, PC3)

glimpse(cluster_data)

# ---------------------------------------------------------
# Compare number of clusters: Elbow method
# ---------------------------------------------------------

set.seed(4160)

fviz_nbclust(
  cluster_data,
  kmeans,
  method = "wss",
  k.max = 6,
  nstart = 25
)

# ---------------------------------------------------------
# Compare number of clusters: Silhouette method
# ---------------------------------------------------------

set.seed(4160)

fviz_nbclust(
  cluster_data,
  kmeans,
  method = "silhouette",
  k.max = 6,
  nstart = 25
)

# ---------------------------------------------------------
# Compare k-means solutions
# ---------------------------------------------------------

set.seed(4160)

k2 <- kmeans(
  cluster_data,
  centers = 2,
  nstart = 25
)

k3 <- kmeans(
  cluster_data,
  centers = 3,
  nstart = 25
)

k4 <- kmeans(
  cluster_data,
  centers = 4,
  nstart = 25
)

k5 <- kmeans(
  cluster_data,
  centers = 5,
  nstart = 25
)
# ---------------------------------------------------------
# Check cluster sizes
# ---------------------------------------------------------

table(k2$cluster)
table(k3$cluster)
table(k4$cluster)
table(k5$cluster)


# ---------------------------------------------------------
# Create a function to profile each cluster solution
# ---------------------------------------------------------

profile_clusters <- function(data, clusters) {
  
  data |>
    mutate(cluster = factor(clusters)) |>
    group_by(cluster) |>
    summarise(
      customers = n(),
      percent_customers = round(n() / nrow(data) * 100, 1),
      recency = round(mean(recency), 1),
      frequency = round(mean(frequency), 1),
      monetary = round(mean(monetary), 2),
      avg_basket = round(mean(avg_basket), 2),
      product_diversity = round(mean(product_diversity), 1),
      category_count = round(mean(category_count), 1),
      return_rate = round(mean(retained), 3),
      .groups = "drop"
    )
}


# ---------------------------------------------------------
# Profile k = 2, 3, 4, and 5
# ---------------------------------------------------------

profile_k2 <- profile_clusters(
  customer_data,
  k2$cluster
)

profile_k3 <- profile_clusters(
  customer_data,
  k3$cluster
)

profile_k4 <- profile_clusters(
  customer_data,
  k4$cluster
)

profile_k5 <- profile_clusters(
  customer_data,
  k5$cluster
)


# ---------------------------------------------------------
# View cluster profiles
# ---------------------------------------------------------

print(profile_k2, width = Inf)
print(profile_k3, width = Inf)
print(profile_k4, width = Inf)
print(profile_k5, width = Inf)

# ---------------------------------------------------------
# Check stability of k = 4 and k = 5
# ---------------------------------------------------------

seeds <- c(100, 200, 300, 400, 500)

stability_results <- tibble(
  seed = seeds,
  k4_total_withinss = NA_real_,
  k5_total_withinss = NA_real_
)

for (i in seq_along(seeds)) {
  
  set.seed(seeds[i])
  
  temp_k4 <- kmeans(
    cluster_data,
    centers = 4,
    nstart = 25
  )
  
  temp_k5 <- kmeans(
    cluster_data,
    centers = 5,
    nstart = 25
  )
  
  stability_results$k4_total_withinss[i] <-
    temp_k4$tot.withinss
  
  stability_results$k5_total_withinss[i] <-
    temp_k5$tot.withinss
}

stability_results

# ---------------------------------------------------------
# Final k-means solution: k = 5
# ---------------------------------------------------------

# Use the k = 5 solution already evaluated above
final_kmeans <- k5

# Add final cluster assignment to each customer
customer_data <- customer_data |>
  mutate(
    cluster = factor(final_kmeans$cluster)
  )

# Check cluster assignments
table(customer_data$cluster)

# ---------------------------------------------------------
# Create meaningful business segment labels
# ---------------------------------------------------------

customer_data <- customer_data |>
  mutate(
    segment = case_when(
      cluster == "1" ~ "Infrequent Large-Basket Customers",
      cluster == "2" ~ "VIP Loyal Customers",
      cluster == "3" ~ "Lapsed Low-Engagement Customers",
      cluster == "4" ~ "High-Value Engaged Customers",
      cluster == "5" ~ "Occasional Customers"
    )
  )

table(customer_data$segment)

# ---------------------------------------------------------
# Final customer segmentation table
# ---------------------------------------------------------

segment_summary <- customer_data |>
  group_by(cluster, segment) |>
  summarise(
    customers = n(),
    percent_customers = round(n() / nrow(customer_data) * 100, 1),
    mean_recency = round(mean(recency), 1),
    mean_frequency = round(mean(frequency), 1),
    mean_monetary = round(mean(monetary), 2),
    mean_avg_basket = round(mean(avg_basket), 2),
    mean_product_diversity = round(mean(product_diversity), 1),
    mean_category_count = round(mean(category_count), 1),
    return_rate = round(mean(retained) * 100, 1),
    .groups = "drop"
  )

print(segment_summary, width = Inf)

# ---------------------------------------------------------
# Logistic regression: Prepare outcome
# ---------------------------------------------------------

model_data <- customer_data |>
  mutate(
    retained = factor(
      retained,
      levels = c(1, 0),
      labels = c("Yes", "No")
    )
  )

table(model_data$retained)

# ---------------------------------------------------------
# Create training and testing sets
# ---------------------------------------------------------

set.seed(4160)

data_split <- initial_split(
  model_data,
  prop = 0.80,
  strata = retained
)

train_data <- training(data_split)
test_data <- testing(data_split)

nrow(train_data)
nrow(test_data)

prop.table(table(train_data$retained))
prop.table(table(test_data$retained))

# ---------------------------------------------------------
# Fit baseline logistic regression model
# ---------------------------------------------------------

logistic_model <- logistic_reg() |>
  set_engine("glm") |>
  set_mode("classification")

logistic_fit <- logistic_model |>
  fit(
    retained ~ recency +
      frequency +
      monetary +
      avg_basket +
      product_diversity +
      category_count,
    data = train_data
  )

logistic_fit

tidy(logistic_fit)


# ---------------------------------------------------------
# Make predictions on test data
# ---------------------------------------------------------

test_predictions <- predict(
  logistic_fit,
  new_data = test_data,
  type = "prob"
) |>
  bind_cols(
    predict(
      logistic_fit,
      new_data = test_data,
      type = "class"
    )
  ) |>
  bind_cols(
    test_data |>
      select(retained, segment)
  )

head(test_predictions)

# ---------------------------------------------------------
# Confusion matrix
# ---------------------------------------------------------

conf_mat(
  test_predictions,
  truth = retained,
  estimate = .pred_class
)
# ---------------------------------------------------------
# Classification metrics
# ---------------------------------------------------------

classification_metrics <- metric_set(
  accuracy,
  sens,
  spec,
  precision
)

classification_metrics(
  test_predictions,
  truth = retained,
  estimate = .pred_class
)
# ---------------------------------------------------------
# ROC-AUC
# ---------------------------------------------------------

roc_auc(
  test_predictions,
  truth = retained,
  .pred_Yes
)
# ---------------------------------------------------------
# ROC curve
# ---------------------------------------------------------

roc_curve(
  test_predictions,
  truth = retained,
  .pred_Yes
) |>
  autoplot()

# ---------------------------------------------------------
# Compare probability cutoffs
# ---------------------------------------------------------

cutoff_results <- map_dfr(
  c(0.50, 0.60, 0.70, 0.80, 0.90),
  function(cutoff) {
    
    cutoff_predictions <- test_predictions |>
      mutate(
        predicted_class = factor(
          if_else(
            .pred_Yes >= cutoff,
            "Yes",
            "No"
          ),
          levels = c("Yes", "No")
        )
      )
    
    tibble(
      cutoff = cutoff,
      
      sensitivity = sens(
        cutoff_predictions,
        truth = retained,
        estimate = predicted_class
      )$.estimate,
      
      specificity = spec(
        cutoff_predictions,
        truth = retained,
        estimate = predicted_class
      )$.estimate,
      
      precision = precision(
        cutoff_predictions,
        truth = retained,
        estimate = predicted_class
      )$.estimate,
      
      accuracy = accuracy(
        cutoff_predictions,
        truth = retained,
        estimate = predicted_class
      )$.estimate
    )
  }
)

cutoff_results

# ---------------------------------------------------------
# Check model calibration
# ---------------------------------------------------------

calibration_data <- test_predictions |>
  mutate(
    probability_group = ntile(.pred_Yes, 10)
  ) |>
  group_by(probability_group) |>
  summarise(
    mean_predicted_probability = mean(.pred_Yes),
    actual_return_rate = mean(retained == "Yes"),
    customers = n(),
    .groups = "drop"
  )

calibration_data

# ---------------------------------------------------------
# Calibration plot
# ---------------------------------------------------------

ggplot(
  calibration_data,
  aes(
    x = mean_predicted_probability,
    y = actual_return_rate
  )
) +
  geom_point(size = 3) +
  geom_line() +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed"
  ) +
  labs(
    title = "Calibration of Predicted Return Probabilities",
    x = "Mean Predicted Probability",
    y = "Actual Return Rate"
  ) +
  theme_minimal()

# ---------------------------------------------------------
# Evaluate model performance by customer segment
# ---------------------------------------------------------

segment_model_performance <- test_predictions |>
  group_by(segment) |>
  summarise(
    customers = n(),
    
    actual_return_rate =
      round(mean(retained == "Yes"), 3),
    
    mean_predicted_probability =
      round(mean(.pred_Yes), 3),
    
    accuracy =
      round(mean(.pred_class == retained), 3),
    
    .groups = "drop"
  )

print(segment_model_performance, width = Inf)

# ---------------------------------------------------------
# Compare logistic regression models
# ---------------------------------------------------------

# Model 2: PCA scores only
pca_logistic_fit <- logistic_model |>
  fit(
    retained ~ PC1 + PC2 + PC3,
    data = train_data
  )


# Model 3: PCA scores plus customer cluster
pca_cluster_fit <- logistic_model |>
  fit(
    retained ~ PC1 + PC2 + PC3 + cluster,
    data = train_data
  )
# Original behavioral model
baseline_prob <- predict(
  logistic_fit,
  new_data = test_data,
  type = "prob"
)

# PCA model
pca_prob <- predict(
  pca_logistic_fit,
  new_data = test_data,
  type = "prob"
)

# PCA + cluster model
pca_cluster_prob <- predict(
  pca_cluster_fit,
  new_data = test_data,
  type = "prob"
)
# ---------------------------------------------------------
# Compare model ROC-AUC
# ---------------------------------------------------------

model_comparison <- tibble(
  model = c(
    "Original behavioral variables",
    "PCA scores",
    "PCA scores + cluster"
  ),
  
  roc_auc = c(
    
    roc_auc(
      bind_cols(test_data |> select(retained), baseline_prob),
      truth = retained,
      .pred_Yes
    )$.estimate,
    
    roc_auc(
      bind_cols(test_data |> select(retained), pca_prob),
      truth = retained,
      .pred_Yes
    )$.estimate,
    
    roc_auc(
      bind_cols(test_data |> select(retained), pca_cluster_prob),
      truth = retained,
      .pred_Yes
    )$.estimate
  )
)

model_comparison
# ---------------------------------------------------------
# Check correlations among behavioral predictors
# ---------------------------------------------------------

correlation_matrix <- customer_data |>
  select(
    recency,
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    category_count
  ) |>
  cor()

round(correlation_matrix, 2)
# ---------------------------------------------------------
# Final logistic regression model
# ---------------------------------------------------------

# PCA model selected because it provides similar/slightly
# better predictive performance with fewer correlated predictors.

final_logistic_fit <- logistic_model |>
  fit(
    retained ~ PC1 + PC2 + PC3,
    data = model_data
  )


# ---------------------------------------------------------
# Predict return probability for all customers
# ---------------------------------------------------------

final_probabilities <- predict(
  final_logistic_fit,
  new_data = model_data,
  type = "prob"
)

customer_data <- customer_data |>
  mutate(
    predicted_return = final_probabilities$.pred_Yes
  )


# Check predicted probabilities
summary(customer_data$predicted_return)
# ---------------------------------------------------------
# Predicted return probability by segment
# ---------------------------------------------------------

segment_predictions <- customer_data |>
  group_by(segment) |>
  summarise(
    customers = n(),
    predicted_return_rate =
      round(mean(predicted_return) * 100, 1),
    actual_return_rate =
      round(mean(retained) * 100, 1),
    mean_customer_value =
      round(mean(monetary), 2),
    .groups = "drop"
  )

print(segment_predictions, width = Inf)

# ---------------------------------------------------------
# Marketing budget allocation
# ---------------------------------------------------------

budget_allocation <- tibble(
  segment = c(
    "VIP Loyal Customers",
    "High-Value Engaged Customers",
    "Occasional Customers",
    "Infrequent Large-Basket Customers",
    "Lapsed Low-Engagement Customers"
  ),
  
  allocation = c(
    150000,
    250000,
    350000,
    200000,
    50000
  )
)

budget_table <- segment_predictions |>
  left_join(
    budget_allocation,
    by = "segment"
  ) |>
  mutate(
    percent_budget = allocation / 1000000 * 100
  )

print(budget_table, width = Inf)

sum(budget_table$allocation)

# ---------------------------------------------------------
# Add marketing actions and budget justification
# ---------------------------------------------------------

budget_table <- budget_table |>
  mutate(
    marketing_action = case_when(
      segment == "VIP Loyal Customers" ~
        "Loyalty rewards, recognition, early access, and personalized offers",
      
      segment == "High-Value Engaged Customers" ~
        "Cross-selling and personalized offers to increase customer value",
      
      segment == "Occasional Customers" ~
        "Targeted promotions and frequency-building campaigns",
      
      segment == "Infrequent Large-Basket Customers" ~
        "Purchase reminders and incentives to increase shopping frequency",
      
      segment == "Lapsed Low-Engagement Customers" ~
        "Low-cost automated win-back communication"
    ),
    
    justification = case_when(
      segment == "VIP Loyal Customers" ~
        "Highest-value customers but already extremely likely to return, so focus on efficient retention rather than heavy discounts.",
      
      segment == "High-Value Engaged Customers" ~
        "Valuable and highly engaged customers who should be protected while encouraging additional spending.",
      
      segment == "Occasional Customers" ~
        "Largest segment with meaningful return potential and substantial room to increase frequency and customer value.",
      
      segment == "Infrequent Large-Basket Customers" ~
        "Customers make relatively large purchases but shop infrequently, creating an opportunity to increase visit frequency.",
      
      segment == "Lapsed Low-Engagement Customers" ~
        "Low historical value and lower predicted return make expensive marketing difficult to justify."
    )
  )

print(budget_table, width = Inf)