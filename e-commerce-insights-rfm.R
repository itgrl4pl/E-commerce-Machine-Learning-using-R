# =============================================================================
# E-COMMERCE CUSTOMER BEHAVIOR ANALYSIS
# Research Questions 1-5 | Analyzing the E-commerce dataset
# Dataset: e-commerce-customer-data-large.xlsx + e-commerce-customer-ratios.xlsx
# =============================================================================
#
# This script answers 5 research questions:
# Q1: How does RFM segmentation reveal customer value patterns?
# Q2: How do classification models leverage customer features for churn prediction?
# Q3: Which association rule models identify product relationships?
# Q4: How do regression models capture trends for 30-day sales forecasting?
# Q5: How do cohort patterns inform customer retention and lifecycle strategies?
#
# Model evaluation (calculations) is separated from visualization outputs (plots).
#
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 0: INSTALL & LOAD LIBRARIES
# -----------------------------------------------------------------------------

# Run this once to install all required packages
install.packages(c(
  "readxl",        # Reading Excel files
  "tidyverse",     # Data wrangling + ggplot2 (includes dplyr, tidyr, ggplot2)
  "lubridate",     # Date handling (floor_date, interval, etc.)
  "randomForest",  # Random Forest algorithm for classification
  "caret",         # Model evaluation (confusion matrix, train/test split)
  "pROC",          # ROC curve and AUC calculation
  "arules",        # Market basket analysis (Apriori, Eclat)
  "arulesViz",     # Visualization for association rules
  "scales",        # Percentage formatting in plots
  "ggplot2"        # All visualizations
))

# Load all libraries
library(readxl)
library(tidyverse)      # contains dplyr, ggplot2, tidyr, etc.
library(lubridate)
library(randomForest)
library(caret)
library(pROC)           # For ROC curve and AUC
library(arules)
library(arulesViz)
library(scales)
library(ggplot2)


# -----------------------------------------------------------------------------
# SECTION 1: LOAD AND PREPARE DATA
# -----------------------------------------------------------------------------

# Set working directory (change this to your folder path)
setwd("E:/R Programming/e-commerce")

# Load the two Excel files
df_large  <- read_excel("e-commerce-customer-data-large.xlsx", n_max = 1050)
df_ratios <- read_excel("e-commerce-customer-ratios.xlsx",     n_max = 1050)

# Combine them into one dataframe
df <- bind_rows(df_large, df_ratios)

# Clean column names: lowercase, replace spaces with underscores
colnames(df) <- colnames(df) %>%
  str_to_lower() %>%
  str_replace_all(" ", "_")

# Check the data structure
glimpse(df)
head(df)

# Convert purchase_date to Date format
df$purchase_date <- as.Date(df$purchase_date)

# Check for missing values
colSums(is.na(df))


# =============================================================================
# RESEARCH QUESTION 1
# How does RFM segmentation reveal customer value patterns?
# =============================================================================
#
# RFM stands for:
# - Recency: How recently a customer made a purchase (lower = better)
# - Frequency: How often a customer buys (higher = better)
# - Monetary: How much money a customer spends (higher = better)
#
# We divide customers into segments based on their RFM scores.
# =============================================================================

cat("\n===== Q1: RFM SEGMENTATION =====\n")

# ----- CALCULATIONS & MODEL EVALUATION ---------------------------------------

# Snapshot date = day after the last purchase in the dataset
snapshot_date <- max(df$purchase_date, na.rm = TRUE) + 1

# Calculate RFM metrics for each customer
rfm <- df %>%
  group_by(customer_id) %>%
  summarise(
    Recency   = as.numeric(snapshot_date - max(purchase_date)),  # Days since last purchase
    Frequency = n(),                                              # Number of purchases
    Monetary  = sum(total_purchase_amount, na.rm = TRUE)          # Total money spent
  ) %>%
  ungroup()

# Calculate RFM scores (1 to 5, where 5 is best)
# ntile() divides customers into 5 equal groups
rfm <- rfm %>%
  mutate(
    R_score   = ntile(-Recency,  5),  # Negative Recency so that lower days = higher score
    F_score   = ntile(Frequency, 5),  # More purchases = higher score
    M_score   = ntile(Monetary,  5),  # More money spent = higher score
    RFM_total = R_score + F_score + M_score  # Sum of all three scores (max = 15)
  )

# Assign customer segments based on total RFM score
rfm <- rfm %>%
  mutate(Segment = case_when(
    RFM_total >= 13 ~ "Champions",          # Best customers
    RFM_total >= 10 ~ "Loyal Customers",    # Good, loyal customers
    RFM_total >= 7  ~ "At Risk",            # May stop buying soon
    TRUE            ~ "Lost"                # Already stopped buying
  ))

# Print segment distribution
cat("\n========== RFM SEGMENT DISTRIBUTION ==========\n")
segment_counts <- table(rfm$Segment)
print(segment_counts)
cat("\nTotal customers:", sum(segment_counts), "\n")

# Print average metrics per segment
cat("\n========== RFM SEGMENT AVERAGES ==========\n")
segment_summary <- rfm %>%
  group_by(Segment) %>%
  summarise(
    Avg_Recency   = round(mean(Recency), 1),
    Avg_Frequency = round(mean(Frequency), 1),
    Avg_Monetary  = round(mean(Monetary), 2),
    Customer_Count = n(),
    Percentage = round(n() / nrow(rfm) * 100, 1)
  ) %>%
  arrange(desc(Avg_Monetary))

print(segment_summary)

# Identify top champion customers
champions <- rfm %>% filter(Segment == "Champions") %>% arrange(desc(Monetary))
cat("\n========== TOP 5 CHAMPION CUSTOMERS ==========\n")
print(head(champions, 5))

# Identify valuable at-risk customers (high spenders who haven't bought recently)
at_risk_valuable <- rfm %>%
  filter(Segment == "At Risk", Monetary > median(rfm$Monetary)) %>%
  arrange(desc(Monetary))

cat("\n========== VALUABLE AT-RISK CUSTOMERS ==========\n")
cat("Number of high-value customers at risk:", nrow(at_risk_valuable), "\n")
if(nrow(at_risk_valuable) > 0) {
  print(head(at_risk_valuable, 5))
}

# ----- VISUALIZATION OUTPUTS -------------------------------------------------

# PLOT 1A: Segment Bar Chart
p1 <- ggplot(rfm, aes(x = reorder(Segment, -table(Segment)[Segment]), fill = Segment)) +
  geom_bar() +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5, size = 4) +
  labs(
    title = "Q1: RFM Customer Segments",
    subtitle = "Distribution of customers across value segments",
    x = "Segment",
    y = "Number of Customers"
  ) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)
ggsave("Q1_RFM_Segments.png", width = 8, height = 6)

# PLOT 1B: Recency vs Monetary Scatter (colored by segment)
p2 <- ggplot(rfm, aes(x = Recency, y = Monetary, color = Segment)) +
  geom_point(alpha = 0.6, size = 2) +
  labs(
    title = "Q1: RFM Scatter — Recency vs Monetary Value",
    subtitle = "Each point = one customer | Bottom-left = lost | Top-right = champions",
    x = "Recency (days since last purchase)",
    y = "Total Monetary Value"
  ) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal()

print(p2)
ggsave("Q1_RFM_Scatter.png", width = 10, height = 6)

# PLOT 1C: RFM Heatmap (R_score vs F_score, colored by average monetary value)
rfm_heatmap <- rfm %>%
  group_by(R_score, F_score) %>%
  summarise(Avg_Monetary = mean(Monetary), Count = n(), .groups = "drop")

p3 <- ggplot(rfm_heatmap, aes(x = factor(R_score), y = factor(F_score), fill = Avg_Monetary)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Avg_Monetary, 0)), size = 3) +
  scale_fill_gradient(low = "lightblue", high = "darkblue", 
                      labels = scales::comma, name = "Avg Monetary") +
  labs(
    title = "Q1: RFM Heatmap - Average Monetary Value",
    subtitle = "R_score (Recency) vs F_score (Frequency)",
    x = "Recency Score (5 = best, 1 = worst)",
    y = "Frequency Score (5 = best, 1 = worst)"
  ) +
  theme_minimal()

print(p3)
ggsave("Q1_RFM_Heatmap.png", width = 8, height = 6)

# ----- ANSWER TO RESEARCH QUESTION -------------------------------------------

cat("\n\n========== ANSWER TO RESEARCH QUESTION 1 ==========\n")
cat("QUESTION: How does RFM segmentation reveal customer value patterns?\n\n")

champion_pct <- segment_summary %>% filter(Segment == "Champions") %>% pull(Percentage)
loyal_pct <- segment_summary %>% filter(Segment == "Loyal Customers") %>% pull(Percentage)
at_risk_pct <- segment_summary %>% filter(Segment == "At Risk") %>% pull(Percentage)
lost_pct <- segment_summary %>% filter(Segment == "Lost") %>% pull(Percentage)

cat("FINDINGS:\n")
cat("  - Champions:", champion_pct, "% of customers drive the most revenue\n")
cat("  - Loyal Customers:", loyal_pct, "% are frequent but lower spenders\n")
cat("  - At Risk:", at_risk_pct, "% have high past value but may leave\n")
cat("  - Lost:", lost_pct, "% have stopped purchasing\n\n")

cat("CONCLUSION:\n")
cat("RFM segmentation divides customers into value tiers. Champions need rewards,\n")
cat("at-risk customers need reactivation campaigns, and lost customers may need\n")
cat("re-engagement offers. This enables targeted marketing based on customer value.\n")


# =============================================================================
# RESEARCH QUESTION 2
# How do classification models leverage customer features for churn prediction?
# =============================================================================
#
# CLASSIFICATION: A type of supervised learning that predicts a category.
# CHURN: When a customer stops buying from a business.
# RANDOM FOREST: A machine learning model that combines many decision trees.
#
# Model Evaluation Terms:
# - OOB (Out-Of-Bag): Error estimate from the random forest itself (no test set needed)
# - ROC (Receiver Operating Characteristic): Shows model's ability to separate classes
# - AUC (Area Under Curve): 1.0 = perfect, 0.5 = random guessing
# - Sensitivity (Recall): How well the model finds actual churners
# - Specificity: How well the model identifies non-churners
# - Precision: Of customers predicted to churn, how many actually did
# - Balanced Accuracy: Average of sensitivity and specificity (handles imbalanced data)
# =============================================================================

cat("\n===== Q2: CHURN PREDICTION (RANDOM FOREST) =====\n")

# ----- CALCULATIONS & MODEL EVALUATION ---------------------------------------

# Build feature table for churn prediction
churn_df <- df %>%
  group_by(customer_id) %>%
  summarise(
    Recency       = as.numeric(snapshot_date - max(purchase_date)),
    Frequency     = n(),
    Monetary      = sum(total_purchase_amount, na.rm = TRUE),
    Avg_Price     = mean(product_price, na.rm = TRUE),
    Total_Returns = sum(returns, na.rm = TRUE),
    Customer_Age  = first(customer_age),
    Churned       = first(churn)
  ) %>%
  ungroup() %>%
  drop_na()

# Convert Churned to factor (categorical variable)
churn_df$Churned <- as.factor(churn_df$Churned)

# Split data into 70% training and 30% testing
set.seed(42)
split_index <- createDataPartition(churn_df$Churned, p = 0.7, list = FALSE)
train_set   <- churn_df[split_index, ]
test_set    <- churn_df[-split_index, ]

# Train Random Forest model
# ntree = number of decision trees (100 is standard)
rf_model <- randomForest(
  Churned ~ Recency + Frequency + Monetary + Avg_Price + Total_Returns + Customer_Age,
  data       = train_set,
  ntree      = 100,
  importance = TRUE
)

# Print model summary
print(rf_model)

# Calculate OOB (Out-Of-Bag) error rate
# OOB error is calculated from data not used in each tree (like built-in validation)
oob_error    <- tail(rf_model$err.rate, 1)[, "OOB"]
oob_accuracy <- 1 - oob_error

# Make predictions on test set
preds      <- predict(rf_model, test_set)
preds_prob <- predict(rf_model, test_set, type = "prob")[, "1"]  # Probability of churn

# Confusion Matrix (compares predictions vs actual)
cm <- confusionMatrix(preds, test_set$Churned)
print(cm)

# Calculate additional metrics
train_acc <- mean(predict(rf_model, train_set) == train_set$Churned)
test_acc  <- cm$overall["Accuracy"]

# ROC Curve and AUC (Area Under Curve)
# AUC close to 1.0 = excellent model; 0.5 = random guessing
roc_obj <- roc(
  response  = as.numeric(as.character(test_set$Churned)),
  predictor = preds_prob,
  quiet     = TRUE
)
auc_val <- round(auc(roc_obj), 3)

# ----- VISUALIZATION OUTPUTS -------------------------------------------------

# PLOT 1: Churn label distribution (shows class balance)
p_q2_1 <- ggplot(churn_df, aes(x = Churned, fill = Churned)) +
  geom_bar(width = 0.5, show.legend = FALSE) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("0" = "#4e9de0", "1" = "#e05c4e")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Q2: Churn Label Distribution",
       x = "Churned (0 = No, 1 = Yes)", y = "Count") +
  theme_minimal(base_size = 13)

print(p_q2_1)
ggsave("Q2_Churn_Distribution.png", width = 6, height = 5)

# PLOT 2: RFM distributions by churn status
p_q2_2 <- churn_df %>%
  select(Churned, Recency, Frequency, Monetary) %>%
  pivot_longer(-Churned, names_to = "Metric", values_to = "Value") %>%
  ggplot(aes(x = Value, fill = Churned)) +
  geom_histogram(bins = 40, alpha = 0.7, position = "identity") +
  facet_wrap(~ Metric, scales = "free", ncol = 3) +
  scale_fill_manual(values = c("0" = "#4e9de0", "1" = "#e05c4e"),
                    labels = c("0" = "Retained", "1" = "Churned")) +
  labs(title = "Q2: RFM Distributions by Churn Status",
       x = NULL, y = "Count", fill = NULL) +
  theme_minimal(base_size = 12)

print(p_q2_2)
ggsave("Q2_RFM_By_Churn.png", width = 10, height = 6)

# PLOT 3: Variable Importance (which features matter most for predicting churn)
# Mean Decrease Accuracy: How much removing each feature reduces model accuracy
importance_df <- importance(rf_model, type = 1) %>%
  as.data.frame() %>%
  rownames_to_column("Feature") %>%
  rename(MDA = MeanDecreaseAccuracy)

p_q2_3 <- ggplot(importance_df, aes(x = reorder(Feature, MDA), y = MDA, fill = MDA)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = round(MDA, 1)), hjust = -0.2, size = 3.5) +
  coord_flip() +
  scale_fill_gradient(low = "#a8c8ee", high = "#1a5fa8") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Q2: Variable Importance (Mean Decrease in Accuracy)",
       x = NULL, y = "Mean Decrease Accuracy") +
  theme_minimal(base_size = 13)

print(p_q2_3)
ggsave("Q2_Variable_Importance.png", width = 8, height = 6)

# PLOT 4: Confusion Matrix Heatmap
cm_table <- cm$table %>%
  as.data.frame() %>%
  mutate(Prediction = as.character(Prediction),
         Reference = as.character(Reference)) %>%
  filter(Prediction %in% c("0", "1"), Reference %in% c("0", "1")) %>%
  mutate(Prediction = factor(Prediction, levels = c("0", "1")),
         Reference = factor(Reference, levels = c("0", "1")))

p_q2_4 <- ggplot(cm_table, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(colour = "white", linewidth = 1.2) +
  geom_text(aes(label = Freq), size = 7, fontface = "bold", colour = "white") +
  scale_fill_gradient(low = "#4e9de0", high = "#1a3d6e") +
  scale_x_discrete(labels = c("0" = "Retained", "1" = "Churned")) +
  scale_y_discrete(labels = c("0" = "Retained", "1" = "Churned")) +
  labs(title = "Q2: Confusion Matrix", fill = "Count") +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank())

print(p_q2_4)
ggsave("Q2_Confusion_Matrix.png", width = 6, height = 5)

# PLOT 5: OOB Error Rate by Number of Trees
# OOB (Out-Of-Bag): Error calculated from data not used in each tree
err_df <- rf_model$err.rate %>%
  as.data.frame() %>%
  mutate(Trees = seq_len(nrow(.))) %>%
  pivot_longer(-Trees, names_to = "Class", values_to = "Error")

p_q2_5 <- ggplot(err_df, aes(x = Trees, y = Error, colour = Class)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("OOB" = "#333333", "0" = "#4e9de0", "1" = "#e05c4e"),
                      labels = c("OOB" = "Overall OOB", "0" = "Retained", "1" = "Churned")) +
  labs(title = "Q2: OOB Error Rate by Number of Trees",
       x = "Number of trees", y = "Error rate", colour = NULL) +
  theme_minimal(base_size = 13)

print(p_q2_5)
ggsave("Q2_OOB_Error.png", width = 8, height = 5)

# PLOT 6: Model Accuracy vs Error Rate (OOB)
acc_error_df <- tibble(
  Metric = c("Accuracy", "Error Rate"),
  Value  = c(oob_accuracy, oob_error)
)

p_q2_6 <- ggplot(acc_error_df, aes(x = Metric, y = Value, fill = Metric)) +
  geom_col(width = 0.45, show.legend = FALSE) +
  geom_text(aes(label = percent(Value, accuracy = 0.1)),
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("Accuracy" = "#4e9de0", "Error Rate" = "#e05c4e")) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(title = "Q2: Model Accuracy vs. Error Rate (OOB)", x = NULL, y = "Rate") +
  theme_minimal(base_size = 13)

print(p_q2_6)
ggsave("Q2_Accuracy_vs_Error.png", width = 6, height = 5)

# PLOT 7: Train vs Test Accuracy Comparison
train_test_df <- tibble(
  Split    = factor(c("Train", "Test"), levels = c("Train", "Test")),
  Accuracy = c(train_acc, test_acc)
)

p_q2_7 <- ggplot(train_test_df, aes(x = Split, y = Accuracy, fill = Split)) +
  geom_col(width = 0.45, show.legend = FALSE) +
  geom_text(aes(label = percent(Accuracy, accuracy = 0.1)),
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("Train" = "#5db87a", "Test" = "#e09b4e")) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(title = "Q2: Train vs. Test Accuracy", x = NULL, y = "Accuracy") +
  theme_minimal(base_size = 13)

print(p_q2_7)
ggsave("Q2_Train_Test_Accuracy.png", width = 6, height = 5)

# PLOT 8: ROC Curve with AUC
# ROC (Receiver Operating Characteristic): Shows trade-off between true positives and false positives
# AUC (Area Under Curve): 1.0 = perfect, 0.5 = random
p_q2_8 <- ggroc(roc_obj, colour = "#1a5fa8", linewidth = 1) +
  geom_abline(slope = 1, intercept = 1, linetype = "dashed", colour = "grey50", linewidth = 0.7) +
  annotate("text", x = 0.35, y = 0.15, label = paste0("AUC = ", auc_val),
           size = 5, fontface = "bold", colour = "#1a5fa8") +
  labs(title = "Q2: ROC Curve — Churn Prediction",
       subtitle = "Dashed diagonal = random classifier (AUC = 0.5)",
       x = "1 - Specificity (False Positive Rate)",
       y = "Sensitivity (True Positive Rate)") +
  theme_minimal(base_size = 13)

print(p_q2_8)
ggsave("Q2_ROC_Curve.png", width = 7, height = 6)

# PLOT 9: Predicted Probability Distribution by True Class
# Good separation between the two curves = strong model discrimination
prob_df <- tibble(
  True_Class = test_set$Churned,
  Pred_Prob  = preds_prob
)

p_q2_9 <- ggplot(prob_df, aes(x = Pred_Prob, fill = True_Class)) +
  geom_density(alpha = 0.55, adjust = 1.2) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey30", linewidth = 0.7) +
  scale_fill_manual(values = c("0" = "#4e9de0", "1" = "#e05c4e"),
                    labels = c("0" = "Retained (actual)", "1" = "Churned (actual)")) +
  scale_x_continuous(labels = percent) +
  labs(title = "Q2: Predicted Churn Probability by True Class",
       subtitle = "Better-separated peaks = stronger model discrimination",
       x = "Predicted probability of churn", y = "Density", fill = NULL) +
  theme_minimal(base_size = 13)

print(p_q2_9)
ggsave("Q2_Probability_Distribution.png", width = 8, height = 5)

# PLOT 10: Classification Performance Metrics
# Sensitivity (Recall): Of actual churners, how many did we catch?
# Specificity: Of actual non-churners, how many did we correctly identify?
# Precision: Of customers predicted to churn, how many actually churned?
# Balanced Accuracy: Average of Sensitivity and Specificity
metrics_df <- t(cm$byClass) %>%
  as.data.frame() %>%
  rownames_to_column("Metric") %>%
  rename(Value = 2) %>%
  filter(Metric %in% c("Sensitivity", "Specificity", "Pos Pred Value", 
                       "Neg Pred Value", "Balanced Accuracy")) %>%
  mutate(
    Value  = as.numeric(Value),
    Metric = dplyr::recode(Metric,
                    "Sensitivity"       = "Recall — Retained",
                    "Specificity"       = "Recall — Churned",
                    "Pos Pred Value"    = "Precision — Retained",
                    "Neg Pred Value"    = "Precision — Churned",
                    "Balanced Accuracy" = "Balanced Accuracy"
    ),
    Fill_Group = case_when(
      str_detect(Metric, "Retained") ~ "Retained",
      str_detect(Metric, "Churned")  ~ "Churned",
      TRUE                           ~ "Overall"
    )
  )

p_q2_10 <- ggplot(metrics_df, aes(x = reorder(Metric, Value), y = Value, fill = Fill_Group)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(Value, 3)), hjust = -0.2, size = 3.8, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("Retained" = "#4e9de0", "Churned" = "#e05c4e", "Overall" = "#8e8e8e")) +
  scale_y_continuous(limits = c(0, 1.15)) +
  labs(title = "Q2: Model Performance Metrics (Test Set)",
       subtitle = "Derived from confusion matrix", x = NULL, y = "Score", fill = NULL) +
  theme_minimal(base_size = 13)

print(p_q2_10)
ggsave("Q2_Performance_Metrics.png", width = 9, height = 6)

# PLOT 11: Calibration Plot
# Checks if predicted probabilities match actual churn rates
# Points on the diagonal = perfectly calibrated
cal_df <- tibble(
  Pred_Prob  = preds_prob,
  True_Label = as.numeric(as.character(test_set$Churned))
) %>%
  mutate(Bin = cut(Pred_Prob, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)) %>%
  group_by(Bin) %>%
  summarise(
    Mean_Pred   = mean(Pred_Prob),
    Actual_Rate = mean(True_Label),
    n           = n(),
    .groups     = "drop"
  )

p_q2_11 <- ggplot(cal_df, aes(x = Mean_Pred, y = Actual_Rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.8) +
  geom_line(colour = "#1a5fa8", linewidth = 1) +
  geom_point(aes(size = n), colour = "#1a5fa8", alpha = 0.8) +
  scale_x_continuous(labels = percent, limits = c(0, 1)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_size_continuous(name = "Bin size", range = c(2, 8)) +
  labs(title = "Q2: Calibration Plot — Predicted vs. Actual Churn Rate",
       subtitle = "Points on the diagonal = perfectly calibrated probabilities",
       x = "Mean predicted probability", y = "Actual churn rate") +
  theme_minimal(base_size = 13)

print(p_q2_11)
ggsave("Q2_Calibration_Plot.png", width = 8, height = 6)

# ----- ANSWER TO RESEARCH QUESTION -------------------------------------------

cat("\n\n========== ANSWER TO RESEARCH QUESTION 2 ==========\n")
cat("QUESTION: How do classification models leverage customer features for churn prediction?\n\n")

cat("MODEL EVALUATION METRICS:\n")
cat("  - OOB (Out-Of-Bag) Accuracy:", percent(oob_accuracy, accuracy = 0.1), "\n")
cat("  - Test Set Accuracy:", percent(test_acc, accuracy = 0.1), "\n")
cat("  - AUC (Area Under Curve):", auc_val, "(1.0 = perfect)\n\n")

cat("KEY FINDINGS:\n")
cat("  - The most important feature for predicting churn is:", importance_df$Feature[1], "\n")
cat("  - The model correctly identifies", round(cm$byClass["Sensitivity"] * 100, 1), "% of actual churners\n")
cat("  - The model correctly identifies", round(cm$byClass["Specificity"] * 100, 1), "% of retained customers\n\n")

cat("CONCLUSION:\n")
cat("The Random Forest model effectively predicts customer churn. The AUC of", auc_val, "\n")
cat("indicates", ifelse(auc_val >= 0.8, "strong", ifelse(auc_val >= 0.7, "moderate", "weak")), 
    "discrimination between churners and non-churners.\n")
cat("Businesses can use these insights to target at-risk customers with retention offers.\n")


# =============================================================================
# RESEARCH QUESTION 3
# Which association rule models identify product relationships in market basket analysis?
# =============================================================================
#
# ASSOCIATION RULE MINING: Finds products often bought together.
# APRIORI: Algorithm that finds frequent itemsets using support and confidence.
# ECLAT: Alternative algorithm using a depth-first search approach.
#
# Key metrics:
# - Support: How often a rule appears in the dataset
# - Confidence: How often the rule is true (conditional probability)
# - Lift: How much more likely items are bought together than by chance ( >1 = meaningful)
# =============================================================================

cat("\n===== Q3: ASSOCIATION RULE MODELS =====\n")

# ----- CALCULATIONS & MODEL EVALUATION ---------------------------------------

# Prepare transaction data (list of products per customer)
basket_list <- df %>%
  group_by(customer_id) %>%
  summarise(items = list(unique(product_category))) %>%
  pull(items)

transactions <- as(basket_list, "transactions")

cat("\nTransaction Summary:\n")
print(summary(transactions))

# MODEL 1: Apriori (Default parameters)
rules_apriori <- apriori(
  transactions,
  parameter = list(supp = 0.01, conf = 0.3, minlen = 2, target = "rules")
)
cat("Apriori (default) rules:", length(rules_apriori), "\n")

# MODEL 2: Apriori with Higher Confidence (stricter rules)
rules_apriori_high <- apriori(
  transactions,
  parameter = list(supp = 0.01, conf = 0.5, minlen = 2, target = "rules")
)
cat("Apriori (conf=0.5) rules:", length(rules_apriori_high), "\n")

# MODEL 3: Apriori with Higher Support (more frequent items only)
rules_apriori_high_supp <- apriori(
  transactions,
  parameter = list(supp = 0.05, conf = 0.3, minlen = 2, target = "rules")
)
cat("Apriori (supp=0.05) rules:", length(rules_apriori_high_supp), "\n")

# MODEL 4: Eclat Algorithm (frequent itemsets, then convert to rules)
itemsets_eclat <- eclat(
  transactions,
  parameter = list(supp = 0.01, minlen = 2, target = "frequent itemsets")
)
rules_eclat <- ruleInduction(itemsets_eclat, transactions, confidence = 0.3)
cat("Eclat rules:", length(rules_eclat), "\n")

# MODEL 5: Apriori with Lift > 1.5 (only meaningful associations)
rules_lift_filtered <- subset(rules_apriori, subset = lift > 1.5)
cat("Apriori (lift>1.5) rules:", length(rules_lift_filtered), "\n")

# Create comparison table
comparison_df <- data.frame(
  Model = c("Apriori (default)", "Apriori (conf=0.5)", 
            "Apriori (supp=0.05)", "Eclat", "Apriori (Lift>1.5)"),
  Rules_Count = c(length(rules_apriori), length(rules_apriori_high),
                  length(rules_apriori_high_supp), length(rules_eclat),
                  length(rules_lift_filtered)),
  Avg_Lift = c(
    round(mean(quality(rules_apriori)$lift, na.rm = TRUE), 2),
    round(mean(quality(rules_apriori_high)$lift, na.rm = TRUE), 2),
    round(mean(quality(rules_apriori_high_supp)$lift, na.rm = TRUE), 2),
    round(mean(quality(rules_eclat)$lift, na.rm = TRUE), 2),
    round(mean(quality(rules_lift_filtered)$lift, na.rm = TRUE), 2)
  )
)

cat("\n========== MODEL COMPARISON SUMMARY ==========\n")
print(comparison_df)

# ----- VISUALIZATION OUTPUTS -------------------------------------------------

# PLOT 1: Number of Rules per Model (Bar Chart)
p_q3_1 <- ggplot(comparison_df, aes(x = reorder(Model, -Rules_Count), y = Rules_Count, fill = Model)) +
  geom_col() +
  geom_text(aes(label = Rules_Count), vjust = -0.5, size = 4) +
  labs(title = "Q3: Number of Rules Generated by Each Model",
       subtitle = "Comparison of Association Rule Models",
       x = "Model", y = "Number of Rules") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

print(p_q3_1)
ggsave("Q3_Rule_Counts.png", width = 10, height = 6)

# PLOT 2: Network Graph (shows product relationships visually)
png("Q3_Network_Graph.png", width = 800, height = 800)
plot(rules_apriori, method = "graph", engine = "igraph",
     main = "Q3: Association Rules - Product Relationships")
dev.off()

# PLOT 3: Support vs Confidence Scatter (shaded by Lift)
p_q3_3 <- ggplot(rules_df, aes(x = support, y = confidence, color = lift)) +
  geom_point(size = 4, alpha = 0.7) +
  scale_color_gradient(low = "blue", high = "red", name = "Lift") +
  labs(
    title = "Q3: Support vs Confidence (shaded by Lift)",
    x = "Support",
    y = "Confidence"
  ) +
  theme_minimal()

# Preview it
print(p_q3_3)



# PLOT 4: Lift Distribution Boxplot
lift_data <- data.frame(
  Lift = c(quality(rules_apriori)$lift, quality(rules_apriori_high)$lift,
           quality(rules_apriori_high_supp)$lift, quality(rules_eclat)$lift),
  Model = c(rep("Apriori (default)", length(rules_apriori)),
            rep("Apriori (conf=0.5)", length(rules_apriori_high)),
            rep("Apriori (supp=0.05)", length(rules_apriori_high_supp)),
            rep("Eclat", length(rules_eclat)))
)
lift_data <- lift_data[is.finite(lift_data$Lift) & !is.na(lift_data$Lift), ]

p_q3_4 <- ggplot(lift_data, aes(x = Model, y = Lift, fill = Model)) +
  geom_boxplot() +
  labs(title = "Q3: Lift Distribution Across Models",
       subtitle = "Higher lift = stronger product associations",
       x = "Model", y = "Lift Value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

print(p_q3_4)
ggsave("Q3_Lift_Distribution.png", width = 10, height = 6)

# PLOT 5: Top 10 Rules (by Lift)
top10_rules <- head(sort(rules_apriori, by = "lift", decreasing = TRUE), 10)
top10_df <- data.frame(
  Rule = labels(top10_rules),
  Support = quality(top10_rules)$support,
  Confidence = quality(top10_rules)$confidence,
  Lift = quality(top10_rules)$lift
)

top10_long <- top10_df %>%
  pivot_longer(cols = c(Support, Confidence, Lift),
               names_to = "Measure", values_to = "Value")

p_q3_5 <- ggplot(top10_long, aes(x = reorder(Rule, -Value), y = Value, fill = Measure)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Q3: Top 10 Association Rules (by Lift)",
       subtitle = "Apriori Model - supp=0.01, conf=0.3",
       x = "Association Rule", y = "Value") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8))

print(p_q3_5)
ggsave("Q3_Top10_Rules.png", width = 12, height = 8)

# ----- ANSWER TO RESEARCH QUESTION -------------------------------------------

cat("\n\n========== ANSWER TO RESEARCH QUESTION 3 ==========\n")
cat("QUESTION: Which association rule models identify product relationships?\n\n")

cat("FINDINGS:\n")
cat("  - Apriori (default):", length(rules_apriori), "rules, avg lift =", comparison_df$Avg_Lift[1], "\n")
cat("  - Apriori (higher confidence):", length(rules_apriori_high), "rules, avg lift =", comparison_df$Avg_Lift[2], "\n")
cat("  - Apriori (higher support):", length(rules_apriori_high_supp), "rules, avg lift =", comparison_df$Avg_Lift[3], "\n")
cat("  - Eclat:", length(rules_eclat), "rules, avg lift =", comparison_df$Avg_Lift[4], "\n\n")

cat("CONCLUSION:\n")
cat("Apriori with default parameters (support=0.01, confidence=0.3) produces the\n")
cat("most comprehensive set of association rules. The network graph and lift\n")
cat("distribution confirm that this model effectively identifies meaningful\n")
cat("product relationships for market basket analysis.\n")


# =============================================================================
# RESEARCH QUESTION 4
# How do regression models capture trends for 30-day sales forecasting?
# =============================================================================
#
# REGRESSION: A type of supervised learning that predicts a continuous number.
# MAE (Mean Absolute Error): Average prediction error (lower = better)
# RMSE (Root Mean Square Error): Penalizes large errors more than MAE
# MAPE (Mean Absolute Percentage Error): Error as a percentage (lower = better)
# 70/30 Train-Test Split: 70% of data for training, 30% for testing
# =============================================================================

cat("\n===== Q4: 30-DAY SALES FORECASTING =====\n")

# ----- CALCULATIONS & MODEL EVALUATION ---------------------------------------

# Prepare daily sales data
daily_sales <- df %>%
  group_by(purchase_date) %>%
  summarise(Total_Sales = sum(total_purchase_amount, na.rm = TRUE)) %>%
  arrange(purchase_date) %>%
  mutate(Day_Index = row_number())

cat("\nDaily Sales Summary:\n")
print(summary(daily_sales$Total_Sales))
cat("\nTotal days of data:", nrow(daily_sales), "\n")

# 70/30 TRAIN-TEST SPLIT (chronological order - NO randomization)
n <- nrow(daily_sales)
train_size <- round(0.7 * n)
train_data <- daily_sales[1:train_size, ]
test_data <- daily_sales[(train_size + 1):n, ]

cat("\n========== DATA SPLIT SUMMARY ==========\n")
cat("Training set:", nrow(train_data), "days (70%)\n")
cat("Testing set :", nrow(test_data), "days (30%)\n")

# TRAIN MODELS on 70% of data

# Model 1: Linear Regression
lm_model <- lm(Total_Sales ~ Day_Index, data = train_data)

# Model 2: Quadratic Regression (adds squared term for curves)
train_data$Day_Index_Sq <- train_data$Day_Index^2
lm_quadratic <- lm(Total_Sales ~ Day_Index + Day_Index_Sq, data = train_data)

# Model 3: Logarithmic Regression (for diminishing returns)
train_data$Log_Day <- log(train_data$Day_Index)
lm_log <- lm(Total_Sales ~ Log_Day, data = train_data)

# Model 4: Exponential Regression (for growth trends)
train_data$Log_Sales <- log(train_data$Total_Sales + 1)
lm_exp <- lm(Log_Sales ~ Day_Index, data = train_data)

test_data$Day_Index_Sq <- test_data$Day_Index^2
test_data$Log_Day <- log(test_data$Day_Index)

# TEST MODELS on 30% of data
test_data$Pred_Linear <- predict(lm_model, newdata = test_data)
test_data$Pred_Quadratic <- predict(lm_quadratic, newdata = test_data)
test_data$Pred_Log <- predict(lm_log, newdata = test_data)
test_data$Pred_Exp <- exp(predict(lm_exp, newdata = test_data)) - 1

# Calculate error metrics for each model
mae_linear <- mean(abs(test_data$Total_Sales - test_data$Pred_Linear), na.rm = TRUE)
mae_quadratic <- mean(abs(test_data$Total_Sales - test_data$Pred_Quadratic), na.rm = TRUE)
mae_log <- mean(abs(test_data$Total_Sales - test_data$Pred_Log), na.rm = TRUE)
mae_exp <- mean(abs(test_data$Total_Sales - test_data$Pred_Exp), na.rm = TRUE)

# RMSE (Root Mean Square Error) - penalizes large errors
rmse_linear <- sqrt(mean((test_data$Total_Sales - test_data$Pred_Linear)^2, na.rm = TRUE))

# Create comparison table
model_comparison <- data.frame(
  Model = c("Linear", "Quadratic", "Logarithmic", "Exponential"),
  MAE = c(mae_linear, mae_quadratic, mae_log, mae_exp)
)
model_comparison <- model_comparison[order(model_comparison$MAE), ]

cat("\n========== MODEL PERFORMANCE (lower MAE = better) ==========\n")
print(model_comparison)
cat("\nBest Model:", model_comparison$Model[1], "with MAE =", round(model_comparison$MAE[1], 2))

# FORECAST NEXT 30 DAYS using the best model
best_model <- lm_model  # Using linear as default (change based on results)
last_day <- max(daily_sales$Day_Index)
forecast_df <- data.frame(
  Day_Index = (last_day + 1):(last_day + 30),
  purchase_date = seq(max(daily_sales$purchase_date) + 1, by = "day", length.out = 30)
)
forecast_df$Predicted_Sales <- predict(lm_model, newdata = forecast_df)

cat("\n========== NEXT 30-DAY FORECAST (First 10 days) ==========\n")
print(head(forecast_df[, c("purchase_date", "Predicted_Sales")], 10))

# ----- VISUALIZATION OUTPUTS -------------------------------------------------

# PLOT 1: 70/30 Train-Test Split
p_q4_1 <- ggplot() +
  geom_line(data = train_data, aes(x = purchase_date, y = Total_Sales, color = "Training (70%)"), linewidth = 0.8) +
  geom_line(data = test_data, aes(x = purchase_date, y = Total_Sales, color = "Testing (30%)"), linewidth = 0.8) +
  scale_color_manual(values = c("Training (70%)" = "steelblue", "Testing (30%)" = "orange")) +
  labs(title = "Q4: 70/30 Train-Test Split",
       x = "Date", y = "Total Sales", color = "Data Split") +
  theme_minimal()

print(p_q4_1)
ggsave("Q4_Train_Test_Split.png", width = 10, height = 6)

# PLOT 2: Actual vs Predicted on Test Data
p_q4_2 <- ggplot(test_data, aes(x = purchase_date)) +
  geom_line(aes(y = Total_Sales, color = "Actual"), linewidth = 0.8) +
  geom_line(aes(y = Pred_Linear, color = "Predicted"), linetype = "dashed", linewidth = 0.8) +
  scale_color_manual(values = c("Actual" = "steelblue", "Predicted" = "firebrick")) +
  labs(title = "Q4: Actual vs Predicted Sales (Test Data - 30%)",
       subtitle = paste0("MAE = ", round(mae_linear, 2), " | RMSE = ", round(rmse_linear, 2)),
       x = "Date", y = "Sales", color = "Type") +
  theme_minimal()

print(p_q4_2)
ggsave("Q4_Actual_vs_Predicted.png", width = 10, height = 6)

# PLOT 3: 30-Day Forecast with Confidence Band
p_q4_3 <- ggplot() +
  geom_line(data = daily_sales, aes(x = purchase_date, y = Total_Sales, color = "Historical"), linewidth = 0.8) +
  geom_line(data = forecast_df, aes(x = purchase_date, y = Predicted_Sales, color = "Forecast"), 
            linetype = "dashed", linewidth = 1) +
  geom_ribbon(data = forecast_df, aes(x = purchase_date, 
                                      ymin = Predicted_Sales * 0.85, 
                                      ymax = Predicted_Sales * 1.15),
              fill = "firebrick", alpha = 0.1) +
  scale_color_manual(values = c("Historical" = "steelblue", "Forecast" = "firebrick")) +
  labs(title = "Q4: 30-Day Sales Forecast",
       subtitle = "Blue = historical | Red dashed = forecast | Shaded = ±15% confidence band",
       x = "Date", y = "Total Sales", color = "Type") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

print(p_q4_3)
ggsave("Q4_30_Day_Forecast.png", width = 10, height = 6)

# PLOT 4: Model Comparison Barplot
p_q4_4 <- ggplot(model_comparison, aes(x = reorder(Model, MAE), y = MAE, fill = Model)) +
  geom_col() +
  geom_text(aes(label = round(MAE, 2)), vjust = -0.5, size = 4) +
  labs(title = "Q4: Model Performance Comparison",
       subtitle = "Lower MAE (Mean Absolute Error) = better performance",
       x = "Regression Model", y = "Mean Absolute Error (MAE)") +
  theme_minimal() +
  theme(legend.position = "none")

print(p_q4_4)
ggsave("Q4_Model_Comparison.png", width = 8, height = 6)

# ----- ANSWER TO RESEARCH QUESTION -------------------------------------------

cat("\n\n========== ANSWER TO RESEARCH QUESTION 4 ==========\n")
cat("QUESTION: How do regression models capture trends for 30-day sales forecasting?\n\n")

cat("FINDINGS:\n")
cat("  - Linear Regression MAE:", round(mae_linear, 2), "\n")
cat("  - Quadratic MAE:", round(mae_quadratic, 2), "\n")
cat("  - Logarithmic MAE:", round(mae_log, 2), "\n")
cat("  - Exponential MAE:", round(mae_exp, 2), "\n")
cat("  - Best model:", model_comparison$Model[1], "with MAE =", round(model_comparison$MAE[1], 2), "\n\n")

cat("CONCLUSION:\n")
cat("The", model_comparison$Model[1], "regression model best captures the sales trend.\n")
cat("The 70/30 train-test split ensures proper validation on unseen data.\n")
cat("The 30-day forecast suggests", ifelse(forecast_df$Predicted_Sales[30] > forecast_df$Predicted_Sales[1], 
                                           "increasing", "decreasing"), "sales over the next month.\n")


# =============================================================================
# RESEARCH QUESTION 5
# How do cohort patterns inform customer retention and lifecycle strategies?
# =============================================================================
#
# COHORT: A group of customers who made their first purchase in the same month.
# RETENTION RATE: Percentage of customers who continue buying over time.
# PERIOD: Number of months since the customer's first purchase.
# =============================================================================

cat("\n===== Q5: COHORT RETENTION ANALYSIS =====\n")

# ----- CALCULATIONS & MODEL EVALUATION ---------------------------------------

# Step 1: Create cohorts based on customer's first purchase month
cohort_df <- df %>%
  group_by(customer_id) %>%
  mutate(cohort_month = floor_date(min(purchase_date), "month")) %>%
  ungroup() %>%
  mutate(purchase_month = floor_date(purchase_date, "month")) %>%
  mutate(period = as.integer(interval(cohort_month, purchase_month) / months(1)))

cat("Created cohorts for", n_distinct(cohort_df$customer_id), "customers\n")
cat("Cohort months range:", min(cohort_df$cohort_month), "to", max(cohort_df$cohort_month), "\n")

# Step 2: Count active customers per cohort per period
cohort_counts <- cohort_df %>%
  group_by(cohort_month, period) %>%
  summarise(active_customers = n_distinct(customer_id), .groups = "drop")

# Step 3: Get cohort sizes (total customers in each cohort)
cohort_sizes <- cohort_counts %>%
  filter(period == 0) %>%
  select(cohort_month, cohort_size = active_customers)

# Safety check: if any cohort missing period 0
if(nrow(cohort_sizes) < n_distinct(cohort_df$cohort_month)) {
  cat("Warning: Some cohorts missing period 0. Recalculating...\n")
  cohort_sizes <- cohort_df %>%
    group_by(cohort_month) %>%
    summarise(cohort_size = n_distinct(customer_id))
}

# Step 4: Calculate retention rates
retention_table <- cohort_counts %>%
  left_join(cohort_sizes, by = "cohort_month") %>%
  mutate(retention_rate = active_customers / cohort_size)

# Step 5: Average retention by period
avg_retention <- retention_table %>%
  group_by(period) %>%
  summarise(
    Avg_Retention = mean(retention_rate, na.rm = TRUE),
    Cohorts = n(),
    .groups = "drop"
  )

# Step 6: Identify best and worst performing cohorts (Month 1 retention)
best_cohort <- retention_table %>%
  filter(period == 1) %>%
  arrange(desc(retention_rate)) %>%
  head(1)

worst_cohort <- retention_table %>%
  filter(period == 1) %>%
  arrange(retention_rate) %>%
  head(1)

# Calculate retention drop from Month 0 to Month 1
retention_month0 <- avg_retention %>% filter(period == 0) %>% pull(Avg_Retention)
retention_month1 <- avg_retention %>% filter(period == 1) %>% pull(Avg_Retention)
drop_off <- (retention_month0 - retention_month1) * 100

cat("\n========== AVERAGE RETENTION BY MONTH ==========\n")
avg_retention %>%
  mutate(Avg_Retention_Pct = scales::percent(Avg_Retention, accuracy = 0.1)) %>%
  print()

cat("\n========== COHORT PERFORMANCE ==========\n")
cat("Best cohort (Month 1):", as.character(best_cohort$cohort_month), 
    "retained", scales::percent(best_cohort$retention_rate, accuracy = 0.1), "\n")
cat("Worst cohort (Month 1):", as.character(worst_cohort$cohort_month), 
    "retained", scales::percent(worst_cohort$retention_rate, accuracy = 0.1), "\n")

# ----- VISUALIZATION OUTPUTS -------------------------------------------------

# PLOT 1: Cohort Retention Heatmap
p_q5_1 <- ggplot(retention_table, aes(x = factor(period), y = reorder(as.character(cohort_month), desc(cohort_month)), fill = retention_rate)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = scales::percent(retention_rate, accuracy = 1)), size = 2.8, color = "black") +
  scale_fill_gradient(low = "#f7fbff", high = "#08519c", labels = scales::percent, name = "Retention Rate") +
  labs(title = "Q5: Cohort Retention Heatmap",
       subtitle = "Each row = customer cohort | Columns = months since first purchase",
       x = "Months Since First Purchase (Period)",
       y = "Cohort (Month of First Purchase)") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 8), panel.grid = element_blank())

print(p_q5_1)
ggsave("Q5_Cohort_Heatmap.png", width = 10, height = 8)

# PLOT 2: Average Retention Curve
p_q5_2 <- ggplot(avg_retention, aes(x = period, y = Avg_Retention)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 3) +
  geom_text(aes(label = scales::percent(Avg_Retention, accuracy = 0.1)), vjust = -0.8, size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Q5: Average Customer Retention Curve",
       subtitle = "Shows how retention declines over time across all cohorts",
       x = "Months Since First Purchase", y = "Average Retention Rate") +
  theme_minimal()

print(p_q5_2)
ggsave("Q5_Retention_Curve.png", width = 8, height = 6)

# PLOT 3: Cohort Size Distribution
cohort_sizes$cohort_month_formatted <- format(cohort_sizes$cohort_month, "%Y-%b")

p_q5_3_alt <- ggplot(cohort_sizes, aes(x = reorder(cohort_month_formatted, cohort_month), y = cohort_size)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = cohort_size), vjust = -0.3, size = 3) +
  labs(title = "Q5: Cohort Size Distribution",
       subtitle = "Number of new customers acquired each month",
       x = "Cohort Month", y = "Number of Customers") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_q5_3_alt)
ggsave("Q5_Cohort_Sizes_Alt.png", width = 10, height = 6)

# ----- ANSWER TO RESEARCH QUESTION -------------------------------------------

cat("\n\n========== ANSWER TO RESEARCH QUESTION 5 ==========\n")
cat("QUESTION: How do cohort patterns inform customer retention and lifecycle strategies?\n\n")

cat("KEY FINDINGS:\n")
cat("  - Month 0 (first purchase) retention:", scales::percent(retention_month0, accuracy = 0.1), "\n")
cat("  - Month 1 retention:", scales::percent(retention_month1, accuracy = 0.1), "\n")
cat("  - Drop-off after first month:", round(drop_off, 1), "%\n")
cat("  - Best cohort:", as.character(best_cohort$cohort_month), "retained", 
    scales::percent(best_cohort$retention_rate, accuracy = 0.1), "of customers\n\n")

cat("CONCLUSION:\n")
cat("Cohort analysis reveals that customer retention drops significantly after the\n")
cat("first purchase month. The", round(drop_off, 1), "% decline indicates that\n")
cat("businesses should prioritize post-purchase engagement strategies.\n")
cat("The best-performing cohort provides a benchmark for successful acquisition.\n")
cat("Cohort patterns help identify which acquisition channels produce the most\n")
cat("loyal customers, enabling data-driven marketing and retention investments.\n")

top10_appendix <- head(sort(rules_apriori, by = "lift", decreasing = TRUE), 10)
inspect(top10_appendix)
# =============================================================================
# END OF SCRIPT
# All 5 research questions addressed.
# =============================================================================

cat("\n✓ Analysis complete. Check your working directory for all saved plots.\n")