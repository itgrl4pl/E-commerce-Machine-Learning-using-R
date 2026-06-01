# E-Commerce Customer Behavior Analytics Engine

An end-to-end data computing architecture built in R to evaluate client lifecycles, forecast rolling 30-day corporate revenue, map product associations, and classify customer churn risks using ensemble machine learning models.

---

## 🔬 Core Architecture & Research Framework

The engine processes data from transaction ledgers (`e-commerce-customer-data-large.xlsx`) and historical ratios to systematically solve 5 core operational research workflows:

### 1. Recency, Frequency, & Monetary (RFM) Segmentation
* **Objective:** Quantify client valuation metrics and establish automated segment routing.
* **Math & Logic:** Applies statistical `ntile()` distribution partitioning across historical records to compute absolute matrix vectors ($R \times F \times M$).
* **Business Routing:** Classifies users dynamically into structural tiers: *Champions, Loyal Customers, At Risk,* and *Lost*.

### 2. Predictive Customer Churn Ecosystem (Random Forest Classifier)
* **Objective:** Predict consumer attrition probabilities prior to margin degradation.
* **Architecture:** Supervised machine learning via a 100-tree ensemble random forest (`randomForest`) optimized with a 70/30 chronological dataset split.
* **Evaluation Framework:** Evaluated using Receiver Operating Characteristic (ROC) vectors, Area Under the Curve (AUC) statistics, Out-Of-Bag (OOB) error stabilization, and a confusion matrix optimization loop.

### 3. Unsupervised Association Rule Mining (Market Basket Analysis)
* **Objective:** Discover cross-selling dependencies across underlying transactions.
* **Algorithms:** Direct performance evaluation benchmarking **Apriori** against **Eclat (Depth-First Search)** engines.
* **Pruning Constraints:** Evaluates itemset rule validation by parsing parameters across strict corporate criteria: $\text{Support} \ge 0.01$, $\text{Confidence} \ge 0.30$, and $\text{Lift} > 1.5$.

### 4. Multi-Model Time-Series 30-Day Sales Forecasting
* **Objective:** Capture continuous macro sales trends to safeguard supply chains.
* **Execution:** Fits and evaluates 4 mathematical variations on non-randomized, sequential historical data:
  * Linear Regression ($\text{Sales} = \beta_0 + \beta_1 \cdot \text{Day}$)
  * Quadratic Curvature Regression ($\text{Sales} = \beta_0 + \beta_1 \cdot \text{Day} + \beta_2 \cdot \text{Day}^2$)
  * Logarithmic Diminishing Returns
  * Exponential Compound Growth
* **Selection Metric:** Programmatically isolates the optimal production pipeline using the lowest **Mean Absolute Error (MAE)** and Root Mean Square Error (RMSE).

### 5. Longitudinal Cohort Retention Mapping
* **Objective:** Track retention degeneration surfaces over historical time intervals.
* **Data Pipelines:** Mutates date structures down to uniform monthly active windows (`floor_date`), tracking decay patterns from the initial conversion index ($\text{Period}_0$) across lifecycle boundaries.

---

## Data Infrastructure & Package Requirements

The system requires R version 4.0+ and utilizes the following programmatic stack:

```text
====================================================================================
[Data Pipeline]       :: readxl   | tidyverse (dplyr, tidyr) | lubridate
[Machine Learning]    :: caret    | randomForest             | pROC
[Mining & Rules]      :: arules   | arulesViz
[Visualization]       :: ggplot2  | scales
====================================================================================
