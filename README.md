# Project 3: Customer Segmentation, Retention Modeling, and Marketing Allocation

## Project Overview

This project uses the dunnhumby Complete Journey data to analyze customer behavior and develop a $1 million marketing strategy. The analysis combines Principal Component Analysis (PCA), k-means clustering, and logistic regression to answer three main business questions:

1. What types of customers does the company have?
2. Which customers are most likely to return and purchase again?
3. How should a $1 million marketing budget be allocated across customer segments?

The unit of analysis is the household. Customer behavioral features were constructed using transactions from January through September 2017, and transactions from October through December 2017 were used as a holdout period to determine whether each customer returned.

## Methods

The analysis includes the following steps:

- Customer-level feature construction using recency, frequency, monetary value, average basket size, product diversity, and category count.
- PCA to summarize correlated customer-behavior variables.
- K-means clustering to identify groups of similar customers.
- Business interpretation of the resulting clusters to create actionable customer segments.
- Logistic regression to estimate each customer's probability of returning during the holdout period.
- Comparison of logistic models using the original behavioral variables, PCA scores, and cluster membership.
- Development of a $1 million marketing allocation based on customer value, predicted return probability, and growth or retention opportunity.

## Key Results

The first three principal components explained approximately 96.9% of the variation in the six customer-behavior variables.

Five final customer segments were identified:

- **VIP Loyal Customers:** 144 households
- **High-Value Engaged Customers:** 645 households
- **Occasional Customers:** 1,118 households
- **Infrequent Large-Basket Customers:** 126 households
- **Lapsed Low-Engagement Customers:** 295 households

The final PCA-based logistic regression model achieved a test ROC-AUC of approximately 0.800.

The recommended $1 million marketing allocation is:

| Segment | Allocation | Percent of Budget |
|---|---:|---:|
| Occasional Customers | $350,000 | 35% |
| High-Value Engaged Customers | $250,000 | 25% |
| Infrequent Large-Basket Customers | $200,000 | 20% |
| VIP Loyal Customers | $150,000 | 15% |
| Lapsed Low-Engagement Customers | $50,000 | 5% |
| **Total** | **$1,000,000** | **100%** |

The largest allocation is directed toward Occasional Customers because they represent the largest customer segment and have meaningful room to increase shopping frequency and future customer value. VIP customers remain strategically important but are already extremely likely to return, so they do not receive the largest allocation.

## Repository Structure

The repository contains the following main files:

- `project3.qmd` — Quarto source file containing the written analysis, R code, tables, and visualizations.
- `project3.html` — Rendered HTML report containing the final analysis and marketing recommendation.
- `project3.R` — R script containing the analysis code.
- `README.md` — Overview of the project, repository structure, and reproduction instructions.

## Reproducing the Analysis

The project was completed in R using the `completejourney`, `tidyverse`, `tidymodels`, and `factoextra` packages.

Install the required packages if necessary:

```r
install.packages(c(
  "completejourney",
  "tidyverse",
  "tidymodels",
  "factoextra"
))
```

To reproduce the final report:

1. Clone or download this repository.
2. Open the project in RStudio.
3. Install the required R packages if they are not already installed.
4. Open `project3.qmd`.
5. Render the Quarto document to HTML.

The dunnhumby data used in the analysis are loaded directly from the `completejourney` R package, so separate raw data files are not required.

A random seed of `4160` is used for reproducible data splitting and k-means clustering.

## Main Deliverable

The primary project deliverable is `project3.html`, which contains the complete analysis, customer segmentation results, logistic regression evaluation, and final $1 million marketing recommendation.
