
# DiamondValue

### Predicting Diamond Prices Based on Physical and Quality Characteristics

## Project Overview

DiamondValue is a statistical data science project that investigates the relationship between diamond characteristics and prices and develops regression models to predict diamond prices using R.

## Project Objectives

- Explore and analyze diamond characteristics.
- Investigate the relationship between diamond characteristics and price.
- Develop and compare three regression models.
- Identify the most suitable model for diamond price prediction.

## Dataset

- Source: [Diamonds Dataset - Kaggle](https://www.kaggle.com/datasets/shivam2503/diamonds)
- Original observations: 53,940
- Observations after cleaning: 53,695
- Target variable: Price (USD)
- Selected predictors: Carat, Cut, Color, and Clarity

## Methodology

1. Data Cleaning and Preprocessing
2. Descriptive Statistics
3. Data Visualization
4. Correlation and Relationship Analysis
5. Logarithmic Transformation
6. Data Splitting (70% Training, 15% Validation, 15% Testing)
7. Regression Modeling
8. Model Evaluation and Comparison
9. Final Model Selection and Prediction

## Model Comparison

The following results were obtained using the validation dataset:

| Model | R² | MAE (USD) | RMSE (USD) |
|---|---:|---:|---:|
| Simple Linear Regression | 0.8449 | 1,031.45 | 1,583.46 |
| Multiple Linear Regression | 0.9154 | 808.15 | 1,169.08 |
| Log-Transformed Regression | **0.9599** | **407.40** | **805.57** |

## Final Model

Log-Transformed Multiple Linear Regression was selected as the final model.

### Test Results

| Metric | Result |
|---|---:|
| R² | 0.9603 |
| MAE | $397.37 |
| RMSE | $789.69 |

The final model explained approximately 96.03% of the variation in diamond prices in the test dataset.

## Price Prediction Example

- Carat: 1
- Cut: Ideal
- Color: D
- Clarity: VS1

**Predicted Price: $6,904.25**

## Tools and Technologies

- R
- RStudio
- GitHub

## Project Files

| File | Description |
|---|---|
| DiamondValue.R | Complete R code |
| diamonds.csv | Original dataset |
| DiamondValue.Rproj | RStudio project file |
| README.md | Project documentation |

## How to Run

1. Download the project files.
2. Open DiamondValue.Rproj in RStudio.
3. Ensure diamonds.csv is in the project folder.
4. Open DiamondValue.R and run the script.

