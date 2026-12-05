# Phishing Websites Detection Using R

## Project Overview

This project analyzes the Phishing Websites Dataset from the UCI Machine Learning Repository to identify differences between phishing and legitimate websites using statistical analysis and machine learning.

## Dataset

- **Source:** [UCI Machine Learning Repository](https://archive.ics.uci.edu/dataset/327/phishing+websites)
- **Records:** 11,055
- **Variables:** 30 predictors and 1 target variable
- **Target:** -1 = Phishing, 1 = Legitimate

## Project Implementation

The project was implemented in R and includes:

1. Data cleaning and preparation.
2. Exploratory Data Analysis (EDA).
3. Statistical analysis using Chi-Square tests and Logistic Regression.
4. Machine learning using Random Forest.
5. Model evaluation using classification metrics.

## Results

The Random Forest model achieved the following results on the test dataset:

| Metric | Result |
|---|---|
| Accuracy | 96.47% |
| Precision | 97.61% |
| Recall | 94.35% |
| F1-Score | 95.95% |

## Tools and Libraries

- R and RStudio
- `caret`
- `ranger`
- `ggplot2`

## How to Run

1. Install R and RStudio.
2. Download or clone this repository.
3. Install the required R packages.
4. Open `scripts/01_data_preparation.R` in RStudio.
5. Set the working directory to the project root and run the script.

The script uses the dataset located in `data/raw/Training Dataset.arff`.

## Project Files

- `scripts/01_data_preparation.R`: R code for data preparation, analysis, and machine learning.
- `data/raw/`: Original dataset.
- `data/processed/`: Processed dataset.