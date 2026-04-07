# PCA and High-Dimensional Asset Analysis

## Overview
This project analyzes a high-dimensional panel of asset returns using dimensionality reduction techniques.

The goal is to identify common factors driving co-movements and explore the structure of financial markets.

## Data
- Dataset: Market.csv and SampleB.csv
- Dimensions:
  - Market: 180 × 2
  - SampleB: 180 × 90
- Frequency: Monthly returns

## Methodology

### 1. Data Cleaning and Exploration
- Checked for missing values (no missing data found)
- Identified outliers using IQR rule
- Performed descriptive statistics and histogram analysis

### 2. Dimensionality Reduction
- Applied Classical MDS (Multidimensional Scaling)
- Applied Sammon Mapping for local structure preservation
- Compared global vs local structure of assets

### 3. Principal Component Analysis (PCA)
- Standardized data before PCA
- Analyzed eigenvalues and variance explained
- Used scree plot to determine number of components

### 4. Factor Interpretation
- PC1 interpreted as market factor
- Compared PC1 with market returns
- Analyzed correlation and co-movement patterns

## Tools
- R
- tidyverse
- MASS

## Key Findings
- Financial return data is high-dimensional and noisy
- No single dominant factor explains all variation
- First few principal components capture common market movements
- PC1 is strongly correlated with market returns
- MDS and Sammon reveal clustering and outliers among assets

## How to Run
1. Prepare dataset:
   - Place `Market.csv` and `SampleB.csv` in the project folder
2. Run the script:
   ```r
   source("pca_analysis.R")
