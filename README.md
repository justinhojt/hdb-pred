# HDB Resale Price Prediction

DSE1101 group project (team of 4), National University of Singapore. Predicts Singapore HDB resale prices from flat, location and amenity-distance features, comparing **linear regression** (benchmark), **K-Nearest Neighbours** and a **pruned regression tree**. Written in R.

## Results

Evaluated on a 30% held-out test set (1,759 flats). RMSE is in S$ thousands.

| Model | Test RMSE | Notes |
|---|---|---|
| Linear regression | 60.6430 | 15 predictors chosen by backward selection; adjusted R² 0.8274 |
| KNN | 66.3578 | k = 6, chosen by cross-validation on the training set; quantitative predictors only |
| **Decision tree** | **56.6188** | Pruned with CV-selected cp; 59 leaves |

The decision tree performed best, suggesting non-linear effects and interactions matter. Linear regression tended to underestimate higher-priced flats. KNN likely suffered from the large number of predictors. Full discussion is in the [report](DSE1101%20Project%20Report%20Group%203.pdf).

## Approach

1. **Data:** 6,000 sampled 2021 HDB resale transactions, 230 variables.
2. **Cleaning:** removed price outliers using Tukey's rule (1.5 × IQR), leaving 5,865 observations. Dummy-coded categorical columns were reconstructed into factors for EDA.
3. **EDA:** histograms and bar plots (univariate); scatterplots, boxplots and correlations against resale price (bivariate).
4. **Variable selection (linear regression):** 17 shortlisted predictors based on external research on HDB price determinants, then backward selection with `regsubsets()` on adjusted R², giving 15 variables.
5. **Split:** 70/30 train/test (4,106 / 1,759), seed `987654`.
6. **Models:** `lm`, `kknn` (optimal kernel), `rpart` with `cp = 0.001`, then pruned at the cp that minimises cross-validated error.

## Repository structure

```
├── DSE1101 Project Code Group 3.R        Full analysis script
├── DSE1101 Project Report Group 3.pdf    Project report
├── LICENSE
└── data/
    ├── HDB_data_2021_sample.xlsx         Dataset used by the script
    └── HDB_resale_prices.zip             Original data package (xlsx, readme, data context PDF)
```

## Running the code

**Requirements:** R with the following packages.

```r
install.packages(c("tidyverse", "caret", "leaps", "ROCR", "kknn"))
# readxl and dplyr are included in tidyverse; rpart ships with R
```

**Steps**

1. Clone the repo and open `DSE1101 Project Code Group 3.R` in RStudio.
2. The script reads `HDB_data_2021_sample.xlsx` from the working directory. Since the file lives in `data/`, either set the working directory to `data/` or change the read line to:

   ```r
   data = read_xlsx("data/HDB_data_2021_sample.xlsx")
   ```

3. Run the script top to bottom. It prints the EDA summaries and draws the plots, then fits the three models. RMSE values are stored in `lm_RMSE`, `knn_RMSE` and `tree_RMSE`.

Results should reproduce with the fixed seed (`987654`).

## Limitations

- Variable selection relied partly on secondary research because of strong multicollinearity among predictors, so some relevant variables may have been missed.
- Outlier removal and the `regsubsets()` selection step were run on the full cleaned dataset before the train/test split, so the linear regression test RMSE may be slightly optimistic.
- Future work: collinearity reduction, Lasso, and Random Forests.

## Data source

HDB resale transactions sourced from [data.gov.sg](https://data.gov.sg) and other open sources. Cleaned data shared by Nathanael Lam Zhao Dian from his Honours Thesis. See the readme and context PDF inside `data/HDB_resale_prices.zip`.

## Authors

Justin Ho Junting, Gavin Lee Jin Yi, Chin Yung Xuen, Chin Yan Ying. National University of Singapore.
