### ===== Importing Data and Libraries =====

## Clearing the list
rm(list = ls())

## Installing the tidyverse package to access the libraries below
install.packages('tidyverse')
install.packages("caret")

## Importing the libraries
library(readxl)
library(dplyr)
library(leaps)     
library(ROCR)
library(kknn)
library(rpart)
library(caret)

## Reading the dataset
data = read_xlsx('HDB_data_2021_sample.xlsx')

## Handling missing values
# is.na() checks every single cell. If missing, return TRUE. Otherwise, return False. 
# colSums() calculates the sum of each column. True = 1, False = 0. 
# If no missing values, result should be 0 for each column. 

colSums(is.na(data))
# No missing values found.

# Summary gives statistical summary of each column. 
# If there are NA values, there would be a column saying so.

summary(data)
# No NA values.


### ===== Data Modification =====

## Adjusting resale prices
# Adding a new column adj_rp, which is resale price in thousands of dollars,
# to original dataset and removing resale_price.
data = data|>
  mutate(adj_rp = resale_price/1000)|>
  select(-resale_price)

## Boxplot visualisation of the data
boxplot(data$adj_rp,
        xlab = 'Distribution of Resale Prices',
        ylab = "Resale prices (in '000s)", cex.lab = 1.3)

## Calculation of outlier boundaries
q1 = quantile(data$adj_rp)[2]
q3 = quantile(data$adj_rp)[4]
iqr = q3 - q1
lower = q1 - 1.5 * iqr
upper = q3 + 1.5 * iqr

## Filter outliers in resale price
data = filter(data, lower < data$adj_rp & data$adj_rp < upper)

## Removing year as it constant
data = select(data, -year)

## Keeping a copy of the pre-modified data
original_data = data

## Reconstruction of all categorical data that is currently represented in binary
## Adds a new column, removes all the redundant ones

# Reconstructing 'month'
month_cols = grep("^month_", names(data), value = TRUE)
data$month = gsub("month_", "", month_cols[max.col(data[month_cols], ties.method = "first")])
data = data[ , !names(data) %in% month_cols]

# Reconstruct 'postal_2digits'
postal_cols = grep("^postal_2digits_", names(data), value = TRUE)
data$postal_2digits = gsub("postal_2digits_", "", 
                           postal_cols[max.col(data[postal_cols], ties.method = "first")])
data = data[ , !names(data) %in% postal_cols]

# Reconstruct 'town'
town_cols = grep("^town_", names(data), value = TRUE)
data$town = gsub("town_", "", 
                 town_cols[max.col(data[town_cols], ties.method = "first")])
data = data[ , !names(data) %in% town_cols]

# Reconstruct 'storey_range'
storey_cols = grep("^storey_range_", names(data), value = TRUE)
data$storey_range = gsub("storey_range_", "", 
                         storey_cols[max.col(data[storey_cols], ties.method = "first")])
data = data[ , !names(data) %in% storey_cols]

# Reconstruct 'flat_type'
flat_type_cols = grep("^flat_type_", names(data), value = TRUE)
data$flat_type = gsub("flat_type_", "", 
                      flat_type_cols[max.col(data[flat_type_cols], ties.method = "first")])
data = data[ , !names(data) %in% flat_type_cols]

# Reconstruct 'flat_model'
flat_model_cols = grep("^flat_model_", names(data), value = TRUE)
data$flat_model = gsub("flat_model_", "", 
                       flat_model_cols[max.col(data[flat_model_cols], ties.method = "first")])
data = data[ , !names(data) %in% flat_model_cols]

# Reconstruct 'MRT lines'
mrt_cols = c("NSL","EWL","NEL","CCL","DTL","TEL","LRT")
data$MRT_lines = apply(data[mrt_cols], 1, function(x){
  paste(mrt_cols[which(x == 1)], collapse = ",")
})
data$MRT_lines[data$MRT_lines == ""] = "None"
data = data[ , !names(data) %in% mrt_cols]

# Reconstruct 'Nearest primary school gender'
pri_cols = grep("^Nearest_primary_school_gender_", names(data), value = TRUE)
data$Nearest_primary_school_gender = gsub("Nearest_primary_school_gender_", "",
                                          pri_cols[max.col(data[pri_cols], ties.method = "first")])
data = data[ , !names(data) %in% pri_cols]

# Reconstruct 'Nearest GAI primary school gender'
gai_pri_cols = grep("^Nearest_GAI_primary_school_gender_", names(data), value = TRUE)
data$Nearest_GAI_primary_gender = gsub("Nearest_GAI_primary_school_gender_", "",
                                       gai_pri_cols[max.col(data[gai_pri_cols], ties.method = "first")])
data = data[ , !names(data) %in% gai_pri_cols]

# Reconstruct 'Nearest G primary school gender'
g_pri_cols = grep("^Nearest_G_primary_school_gender_", names(data), value = TRUE)
data$Nearest_G_primary_gender = gsub("Nearest_G_primary_school_gender_", "",
                                     g_pri_cols[max.col(data[g_pri_cols], ties.method = "first")])
data = data[ , !names(data) %in% g_pri_cols]

# Reconstruct 'Nearest secondary school gender'
sec_cols = grep("^Nearest_secondary_school_gender_", names(data), value = TRUE)
data$Nearest_secondary_school_gender = gsub("Nearest_secondary_school_gender_", "",
                                            sec_cols[max.col(data[sec_cols], ties.method = "first")])
data = data[ , !names(data) %in% sec_cols]

# Reconstruct 'Nearest GAI secondary school gender'
gai_sec_cols = grep("^Nearest_GAI_secondary_school_gender_", names(data), value = TRUE)
data$Nearest_GAI_secondary_gender = gsub("Nearest_GAI_secondary_school_gender_", "",
                                         gai_sec_cols[max.col(data[gai_sec_cols], ties.method = "first")])
data = data[ , !names(data) %in% gai_sec_cols]

# Reconstruct 'Nearest G primary school gender'
g_sec_cols = grep("^Nearest_G_secondary_school_gender_", names(data), value = TRUE)
data$Nearest_G_secondary_gender = gsub("Nearest_G_secondary_school_gender_", "",
                                       g_sec_cols[max.col(data[g_sec_cols], ties.method = "first")])
data = data[ , !names(data) %in% g_sec_cols]

# Reconstruct 'Nearest Hospital Ownership'
hosp_cols = grep("^Nearest_hospital_ownership_", names(data), value = TRUE)
data$Nearest_hospital_ownership = gsub("Nearest_hospital_ownership_", "",
                                       hosp_cols[max.col(data[hosp_cols], ties.method = "first")])
data = data[ , !names(data) %in% hosp_cols]

# Reconstruct 'Nearest Acute Hospital Ownership'
a_hosp_cols = grep("^Nearest_A_hospital_ownership_", names(data), value = TRUE)
data$Nearest_A_hospital_ownership = gsub("Nearest_A_hospital_ownership_", "",
                                         a_hosp_cols[max.col(data[a_hosp_cols], ties.method = "first")])
data = data[ , !names(data) %in% a_hosp_cols]

# Reconstruct 'ADF zones'
adf_cols = c("ADF_within_0.5km","ADF_within_1km","ADF_within_2km")
data$ADF_zone = apply(data[adf_cols], 1, function(x){
  zones = adf_cols[which(x == 1)]
  if(length(zones) == 0) return("None")
  return(paste(zones, collapse = ","))
})
data = data[ , !names(data) %in% adf_cols]

## Declare categorical and quantitative variables 
cat = c("month","postal_2digits","town","storey_range","mature","flat_type","flat_model",
        "beach_within_2km","waterbody_within_2km","MRT_lines","Nearest_primary_school_gender",
        "Nearest_GAI_primary_gender","Nearest_G_primary_gender","Nearest_secondary_school_gender",
        "Nearest_GAI_secondary_gender","Nearest_G_secondary_gender","Nearest_hospital_ownership",
        "Nearest_A_hospital_ownership","ADF_zone") 

quant = c("Remaining_lease","floor_area_sqm","max_floor_lvl","total_dwelling_units","X1room_sold",
          "X2room_sold","X3room_sold","X4room_sold","X5room_sold","exec_sold","multigen_sold",
          "studio_apartment_sold","X1room_rental","X2room_rental","X3room_rental","other_room_rental",
          "Dist_nearest_GHawker","nearest_ghawker_no_of_cooked_food_stalls","nearest_ghawker_no_of_mkt_produce_stalls",
          "nearest_ghawker_no_of_stalls","Dist_nearest_mall","no_malls_0.5km","no_malls_1km","no_malls_2km",
          "Dist_nearest_beach","Dist_nearest_waterbody","Dist_nearest_CC","Dist_nearest_station",
          "unique_no_mrt_0.5km","unique_no_mrt_1km","Dist_nearest_primary_school","no_primary_schools_1km",
          "no_primary_schools_2km","Dist_nearest_GAI_primary_school","no_GAI_primary_schools_1km",
          "no_GAI_primary_schools_2km","Dist_nearest_G_primary_school","no_G_primary_schools_1km",
          "no_G_primary_schools_2km","Dist_nearest_secondary_school","Dist_nearest_GAI_secondary_school",
          "Dist_nearest_G_secondary_school","Dist_nearest_jc","Dist_nearest_GAI_jc","Dist_nearest_G_jc",
          "Dist_nearest_polytechnic","Dist_nearest_university","Dist_nearest_hospital","Dist_nearest_A_hospital",
          "Dist_CBD","Dist_nearest_ADF")

data[cat] = lapply(data[cat], as.factor)


### ===== Exploratory Data Analysis =====

## ----- Univariate EDA: Quantitative Variables -----
## Histogram
# Set plot area
par(mfrow = c(2, 2)) 
par(mar = c(4, 4, 2, 1)) 

## Loop through each quantitative feature
for (var in quant) {
  hist(data[[var]], freq = FALSE, main = var,
       xlab = var, ylab = "Probability", 
       col = "grey", ylim = c(0, 0.2))
  x = seq(min(data[[var]], na.rm = TRUE), max(data[[var]], na.rm = TRUE), length.out = 200)
  y = dnorm(x, mean(data[[var]], na.rm = TRUE), sd(data[[var]], na.rm = TRUE))
  lines(x, y, col = "red") # Normal curve - Theoretical distribution based on mean and sd
  lines(density(data[[var]], na.rm = TRUE), col = "blue") # Density curve - Actual smoothed
  # distribution estimated from the data. If curves are similar, variable is close to normal.
}

# Interpretation: 1) Range of the x-axis
#                 2) Distribution: Symmetric, right-skew, left-skew
#                 3) Modality: Unimodal, bimodal, multimodal
#                 4) Suspected Outliers: Any visible gaps


## ----- Univariate EDA: Categorical Variables ------
## Barplot
# Set plot area
par(mfrow = c(2, 2)) 
par(mar = c(4, 4, 2, 1)) 
for (var in cat) {
  tab = table(data[[var]])
  barplot(tab,
          xlab = var)
}

## ----- Bivariate EDA: Quantitative vs Resale Price -----
# Set plot area
par(mfrow = c(2, 2)) 
par(mar = c(4, 4, 2, 1)) 

## Loop through each quantitative feature 
for (var in quant) {
  plot(data[[var]], data$adj_rp,
       main = paste(var, "vs Resale Price (in '000s)"),
       xlab = var,
       ylab = "Resale Price (in '000s)",
       col = "lightblue",
       pch = 20)
  # Print correlation
  corr_val = cor(data[[var]], data$adj_rp)
  print(paste("Correlation between", var, "and resale price:", round(corr_val, 3)))
}
# Interpretation: 1) Direction: Positive, negative
#                 2) Strength: Strong, moderate, weak
#                 3) Form: Linear, non-linear
#                 4) Variability: Stability of response with regressor
# Look at the Correlation between resale_price and quantitative variables

## ----- Bivariate EDA: Categorical vs Resale Price ----- 
# Set plot area
par(mfrow = c(2, 2)) 
par(mar = c(4, 4, 2, 1))

## Loop through each categorical feature 
for (var in cat) {
  boxplot(data$adj_rp ~ data[[var]], 
          main = paste(var, "vs Resale Price (in '000s)"), 
          xlab = var, 
          ylab = "Resale Price (in '000s)", 
          col = c("lightblue", "lightgreen"), 
          border = "black")
}
# Reset plot area
par(mfrow = c(1, 1)) 
# Compare the median and IQR(if possible), then comment on the possible association


### ===== Modelling the data =====
## Variable selection for linear regression
variables = c('adj_rp', 'Remaining_lease', 'floor_area_sqm', 'max_floor_lvl',
              'total_dwelling_units', 'Dist_nearest_GHawker', 'Dist_nearest_mall',
              'Dist_nearest_beach', 'Dist_nearest_waterbody', 'Dist_nearest_CC',
              'Dist_nearest_station', 'Dist_nearest_primary_school', 
              'Dist_nearest_secondary_school', 'Dist_nearest_jc', 'Dist_nearest_polytechnic',
              'Dist_nearest_university', 'Dist_nearest_hospital', 'Dist_CBD')

df_test = original_data[,variables]
select = regsubsets(adj_rp ~ ., data = df_test, method = 'backward', nvmax = 17)
sel_sum = summary(select)
best_size = which.max(sel_sum$adjr2) #15 predictors is the best model
best_vars = names(coef(select, best_size))[-1]
lm_data = original_data[, c('adj_rp', best_vars)]


## Variable selection for K nearest neighbours
# Selecting only quantitative variables as KNN uses euclidean distance to vote
knn_data = original_data|>
  select('adj_rp', all_of(quant))

#Splitting data into training and test set (70:30)
ntrain = round(nrow(original_data) * 0.70)
set.seed(987654)
n = sample(1:nrow(original_data), ntrain)
lm_train = lm_data[n,]   
lm_test = lm_data[-n,] 
knn_train = knn_data[n,]   
knn_test = knn_data[-n,]
tree_train = original_data[n,]   
tree_test = original_data[-n,]

## Linear regression 
lm = lm(adj_rp ~ ., data = lm_train)
lm_pred = predict(lm, newdata = lm_test)
lm_adj_rsq = summary(lm)$adj.r.squared
lm_MSE = mean((lm_test$adj_rp - lm_pred)^2)
lm_RMSE = sqrt(lm_MSE)     

# plot actual prices against resale prices and use 45 degree line as reference for perfect prediction 
plot(x = lm_pred, y =lm_test$adj_rp,
     pch = 16, col = "red", cex = 0.5,
     xlab = "Predicted Resale Prices (in '000s)",
     ylab = "Actual Resale Prices (in '000s)",
     main = "Predicted vs Actual Resale Prices (Linear Regression)")
abline(a = 0, b = 1, col = "blue")

## K nearest neighbours
knn = train.kknn(adj_rp ~ ., data = knn_train, kmax = round(sqrt(ntrain)) , kernel = 'optimal')
best_k = knn$best.parameters$k       # best value of k is 6
knn_pred = (kknn(adj_rp ~ ., knn_train, knn_test, k = best_k, kernel = 'optimal'))$fitted.values
knn_MSE = mean((knn_test$adj_rp - knn_pred)^2)
knn_RMSE = sqrt(knn_MSE)

# plot actual prices against resale prices and use 45 degree line as reference for perfect prediction 
plot(x = knn_pred, y = knn_test$adj_rp,
     pch = 16, col = "red", cex = 0.5,
     xlab = "Predicted Resale Prices (in '000s)",
     ylab = "Actual Resale Prices (in '000s)",
     main = "Predicted vs Actual Resale Prices (KNN) ")
abline(a = 0, b = 1, col = "blue")


# Regression tree
tree = rpart(adj_rp ~ ., method = 'anova', data = tree_train, cp = 0.001)
best_cp = tree$cptable[which.min(tree$cptable[,'xerror']), 'CP']
best_tree = prune(tree, cp = best_cp)
length(unique(best_tree$where))     #59 leaves, plot is unlikely to be interpretable
tree_pred = predict(best_tree, newdata = tree_test, type = 'vector') 
tree_MSE = mean((tree_test$adj_rp - tree_pred)^2)
tree_RMSE = sqrt(tree_MSE)

# plot actual prices against resale prices and use 45 degree line as reference for perfect prediction 
plot(x = tree_pred, y = tree_test$adj_rp,
     pch = 16, col = "red", cex = 0.5,
     xlab = "Predicted Resale Prices (in '000s)",
     ylab = "Actual Resale Prices (in '000s)",
     main = "Predicted vs Actual Resale Prices (Decision Tree) ")
abline(a = 0, b = 1, col = "blue")









