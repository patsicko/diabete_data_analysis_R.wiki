
# Load required packages

```r
library(tidyverse)
library(caret)
library(corrplot)
library(naniar)
library(GGally)
library(rpart)
library(rpart.plot)
library(randomForest)
```

# Load the diabetes.csv file into R

```r
df <- read.csv("D:/MY DOCUMENTS/Greenstars/DATASETS/diabetes.csv")              
```

# Print first few rows of the diabetes dataframe.

```r
head(df) # prints the first 6 rows

# To print a certain number of rows, use
# head(df, n = 10)
```

# Determine the shape of the dataset

```r
dim(df)
```

# Print the structure of the dataset

```r
str(df)
```

# Print summary statistics of the diabetes data

```r
print(summary(df))
anyNA(df) # check if there is any missing values in the data
sum(is.na(df)) # Count the number of missing values in the data
vis_miss(df) # Visually inspect the data for missing values
```

# Create histogram for variables one by one.

```r
hist(df$Pregnancies, main = "Pregnancies", xlab ="Value")
hist(df$Glucose, main = "Glucose", xlab ="Value")
hist(df$BloodPressure, main = "BloodPressure", xlab ="Value")
hist(df$SkinThickness, main = "SkinThickness", xlab ="Value")
hist(df$Insulin, main = "Insulin", xlab ="Value")
hist(df$BMI, main = "BMI", xlab ="Value")
hist(df$DiabetesPedigreeFunction, main = "DiabetesPedigreeFunction", xlab ="Value")
hist(df$Age, main = "Age", xlab ="Value")
hist(df$Outcome, main = "Outcome", xlab ="Value")
```

# Set up the plotting area

```r
par(mfrow = c(3, 3), mar = c(2, 2, 2, 1), oma = c(0, 0, 2, 0), cex.main = 0.8)
```

# Loop through each column to create histogram

```r
for (i in 1:ncol(df)) {  
  hist(df[[i]], main = names(df)[i], xlab ="Value")
}
```

# Inspect data for rows with 0s that should not be there

```r
view(df)
```

# Equivalent standard for loop

```r
result_for <- vector("logical", ncol(df))
names(result_for) <- names(df)
for (i in 1:ncol(df)) {
  col <- df[[i]]
  result_for[i] <- any(col == 0)
}
print(result_for)
```

# Count zeros and replace with NA

```r
zero_counts <- apply(df, 2, function(col) sum(col == 0))
print(zero_counts)

columns_to_replace <- c("Glucose", "BloodPressure", "SkinThickness", "Insulin", "BMI")  
for (col in columns_to_replace) {
  if (col %in% names(df)) {
    df[[col]][df[[col]] == 0] <- NA
  }
}
```

# Verify changes and perform mean imputation

```r
zero_counts_after <- apply(df, 2, function(col) sum(col == 0, na.rm = TRUE))
print(zero_counts_after)
anyNA(df)
vis_miss(df)

cols_with_na <- colnames(df)[colSums(is.na(df)) > 0]
print("Columns with missing values:")
print(cols_with_na)

for (col in cols_with_na) {
  if (is.numeric(df[[col]])) {
    mean_val <- mean(df[[col]], na.rm = TRUE)
    df[[col]][is.na(df[[col]])] <- mean_val
  }
}
view(df)
na_counts_after <- colSums(is.na(df))
print("NA counts after imputation:")
print(na_counts_after)
print(summary(df))
```

# Data Transformation with dplyr

```r
diabetes_selected <- df %>%
  select(Pregnancies, Glucose, BMI, Age, Outcome)

diabete_no_outcome <- select(diabetes_selected, -Outcome)
print(diabetes_selected)
print(diabete_no_outcome)

diabete_starts_with_B <- select(df, starts_with("B"))
print(diabete_starts_with_B)

diabete_ends_with_n <- select(df, ends_with("n"))
print(names(diabete_ends_with_n))
```

# Filter patients and create new variables

```r
high_glucose <- df %>% filter(Glucose > 120)
print(high_glucose)

diabete_underweight_overweight <- filter(df, BMI < 18.5 | BMI > 25)
print(diabete_underweight_overweight)

overweight_and_diabetes_positive <- filter(df, BMI > 25, Outcome == 1)
print(overweight_and_diabetes_positive)

df <- df %>%
  mutate(BMI_Category = case_when(
    BMI < 18.5 ~ "Underweight",
    BMI >= 18.5 & BMI < 25 ~ "Normal",
    BMI >= 25 & BMI < 30 ~ "Overweight",
    BMI >= 30 ~ "Obese"
  ))

df <- df %>%
  mutate(age_group = case_when(
    Age < 30 ~ "Young",
    Age >= 30 & Age < 50 ~ "Middle",
    Age >= 50 & Age < 70 ~ "Senior",
    Age >= 70 ~ "Elderly"
  ))

diabetes_sorted_desc <- df %>% arrange(desc(Age))
print(diabetes_sorted_desc)

diabetes_DPF_renamed <- df %>% rename(DPF = DiabetesPedigreeFunction)
print(diabetes_DPF_renamed)

glucose_summary <- df %>%
  group_by(Outcome) %>%
  summarise(avg_glucose = mean(Glucose, na.rm = TRUE))
print(glucose_summary)
```

# Boxplot and Outlier Detection

```r
numeric_columns <- select(df, -c(Outcome, BMI_Category, age_group))
for (col in colnames(numeric_columns)) {
  z_scores <- scale(df[[col]])
  outliers_z <- which(abs(z_scores) > 3)
  print(paste("Z-score outliers in", col, ":", length(outliers_z)))
}
```

# Detecting Outliers using IQR

```r
for (col in colnames(numeric_columns)) {
  Q1 <- quantile(df[[col]], 0.25, na.rm = TRUE)
  Q3 <- quantile(df[[col]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  outliers_iqr <- which(df[[col]] < lower_bound | df[[col]] > upper_bound)
  print(paste("IQR outliers in", col, ":", length(outliers_iqr)))
}
```
