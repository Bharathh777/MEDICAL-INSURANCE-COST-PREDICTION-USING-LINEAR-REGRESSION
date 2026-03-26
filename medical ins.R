
install.packages("ggplot2")
install.packages("dplyr")
install.packages("caTools")
install.packages("corrplot")

# 2. Load libraries
library(ggplot2)
library(dplyr)
library(caTools)
library(corrplot)

# 3. Set working directory
setwd("D:/")

# 4. Import dataset
insurance <- read.csv("insurance.csv")

# 5. View dataset
head(insurance)
str(insurance)
summary(insurance)

# 6. Check missing values
sum(is.na(insurance))

# 7. Convert categorical variables
insurance$sex <- as.factor(insurance$sex)
insurance$smoker <- as.factor(insurance$smoker)
insurance$region <- as.factor(insurance$region)

# -------------------------------
# Exploratory Data Analysis (EDA)
# -------------------------------

# Age vs Charges
ggplot(insurance, aes(x=age, y=charges)) +
  geom_point(color="blue") +
  ggtitle("Age vs Insurance Charges")

# BMI vs Charges
ggplot(insurance, aes(x=bmi, y=charges)) +
  geom_point(color="red") +
  ggtitle("BMI vs Insurance Charges")

# Smoker vs Charges
ggplot(insurance, aes(x=smoker, y=charges)) +
  geom_boxplot(fill="orange") +
  ggtitle("Smoker vs Insurance Charges")

# -------------------------------
# Correlation Matrix
# -------------------------------

numeric_data <- insurance %>%
  select(age, bmi, children, charges)

cor_matrix <- cor(numeric_data)

corrplot(cor_matrix, method="circle")

# -------------------------------
# Split Dataset (80/20)
# -------------------------------

set.seed(123)

split <- sample.split(insurance$charges, SplitRatio = 0.8)

train_data <- subset(insurance, split == TRUE)
test_data <- subset(insurance, split == FALSE)

# -------------------------------
# Linear Regression Model
# -------------------------------

model <- lm(charges ~ age + sex + bmi + children + smoker + region,
            data = train_data)

summary(model)

# -------------------------------
# Predictions
# -------------------------------

predictions <- predict(model, newdata=test_data)

# -------------------------------
# Model Evaluation
# -------------------------------

# MAE
MAE <- mean(abs(predictions - test_data$charges))
MAE

# MSE
MSE <- mean((predictions - test_data$charges)^2)
MSE

# RMSE
RMSE <- sqrt(MSE)
RMSE

# R Square
summary(model)$r.squared

# -------------------------------
# Actual vs Predicted Plot
# -------------------------------

plot(test_data$charges, predictions,
     xlab="Actual Charges",
     ylab="Predicted Charges",
     main="Actual vs Predicted Insurance Charges")

abline(0,1,col="red")
