data <- read.csv("C:/Users/RUPESH/Downloads/Mall_Customers.csv")

head(data)

str(data)

summary(data)

dim(data)

# Preprocessing

colSums(is.na(data)) # Check missing values

data$Genre <- as.factor(data$Genre) # Convert Gender to factor

colnames(data) <- c("CustomerID", "Gender", "Age", "Income", "Score") # Rename columns

duplicated_attributes <- duplicated(data[, c("Gender", "Age", "Income", "Score")])
sum(duplicated_attributes) # Check duplicates

boxplot(data$Income, main = "Distribution of Annual Income (k$)", ylab = "Annual Income (k)", col = "lightgreen", border = "darkgreen")  # Checking Outliers of Income

# Data Manipulation
# install.packages("dplyr")
library(dplyr)
avg_spend_gender <- data %>% group_by(Gender) %>% summarise(avg_score = mean(Score))  # Average spending per gender
avg_spend_gender

data$AgeGroup <- cut(data$Age, breaks = c(17, 30, 45, 60, 70), labels = c("Young", "Adult", "Middle-aged", "Senior")) # Categorize Age into Age Groups
age_group_counts <- table(data$AgeGroup)

bar_points <- barplot(age_group_counts, main = "Distribution of Customers by Age Group", xlab = "Age Group", ylab = "Number of Customers", col = "skyblue",
                      border = "black")   # Barplot of Distribution of Customers by Age Group
text(x = bar_points, y = age_group_counts, labels = age_group_counts, pos = 1, cex = 1)

high_spenders <- subset(data, Score > 70) # Filter high-spending customers
high_spenders

data$Spend_to_Income_Ratio <- data$Score / data$Income # Spend-To-Income Ratio
data

# Customers with both high Income and Score
high_income_high_spending_customers <- data %>% filter(Income > 80 & Score > 70) %>% arrange(Gender) 
print(high_income_high_spending_customers)

# Histogram of Spending Score Distribution
hist(data$Score, main = "Spending Score Distribution", xlab = "Score", col = "lightblue", border = "black", breaks = 20)

# Correlation Heatmap of Numerical Features
# install.packages("corrplot")
library(corrplot)
numerical_data <- data[, c("Age", "Income", "Score", "Spend_to_Income_Ratio")]
correlation_matrix <- cor(numerical_data)
corrplot(correlation_matrix, method = "color",
         tl.col = "black", tl.srt = 45, addCoef.col = "black",
         main = "\nCorrelation Heatmap of Numerical Features")

# Boxplot of Income Distribution By Gender
boxplot(Income ~ Gender, data = data,
        main = "Income Distribution by Gender",
        xlab = "Gender",
        ylab = "Annual Income (k$)",
        col = c("lightpink", "lightblue"))

# Scatter Plot of Income vs. Spending Score by Gender
plot(data$Income, data$Score,
     main = "Income vs. Spending Score by Gender",
     xlab = "Annual Income (k$)",
     ylab = "Spending Score (1-100)",
     col = as.numeric(data$Gender),
     pch = 16,
     cex = 1.5)
legend("topright", legend = levels(data$Gender), col = 1:length(levels(data$Gender)), pch = 16)

data$ScoreCategory <- ifelse(data$Score > 70, "High", ifelse(data$Score < 40, "Low", "Medium"))
head(data)

table(data$ScoreCategory)

set.seed(42)
index <- sample(1:nrow(data), 0.7*nrow(data))
train <- data[index, ]
test <- data[-index, ]

# Regression
model_reg <- lm(Score ~ Age + Income, data=train)
summary(model_reg)
pred_reg <- predict(model_reg, test)
rmse <- sqrt(mean((pred_reg - test$Score)^2))
rmse

# Classification
library(rpart)
model_clf <- rpart(ScoreCategory ~ Age + Income, data=train)
pred_clf <- predict(model_clf, test, type="class")
table(pred_clf, test$ScoreCategory) # Confusion Matrix
mean(pred_clf == test$ScoreCategory) # Accuracy

# Clustering
data_scaled <- scale(data[, c("Age", "Income", "Score")])

means <- attr(data_scaled, "scaled:center")
sds <- attr(data_scaled, "scaled:scale")
unscaled_centers_income <- kmodel$centers[, "Income"] * sds["Income"] + means["Income"]
unscaled_centers_score <- kmodel$centers[, "Score"] * sds["Score"] + means["Score"]

kmodel <- kmeans(data_scaled, centers = 3)
data$Cluster <- as.factor(kmodel$cluster)
plot(data$Income, data$Score, main = "Income vs. Spending Score by Cluster", xlab = "Annual Income (k$)", ylab = "Spending Score (1-100)",
     col = as.numeric(data$Cluster), pch = 16, cex = 1.5)
points(unscaled_centers_income, unscaled_centers_score, col = 1:3, pch = 2, cex = 2, lwd = 3)  
legend("topright", legend = levels(data$Cluster), col = 1:length(levels(data$Cluster)), pch = 16)