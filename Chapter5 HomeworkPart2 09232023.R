

install.packages("randomForest")


# Load the required library
library(randomForest)

# Set the seed for reproducibility
set.seed(100)

# 1. Import the data and convert relevant variables into factors
# Assuming 'data' is your dataset
mydata$Competitive <- as.factor(mydata$Competitive)
mydata$Category <- as.factor(mydata$Category)
mydata$Weekend <- as.factor(mydata$Weekend)

# 2. Separate the dataset into training and test sets
# Assuming 'data' is your dataset
train_indices <- sample(1:nrow(mydata), 1000)
train_set <- mydata[train_indices, ]
test_set <- mydata[-train_indices, ]

# 3. Build random forests with different values of 'mtry'
# Set the seed for reproducibility
set.seed(1000)

# Random forest with mtry=5 (basic bagging)
rf_bagging <- randomForest(Competitive ~ ., data = train_set, ntree = 1000, mtry = 5, importance = TRUE)
rf_bagging_pred <- predict(rf_bagging, newdata = test_set, type = "response")

# Random forest with mtry=2 (random forest)
rf_forest <- randomForest(Competitive ~ ., data = train_set, ntree = 1000, mtry = 2, importance = TRUE)
rf_forest_pred <- predict(rf_forest, newdata = test_set, type = "response")

# 4. Retrieve and display the confusion matrix and accuracy for the random forest (mtry=2)
confusion_matrix_rf <- table(rf_forest_pred, test_set$Competitive)
accuracy_rf <- sum(diag(confusion_matrix_rf)) / sum(confusion_matrix_rf)
cat("Random Forest Accuracy:", accuracy_rf, "\n")

# 5. Create an error matrix and plot the error rates
# Assuming you have vectors of error rates for bagging and random forest (OOB and Test)
# You can combine them into a matrix
error_matrix <- cbind(OOB_Bagging_Errors, OOB_RandomForest_Errors, Test_Bagging_Errors, Test_RandomForest_Errors)

# Plot the error rates against the number of trees
matplot(1:1000, error_matrix, type = "l", xlab = "Number of Trees", ylab = "Error Rate",
        col = c("blue", "red", "green", "purple"), lty = 1, lwd = 2)
legend("topright", legend = c("OOB Bagging", "OOB Random Forest", "Test Bagging", "Test Random Forest"),
       col = c("blue", "red", "green", "purple"), lty = 1, lwd = 2)

# 6. Answer questions based on the plot and explanations
# - The number of trees (B) in a random forest affects model performance. Increasing B can improve the model's accuracy up to a point, but very large B values may not provide significant improvements and can lead to longer training times. A large B does not necessarily lead to overfitting.
# - OOB errors are computed during training using the out-of-bag samples, while test errors are computed on a separate test dataset that the model has not seen during training.
# - Bagging and random forests both use bootstrap sampling and aggregation of predictions, but random forests introduce an additional level of randomness by selecting a random subset of predictors at each split. Random forests typically outperform bagging because they reduce overfitting and increase model diversity.

# 7. Show variable importance and plot it
var_importance_rf <- importance(rf_forest, type = 2)
varImpPlot(var_importance_rf, main = "Variable Importance (MeanDecreaseGini)")

# Identify the most influential predictor variable
most_influential_variable <- rownames(var_importance_rf)[which.max(var_importance_rf$MeanDecreaseGini)]
cat("Most Influential Predictor Variable:", most_influential_variable, "\n")
