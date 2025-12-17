###import library
install.packages(c("ggplot2", "reshape2", "dplyr", "corrplot",
                   "ResourceSelection", "MASS", "caret"))

library(ggplot2)
library(reshape2)
library(dplyr)
library(corrplot)
library(ResourceSelection)
library(MASS)
library(caret)

###DataSet

data <- adult

colnames(data) <- c(
  "age",
  "workclass",
  "final_weight",      #fnlwgt
  "education",
  "education_number",  #education_num
  "marital_status",    #marital_status
  "occupation",
  "relationship",
  "race",
  "sex",
  "capital_gain",      #capital gain
  "capital_loss",      #capital loss
  "hours_per_week",    #hours per week
  "native_country",    #native country
  "income"
)


#Dimensions
dim(data)

#Missing values
sum(is.na(data))

#replace ? with NA
data[data == " ?"] <- NA

#Calculate NA percentage in the dataset
print(sapply(data, function(data){ sum(is.na(data)==T) * 100 /length(data) }))

#Because the NA values only account for more than 5% at max, so we can remove it
data <- na.omit(data)

sum(is.na(data))

#remove whitespace from the beginning of the string of each column
data[]<- lapply(data,trimws)

#change data types to numeric and factor
num_var <- c("age","final_weight","education_number",
             "capital_gain","capital_loss","hours_per_week")
data[num_var] <- sapply(data[num_var], as.numeric)

categ_var <- c("workclass","education","marital_status",
               "occupation","relationship","race",
               "sex","native_country")
data[,categ_var] <- lapply(data[,categ_var],factor)

str(data)

data

#Exploration - Correlation 

corr_var <- c("age","final_weight","education_number",
              "capital_gain","capital_loss","hours_per_week","income")
data$income<-ifelse(data$income =='<=50K',0,1)
data$income <- as.numeric(data$income)
correlation <- round(cor(data[corr_var]),2)
correlation

corrplot(correlation, 
         method = "color",
         col = colorRampPalette(c("blue", "white", "red"))(200),
         addCoef.col = "black",   # shows correlation numbers
         tl.col = "black",
         tl.cex = 0.8)

unique(data$income)

#Remove Final weight, capital gain, capital loss

data1 <- data
data1$final_weight = NULL
data1$capital_gain = NULL
data1$capital_loss = NULL
str(data1)

###Rename Factors

#Rename income
data1$income <- factor(ifelse(data1$income == 0, "<=50K", ">50K"))
unique(data1$income)

#Rename education
data1$education <- as.character(data1$education)
data1$education[data1$education == "Bachelors" | data1$education == "Masters" | data1$education == "Doctorate" | data1$education == "Prof-school"] <- "Higher Education"
data1$education[data1$education == "Assoc-acdm" | data1$education == "Assoc-voc"] <- "Associates Degree"
data1$education[data1$education == "HS-grad" | data1$education == "12th" | data1$education == "11th" | data1$education == "10th"] <- "High School"
data1$education[data1$education == "Some-college"] <- "Some College"
data1$education[data1$education == "Preschool" | data1$education == "1st-4th" | data1$education == "5th-6th" | data1$education == "7th-8th" | data1$education == "9th"] <- "Others"
unique(data1$education)

#Rename Workclass
data1$workclass <- as.character(data1$workclass)
data1$workclass[data1$workclass == "State-gov" | data1$workclass == "Local-gov" | data1$workclass == "Federal-gov"] <- "Government"
data1$workclass[data1$workclass == "Self-emp-not-inc" | data1$workclass == "Self-emp-inc"] <- "Self_Employment"
data1$workclass[data1$workclass == "Without-pay"] <- "Unemployment"
unique(data1$workclass)


#Rename occupation 
data1$occupation <- as.character(data1$occupation)
data1$occupation[data1$occupation == "Adm-clerical" | data1$occupation == "Exec-managerial"] <- "White_collar"
data1$occupation[data1$occupation == "Handlers-cleaners" |data1$occupation ==  "Transport-moving" | data1$occupation == "Farming-fishing" |data1$occupation == "Machine-op-inspct" |data1$occupation == "Craft-repair" ] <- "Blue_collar"
data1$occupation[data1$occupation == "Tech-support" | data1$occupation == "Protective-serv" | data1$occupation == "Priv-house-serv" | data1$occupation == "Other-service"] <- "Service"
data1$occupation[data1$occupation == "Prof-specialty"] <- "Professional"
data1$occupation[data1$occupation == "Armed-Forces"] <- "Other"
unique(data1$occupation)

#Rename Race

data1$race <- ifelse(data1$race == "White", "White", "Non-White")
data1$race <- factor(data1$race, levels = c("White", "Non-White"))
unique(data1$race)

# Reclassify Native Country
data1$native_country <- ifelse(data1$native_country == "United-States",
                               "US",
                               "Non-US")

data1$native_country <- factor(data1$native_country)
table(data1$native_country)

unique(data1$relationship)
unique(data1$income)
#Exploratory data
library(ggplot2)
install.packages("patchwork")
library(patchwork)   # for combining plots

# Ensure income is a factor
data1$income <- as.factor(data1$income)

# Set consistent color palette
income_colors <- c("<=50K" = "lightgreen", ">50K" = "salmon")

# -----------------------------
# 1. Histogram by Income
# -----------------------------
p1 <- ggplot(data1, aes(x = age, fill = income)) +
  geom_histogram(binwidth = 5, color = "black", alpha = 0.7) +
  facet_wrap(~ income) +
  ggtitle("Age Distribution by Income Category") +
  scale_fill_manual(values = income_colors) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# -----------------------------
# 2. Density Plot
# -----------------------------
p2 <- ggplot(data1, aes(x = age, fill = income)) +
  geom_density(alpha = 0.4) +
  ggtitle("Age Density by Income") +
  scale_fill_manual(values = income_colors) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# -----------------------------
# 3. Education Proportional Bar Chart
# -----------------------------
p3 <- ggplot(data1, aes(x = education, fill = income)) +
  geom_bar(position = "fill") +
  coord_flip() +
  ggtitle("Education Levels by Income (Proportional)") +
  ylab("Proportion") +
  scale_fill_manual(values = income_colors) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# -----------------------------
# 4. Gender Breakdown by Workclass (Faceted by Income)
# -----------------------------
p5 <- ggplot(data1, aes(x = workclass, fill = sex)) +
  geom_bar(position = "fill") +
  facet_wrap(~ income) +
  ggtitle("Gender Breakdown Across Workclass (By Income Group)") +
  ylab("Proportion") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# -----------------------------
# 5. Gender Counts by Income (Labels Inside Bars)
# -----------------------------
p4 <- ggplot(data1, aes(x = sex, fill = income)) +
  geom_bar(position = "dodge") +
  geom_text(
    stat = 'count',
    aes(label = ..count..),
    position = position_dodge(width = 0.9),
    vjust = 1.5,  # inside bar
    color = "white",
    fontface = "bold"
  ) +
  scale_fill_manual(values = income_colors) +
  ggtitle("Gender Counts by Income Group") +
  xlab("Gender") +
  ylab("Count") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# -----------------------------
# 6. Age Histogram + Density Together
# -----------------------------
p6 <- ggplot(data1, aes(x = age, fill = income)) + 
  geom_histogram(alpha = 0.5, bins = 30, color = 'black') +
  geom_density(aes(y = after_stat(density), fill = income), alpha = 0.5) +
  scale_fill_manual(values = income_colors) +
  labs(x="Age", y="Count") +
  ggtitle("Income Classification by Age") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))


# -----------------------------
# Combine all plots with patchwork
# -----------------------------
final_plot <- (p1 | p2) /
  (p3 | p4) /
  (p5 | p6)

final_plot

data1

##

##Logistic regression 

#Fit regression
glm.fit <- glm(income ~ ., data = data1, family = binomial)
summary(glm.fit)

#Odds ratio and CI
coef_values <- coef(glm.fit)
odds_ratios <- exp(coef_values)
odds_ratios <- exp(coef(glm.fit))
conf <- confint(glm.fit)
odds_ratios_ci <- exp(conf)
odds_ratios_table <- cbind(
  OR = odds_ratios,
  OR_2.5 = odds_ratios_ci[,1],
  OR_97.5 = odds_ratios_ci[,2]
)
odds_ratios_table <- round(odds_ratios_table, 4)
odds_ratios_table

#Calculate psuedo R^2
1 - (glm.fit$deviance / glm.fit$null.deviance)

#hosmer Lemeshaw
install.packages("ResourceSelection")
library(ResourceSelection)
hoslem.test(glm.fit$y, fitted(glm.fit), g=10)

#Check accuracy 
glm.probs = predict ( glm.fit , type ="response")
glm.probs[1:10]
glm.pred <- ifelse(glm.probs > 0.5, 1, 0)
glm.pred <- factor(glm.pred, levels = c(0,1), labels = c("<=50K", ">50K"))
table(Predicted = glm.pred, Actual = data1$income)
mean(glm.pred == data1$income)  

###LDA
install.packages("MASS") 
library(MASS)
install.packages("caret")  # only if not already installed
library(caret)

LDAdata <-data1
# Convert character columns to factors
LDAdata$occupation <- as.factor(LDAdata$occupation)
LDAdata$workclass <- as.factor(LDAdata$workclass)

# 1. Split data into training and test sets (70/30 split)
set.seed(123)  # for reproducibility
train_index <- sample(1:nrow(LDAdata), 0.7 * nrow(LDAdata))
train_data <- LDAdata[train_index, ]
test_data <- LDAdata[-train_index, ]

# 2. Fit LDA on the training set
library(MASS)
lda.fit <- lda(income ~ ., data = train_data)

# Check the model
lda.fit

# 3. Make predictions on the test set
lda.pred <- predict(lda.fit, test_data)

# 4. Predicted classes
predicted_classes <- lda.pred$class

# 5. Confusion matrix to see performance
confusion_matrix <- table(Predicted = predicted_classes, Actual = test_data$income)
confusion_matrix

# 6. Calculate accuracy
accuracy <- sum(predicted_classes == test_data$income) / nrow(test_data)
accuracy

# Make sure both are factors with the same levels
predicted_classes <- factor(predicted_classes, levels = c("<=50K", ">50K"))
actual_classes <- factor(test_data$income, levels = c("<=50K", ">50K"))

# Sensitivity (Recall)
library(caret)
sensitivity <- sensitivity(predicted_classes, actual_classes)

# Specificity
specificity <- specificity(predicted_classes, actual_classes)

# Positive predictive value (Precision)
precision <- posPredValue(predicted_classes, actual_classes)

# F1-score
F1 <- 2 * (precision * sensitivity) / (precision + sensitivity)

# Print metrics
cat("Precision:", precision, "\n")
cat("Recall (Sensitivity):", sensitivity, "\n")
cat("Specificity:", specificity, "\n")
cat("F1-score:", F1, "\n")


# Extract LD values from predictions
lda_values <- data.frame(LD1 = lda.pred$x[,1],  # first linear discriminant
                         LD2 = if(ncol(lda.pred$x) > 1) lda.pred$x[,2] else 0,  # second if exists
                         ActualIncome = test_data$income)

# Create a data frame with LD1 and actual income
lda_density <- data.frame(LD1 = lda.pred$x[,1], 
                          ActualIncome = test_data$income)
library(ggplot2)
# Plot density of LD1 for each income class
ggplot(lda_density, aes(x = LD1, fill = ActualIncome)) +
  geom_density(alpha = 0.5) +
  labs(title = "LDA: Density Plot of Linear Discriminant (LD1)",
       x = "LD1",
       y = "Density") +
  scale_fill_manual(values = c("<=50K" = "salmon", ">50K" = "lightgreen")) +
  theme_minimal()

# Extract scaling (weights) for LD1
lda_scaling <- lda.fit$scaling
lda_table <- data.frame(Variable = rownames(lda_scaling),
                        LD1_Coefficient = round(lda_scaling[,1], 3))

lda_table_sorted <- lda_table[order(-lda_table$LD1_Coefficient), ]

# Print the sorted table
print(lda_table_sorted)

###QDA

QDAdata <- data1

# Keep numeric variables + Sex, native country, race
numeric_vars <- c("age", "education_number", "hours_per_week")
QDAdata_numeric <- QDAdata[, numeric_vars]

# Convert categorical variables to numeric (label encoding)
QDAdata_numeric$sex_num <- as.numeric(factor(QDAdata$sex))
QDAdata_numeric$native_country_num <- as.numeric(factor(QDAdata$native_country))
QDAdata_numeric$race_num <- as.numeric(factor(QDAdata$race))
QDAdata_numeric$income <- QDAdata$income
head(QDAdata_numeric,50)

library(MASS)

# Split dataset into training and test sets (70/30)
set.seed(123)
train_index <- sample(1:nrow(QDAdata_numeric), 0.7 * nrow(QDAdata_numeric))
train_data <- QDAdata_numeric[train_index, ]
test_data <- QDAdata_numeric[-train_index, ]

# Fit QDA using only numeric variables
qda.fit <- qda(income ~ age + education_number + hours_per_week + 
                 sex_num + native_country_num + race_num, 
               data = train_data)

# Check the QDA model
qda.fit

# Make predictions on the test set
qda.pred <- predict(qda.fit, test_data)

# Predicted classes
predicted_classes <- qda.pred$class

# Confusion matrix
conf_matrix <- table(Predicted = predicted_classes, Actual = test_data$income)
conf_matrix

# Calculate accuracy
accuracy <- sum(predicted_classes == test_data$income) / nrow(test_data)
accuracy

library(caret)

# Define actual classes
actual_classes <- test_data$income
conf_matrix <- confusionMatrix(predicted_classes, actual_classes)

# Print confusion matrix
conf_matrix$table

# Accuracy, sensitivity (recall), specificity, precision, F1
conf_matrix$overall['Accuracy']
conf_matrix$byClass[c('Sensitivity','Specificity','Pos Pred Value','F1')]

ggplot(test_data, aes(x = age, y = hours_per_week, color = predicted_classes)) +
  geom_point(alpha = 0.6) +
  labs(title = "QDA Predictions Scatter Plot",
       x = "Age", y = "Hours per Week") +
  scale_color_manual(values = c("<=50K" = "salmon", ">50K" = "lightgreen")) +
  theme_minimal()

###KNN

knn_work <- data1

library(class)
library(caret)

# Keep numeric predictors
numeric_vars <- c("age", "education_number", "hours_per_week")
X <- knn_work[, numeric_vars]

# Convert categorical variables to numeric (label encoding)
X$sex_num <- as.numeric(factor(knn_work$sex))
X$native_country_num <- as.numeric(factor(knn_work$native_country))
X$race_num <- as.numeric(factor(knn_work$race))

# Outcome variable
y <- knn_work$income

# Scale numeric predictors
X_scaled <- scale(X)

#Split dataset
set.seed(123)
train_index <- sample(1:nrow(knn_work), 0.7 * nrow(knn_work))
X_train <- X_scaled[train_index, ]
X_test <- X_scaled[-train_index, ]
y_train <- y[train_index]
y_test <- y[-train_index]

#Fit K
k <- 5  # you can tune this
knn_pred <- knn(train = X_train, test = X_test, cl = y_train, k = k)

# Convert to factors with consistent levels
knn_pred <- factor(knn_pred, levels = c("<=50K", ">50K"))
y_test <- factor(y_test, levels = c("<=50K", ">50K"))

# Confusion matrix
conf_matrix <- confusionMatrix(knn_pred, y_test)
conf_matrix$table  # Confusion matrix
conf_matrix$overall['Accuracy']  # Accuracy
conf_matrix$byClass[c('Sensitivity','Specificity','Pos Pred Value','F1')]  # Other metrics

#Tune k
k_values <- seq(1, 15, 2)  # try odd k values
accuracy_values <- sapply(k_values, function(k){
  pred <- knn(train = X_train, test = X_test, cl = y_train, k = k)
  mean(pred == y_test)
})

plot(k_values, accuracy_values, type = "b",
     xlab = "k", ylab = "Accuracy",
     main = "KNN Accuracy for Different k")

#Cross Validation 

# Combine scaled predictors and outcome for caret
knn_ready <- data.frame(X_scaled, income = factor(y, levels = c("<=50K", ">50K")))

# Set up 5-fold cross-validation
set.seed(123)
train_control <- trainControl(method = "cv", number = 5)

# Grid of k values to test (odd numbers to avoid ties)
tune_grid <- expand.grid(k = seq(1, 15, 2))

# Train KNN using cross-validation
knn_cv <- train(
  income ~ ., 
  data = knn_ready, 
  method = "knn", 
  trControl = train_control, 
  tuneGrid = tune_grid,
  preProcess = c("center", "scale")  # optional, caret will scale internally
)

# Show cross-validated results
knn_cv

# Plot accuracy vs k from cross-validation
plot(knn_cv, main = "KNN Cross-Validated Accuracy vs k")

# Extract cross-validated accuracy
cv_accuracy <- knn_cv$results$Accuracy

# Plot both
plot(k_values, accuracy_values, type = "b", pch = 16, col = "red",
     xlab = "k", ylab = "Accuracy",
     main = "KNN Accuracy: Train/Test vs Cross-Validation")
lines(k_values, cv_accuracy, type = "b", pch = 17, col = "blue")
legend("bottomright", legend = c("Train/Test Accuracy", "Cross-Validated Accuracy"),
       col = c("red", "blue"), pch = c(16,17))

####Decision tree
install.packages("rpart")
library(rpart)    
install.packages("rpart.plot")
library(rpart.plot)   
library(caret)        

#Prepare data
DTdata <- data1

#Split data
set.seed(123)
train_index <- sample(1:nrow(DTdata), 0.7 * nrow(DTdata))
train_data <- DTdata[train_index, ]
test_data <- DTdata[-train_index, ]

# Fit initial tree
library(rpart)    
dt_model <- rpart(income ~ ., data = train_data, method = "class", 
                  control = rpart.control(cp = 0.01))  # cp = complexity parameter

# View summary
summary(dt_model)

# Visualize the tree
library(rpart.plot)   
rpart.plot(dt_model, main="Decision Tree for Income Classification", 
           type = 3, extra = 104, fallen.leaves = TRUE)

dt_pred <- predict(dt_model, test_data, type = "class")

# Confusion matrix
library(caret)
conf_matrix <- confusionMatrix(dt_pred, test_data$income)
conf_matrix$table      # Confusion matrix
conf_matrix$overall['Accuracy']  # Accuracy
conf_matrix$byClass[c('Sensitivity','Specificity','Pos Pred Value','F1')]  # Other metrics

set.seed(123)
train_control <- trainControl(method = "cv", number = 5)  # 5-fold CV

# Grid of cp values to try
tune_grid <- expand.grid(cp = seq(0.001, 0.05, by = 0.005))

# Train using caret
dt_cv <- train(income ~ ., data = train_data,
               method = "rpart",
               trControl = train_control,
               tuneGrid = tune_grid)

# View best cp and performance
dt_cv
plot(dt_cv, main="Decision Tree Cross-Validation Accuracy vs cp")

varImp(dt_cv)  # Shows which features contributed most to the tree

#-------------------------------
# Decision Tree with cp = 0.001


# Prepare a separate dataset
DTdata_lowCP <- data1  # new variable for clarity

# Split into train and test sets
set.seed(123)
train_idx_lowCP <- sample(1:nrow(DTdata_lowCP), 0.7 * nrow(DTdata_lowCP))
train_lowCP <- DTdata_lowCP[train_idx_lowCP, ]
test_lowCP <- DTdata_lowCP[-train_idx_lowCP, ]

# Fit decision tree with cp = 0.001
dt_model_lowCP <- rpart(income ~ ., data = train_lowCP, method = "class",
                        control = rpart.control(cp = 0.001))

# Summary of the tree
summary(dt_model_lowCP)

# Visualize the tree
rpart.plot(dt_model_lowCP, main = "Decision Tree (cp=0.001)",
           type = 3, extra = 104, fallen.leaves = TRUE)

# Make predictions
dt_pred_lowCP <- predict(dt_model_lowCP, test_lowCP, type = "class")

# Confusion matrix and performance
conf_matrix_lowCP <- confusionMatrix(dt_pred_lowCP, test_lowCP$income)
conf_matrix_lowCP$table      # Confusion matrix
conf_matrix_lowCP$overall['Accuracy']  # Accuracy
conf_matrix_lowCP$byClass[c('Sensitivity','Specificity','Pos Pred Value','F1')]  # Other metrics

#-------------------------------

# ---- FAST RANDOM FOREST MODEL ----

library(randomForest)
library(caret)

RFdata <- data1

set.seed(123)

# Train/test split
train_index <- sample(1:nrow(RFdata), 0.7 * nrow(RFdata))
train_data <- RFdata[train_index, ]
test_data <- RFdata[-train_index, ]

# -----------------------------
# 1️⃣ Standard Random Forest (FAST)
# -----------------------------
rf_model <- randomForest(
  income ~ .,
  data = train_data,
  ntree = 300,          # moderate number of trees
  mtry = floor(sqrt(ncol(train_data) - 1)),  # default mtry for classification
  importance = TRUE
)

print(rf_model)

# Predict
rf_pred <- predict(rf_model, test_data)

# Ensure factor levels match
rf_pred <- factor(rf_pred, levels = c("<=50K", ">50K"))
actual <- factor(test_data$income, levels = c("<=50K", ">50K"))

# Confusion matrix
conf_matrix <- confusionMatrix(rf_pred, actual)
conf_matrix$table
conf_matrix$overall['Accuracy']
conf_matrix$byClass[c("Sensitivity","Specificity","Pos Pred Value","F1")]

# Variable importance plot
varImpPlot(rf_model, main="Random Forest Variable Importance")

#Tune mtry 

mtry_values <- seq(2, ncol(train_data)-1, by = 2)
mtry_results <- data.frame()

for (m in mtry_values) {
  rf_model <- randomForest(income ~ ., data=train_data,
                           mtry=m, ntree=300)
  pred <- predict(rf_model, test_data)
  acc <- mean(pred == test_data$income)
  
  mtry_results <- rbind(mtry_results,
                        data.frame(mtry=m, accuracy=acc))
}

RFPLOT1 <- ggplot(mtry_results, aes(x=mtry, y=accuracy)) +
  geom_line(color="blue") +
  geom_point(size=2) +
  labs(title="Random Forest Tuning: Accuracy vs mtry",
       x="mtry (variables tried per split)",
       y="Accuracy") +
  theme_minimal()

#tune ntree

ntree_values <- c(50, 100, 200, 300, 500, 700)
ntree_results <- data.frame()

for (nt in ntree_values) {
  rf_model <- randomForest(income ~ ., data=train_data,
                           ntree=nt)
  pred <- predict(rf_model, test_data)
  acc <- mean(pred == test_data$income)
  
  ntree_results <- rbind(ntree_results,
                         data.frame(ntree=nt, accuracy=acc))
}

RFPLOT2 <- ggplot(ntree_results, aes(x=ntree, y=accuracy)) +
  geom_line(color="darkgreen") +
  geom_point(size=2) +
  labs(title="Random Forest Tuning: Accuracy vs ntree",
       x="Number of Trees (ntree)",
       y="Accuracy") +
  theme_minimal()

#tune node size
nodesize_values <- c(1, 3, 5, 10, 20)
nodesize_results <- data.frame()

for (ns in nodesize_values) {
  rf_model <- randomForest(income ~ ., data=train_data,
                           ntree=300, nodesize=ns)
  pred <- predict(rf_model, test_data)
  acc <- mean(pred == test_data$income)
  
  nodesize_results <- rbind(nodesize_results,
                            data.frame(nodesize=ns, accuracy=acc))
}

RFPLOT3 <- ggplot(nodesize_results, aes(x=nodesize, y=accuracy)) +
  geom_line(color="red") +
  geom_point(size=2) +
  labs(title="Random Forest Tuning: Accuracy vs nodesize",
       x="Minimum samples per terminal node",
       y="Accuracy") +
  theme_minimal()

#Tuning hyper parameters
best_nodesize <- nodesize_results$nodesize[which.max(nodesize_results$accuracy)]
best_mtry     <- mtry_results$mtry[which.max(mtry_results$accuracy)]
best_ntree    <- ntree_results$ntree[which.max(ntree_results$accuracy)]

install.packages("cowplot")
library(cowplot)

plot_grid(RFPLOT1, RFPLOT2, RFPLOT3, ncol = 3)


####SVM 

## 1️⃣ Load libraries
# -------------------------------
install.packages(c("e1071","caret","ggplot2"))
library(e1071)
library(caret)
library(ggplot2)

SVMD <- data1

# -------------------------------
set.seed(123)
train_index <- sample(1:nrow(SVMD), 0.7 * nrow(SVMD))
train_data <- SVMD[train_index, ]
test_data  <- SVMD[-train_index, ]

# Ensure income is factor
train_data$income <- factor(train_data$income)
test_data$income  <- factor(test_data$income)

# 3️⃣ Basic SVM (RBF kernel)
# -------------------------------
library(e1071)
svm_model <- svm(
  income ~ .,
  data = train_data,
  kernel = "radial",
  cost = 1,
  gamma = 0.1
)

# Predictions on test set
svm_pred <- predict(svm_model, test_data)

# Confusion matrix + accuracy
library(caret)
conf_matrix <- confusionMatrix(svm_pred, test_data$income)
basic_test_accuracy <- conf_matrix$overall["Accuracy"]
cat("Test Accuracy (Basic SVM):", basic_test_accuracy, "\n")

set.seed(123)
svm_model1 <- svm(
  income ~ .,
  data = train_data,
  kernel = "radial",
  cost = 10,
  gamma = 0.1
)

# Predictions on test set
svm_pred1 <- predict(svm_model1, test_data)

# Confusion matrix + accuracy
conf_matrix <- confusionMatrix(svm_pred1, test_data$income)
basic_test_accuracy1 <- conf_matrix$overall["Accuracy"]
cat("Test Accuracy (Basic SVM):", basic_test_accuracy, "\n")

svm_model1 <- svm(
  income ~ .,
  data = train_data,
  kernel = "radial",
  cost = 10,
  gamma = 1
)

# Predictions on test set
svm_pred1 <- predict(svm_model1, test_data)

# Confusion matrix + accuracy
conf_matrix <- confusionMatrix(svm_pred1, test_data$income)
basic_test_accuracy1 <- conf_matrix$overall["Accuracy"]
cat("Test Accuracy (Basic SVM):", basic_test_accuracy, "\n")


set.seed(123)
small_index <- sample(1:nrow(train_data), 0.1 * nrow(train_data))
small_train <- train_data[small_index, ]

svm_small <- train(
  income ~ .,
  data = small_train,
  method = "svmRadial",
  trControl = trainControl(method = "cv", number = 3),
  tuneGrid = expand.grid(
    C = c(0.1, 1, 10),
    sigma = c(0.01, 0.05, 0.1)
  )
)

svm_small

library(ggplot2)

ggplot(svm_small$results, aes(x = factor(C), y = factor(sigma), fill = Accuracy)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(
    title = "SVM Hyperparameter Tuning (Subset Data)",
    x = "Cost (C)",
    y = "Gamma (sigma)",
    fill = "Accuracy"
  ) +
  theme_minimal() +
  geom_text(aes(label = round(Accuracy, 3)), color = "white", size = 4)

ggplot(svm_small$results, aes(x = sigma, y = Accuracy, color = factor(C))) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(
    title = "SVM Accuracy Across Cost and Gamma Values",
    x = "Gamma (sigma)",
    y = "Accuracy",
    color = "Cost (C)"
  ) +
  theme_minimal()

### ANN DEEP LEARNING

### 1. Install and load packages

install.packages("keras3")
install.packages("caret")
install.packages("ggplot2")
install.packages("pROC")

library(keras3)
library(caret)
library(ggplot2)
library(pROC)

### 2. Use your cleaned dataset

ANNdata <- data1   

# Ensure income is a factor
ANNdata$income <- factor(ANNdata$income, levels = c("<=50K", ">50K"))


### 3. Create dummy variables 

predictors <- ANNdata[, colnames(ANNdata) != "income"]

dummies <- dummyVars(~ ., data = predictors)
X <- predict(dummies, predictors)
X <- as.matrix(X)

#Convert target variable to 0/1
y <- ifelse(ANNdata$income == ">50K", 1, 0)
preproc <- preProcess(X, method = c("center", "scale"))
X <- predict(preproc, X)

# 5. Train/Test Split (70/30)
set.seed(123)
train_index <- sample(1:nrow(X), 0.7 * nrow(X))
X_train <- X[train_index, ]
X_test  <- X[-train_index, ]
y_train <- y[train_index]
y_test  <- y[-train_index]

# 6. Build Keras3 Neural Network

model <- keras_model_sequential() |>
  layer_dense(units = 128, activation = "relu",
              input_shape = ncol(X_train)) |>
  layer_dropout(rate = 0.3) |>
  layer_dense(units = 64, activation = "relu") |>
  layer_dropout(rate = 0.2) |>
  layer_dense(units = 32, activation = "relu") |>
  layer_dense(units = 1, activation = "sigmoid")

model |> compile(
  optimizer = optimizer_adam(learning_rate = 0.001),
  loss = "binary_crossentropy",
  metrics = c("accuracy")
)

model

early_stop <- callback_early_stopping(
  monitor = "val_loss",
  patience = 10,
  restore_best_weights = TRUE
)

history <- model |> fit(
  X_train, y_train,
  epochs = 100,
  batch_size = 64,
  validation_split = 0.2,
  callbacks = list(early_stop)
)

DLPLOT2 <- plot(history)

library(ggplot2)

# Convert history to data frame
hist_df <- as.data.frame(history$metrics)
hist_df$epoch <- 1:nrow(hist_df)

# Plot only every 5th epoch
ggplot(hist_df, aes(x = epoch, y = val_loss)) +
  geom_line(color = "darkblue", size = 1) +
  geom_point(data = hist_df[seq(1, nrow(hist_df), by = 5), ], 
             aes(x = epoch, y = val_loss), color = "red") +
  labs(title = "Validation Loss per Epoch",
       x = "Epoch",
       y = "Validation Loss") +
  theme_minimal()


### ------------------------------
library(keras3)
library(ggplot2)

# ------------------------------
# Use a small subset to speed up
# ------------------------------
set.seed(123)
subset_index <- sample(1:nrow(X_train), 0.3 * nrow(X_train))  # 30% of training data
X_train_small <- X_train[subset_index, ]
y_train_small <- y_train[subset_index]

# ------------------------------
# Units to try
# ------------------------------
units_grid <- c(16, 32, 64, 128, 256)
results <- data.frame(units = integer(), val_accuracy = numeric())

# Loop over units
for (u in units_grid) {
  cat("Training with", u, "units...\n")
  
  model <- keras_model_sequential() |>
    layer_dense(units = u, activation = "relu", input_shape = ncol(X_train)) |>
    layer_dropout(rate = 0.3) |>
    layer_dense(units = 64, activation = "relu") |>
    layer_dropout(rate = 0.2) |>
    layer_dense(units = 32, activation = "relu") |>
    layer_dense(units = 1, activation = "sigmoid")
  
  model |> compile(
    optimizer = optimizer_adam(learning_rate = 0.001),
    loss = "binary_crossentropy",
    metrics = c("accuracy")
  )
  
  early_stop <- callback_early_stopping(monitor = "val_loss", patience = 5, restore_best_weights = TRUE)
  
  history <- model |> fit(
    X_train_small, y_train_small,
    epochs = 20,
    batch_size = 64,
    validation_split = 0.2,
    verbose = 0,
    callbacks = list(early_stop)
  )
  
  # Store best validation accuracy
  best_val_acc <- max(history$metrics$val_accuracy)
  results <- rbind(results, data.frame(units = u, val_accuracy = best_val_acc))
}

##

library(keras3)
library(ggplot2)

# Use a small subset to speed up
set.seed(123)
subset_index <- sample(1:nrow(X_train), 0.3 * nrow(X_train))  # 30% of training data
X_train_small <- X_train[subset_index, ]
y_train_small <- y_train[subset_index]

# Hidden layers to try

layers_grid <- list(
  "1_layer" = c(64),
  "2_layers" = c(128, 64),
  "3_layers" = c(128, 64, 32)
)

results_layers <- data.frame(hidden_layers = character(), val_accuracy = numeric())

# Loop over hidden layers
for (name in names(layers_grid)) {
  cat("Training with", name, "...\n")
  
  model <- keras_model_sequential()
  
  # Add the first layer with input shape
  model |> layer_dense(units = layers_grid[[name]][1], activation = "relu", input_shape = ncol(X_train))
  
  # Add remaining layers if any
  if (length(layers_grid[[name]]) > 1) {
    for (units in layers_grid[[name]][-1]) {
      model |> layer_dense(units = units, activation = "relu")
    }
  }
  
  # Output layer
  model |> layer_dense(units = 1, activation = "sigmoid")
  
  model |> compile(
    optimizer = optimizer_adam(learning_rate = 0.001),
    loss = "binary_crossentropy",
    metrics = c("accuracy")
  )
  
  early_stop <- callback_early_stopping(monitor = "val_loss", patience = 5, restore_best_weights = TRUE)
  
  history <- model |> fit(
    X_train_small, y_train_small,
    epochs = 20,
    batch_size = 64,
    validation_split = 0.2,
    verbose = 0,
    callbacks = list(early_stop)
  )
  
  best_val_acc <- max(history$metrics$val_accuracy)
  results_layers <- rbind(results_layers, data.frame(hidden_layers = name, val_accuracy = best_val_acc))
}

# ------------------------------
# Plot results
# ------------------------------
DLPLOT1 <- ggplot(results_layers, aes(x = hidden_layers, y = val_accuracy, fill = val_accuracy)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(val_accuracy, 3)), vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_gradient(low = "lightgreen", high = "darkgreen") +
  labs(title = "Hyperparameter Tuning: Number of Hidden Layers",
       subtitle = "Validation Accuracy vs Hidden Layers",
       x = "Hidden Layers",
       y = "Validation Accuracy",
       fill = "Val Accuracy") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12),
    axis.text.x = element_text(angle = 25, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, 1)  # make sure the y-axis is always 0–1



# 8. Predictions and evaluation
### ------------------------------

pred_prob <- model |> predict(X_test)
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

# Convert both to factors for confusionMatrix
pred_factor <- factor(pred_class, levels = c(0, 1))
actual_factor <- factor(y_test, levels = c(0, 1))

conf_matrix <- confusionMatrix(pred_factor, actual_factor)
conf_matrix

### ------------------------------
### 9. ROC Curve + AUC
### ------------------------------

roc_obj <- roc(y_test, pred_prob)
auc_value <- auc(roc_obj)

cat("AUC =", auc_value, "\n")

plot(roc_obj, col = "blue", main = "ROC Curve for ANN Model")

### ------------------------------
### 10. Final Accuracy
### ------------------------------

cat("Test Accuracy =", conf_matrix$overall["Accuracy"], "\n")
cat("Sensitivity =", conf_matrix$byClass["Sensitivity"], "\n")
cat("Specificity =", conf_matrix$byClass["Specificity"], "\n")
cat("F1 Score =", conf_matrix$byClass["F1"], "
