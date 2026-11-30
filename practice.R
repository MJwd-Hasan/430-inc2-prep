library(MASS)
library(class)
library(e1071)
library(tidyverse)
library(ISLR2)


# Load the data

train <- Pima.tr
test <- Pima.te
actual <- test$type

# Logistic-Regression: predict "Yes" if probabolity > 0.5 (threshold)
lr_fit <- glm(type ~ ., data = Pima.tr, family = binomial)
lr_prob <- predict(lr_fit, test, type = 'response')

p_lr <- ifelse(lr_prob > 0.5, "Yes", "No")



# PDA
p_lda <- predict(lda(type ~ ., data = train), test)$class

# QDA
p_qda <- predict(qda(type ~ ., data = train), test)$class

x_train <- scale(train[, -8])
x_test <- scale(train[, -8], center = attr(x_train, "scaled:center"),
                scale = attr(x_train, "scaled:scale"))


# KNN (direct predition)
set.seed(123)
p_knn <- knn(x_train, x_test, cl = train$type, k = 5)


# Naive-Bayes (direct prediction)
p_nb <- predict(naiveBayes(type ~ ., data = train), test)

get_metrices <- function(pred){
  pred <- as.character(pred)
  act <- as.character(actual)
  
  TP <- sum(pred == "Yes" & act == "Yes")
  FP <- sum(pred == "Yes" & act == "No")
  TN <- sum(pred == "No" & act == "No")
  FN <- sum(pred == "No" & act == "Yes")
  
  n <- TP + FP + TN + FN
  
  accuracy <- (TP + TN) / n
  
  sensitivity <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  precision <- TP / (TP + FP)
  npv <- TN / (TN + FN)
  f1 <- 2 * (precision * sensitivity) / (precision + sensitivity)
  
  balanced <- (sensitivity + specificity)  / 2
  
  # kappa
  pe <- ((TP + FP) * (TP + FN) + (TN + FN) * (TN + FP)) / n^2 # sum based on TP and FN side-by-side
  kappa <- (accuracy - pe) / (1-pe)
  
  # MCC
  mcc <- (TP * TN - FP * FN) / sqrt((TP + FP) *
                                      (TP + FN) *
                                      (FN + TN) *
                                      (FP + TN))
  
  return(c(
    Accuracy = accuracy,
    Sensitivity = sensitivity,
    Specificity = specificity,
    Precision = precision,
    NPV = npv, 
    F1 = f1,
    BalancedAcc = balanced,
    Kappa = kappa,
    MCC = mcc
  ))
}


results <- rbind(
  Logistic = get_metrices(p_lr),
  LDA = get_metrices(p_lda),
  QDA = get_metrices(p_qda),
  KNN = get_metrices(p_knn),
  NAiveBayes = get_metrices(p_nb)
)

results